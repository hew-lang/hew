//! AST-based stdlib module loader.
//!
//! Parses `.hew` files and extracts type information: function signatures,
//! clean name mappings, handle types, and handle method mappings.

use hew_parser::ast::Ident;
use rustc_hash::{FxHashMap as HashMap, FxHashSet as HashSet};
use std::path::{Path, PathBuf};
use std::sync::{Arc, Mutex};

use hew_parser::ast::{
    Block, Expr, ExternFnDecl, FnDecl, ImplDecl, Item, ResourceMarker, Spanned, Stmt, TypeBodyItem,
    TypeDeclKind, TypeExpr,
};
use hew_parser::parse;

use crate::builtin_type::{lookup_builtin_type, BuiltinType};
use crate::module_registry::ModuleError;
use crate::ty::Ty;

/// Unresolved type representation extracted from `.hew` stdlib headers prior to
/// checker `Scope` and declaration resolution.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum RegistryTy {
    Ty(Ty),
    Named {
        path: String,
        args: Vec<RegistryTy>,
    },
    Builtin {
        builtin: BuiltinType,
        args: Vec<RegistryTy>,
    },
    Tuple(Vec<RegistryTy>),
    Array {
        element: Box<RegistryTy>,
        size: u64,
    },
    ActorFn {
        msg: Box<RegistryTy>,
        ret: Box<RegistryTy>,
    },
    Function {
        capabilities: hew_parser::ast::CallableCapabilities,
        params: Vec<crate::CallableParameter<RegistryTy>>,
        ret: Box<RegistryTy>,
    },
    Pointer {
        is_mutable: bool,
        pointee: Box<RegistryTy>,
    },
    Borrow {
        pointee: Box<RegistryTy>,
    },
}

impl RegistryTy {
    pub const UNIT: Self = Self::Ty(Ty::Unit);

    #[must_use]
    pub fn named(path: impl Into<String>, args: Vec<Self>) -> Self {
        Self::Named {
            path: path.into(),
            args,
        }
    }

    #[must_use]
    pub fn builtin(builtin: BuiltinType, args: Vec<Self>) -> Self {
        Self::Builtin { builtin, args }
    }

    #[must_use]
    pub fn option(inner: Self) -> Self {
        Self::Builtin {
            builtin: BuiltinType::Option,
            args: vec![inner],
        }
    }

    #[must_use]
    pub fn result(ok: Self, err: Self) -> Self {
        Self::Builtin {
            builtin: BuiltinType::Result,
            args: vec![ok, err],
        }
    }

    #[must_use]
    pub fn map_children(&self, f: &mut impl FnMut(&Self) -> Self) -> Self {
        match self {
            Self::Ty(ty) => Self::Ty(ty.clone()),
            Self::Named { path, args } => Self::Named {
                path: path.clone(),
                args: args.iter().map(&mut *f).collect(),
            },
            Self::Builtin { builtin, args } => Self::Builtin {
                builtin: *builtin,
                args: args.iter().map(&mut *f).collect(),
            },
            Self::Tuple(elems) => Self::Tuple(elems.iter().map(f).collect()),
            Self::Array { element, size } => Self::Array {
                element: Box::new(f(element)),
                size: *size,
            },
            Self::ActorFn { msg, ret } => Self::ActorFn {
                msg: Box::new(f(msg)),
                ret: Box::new(f(ret)),
            },
            Self::Function {
                capabilities,
                params,
                ret,
            } => Self::Function {
                capabilities: *capabilities,
                params: params.iter().map(|param| param.map(&mut *f)).collect(),
                ret: Box::new(f(ret)),
            },
            Self::Pointer {
                is_mutable,
                pointee,
            } => Self::Pointer {
                is_mutable: *is_mutable,
                pointee: Box::new(f(pointee)),
            },
            Self::Borrow { pointee } => Self::Borrow {
                pointee: Box::new(f(pointee)),
            },
        }
    }

    #[must_use]
    pub fn contains_error(&self) -> bool {
        match self {
            Self::Ty(ty) => matches!(ty, Ty::Error),
            Self::Named { args, .. } | Self::Builtin { args, .. } | Self::Tuple(args) => {
                args.iter().any(Self::contains_error)
            }
            Self::Array { element, .. }
            | Self::Pointer {
                pointee: element, ..
            }
            | Self::Borrow { pointee: element } => element.contains_error(),
            Self::ActorFn { msg, ret } => msg.contains_error() || ret.contains_error(),
            Self::Function { params, ret, .. } => {
                params.iter().any(|p| p.ty.contains_error()) || ret.contains_error()
            }
        }
    }
}

fn signature_contains_registry_error_type(
    params: &[crate::CallableParameter<RegistryTy>],
    return_type: &RegistryTy,
) -> bool {
    params.iter().any(|p| p.ty.contains_error()) || return_type.contains_error()
}

/// A C function signature extracted from an `extern` block.
#[derive(Debug, Clone)]
pub struct CFunction {
    /// The C symbol name (e.g. `"hew_data_parse"`).
    pub name: String,
    /// Parameter types.
    pub params: Vec<crate::CallableParameter<RegistryTy>>,
    /// Return type.
    pub return_type: RegistryTy,
}

/// A handle method mapping extracted from an `impl` block.
#[derive(Debug, Clone)]
pub struct HandleMethod {
    /// Fully-qualified handle type name (e.g. `"value.Value"`).
    pub type_name: String,
    /// Method name (e.g. `"get_string"`).
    pub method_name: String,
    /// The C symbol the method resolves to (e.g. `"hew_data_get_string"`).
    pub c_symbol: String,
    /// Parameter types (excluding `self`).
    pub params: Vec<crate::CallableParameter<RegistryTy>>,
    /// Return type.
    pub return_type: RegistryTy,
    /// The method's signature is registry-visible, but its real Hew impl must
    /// run because it unwraps or constructs a fielded resource wrapper.
    pub dispatch_through_impl: bool,
}

/// All type information extracted from a single `.hew` module file.
#[derive(Debug, Clone)]
pub struct ModuleInfo {
    /// Exact file selected by module resolution. Consumers that grant
    /// compiler-only stdlib authority must use this provenance rather than a
    /// lexical module name.
    pub source_path: Option<PathBuf>,
    /// Parsed source declarations selected alongside this registry entry.
    /// Keeping the source surface lets checker registration retain declaration
    /// metadata (notably compiler-intrinsic identities) instead of reducing a
    /// Hew module to only its legacy ABI signature summary.
    pub source_items: Arc<Vec<Spanned<Item>>>,
    /// C function signatures from `extern` blocks.
    pub functions: Vec<CFunction>,
    /// Clean name mappings: (`user_name`, `c_symbol`).
    pub clean_names: Vec<(String, String)>,
    /// Handle type names, e.g. `"value.Value"`.
    pub handle_types: Vec<String>,
    /// Handle method mappings extracted from `impl` blocks.
    pub handle_methods: Vec<HandleMethod>,
    /// Types with deterministic cleanup — move-only, not Copy.
    pub drop_types: Vec<String>,
    /// Fielded `#[resource]` handle-wrapper type names, e.g. `"regex.Pattern"`
    /// (a `#[resource] T { handle: H }` around a fieldless `#[opaque]` handle).
    /// A wrapper is NOT a handle type: its methods dispatch through their impl
    /// body, never the by-value handle-method rewrite. The registry asserts these
    /// short names stay disjoint from `handle_types` so the short-name receiver
    /// qualification (`qualify_handle_type`) can never re-admit a wrapper to the
    /// rewrite. Populated from `collect_wrapper_resource_fields`.
    pub resource_wrapper_types: Vec<String>,
    /// Cleanup function for each deterministic cleanup type:
    /// (`qualified_type_name`, `c_func_name`).
    ///
    /// Extracted from `#[resource]` `fn close` bodies (and legacy stdlib
    /// `impl Drop` bodies while old fixtures are being removed).
    /// Only populated when the drop body is a single direct C call.
    pub drop_funcs: Vec<(String, String)>,
    /// Extern ABI signatures the loader cannot represent.
    /// Hew function annotations resolve from their source declarations in the checker.
    pub unsupported_type_signatures: Vec<String>,
}

/// One source parse serves imports, direct checks and registry projections.
/// A peer can be requested through different spellings. Keep each projected
/// owner and diagnostic path separate.
#[derive(Debug)]
pub struct StdParse {
    pub items: Arc<Vec<Spanned<Item>>>,
    pub errors: Vec<hew_parser::ParseError>,
    source: Arc<str>,
    doc: Option<String>,
    keywords: Vec<usize>,
    recovered: Vec<hew_parser::ast::Span>,
    registry: Mutex<HashMap<(PathBuf, String), Arc<ModuleInfo>>>,
}

impl StdParse {
    #[must_use]
    pub fn new(source: Arc<str>) -> Self {
        let parsed = parse(&source);
        Self {
            source,
            items: parsed.program.items.into(),
            errors: parsed.errors,
            doc: parsed.program.module_doc,
            keywords: parsed.contextual_keyword_starts,
            recovered: parsed.recovered_spans,
            registry: Mutex::default(),
        }
    }

    /// A direct check needs its own mutable root and parser recovery data.
    #[must_use]
    pub fn root_parse(&self) -> hew_parser::ParseResult {
        hew_parser::ParseResult {
            program: hew_parser::ast::Program {
                items: (*self.items).clone(),
                module_doc: self.doc.clone(),
                module_graph: None,
                expansions: hew_parser::macro_syntax::ExpansionMap::default(),
            },
            errors: self.errors.clone(),
            contextual_keyword_starts: self.keywords.clone(),
            recovered_spans: self.recovered.clone(),
        }
    }

    fn module_info(&self, path: PathBuf, short: String) -> Arc<ModuleInfo> {
        let mut registry = self
            .registry
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        Arc::clone(
            registry
                .entry((path, short))
                .or_insert_with_key(|(path, short)| {
                    let mut info = extract_module_info(&self.items, short);
                    info.source_path = Some(path.clone());
                    info.source_items = Arc::clone(&self.items);
                    Arc::new(info)
                }),
        )
    }
}

/// Load type information for a module from its `.hew` file.
///
/// `module_path` is the `::` separated module path, e.g. `"std::encoding::json"`.
///
/// `root` is the workspace root (parent of `std/` and `ecosystem/`).
///
/// Returns `None` if the `.hew` file cannot be found or parsed.
#[must_use]
pub fn load_module(module_path: &str, root: &Path) -> Option<ModuleInfo> {
    load_module_checked(module_path, root).ok().flatten()
}

/// Load type information for a module, preserving parse errors for callers
/// that need to distinguish malformed modules from missing ones.
pub(crate) fn load_module_checked(
    module_path: &str,
    root: &Path,
) -> Result<Option<ModuleInfo>, ModuleError> {
    load_module_with_inputs(module_path, root, &[root.to_path_buf()], None)
        .map(|info| info.map(Arc::unwrap_or_clone))
}

pub(crate) fn load_module_with_inputs(
    module_path: &str,
    root: &Path,
    std_roots: &[std::path::PathBuf],
    inputs: Option<&dyn crate::compile_time::InputProvider>,
) -> Result<Option<Arc<ModuleInfo>>, ModuleError> {
    let Some(hew_path) = resolve_hew_path_with_inputs(module_path, root, inputs) else {
        return Ok(None);
    };
    let local;
    let result = if let Some(parsed) = inputs.and_then(|inputs| inputs.std_parse(&hew_path)) {
        parsed
    } else {
        let bytes =
            inputs.map_or_else(|| std::fs::read(&hew_path), |inputs| inputs.read(&hew_path));
        let Some(source) = bytes.ok().and_then(|bytes| String::from_utf8(bytes).ok()) else {
            return Ok(None);
        };
        local = StdParse::new(source.into());
        &local
    };
    if let Some(parse_error) = result.errors.first() {
        let (line, column) = offset_to_line_col(&result.source, parse_error.span.start);
        return Err(ModuleError::ParseError {
            module_path: module_path.to_string(),
            file_path: hew_path,
            line,
            column,
            message: parse_error.message.clone(),
        });
    }

    // Extracted signatures qualify a module-local nominal with the module's
    // short owner, and the registry later projects that spelling onto the
    // module's canonical owner. Both spellings must come from the same
    // authority: a directory-module peer (`std.net.http.codec`)
    // is owned by its package (`std.net.http.codec`), so it extracts as `codec.T`,
    // not `codec.T`, or the projection has nothing to join.
    let module_short = crate::module_registry::stdlib_owner(&hew_path, std_roots, inputs)
        .and_then(|owner| owner.segments.last().map(ToString::to_string))
        .unwrap_or_else(|| module_short_name(module_path));
    Ok(Some(result.module_info(hew_path, module_short)))
}

/// Resolve a module path to a `.hew` file on disk.
///
/// Tries two forms:
/// 1. Package-directory form: `std/encoding/json/json.hew`
/// 2. Flat form: `std/encoding/json.hew`
///
/// For ecosystem modules (e.g. `ecosystem::db::postgres`), the root is
/// `ecosystem/` instead of `std/`.
#[cfg(test)]
pub(crate) fn resolve_hew_path(module_path: &str, root: &Path) -> Option<std::path::PathBuf> {
    resolve_hew_path_with_inputs(module_path, root, None)
}

pub(crate) fn resolve_hew_path_with_inputs(
    module_path: &str,
    root: &Path,
    inputs: Option<&dyn crate::compile_time::InputProvider>,
) -> Option<std::path::PathBuf> {
    // The frontend supplies standard-library roots. A user module can sit
    // beside std/ in the same document set. Looking it up again here would
    // replace its resolved declarations with the loader's signature summary.
    if inputs.is_some() && !module_path.starts_with("std::") {
        return None;
    }
    let segments: Vec<&str> = module_path.split("::").collect();

    let rel: std::path::PathBuf = segments.iter().collect();

    // Try package-directory form first: std/encoding/json/json.hew
    let last = segments.last()?;
    let dir_form = rel.join(format!("{last}.hew"));
    let candidate = root.join(&dir_form);
    if inputs.map_or_else(|| candidate.exists(), |inputs| inputs.exists(&candidate)) {
        return Some(candidate);
    }

    // Try flat form: std/encoding/json.hew
    let flat_form = rel.with_extension("hew");
    let candidate = root.join(&flat_form);
    if inputs.map_or_else(|| candidate.exists(), |inputs| inputs.exists(&candidate)) {
        return Some(candidate);
    }

    None
}

/// Extract the short module name (last segment) from a module path.
#[must_use]
pub fn module_short_name(module_path: &str) -> String {
    module_path
        .rsplit("::")
        .next()
        .unwrap_or(module_path)
        .to_string()
}

fn offset_to_line_col(source: &str, offset: usize) -> (usize, usize) {
    let offset = offset.min(source.len());
    let mut line = 1;
    let mut col = 1;
    let bytes = source.as_bytes();

    for (i, ch) in source.char_indices() {
        if i >= offset {
            break;
        }
        if ch == '\n' {
            line += 1;
            col = 1;
        } else if ch == '\r' && bytes.get(i + 1) == Some(&b'\n') {
        } else {
            col += 1;
        }
    }

    (line, col)
}

/// Collect every extern (C-ABI) function name declared in the module's
/// `extern` blocks. Used to decide whether a pub wrapper's inner callee is a
/// real link-time C symbol (collapse permitted) or a same-module Hew helper
/// (identity mapping required so the wrapper itself is compiled and callable).
fn collect_extern_fn_names(items: &[Spanned<Item>]) -> HashSet<String> {
    items
        .iter()
        .filter_map(|(item, _)| {
            if let Item::ExternBlock(block) = item {
                Some(block.functions.iter().map(|f| f.name.to_string()))
            } else {
                None
            }
        })
        .flatten()
        .collect()
}

/// Extract all type information from a parsed `.hew` program.
fn extract_module_info(items: &[Spanned<Item>], module_short: &str) -> ModuleInfo {
    let mut info = ModuleInfo {
        source_path: None,
        source_items: std::sync::Arc::default(),
        functions: Vec::new(),
        clean_names: Vec::new(),
        handle_types: Vec::new(),
        handle_methods: Vec::new(),
        drop_types: Vec::new(),
        resource_wrapper_types: Vec::new(),
        drop_funcs: Vec::new(),
        unsupported_type_signatures: Vec::new(),
    };

    // Pre-collect every extern (C-ABI) function name declared in the module.
    // A pub wrapper may only be collapsed to its inner callee — the trivial
    // pass-through optimization in `clean_names` — when that callee is an extern
    // C symbol that exists at link time. A wrapper forwarding to a same-module
    // *Hew* helper (e.g. `pub fn encode(s) { encode_impl(s) }`) must instead map
    // to itself so the wrapper is compiled and called by its qualified name;
    // collapsing to the private helper's bare name yields an unresolvable callee
    // at the importer's call site.
    let extern_fn_names = collect_extern_fn_names(items);
    let resource_type_names = collect_resource_type_names(items, module_short);
    let wrapper_resource_fields = collect_wrapper_resource_fields(items, module_short);
    info.resource_wrapper_types = wrapper_resource_fields.keys().cloned().collect();

    for (item, _span) in items {
        match item {
            Item::ExternBlock(block) => {
                for func in &block.functions {
                    let (params, return_type) = extern_fn_sig(func, module_short);
                    if signature_contains_registry_error_type(&params, &return_type) {
                        info.unsupported_type_signatures
                            .push(format!("extern function `{}`", func.name));
                    }
                    info.functions.push(CFunction {
                        name: func.name.to_string(),
                        params,
                        return_type,
                    });
                }
            }
            // A fieldless struct is an opaque handle only when its own
            // `#[opaque]` attribute says so. A fieldless struct with no
            // attribute (`pub type Location {}` in `std/builtins.hew`, a
            // compiler-intrinsic type with its own §1.1 builtin-table row) is
            // an ordinary value type; treating "fieldless" alone as "opaque"
            // made `ClassDeclarations::declared_type` see `is_opaque: true`
            // for these compiler intrinsics too (via `ModuleRegistry::
            // is_handle_type`) - a false fact about the declaration even
            // though it happens not to change §1.1's verdict today (an
            // opaque and a non-opaque fieldless declaration both class
            // `BitCopy`).
            // Enums (including fieldless enums) are real value types and must
            // not be lowered as handles when imported from stdlib Hew modules.
            Item::TypeDecl(td) => {
                let qualified = format!("{module_short}.{}", td.name);
                if td.resource_marker == ResourceMarker::Resource {
                    info.drop_types.push(qualified.clone());
                }
                let has_fields = td
                    .body
                    .iter()
                    .any(|b| matches!(b, TypeBodyItem::Field { .. }));
                if td.kind == TypeDeclKind::Struct && !has_fields && td.is_opaque {
                    info.handle_types.push(qualified);
                }
            }
            Item::Function(fn_decl) if fn_decl.visibility.is_pub() => {
                assert_source_function_signature(fn_decl);

                // Clean name mapping: use the inner call target only for trivial
                // pass-through wrappers that forward to an extern C symbol with
                // the same arity. Non-trivial wrappers (different arg count, e.g.
                // `setup()` calling `hew_log_set_level(2)`) AND wrappers that
                // forward to a same-module Hew helper (e.g. `encode()` calling
                // `encode_impl()`) use identity mapping so the wrapper Hew
                // function is compiled and called by its qualified name. A Hew
                // helper is private to the module: collapsing the public wrapper
                // onto it produces a callee the importer cannot resolve.
                let c_target = if let Some((target, call_arg_count)) =
                    extract_call_target(&fn_decl.body)
                {
                    if call_arg_count == fn_decl.params.len() && extern_fn_names.contains(&target) {
                        target
                    } else {
                        fn_decl.name.to_string()
                    }
                } else {
                    fn_decl.name.to_string()
                };
                info.clean_names.push((fn_decl.name.to_string(), c_target));
            }
            Item::Impl(impl_decl) => {
                extract_impl_info(
                    impl_decl,
                    module_short,
                    &mut info,
                    &resource_type_names,
                    &wrapper_resource_fields,
                    &extern_fn_names,
                );
            }
            _ => {}
        }
    }

    info
}

/// Collect the fully-qualified names of every `#[resource]` type declared in
/// the module (e.g. `process.Child`). Used to recognize inherent `close`
/// methods on resource handles when scanning `impl` blocks.
fn collect_resource_type_names(items: &[Spanned<Item>], module_short: &str) -> HashSet<String> {
    items
        .iter()
        .filter_map(|(item, _)| {
            if let Item::TypeDecl(td) = item {
                (td.resource_marker == ResourceMarker::Resource)
                    .then(|| format!("{module_short}.{}", td.name))
            } else {
                None
            }
        })
        .collect()
}

/// Map every `#[resource]` type that carries fields (e.g.
/// `regex.Pattern { handle: PatternHandle }`) — a handle *wrapper*, as opposed to
/// a fieldless `#[resource] #[opaque]` handle (`process.Child`) — to its declared
/// field names. A wrapper is not itself a handle type, so its methods forward the
/// inner handle field and are safe to register in the handle-method table; the
/// field-name set constrains which `self.<field>` accesses count as a forward.
fn collect_wrapper_resource_fields(
    items: &[Spanned<Item>],
    module_short: &str,
) -> HashMap<String, HashSet<String>> {
    items
        .iter()
        .filter_map(|(item, _)| {
            let Item::TypeDecl(td) = item else {
                return None;
            };
            let field_names: HashSet<String> = td
                .body
                .iter()
                .filter_map(|b| match b {
                    TypeBodyItem::Field { name, .. } => Some(name.to_string()),
                    TypeBodyItem::Variant(_) => None,
                })
                .collect();
            (td.resource_marker == ResourceMarker::Resource && !field_names.is_empty())
                .then(|| (format!("{module_short}.{}", td.name), field_names))
        })
        .collect()
}

/// Resolve an `impl` block's target type to its fully-qualified name,
/// prefixing the module short name when the target is unqualified.
fn qualified_impl_type_name(impl_decl: &ImplDecl, module_short: &str) -> Option<String> {
    match &impl_decl.target_type.0 {
        TypeExpr::Named {
            path: named_path, ..
        } => {
            let name = &named_path.to_string();
            if name.contains('.') {
                Some(name.clone())
            } else {
                Some(format!("{module_short}.{name}"))
            }
        }
        _ => None,
    }
}

/// Extract resource/drop metadata from an `impl` block: inherent `close`
/// methods on `#[resource]` handles and the legacy `impl Drop` fallback,
/// then delegate handle-method extraction.
fn extract_impl_info(
    impl_decl: &ImplDecl,
    module_short: &str,
    info: &mut ModuleInfo,
    resource_type_names: &HashSet<String>,
    wrapper_resource_fields: &HashMap<String, HashSet<String>>,
    extern_fn_names: &HashSet<String>,
) {
    let impl_type_name = qualified_impl_type_name(impl_decl, module_short);
    // Detect `#[resource] type T` + `impl T { fn close(...) { ... } }`:
    // collect the C cleanup function for old registry consumers that
    // still query the drop-func table for owned handles.
    if impl_decl.trait_bound.is_none() {
        if let Some(qualified) = impl_type_name.as_ref() {
            if resource_type_names.contains(qualified) {
                if let Some(close_method) = impl_decl
                    .methods
                    .iter()
                    .find(|m| m.name == Ident::new("close"))
                {
                    if let Some((c_func, _)) = extract_call_target(&close_method.body) {
                        info.drop_funcs.push((qualified.clone(), c_func));
                    }
                }
            }
        }
    }
    // Legacy stdlib fallback: detect `impl Drop for T` and extract
    // the C drop function name from the `fn drop` body. User
    // programs are rejected by the checker before codegen; this path
    // only keeps older loader tests honest while stdlib migrates.
    if let Some(ref tb) = impl_decl.trait_bound {
        if tb
            .path
            .as_single()
            .is_some_and(|ident| ident.name.as_str() == "Drop")
        {
            if let Some(qualified) = impl_type_name.as_ref() {
                info.drop_types.push(qualified.clone());
                // Extract the C drop function from `fn drop { ... }`.
                if let Some(drop_method) = impl_decl
                    .methods
                    .iter()
                    .find(|m| m.name == Ident::new("drop"))
                {
                    if let Some((c_func, _)) = extract_call_target(&drop_method.body) {
                        info.drop_funcs.push((qualified.clone(), c_func));
                    }
                }
            }
        }
    }
    extract_handle_methods(
        impl_decl,
        module_short,
        info,
        resource_type_names,
        wrapper_resource_fields,
        extern_fn_names,
    );
}

/// Convert an extern function declaration to type checker types.
fn extern_fn_sig(
    func: &ExternFnDecl,
    module_short: &str,
) -> (Vec<crate::CallableParameter<RegistryTy>>, RegistryTy) {
    let params = func
        .params
        .iter()
        .map(|p| crate::CallableParameter {
            ty: type_expr_to_registry_ty_with_context(
                &p.ty.0,
                module_short,
                TypeConversionContext::ExternSignature,
            ),
            ownership: crate::ParameterOwnership::from_consume(p.is_consume),
        })
        .collect();

    let ret = func.return_type.as_ref().map_or(RegistryTy::UNIT, |rt| {
        type_expr_to_registry_ty_with_context(
            &rt.0,
            module_short,
            TypeConversionContext::ExternSignature,
        )
    });

    (params, ret)
}

/// Borrow nodes belong only to extern signatures, never ordinary Hew declarations.
fn assert_source_function_signature(func: &FnDecl) {
    assert!(
        func.params
            .iter()
            .all(|param| !type_expr_contains_borrow(&param.ty.0))
            && func
                .return_type
                .as_ref()
                .is_none_or(|ret| !type_expr_contains_borrow(&ret.0)),
        "borrow type reached a non-extern stdlib signature"
    );
}

fn type_expr_contains_borrow(type_expr: &TypeExpr) -> bool {
    match type_expr {
        TypeExpr::Borrow(_) => true,
        TypeExpr::Named { type_args, .. } => type_args
            .as_deref()
            .is_some_and(|args| args.iter().any(|arg| type_expr_contains_borrow(&arg.0))),
        TypeExpr::QualifiedAssocPath(path) => path
            .type_exprs()
            .any(|(ty, _)| type_expr_contains_borrow(ty)),
        TypeExpr::Result { ok, err }
        | TypeExpr::Fallible {
            success: ok,
            error: err,
        } => type_expr_contains_borrow(&ok.0) || type_expr_contains_borrow(&err.0),
        TypeExpr::Option(inner) | TypeExpr::Slice(inner) => type_expr_contains_borrow(&inner.0),
        TypeExpr::Tuple(elements) => elements
            .iter()
            .any(|element| type_expr_contains_borrow(&element.0)),
        TypeExpr::Array { element, .. } => type_expr_contains_borrow(&element.0),
        TypeExpr::Function {
            params,
            return_type,
            ..
        } => {
            params
                .iter()
                .any(|param| type_expr_contains_borrow(&param.ty.0))
                || type_expr_contains_borrow(&return_type.0)
        }
        TypeExpr::ActorFn {
            params,
            return_type,
        } => {
            params
                .iter()
                .any(|param| type_expr_contains_borrow(&param.0))
                || type_expr_contains_borrow(&return_type.0)
        }
        TypeExpr::Pointer { pointee, .. } => type_expr_contains_borrow(&pointee.0),
        TypeExpr::TraitObject(bounds) => bounds.iter().any(|bound| {
            bound
                .type_args
                .as_deref()
                .is_some_and(|args| args.iter().any(|arg| type_expr_contains_borrow(&arg.0)))
                || bound
                    .assoc_type_bindings
                    .iter()
                    .any(|binding| type_expr_contains_borrow(&binding.ty.0))
        }),
        TypeExpr::Infer => false,
    }
}

/// Convert a Hew type expression to the type checker's `Ty`.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum TypeConversionContext {
    Ordinary,
    ExternSignature,
}

fn type_expr_to_registry_ty(texpr: &TypeExpr, module_short: &str) -> RegistryTy {
    type_expr_to_registry_ty_with_context(texpr, module_short, TypeConversionContext::Ordinary)
}

#[allow(
    clippy::too_many_lines,
    reason = "type mapping covers all primitive and generic variants"
)]
fn type_expr_to_registry_ty_with_context(
    texpr: &TypeExpr,
    module_short: &str,
    context: TypeConversionContext,
) -> RegistryTy {
    match texpr {
        TypeExpr::Named {
            path: named_path,
            type_args,
        } => {
            let name = &named_path.to_string();
            // Primitive types never take type args; delegate entirely to the
            // canonical primitive table so names like `string`, `bool`, `char`,
            // `bytes`, `duration`, `isize`, `usize` are recognized instead of
            // falling through to module-qualification.
            let has_args = type_args.as_ref().is_some_and(|a| !a.is_empty());
            if !has_args {
                if let Some(prim) = Ty::from_name(name.as_str()) {
                    return RegistryTy::Ty(prim);
                }
            }
            match name.as_str() {
                "Option" => {
                    if let Some(args) = type_args {
                        if let Some(first) = args.first() {
                            return RegistryTy::option(type_expr_to_registry_ty_with_context(
                                &first.0,
                                module_short,
                                context,
                            ));
                        }
                    }
                    RegistryTy::builtin(BuiltinType::Option, vec![])
                }
                "Result" => {
                    if let Some(args) = type_args {
                        if args.len() >= 2 {
                            return RegistryTy::result(
                                type_expr_to_registry_ty_with_context(
                                    &args[0].0,
                                    module_short,
                                    context,
                                ),
                                type_expr_to_registry_ty_with_context(
                                    &args[1].0,
                                    module_short,
                                    context,
                                ),
                            );
                        }
                    }
                    RegistryTy::builtin(BuiltinType::Result, vec![])
                }
                // Canonical named builtins — do NOT module-qualify.
                other => {
                    let args = type_args
                        .as_ref()
                        .map(|a| {
                            a.iter()
                                .map(|(te, _)| {
                                    type_expr_to_registry_ty_with_context(te, module_short, context)
                                })
                                .collect()
                        })
                        .unwrap_or_default();
                    if let Some(builtin) = lookup_builtin_type(other) {
                        RegistryTy::builtin(builtin, args)
                    } else if other.contains('.') {
                        // Qualified handle type like "value.Value"
                        RegistryTy::named(other, args)
                    } else {
                        // Unqualified type name — qualify with module short name
                        RegistryTy::named(format!("{module_short}.{other}"), args)
                    }
                }
            }
        }
        TypeExpr::Option(inner) => RegistryTy::option(type_expr_to_registry_ty_with_context(
            &inner.0,
            module_short,
            context,
        )),
        TypeExpr::Result { ok, err }
        | TypeExpr::Fallible {
            success: ok,
            error: err,
        } => RegistryTy::result(
            type_expr_to_registry_ty_with_context(&ok.0, module_short, context),
            type_expr_to_registry_ty_with_context(&err.0, module_short, context),
        ),
        TypeExpr::Tuple(elems) if elems.is_empty() => RegistryTy::UNIT,
        TypeExpr::Tuple(elems) => RegistryTy::Tuple(
            elems
                .iter()
                .map(|(te, _)| type_expr_to_registry_ty_with_context(te, module_short, context))
                .collect(),
        ),
        TypeExpr::Array { element, size } => RegistryTy::Array {
            element: Box::new(type_expr_to_registry_ty_with_context(
                &element.0,
                module_short,
                context,
            )),
            size: *size,
        },
        TypeExpr::Slice(element) => RegistryTy::builtin(
            BuiltinType::Vec,
            vec![type_expr_to_registry_ty_with_context(
                &element.0,
                module_short,
                context,
            )],
        ),
        // Quantified annotations, qualified associated paths, and dyn trait objects
        // require binders / resolution from source registration.
        TypeExpr::Infer
        | TypeExpr::Function {
            type_params: Some(_),
            ..
        }
        | TypeExpr::QualifiedAssocPath(_)
        | TypeExpr::TraitObject(_) => RegistryTy::Ty(Ty::Error),
        TypeExpr::ActorFn {
            params,
            return_type,
        } => {
            let resolved: Vec<RegistryTy> = params
                .iter()
                .map(|(te, _)| type_expr_to_registry_ty_with_context(te, module_short, context))
                .collect();
            let msg = match resolved.len() {
                0 => RegistryTy::Tuple(Vec::new()),
                1 => resolved
                    .into_iter()
                    .next()
                    .unwrap_or(RegistryTy::Ty(Ty::Error)),
                _ => RegistryTy::Tuple(resolved),
            };
            RegistryTy::ActorFn {
                msg: Box::new(msg),
                ret: Box::new(type_expr_to_registry_ty_with_context(
                    &return_type.0,
                    module_short,
                    context,
                )),
            }
        }
        TypeExpr::Function {
            capabilities,
            type_params: None,
            params,
            return_type,
        } => RegistryTy::Function {
            capabilities: *capabilities,
            params: params
                .iter()
                .map(|parameter| {
                    parameter.map(|(te, _)| {
                        type_expr_to_registry_ty_with_context(te, module_short, context)
                    })
                })
                .collect(),
            ret: Box::new(type_expr_to_registry_ty_with_context(
                &return_type.0,
                module_short,
                context,
            )),
        },
        TypeExpr::Pointer {
            is_mutable,
            pointee,
        } => RegistryTy::Pointer {
            is_mutable: *is_mutable,
            pointee: Box::new(type_expr_to_registry_ty_with_context(
                &pointee.0,
                module_short,
                context,
            )),
        },
        TypeExpr::Borrow(inner) if context == TypeConversionContext::ExternSignature => {
            RegistryTy::Borrow {
                pointee: Box::new(type_expr_to_registry_ty_with_context(
                    &inner.0,
                    module_short,
                    context,
                )),
            }
        }
        TypeExpr::Borrow(_) => {
            panic!("borrow type reached a non-extern stdlib signature")
        }
    }
}

/// Extract the C function name and argument count from a wrapper function's body.
///
/// Looks for a simple call expression like `hew_data_parse(s)` in the
/// function body and returns `(callee_name, arg_count)`.
///
/// Only matches truly trivial pass-through bodies: a single call expression
/// with no preceding statements. Bodies like `let ext = f(x); g(ext)` are
/// NOT trivial — the prior statements transform the data before the call.
fn extract_call_target(body: &Block) -> Option<(String, usize)> {
    // Check trailing expression — but only if there are no preceding
    // statements. A body with statements before the trailing expr is doing
    // real work, not just forwarding to a C function.
    if let Some(trailing) = &body.trailing_expr {
        if body.stmts.is_empty() {
            return call_target_from_expr(&trailing.0);
        }
        return None;
    }

    // Check last statement — only when it's the sole statement.
    if body.stmts.len() == 1 {
        if let Some((Stmt::Expression(expr) | Stmt::Return(Some(expr)), _)) = body.stmts.last() {
            return call_target_from_expr(&expr.0);
        }
    }

    None
}

/// Extract the callee name and argument count from a call expression.
fn call_target_from_expr(expr: &Expr) -> Option<(String, usize)> {
    hew_parser::stack::ensure_sufficient_stack(|| call_target_from_expr_inner(expr))
}

fn call_target_from_expr_inner(expr: &Expr) -> Option<(String, usize)> {
    match expr {
        Expr::Call { function, args, .. } => {
            if let Expr::Ident(name) = &function.0 {
                // Only treat as a simple C shim if every argument is a direct
                // identifier — or an identifier wrapped in an ABI-width cast
                // like `port as i32`. The cast form preserves arity and the
                // argument's identity; it is used at the stdlib `int` → C-ABI
                // narrowing seam (INTERNAL-ABI). A compound body such as
                // `encode(hew_tcp_read(conn))` must NOT be
                // registered as a single-step C pass-through, because the
                // enricher would then rewrite `conn.read_string()` to
                // `encode(conn)` — dropping the inner call and
                // passing an i32 fd where bytes are expected.
                let all_direct = args.iter().all(|arg| is_pass_through_arg(&arg.expr().0));
                if all_direct {
                    return Some((name.to_string(), args.len()));
                }
                return None;
            }
            None
        }
        // Handle blocks or unsafe blocks that wrap a call
        Expr::Block(block) => extract_call_target(block),
        Expr::UnsafeBlock(block) => extract_call_target(block),
        Expr::Cast { expr, .. } => call_target_from_expr(&expr.0),
        _ => None,
    }
}

/// True for expressions that a stdlib C-shim may pass through unchanged:
/// a direct parameter identifier, or that identifier wrapped in a single
/// ABI-width cast (`ident as T`).
fn is_pass_through_arg(expr: &Expr) -> bool {
    match expr {
        Expr::Ident(_) => true,
        Expr::Cast { expr, .. } => matches!(expr.0, Expr::Ident(_)),
        _ => false,
    }
}

/// Metadata a resource-wrapper method needs before its body counts as a genuine
/// `self.<field>`-to-extern forward: the receiver parameter's name, the
/// wrapper's simple type name (for the clone idiom's struct literal), the
/// wrapper's declared field names, and the module's extern C symbols.
struct WrapperForward<'a> {
    receiver: &'a str,
    wrapper_simple_name: &'a str,
    field_names: &'a HashSet<String>,
    extern_fn_names: &'a HashSet<String>,
}

impl WrapperForward<'_> {
    /// True for `self.<handle_field>` — the receiver identifier followed by one
    /// of the wrapper's own declared fields. Rejects a field access on any other
    /// binding or a field the wrapper does not declare.
    fn is_receiver_handle_field(&self, object: &Expr, field: &str) -> bool {
        matches!(object, Expr::Ident(id) if id.name.as_str() == self.receiver)
            && self.field_names.contains(field)
    }
}

/// Recognize a `#[resource]` handle-wrapper method body and return the forwarded
/// C symbol + argument count.
///
/// Complements [`extract_call_target`] for the `#[resource] T { handle: H }`
/// idiom. A borrowing method on such a wrapper cannot pass the resource itself
/// across the FFI boundary (`E_BOUNDARY_RESOURCE_MUST_CONSUME`); instead it
/// forwards the inner non-resource handle field, either directly
/// (`hew_foo(self.handle, ...rest)`) or through the wrapper-constructing clone
/// idiom (`T { handle: hew_foo(self.handle, ...) }`), where the remaining args
/// are plain pass-throughs. The forward is validated against the wrapper's own
/// receiver, declared field, and type, and the callee must be one of the
/// module's extern symbols — so a body that calls a Hew helper, reads some other
/// binding's field, or builds an unrelated record is not accepted. Only ever
/// called for resource wrappers, so the returned symbol never feeds a
/// handle-method rewrite (that path is gated on `is_handle_type`, false for a
/// fielded wrapper); it supplies the checker's imported-method signature
/// fallback alone.
fn extract_handle_forwarding_target(body: &Block, ctx: &WrapperForward) -> Option<(String, usize)> {
    if let Some(trailing) = &body.trailing_expr {
        if body.stmts.is_empty() {
            return handle_forwarding_call_from_expr(&trailing.0, ctx);
        }
        return None;
    }
    if body.stmts.len() == 1 {
        if let Some((Stmt::Expression(expr) | Stmt::Return(Some(expr)), _)) = body.stmts.last() {
            return handle_forwarding_call_from_expr(&expr.0, ctx);
        }
    }
    None
}

/// Recognize a fielded resource-wrapper forward guarded by one early return.
///
/// A validation guard makes the method non-trivial, so it must not be collapsed
/// into a direct handle-method rewrite: the real impl body has to run the guard.
/// This accepts only `if condition { return ...; }` or
/// `if condition { panic(...); }` followed by the same validated
/// `self.<field>` extern forward that
/// [`extract_handle_forwarding_target`] accepts. Any additional guard statement,
/// else branch, or non-forwarding tail remains unregistered.
fn extract_guarded_handle_forwarding_target(
    body: &Block,
    ctx: &WrapperForward,
) -> Option<(String, usize)> {
    let [(
        Stmt::If {
            then_block,
            else_block: None,
            ..
        },
        _,
    )] = body.stmts.as_slice()
    else {
        return None;
    };
    if !is_immediate_terminating_guard(then_block) {
        return None;
    }
    let trailing = body.trailing_expr.as_ref()?;
    handle_forwarding_call_from_expr(&trailing.0, ctx)
}

/// True when a guard block has one terminating statement and cannot fall through
/// to the extern forward. `panic` is the only non-returning call accepted here;
/// broadening this to arbitrary calls would hide non-trivial wrapper bodies.
fn is_immediate_terminating_guard(block: &Block) -> bool {
    if block.trailing_expr.is_some() {
        return false;
    }
    match block.stmts.as_slice() {
        [(Stmt::Return(_), _)] => true,
        [(Stmt::Expression((Expr::Call { function, .. }, _)), _)] => {
            matches!(&function.0, Expr::Ident(name) if name.name.as_str() == "panic")
        }
        _ => false,
    }
}

/// Find a handle-forwarding extern call in a wrapper method's tail expression,
/// peeling `unsafe`/block/cast wrappers and the wrapper-constructing clone
/// literal. A call qualifies when the callee is one of the module's extern
/// symbols, every argument is either a plain pass-through (`is_pass_through_arg`)
/// or the receiver's own declared field (`self.handle`), and at least one
/// argument is such a field access. The clone idiom is accepted only when it
/// constructs the *same* wrapper type and initializes one of its declared fields
/// with such a forward.
fn handle_forwarding_call_from_expr(expr: &Expr, ctx: &WrapperForward) -> Option<(String, usize)> {
    hew_parser::stack::ensure_sufficient_stack(|| handle_forwarding_call_from_expr_inner(expr, ctx))
}

fn handle_forwarding_call_from_expr_inner(
    expr: &Expr,
    ctx: &WrapperForward,
) -> Option<(String, usize)> {
    match expr {
        Expr::Call { function, args, .. } => {
            let Expr::Ident(name) = &function.0 else {
                return None;
            };
            if !ctx.extern_fn_names.contains(name.name.as_str()) {
                return None;
            }
            let mut forwards_handle_field = false;
            for arg in args {
                match &arg.expr().0 {
                    Expr::FieldAccess { object, field }
                        if ctx.is_receiver_handle_field(&object.0, field.0.name.as_str()) =>
                    {
                        forwards_handle_field = true;
                    }
                    e if is_pass_through_arg(e) => {}
                    _ => return None,
                }
            }
            forwards_handle_field.then(|| (name.to_string(), args.len()))
        }
        Expr::Block(block) => extract_handle_forwarding_target(block, ctx),
        Expr::UnsafeBlock(block) => extract_handle_forwarding_target(block, ctx),
        Expr::Cast { expr, .. } => handle_forwarding_call_from_expr(&expr.0, ctx),
        Expr::StructInit {
            path,
            fields,
            base: None,
            ..
        } if path.to_string() == ctx.wrapper_simple_name => {
            fields.iter().find_map(|(field_name, value)| {
                ctx.field_names
                    .contains(field_name.name.as_str())
                    .then(|| handle_forwarding_call_from_expr(&value.0, ctx))
                    .flatten()
            })
        }
        _ => None,
    }
}

/// Recognize an opaque-handle method that returns a resource wrapper around an
/// extern call, e.g. `Request { handle: hew_http_server_recv(server) }`.
fn extract_wrapper_constructor_target(
    body: &Block,
    wrapper_simple_name: &str,
    field_names: &HashSet<String>,
    extern_fn_names: &HashSet<String>,
) -> Option<(String, usize)> {
    if let Some(trailing) = &body.trailing_expr {
        if body.stmts.is_empty() {
            return wrapper_constructor_call_from_expr(
                &trailing.0,
                wrapper_simple_name,
                field_names,
                extern_fn_names,
            );
        }
        return None;
    }
    if body.stmts.len() == 1 {
        if let Some((Stmt::Expression(expr) | Stmt::Return(Some(expr)), _)) = body.stmts.last() {
            return wrapper_constructor_call_from_expr(
                &expr.0,
                wrapper_simple_name,
                field_names,
                extern_fn_names,
            );
        }
    }
    None
}

fn wrapper_constructor_call_from_expr(
    expr: &Expr,
    wrapper_simple_name: &str,
    field_names: &HashSet<String>,
    extern_fn_names: &HashSet<String>,
) -> Option<(String, usize)> {
    hew_parser::stack::ensure_sufficient_stack(|| {
        wrapper_constructor_call_from_expr_inner(
            expr,
            wrapper_simple_name,
            field_names,
            extern_fn_names,
        )
    })
}

fn wrapper_constructor_call_from_expr_inner(
    expr: &Expr,
    wrapper_simple_name: &str,
    field_names: &HashSet<String>,
    extern_fn_names: &HashSet<String>,
) -> Option<(String, usize)> {
    match expr {
        Expr::Block(block) => extract_wrapper_constructor_target(
            block,
            wrapper_simple_name,
            field_names,
            extern_fn_names,
        ),
        Expr::UnsafeBlock(block) => extract_wrapper_constructor_target(
            block,
            wrapper_simple_name,
            field_names,
            extern_fn_names,
        ),
        Expr::Cast { expr, .. } => wrapper_constructor_call_from_expr(
            &expr.0,
            wrapper_simple_name,
            field_names,
            extern_fn_names,
        ),
        Expr::StructInit {
            path,
            fields,
            base: None,
            ..
        } if path
            .last()
            .is_some_and(|ident| ident.name.as_str() == wrapper_simple_name)
            && fields.len() == 1
            && field_names.len() == 1 =>
        {
            let (field_name, value) = fields.first()?;
            if !field_names.contains(field_name.name.as_str()) {
                return None;
            }
            call_target_from_expr(&value.0)
                .filter(|(c_symbol, _)| extern_fn_names.contains(c_symbol))
        }
        _ => None,
    }
}

/// Extract handle method → C symbol mappings from an `impl` block.
///
/// For `impl FooMethods for Foo { fn bar(self: Foo) { hew_foo_bar(self); } }`,
/// produces `(("module.Foo", "bar"), "hew_foo_bar")`.
fn extract_handle_methods(
    impl_decl: &ImplDecl,
    module_short: &str,
    info: &mut ModuleInfo,
    resource_type_names: &HashSet<String>,
    wrapper_resource_fields: &HashMap<String, HashSet<String>>,
    extern_fn_names: &HashSet<String>,
) {
    let type_name = match &impl_decl.target_type.0 {
        TypeExpr::Named {
            path: named_path, ..
        } => {
            let name = &named_path.to_string();
            if name.contains('.') {
                name.clone()
            } else {
                format!("{module_short}.{name}")
            }
        }
        _ => return,
    };

    // A fielded `#[resource] T { handle: H }` wrapper (e.g. regex.Pattern) maps to
    // its declared field names. Its methods forward the inner handle field across
    // the FFI boundary rather than the resource itself; it is NOT a handle type,
    // so nothing it registers can feed the `is_handle_type`-gated rewrite.
    let wrapper_field_names = wrapper_resource_fields.get(&type_name);
    let is_resource_wrapper = wrapper_field_names.is_some();
    let wrapper_simple_name = crate::short_name(&type_name);

    for method in &impl_decl.methods {
        // A fieldless `#[resource]` handle's inherent `close` must be visible
        // for imported signature resolution. It deliberately dispatches
        // through that authored impl below rather than rewriting straight to
        // the extracted C symbol: the inherent body is the one exact close
        // ritual HIR/MIR registers for scope, crash, cancel and suspend drops.
        // Sending it through the raw handle rewrite would lose the resource
        // consume intent and create a second, disconnected close authority.
        let inherent_resource_close = method.name == Ident::new("close")
            && resource_type_names.contains(&type_name)
            && !is_resource_wrapper
            && impl_decl.trait_bound.is_none();
        // A trivial C shim forwards `self` directly (`hew_foo(self, ...)`). A
        // `#[resource] T { handle: H }` wrapper cannot: a borrowing method may
        // not pass the resource itself across the FFI boundary
        // (`E_BOUNDARY_RESOURCE_MUST_CONSUME`), so it forwards the inner
        // non-resource handle field (`hew_foo(self.handle, ...)`). Recognize that
        // shape — validated against the receiver, the wrapper's declared field,
        // and the module's extern set — so wrapper methods register into the
        // handle-method table the importer's checker resolves against. Scoped
        // here — the shared `is_pass_through_arg` predicate (which also drives
        // `clean_names` and drop-func extraction) is left untouched. Skip the
        // `self` parameter when matching — it's not part of the call.
        let returned_wrapper = method.return_type.as_ref().and_then(|return_type| {
            let TypeExpr::Named { path, .. } = &return_type.0 else {
                return None;
            };
            let name = &path.to_string();
            let qualified = if name.contains('.') {
                name.clone()
            } else {
                format!("{module_short}.{name}")
            };
            wrapper_resource_fields
                .get(&qualified)
                .zip(path.last())
                .map(|(field_names, leaf)| (leaf.name.as_str(), field_names))
        });
        let extracted = extract_call_target(&method.body)
            .map(|target| (target, false))
            .or_else(|| {
                let (returned_wrapper_name, returned_wrapper_fields) = returned_wrapper?;
                extract_wrapper_constructor_target(
                    &method.body,
                    returned_wrapper_name,
                    returned_wrapper_fields,
                    extern_fn_names,
                )
                .map(|target| (target, true))
            })
            .or_else(|| {
                let field_names = wrapper_field_names?;
                let receiver = method.params.first()?.name.name.as_str();
                let ctx = WrapperForward {
                    receiver,
                    wrapper_simple_name,
                    field_names,
                    extern_fn_names,
                };
                extract_guarded_handle_forwarding_target(&method.body, &ctx)
                    .map(|target| (target, true))
            })
            .or_else(|| {
                let field_names = wrapper_field_names?;
                let receiver = method.params.first()?.name.name.as_str();
                let ctx = WrapperForward {
                    receiver,
                    wrapper_simple_name,
                    field_names,
                    extern_fn_names,
                };
                extract_handle_forwarding_target(&method.body, &ctx).map(|target| (target, true))
            })
            // Authoritative extern gate for BOTH extraction paths: a handle
            // method is a thin FFI shim, so its forwarded callee must be an
            // extern C symbol. This also closes the older bare-identifier path
            // (`extract_call_target` does not check extern membership itself) —
            // a body like `helper(self)` calling a same-module Hew helper must
            // not register as a C-backed method.
            .filter(|((c_symbol, _), _)| extern_fn_names.contains(c_symbol));
        if let Some(((c_symbol, _arg_count), dispatch_through_impl)) = extracted {
            let params = method
                .params
                .iter()
                .skip(1)
                .map(|param| crate::CallableParameter {
                    ty: type_expr_to_registry_ty(&param.ty.0, module_short),
                    ownership: crate::ParameterOwnership::from_consume(param.is_consume),
                })
                .collect();
            let return_type = method.return_type.as_ref().map_or(RegistryTy::UNIT, |rt| {
                type_expr_to_registry_ty(&rt.0, module_short)
            });
            info.handle_methods.push(HandleMethod {
                type_name: type_name.clone(),
                method_name: method.name.to_string(),
                c_symbol,
                params,
                return_type,
                // Resource methods keep their authored conversions and
                // suspension boundaries; the extern inside the body has the
                // exact runtime ABI signature.
                dispatch_through_impl: dispatch_through_impl
                    || inherent_resource_close
                    || resource_type_names.contains(&type_name),
            });
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::fs;
    use std::time::{SystemTime, UNIX_EPOCH};

    fn test_root() -> PathBuf {
        // Tests run from the workspace root
        PathBuf::from(env!("CARGO_MANIFEST_DIR"))
            .ancestors()
            .nth(2)
            .unwrap()
            .to_path_buf()
    }

    struct TestDir {
        root: PathBuf,
    }

    impl TestDir {
        fn new(prefix: &str) -> Self {
            let unique = SystemTime::now()
                .duration_since(UNIX_EPOCH)
                .unwrap()
                .as_nanos();
            let root = PathBuf::from(env!("CARGO_MANIFEST_DIR"))
                .ancestors()
                .nth(2)
                .unwrap()
                .join("target/test-workdirs")
                .join(format!("{prefix}-{}-{unique}", std::process::id()));
            fs::create_dir_all(&root).unwrap();
            Self { root }
        }
    }

    impl Drop for TestDir {
        fn drop(&mut self) {
            let _ = fs::remove_dir_all(&self.root);
        }
    }

    #[test]
    fn extracted_extern_signatures_preserve_consuming_parameters() {
        let parsed = parse("extern \"C\" { fn take(consume value: Packet, callback: fn(consume Packet) -> Packet) -> Packet; }");
        assert!(parsed.errors.is_empty(), "{:?}", parsed.errors);
        let info = extract_module_info(&parsed.program.items, "owned");
        let [function] = info.functions.as_slice() else {
            panic!("one extern function")
        };
        assert_eq!(
            function.params[0].ownership,
            crate::ParameterOwnership::Consume
        );
        assert_eq!(
            function.params[1].ownership,
            crate::ParameterOwnership::Borrow
        );
        let RegistryTy::Function { params, .. } = &function.params[1].ty else {
            panic!("callback")
        };
        assert_eq!(params[0].ownership, crate::ParameterOwnership::Consume);
    }

    #[test]
    fn resolve_encoding_json() {
        let path = resolve_hew_path("std::encoding::json", &test_root());
        assert!(path.is_some(), "should find std/encoding/json/json.hew");
        assert!(
            path.unwrap().ends_with("std/encoding/json/json.hew"),
            "should use package-directory form"
        );
    }

    #[test]
    fn resolve_flat_fs() {
        let path = resolve_hew_path("std::fs", &test_root());
        assert!(path.is_some(), "should find std/fs.hew");
        assert!(
            path.unwrap().ends_with("std/fs.hew"),
            "should use flat form"
        );
    }

    #[test]
    fn load_value_module() {
        let info = load_module("std::encoding::value", &test_root());
        assert!(info.is_some(), "should load value module");
        let info = info.unwrap();

        // Should have extern functions
        assert!(
            !info.functions.is_empty(),
            "value module should have functions"
        );

        // Should have value.Value handle type
        assert!(
            info.handle_types.contains(&"value.Value".to_string()),
            "value module should declare value.Value handle type"
        );
        assert!(
            !info.drop_types.contains(&"value.Value".to_string()),
            "value.Value uses managed value cleanup without resource registration"
        );
        assert_eq!(
            info.drop_funcs
                .iter()
                .find(|(ty, _)| ty == "value.Value")
                .map(|(_, drop_fn)| drop_fn.as_str()),
            None,
            "value.Value must not register a resource close disposer"
        );

        // Should have clean name mapping for "parse"
        let has_parse = info.clean_names.iter().any(|(clean, _)| clean == "parse");
        assert!(has_parse, "value module should have 'parse' clean name");
    }

    #[test]
    fn load_module_checked_reports_parse_error_location() {
        let dir = TestDir::new("stdlib-loader-parse-error");
        let std_dir = dir.root.join("std");
        fs::create_dir_all(&std_dir).unwrap();
        let file_path = std_dir.join("broken.hew");
        fs::write(&file_path, "pub fn broken() {\n    @\n}\n").unwrap();

        let err = load_module_checked("std::broken", &dir.root).unwrap_err();
        match err {
            ModuleError::ParseError {
                module_path,
                file_path: err_path,
                line,
                column,
                message,
            } => {
                assert_eq!(module_path, "std::broken");
                assert_eq!(err_path, file_path);
                assert_eq!((line, column), (2, 5));
                assert!(
                    !message.is_empty(),
                    "parse error should preserve the parser message"
                );
            }
            ModuleError::NotFound { .. } => panic!("expected ParseError, got NotFound"),
        }
    }

    #[test]
    fn load_semaphore_module() {
        let info = load_module("std::semaphore", &test_root());
        assert!(info.is_some(), "should load semaphore module");
        let info = info.unwrap();

        // The public resource is a fielded wrapper around the opaque handle.
        assert!(
            info.handle_types
                .contains(&"semaphore.SemaphoreHandle".to_string()),
            "semaphore module should declare SemaphoreHandle"
        );
        assert!(
            !info
                .handle_types
                .contains(&"semaphore.Semaphore".to_string()),
            "semaphore.Semaphore is a resource wrapper, not an opaque handle"
        );
        assert!(
            info.resource_wrapper_types
                .contains(&"semaphore.Semaphore".to_string()),
            "semaphore module should register the Semaphore resource wrapper"
        );

        // Should have handle methods
        let has_acquire = info
            .handle_methods
            .iter()
            .any(|m| m.type_name == "semaphore.Semaphore" && m.method_name == "acquire");
        assert!(
            has_acquire,
            "semaphore.Semaphore should have acquire method"
        );

        // Should have "new" clean name
        let has_new = info.clean_names.iter().any(|(clean, _)| clean == "new");
        assert!(has_new, "semaphore module should have 'new' clean name");
    }

    #[test]
    fn imported_http_response_methods_preserve_result_signatures() {
        let parsed = parse(
            r#"
            import std.net;
            import std.net.http.server as http;
            fn reply(consume full: http.Request, consume text: http.Request, consume json: http.Request, consume streamed: http.Request) {
                let _: Result<(), net.NetError> = full.respond(200, "hello", .Other("text/css"));
                let _: Result<(), net.NetError> = text.respond(200, "hello", .Text);
                let _: Result<(), net.NetError> = json.respond(200, "{}", .Json);
                let _: Result<Sink<string>, net.NetError> = streamed.respond_stream(200, .Text);
            }
            "#,
        );
        assert!(parsed.errors.is_empty(), "{:?}", parsed.errors);
        let mut checker = crate::Checker::new(crate::module_registry::ModuleRegistry::new(vec![
            test_root(),
        ]));
        let output = checker.check_program(&parsed.program);
        assert!(output.errors.is_empty(), "{:?}", output.errors);
    }

    #[test]
    fn transport_methods_use_the_same_io_error_for_all_sources() {
        let parsed = parse(
            r"
            import std.fs;
            import std.net;
            import std.process;
            import std.stream;
            fn tcp(consume conn: net.Connection) {
                let _: Result<Option<bytes>, fs.IoError> = select {
                    item from conn.recv() => item,
                    item from conn.recv(timeout: 1s) => item,
                };
                let (input, output) = conn.split();
                let _: Option<Result<bytes, fs.IoError>> = input.try_recv();
                output.finish();
            }
            fn pipes(child: process.Child) fails process.ProcessError {
                let out = child.stdout()?;
                let err = child.stderr()?;
                let _: Option<Result<bytes, fs.IoError>> = out.recv();
                let _: Option<Result<bytes, fs.IoError>> = err.recv();
            }
            fn lines(path: string) -> string fails fs.IoError {
                let input = stream.open(path)?;
                input.chunks(4).lines().collect()?
            }
            ",
        );
        assert!(parsed.errors.is_empty(), "{:?}", parsed.errors);
        let output = crate::Checker::new(crate::module_registry::ModuleRegistry::new(vec![
            test_root(),
        ]))
        .check_program(&parsed.program);
        assert!(output.errors.is_empty(), "{:?}", output.errors);
        assert_eq!(
            output
                .select_sources
                .values()
                .flatten()
                .filter(|source| matches!(
                    source,
                    crate::check::CheckedSelectSource::ConnectionReceive { .. }
                ))
                .count(),
            2
        );
    }

    #[test]
    fn imported_network_text_reads_preserve_validation_errors() {
        // `net.Connection` no longer carries its own text-read wrappers
        // (`read_string`/`try_read_string`/`ReadStringError`) — a caller
        // decodes the bytes of each successful read. A
        // QUIC stream works the same way.
        let parsed = parse(
            r"
            import std.net.quic;
            import std.encoding.utf8;
            fn quic_read(stream: quic.QUICStream) fails dyn Error {
                let _: string = utf8.decode(stream.recv()?)?;
            }
        ",
        );
        assert!(parsed.errors.is_empty(), "{:?}", parsed.errors);
        let output = crate::Checker::new(crate::module_registry::ModuleRegistry::new(vec![
            test_root(),
        ]))
        .check_program(&parsed.program);
        assert!(output.errors.is_empty(), "{:?}", output.errors);
    }

    #[test]
    fn load_net_module_skips_nontrivial_handle_wrappers() {
        let info = load_module("std::net", &test_root());
        assert!(info.is_some(), "should load net module");
        let info = info.unwrap();

        let has_close = info.handle_methods.iter().any(|m| {
            m.type_name == "net.Connection"
                && m.method_name == "close"
                && m.c_symbol == "hew_tcp_close"
        });
        assert!(
            has_close,
            "net.Connection.close should rewrite to hew_tcp_close"
        );

        // The direct receive transposes a typed stream item, and send
        // classifies write errors. Both wrappers must run in full.
        let rewrites_recv_or_send = info.handle_methods.iter().any(|m| {
            m.type_name == "net.Connection" && matches!(m.method_name.as_str(), "recv" | "send")
        });
        assert!(
            !rewrites_recv_or_send,
            "net.Connection.recv/send must retain their source-level validation and error handling"
        );
    }

    #[test]
    fn load_fs_module() {
        let info = load_module("std::fs", &test_root());
        assert!(info.is_some(), "should load fs module");
        let info = info.unwrap();
        assert!(
            !info.functions.is_empty(),
            "fs module should have extern functions"
        );
    }

    #[test]
    fn load_process_module_exposes_argv_first_surface() {
        let info = load_module("std::process", &test_root());
        assert!(info.is_some(), "should load process module");
        let info = info.unwrap();

        for name in ["run", "run_argv", "command", "start"] {
            assert!(
                info.source_items.iter().any(|(item, _)| matches!(item, Item::Function(function) if function.name.name.as_str() == name && function.visibility.is_pub())),
                "process module should expose `{name}`"
            );
        }
        assert!(
            info.drop_types.contains(&"process.Child".to_string()),
            "process module should mark process.Child as a drop type"
        );
        assert!(
            !info.handle_types.contains(&"process.Child".to_string()),
            "fielded process.Child is a resource record, not an opaque handle"
        );
        assert_eq!(
            info.drop_funcs
                .iter()
                .find(|(ty, _)| ty == "process.Child")
                .map(|(_, func)| func.as_str()),
            None,
            "fielded process.Child must dispatch drop through its source-level \
             close method rather than a direct opaque-handle drop function"
        );
    }

    #[test]
    fn load_net_and_http_handle_surface_methods_include_signatures() {
        let net_info = load_module("std::net", &test_root()).expect("should load net module");
        let close = net_info
            .handle_methods
            .iter()
            .find(|m| m.type_name == "net.Listener" && m.method_name == "close")
            .expect("net.Listener.close should be extracted");
        assert_eq!(close.c_symbol, "hew_tcp_listener_close");
        assert_eq!(
            close.params,
            Vec::<crate::CallableParameter<RegistryTy>>::new()
        );
        assert_eq!(close.return_type, RegistryTy::UNIT);
        assert!(
            close.dispatch_through_impl,
            "net.Listener.close must retain its authored inherent resource ritual; \
             importing its signature must not create a second raw-release path"
        );

        let connection_close = net_info
            .handle_methods
            .iter()
            .find(|m| m.type_name == "net.Connection" && m.method_name == "close")
            .expect("net.Connection.close should be extracted");
        assert_eq!(connection_close.c_symbol, "hew_tcp_close");
        assert!(
            connection_close.dispatch_through_impl,
            "net.Connection.close must dispatch through the sole inherent close ritual"
        );

        let http_info =
            load_module("std::net::http::server", &test_root()).expect("should load http module");
        let close = http_info
            .handle_methods
            .iter()
            .find(|m| m.type_name == "server.Request" && m.method_name == "close")
            .expect("server.Request.close should be extracted");
        assert_eq!(close.c_symbol, "hew_http_request_free");
        assert_eq!(
            close.params,
            Vec::<crate::CallableParameter<RegistryTy>>::new()
        );
        assert_eq!(close.return_type, RegistryTy::UNIT);
    }

    #[test]
    fn load_all_std_modules() {
        use crate::module_registry::ModuleRegistry;

        let root = test_root();
        let mut module_paths = Vec::new();
        discover_modules(&root.join("std"), &root, &mut module_paths);
        if root.join("ecosystem").exists() {
            discover_modules(&root.join("ecosystem"), &root, &mut module_paths);
        }

        assert!(
            !module_paths.is_empty(),
            "should discover modules under std/"
        );

        let mut registry = ModuleRegistry::new(vec![root]);
        for module_path in &module_paths {
            let result = registry.load(module_path);
            assert!(
                result.is_ok(),
                "should load module {module_path}: {:?}",
                result.err()
            );
        }

        assert!(
            module_paths.len() > 20,
            "should discover many modules, found {}",
            module_paths.len()
        );
    }

    /// A capability check can succeed and still leave code generation with
    /// a native-only import. Compare modules that require no host operation
    /// with the same C ABI inventory that supplies the backend.
    #[test]
    fn portable_std_modules_do_not_import_native_only_bindings() {
        use crate::module_registry::ModuleRegistry;
        use hew_parser::module::ModulePath;

        let root = test_root();
        let data = fs::read(root.join("scripts/cabi-surface.json")).unwrap();
        let abi: serde_json::Value = serde_json::from_slice(&data).unwrap();
        let native_only = serde_json::json!(["native"]);
        let native: HashSet<_> = abi["functions"]
            .as_array()
            .unwrap()
            .iter()
            .filter(|row| row["availability"] == native_only)
            .map(|row| row["symbol"].as_str().unwrap())
            .collect();
        let mut paths = Vec::new();
        discover_modules(&root.join("std"), &root, &mut paths);
        let mut registry = ModuleRegistry::new(vec![root]);
        let mut missing = Vec::new();
        for path in paths {
            let module = ModulePath::new(path.split("::")).dotted();
            // Mixed modules have individual operation checks and execution
            // cases. This check covers modules declared wholly portable.
            if crate::NATIVE_ONLY_WASM_MODULES.contains(&module.as_str())
                || crate::NATIVE_ONLY_WASM_FUNCTION_REJECTIONS
                    .iter()
                    .any(|rule| rule.module == module)
            {
                continue;
            }
            for function in &registry.load(&path).unwrap().functions {
                if native.contains(function.name.as_str()) {
                    missing.push(format!("{module} imports {}", function.name));
                }
            }
        }
        assert!(missing.is_empty(), "missing WASI bindings: {missing:?}");
    }

    /// Walk a directory tree and discover module paths from `.hew` files.
    ///
    /// Derives module paths from directory structure:
    /// - `std/encoding/json/` -> `std::encoding::json`
    /// - `std/fs.hew` -> `std::fs`
    fn discover_modules(
        dir: &std::path::Path,
        repo_root: &std::path::Path,
        paths: &mut Vec<String>,
    ) {
        let Ok(entries) = std::fs::read_dir(dir) else {
            return;
        };
        let mut sorted: Vec<_> = entries.filter_map(Result::ok).collect();
        sorted.sort_by_key(std::fs::DirEntry::file_name);

        let mut has_hew = false;
        for entry in &sorted {
            let path = entry.path();
            if path.is_dir() {
                discover_modules(&path, repo_root, paths);
            } else if path.extension().is_some_and(|e| e == "hew")
                && path.file_name().is_none_or(|f| f != "builtins.hew")
            {
                has_hew = true;
            }
        }

        if has_hew {
            let Ok(rel) = dir.strip_prefix(repo_root) else {
                return;
            };
            let segments: Vec<&str> = rel
                .components()
                .map(|c| c.as_os_str().to_str().unwrap())
                .collect();

            if segments.len() >= 2 {
                // Subdirectory module: std/encoding/json → std::encoding::json
                // Only push the directory as a module when the conventional
                // package-entry file exists (e.g. std/encoding/json/json.hew),
                // or when the flat form exists (e.g. std/io.hew alongside std/io/).
                // If neither exists, treat the individual .hew files inside the
                // directory as their own modules (namespace directory pattern):
                // e.g. std/actor/monitor.hew → std::actor::monitor.
                let last = *segments.last().unwrap();
                let dir_entry = dir.join(format!("{last}.hew"));
                let flat_entry = {
                    // repo_root/std/actor.hew
                    let mut p = repo_root.to_path_buf();
                    for seg in &segments {
                        p = p.join(seg);
                    }
                    p.with_extension("hew")
                };
                if dir_entry.exists() || flat_entry.exists() {
                    paths.push(segments.join("::"));
                } else {
                    // Namespace directory: discover each .hew file as its own module.
                    let prefix = segments.join("::");
                    for entry in &sorted {
                        let path = entry.path();
                        if path.extension().is_some_and(|e| e == "hew")
                            && path.file_name().is_none_or(|f| f != "builtins.hew")
                        {
                            let stem = path.file_stem().unwrap().to_str().unwrap();
                            paths.push(format!("{prefix}::{stem}"));
                        }
                    }
                }
            } else if segments.len() == 1 {
                // Root-level files: std/fs.hew → std::fs — each file is its own module
                for entry in &sorted {
                    let path = entry.path();
                    if path.extension().is_some_and(|e| e == "hew")
                        && path.file_name().is_none_or(|f| f != "builtins.hew")
                    {
                        let stem = path.file_stem().unwrap().to_str().unwrap();
                        paths.push(format!("{}::{stem}", segments[0]));
                    }
                }
            }
        }
    }

    #[test]
    fn type_mapping_primitives() {
        let info = load_module("std::encoding::value", &test_root()).unwrap();

        // value module should have functions with String params/returns
        let has_string_fn = info.functions.iter().any(|f| {
            f.params
                .iter()
                .any(|parameter| parameter.ty == RegistryTy::Ty(Ty::String))
        });
        assert!(
            has_string_fn,
            "value module should have String-typed functions"
        );
    }

    #[test]
    fn drop_types_extracted() {
        let info = load_module("std::net::http::server", &test_root()).unwrap();

        assert!(
            info.drop_types.contains(&"server.Request".to_string()),
            "server.Request should be a drop type as a `#[resource]`, got: {:?}",
            info.drop_types
        );

        assert!(
            info.drop_types.contains(&"server.Server".to_string()),
            "server.Server should be a closeable opaque drop type: {:?}",
            info.drop_types
        );
    }

    #[test]
    fn drop_funcs_extracted() {
        let info = load_module("std::net::http::server", &test_root()).unwrap();

        let request_drop = info
            .drop_funcs
            .iter()
            .find(|(ty, _)| ty == "server.Request");
        assert_eq!(
            request_drop,
            Some(&(
                "server.Request".to_string(),
                "hew_http_request_free".to_string()
            )),
            "server.Request.close consumes the handle itself, so it registers a \
             direct drop func: {:?}",
            info.drop_funcs
        );

        let server_drop = info.drop_funcs.iter().find(|(ty, _)| ty == "server.Server");
        assert_eq!(
            server_drop,
            Some(&(
                "server.Server".to_string(),
                "hew_http_server_close".to_string()
            )),
            "server.Server should register its exact raw disposer: {:?}",
            info.drop_funcs
        );
    }

    #[test]
    fn regex_module_pattern_is_drop_resource_via_marker() {
        let info = load_module("std::text::regex", &test_root()).unwrap();

        // `Pattern` is a `#[resource]` handle wrapper, so it is a drop type —
        // scope exit runs its inherent `close()`.
        assert!(
            info.drop_types.contains(&"regex.Pattern".to_string()),
            "regex.Pattern is a `#[resource]`, so it should be a drop type, got: {:?}",
            info.drop_types
        );
        // No registry drop func: `close()` forwards the inner handle field
        // (`hew_regex_free(pat.handle)`), which the direct-C-shim extractor
        // deliberately does not collapse. Scope-exit drop resolves `close()`
        // through the impl block, not this legacy table.
        assert!(
            info.drop_funcs.iter().all(|(ty, _)| ty != "regex.Pattern"),
            "regex.Pattern close() forwards through its handle field, so no \
             direct drop func is registered, got: {:?}",
            info.drop_funcs
        );
    }

    #[test]
    fn struct_types_not_in_handle_types() {
        // semver.Version has struct fields — it should NOT be a handle type
        let info = load_module("std::text::semver", &test_root()).unwrap();

        assert!(
            !info.handle_types.contains(&"semver.Version".to_string()),
            "Version with struct fields should not be a handle type, got: {:?}",
            info.handle_types
        );
    }

    #[test]
    fn enum_types_not_in_handle_types() {
        let info = load_module("std::fs", &test_root()).unwrap();

        assert!(
            !info.handle_types.contains(&"fs.IoError".to_string()),
            "fs.IoError enum should not be a handle type, got: {:?}",
            info.handle_types
        );
    }

    /// Directly exercises `type_expr_to_registry_ty` for canonical primitive names.
    /// Retired aliases (str, float, Float, byte, Bool, Char, Bytes) must not
    /// resolve — see `primitive_aliases_rejected` for the negative assertions.
    #[test]
    fn primitive_canonicals_delegate_to_from_name() {
        use hew_parser::ast::TypeExpr;

        let module = "test";
        let cases: &[(&str, Ty)] = &[
            // canonical names must still work
            ("string", Ty::String),
            ("i64", Ty::I64),
            ("isize", Ty::Isize),
            ("u64", Ty::U64),
            ("f64", Ty::F64),
            ("bool", Ty::Bool),
            ("char", Ty::Char),
            ("bytes", Ty::Bytes),
            ("duration", Ty::Duration),
        ];

        for (name, expected) in cases {
            let texpr = TypeExpr::Named {
                path: hew_parser::ast::Path::single(hew_parser::ast::Ident::new(name), 0..0),
                type_args: None,
            };
            let got = type_expr_to_registry_ty(&texpr, module);
            assert_eq!(
                got,
                RegistryTy::Ty(expected.clone()),
                "canonical `{name}` should resolve to {expected:?}, got {got:?}"
            );
        }
    }

    /// Retired aliases must NOT resolve to primitive types; they fall through
    /// to module-qualification (i.e. produce a Named type, not a primitive).
    #[test]
    fn primitive_aliases_rejected() {
        use hew_parser::ast::TypeExpr;

        let retired = ["str", "float", "Float", "byte", "Bool", "Char", "Bytes"];
        for alias in retired {
            let texpr = TypeExpr::Named {
                path: hew_parser::ast::Path::single(hew_parser::ast::Ident::new(alias), 0..0),
                type_args: None,
            };
            let got = type_expr_to_registry_ty(&texpr, "mymod");
            assert!(
                !matches!(
                    got,
                    RegistryTy::Ty(Ty::String | Ty::F64 | Ty::U8 | Ty::Bool | Ty::Char | Ty::Bytes)
                ),
                "retired alias `{alias}` must not resolve to a primitive type, got {got:?}"
            );
        }
    }

    #[test]
    fn slice_type_exprs_alias_to_vec_in_loader() {
        use hew_parser::ast::TypeExpr;

        let texpr = TypeExpr::Slice(Box::new((
            TypeExpr::Named {
                path: hew_parser::ast::Path::single(hew_parser::ast::Ident::new("i32"), 0..0),
                type_args: None,
            },
            0..0,
        )));

        assert_eq!(
            type_expr_to_registry_ty(&texpr, "mymod"),
            RegistryTy::builtin(BuiltinType::Vec, vec![RegistryTy::Ty(Ty::I32)]),
            "slice annotations must alias to Vec<T> in registry-loaded signatures"
        );
    }

    #[test]
    #[should_panic(expected = "borrow type reached a non-extern stdlib signature")]
    fn wrapper_signature_rejects_injected_borrow_type() {
        let mut parsed = parse("pub fn wrapper(value: i64) {}");
        assert!(parsed.errors.is_empty());
        let Item::Function(function) = &mut parsed.program.items[0].0 else {
            panic!("expected function");
        };
        let inner = function.params[0].ty.clone();
        function.params[0].ty = (TypeExpr::Borrow(Box::new(inner)), 21..22);
        assert_source_function_signature(function);
    }

    fn handle_method_registered(info: &ModuleInfo, type_name: &str, method: &str) -> bool {
        info.handle_methods
            .iter()
            .any(|m| m.type_name == type_name && m.method_name == method)
    }

    #[test]
    fn wrapper_forward_rejects_non_receiver_field_access() {
        // `bad` forwards `other.handle` — a declared field, but on a *different*
        // binding than the receiver. Only a genuine `self.<field>` forward may
        // register; `good` (forwarding the receiver's own field) is the control.
        let result = parse(
            "#[resource]\npub type Wrap {\n    handle: i64;\n}\n\nimpl Wrap {\n    fn good(self) -> i64 {\n        unsafe {\n            c_use(self.handle)\n        }\n    }\n    fn bad(self, other: Wrap) -> i64 {\n        unsafe {\n            c_use(other.handle)\n        }\n    }\n}\n\nextern \"C\" {\n    fn c_use(h: i64) -> i64;\n}\n",
        );
        assert!(
            result.errors.is_empty(),
            "parse errors: {:?}",
            result.errors
        );
        let info = extract_module_info(&result.program.items, "m");

        assert!(
            handle_method_registered(&info, "m.Wrap", "good"),
            "a genuine self.handle forward should register, got: {:?}",
            info.handle_methods
        );
        assert!(
            !handle_method_registered(&info, "m.Wrap", "bad"),
            "forwarding `other.handle` (not the receiver) must not register, got: {:?}",
            info.handle_methods
        );
    }

    #[test]
    fn opaque_handle_method_registers_resource_wrapper_return() {
        let result = parse(
            "#[opaque]\npub type Server {\n}\n\n#[opaque]\ntype RequestHandle {\n}\n\n#[resource]\npub type Request {\n    handle: RequestHandle;\n}\n\nimpl Server {\n    fn accept(self) -> Request {\n        unsafe {\n            Request { handle: c_accept(self) }\n        }\n    }\n}\n\nextern \"C\" {\n    fn c_accept(server: Server) -> RequestHandle;\n}\n",
        );
        assert!(
            result.errors.is_empty(),
            "parse errors: {:?}",
            result.errors
        );
        let info = extract_module_info(&result.program.items, "m");

        assert!(
            handle_method_registered(&info, "m.Server", "accept"),
            "opaque parent methods returning a registered resource wrapper must be loaded, got: {:?}",
            info.handle_methods
        );
    }

    #[test]
    fn wrapper_forward_rejects_foreign_clone_literal() {
        // `bad` builds an unrelated `Other` record in the clone position. The
        // clone idiom registers only when it constructs the SAME wrapper type;
        // `good` (constructing `Wrap`) is the control.
        let result = parse(
            "#[resource]\npub type Wrap {\n    handle: i64;\n}\n\npub type Other {\n    handle: i64;\n}\n\nimpl Wrap {\n    fn good(self) -> Wrap {\n        unsafe {\n            Wrap { handle: c_clone(self.handle) }\n        }\n    }\n    fn bad(self) -> Other {\n        unsafe {\n            Other { handle: c_clone(self.handle) }\n        }\n    }\n}\n\nextern \"C\" {\n    fn c_clone(h: i64) -> i64;\n}\n",
        );
        assert!(
            result.errors.is_empty(),
            "parse errors: {:?}",
            result.errors
        );
        let info = extract_module_info(&result.program.items, "m");

        assert!(
            handle_method_registered(&info, "m.Wrap", "good"),
            "the same-wrapper clone idiom should register, got: {:?}",
            info.handle_methods
        );
        assert!(
            !handle_method_registered(&info, "m.Wrap", "bad"),
            "a foreign record literal in the clone position must not register, got: {:?}",
            info.handle_methods
        );
    }

    #[test]
    fn wrapper_forward_rejects_non_extern_callee() {
        // `bad` forwards its handle to a Hew helper, not an extern C symbol, so
        // it is not a C-backed method; `good` (calling the extern `c_use`) is the
        // control.
        let result = parse(
            "#[resource]\npub type Wrap {\n    handle: i64;\n}\n\nimpl Wrap {\n    fn good(self) -> i64 {\n        unsafe {\n            c_use(self.handle)\n        }\n    }\n    fn bad(self) -> i64 {\n        helper(self.handle)\n    }\n}\n\nfn helper(h: i64) -> i64 {\n    h\n}\n\nextern \"C\" {\n    fn c_use(h: i64) -> i64;\n}\n",
        );
        assert!(
            result.errors.is_empty(),
            "parse errors: {:?}",
            result.errors
        );
        let info = extract_module_info(&result.program.items, "m");

        assert!(
            handle_method_registered(&info, "m.Wrap", "good"),
            "forwarding to an extern C symbol should register, got: {:?}",
            info.handle_methods
        );
        assert!(
            !handle_method_registered(&info, "m.Wrap", "bad"),
            "forwarding to a non-extern Hew helper must not register, got: {:?}",
            info.handle_methods
        );
    }

    #[test]
    fn guarded_wrapper_forward_requires_single_early_return_guard() {
        let result = parse(
            "#[resource]\npub type Wrap {\n    handle: i64;\n}\n\nimpl Wrap {\n    fn good(self, status: i64) -> i64 {\n        if status < 0 {\n            return -1;\n        }\n        unsafe {\n            c_use(self.handle, status)\n        }\n    }\n    fn bad(self, status: i64) -> i64 {\n        if status < 0 {\n            c_touch(self.handle);\n            return -1;\n        }\n        unsafe {\n            c_use(self.handle, status)\n        }\n    }\n}\n\nextern \"C\" {\n    fn c_use(h: i64, status: i64) -> i64;\n    fn c_touch(h: i64);\n}\n",
        );
        assert!(
            result.errors.is_empty(),
            "parse errors: {:?}",
            result.errors
        );
        let info = extract_module_info(&result.program.items, "m");

        let good = info
            .handle_methods
            .iter()
            .find(|m| m.type_name == "m.Wrap" && m.method_name == "good");
        assert!(
            good.is_some_and(|m| m.dispatch_through_impl),
            "a single early-return guard plus a field forward should register for \
             impl-body dispatch, got: {:?}",
            info.handle_methods
        );
        assert!(
            !handle_method_registered(&info, "m.Wrap", "bad"),
            "a guard with extra work must not register as a thin forwarding method, got: {:?}",
            info.handle_methods
        );
    }

    #[test]
    fn handle_method_bare_forward_requires_extern_callee() {
        // Legacy bare-identifier path (`extract_call_target`): `good` forwards
        // the whole receiver to an extern C symbol and must still register (the
        // pre-migration handle shim); `bad` forwards it to a same-module Hew
        // helper and must not. The uniform extern gate covers this path, which
        // `extract_call_target` does not check itself.
        let result = parse(
            "#[opaque]\n\
             pub type Handle {}\n\
             impl Handle {\n\
             \x20   fn good(self) -> i64 { unsafe { c_use(self) } }\n\
             \x20   fn bad(self) -> i64 { helper(self) }\n\
             }\n\
             fn helper(h: Handle) -> i64 { 0 }\n\
             extern \"C\" {\n\
             \x20   fn c_use(h: Handle) -> i64;\n\
             }\n",
        );
        assert!(
            result.errors.is_empty(),
            "parse errors: {:?}",
            result.errors
        );
        let info = extract_module_info(&result.program.items, "m");

        assert!(
            handle_method_registered(&info, "m.Handle", "good"),
            "a bare-receiver forward to an extern C symbol should register, got: {:?}",
            info.handle_methods
        );
        assert!(
            !handle_method_registered(&info, "m.Handle", "bad"),
            "a bare-receiver forward to a non-extern Hew helper must not register, got: {:?}",
            info.handle_methods
        );
    }

    #[test]
    fn non_trivial_wrapper_uses_identity_mapping() {
        // mime.from_path calls extract_extension() then from_ext() — it is
        // NOT a trivial pass-through and must use identity mapping so the
        // full wrapper body is compiled and called.
        let info = load_module("std::net::mime", &test_root()).unwrap();

        let mapping = info
            .clean_names
            .iter()
            .find(|(clean, _)| clean == "from_path");
        assert!(
            mapping.is_some(),
            "mime module should have clean_name entry for from_path"
        );
        let (_, c_target) = mapping.unwrap();
        assert_eq!(
            c_target, "from_path",
            "from_path must be identity-mapped (not forwarded to from_ext)"
        );
    }

    /// Pins the namespace-directory fix from `d0db9ada`.
    ///
    /// A directory that has no same-name entry file (e.g. `std/actor/` with no
    /// `std/actor/actor.hew` and no `std/actor.hew`) is a namespace directory.
    /// Each `.hew` file inside it must be discovered as its own module:
    /// `fake::ns::alpha` and `fake::ns::beta`, not `fake::ns`.
    #[test]
    fn namespace_directory_enumerates_each_hew_file_as_own_module() {
        let dir = TestDir::new("ns-discovery");
        let root = &dir.root;

        // Build a layout that matches std/actor/:
        //   <root>/fake/ns/alpha.hew
        //   <root>/fake/ns/beta.hew
        // No <root>/fake/ns/ns.hew, no <root>/fake/ns.hew.
        let ns_dir = root.join("fake").join("ns");
        fs::create_dir_all(&ns_dir).unwrap();
        fs::write(ns_dir.join("alpha.hew"), "pub fn alpha() {}\n").unwrap();
        fs::write(ns_dir.join("beta.hew"), "pub fn beta() {}\n").unwrap();

        let mut paths = Vec::new();
        discover_modules(&root.join("fake"), root, &mut paths);

        assert!(
            paths.contains(&"fake::ns::alpha".to_string()),
            "namespace dir: alpha.hew must become fake::ns::alpha, got: {paths:?}"
        );
        assert!(
            paths.contains(&"fake::ns::beta".to_string()),
            "namespace dir: beta.hew must become fake::ns::beta, got: {paths:?}"
        );
        assert!(
            !paths.contains(&"fake::ns".to_string()),
            "namespace dir must NOT produce fake::ns (no entry file), got: {paths:?}"
        );
    }
}
