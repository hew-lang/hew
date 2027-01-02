#![allow(
    dead_code,
    reason = "shared by build.rs and stdlib_authority; each compilation consumes a different subset"
)]

use std::collections::BTreeMap;
use std::fmt;

use hew_parser::ast::{
    Attribute, AttributeArg, FnDecl, Item, TraitItem, TypeBodyItem, TypeDeclKind, TypeExpr,
};

#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum StdlibRoot {
    Builtins,
    Option,
    Result,
    Failure,
    LinkMonitor,
    String,
    Io,
    Fs,
    Metrics,
    Net,
    NetDns,
    Process,
    Semaphore,
    Stream,
    Prelude,
}

impl StdlibRoot {
    #[must_use]
    pub const fn module_name(self) -> &'static str {
        match self {
            Self::Builtins => "builtins",
            Self::Option => "option",
            Self::Result => "result",
            Self::Failure => "failure",
            Self::LinkMonitor => "link_monitor",
            Self::String => "string",
            Self::Io => "io",
            Self::Fs => "fs",
            Self::Metrics => "metrics",
            Self::Net => "net",
            Self::NetDns => "net::dns",
            Self::Process => "process",
            Self::Semaphore => "semaphore",
            Self::Stream => "stream",
            Self::Prelude => "prelude",
        }
    }
}

/// Ordered list of the 15 stdlib substrate files parsed into `StdlibAuthority`.
pub const SUBSTRATE_SPECS: &[(StdlibRoot, &str)] = &[
    (StdlibRoot::Builtins, "std/builtins.hew"),
    (StdlibRoot::Option, "std/option.hew"),
    (StdlibRoot::Result, "std/result.hew"),
    (StdlibRoot::Failure, "std/failure.hew"),
    (StdlibRoot::LinkMonitor, "std/link_monitor.hew"),
    (StdlibRoot::String, "std/string.hew"),
    (StdlibRoot::Fs, "std/fs.hew"),
    (StdlibRoot::Io, "std/io.hew"),
    (StdlibRoot::Metrics, "std/metrics/metrics.hew"),
    (StdlibRoot::Net, "std/net/net.hew"),
    (StdlibRoot::NetDns, "std/net/dns/dns.hew"),
    (StdlibRoot::Process, "std/process.hew"),
    (StdlibRoot::Semaphore, "std/semaphore.hew"),
    (StdlibRoot::Stream, "std/stream.hew"),
    (StdlibRoot::Prelude, "std/prelude.hew"),
];

#[derive(Debug, Clone, Copy)]
pub struct AuthoritySource<'a> {
    pub root: Option<StdlibRoot>,
    pub path: &'a str,
    pub source: &'a str,
}

impl<'a> AuthoritySource<'a> {
    #[must_use]
    pub const fn embedded(root: StdlibRoot, path: &'a str, source: &'a str) -> Self {
        Self {
            root: Some(root),
            path,
            source,
        }
    }

    #[must_use]
    pub const fn external(path: &'a str, source: &'a str) -> Self {
        Self {
            root: None,
            path,
            source,
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum AuthorityDeclarationKind {
    Type,
    Trait,
    TraitMethod,
    Function,
    Method,
    ExternFunction,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct AuthorityBinding {
    pub root: StdlibRoot,
    pub declaration: String,
    pub kind: AuthorityDeclarationKind,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ExternRuntimeCapabilityEntry {
    pub binding: AuthorityBinding,
    pub capability: ExternRuntimeCapability,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ExternRuntimeCapability {
    Metrics,
    Ambient,
    ResourceOperation,
    Value,
}

impl ExternRuntimeCapability {
    #[must_use]
    pub const fn key(self) -> &'static str {
        match self {
            Self::Metrics => "metrics",
            Self::Ambient => "ambient",
            Self::ResourceOperation => "resource_operation",
            Self::Value => "value",
        }
    }

    #[must_use]
    pub fn from_key(key: &str) -> Option<Self> {
        match key {
            "metrics" => Some(Self::Metrics),
            "ambient" => Some(Self::Ambient),
            "resource_operation" => Some(Self::ResourceOperation),
            "value" => Some(Self::Value),
            _ => None,
        }
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct EnumVariantOrder {
    pub root: StdlibRoot,
    pub declaration: String,
    pub variants: Vec<String>,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct PreludeExport {
    pub module: String,
    pub name: String,
    pub alias: Option<String>,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum AuthorityErrorKind {
    Parse { diagnostics: Vec<String> },
    AttributeOutsideStdRoot { attribute: String },
    InvalidAttributePlacement { attribute: String },
    MalformedAttribute { attribute: String },
    UnknownLangItem { key: String },
    UnknownRuntimeCapability { key: String },
    DuplicateBinding { family: String, key: String },
    PreludeModuleImport { module: String },
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct AuthorityError {
    pub source_path: String,
    pub declaration: Option<String>,
    pub kind: AuthorityErrorKind,
}

impl fmt::Display for AuthorityError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "stdlib authority error in {}", self.source_path)?;
        if let Some(declaration) = &self.declaration {
            write!(f, " at `{declaration}`")?;
        }
        write!(f, ": ")?;
        match &self.kind {
            AuthorityErrorKind::Parse { diagnostics } => {
                write!(f, "source failed to parse: {}", diagnostics.join("; "))
            }
            AuthorityErrorKind::AttributeOutsideStdRoot { attribute } => write!(
                f,
                "`#[{attribute}]` is substrate-only and cannot be declared outside a known stdlib root"
            ),
            AuthorityErrorKind::InvalidAttributePlacement { attribute } => {
                write!(f, "`#[{attribute}]` is not valid on this declaration form")
            }
            AuthorityErrorKind::MalformedAttribute { attribute } => {
                write!(f, "`#[{attribute}]` has an invalid argument shape")
            }
            AuthorityErrorKind::UnknownLangItem { key } => {
                write!(f, "unknown `#[lang_item]` key `{key}`")
            }
            AuthorityErrorKind::UnknownRuntimeCapability { key } => {
                write!(f, "unknown `#[runtime_capability]` key `{key}`")
            }
            AuthorityErrorKind::PreludeModuleImport { module } => {
                write!(
                    f,
                    "prelude manifest may not import a whole module: `{module}`"
                )
            }
            AuthorityErrorKind::DuplicateBinding { family, key } => {
                write!(f, "duplicate {family} binding for key `{key}`")
            }
        }
    }
}

impl std::error::Error for AuthorityError {}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ExtractedAuthority<K> {
    pub lang_items: BTreeMap<K, AuthorityBinding>,
    pub extern_runtime_capabilities: BTreeMap<String, ExternRuntimeCapabilityEntry>,
    pub enum_variant_orders: BTreeMap<String, EnumVariantOrder>,
    pub prelude_exports: Vec<PreludeExport>,
}

impl<K> Default for ExtractedAuthority<K> {
    fn default() -> Self {
        Self {
            lang_items: BTreeMap::new(),
            extern_runtime_capabilities: BTreeMap::new(),
            enum_variant_orders: BTreeMap::new(),
            prelude_exports: Vec::new(),
        }
    }
}

/// Parse and validate a set of authority sources, parameterized by the
/// lang-item key resolver so `build.rs` and runtime tests share one parser walk.
///
/// # Errors
///
/// Returns an [`AuthorityError`] when a source fails to parse or violates a
/// stdlib authority rule.
pub fn extract_stdlib_authority<K: Ord>(
    sources: &[AuthoritySource<'_>],
    resolve_lang_item: impl Fn(&str) -> Option<K>,
) -> Result<ExtractedAuthority<K>, AuthorityError> {
    let mut authority = ExtractedAuthority::default();
    for source in sources {
        load_source(&mut authority, *source, &resolve_lang_item)?;
    }
    Ok(authority)
}

#[allow(
    clippy::too_many_lines,
    reason = "the exhaustive AST declaration walk keeps attribute placement rules together"
)]
fn load_source<K: Ord>(
    authority: &mut ExtractedAuthority<K>,
    source: AuthoritySource<'_>,
    resolve_lang_item: &impl Fn(&str) -> Option<K>,
) -> Result<(), AuthorityError> {
    let parsed = hew_parser::parse(source.source);
    if !parsed.errors.is_empty() {
        return Err(error(
            source,
            None,
            AuthorityErrorKind::Parse {
                diagnostics: parsed
                    .errors
                    .into_iter()
                    .map(|diagnostic| diagnostic.message)
                    .collect(),
            },
        ));
    }

    for (item, _) in parsed.program.items {
        match item {
            Item::TypeDecl(decl) => {
                if let Some(key) = decl.lang_item.as_deref() {
                    ensure_known_root(source, decl.name.name.as_str(), "lang_item")?;
                    let type_binding = make_binding(
                        source,
                        decl.name.to_string(),
                        AuthorityDeclarationKind::Type,
                    )?;
                    register_lang_item(authority, source, &type_binding, key, resolve_lang_item)?;
                }
                if let (TypeDeclKind::Enum, Some(root)) = (decl.kind, source.root) {
                    let variants = decl
                        .body
                        .iter()
                        .filter_map(|item| match item {
                            TypeBodyItem::Variant(variant) => Some(variant.name.to_string()),
                            TypeBodyItem::Field { .. } => None,
                        })
                        .collect();
                    let qualified = qualified(source, decl.name.name.as_str());
                    authority.enum_variant_orders.insert(
                        qualified,
                        EnumVariantOrder {
                            root,
                            declaration: decl.name.to_string(),
                            variants,
                        },
                    );
                }
            }
            Item::Trait(decl) => {
                if let Some(key) = decl.lang_item.as_deref() {
                    ensure_known_root(source, decl.name.name.as_str(), "lang_item")?;
                    let trait_binding = make_binding(
                        source,
                        decl.name.to_string(),
                        AuthorityDeclarationKind::Trait,
                    )?;
                    register_lang_item(authority, source, &trait_binding, key, resolve_lang_item)?;
                }
                for item in decl.items {
                    if let TraitItem::Method(method) = item {
                        if let Some(key) = method.lang_item.as_deref() {
                            let declaration = format!("{}::{}", decl.name, method.name);
                            ensure_known_root(source, &declaration, "lang_item")?;
                            let method_binding = make_binding(
                                source,
                                declaration,
                                AuthorityDeclarationKind::TraitMethod,
                            )?;
                            register_lang_item(
                                authority,
                                source,
                                &method_binding,
                                key,
                                resolve_lang_item,
                            )?;
                        }
                    }
                }
            }
            Item::Impl(decl) => {
                let owner = type_name(&decl.target_type.0);
                for method in decl.methods {
                    let declaration = format!("{owner}::{}", method.name);
                    load_function_attributes(
                        authority,
                        source,
                        &method,
                        declaration,
                        AuthorityDeclarationKind::Method,
                        resolve_lang_item,
                    )?;
                }
            }
            Item::Function(function) => {
                let declaration = function.name;
                load_function_attributes(
                    authority,
                    source,
                    &function,
                    declaration.to_string(),
                    AuthorityDeclarationKind::Function,
                    resolve_lang_item,
                )?;
            }
            Item::ExternBlock(block) => {
                for function in block.functions {
                    let declaration = function.name;
                    for attr in &function.attributes {
                        ensure_substrate_attribute(source, declaration.name.as_str(), attr)?;
                        match attr.name.as_str() {
                            "runtime_capability" => {
                                let key = positional_key(source, declaration.name.as_str(), attr)?;
                                let capability = ExternRuntimeCapability::from_key(key)
                                    .ok_or_else(|| {
                                        error(
                                            source,
                                            Some(declaration.to_string()),
                                            AuthorityErrorKind::UnknownRuntimeCapability {
                                                key: key.to_string(),
                                            },
                                        )
                                    })?;
                                let binding = make_binding(
                                    source,
                                    declaration.to_string(),
                                    AuthorityDeclarationKind::ExternFunction,
                                )?;
                                let qualified = qualified(source, declaration.name.as_str());
                                if authority
                                    .extern_runtime_capabilities
                                    .insert(
                                        qualified.clone(),
                                        ExternRuntimeCapabilityEntry {
                                            binding,
                                            capability,
                                        },
                                    )
                                    .is_some()
                                {
                                    return Err(error(
                                        source,
                                        Some(declaration.to_string()),
                                        AuthorityErrorKind::DuplicateBinding {
                                            family: "extern runtime capability".to_string(),
                                            key: qualified,
                                        },
                                    ));
                                }
                            }
                            "lang_item" => {
                                return Err(error(
                                    source,
                                    Some(declaration.to_string()),
                                    AuthorityErrorKind::InvalidAttributePlacement {
                                        attribute: attr.name.clone(),
                                    },
                                ));
                            }
                            _ => {}
                        }
                    }
                }
            }
            Item::Import(import) if source.root == Some(StdlibRoot::Prelude) => {
                collect_prelude_export(&mut authority.prelude_exports, import)
                    .map_err(|kind| error(source, None, kind))?;
            }
            Item::Macro(_)
            | Item::MacroCall(_)
            | Item::Import(_)
            | Item::Const(_)
            | Item::TypeAlias(_)
            | Item::Actor(_)
            | Item::Supervisor(_)
            | Item::Machine(_)
            | Item::Record(_) => {}
        }
    }
    Ok(())
}

fn load_function_attributes<K: Ord>(
    authority: &mut ExtractedAuthority<K>,
    source: AuthoritySource<'_>,
    function: &FnDecl,
    declaration: String,
    kind: AuthorityDeclarationKind,
    resolve_lang_item: &impl Fn(&str) -> Option<K>,
) -> Result<(), AuthorityError> {
    for attr in &function.attributes {
        ensure_substrate_attribute(source, &declaration, attr)?;
    }
    if function.intrinsic.is_some()
        && !function
            .attributes
            .iter()
            .any(|attr| attr.name == "intrinsic")
    {
        ensure_known_root(source, &declaration, "intrinsic")?;
    }
    if source.root.is_none() {
        return Ok(());
    }
    let binding = make_binding(source, declaration.clone(), kind)?;
    for attr in &function.attributes {
        match attr.name.as_str() {
            "lang_item" => {
                let key = positional_key(source, &declaration, attr)?;
                register_lang_item(authority, source, &binding, key, resolve_lang_item)?;
            }
            "runtime_capability" => {
                return Err(error(
                    source,
                    Some(declaration),
                    AuthorityErrorKind::InvalidAttributePlacement {
                        attribute: attr.name.clone(),
                    },
                ));
            }
            _ => {}
        }
    }
    Ok(())
}

fn register_lang_item<K: Ord>(
    authority: &mut ExtractedAuthority<K>,
    source: AuthoritySource<'_>,
    binding: &AuthorityBinding,
    key: &str,
    resolve_lang_item: &impl Fn(&str) -> Option<K>,
) -> Result<(), AuthorityError> {
    let item = resolve_lang_item(key).ok_or_else(|| {
        error(
            source,
            Some(binding.declaration.clone()),
            AuthorityErrorKind::UnknownLangItem {
                key: key.to_string(),
            },
        )
    })?;
    insert_unique(
        &mut authority.lang_items,
        item,
        binding.clone(),
        source,
        &binding.declaration,
        "lang item",
        key,
    )
}

fn positional_key<'a>(
    source: AuthoritySource<'_>,
    declaration: &str,
    attr: &'a Attribute,
) -> Result<&'a str, AuthorityError> {
    match attr.args.as_slice() {
        [AttributeArg::Positional(key)] if !key.is_empty() => Ok(key),
        _ => Err(error(
            source,
            Some(declaration.to_string()),
            AuthorityErrorKind::MalformedAttribute {
                attribute: attr.name.clone(),
            },
        )),
    }
}

fn ensure_substrate_attribute(
    source: AuthoritySource<'_>,
    declaration: &str,
    attr: &Attribute,
) -> Result<(), AuthorityError> {
    if source.root.is_none() && hew_parser::is_substrate_attribute(attr.name.as_str()) {
        return Err(error(
            source,
            Some(declaration.to_string()),
            AuthorityErrorKind::AttributeOutsideStdRoot {
                attribute: attr.name.clone(),
            },
        ));
    }
    Ok(())
}

fn ensure_known_root(
    source: AuthoritySource<'_>,
    declaration: &str,
    attribute: &str,
) -> Result<(), AuthorityError> {
    if source.root.is_none() {
        return Err(error(
            source,
            Some(declaration.to_string()),
            AuthorityErrorKind::AttributeOutsideStdRoot {
                attribute: attribute.to_string(),
            },
        ));
    }
    Ok(())
}

fn insert_unique<K: Ord>(
    map: &mut BTreeMap<K, AuthorityBinding>,
    key: K,
    binding: AuthorityBinding,
    source: AuthoritySource<'_>,
    declaration: &str,
    family: &str,
    display_key: &str,
) -> Result<(), AuthorityError> {
    if map.insert(key, binding).is_some() {
        return Err(error(
            source,
            Some(declaration.to_string()),
            AuthorityErrorKind::DuplicateBinding {
                family: family.to_string(),
                key: display_key.to_string(),
            },
        ));
    }
    Ok(())
}

fn make_binding(
    source: AuthoritySource<'_>,
    declaration: String,
    kind: AuthorityDeclarationKind,
) -> Result<AuthorityBinding, AuthorityError> {
    let root = source.root.ok_or_else(|| {
        error(
            source,
            Some(declaration.clone()),
            AuthorityErrorKind::AttributeOutsideStdRoot {
                attribute: "authority".to_string(),
            },
        )
    })?;
    Ok(AuthorityBinding {
        root,
        declaration,
        kind,
    })
}

fn qualified(source: AuthoritySource<'_>, declaration: &str) -> String {
    source.root.map_or_else(
        || declaration.to_string(),
        |root| format!("{}::{declaration}", root.module_name()),
    )
}

fn type_name(ty: &TypeExpr) -> String {
    match ty {
        TypeExpr::Named { path, .. } => path.to_string(),
        _ => "<unnamed>".to_string(),
    }
}

/// Collect the named prelude imports of the manifest.
///
/// A whole-module prelude import would put a module binding in every file
/// without an import: `std.math` and `std.random` are reached through
/// `import std.math`. The form is rejected rather than silently ignored.
fn collect_prelude_export(
    exports: &mut Vec<PreludeExport>,
    import: hew_parser::ast::ImportDecl,
) -> Result<(), AuthorityErrorKind> {
    let module = import.path.to_string();
    match import.spec {
        None => Err(AuthorityErrorKind::PreludeModuleImport { module }),
        Some(spec) => {
            for name in spec.items() {
                exports.push(PreludeExport {
                    module: module.clone(),
                    name: name.name.to_string(),
                    alias: name.alias.map(|alias| alias.to_string()),
                });
            }
            Ok(())
        }
    }
}

fn error(
    source: AuthoritySource<'_>,
    declaration: Option<String>,
    kind: AuthorityErrorKind,
) -> AuthorityError {
    AuthorityError {
        source_path: source.path.to_string(),
        declaration,
        kind,
    }
}
