//! Checker methods grouped by responsibility: builtins.
//! Split from `registration.rs`: checker methods, part 1 of 6.
#![allow(
    unused_imports,
    redundant_imports,
    clippy::wildcard_imports,
    reason = "chunk files share the parent module's import header"
)]
use super::super::types::ImportBindingKey;
#[allow(
    clippy::wildcard_imports,
    reason = "submodules mirror the legacy check namespace during the split"
)]
use super::super::*;
use super::type_publication::CachedStdlibReceiverModule;
use super::*;
use crate::BuiltinType;
use hew_parser::ast::Ident;
use hew_parser::ast::WireMetadata;

struct ReceiverModuleSpec {
    module_short: &'static str,
    receiver_names: &'static [&'static str],
    extra_type_names: &'static [&'static str],
    embedded_source: &'static str,
}

const RECEIVER_MODULE_SPECS: [ReceiverModuleSpec; 4] = [
    ReceiverModuleSpec {
        module_short: "string",
        receiver_names: &["string"],
        extra_type_names: &["NumberError"],
        embedded_source: include_str!("../../../../std/string.hew"),
    },
    ReceiverModuleSpec {
        module_short: "io",
        receiver_names: &["bytes"],
        extra_type_names: &[],
        embedded_source: include_str!("../../../../std/io.hew"),
    },
    ReceiverModuleSpec {
        module_short: "option",
        receiver_names: &["Option"],
        extra_type_names: &[],
        embedded_source: include_str!("../../../../std/option.hew"),
    },
    ReceiverModuleSpec {
        module_short: "result",
        receiver_names: &["Result"],
        extra_type_names: &[],
        embedded_source: include_str!("../../../../std/result.hew"),
    },
];

#[derive(Debug)]
struct CachedFailureItems {
    all: Vec<Spanned<Item>>,
    without_functions: Vec<Spanned<Item>>,
}

/// Compiler-provided fallback declarations, independent of the caller's
/// program and used only where no graph module supplies the declaration.
#[derive(Debug, Default)]
pub struct EmbeddedPrelude {
    builtins: std::sync::OnceLock<std::sync::Arc<Vec<Spanned<Item>>>>,
    receivers:
        [std::sync::OnceLock<Option<CachedStdlibReceiverModule>>; RECEIVER_MODULE_SPECS.len()],
    monitor: std::sync::OnceLock<Option<Vec<Spanned<Item>>>>,
    failure: std::sync::OnceLock<Option<CachedFailureItems>>,
    pub(super) regex: std::sync::OnceLock<Option<Vec<Spanned<Item>>>>,
}

impl EmbeddedPrelude {
    fn builtin_items(&self) -> std::sync::Arc<Vec<Spanned<Item>>> {
        std::sync::Arc::clone(self.builtins.get_or_init(|| {
            let parsed = hew_parser::parse(include_str!("../../../../std/builtins.hew"));
            assert!(parsed.errors.is_empty(), "embedded builtins must parse");
            let normalized = super::super::machine_normalize::normalize(&parsed.program)
                .expect("embedded builtin defaults must normalize");
            std::sync::Arc::new(normalized.map_or(parsed.program.items, |normalized| {
                normalized.program.items.clone()
            }))
        }))
    }

    fn receiver(&self, index: usize) -> Option<&CachedStdlibReceiverModule> {
        self.receivers[index]
            .get_or_init(|| {
                let spec = &RECEIVER_MODULE_SPECS[index];
                CachedStdlibReceiverModule::parse(
                    spec.module_short,
                    spec.embedded_source,
                    spec.receiver_names,
                    spec.extra_type_names,
                )
            })
            .as_ref()
    }

    fn monitor_items(&self) -> Option<&[Spanned<Item>]> {
        self.monitor
        .get_or_init(|| {
            let parsed = hew_parser::parse(MONITOR_REF_HEW);
            debug_assert!(
                parsed.errors.is_empty(),
                "std/link_monitor.hew failed to parse: {:?}",
                parsed.errors
            );
            parsed.errors.is_empty().then(|| {
                // The generated projection carries LinkError's declaration so its
                // ABI surface is source-derived, but that declaration is owned by
                // std/builtins.hew and was already registered by
                // register_builtins_hew_impls. Never re-register it under the
                // std.link_monitor owner used by the rest of this projection.
                parsed
                    .program
                    .items
                    .into_iter()
                    .filter(|(item, _)| {
                        !matches!(item, Item::TypeDecl(decl) if decl.name == Ident::new("LinkError"))
                    })
                    .collect()
            })
        })
        .as_deref()
    }

    /// The same declarations the checker uses when the graph omits std.failure.
    #[must_use]
    pub fn failure_items(&self) -> Option<&[Spanned<Item>]> {
        self.failure().map(|items| items.all.as_slice())
    }

    fn failure(&self) -> Option<&CachedFailureItems> {
        self.failure
            .get_or_init(|| {
                let parsed = hew_parser::parse(FAILURE_HEW);
                debug_assert!(
                    parsed.errors.is_empty(),
                    "std/failure.hew failed to parse: {:?}",
                    parsed.errors
                );
                parsed.errors.is_empty().then(|| {
                    let all = parsed.program.items;
                    let without_functions = all
                        .iter()
                        .filter(|(item, _)| !matches!(item, Item::Function(_)))
                        .cloned()
                        .collect();
                    CachedFailureItems {
                        all,
                        without_functions,
                    }
                })
            })
            .as_ref()
    }
}

impl Checker {
    /// Share the caller's fallback parses across checker instances.
    pub fn set_embedded_prelude(&mut self, prelude: std::sync::Arc<EmbeddedPrelude>) {
        self.embedded_prelude = prelude;
    }

    /// Prefer the resolver-selected canonical source over compiler-embedded
    /// text. Whitespace changes must not create a second set of declaration
    /// occurrences under the same builtin or stdlib receiver owner.
    pub(in crate::check) fn select_builtin_items(&mut self, program: &Program) {
        self.selected_builtin_items = program.module_graph.as_ref().and_then(|graph| {
            let module = graph
                .modules
                .get(&hew_parser::module::ModulePath::new(["std", "builtins"]))?;
            let canonical = module
                .source_paths
                .iter()
                .any(|source| self.module_registry.is_std_source(source, "std.builtins"));
            canonical.then(|| std::sync::Arc::clone(&module.items))
        });
        self.selected_receiver_modules.clear();
        if let Some(graph) = program.module_graph.as_ref() {
            for spec in RECEIVER_MODULE_SPECS {
                let module_full_path = format!("std.{}", spec.module_short);
                let Some(module) = graph.modules.get(&hew_parser::module::ModulePath::new([
                    "std",
                    spec.module_short,
                ])) else {
                    continue;
                };
                let canonical = !module.source_paths.is_empty()
                    && module.source_paths.iter().all(|source| {
                        self.module_registry
                            .is_std_source(source, &module_full_path)
                    });
                if !canonical {
                    continue;
                }
                let selected = CachedStdlibReceiverModule::from_items(
                    std::sync::Arc::clone(&module.items),
                    spec.receiver_names,
                    spec.extra_type_names,
                );
                self.selected_receiver_modules
                    .insert(spec.module_short, std::sync::Arc::new(selected));
            }
        }
    }

    /// Materialize the fallback only when no canonical graph source was
    /// selected. Standalone registration helpers also enter through here.
    pub(in crate::check) fn builtin_items(&mut self) -> std::sync::Arc<Vec<Spanned<Item>>> {
        std::sync::Arc::clone(
            self.selected_builtin_items
                .get_or_insert_with(|| self.embedded_prelude.builtin_items()),
        )
    }

    /// Register source helpers before imports can revisit their declarations.
    /// The ordinary module walk owns these signatures when it includes builtins.
    pub(in crate::check) fn register_embedded_builtin_function_signatures(
        &mut self,
        program: &Program,
    ) {
        if !self.owns_embedded_builtin_bodies(program) {
            return;
        }
        let builtin_items = self.builtin_items();
        let saved_module = self.current_module.replace("std.builtins".to_string());
        let embedded_index = self.allocate_embedded_file_index("std.builtins");
        let saved_index = std::mem::replace(&mut self.current_module_idx, embedded_index);
        let saved_ordinal = self.current_item_ordinal;
        let saved_source = self.current_item_source.take();
        let saved_stdlib = std::mem::replace(&mut self.is_stdlib_source, true);
        for (ordinal, (item, span)) in builtin_items.iter().enumerate() {
            self.current_item_ordinal = ordinal;
            if matches!(item, Item::Function(_)) {
                self.collect_function_item(item, span);
            }
        }
        self.current_item_ordinal = saved_ordinal;
        self.current_item_source = saved_source;
        self.is_stdlib_source = saved_stdlib;
        self.current_module_idx = saved_index;
        self.current_module = saved_module;
    }

    #[expect(
        clippy::too_many_lines,
        reason = "all builtins registered in one place"
    )]
    pub(in crate::check) fn register_builtins(&mut self) {
        let embedded_builtins_idx = self.allocate_embedded_file_index("std.builtins");
        let saved_module_idx =
            std::mem::replace(&mut self.current_module_idx, embedded_builtins_idx);
        // Print functions
        self.register_builtin_fn("println_int", vec![Ty::I64], Ty::Unit);
        self.register_builtin_fn("println_str", vec![Ty::String], Ty::Unit);
        self.register_builtin_fn("print_int", vec![Ty::I64], Ty::Unit);
        self.register_builtin_fn("print_str", vec![Ty::String], Ty::Unit);
        self.register_builtin_fn("println_float", vec![Ty::F64], Ty::Unit);
        self.register_builtin_fn("println_bool", vec![Ty::Bool], Ty::Unit);
        self.register_builtin_fn("print_float", vec![Ty::F64], Ty::Unit);
        self.register_builtin_fn("print_bool", vec![Ty::Bool], Ty::Unit);

        // Numeric conversion. The math functions live in `std.math`; there is
        // no bare spelling for them.

        // I/O and system
        // Private operation identities have no source binding.
        for operation in [
            "hew_deadline_remaining",
            "hew_io_deadline_capture",
            "hew_io_deadline_enter",
            "hew_io_deadline_enter_at",
            "hew_io_deadline_leave",
        ] {
            self.defs.builtin_callable(operation);
        }
        self.register_builtin_fn("deadline_remaining", vec![], Ty::option(Ty::Duration));
        self.register_builtin_fn("sleep", vec![Ty::Duration], Ty::Unit);
        for view in ["mailbox", "policy"] {
            self.register_builtin_fn(
                view,
                vec![
                    Ty::Var(TypeVar::fresh()),
                    crate::actor_delivery::nominal(crate::KnownDecl::OnFull, Vec::new()),
                ],
                Ty::Var(TypeVar::fresh()),
            );
        }
        self.register_builtin_fn(
            "sleep_until",
            vec![Ty::Named {
                args: vec![],
                head: crate::TypeHead::Builtin(BuiltinType::Instant),
            }],
            Ty::Unit,
        );
        // Lifecycle requests return immediately; waits are explicit. The
        // call-site arm proves the operand is an actor-addressing value.
        for name in ["stop", "terminate", "stopped", "restarted"] {
            self.register_builtin_fn(name, vec![Ty::Var(TypeVar::fresh())], Ty::Unit);
        }
        // Retired spellings remain registered only so the checker can issue
        // migration diagnostics before generic name resolution rejects them.
        self.register_builtin_fn("close", vec![Ty::Var(TypeVar::fresh())], Ty::Unit);
        self.register_builtin_fn("closed", vec![Ty::Var(TypeVar::fresh())], Ty::Unit);
        self.register_builtin_fn("exit", vec![Ty::I64], Ty::Never);
        // A request that returns at once. Each call writes any of these
        // parameters by label.
        self.register_builtin_sig(
            "shutdown",
            FnSig {
                param_names: vec!["within".to_string(), "code".to_string()],
                params: [Ty::Duration, Ty::I64]
                    .map(crate::CallableParameter::borrowed)
                    .into(),
                return_type: Ty::Unit,
                ..FnSig::default()
            },
        );
        self.register_builtin_fn("panic", vec![Ty::String], Ty::Never);
        // `abandon(value)` consumes any value by its implicit release: a
        // resource closes and a linear value runs its abandonment action.
        let owner = self.defs.builtin_callable("abandon");
        let value = crate::ParamHead::new(crate::TypeParamId::new(owner, 0), Symbol::intern("T"));
        self.register_builtin_sig(
            "abandon",
            FnSig {
                type_params: vec![value],
                params: vec![crate::CallableParameter {
                    ty: Ty::param(value),
                    ownership: crate::ParameterOwnership::from_consume(true),
                }],
                return_type: Ty::Unit,
                ..FnSig::default()
            },
        );

        // Link and monitor share the closed LinkError vocabulary. A monitor
        // returns the owned handle used to end its registration.
        self.register_builtin_fn(
            "link",
            vec![Ty::Var(TypeVar::fresh())],
            Ty::result(Ty::Unit, Ty::link_error()),
        );
        self.register_builtin_fn("unlink", vec![Ty::Var(TypeVar::fresh())], Ty::Unit);
        self.register_builtin_fn(
            "monitor",
            vec![Ty::Var(TypeVar::fresh())],
            Ty::result(Ty::monitor_ref(), Ty::link_error()),
        );
        // Supervisor child access
        self.register_builtin_fn(
            "supervisor_child",
            vec![Ty::Var(TypeVar::fresh()), Ty::I64],
            Ty::Var(TypeVar::fresh()),
        );
        self.register_builtin_fn("supervisor_stop", vec![Ty::Var(TypeVar::fresh())], Ty::Unit);

        // `assert(condition)`; the message form is admitted in `assertion.rs`.
        self.register_builtin_fn("assert", vec![Ty::Bool], Ty::Unit);

        // Option/Result constructors
        // Option/Result constructors are handled specially in check_call
        // (they need fresh linked type vars per invocation)

        // Collection constructors (path-style calls: Vec::new(), HashMap::new()).
        // Declared generic so every call site instantiates its own element
        // variables: `var a = Vec.new()` and `var b = Vec.new()` in one body
        // must be free to settle on different element types. The constructor
        // family is the executable identity whatever those variables become,
        // so it is published here rather than reconstructed from a spelling.
        self.register_collection_constructor(
            "Vec::new",
            BuiltinType::Vec,
            &["T"],
            crate::runtime_call::RuntimeCallFamily::VecNew,
        );
        self.register_collection_constructor(
            "HashMap::new",
            BuiltinType::HashMap,
            &["K", "V"],
            crate::runtime_call::RuntimeCallFamily::HashMapNew,
        );
        self.register_collection_constructor(
            "HashSet::new",
            BuiltinType::HashSet,
            &["T"],
            crate::runtime_call::RuntimeCallFamily::HashSetNew,
        );
        self.register_builtin_fn("bytes::new", vec![], Ty::Bytes);

        // Rc<T> constructor — Rc::new(value: T) -> Rc<T>
        // Each call site gets a fresh type variable; the actual Rc<T> type is
        // inferred from the argument type.
        {
            let t = TypeVar::fresh();
            let family = crate::runtime_call::RuntimeCallFamily::RcNew;
            let signature_key = family
                .checker_signature_key()
                .expect("RcNew has a checker signature identity");
            self.register_builtin_fn(signature_key, vec![Ty::Var(t)], Ty::rc(Ty::Var(t)));
            self.builtin_call_targets
                .insert(signature_key.to_string(), CallTarget::Runtime(family));
        }

        // More print variants
        self.register_builtin_fn("println_f64", vec![Ty::F64], Ty::Unit);
        self.register_builtin_fn("print_f64", vec![Ty::F64], Ty::Unit);
        self.register_builtin_fn("println_i64", vec![Ty::I64], Ty::Unit);
        self.register_builtin_fn("println_char", vec![Ty::Char], Ty::Unit);

        // String utilities
        self.register_builtin_fn("int_to_string", vec![Ty::I64], Ty::String);
        self.register_builtin_fn("float_to_string", vec![Ty::F64], Ty::String);
        self.register_builtin_fn("char_to_string", vec![Ty::Char], Ty::String);
        self.register_builtin_fn("bool_to_string", vec![Ty::Bool], Ty::String);

        // Node/distributed builtins
        let node_config = crate::actor_delivery::nominal(crate::KnownDecl::NodeConfig, Vec::new());
        let node_error = Ty::builtin_named(BuiltinType::NodeError, vec![]);
        let node_result = Ty::result(Ty::Unit, node_error);
        self.register_builtin_fn("Node::start", vec![node_config], node_result.clone());
        self.register_builtin_fn("Node::shutdown", vec![], Ty::Unit);
        self.register_builtin_fn("Node::connect", vec![Ty::String], node_result);
        self.register_builtin_fn(
            "Node::peer",
            vec![Ty::builtin_named(BuiltinType::NodeId, Vec::new())],
            Ty::result(
                crate::actor_delivery::nominal(crate::KnownDecl::PeerSession, Vec::new()),
                Ty::builtin_named(BuiltinType::NodeError, Vec::new()),
            ),
        );
        self.register_builtin_fn("Node::identity_key", vec![], Ty::String);
        self.register_builtin_fn(
            "Node::id",
            vec![],
            Ty::option(Ty::builtin_named(BuiltinType::NodeId, vec![])),
        );
        self.register_builtin_fn_with_bounds(
            "Node::publish",
            vec!["A".to_string()],
            None,
            |params| {
                let actor = Ty::param(params[0]);
                (
                    vec![
                        Ty::String,
                        actor.clone(),
                        crate::actor_delivery::nominal(crate::KnownDecl::Visibility, vec![]),
                    ],
                    Ty::result(
                        crate::actor_delivery::nominal(crate::KnownDecl::Publication, vec![actor]),
                        crate::builtin_enums::monomorphic_builtin_enum_ty("PublishError")
                            .expect("builtin PublishError"),
                    ),
                )
            },
        );
        self.register_builtin_fn_with_bounds(
            "Node::lookup",
            vec!["A".to_string()],
            None,
            |params| {
                (
                    vec![Ty::String],
                    Ty::result(
                        Ty::param(params[0]),
                        crate::builtin_enums::monomorphic_builtin_enum_ty("LookupError")
                            .expect("builtin LookupError"),
                    ),
                )
            },
        );

        // Register the compiled-in primitive/builtin receiver impls that must
        // be visible without an explicit stdlib import: Display blanket impls
        // from `std/builtins.hew`, plus declarative string/bytes FFI receiver
        // methods from `std/string.hew` and `std/io.hew`.
        // `std.builtins` and `std.failure` cross-reference each other's types
        // (`std.failure.CrashInfo` uses `SourceLocation`; `std.builtins.ActorError`
        // imports `CrashInfo`). Mint `std.builtins` declarations and seed the
        // prelude BEFORE `std.failure` resolves its field types so both resolve
        // cleanly through `Scope`.
        self.mint_builtins_hew_declarations();
        self.register_builtin_failure_surface();
        self.register_builtins_hew_impls();
        // Generic print/println/to_string require the prelude's Display,
        // whose declaration the compiled-in builtins source just registered.
        for (name, ret) in [
            ("println", Ty::Unit),
            ("print", Ty::Unit),
            ("to_string", Ty::String),
        ] {
            let ret = ret.clone();
            self.register_builtin_fn_with_bounds(
                name,
                vec!["T".to_string()],
                Some(crate::LangItem::Display),
                |type_params| (vec![Ty::param(type_params[0])], ret),
            );
        }
        // Source declarations document these compiler-owned callables; an
        // imported declaration must not turn a documentation stub into a body.
        let source = self.builtin_items();
        let trusted_module = self.defs.module_for_path("std.builtins").filter(|module| {
            self.defs
                .module_source(*module)
                .is_none_or(|path| self.module_registry.is_std_source(path, "std.builtins"))
        });
        if let Some(module) = trusted_module {
            for (item, _) in source.iter() {
                if let Item::Function(function) = item {
                    if let Some(declaration) = self.fn_in_module(module, function.name) {
                        self.document_builtin_callable(declaration);
                    }
                }
            }
        }
        self.register_builtin_error_prelude_bindings();
        // Crash-hook signatures are an import-free language surface in both
        // inline and on-disk programs. Register only their `CrashInfo` and
        // `CrashAction` declarations before module-graph discovery;
        // `CrashNotification` remains source-import-only for `#[on(exit)]`.
        if !self.module_registry.has_search_paths() {
            self.register_builtin_monitor_ref_surface();
        }
        self.current_module_idx = saved_module_idx;
    }

    /// Parse compiled-in stdlib receiver impl sources and feed only the
    /// selected `Item::Impl` blocks through the existing stdlib registration
    /// path.
    ///
    /// `register_stdlib_hew_items` runs Pass 1 (types/traits/functions) and
    /// Pass 2 (impl methods) on its input.  For `std/builtins.hew` we
    /// deliberately filter to just the impl items so:
    ///
    /// - The `pub trait Display { fn fmt(...) }` declaration is not
    ///   inserted into `trait_defs`, leaving the existing user-redeclare
    ///   path untouched (a user's in-file `trait Display` continues to win
    ///   namespace registration via `register_type_namespace_name`).
    /// - The `pub fn println(value: dyn Display)` etc. wrapper signatures
    ///   in builtins.hew do not collide with the `register_builtin_fn_with_bounds`
    ///   registrations above, which already encode the canonical
    ///   `T: Display`-bounded shape these helpers expose to user code.
    ///
    /// Pass 2 does not validate `trait_bound.name` against `trait_defs`; it
    /// only requires the target type name to canonicalize to a primitive or
    /// builtin generic key.  All eleven impls (`i8`–`i64`, `u8`–`u64`,
    /// `bool`, `char`) target primitives that round-trip through
    /// `Ty::from_name` → `canonical_lowering_name`, so each one lands as a
    /// `(canonical_key, "Display") → { "fmt" → FnSig }` entry in
    /// `primitive_trait_impls`.
    pub(super) fn mint_builtins_hew_declarations(&mut self) -> (crate::ModuleId, u32) {
        let builtin_items = self.builtin_items();
        let builtins_module = self.defs.mint_module("std.builtins", &[]);
        let builtin_index = self
            .defs
            .module_source(builtins_module)
            .and_then(|source| self.file_span_indices.path_index(source))
            .unwrap_or_else(|| self.allocate_embedded_file_index("std.builtins"));
        if self.defs.module_source(builtins_module).is_none() {
            self.defs.set_module_package(
                builtins_module,
                crate::def_table::PackageOrigin::StandardLibrary,
            );
        }
        let saved_index = std::mem::replace(&mut self.current_module_idx, builtin_index);
        for (item_ordinal, (item, span)) in builtin_items.iter().enumerate() {
            self.mint_item_declaration_identities(
                Some(builtins_module),
                Some(builtins_module),
                crate::check::NominalNamespace::Owned,
                item_ordinal,
                item,
                span,
            );
        }
        self.declare_minted_items_in_scope(&[builtins_module], builtins_module);
        self.bind_builtins_prelude_in_scope();
        self.current_module_idx = saved_index;
        (builtins_module, builtin_index)
    }

    pub(super) fn register_builtins_hew_impls(&mut self) {
        let builtin_items = self.builtin_items();
        let (builtins_module, builtin_index) = self.mint_builtins_hew_declarations();
        let saved_index = std::mem::replace(&mut self.current_module_idx, builtin_index);
        for (item, span) in builtin_items.iter() {
            if let Item::Import(decl) = item {
                self.bind_import_in_scope(builtins_module, decl, span);
            }
        }
        // The builtins' own declarations name each other (`trait Error:
        // Display`), and the compiled-in std sources registered below name
        // them through the prelude. Seed trait shells before supertraits,
        // signatures, and type bodies resolve.
        self.declare_minted_items_in_scope(&[builtins_module], builtins_module);
        self.bind_builtins_prelude_in_scope();
        let saved_module = self.current_module.replace("std.builtins".to_string());
        for (item, span) in builtin_items.iter() {
            if let Item::Trait(tr) = item {
                if tr.visibility.is_pub() {
                    self.pre_register_builtin_trait_shell(tr, span);
                }
            }
        }
        for (item, span) in builtin_items.iter() {
            match item {
                Item::Trait(tr) if tr.visibility.is_pub() => {
                    self.complete_builtin_trait(tr, span);
                }
                Item::TypeDecl(td) if td.visibility.is_pub() => {
                    self.pre_register_type_decl(td);
                    if let Some(source_def) = self
                        .type_declaration_identity(td)
                        .and_then(|id| self.type_defs.get(&crate::NominalId::of_declaration(id)))
                        .cloned()
                    {
                        self.register_canonical_type_def(
                            "std.builtins",
                            td.name.name.as_str(),
                            &source_def,
                        );
                    }
                    // Compiler-carrier builtins (`NodeId`, `Location`, ...)
                    // retain the catalog's canonical identity; this source file
                    // supplies their declarative surface but does not turn them
                    // into `std.builtins.*` user nominals. Builtin error enums
                    // that need an explicit bare prelude binding are published
                    // separately after every declaration has its true owner.
                    if crate::lookup_builtin_type(td.name.name.as_str()).is_none() {
                        self.record_published_bare_type(
                            td.name.name.as_str(),
                            &format!("std.builtins.{}", td.name),
                        );
                    }
                }
                _ => {}
            }
        }
        self.current_module = saved_module;
        // Now feed only the `Item::Impl` blocks through the existing
        // stdlib registration path.  Pass 1 of `register_stdlib_hew_items`
        // is a no-op on this filtered list (no traits/types/functions to
        // register), and Pass 2 records each `impl Display for <prim>` in
        // `primitive_trait_impls` via the same `record_primitive_trait_impl_method`
        // helper that user-source impls go through.  All eleven targets
        // (i8/i16/i32/i64/u8/u16/u32/u64/bool/char) round-trip through
        // `Ty::from_name` → `canonical_lowering_name`, so each lands as a
        // `(canonical_key, "Display") → { "fmt" → FnSig }` entry.
        self.register_embedded_builtin_externs(&builtin_items);
        let impl_items: Vec<_> = builtin_items
            .iter()
            .filter(|(item, _)| matches!(item, Item::Impl(_)))
            .enumerate()
            .collect();
        if impl_items.is_empty() {
            self.current_module_idx = saved_index;
            return;
        }
        self.register_stdlib_hew_item_bodies_with_ordinals(
            "builtins",
            "std.builtins",
            &impl_items,
            StdlibBarePublication::Prelude,
        );
        self.current_module_idx = saved_index;
        let embedded = std::sync::Arc::clone(&self.embedded_prelude);
        for (index, spec) in RECEIVER_MODULE_SPECS.iter().enumerate() {
            if let Some(selected) = self
                .selected_receiver_modules
                .get(spec.module_short)
                .cloned()
            {
                self.register_compiled_stdlib_receiver_impls(
                    spec.module_short,
                    &selected,
                    spec.extra_type_names,
                );
            } else if let Some(parsed) = embedded.receiver(index) {
                self.register_compiled_stdlib_receiver_impls(
                    spec.module_short,
                    parsed,
                    spec.extra_type_names,
                );
            }
        }
    }

    pub(super) fn register_embedded_builtin_externs(&mut self, items: &[Spanned<Item>]) {
        // Embedded resource owners use the same source extern declarations
        // and lifecycle contracts as imported modules. Their definitions do
        // not have a module-graph collection pass to register these later.
        let saved_module = self.current_module.replace("std.builtins".to_string());
        let saved_origin = self
            .registration_origin_module
            .replace("std.builtins".to_string());
        for (item, span) in items {
            if let Item::ExternBlock(block) = item {
                self.register_extern_block(block, span);
            }
        }
        self.current_module = saved_module;
        self.registration_origin_module = saved_origin;
        for (item, _) in items {
            if let Item::ExternBlock(block) = item {
                for function in &block.functions {
                    let canonical = format!("std.builtins.{}", function.name);
                    self.publish_stdlib_hew_function_binding(
                        function.name.to_string(),
                        &canonical,
                        StdlibBarePublication::Prelude,
                    );
                    self.builtin_call_targets.insert(
                        function.name.to_string(),
                        self.call_target_for_signature(&canonical),
                    );
                }
            }
        }
    }

    /// Pre-register one `pub trait` declared by `std/builtins.hew`.
    ///
    /// Seeds `trait_defs` under the bare, `builtins.`- and `std.builtins.`-
    /// qualified spellings, registers the trait's method signatures under the
    /// `std.builtins` module, and harvests its `#[lang_item("…")]` keys.
    /// Nothing here claims `type_def_spans` or `lang_item_spans`: a user file
    /// that declares its own `Display` (or builtins.hew itself, when it is the
    /// file under check) must re-register cleanly rather than collide with the
    /// seed.
    pub(super) fn pre_register_builtin_trait_shell(&mut self, tr: &TraitDecl, span: &Span) {
        let info = self.trait_shell_from_decl(
            tr,
            Some("std.builtins".to_string()),
            self.current_module_idx,
        );
        let canonical = format!("std.builtins.{}", tr.name);
        if !self
            .lookup_declaration(&canonical)
            .is_some_and(|id| self.trait_defs.contains_key(&id))
        {
            self.insert_trait_def(&canonical, info);
        }
        self.seed_trait_lang_items(tr, span);
    }

    pub(super) fn complete_builtin_trait(&mut self, tr: &TraitDecl, span: &Span) {
        let canonical = format!("std.builtins.{}", tr.name);
        let Some(trait_id) = self.lookup_declaration(&canonical) else {
            return;
        };
        let saved_registration = std::mem::replace(&mut self.in_stdlib_registration, true);
        self.register_trait_supers(trait_id, tr);
        let trait_scope = self.enter_primary_sig_scope(&[(tr.type_params.as_ref(), None)]);
        for trait_item in &tr.items {
            if let TraitItem::Method(method) = trait_item {
                self.register_trait_method_sig(trait_id, method, span);
            }
        }
        self.exit_primary_sig_scope(trait_scope);
        self.in_stdlib_registration = saved_registration;
    }

    /// Register the built-in `MonitorRef` surface so `monitor()` can return a
    /// Hew value type with `#[resource]` / `close()` behaviour in inline tests that
    /// do not have a stdlib search path.
    pub(super) fn register_builtin_monitor_ref_surface(&mut self) {
        let identity = "module:std.link_monitor";
        if self.registered_stdlib_hew_sources.contains(identity) {
            return;
        }
        self.registered_stdlib_hew_sources
            .insert(identity.to_string());
        let embedded = std::sync::Arc::clone(&self.embedded_prelude);
        if let Some(items) = embedded.monitor_items() {
            self.register_stdlib_hew_items(
                "link_monitor",
                "std.link_monitor",
                items,
                StdlibBarePublication::Prelude,
            );
            self.record_canonical_lifecycle_prelude_authority("std.link_monitor");
            // The on-disk stdlib path derives this from the `#[resource]` marker
            // in `stdlib_loader` (resource types are pushed into `drop_types`),
            // which makes the trait registry treat `MonitorRef` as move-only so
            // its inherent `close(self)` actually consumes the receiver. The
            // inline surface bypasses `stdlib_loader`, so mirror that derivation
            // here. A `#[resource]` record whose fields are all `Copy` would
            // otherwise derive `Copy` structurally and the consume-on-close move
            // would silently no-op. The consume detection comes from the
            // registered `close(consume self)` signature and `resource_close`.
            self.registry
                .register_drop_type(crate::TypeHead::Builtin(crate::BuiltinType::MonitorRef));
        }
    }

    /// Register the built-in `std.failure` surface so lifecycle hooks can
    /// name its payload types in their signatures without
    /// `import std.failure;`.  Inline tests (no stdlib search path) rely on
    /// this; on-disk programs reach the same types via the module graph.
    ///
    /// The whole shipped source registers, not a subset: publishing a binding
    /// whose declaration is not registered gives one declaration two answers
    /// (an `#[on(exit)]` payload then fails the hook ABI compare).
    /// `std::link_monitor` registers its full projection for the same reason.
    pub(super) fn register_builtin_failure_surface(&mut self) {
        let identity = "module:std.failure";
        if self.registered_stdlib_hew_sources.contains(identity) {
            return;
        }
        self.registered_stdlib_hew_sources
            .insert(identity.to_string());
        let embedded = std::sync::Arc::clone(&self.embedded_prelude);
        if let Some(cached) = embedded.failure() {
            // With a module graph, the real source walk owns function bodies
            // and signatures. Registering them here as well would duplicate
            // the same declaration; the embedded-only path still needs them.
            let has_search_paths = self.module_registry.has_search_paths();
            let items = if has_search_paths {
                &cached.without_functions
            } else {
                &cached.all
            };
            self.register_stdlib_hew_items(
                "failure",
                "std.failure",
                items,
                StdlibBarePublication::Prelude,
            );
            // Crash hooks and their public crash class are available through
            // the prelude, including field reads and variant construction.
            for source_name in ["CrashInfo", "CrashAction", "CrashKind", "DeliveryStage"] {
                self.bind_prelude_item("std.failure", source_name);
                self.canonical_lifecycle_import_authority.insert((
                    None,
                    source_name.to_string(),
                    format!("std.failure.{source_name}"),
                ));
            }
            // The linked-actor payloads (`CrashNotification` / `DownTarget`)
            // require an explicit `import std::failure` whenever the module
            // graph can supply that source. With no stdlib search path there
            // is no import to write — this compiled-in projection IS the
            // source — so the bootstrap carries the same source-path-proven
            // authority the import would have granted.
            if !has_search_paths {
                self.record_canonical_lifecycle_prelude_authority("std.failure");
            }
        }
    }

    /// Publish the import-free spellings of std.builtins-owned error enums.
    /// Their declarations were already registered by
    /// `register_builtins_hew_impls`; this adds only lexical prelude bindings
    /// and must never mint a second synthetic source owner.
    pub(super) fn register_builtin_error_prelude_bindings(&mut self) {
        for name in [
            "LinkError",
            "LookupError",
            "NodeError",
            "PublishError",
            "PeerInfo",
            "Visibility",
            "Publication",
            "ScopeFailure",
            "OffloadError",
            "Mailbox",
            "MailboxError",
        ]
        .into_iter()
        .chain(
            crate::actor_delivery::DECLARATIONS
                .iter()
                .map(|known| known.path().trim_start_matches("std.builtins.")),
        ) {
            let canonical = format!("std.builtins.{name}");
            if !self.is_registered_nominal_path(&canonical) {
                self.report_missing_builtins_declaration(name);
                continue;
            }
            self.known_types.insert(name.to_string());
            self.record_published_bare_type(name, &canonical);
            self.unqualified_to_module.insert(
                (
                    self.current_module.clone(),
                    self.current_module_idx,
                    name.to_string(),
                ),
                "std.builtins".to_string(),
            );
        }
    }

    /// The selected `std.builtins` source does not declare a type the prelude
    /// publishes: the std the compilation was given is incomplete.
    fn report_missing_builtins_declaration(&mut self, name: &str) {
        let file = self
            .defs
            .module_for_path("std.builtins")
            .and_then(|module| self.defs.module_source(module))
            .map_or_else(
                || "std/builtins.hew".to_string(),
                |source| source.display().to_string(),
            );
        let mut error = TypeError::new(
            TypeErrorKind::MalformedStdSource,
            0..0,
            format!(
                "the standard library is incomplete: `{file}` does not declare `{name}`, \
                 which the prelude requires"
            ),
        )
        .with_suggestion(
            "restore the toolchain's std/builtins.hew, or set HEW_STD to a complete std/ directory",
        );
        error.source_module = Some("std.builtins".to_string());
        self.errors.push(error);
    }

    /// Bind a `std.builtins` declaration to the compiler callable of its name,
    /// whose registered signature and endpoint every spelling of it uses.
    pub(super) fn document_builtin_callable(&mut self, declaration: crate::DefId) {
        if let Some(callable) = self
            .defs
            .lookup_builtin_callable(self.defs.name(declaration))
        {
            self.defs.document_callable(declaration, callable);
        }
    }

    pub(in crate::check) fn register_builtin_fn(
        &mut self,
        name: &str,
        params: Vec<Ty>,
        return_type: Ty,
    ) {
        self.register_builtin_sig(
            name,
            FnSig {
                params: params
                    .into_iter()
                    .map(crate::CallableParameter::borrowed)
                    .collect(),
                return_type,
                // Namespace-qualified compiler builtins registered here are
                // associated calls such as `Vec.new()` and `Node.start()`.
                associated: name.contains("::"),
                ..FnSig::default()
            },
        );
    }

    pub(in crate::check) fn register_builtin_fn_with_bounds(
        &mut self,
        name: &str,
        type_params: Vec<String>,
        bounded_by: Option<crate::LangItem>,
        build_sig: impl FnOnce(&[crate::ParamHead]) -> (Vec<Ty>, Ty),
    ) {
        let owner = self.defs.builtin_callable(name);
        let type_params: Vec<_> = type_params
            .into_iter()
            .enumerate()
            .map(|(index, name)| {
                crate::ParamHead::new(crate::TypeParamId::new(owner, index), Symbol::intern(&name))
            })
            .collect();
        let (params, return_type) = build_sig(&type_params);
        let params = params
            .into_iter()
            .map(crate::CallableParameter::borrowed)
            .collect();
        let mut bounds = ParamBounds::default();
        if let Some(trait_id) = bounded_by.and_then(|item| self.lang_trait(item)) {
            for param in &type_params {
                bounds.push(param.id, TraitRef::bare(trait_id));
            }
        }
        self.register_builtin_sig(
            name,
            FnSig {
                type_params,
                bounds,
                params,
                return_type,
                associated: name.contains("::"),
                ..FnSig::default()
            },
        );
    }

    pub(super) fn register_builtin_sig(&mut self, name: &str, mut sig: FnSig) {
        use crate::runtime_call::{RuntimeCallFamily, ServiceOp};
        if name.contains('.') {
            self.module_fn_exports.insert(name.to_string());
        }
        let declaration = self.defs.builtin_callable(name);
        // Record executable runtime authority at builtin-registration time.
        // `fn_sigs` itself intentionally remains an open-set lookup index: it
        // can contain user and imported-source functions.  No call-site may
        // infer a runtime endpoint merely because a signature happens to have
        // a runtime-looking name.
        // Namespace-qualified builtins retain their exact runtime row symbols.
        let runtime_symbol = match name {
            "Node::peer" => "hew_node_peer_new".to_string(),
            "Node::publish" => "hew_node_publish".to_string(),
            "Node::lookup" => "hew_node_lookup_new".to_string(),
            "link" | "monitor" | "unlink" => format!("hew_actor_{name}"),
            _ => format!("hew_{name}"),
        };
        let target = crate::stdlib_catalog_identity::monomorphic_callable_identity(name)
            .and_then(crate::runtime_call::RuntimeCallFamily::from_catalog_endpoint)
            .or_else(|| crate::runtime_call::RuntimeCallFamily::from_c_symbol(&runtime_symbol))
            .map_or_else(
                || CallTarget::Builtin {
                    endpoint: name.to_string(),
                },
                CallTarget::Runtime,
            );
        if matches!(
            target,
            CallTarget::Runtime(RuntimeCallFamily::Service(ServiceOp::Publish))
        ) {
            sig.params[2].ownership = crate::ParameterOwnership::Consume;
            sig.param_names = vec!["name".into(), "actor".into(), "visibility".into()];
        }
        self.fn_sigs.insert(declaration, sig);
        // Effects belong to these compiler declarations, so a source shadow
        // retains its separately checked declaration identity and body effect.
        if matches!(
            target,
            CallTarget::Runtime(RuntimeCallFamily::Service(ServiceOp::Lookup))
        ) || crate::stdlib_catalog_identity::is_timer_wait(name)
        {
            self.effect_graph.builtin_suspensions.insert(target.clone());
        }
        self.builtin_call_targets.insert(name.to_string(), target);
    }

    /// Canonical receiver key used by the primitive-and-builtin trait impl
    /// table.  Returns `Some(canonical)` for any receiver kind whose user
    /// trait impls cannot be hung off `type_defs`:
    ///
    /// * Primitives — keyed by `Ty::canonical_lowering_name()`.  This collapses
    ///   the user-facing alias set (`isize` → `i64`) so registration and
    ///   dispatch agree on a single key.  `int` and `Int` are no longer
    ///   accepted; the resolver hard-errors at the type-position lookup.
    /// * Compiler-builtin generics `Vec`, `HashMap`, `HashSet`, `Generator`,
    ///   and the synthetic iterator cursors — keyed by their
    ///   catalog name; these lack a user-selectable nominal declaration entry
    ///   that executable impl dispatch can safely attach methods to.
    ///
    /// * Tuples and fixed arrays, which have no declaration at all.
    ///
    /// Returns `None` for receivers that already flow through `type_defs`
    /// (user structs, actors, opaque handle types).
    #[must_use]
    pub(crate) fn canonical_primitive_or_builtin_key(ty: &Ty) -> Option<String> {
        if matches!(ty, Ty::Generator { .. }) {
            return Some(BuiltinType::Generator.canonical_name().to_string());
        }
        match ty {
            Ty::Tuple(elements) if !elements.is_empty() => return Some("tuple".to_string()),
            Ty::Array(..) => return Some("array".to_string()),
            _ => {}
        }
        if let Some(canonical) = ty.canonical_lowering_name() {
            return Some(canonical.to_string());
        }
        if let Ty::Named {
            head: crate::TypeHead::Builtin(builtin),
            ..
        } = ty
        {
            if let Some(identity) = match builtin {
                BuiltinType::VecIter => Some("std.builtins.VecIter"),
                BuiltinType::HashMapIter => Some("std.builtins.HashMapIter"),
                _ => None,
            } {
                return Some(identity.to_string());
            }
            // An actor is the type of its handle, so an actor handle's
            // canonical key is the actor's own nominal, never a builtin
            // presentation name.
            if builtin.is_collection()
                || matches!(builtin, BuiltinType::Generator | BuiltinType::Instant)
            {
                return Some(builtin.canonical_name().to_string());
            }
        }
        None
    }

    /// Canonical receiver key at an impl declaration. Context-free raw-name
    /// lookup intentionally excludes synthetic cursors because a user may
    /// declare the same leaf. The provenance-aware resolver admits them only
    /// while registering their shipped stdlib declarations.
    pub(super) fn canonical_primitive_or_builtin_key_for_impl_name(
        &self,
        name: &str,
    ) -> Option<String> {
        Self::canonical_primitive_or_builtin_key_from_name(name).or_else(|| {
            self.resolved_builtin_type(name)
                .filter(|builtin| {
                    matches!(builtin, BuiltinType::VecIter | BuiltinType::HashMapIter)
                })
                .map(|builtin| match builtin {
                    BuiltinType::VecIter => "std.builtins.VecIter".to_string(),
                    BuiltinType::HashMapIter => "std.builtins.HashMapIter".to_string(),
                    _ => unreachable!("filter admits only compiler carrier builtins"),
                })
        })
    }

    /// Same as [`Self::canonical_primitive_or_builtin_key`] but accepts the
    /// raw type-name string seen at impl-block registration (e.g. `"int"`,
    /// `"string"`, `"Vec"`).  Returns `None` for names that aren't primitive
    /// aliases or compiler-builtin generics.
    #[must_use]
    pub(in crate::check) fn canonical_primitive_or_builtin_key_from_name(
        name: &str,
    ) -> Option<String> {
        if let Some(prim) = Ty::from_name(name) {
            return Self::canonical_primitive_or_builtin_key(&prim);
        }
        if let Some(builtin) = crate::lookup_builtin_type(name) {
            if builtin.is_collection()
                || matches!(builtin, BuiltinType::Generator | BuiltinType::Instant)
            {
                return Some(builtin.canonical_name().to_string());
            }
        }
        None
    }

    /// Snapshot the compiler-assumed part of the implicit prelude before source
    /// registration begins.
    ///
    /// The prelude manifest is deliberately broader than this protected set:
    /// ordinary builtins remain normal lexical bindings and may be shadowed by
    /// user declarations. Only declaration-level lang items plus the core
    /// enum/desugaring heads below are names the compiler cannot let source
    /// replace without changing language semantics.
    pub(in crate::check) fn capture_protected_prelude_bindings(&mut self) {
        self.protected_prelude_bindings.clear();
        self.protected_prelude_declaration_collisions.clear();

        let authority = crate::stdlib_authority::authority();
        let prelude_exports = authority.prelude_exports();
        let mut protected_names: HashSet<String> = authority
            .lang_items()
            .iter()
            // An operator always names its canonical declaration, even when
            // a source trait shadows its short name in a written bound.
            .filter(|(item, _)| !crate::LangItem::ARITHMETIC.contains(item))
            .map(|(_, binding)| binding)
            .filter(|binding| {
                matches!(
                    binding.kind,
                    crate::stdlib_authority::AuthorityDeclarationKind::Type
                        | crate::stdlib_authority::AuthorityDeclarationKind::Trait
                )
            })
            .map(|binding| binding.declaration.clone())
            .collect();
        // Option/Result construction and propagation, plus for-loop
        // conversion, are compiler desugarings whose declarations predate the
        // corresponding lang-item annotations. Interceptor delivery types
        // also require the canonical prelude declaration at every site.
        protected_names.extend(
            [
                "Option",
                "Result",
                "IntoIterator",
                "MetaKey",
                "TraceContext",
                "TraceId",
                "SpanId",
            ]
            .into_iter()
            .map(str::to_string),
        );

        for export in prelude_exports {
            let source_name = &export.name;
            let binding = export.alias.as_ref().unwrap_or(source_name);
            if protected_names.contains(source_name) {
                self.protected_prelude_bindings
                    .insert(binding.clone(), export.module.clone());
            }
        }
    }

    pub(in crate::check) fn reject_protected_prelude_declaration(
        &mut self,
        name: &str,
        span: &Span,
    ) -> bool {
        let owner = self.current_module.clone();
        self.reject_protected_prelude_declaration_for_owner(owner.as_deref(), name, span)
    }

    /// Reject a user declaration that would replace an always-in-scope prelude
    /// binding. Authority follows the declaration's owner, not whichever
    /// importer happens to be active while that declaration is published.
    pub(super) fn reject_protected_prelude_declaration_for_owner(
        &mut self,
        declaration_owner: Option<&str>,
        name: &str,
        span: &Span,
    ) -> bool {
        let compiling_canonical_stdlib = self.allows_prelude_redeclaration()
            || self.in_stdlib_registration
            || self
                .canonical_std_module_sources
                .contains(declaration_owner.unwrap_or_default())
            || (declaration_owner.is_none() && !self.canonical_std_root_sources.is_empty());
        if compiling_canonical_stdlib || !self.protected_prelude_bindings.contains_key(name) {
            return false;
        }
        // The refused declaration binds nothing: the name keeps naming the
        // prelude's declaration.
        if let Some(module) = declaration_owner.map_or_else(
            || self.defs.root_module(),
            |owner| self.defs.module_for_path(owner),
        ) {
            let namespace = self.scopes.namespace_of(module);
            self.scopes
                .unbind_item(namespace, Ident::from_symbol(Symbol::intern(name)));
        }
        let declaration_key = (declaration_owner.map(str::to_string), name.to_string());
        if self
            .protected_prelude_declaration_collisions
            .insert(declaration_key)
        {
            let mut error = TypeError::new(
                TypeErrorKind::PreludeDeclCollision,
                span.clone(),
                format!(
                    "declaration `{name}` collides with the protected prelude binding `{name}`"
                ),
            );
            // A peer file of a directory module reports in that file.
            let peer_file = self.current_item_source.as_ref().filter(|file| {
                declaration_owner
                    .and_then(|owner| self.module_source_paths.get(owner))
                    .is_some_and(|files| files.contains(file))
            });
            error.source_module = self
                .item_file_routing_token(declaration_owner, peer_file)
                .or_else(|| declaration_owner.map(str::to_string));
            self.errors.push(error);
        }
        true
    }

    /// Diagnose protected-prelude declarations in every non-root module once,
    /// including private declarations that are never published by an import.
    pub(in crate::check) fn reject_non_root_protected_prelude_declarations(
        &mut self,
        program: &Program,
    ) {
        let Some(module_graph) = &program.module_graph else {
            return;
        };
        for module_id in &module_graph.topo_order {
            if *module_id == module_graph.root {
                continue;
            }
            let Some(module) = module_graph.modules.get(module_id) else {
                continue;
            };
            let owner = module_id.dotted();
            let item_sources = module_graph.item_sources.get(&owner);
            for (index, (item, span)) in module.items.iter().enumerate() {
                let name = match item {
                    Item::Const(item) => Some(item.name.name.as_str()),
                    Item::TypeDecl(item) => Some(item.name.name.as_str()),
                    Item::TypeAlias(item) => Some(item.name.name.as_str()),
                    Item::Trait(item) => Some(item.name.name.as_str()),
                    Item::Function(item) => Some(item.name.name.as_str()),
                    Item::Actor(item) => Some(item.name.name.as_str()),
                    Item::Supervisor(item) => Some(item.name.name.as_str()),
                    Item::Machine(item) => Some(item.name.name.as_str()),
                    Item::Record(item) => Some(item.name.name.as_str()),
                    Item::Macro(_)
                    | Item::MacroCall(_)
                    | Item::Import(_)
                    | Item::Impl(_)
                    | Item::ExternBlock(_) => None,
                };
                if let Some(name) = name {
                    let previous = std::mem::replace(
                        &mut self.current_item_source,
                        item_sources.and_then(|files| files.get(index)).cloned(),
                    );
                    self.reject_protected_prelude_declaration_for_owner(Some(&owner), name, span);
                    self.current_item_source = previous;
                }
            }
        }
    }
}
