// Re-export the parent check module's public items so that each submodule
// (and their inner `mod` blocks) can reach them via `use super::*`.
pub(super) use super::coerce::common_integer_type;
pub(super) use super::methods::RecordCloneAdmissibility;
#[allow(
    clippy::wildcard_imports,
    reason = "submodules mirror the legacy check namespace during the split"
)]
pub(super) use super::*;
pub(super) use crate::check::registration::StdlibBarePublication;
pub(super) use crate::eq_eligibility::{ty_is_eq_eligible, EqEligibility};
pub(super) use crate::module_registry::ModuleRegistry;
pub(super) use crate::BuiltinType;
pub(super) use hew_parser::ast::IntRadix;
pub(super) use hew_parser::ast::{ImportName, TraitMethod, TypeExpr, Visibility};
pub(super) use hew_parser::module::{Module, ModuleGraph, ModulePath};

mod actor_delivery;
mod actor_fields;
mod argument_moves;
mod arithmetic;
mod async_io;
mod basic;
mod branch_join;
mod builtins;
mod callables;
mod callback_contracts;
mod collections;
mod compile_time_checks;
mod constants;
mod control_flow;
mod encoding_values;
mod entry_exit;
mod everyday;
mod exhaustiveness;
mod exhaustiveness_properties;
mod extern_fn;
mod genblocks;
mod generator_effects;
mod generics;
mod handles;
mod imports;
mod indexing;
mod infer;
mod intrinsics;
mod lints;
mod machines;
mod modules;
mod mut_receiver;
mod numeric_meeting;
mod opaque_resources;
mod option_none;
mod optional_control_flow;
mod output;
mod own_methods;
mod pattern_conditions;
mod patterns;
mod projection_bounds;
mod range_patterns;
mod records;
mod result_drop;
mod select;
mod supervisor;
mod suspension_effects;
mod traits;
mod value_param_mutation;
mod wasm;
mod wire;

// Shared test helpers used across multiple submodules.

/// Facts belonging to the authored single-module fixture, excluding prelude bodies.
pub(super) fn root_values<T>(
    facts: &rustc_hash::FxHashMap<SpanKey, T>,
) -> impl Iterator<Item = &T> {
    module_values(facts, 0)
}

/// Facts from a fixture's authored source file, using its module graph index.
pub(super) fn module_values<T>(
    facts: &rustc_hash::FxHashMap<SpanKey, T>,
    module_idx: u32,
) -> impl Iterator<Item = &T> {
    facts
        .iter()
        .filter(move |(key, _)| key.module_idx == module_idx)
        .map(|(_, value)| value)
}

/// Build a single-module program whose one module has the given dotted path
/// (e.g. `["std", "math"]`) and contains `source`'s items.
pub(super) fn check_source_in_module(source: &str, module_path: Vec<String>) -> TypeCheckOutput {
    check_source_in_module_with_index(source, module_path).0
}

pub(super) fn check_source_in_module_with_index(
    source: &str,
    module_path: Vec<String>,
) -> (TypeCheckOutput, u32) {
    check_source_in_module_with_prelude_policy(source, module_path, false)
}

/// Exercise identity defenses below the public prelude-collision gate.
pub(super) fn check_source_in_module_allowing_prelude_redeclaration(
    source: &str,
    module_path: Vec<String>,
) -> TypeCheckOutput {
    check_source_in_module_with_prelude_policy(source, module_path, true).0
}

fn check_source_in_module_with_prelude_policy(
    source: &str,
    module_path: Vec<String>,
    allow_prelude_redeclaration: bool,
) -> (TypeCheckOutput, u32) {
    let parsed = hew_parser::parse(source);
    assert!(
        parsed.errors.is_empty(),
        "module source must parse cleanly, got: {:?}",
        parsed.errors
    );
    let root_id = ModulePath::root();
    let mod_id = ModulePath::new(module_path);
    let module = Module {
        id: mod_id.clone(),
        items: parsed.program.items.into(),
        imports: vec![],
        source_paths: vec![],
        doc: None,
    };
    let mut mg = ModuleGraph::new(root_id.clone());
    mg.add_module(module).unwrap();
    mg.topo_order = vec![mod_id.clone(), root_id];
    let module_idx = mg
        .file_span_indices()
        .module_base(&mod_id)
        .expect("authored module index");
    let program = Program {
        expansions: hew_parser::macro_syntax::ExpansionMap::default(),
        module_graph: Some(mg),
        items: vec![],
        module_doc: None,
    };
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    checker.allow_prelude_redeclaration = allow_prelude_redeclaration;
    (checker.check_program(&program), module_idx)
}

/// Like [`check_source_in_module`], but gives the graph node the real shipped
/// stdlib source path. This exercises the same authority proof that production
/// module loading uses; a module merely named `std.math` is deliberately not a
/// compiler floor.
pub(super) fn check_source_in_canonical_std_module(
    source: &str,
    module_path: &[String],
) -> TypeCheckOutput {
    check_source_in_canonical_std_module_with_index(source, module_path).0
}

pub(super) fn check_source_in_canonical_std_module_with_index(
    source: &str,
    module_path: &[String],
) -> (TypeCheckOutput, u32) {
    let parsed = hew_parser::parse(source);
    assert!(
        parsed.errors.is_empty(),
        "module source must parse cleanly: {:?}",
        parsed.errors
    );
    let root_id = ModulePath::root();
    let mod_id = ModulePath::new(module_path.to_vec());
    let leaf = module_path.last().expect("canonical std module has a leaf");
    let module_base = std::path::Path::new(env!("CARGO_MANIFEST_DIR"))
        .ancestors()
        .nth(2)
        .expect("hew-types has a workspace parent")
        .join("std")
        .join(module_path.iter().skip(1).collect::<std::path::PathBuf>());
    let flat_source = module_base.with_extension("hew");
    let source_path = if flat_source.is_file() {
        flat_source
    } else {
        module_base.join(format!("{leaf}.hew"))
    };
    let module = Module {
        id: mod_id.clone(),
        items: parsed.program.items.into(),
        imports: vec![],
        source_paths: vec![source_path],
        doc: None,
    };
    let mut mg = ModuleGraph::new(root_id.clone());
    mg.add_module(module).unwrap();
    mg.topo_order = vec![mod_id.clone(), root_id];
    let module_idx = mg
        .file_span_indices()
        .module_base(&mod_id)
        .expect("authored module index");
    let program = Program {
        expansions: hew_parser::macro_syntax::ExpansionMap::default(),
        module_graph: Some(mg),
        items: vec![],
        module_doc: None,
    };
    (
        Checker::new(test_registry()).check_program(&program),
        module_idx,
    )
}

pub(super) fn make_int_literal(n: i128, span: Span) -> Spanned<Expr> {
    (
        Expr::Literal(Literal::Integer {
            value: n,
            radix: IntRadix::Decimal,
        }),
        span,
    )
}

pub(super) fn make_bool_literal(b: bool, span: Span) -> Spanned<Expr> {
    (Expr::Literal(Literal::Bool(b)), span)
}

/// Helper: parse + typecheck, return (errors, warnings).
pub(super) fn parse_and_check(source: &str) -> (Vec<TypeError>, Vec<TypeError>) {
    let result = hew_parser::parse(source);
    assert!(
        result.errors.is_empty(),
        "unexpected parse errors: {:?}",
        result.errors
    );
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let output = checker.check_program(&result.program);
    (output.errors, output.warnings)
}

pub(super) fn parse_and_check_with_stdlib(source: &str) -> (Vec<TypeError>, Vec<TypeError>) {
    let result = hew_parser::parse(source);
    assert!(
        result.errors.is_empty(),
        "unexpected parse errors: {:?}",
        result.errors
    );
    let mut checker = Checker::new(test_registry());
    let output = checker.check_program(&result.program);
    (output.errors, output.warnings)
}

/// Helper: build a simple pub function declaration.
pub(super) fn make_pub_fn(name: &str, params: Vec<Param>, ret: Option<TypeExpr>) -> FnDecl {
    FnDecl {
        origin: hew_parser::ast::DeclarationOrigin::Authored,
        attributes: vec![],
        is_generator: false,
        visibility: Visibility::Pub,
        name: Ident::new(name),
        type_params: None,
        params,
        return_type: ret.map(|te| (te, 0..0)),
        where_clause: None,
        body: Block {
            stmts: vec![],
            trailing_expr: Some(Box::new(make_int_literal(0, 0..1))),
        },
        doc_comment: None,
        decl_span: 0..0,
        fn_span: 0..0,
        intrinsic: None,
        consumes_self: false,
    }
}

/// Helper: build a private (non-pub) function declaration.
pub(super) fn make_priv_fn(name: &str) -> FnDecl {
    FnDecl {
        origin: hew_parser::ast::DeclarationOrigin::Authored,
        attributes: vec![],
        is_generator: false,
        visibility: Visibility::Private,
        name: Ident::new(name),
        type_params: None,
        params: vec![],
        return_type: Some((
            TypeExpr::Named {
                path: hew_parser::ast::Path::single(hew_parser::ast::Ident::new("i32"), 0..0),
                type_args: None,
            },
            0..0,
        )),
        where_clause: None,
        body: Block {
            stmts: vec![],
            trailing_expr: Some(Box::new(make_int_literal(0, 0..1))),
        },
        doc_comment: None,
        decl_span: 0..0,
        fn_span: 0..0,
        intrinsic: None,
        consumes_self: false,
    }
}

/// Helper: build an `ImportDecl` with resolved items.
pub(super) fn make_user_import(
    path: &[&str],
    spec: Option<ImportSpec>,
    items: Vec<Spanned<Item>>,
) -> ImportDecl {
    ImportDecl {
        path: hew_parser::ast::Path::from_spellings(path),
        spec,
        selection_trailing_comma: false,
        module_alias: None,
        file_path: None,
        resolved_items: Some(items.into()),
        resolved_item_source_paths: Vec::new(),
        resolved_source_paths: Vec::new(),
    }
}

/// Helper: type-check a program with given items.
pub(super) fn check_items(items: Vec<Spanned<Item>>) -> TypeCheckOutput {
    let program = Program {
        expansions: hew_parser::macro_syntax::ExpansionMap::default(),
        module_graph: None,
        items,
        module_doc: None,
    };
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    checker.check_program(&program)
}

/// Build a minimal `Checker` with a trait registered in `trait_defs`, and the
/// trait's declaration.
///
/// The trait is method-only (no associated types, no generic methods) unless
/// the caller opts in via the `with_assoc` / `with_generic_method` flags.
pub(super) fn make_checker_with_trait(
    trait_name: &str,
    method_names: &[&str],
    with_assoc: bool,
    with_generic_method: bool,
) -> (Checker, crate::DefId) {
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));

    let mut items: Vec<hew_parser::ast::TraitItem> = method_names
        .iter()
        .map(|name| {
            let type_params = if with_generic_method {
                Some(vec![TypeParam {
                    name: Ident::new("U"),
                    span: 0..0,
                    bounds: vec![],
                }])
            } else {
                None
            };
            TraitItem::Method(TraitMethod {
                attributes: vec![],
                consumes_self: false,
                suspends: false,
                name: Ident::new(name),
                type_params,
                params: vec![Param {
                    default: None,
                    default_provider: None,
                    name: Ident::new("val"),
                    name_span: 0..0,
                    ty: (
                        TypeExpr::Named {
                            path: hew_parser::ast::Path::single(
                                hew_parser::ast::Ident::new("Self"),
                                0..0,
                            ),
                            type_args: None,
                        },
                        0..4,
                    ),
                    is_mutable: false,
                    is_consume: false,
                    is_receiver: true,
                }],
                return_type: None,
                where_clause: None,
                body: None,
                span: 0..0,
                doc_comment: None,
                lang_item: None,
            })
        })
        .collect();

    if with_assoc {
        items.push(TraitItem::AssociatedType {
            name: Ident::new("Output"),
            default: None,
            bounds: vec![],
            span: 0..0,
        });
    }

    let td = TraitDecl {
        visibility: hew_parser::ast::Visibility::Private,
        name: Ident::new(trait_name),
        type_params: None,
        super_traits: None,
        items,
        doc_comment: None,
        lang_item: None,
    };

    let info = checker.trait_info_from_decl(&td, None, 0);
    let trait_id = checker.test_trait_def(trait_name, info);
    (checker, trait_id)
}

pub(super) fn make_test_type_def(
    name: &str,
    type_params: Vec<crate::ParamHead>,
    methods: HashMap<String, FnSig>,
) -> TypeDef {
    TypeDef {
        kind: TypeDefKind::Struct,
        name: name.to_string(),
        type_params,
        bounds: crate::check::ParamBounds::default(),
        fields: HashMap::default(),
        variants: HashMap::default(),
        implicit_variant_fields: HashMap::default(),
        methods,
        doc_comment: None,
        field_order: vec![],
        is_indirect: false,
    }
}

/// Build a minimal two-module `Program`: a root module (empty) and a single
/// non-root module `mymod` containing the supplied items.
pub(super) fn make_program_with_module_graph(non_root_items: Vec<Spanned<Item>>) -> Program {
    let root_id = ModulePath::root();
    let non_root_id = ModulePath::new(["mymod"]);

    let root_module = Module {
        id: root_id.clone(),
        items: vec![].into(),
        imports: vec![],
        source_paths: vec![],
        doc: None,
    };
    let non_root_module = Module {
        id: non_root_id.clone(),
        items: non_root_items.into(),
        imports: vec![],
        source_paths: vec![],
        doc: None,
    };

    let mut mg = ModuleGraph::new(root_id.clone());
    mg.add_module(root_module).unwrap();
    mg.add_module(non_root_module).unwrap();
    // Dependency order: non-root first, then root (root depends on mymod).
    mg.topo_order = vec![non_root_id, root_id];

    Program {
        expansions: hew_parser::macro_syntax::ExpansionMap::default(),
        module_graph: Some(mg),
        items: vec![],
        module_doc: None,
    }
}

/// Module registry with the repo root as a search path, so stdlib
/// modules (e.g. `std::encoding::json`) can be loaded during tests.
pub(super) fn test_registry() -> ModuleRegistry {
    let repo_root = std::path::PathBuf::from(env!("CARGO_MANIFEST_DIR"))
        .ancestors()
        .nth(2)
        .unwrap()
        .to_path_buf();
    ModuleRegistry::new(vec![repo_root])
}

pub(super) fn check_source(source: &str) -> TypeCheckOutput {
    let parse_result = hew_parser::parse(source);
    assert!(
        parse_result.errors.is_empty(),
        "check_source should parse cleanly, got: {:#?}",
        parse_result.errors
    );
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    checker.check_program(&parse_result.program)
}

/// Exercise identity defenses below the public prelude-collision gate.
pub(super) fn check_source_allowing_prelude_redeclaration(source: &str) -> TypeCheckOutput {
    let parse_result = hew_parser::parse(source);
    assert!(
        parse_result.errors.is_empty(),
        "test source should parse cleanly, got: {:#?}",
        parse_result.errors
    );
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    checker.allow_prelude_redeclaration = true;
    checker.check_program(&parse_result.program)
}

#[test]
fn test_empty_program() {
    let output = check_source("");
    assert!(output.errors.is_empty());
}

#[test]
fn result_field_access_requires_handling_the_result() {
    let output = check_source(
        "type Record {\n    value: i64;\n}\n\nfn main() {\n    let result: Result<Record, string> = .Ok(Record { value: 3 });\n    let _value = result.value;\n}\n",
    );
    assert!(
        output.errors.iter().any(|error| {
            error.kind == TypeErrorKind::UndefinedField && error.message.contains("value")
        }),
        "unhandled Result field access must produce a source diagnostic: {:?}",
        output.errors
    );
}

#[test]
fn tuple_numeric_field_access_out_of_bounds_is_rejected() {
    let output = check_source("fn main() -> i64 { let t = (1, false); t.2 }");
    assert!(
        output.errors.iter().any(|error| {
            error.kind == TypeErrorKind::UndefinedField
                && error.message.contains("tuple index 2 out of range")
        }),
        "expected tuple index out-of-range UndefinedField error, got: {:#?}",
        output.errors
    );
}

/// A named field on a tuple is a source error, reported once, and an index
/// too large for any tuple is out of range rather than unknown.
#[test]
fn tuple_named_field_access_is_one_undefined_field_error() {
    for access in ["t.r", "t.0.x", "t.99999999999999999999"] {
        let output = check_source(&format!(
            "fn main() -> i64 {{ let t = ((1, 2), 3); {access}; 0 }}"
        ));
        assert_eq!(output.errors.len(), 1, "{access}: {:#?}", output.errors);
        assert_eq!(
            output.errors[0].kind,
            TypeErrorKind::UndefinedField,
            "{access}: {:#?}",
            output.errors
        );
    }
}

#[test]
fn user_impl_drop_rejected_fail_closed() {
    let output = check_source(
        r"type Token {
    id: i64;
}

impl Drop for Token {
    fn drop(self) {
        println(self.id);
    }
}

fn main() {
    let _token = Token { id: 1 };
}
",
    );
    assert!(
        output
            .errors
            .iter()
            .any(|error| error.kind == TypeErrorKind::DropImpl),
        "expected fail-closed impl Drop diagnostic, got: {:#?}",
        output.errors
    );
}

#[test]
fn freshen_inner_recurses_into_pointer_pointee_vars() {
    let checker = Checker::new(ModuleRegistry::new(vec![]));
    let original = TypeVar::fresh();
    let ty = Ty::Pointer {
        is_mutable: false,
        pointee: Box::new(Ty::Var(original)),
    };
    let mut mapping = HashMap::default();

    let freshened = checker.freshen_inner(&ty, &mut mapping);

    let Ty::Pointer { pointee, .. } = freshened else {
        panic!("expected pointer type");
    };
    let Ty::Var(fresh) = *pointee else {
        panic!("expected freshened pointee var");
    };

    assert_ne!(fresh, original);
    assert_eq!(mapping.get(&original.0), Some(&Ty::Var(fresh)));
}

#[test]
fn freshen_inner_recurses_into_trait_object_bound_args() {
    let checker = Checker::new(ModuleRegistry::new(vec![]));
    let original = TypeVar::fresh();
    let ty = Ty::TraitObject {
        traits: vec![crate::ty::TraitObjectBound {
            trait_name: "Iterator".to_string(),
            trait_id: None,
            args: vec![Ty::Var(original)],
            assoc_bindings: vec![],
        }],
    };
    let mut mapping = HashMap::default();

    let freshened = checker.freshen_inner(&ty, &mut mapping);

    let Ty::TraitObject { traits } = freshened else {
        panic!("expected trait object type");
    };
    let [bound] = traits.as_slice() else {
        panic!("expected one trait bound");
    };
    let [Ty::Var(fresh)] = bound.args.as_slice() else {
        panic!("expected freshened trait-object arg var");
    };

    assert_ne!(*fresh, original);
    assert_eq!(mapping.get(&original.0), Some(&Ty::Var(*fresh)));
}

#[test]
fn public_cancellation_tokens_direct_programmers_to_structured_cancellation() {
    let output = check_source("fn observe(consume token: CancellationToken) {} ");
    assert!(
        output
            .errors
            .iter()
            .any(|error| error.kind == TypeErrorKind::UndefinedType
                && error.message.contains("scope, fork and select")),
        "{:#?}",
        output.errors
    );
}

impl Checker {
    /// A declaration row in this checker's own table, for tests that register
    /// definitions by hand.
    pub(super) fn test_declaration(&mut self, path: &str) -> crate::NominalId {
        crate::NominalId::from_minted_declaration(self.defs.mint_for_test(path))
    }

    /// Bind a fixture nominal as a root declaration.
    pub(super) fn test_root_nominal(&mut self, name: &str) -> crate::NominalId {
        let root = self
            .defs
            .root_module()
            .unwrap_or_else(|| self.defs.mint_synthetic_root());
        let nominal = self.test_declaration(name);
        self.scopes
            .declare_item(root, Ident::new(name), super::scope::Binding::Type(nominal));
        nominal
    }

    /// File a hand-built signature under a fresh declaration row spelled
    /// `key`.
    pub(super) fn test_fn_sig(&mut self, key: &str, sig: FnSig) {
        let declaration = self.defs.mint_for_test(key);
        if let Some((owner, name)) = key.rsplit_once('.') {
            let module = self.defs.mint_module(owner, &[]);
            self.scopes.declare_item(
                module,
                Ident::new(name),
                super::scope::Binding::Fn(declaration),
            );
        }
        self.insert_fn_sig(declaration, sig);
    }

    pub(super) fn test_method_sig(&mut self, owner: crate::NominalId, name: &str, sig: FnSig) {
        let declaration = self
            .defs
            .mint_for_test(format!("{}::{name}", self.defs.path(owner.declaration())));
        self.dispatch.insert_generic(
            self.head_of_declaration(owner),
            super::dispatch_table::MethodOwner::Inherent,
            Symbol::intern(name),
            declaration,
        );
        self.insert_fn_sig(declaration, sig);
    }

    /// File a hand-built trait under a fresh declaration row spelled `key`.
    pub(super) fn test_trait_def(&mut self, key: &str, info: TraitInfo) -> crate::DefId {
        let declaration = self.defs.mint_for_test(key);
        self.trait_defs.insert(declaration, info);
        declaration
    }

    /// The named type of a hand-registered declaration (see
    /// [`Self::test_declaration`]); a path nothing declared is a fixture
    /// nominal no definition answers to.
    pub(super) fn test_named(&self, path: &str, args: Vec<Ty>) -> Ty {
        let id = self.defs.lookup_path(path).map_or_else(
            || crate::NominalId::for_test(path),
            crate::NominalId::of_declaration,
        );
        Ty::named_head(
            crate::TypeHead::Nominal(crate::NominalHead::new(id, path)),
            args,
        )
    }
}

#[test]
fn misspelt_members_point_at_the_name_and_offer_the_local_spelling() {
    for (source, typo, suggestion) in [
        ("type Line { amount: i64; } fn f() -> Line { Line { amunt: 1 } }", "amunt", "amount"),
        ("trait Rate { fn charge(self) -> i64; } fn f<T: Rate>(x: T) -> i64 { x.chrge() }", "chrge", "charge"),
        ("machine Door { events { Open; } state Shut; on Open: Shut => Shut; } fn main() { var d = Door.Sht; let _ = d.step(.Open); }", "Sht", "Shut"),
    ] {
        let result = check_source(source);
        assert_eq!(result.errors.len(), 1, "{:?}", result.errors);
        let error = &result.errors[0];
        assert_eq!(&source[error.span.clone()], typo);
        assert!(error.suggestions.iter().any(|name| name == suggestion), "{error:?}");
    }
}

#[test]
fn a_task_in_place_of_its_result_explains_await_first() {
    let result = check_source("fn f() -> i64 { 4 } fn g() -> i64 { let t = fork f(); t }");
    assert!(
        result.errors[0]
            .suggestions
            .iter()
            .any(|s| s.contains("await")),
        "{:?}",
        result.errors
    );
}
