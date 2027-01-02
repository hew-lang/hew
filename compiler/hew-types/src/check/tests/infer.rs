#[allow(
    clippy::wildcard_imports,
    reason = "submodules mirror the legacy check namespace during the split"
)]
pub(super) use super::*;

#[test]
fn inferred_literal_result_uses_the_same_width_in_body_signature_and_callers() {
    let producer = "fn amount() -> _ { let value = 500; value }";
    let caller = "fn use_amount() { let chosen: i32 = forward(); }";
    let forward = "fn forward() -> _ { amount() }";
    for declarations in [[producer, caller, forward], [caller, forward, producer]] {
        let source = declarations.join("\n");
        let output = check_source(&source);
        assert!(output.errors.is_empty(), "{:?}", output.errors);
        for name in ["amount", "forward"] {
            assert_eq!(output.sigs()[name].return_type, Ty::I32);
        }
        let start = source.find("500").unwrap();
        assert_eq!(
            output.expr_types[&SpanKey::in_module(&(start..start + 3), 0)],
            Ty::I32
        );
    }
}

#[test]
fn conflicting_calls_cannot_specialize_a_monomorphic_literal_result() {
    for uses in [
        "let a: i32 = count(); let b: i64 = count();",
        "let b: i64 = count(); let a: i32 = count();",
    ] {
        let source = format!("fn main() {{ {uses} }} fn count() -> _ {{ 5 }}");
        let output = check_source(&source);
        let [error] = output.errors.as_slice() else {
            panic!("{source}: {:?}", output.errors)
        };
        let wide = source.find("i64 = count()").unwrap() + "i64 = ".len();
        assert_eq!(error.span, wide..wide + "count()".len(), "{source}");
        assert_eq!(
            error.kind,
            TypeErrorKind::Mismatch {
                expected: "i64".into(),
                actual: "i32".into()
            },
            "{source}"
        );
    }
}

#[test]
fn num_literal_binding_fits_every_instance() {
    let valid = check_source(
        "fn cost<T: Num>(price: T) -> T { let fee = 127; let total = price + fee; total / 2 }",
    );
    assert!(valid.errors.is_empty(), "{:?}", valid.errors);
    for value in ["128", "-1"] {
        let source = format!("fn cost<T: Num>() -> T {{ let fee = {value}; fee / 2 }}");
        let output = check_source(&source);
        let start = source.find(value).unwrap();
        let [error] = output.errors.as_slice() else {
            panic!("{source}: {:?}", output.errors)
        };
        assert_eq!(error.kind, TypeErrorKind::LiteralOutOfRange, "{source}");
        assert_eq!(error.span, start..start + value.len(), "{source}");
    }
    let source = "fn cost<T: Num>() -> T { let fee = 4; let fixed: i32 = fee; fee }";
    let mixed = check_source(source);
    let [error] = mixed.errors.as_slice() else {
        panic!("{:?}", mixed.errors)
    };
    let result = source.rfind("fee").unwrap();
    assert_eq!(error.span, result..result + "fee".len());
    assert_eq!(
        error.kind,
        TypeErrorKind::Mismatch {
            expected: "T".into(),
            actual: "i32".into()
        }
    );
}

#[test]
fn numeric_binders_stay_with_their_declaring_function() {
    let generic = check_source(
        "fn amount<T: Num>() -> _ { let n = 1; let x: T = n; n }\n\
         fn main() { let a: u8 = amount<u8>(); let b: f64 = amount<f64>(); }",
    );
    assert!(generic.errors.is_empty(), "{:?}", generic.errors);
    let source = "fn amount() -> _ { 4 }\n\
                  fn cost<T: Num>(price: T) -> T { let n = 1; let sum = n + amount(); let fee: T = n; fee + price }";
    let monomorphic = check_source(source);
    let start = source.find('4').unwrap();
    let [error] = monomorphic.errors.as_slice() else {
        panic!("{:?}", monomorphic.errors)
    };
    assert_eq!(error.kind, TypeErrorKind::InferenceFailed);
    assert_eq!(error.span, start..start + 1);
}

#[test]
fn generator_send_obligation_keeps_the_settled_producer_argument() {
    let source = "gen fn items<T: Send>(consume value: T) -> T { yield value; }\n\
                  fn require_send<T: Send>(consume value: T) {}\n\
                  fn main() { require_send(items(7)); }";
    let output = check_source(source);
    assert!(output.errors.is_empty(), "{:?}", output.errors);
    let call = "require_send(items(7))";
    let start = source.find(call).unwrap();
    let site = SpanKey::in_module(&(start..start + call.len()), 0);
    let requirements = &output.suspension_effects.send_obligations[&site];
    assert!(
        matches!(requirements.as_slice(),
            [crate::check::effects::SendObligation {
                ty: Ty::Generator { yields, producers, .. },
                operand: crate::check::effects::SendOperand::ParameterFromEnd { index: 0, projection },
            }] if **yields == Ty::I64
                && projection.is_empty()
                && matches!(producers.as_slice(), [producer] if matches!(producer.arguments.as_slice(), [(_, Ty::I64)]))
        ),
        "{requirements:?}"
    );
}

#[cfg(test)]
mod non_root_module_inference_scope {
    use super::*;

    fn make_non_root_module(
        mod_id: &ModulePath,
        fn_name: &str,
        param_ty: TypeExpr,
        return_ty: Option<TypeExpr>,
    ) -> Module {
        let fn_decl = FnDecl {
            origin: hew_parser::ast::DeclarationOrigin::Authored,
            attributes: vec![],
            is_generator: false,
            visibility: Visibility::Private,
            name: Ident::new(fn_name),
            type_params: None,
            params: vec![Param {
                default: None,
                default_provider: None,
                name: Ident::new("x"),
                name_span: 0..0,
                ty: (param_ty, 10..11),
                is_mutable: false,
                is_consume: false,
                is_receiver: false,
            }],
            return_type: return_ty.map(|ty| (ty, 15..16)),
            where_clause: None,
            body: Block {
                stmts: vec![],
                trailing_expr: None,
            },
            doc_comment: None,
            decl_span: 0..0,
            fn_span: 0..0,
            intrinsic: None,
            consumes_self: false,
        };
        Module {
            id: mod_id.clone(),
            items: vec![(Item::Function(fn_decl), 0..30)].into(),
            imports: vec![],
            source_paths: vec![],
            doc: None,
        }
    }

    fn make_program_with_non_root(module: Module) -> Program {
        let root_id = ModulePath::root();
        let mod_id = module.id.clone();
        let mut mg = ModuleGraph::new(root_id.clone());
        mg.add_module(module).unwrap();
        // Dependencies (non-root) come before the root in topo order.
        mg.topo_order = vec![mod_id, root_id];
        Program {
            expansions: hew_parser::macro_syntax::ExpansionMap::default(),
            module_graph: Some(mg),
            items: vec![],
            module_doc: None,
        }
    }

    // Helper: collect InferenceFailed errors from the output.
    fn inference_failed_errors(output: &TypeCheckOutput) -> Vec<&TypeError> {
        output
            .errors
            .iter()
            .filter(|e| matches!(e.kind, TypeErrorKind::InferenceFailed))
            .collect()
    }

    /// A non-root module function whose parameter type is `_` must produce an
    /// `InferenceFailed` error via `report_unresolved_inference_holes`.
    #[test]
    fn fn_param_infer_hole_fails_closed() {
        let mod_id = ModulePath::new(["utils"]);
        let module = make_non_root_module(&mod_id, "helper", TypeExpr::Infer, None);
        let program = make_program_with_non_root(module);

        let mut checker = Checker::new(ModuleRegistry::new(vec![]));
        let output = checker.check_program(&program);

        let errs = inference_failed_errors(&output);
        assert!(
            !errs.is_empty(),
            "expected InferenceFailed for unresolved `_` param in non-root module fn; got errors: {:?}",
            output.errors
        );
    }

    /// A non-root module function whose return type is `_` now resolves from
    /// body-checking just like a root-module function. An empty body therefore
    /// resolves `_` to `unit` instead of leaving an unresolved inference hole.
    #[test]
    fn fn_return_infer_hole_resolves_from_body() {
        let mod_id = ModulePath::new(["helpers"]);
        let concrete_param = TypeExpr::Named {
            path: hew_parser::ast::Path::single(hew_parser::ast::Ident::new("i64"), 0..0),
            type_args: None,
        };
        let module =
            make_non_root_module(&mod_id, "compute", concrete_param, Some(TypeExpr::Infer));
        let program = make_program_with_non_root(module);

        let mut checker = Checker::new(ModuleRegistry::new(vec![]));
        let output = checker.check_program(&program);

        let errs = inference_failed_errors(&output);
        assert!(
            errs.is_empty(),
            "non-root `_` return type should resolve from body-checking; got InferenceFailed errors: {errs:?}"
        );
        assert!(
            output.errors.is_empty(),
            "non-root `_` return type should resolve cleanly; got errors: {:?}",
            output.errors
        );
    }

    /// A non-root module function with fully concrete types must not produce
    /// any `InferenceFailed` errors (baseline / regression guard).
    #[test]
    fn fn_concrete_types_passes() {
        let mod_id = ModulePath::new(["math"]);
        let concrete_param = TypeExpr::Named {
            path: hew_parser::ast::Path::single(hew_parser::ast::Ident::new("i64"), 0..0),
            type_args: None,
        };
        let concrete_return = TypeExpr::Named {
            path: hew_parser::ast::Path::single(hew_parser::ast::Ident::new("i64"), 0..0),
            type_args: None,
        };
        let module = make_non_root_module(&mod_id, "add", concrete_param, Some(concrete_return));
        let program = make_program_with_non_root(module);

        let mut checker = Checker::new(ModuleRegistry::new(vec![]));
        let output = checker.check_program(&program);

        let errs = inference_failed_errors(&output);
        assert!(
            errs.is_empty(),
            "concrete non-root module fn must not produce InferenceFailed; got: {errs:?}"
        );
    }

    /// A non-root module function with `_` param must not prevent the root
    /// module items from being checked — root errors remain independent.
    #[test]
    fn infer_hole_in_non_root_does_not_suppress_root_errors() {
        use hew_parser::ast::{FnDecl, Item};

        let mod_id = ModulePath::new(["side"]);
        let module = make_non_root_module(&mod_id, "side_fn", TypeExpr::Infer, None);

        // Root module also has a function with `_` param — should also error.
        let root_fn = FnDecl {
            origin: hew_parser::ast::DeclarationOrigin::Authored,
            attributes: vec![],
            is_generator: false,
            visibility: Visibility::Private,
            name: Ident::new("root_fn"),
            type_params: None,
            params: vec![Param {
                default: None,
                default_provider: None,
                name: Ident::new("v"),
                name_span: 0..0,
                ty: (TypeExpr::Infer, 50..51),
                is_mutable: false,
                is_consume: false,
                is_receiver: false,
            }],
            return_type: None,
            where_clause: None,
            body: Block {
                stmts: vec![],
                trailing_expr: None,
            },
            doc_comment: None,
            decl_span: 0..0,
            fn_span: 0..0,
            intrinsic: None,
            consumes_self: false,
        };

        let root_id = ModulePath::root();
        let mut mg = ModuleGraph::new(root_id.clone());
        mg.add_module(module).unwrap();
        mg.topo_order = vec![mod_id, root_id];
        let program = Program {
            expansions: hew_parser::macro_syntax::ExpansionMap::default(),
            module_graph: Some(mg),
            items: vec![(Item::Function(root_fn), 40..80)],
            module_doc: None,
        };

        let mut checker = Checker::new(ModuleRegistry::new(vec![]));
        let output = checker.check_program(&program);

        let errs = inference_failed_errors(&output);
        assert!(
            errs.len() >= 2,
            "expected InferenceFailed for both the non-root module fn and the root fn; got: {:?}",
            output.errors
        );
    }

    /// Two non-root module functions both with `_` params must each produce
    /// an `InferenceFailed` error — holes are not collapsed into a single error.
    #[test]
    fn multiple_infer_holes_in_non_root_all_fail_closed() {
        use hew_parser::ast::{Block, FnDecl, Item, Param, TypeExpr};
        let mod_id = ModulePath::new(["util2"]);
        let root_id = ModulePath::root();

        let make_infer_fn = |name: &str, span_start: usize| -> Spanned<Item> {
            let fd = FnDecl {
                origin: hew_parser::ast::DeclarationOrigin::Authored,
                attributes: vec![],
                is_generator: false,
                visibility: Visibility::Private,
                name: Ident::new(name),
                type_params: None,
                params: vec![Param {
                    default: None,
                    default_provider: None,
                    name: Ident::new("a"),
                    name_span: 0..0,
                    ty: (TypeExpr::Infer, span_start..span_start + 1),
                    is_mutable: false,
                    is_consume: false,
                    is_receiver: false,
                }],
                return_type: None,
                where_clause: None,
                body: Block {
                    stmts: vec![],
                    trailing_expr: None,
                },
                doc_comment: None,
                decl_span: 0..0,
                fn_span: 0..0,
                intrinsic: None,
                consumes_self: false,
            };
            (Item::Function(fd), span_start..span_start + 30)
        };

        let non_root = Module {
            id: mod_id.clone(),
            items: vec![make_infer_fn("alpha", 0), make_infer_fn("beta", 40)].into(),
            imports: vec![],
            source_paths: vec![],
            doc: None,
        };

        let mut mg = ModuleGraph::new(root_id.clone());
        mg.add_module(non_root).unwrap();
        mg.topo_order = vec![mod_id, root_id];
        let program = Program {
            expansions: hew_parser::macro_syntax::ExpansionMap::default(),
            module_graph: Some(mg),
            items: vec![],
            module_doc: None,
        };

        let mut checker = Checker::new(ModuleRegistry::new(vec![]));
        let output = checker.check_program(&program);

        let errs = inference_failed_errors(&output);
        assert!(
            errs.len() >= 2,
            "expected at least 2 InferenceFailed errors for two `_`-param fns in non-root module; got: {:?}",
            output.errors
        );
    }

    /// A non-root module body containing `let y = x as _` must fail closed:
    /// the unresolved `_` cast target must produce an `InferenceFailed` error.
    ///
    /// Regression test: deferred inference holes created during non-root module
    /// body checking (via `synthesize_cast`) were not reported by
    /// `report_unresolved_inference_holes` because the body-level deferred-hole
    /// list was only flushed for the *root* module's item walk, not for
    /// non-root module bodies.
    #[test]
    fn body_cast_infer_hole_fails_closed() {
        // fn foo(x: i64) { let y = x as _; }  — `_` cast target is unresolved
        let mod_id = ModulePath::new(["castmod"]);
        let root_id = ModulePath::root();

        let cast_expr = Expr::Cast {
            expr: hew_parser::chain::Chain::new((Expr::Ident(Ident::new("x")), 20..21)),
            ty: (TypeExpr::Infer, 25..26),
        };
        let let_stmt = Stmt::Let {
            pattern: (Pattern::Identifier(Ident::new("y")), 14..15),
            ty: None,
            value: Some((cast_expr, 18..26)),
            else_block: None,
        };
        let fn_decl = FnDecl {
            origin: hew_parser::ast::DeclarationOrigin::Authored,
            attributes: vec![],
            is_generator: false,
            visibility: Visibility::Private,
            name: Ident::new("foo"),
            type_params: None,
            params: vec![Param {
                default: None,
                default_provider: None,
                name: Ident::new("x"),
                name_span: 0..0,
                ty: (
                    TypeExpr::Named {
                        path: hew_parser::ast::Path::single(
                            hew_parser::ast::Ident::new("i64"),
                            0..0,
                        ),
                        type_args: None,
                    },
                    7..10,
                ),
                is_mutable: false,
                is_consume: false,
                is_receiver: false,
            }],
            return_type: None,
            where_clause: None,
            body: Block {
                stmts: vec![(let_stmt, 13..27)],
                trailing_expr: None,
            },
            doc_comment: None,
            decl_span: 0..0,
            fn_span: 0..0,
            intrinsic: None,
            consumes_self: false,
        };

        let non_root = Module {
            id: mod_id.clone(),
            items: vec![(Item::Function(fn_decl), 0..30)].into(),
            imports: vec![],
            source_paths: vec![],
            doc: None,
        };

        let mut mg = ModuleGraph::new(root_id.clone());
        mg.add_module(non_root).unwrap();
        mg.topo_order = vec![mod_id, root_id];
        let program = Program {
            expansions: hew_parser::macro_syntax::ExpansionMap::default(),
            module_graph: Some(mg),
            items: vec![],
            module_doc: None,
        };

        let mut checker = Checker::new(ModuleRegistry::new(vec![]));
        let output = checker.check_program(&program);

        let errs = inference_failed_errors(&output);
        assert!(
            !errs.is_empty(),
            "expected InferenceFailed for unresolved `_` cast target in non-root module body; got errors: {:?}",
            output.errors
        );
    }

    /// A non-root module body with `let y: _ = 42` must resolve the `_`
    /// annotation to `i64` from the value — no spurious `InferenceFailed`.
    ///
    /// This is the positive-path counterpart to `body_cast_infer_hole_fails_closed`:
    /// a deferred annotation hole that IS constrained by body-checking must not
    /// produce a false diagnostic.
    #[test]
    fn body_let_annotation_infer_resolves_cleanly() {
        // fn bar() { let y: _ = 42; }  — `_` must resolve to i64 from the value
        let mod_id = ModulePath::new(["letmod"]);
        let root_id = ModulePath::root();

        let let_stmt = Stmt::Let {
            pattern: (Pattern::Identifier(Ident::new("y")), 14..15),
            ty: Some((TypeExpr::Infer, 17..18)),
            value: Some(make_int_literal(42, 21..23)),
            else_block: None,
        };
        let fn_decl = FnDecl {
            origin: hew_parser::ast::DeclarationOrigin::Authored,
            attributes: vec![],
            is_generator: false,
            visibility: Visibility::Private,
            name: Ident::new("bar"),
            type_params: None,
            params: vec![],
            return_type: None,
            where_clause: None,
            body: Block {
                stmts: vec![(let_stmt, 13..24)],
                trailing_expr: None,
            },
            doc_comment: None,
            decl_span: 0..0,
            fn_span: 0..0,
            intrinsic: None,
            consumes_self: false,
        };

        let non_root = Module {
            id: mod_id.clone(),
            items: vec![(Item::Function(fn_decl), 0..30)].into(),
            imports: vec![],
            source_paths: vec![],
            doc: None,
        };

        let mut mg = ModuleGraph::new(root_id.clone());
        mg.add_module(non_root).unwrap();
        mg.topo_order = vec![mod_id, root_id];
        let program = Program {
            expansions: hew_parser::macro_syntax::ExpansionMap::default(),
            module_graph: Some(mg),
            items: vec![],
            module_doc: None,
        };

        let mut checker = Checker::new(ModuleRegistry::new(vec![]));
        let output = checker.check_program(&program);

        let errs = inference_failed_errors(&output);
        assert!(
            errs.is_empty(),
            "let `_` annotation must resolve from value — no InferenceFailed expected; got: {errs:?}"
        );
        assert!(
            output.errors.is_empty(),
            "let `_` annotation must resolve cleanly; got errors: {:?}",
            output.errors
        );
    }

    #[test]
    fn inferred_literal_binding_generalizes_without_annotation() {
        let source = "fn main() { let f = |x| x; }";
        let result = hew_parser::parse(source);
        assert!(
            result.errors.is_empty(),
            "parse errors: {:?}",
            result.errors
        );

        let mut checker = Checker::new(ModuleRegistry::new(vec![]));
        let output = checker.check_program(&result.program);

        assert!(output.errors.is_empty(), "{:?}", output.errors);
    }

    #[test]
    fn unresolved_inferred_return_through_none_fails_closed() {
        let source = "fn maybe() -> _ { Option.None }";
        let result = hew_parser::parse(source);
        assert!(
            result.errors.is_empty(),
            "parse errors: {:?}",
            result.errors
        );

        let mut checker = Checker::new(ModuleRegistry::new(vec![]));
        let output = checker.check_program(&result.program);

        let errs = inference_failed_errors(&output);
        assert!(
            !errs.is_empty(),
            "expected InferenceFailed for unresolved `None` return; got: {:?}",
            output.errors
        );
    }

    #[test]
    fn trait_default_method_explicit_infer_return_registers_qualified_signature() {
        use hew_parser::ast::{TraitDecl, TraitItem};

        let trait_decl = TraitDecl {
            visibility: Visibility::Private,
            name: Ident::new("Answerer"),
            type_params: None,
            super_traits: None,
            items: vec![TraitItem::Method(TraitMethod {
                attributes: vec![],
                consumes_self: false,
                suspends: false,
                name: Ident::new("answer"),
                type_params: None,
                params: vec![Param {
                    default: None,
                    default_provider: None,
                    name: Ident::new("value"),
                    name_span: 0..0,
                    ty: (
                        TypeExpr::Named {
                            path: hew_parser::ast::Path::single(
                                hew_parser::ast::Ident::new("i64"),
                                0..0,
                            ),
                            type_args: None,
                        },
                        12..15,
                    ),
                    is_mutable: false,
                    is_consume: false,
                    is_receiver: false,
                }],
                return_type: Some((TypeExpr::Infer, 10..11)),
                where_clause: None,
                body: Some(Block {
                    stmts: vec![],
                    trailing_expr: Some(Box::new((Expr::Ident(Ident::new("value")), 20..25))),
                }),
                span: 0..0,
                doc_comment: None,
                lang_item: None,
            })],
            doc_comment: None,
            lang_item: None,
        };
        let program = Program {
            expansions: hew_parser::macro_syntax::ExpansionMap::default(),
            module_graph: None,
            items: vec![(Item::Trait(trait_decl), 0..30)],
            module_doc: None,
        };

        let mut checker = Checker::new(ModuleRegistry::new(vec![]));
        let output = checker.check_program(&program);

        assert!(
            output.errors.is_empty(),
            "trait default `->_` return should resolve cleanly; got errors: {:?}",
            output.errors
        );
        assert_eq!(output.sigs()["Answerer::answer"].return_type, Ty::I64);
    }

    #[test]
    fn trait_default_method_unresolved_explicit_infer_return_fails_closed() {
        use hew_parser::ast::{TraitDecl, TraitItem};

        let trait_decl = TraitDecl {
            visibility: Visibility::Private,
            name: Ident::new("Answerer"),
            type_params: None,
            super_traits: None,
            items: vec![TraitItem::Method(TraitMethod {
                attributes: vec![],
                consumes_self: false,
                suspends: false,
                name: Ident::new("answer"),
                type_params: None,
                params: vec![],
                return_type: Some((TypeExpr::Infer, 10..11)),
                where_clause: None,
                body: Some(Block {
                    stmts: vec![],
                    trailing_expr: Some(Box::new((Expr::Ident(Ident::new("None")), 20..24))),
                }),
                span: 0..0,
                doc_comment: None,
                lang_item: None,
            })],
            doc_comment: None,
            lang_item: None,
        };
        let program = Program {
            expansions: hew_parser::macro_syntax::ExpansionMap::default(),
            module_graph: None,
            items: vec![(Item::Trait(trait_decl), 0..30)],
            module_doc: None,
        };

        let mut checker = Checker::new(ModuleRegistry::new(vec![]));
        let output = checker.check_program(&program);

        let errs = inference_failed_errors(&output);
        assert!(
            errs.iter().any(|err| err
                .message
                .contains("signature of trait method `Answerer::answer`")),
            "expected InferenceFailed for unresolved trait default `->_`; got errors: {:?}",
            output.errors
        );
        assert!(
            !output.sigs().contains("Answerer::answer"),
            "failing trait method signature should be stripped from checker output: {:?}",
            output.fn_sigs
        );
    }

    #[test]
    fn trait_default_method_explicit_infer_return_propagates_to_impl_method_signature() {
        use hew_parser::ast::{ImplDecl, TraitBound, TraitDecl, TraitItem, TypeDecl, TypeDeclKind};

        let trait_decl = TraitDecl {
            visibility: Visibility::Private,
            name: Ident::new("Answerer"),
            type_params: None,
            super_traits: None,
            items: vec![TraitItem::Method(TraitMethod {
                attributes: vec![],
                consumes_self: false,
                suspends: false,
                name: Ident::new("answer"),
                type_params: None,
                params: vec![Param {
                    default: None,
                    default_provider: None,
                    name: Ident::new("value"),
                    name_span: 0..0,
                    ty: (
                        TypeExpr::Named {
                            path: hew_parser::ast::Path::single(Ident::new("i64"), 0..0),
                            type_args: None,
                        },
                        12..15,
                    ),
                    is_mutable: false,
                    is_consume: false,
                    is_receiver: false,
                }],
                return_type: Some((TypeExpr::Infer, 10..11)),
                where_clause: None,
                body: Some(Block {
                    stmts: vec![],
                    trailing_expr: Some(Box::new((Expr::Ident(Ident::new("value")), 20..25))),
                }),
                span: 0..0,
                doc_comment: None,
                lang_item: None,
            })],
            doc_comment: None,
            lang_item: None,
        };
        let greeter = TypeDecl {
            origin: hew_parser::ast::DeclarationOrigin::Authored,
            visibility: Visibility::Private,
            kind: TypeDeclKind::Struct,
            name: Ident::new("Greeter"),
            type_params: None,
            where_clause: None,
            body: vec![],
            doc_comment: None,
            wire: None,
            is_indirect: false,
            is_open: false,
            resource_marker: hew_parser::ast::ResourceMarker::None,
            serial_case: None,
            is_opaque: false,
            repr_c: false,
            lang_item: None,
        };
        let impl_decl = ImplDecl {
            type_params: None,
            trait_bound: Some(TraitBound {
                path: hew_parser::ast::Path::single(Ident::new("Answerer"), 0..0),
                type_args: None,
                assoc_type_bindings: vec![],
            }),
            target_type: (
                TypeExpr::Named {
                    path: hew_parser::ast::Path::single(Ident::new("Greeter"), 0..0),
                    type_args: None,
                },
                30..37,
            ),
            where_clause: None,
            type_aliases: vec![],
            methods: vec![],
            doc_comment: None,
        };
        let program = Program {
            expansions: hew_parser::macro_syntax::ExpansionMap::default(),
            module_graph: None,
            items: vec![
                (Item::Trait(trait_decl), 0..30),
                (Item::TypeDecl(greeter), 31..40),
                (Item::Impl(impl_decl), 41..60),
            ],
            module_doc: None,
        };

        let output = Checker::new(ModuleRegistry::new(vec![])).check_program(&program);

        assert!(
            output.errors.is_empty(),
            "default impl method signature should inherit resolved trait return type; got errors: {:?}",
            output.errors
        );
        assert_eq!(output.sigs()["Greeter::answer"].return_type, Ty::I64);
    }

    #[test]
    fn inferred_binding_generalizes_an_explicit_lambda_hole() {
        let source = "fn main() { let f = |x: _| x; }";
        let result = hew_parser::parse(source);
        assert!(
            result.errors.is_empty(),
            "parse errors: {:?}",
            result.errors
        );

        let mut checker = Checker::new(ModuleRegistry::new(vec![]));
        let output = checker.check_program(&result.program);

        assert!(output.errors.is_empty(), "{:?}", output.errors);
    }

    #[test]
    fn inferred_binding_does_not_duplicate_cast_hole_error() {
        let source = "fn main(x: i64) { let y = x as _; }";
        let result = hew_parser::parse(source);
        assert!(
            result.errors.is_empty(),
            "parse errors: {:?}",
            result.errors
        );

        let mut checker = Checker::new(ModuleRegistry::new(vec![]));
        let output = checker.check_program(&result.program);

        let errs = inference_failed_errors(&output);
        assert_eq!(
            errs.len(),
            1,
            "expected only the cast hole diagnostic, got: {:?}",
            output.errors
        );
        assert!(
            errs[0].message.contains("cast target type"),
            "expected cast hole diagnostic, got: {:?}",
            output.errors
        );
    }

    #[test]
    fn bare_pipe_handle_signature_stays_valid() {
        let source = concat!(
            "import std.stream;\n",
            "fn close_sink(consume tx: stream.Sink<i64>) {\n",
            "    tx.close();\n",
            "}\n",
        );
        let result = hew_parser::parse(source);
        assert!(
            result.errors.is_empty(),
            "parse errors: {:?}",
            result.errors
        );

        let mut checker = Checker::new(test_registry());
        let output = checker.check_program(&result.program);
        let errs = inference_failed_errors(&output);
        assert!(
            errs.is_empty(),
            "bare pipe handle signatures should not produce InferenceFailed: {errs:?}"
        );
        assert!(
            output.errors.is_empty(),
            "bare pipe handle signatures should type-check cleanly: {:?}",
            output.errors
        );
    }

    /// Imported bodies generalize directly bound literals just like the root.
    #[test]
    fn body_lambda_infer_param_hole_generalizes() {
        // fn foo() { let f = |x: _| x; }
        let mod_id = ModulePath::new(["lambdamod"]);
        let root_id = ModulePath::root();

        // The parameter becomes a universal binder without a call site.
        let lambda_expr = Expr::Lambda {
            is_move: false,
            type_params: None,
            params: vec![LambdaParam {
                ownership: None,
                name: Ident::new("x"),
                ty: Some((TypeExpr::Infer, 15..16)),
                name_span: 14..15,
            }],
            return_type: None,
            body: Box::new((Expr::Ident(Ident::new("x")), 19..20)),
        };
        let let_stmt = Stmt::Let {
            pattern: (Pattern::Identifier(Ident::new("f")), 10..11),
            ty: None,
            value: Some((lambda_expr, 14..21)),
            else_block: None,
        };
        let fn_decl = FnDecl {
            origin: hew_parser::ast::DeclarationOrigin::Authored,
            attributes: vec![],
            is_generator: false,
            visibility: Visibility::Private,
            name: Ident::new("foo"),
            type_params: None,
            params: vec![],
            return_type: None,
            where_clause: None,
            body: Block {
                stmts: vec![(let_stmt, 9..22)],
                trailing_expr: None,
            },
            doc_comment: None,
            decl_span: 0..0,
            fn_span: 0..0,
            intrinsic: None,
            consumes_self: false,
        };

        let non_root = Module {
            id: mod_id.clone(),
            items: vec![(Item::Function(fn_decl), 0..30)].into(),
            imports: vec![],
            source_paths: vec![],
            doc: None,
        };

        let mut mg = ModuleGraph::new(root_id.clone());
        mg.add_module(non_root).unwrap();
        mg.topo_order = vec![mod_id, root_id];
        let program = Program {
            expansions: hew_parser::macro_syntax::ExpansionMap::default(),
            module_graph: Some(mg),
            items: vec![],
            module_doc: None,
        };

        let mut checker = Checker::new(ModuleRegistry::new(vec![]));
        let output = checker.check_program(&program);

        assert!(output.errors.is_empty(), "{:?}", output.errors);
    }
}

// ── module_graph body typecheck parity (v0.3 blocker) ────────────────────────
//
// Non-root module_graph bodies must be typechecked, not just registered.
// A type error in an imported module body must not be silently missed.
// (make_program_with_module_graph helper is in tests/mod.rs)

/// Each step of a binary chain keeps the type, literal width and widening the
/// nested form recorded at the same prefix span.
mod binary_chain_facts {
    use super::*;

    fn span_of(source: &str, text: &str, len: usize) -> SpanKey {
        let start = source.find(text).expect("fragment present");
        SpanKey::in_module(&(start..start + len), 0)
    }

    fn ty_at(output: &TypeCheckOutput, key: &SpanKey) -> Ty {
        output
            .expr_types
            .get(key)
            .cloned()
            .unwrap_or_else(|| panic!("no type recorded at {key:?}"))
    }

    #[test]
    fn literal_prefixes_take_the_contextual_width() {
        let source = "fn f(c: i32) -> i32 {\n    let x: i32 = 1 + 2 + c;\n    let _y: i8 = 1 + 2 + 3;\n    x\n}\n";
        let output = check_source(source);
        assert!(output.errors.is_empty(), "{:#?}", output.errors);
        for (fragment, prefix, whole, ty) in
            [("1 + 2 + c", 5, 9, Ty::I32), ("1 + 2 + 3", 5, 9, Ty::I8)]
        {
            assert_eq!(ty_at(&output, &span_of(source, fragment, prefix)), ty);
            assert_eq!(ty_at(&output, &span_of(source, fragment, whole)), ty);
            // A literal's span ends immediately after the literal token.
            assert_eq!(ty_at(&output, &span_of(source, fragment, 1)), ty);
        }
        let three = source.rfind("3;").expect("last literal");
        assert_eq!(
            ty_at(&output, &SpanKey::in_module(&(three..three + 1), 0)),
            Ty::I8
        );
    }

    #[test]
    fn a_narrow_prefix_widens_at_its_own_span() {
        let source = "fn f(a: i8, b: i8, c: i32) -> i32 {\n    a + b + c\n}\n";
        let output = check_source(source);
        assert!(output.errors.is_empty(), "{:#?}", output.errors);
        let prefix = span_of(source, "a + b + c", 5);
        assert_eq!(ty_at(&output, &prefix), Ty::I8);
        assert_eq!(
            output.numeric_operand_coercions.get(&prefix),
            Some(&Ty::I32)
        );
        assert_eq!(ty_at(&output, &span_of(source, "a + b + c", 9)), Ty::I32);
    }
}

/// Enumerate the six permutations independently of the inference algorithm.
/// The source spans move, so compare each expression by its role in the
/// generated program, including the operand width of arithmetic.
#[test]
fn literal_use_permutations_preserve_verdict_and_settled_types() {
    let permutations = [
        [0, 1, 2],
        [0, 2, 1],
        [1, 0, 2],
        [1, 2, 0],
        [2, 0, 1],
        [2, 1, 0],
    ];
    for (binding, initializer) in [("let", "11"), ("var", "11"), ("let", "11 + 1")] {
        for narrow in ["i8", "i16"] {
            for (uses, accepted, expected_binding) in [
                (
                    [
                        format!("let a: {narrow} = k;"),
                        "let b: i64 = k;".into(),
                        "let c = k + 2;".into(),
                    ],
                    binding == "let" && initializer == "11",
                    narrow,
                ),
                (
                    [
                        "let a = k + peer;".into(),
                        "let b = wide < k;".into(),
                        "let c = k * 2;".into(),
                    ],
                    true,
                    "i64",
                ),
                (
                    [
                        "let a: f64 = k / 2;".into(),
                        "let b = k & 3;".into(),
                        "let c = k + 2;".into(),
                    ],
                    false,
                    "",
                ),
            ] {
                let mut first = None;
                for permutation in permutations {
                    let statements = permutation.map(|i| uses[i].as_str()).join(" ");
                    let source = format!(
                        "fn probe(peer: {narrow}, wide: i64) {{ {binding} k = {initializer}; {statements} }}"
                    );
                    let output = check_source(&source);
                    assert_eq!(
                        output.errors.is_empty(),
                        accepted,
                        "{source}: {:?}",
                        output.errors
                    );
                    let initializer_at = source.find(initializer).unwrap();
                    let at = |offset, len| {
                        output.expr_types[&SpanKey::in_module(&(offset..offset + len), 0)].clone()
                    };
                    let mut types = vec![at(initializer_at, initializer.len())];
                    if accepted {
                        assert_eq!(types[0].to_string(), expected_binding, "{source}");
                    } else {
                        let [error] = output.errors.as_slice() else {
                            panic!("{source}: {:?}", output.errors)
                        };
                        assert!(
                            matches!(error.kind, TypeErrorKind::Mismatch { .. }),
                            "{source}: {error:?}"
                        );
                    }
                    for statement in &uses {
                        let (prefix, expression) = statement.split_once(" = ").unwrap();
                        let offset = source.find(statement).unwrap() + prefix.len() + 3;
                        types.push(at(offset, expression.trim_end_matches(';').len()));
                    }
                    assert_eq!(
                        first.get_or_insert_with(|| types.clone()),
                        &types,
                        "{source}"
                    );
                }
            }
        }
    }
}

#[test]
fn float_literal_uses_the_widest_peer() {
    for uses in [
        "let a = n + small; let b = large + n;",
        "let b = large + n; let a = n + small;",
    ] {
        let source = format!("fn f(small: f32, large: f64) {{ let n = 7.0; {uses} }}");
        let output = check_source(&source);
        assert!(output.errors.is_empty(), "{source}: {:?}", output.errors);
        let offset = source.find("7.0").unwrap();
        assert_eq!(
            output.expr_types[&SpanKey::in_module(&(offset..offset + 3), 0)],
            Ty::F64
        );
    }
}

#[test]
fn inferred_numeric_results_instantiate_each_payload_in_its_own_call() {
    let producer = "fn fee<T: Num>() -> _ { let n = 7; let typed: T = n; Option.Some(n) }";
    for calls in [
        "let a: Option<i16> = fee<i16>(); let b: Option<f64> = fee<f64>();",
        "let b: Option<f64> = fee<f64>(); let a: Option<i16> = fee<i16>();",
    ] {
        let source = format!("fn run() {{ {calls} }} {producer}");
        let output = check_source(&source);
        assert!(output.errors.is_empty(), "{source}: {:?}", output.errors);
        for (call, ty) in [("fee<i16>()", Ty::I16), ("fee<f64>()", Ty::F64)] {
            let offset = source.find(call).unwrap();
            assert_eq!(
                output.expr_types[&SpanKey::in_module(&(offset..offset + call.len()), 0)],
                Ty::option(ty)
            );
        }
    }
}

#[test]
fn binary_operator_keeps_both_binding_widths_across_permutations() {
    let operations = ["let total = k + m;", "let a: i64 = k;", "let b: i8 = m;"];
    for first in 0..operations.len() {
        for second in (0..operations.len()).filter(|index| *index != first) {
            let third = 3 - first - second;
            for binding in ["let", "var"] {
                let statements = [first, second, third]
                    .map(|index| operations[index])
                    .join(" ");
                let source =
                    format!("fn f() {{ {binding} k = 13; {binding} m = 15; {statements} }}");
                let output = check_source(&source);
                assert!(output.errors.is_empty(), "{source}: {:?}", output.errors);
                for (expr, ty) in [("13", Ty::I64), ("15", Ty::I8), ("k + m", Ty::I64)] {
                    let start = source.find(expr).unwrap();
                    assert_eq!(
                        output.expr_types[&SpanKey::in_module(&(start..start + expr.len()), 0)],
                        ty,
                        "{source}"
                    );
                }
            }
        }
    }
}

#[test]
fn refused_members_of_a_literal_binding_report_once_at_its_settled_width() {
    let source = r#"fn narrow(v: i8) -> i8 { v }
fn main() {
    let k = -7;
    println(f"{narrow(k)} {k.nope()} {k.missing(2)} {k.wrapping_neg()} {k.wrapping_as_i3()}");
    for x in k { println(x); }
    let field = k.absent;
    let indexed = k[0];
}"#;
    let output = check_source(source);
    let mut refusals: Vec<_> = output
        .errors
        .iter()
        .map(|error| (error.kind.clone(), error.span.start))
        .collect();
    refusals.sort_by_key(|(_, start)| *start);
    let at = |needle: &str| source.find(needle).unwrap();
    assert_eq!(
        refusals,
        [
            (TypeErrorKind::UndefinedMethod, at("k.nope")),
            (TypeErrorKind::UndefinedMethod, at("k.missing")),
            (TypeErrorKind::UndefinedMethod, at("k.wrapping_neg")),
            (TypeErrorKind::UndefinedMethod, at("k.wrapping_as_i3")),
            (TypeErrorKind::NotIterable, at("k {")),
            (TypeErrorKind::UndefinedField, at("absent")),
            (TypeErrorKind::NotIndexable, at("k[0]")),
        ],
        "{:#?}",
        output.errors
    );
    for error in output
        .errors
        .iter()
        .filter(|error| error.kind == TypeErrorKind::UndefinedMethod)
    {
        let receiver = error.span.start..error.span.start + 1;
        assert_eq!(output.expr_types[&SpanKey::in_module(&receiver, 0)], Ty::I8);
    }
}

#[test]
fn remainder_applies_to_floats_and_num_parameters() {
    for source in [
        "fn f(x: f64) -> f64 { x % 2.0 }",
        "fn f() -> f64 { let x = 7.5; x % 2 }",
        "fn f(x: f64) { var y = x; y %= 2.0; }",
        "fn f(x: f32) -> f32 { x % 2.0 }",
        "fn f<T: Num>(x: T, y: T) -> T { x % y }",
        "fn f<T: Num>(x: T) { var y = x; y %= x; }",
        "fn f(x: i64) -> i64 { let k = 7; x % k }",
    ] {
        let output = check_source(source);
        assert!(output.errors.is_empty(), "{source}: {:#?}", output.errors);
    }
    // Untyped literal remainder in a float context computes in floating point.
    let source = "fn f() -> f64 { let t: f64 = 10 % 4; t }";
    let output = check_source(source);
    assert!(output.errors.is_empty(), "{:#?}", output.errors);
    let start = source.find("10 % 4").unwrap();
    let span = start..start + "10 % 4".len();
    assert_eq!(output.expr_types[&SpanKey::in_module(&span, 0)], Ty::F64);
}

#[test]
fn a_literal_width_conflict_names_both_uses() {
    // Each source refuses within `conflict` and notes a span within
    // `settles`, whichever comes first.
    for (source, conflict, settles) in [
        (
            "fn main() { let d = 7 / 2; let e: f64 = d; let i: i64 = d; }",
            "e: f64 = d",
            "i: i64 = d",
        ),
        (
            "fn main() { let d = 7 / 2; let i: i64 = d; let e: f64 = d; }",
            "e: f64 = d",
            "i: i64 = d",
        ),
        (
            "fn f(x: u32) {} fn g(x: i32) {} fn main() { let d = 7; g(d); f(d); }",
            "f(d)",
            "g(d)",
        ),
        (
            "fn main() { let k = 5; let a: i8 = 1; let b: u8 = 2; println(a + k); println(b + k); }",
            "b + k",
            "a + k",
        ),
        (
            "fn main() { let k = 5; let a: i8 = 1; let b: u8 = 2; println(b + k); println(a + k); }",
            "b + k",
            "a + k",
        ),
    ] {
        let output = check_source(source);
        let [error] = output.errors.as_slice() else {
            panic!("{source}: {:#?}", output.errors)
        };
        let within = |span: &std::ops::Range<usize>, needle: &str| {
            let start = source.find(needle).unwrap();
            start <= span.start && span.end <= start + needle.len()
        };
        assert!(within(&error.span, conflict), "{source}: {error:#?}");
        let [(span, _, _)] = error.notes.as_slice() else {
            panic!("{source}: {error:#?}")
        };
        assert!(within(span, settles), "{source}: {error:#?}");
    }
    let annotated = check_source("fn main() { let n: i64 = 7; let e: f64 = n; }");
    let [error] = annotated.errors.as_slice() else {
        panic!("{:#?}", annotated.errors)
    };
    assert!(error.notes.is_empty(), "{error:#?}");
}

#[test]
fn integer_only_operators_offer_a_hint_only_for_numeric_operands() {
    for (source, needle, hints) in [
        ("fn f(x: f64, y: f64) -> f64 { x &+ y }", "x &+ y", 1),
        ("fn f<T: Num>(x: T, y: T) -> T { x &* y }", "x &* y", 1),
        ("fn f(x: i64, y: string) -> i64 { x &- y }", "x &- y", 0),
    ] {
        let output = check_source(source);
        let start = source.find(needle).unwrap();
        let [error] = output.errors.as_slice() else {
            panic!("{source}: {:#?}", output.errors)
        };
        assert_eq!(error.kind, TypeErrorKind::BinaryOperandTypes, "{source}");
        assert_eq!(error.span.start, start, "{source}");
        assert_eq!(error.suggestions.len(), hints, "{source}: {error:#?}");
    }
    // A range bound that is not an integer is a range refusal at that bound.
    for (source, bound) in [
        ("fn f(x: f32) { for i in (0.0..x) {} }", "0.0"),
        ("fn f<T: Num>(n: T) { for i in (0..n) {} }", "n"),
    ] {
        let output = check_source(source);
        let [error] = output.errors.as_slice() else {
            panic!("{source}: {:#?}", output.errors)
        };
        assert_eq!(error.kind, TypeErrorKind::RangeBoundTypes, "{source}");
        assert_eq!(&source[error.span.clone()], bound, "{source}");
    }
}

#[test]
fn generator_send_follows_the_frame_through_a_factory_and_pull() {
    let source = "
        fn make() -> Generator<Rc<i64>, ()> {
            gen { yield Rc.new(7); }
        }
        gen fn hold<T>(consume value: T) -> i64 { yield 7; let _ = value; }
        fn main() {
            let a: Generator<Rc<i64>, ()> = make();
            let _ = a.next();
            let after = a;
            let good = hold(42);
            let bad = hold(Rc.new(3));
            let retained = gen { let local = Rc.new(5); yield 1; yield local.get(); };
        }
    ";
    let output = check_source(source);
    assert!(output.errors.is_empty(), "{:?}", output.errors);
    for (expr, send) in [
        ("make()", true),
        ("a", true),
        ("hold(42)", true),
        ("hold(Rc.new(3))", false),
        (
            "gen { let local = Rc.new(5); yield 1; yield local.get(); }",
            false,
        ),
    ] {
        let start = source.rfind(&format!("= {expr};")).unwrap() + 2;
        let ty = &output.resolved_expr_types[&SpanKey::in_module(&(start..start + expr.len()), 0)];
        assert_eq!(
            output.type_facts[ty].send,
            crate::SendFact::Known(send),
            "{expr} {ty:?}"
        );
    }
}
