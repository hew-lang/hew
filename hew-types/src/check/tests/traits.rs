#[allow(
    clippy::wildcard_imports,
    reason = "submodules mirror the legacy check namespace during the split"
)]
pub(super) use super::*;

#[test]
fn receiver_identity_trait_dispatch_preserves_only_discarded_owner() {
    let output = check_source(
        r"#[resource]
type Builder {
    value: i64;
}

impl Builder {
    fn close(consume self) {}
}

trait Fluent {
    #[returns_receiver]
    fn touch(consume self) -> Self;
}

impl Fluent for Builder {
    #[returns_receiver]
    fn touch(consume self) -> Builder {
        self
    }
}

fn touch_twice<T: Fluent>(consume value: T) {
    value.touch();
    value.touch();
}

fn transfer(consume value: Builder) -> Builder {
    value.touch()
}

fn main() {
    let value = Builder { value: 1 };
    value.touch();
    let next = value.touch();
    next.touch();
}
",
    );
    assert!(
        output.errors.is_empty(),
        "validated identity calls must preserve a discarded owner and transfer a captured one: {:#?}",
        output.errors
    );
    assert!(
        super::root_values(&output.method_call_rewrites).any(|rewrite| matches!(
            rewrite,
            MethodCallRewrite::StaticTraitDispatch {
                consumes_receiver: true,
                returns_receiver_identity: true,
                ..
            }
        )),
        "generic trait dispatch must carry both receiver ownership facts"
    );
    assert!(
        output
            .method_call_preserves_receiver_identity
            .iter()
            .filter(|key| key.module_idx == 0)
            .count()
            >= 3,
        "statement-position identity calls must carry an explicit preservation fact"
    );
}

#[test]
fn captured_receiver_identity_result_moves_original_binding() {
    let output = check_source(
        r"#[resource]
type Builder {
    value: i64;
}

impl Builder {
    fn close(consume self) {}

    #[returns_receiver]
    fn touch(consume self) -> Builder {
        self
    }
}

fn main() {
    let value = Builder { value: 1 };
    let next = value.touch();
    value.touch();
    next.touch();
}
",
    );
    assert!(
        output
            .errors
            .iter()
            .any(|error| error.kind == TypeErrorKind::UseAfterMove),
        "capturing the exact receiver result must transfer the original owner: errors={:#?}, \
         rewrites={:#?}, preserves={:#?}",
        output.errors,
        output.method_call_rewrites,
        output.method_call_preserves_receiver_identity
    );
}

#[test]
fn receiver_identity_can_flow_through_a_borrow_but_not_a_terminal_consume() {
    let borrowed = check_source(
        r"#[resource]
type Builder {
    value: i64;
}

impl Builder {
    fn close(consume self) {}
    fn inspect(self) -> i64 {
        self.value
    }

    #[returns_receiver]
    fn touch(consume self) -> Builder {
        self
    }
}

fn main() {
    let value = Builder { value: 1 };
    value.touch().inspect();
    value.touch();
}
",
    );
    assert!(
        borrowed.errors.is_empty(),
        "a borrowing terminal call may return the exact intermediate owner to its root: {:#?}",
        borrowed.errors
    );

    let consumed = check_source(
        r"#[resource]
type Builder {
    value: i64;
}

impl Builder {
    fn close(consume self) {}

    #[returns_receiver]
    fn touch(consume self) -> Builder {
        self
    }
}

fn main() {
    let value = Builder { value: 1 };
    value.touch().close();
    value.touch();
}
",
    );
    assert!(
        consumed
            .errors
            .iter()
            .any(|error| error.kind == TypeErrorKind::UseAfterMove),
        "a terminal consuming call must not restore an inner receiver identity: {:#?}",
        consumed.errors
    );
}

#[test]
fn discarded_receiver_chain_uses_the_selected_method_ownership() {
    let source = r"#[resource]
type Builder {
    value: i64;
}

impl Builder {
    fn close(consume self) {}
    fn finish(self) -> i64 { self.value }
}

trait Fluent {
    #[returns_receiver]
    fn touch(consume self) -> Self;
    fn finish(consume self) -> i64;
}

impl Fluent for Builder {
    #[returns_receiver]
    fn touch(consume self) -> Builder { self }
    fn finish(consume self) -> i64 { self.value }
}

fn concrete(consume value: Builder) {
    value.touch().finish();
}

fn generic<T: Fluent>(consume value: T) {
    value.touch().finish();
}
";
    let output = check_source(source);
    assert!(output.errors.is_empty(), "{:#?}", output.errors);
    let receiver = "value.touch()";
    let chain = "value.touch().finish()";
    let concrete = source.find(chain).unwrap();
    let generic = source.rfind(chain).unwrap();
    let key = |start, expr: &str| SpanKey::in_module(&(start..start + expr.len()), 0);
    assert!(matches!(
        output.method_call_rewrites.get(&key(concrete, chain)),
        Some(MethodCallRewrite::RewriteToFunction {
            consumes_receiver: false,
            ..
        })
    ));
    assert!(matches!(
        output.method_call_rewrites.get(&key(generic, chain)),
        Some(MethodCallRewrite::StaticTraitDispatch {
            consumes_receiver: true,
            ..
        })
    ));
    let preserved = &output.method_call_preserves_receiver_identity;
    assert!(preserved.contains(&key(concrete, receiver)));
    assert!(!preserved.contains(&key(generic, receiver)));
}

#[test]
fn receiver_identity_rejects_fresh_or_alternate_return_bodies() {
    for source in [
        r"type Builder {
    value: i64;
}

impl Builder {
    #[returns_receiver]
    fn bad(consume self) -> Builder {
        Builder { value: 2 }
    }
}
",
        r"type Builder {
    value: i64;
}

impl Builder {
    #[returns_receiver]
    fn bad(consume self) -> Builder {
        if self.value == 0 {
            return self;
        }
        self
    }
}
",
        r"type Builder {
    value: i64;
}

impl Builder {
    #[returns_receiver]
    #[returns_receiver]
    fn bad(consume self) -> Builder {
        self
    }
}
",
        r"type Builder {
    value: i64;
}

impl Builder {
    #[returns_receiver]
    fn bad(consume self, consume other: Builder) -> Builder {
        other
    }
}
",
    ] {
        let output = check_source(source);
        assert!(
            output.errors.iter().any(|error| {
                error.kind == TypeErrorKind::InvalidOperation
                    && error.message.contains("returns_receiver")
            }),
            "identity authority must reject non-exact bodies: {:#?}",
            output.errors
        );
    }
}

#[test]
fn receiver_identity_allows_nonreceiver_arguments() {
    let output = check_source(
        r"#[resource]
type Builder {
    value: i64;
}

impl Builder {
    fn close(consume self) {}
}

trait Fluent {
    #[returns_receiver]
    fn with(consume self, value: i64) -> Self;
}

impl Fluent for Builder {
    #[returns_receiver]
    fn with(consume self, value: i64) -> Builder {
        self
    }
}

fn twice<T: Fluent>(consume value: T) {
    value.with(1);
    value.with(2);
}

fn main() {
    let value = Builder { value: 1 };
    value.with(2);
    value.with(3);
}
",
    );
    assert!(
        output.errors.is_empty(),
        "non-receiver arguments do not change the exact receiver identity: {:#?}",
        output.errors
    );
}

#[test]
fn generic_impl_inference_and_receiver_identity_share_one_signature() {
    let output = check_source(
        r"type Box<T> {
    value: T;
}

impl<T> Box<T> {
    fn get(self, value: T) -> _ {
        value
    }
}

trait Fluent<T> {
    #[returns_receiver]
    fn with(consume self, value: T) -> Self;
}

impl<T> Fluent<T> for Box<T> {
    #[returns_receiver]
    fn with(consume self, value: T) -> Box<T> {
        self
    }
}

fn main() {
    let box = Box { value: 1 };
    box.with(2);
    box.with(3);
}
",
    );
    assert!(
        output.errors.is_empty(),
        "generic impl inference and exact generic receiver identity must coexist: {:#?}",
        output.errors
    );

    let get_sig = output
        .sigs()
        .test_entry("Box::get")
        .expect("generic inherent method must retain its signature");
    assert_eq!(
        get_sig.return_type,
        Ty::param(get_sig.type_params[0]),
        "the body must resolve the primary return hole"
    );

    let with_sig = output
        .sigs()
        .test_entry("Box::with")
        .expect("generic trait impl method must retain its signature");
    assert!(
        with_sig.returns_receiver_identity,
        "validated identity metadata must stay attached to the inferred carrier"
    );
    assert!(matches!(
        &with_sig.return_type,
        Ty::Named { head, args }
            if head.spelling() == "Box"
                && matches!(args.as_slice(), [Ty::Named { head, args }]
                    if head.is_param() && head.spelling() == "T" && args.is_empty())
    ));
    assert!(
        super::root_values(&output.method_call_rewrites).any(|rewrite| matches!(
            rewrite,
            MethodCallRewrite::RewriteToFunction {
                consumes_receiver: true,
                returns_receiver_identity: true,
                ..
            }
        )),
        "generic trait impl dispatch must retain both conformance axes"
    );
}

#[test]
fn generic_receiver_identity_rejects_changed_type_arguments() {
    let output = check_source(
        r"type Pair<T, U> {
    first: T;
    second: U;
}

impl<T, U> Pair<T, U> {
    #[returns_receiver]
    fn swap_identity(consume self) -> Pair<U, T> {
        Pair { first: self.second, second: self.first }
    }
}
",
    );
    assert!(
        output.errors.iter().any(|error| {
            error.kind == TypeErrorKind::InvalidOperation
                && error.message.contains("returns_receiver")
        }),
        "generic receiver identity must compare the complete instantiated self type: {:#?}",
        output.errors
    );
    assert!(
        output
            .sigs()
            .test_entry("Pair::swap_identity")
            .is_some_and(|sig| !sig.returns_receiver_identity),
        "a changed generic instantiation must fail closed in dispatch metadata"
    );
}

#[test]
fn rejected_trait_receiver_identity_never_reaches_dispatch_metadata() {
    let output = check_source(
        r"
        trait Fluent {
            #[returns_receiver]
            fn bad(consume self) -> Self {
                return self;
            }
        }

        fn call_bad<T: Fluent>(value: T) {
            value.bad();
        }
        ",
    );
    assert!(
        output
            .errors
            .iter()
            .any(|error| error.message.contains("returns_receiver")),
        "the invalid authority must be diagnosed: {:#?}",
        output.errors
    );
    assert!(
        super::root_values(&output.method_call_rewrites).all(|rewrite| !matches!(
            rewrite,
            MethodCallRewrite::RewriteToFunction {
                returns_receiver_identity: true,
                ..
            } | MethodCallRewrite::StaticTraitDispatch {
                returns_receiver_identity: true,
                ..
            }
        )),
        "rejected receiver identity must fail closed before generic dispatch metadata: {:#?}",
        output.method_call_rewrites
    );
}

#[test]
fn trait_impl_must_match_receiver_identity_and_consume_axes() {
    for source in [
        r"type Builder {
    value: i64;
}

trait Fluent {
    #[returns_receiver]
    fn touch(consume self) -> Self;
}

impl Fluent for Builder {
    fn touch(consume self) -> Builder {
        self
    }
}
",
        r"type Builder {
    value: i64;
}

trait Fluent {
    fn inspect(self) -> Self;
}

impl Fluent for Builder {
    fn inspect(consume self) -> Builder {
        self
    }
}
",
    ] {
        let output = check_source(source);
        assert!(
            output.errors.iter().any(|error| matches!(
                error.kind,
                TypeErrorKind::TraitImplSignatureMismatch { .. }
            )),
            "trait conformance must reject receiver ownership mismatches: {:#?}",
            output.errors
        );
    }
}

#[test]
fn receiver_identity_trait_method_is_not_dyn_object_safe() {
    let output = check_source(
        r"trait Fluent {
    #[returns_receiver]
    fn touch(consume self) -> Self;
}

#[resource]
type Builder {
    value: i64;
}

impl Builder {
    fn close(consume self) {}
}

impl Fluent for Builder {
    #[returns_receiver]
    fn touch(consume self) -> Builder {
        self
    }
}

fn use_dyn(value: dyn Fluent) {
    value.touch();
}

fn main() {
    use_dyn(Builder { value: 1 });
}
",
    );
    assert!(
        !output.errors.is_empty(),
        "a Self-returning receiver-identity method must not silently cross dyn dispatch"
    );
}

#[test]
fn structural_satisfies_returns_false_for_unknown_trait() {
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let unknown = checker.defs.mint_for_test("NoSuchTrait");
    let ty = checker.test_named("MyType", vec![]);
    assert!(
        !checker.type_structurally_satisfies(&ty, unknown),
        "unknown trait must not satisfy structural check"
    );
}

#[test]
fn module_local_dyn_trait_method_records_vtable_call() {
    let module_source = r#"
        pub trait Drawable {
            fn draw(self) -> string;
        }

        pub type Circle {}

        pub fn make_circle() -> Circle {
            Circle {}
        }

        impl Drawable for Circle {
            fn draw(self) -> string { "Circle" }
        }

        pub fn render(item: dyn Drawable) -> string {
            item.draw()
        }
    "#;
    let module = hew_parser::parse(module_source);
    assert!(
        module.errors.is_empty(),
        "module source must parse cleanly: {:?}",
        module.errors
    );
    let module_items = module.program.items;
    let mut root = hew_parser::parse(
        "import shapes;\nfn render_circle() -> string { let circle = shapes.make_circle(); shapes.render(circle) }\n",
    );
    assert!(
        root.errors.is_empty(),
        "root source must parse cleanly: {:?}",
        root.errors
    );
    let import = root
        .program
        .items
        .iter_mut()
        .find_map(|(item, _)| match item {
            Item::Import(import) => Some(import),
            _ => None,
        })
        .expect("root program must contain the shapes import");
    import.resolved_items = Some(module_items.clone().into());

    let root_id = ModulePath::root();
    let shapes_id = ModulePath::new(["shapes"]);
    let mut module_graph = ModuleGraph::new(root_id.clone());
    module_graph
        .add_module(Module {
            id: shapes_id.clone(),
            items: module_items,
            imports: vec![],
            source_paths: vec![],
            doc: None,
        })
        .expect("add shapes module");
    module_graph
        .add_module(Module {
            id: root_id.clone(),
            items: root.program.items.clone(),
            imports: vec![],
            source_paths: vec![],
            doc: None,
        })
        .expect("add root module");
    module_graph.topo_order = vec![shapes_id, root_id];

    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let output = checker.check_program(&Program {
        expansions: hew_parser::macro_syntax::ExpansionMap::default(),
        items: root.program.items,
        module_graph: Some(module_graph),
        module_doc: None,
    });

    assert!(
        output.errors.is_empty(),
        "module-local dyn trait call should type-check: {:#?}",
        output.errors
    );
    let dyn_call = output
        .dyn_trait_method_calls
        .values()
        .next()
        .expect("module-local dyn trait call should populate vtable metadata");
    assert_eq!(dyn_call.trait_name, "Drawable");
    assert_eq!(dyn_call.method_name, "draw");
}

#[test]
fn qualified_dyn_trait_keeps_foreign_method_order_and_identity() {
    let foreign = hew_parser::parse(
        "pub trait Shape { fn name(self) -> string; fn kind(self) -> string; } \
         pub fn show(s: dyn Shape) { println(s.name() + s.kind()); }",
    );
    assert!(foreign.errors.is_empty(), "{:#?}", foreign.errors);
    let source = "import ma;\n\ntrait Shape {\n    fn kind(self) -> string;\n    fn name(self) -> string;\n}\n\ntype Box {\n    v: i64;\n}\n\nimpl Shape for Box {\n    fn kind(self) -> string {\n        \"K\"\n    }\n    fn name(self) -> string {\n        \"N\"\n    }\n}\n\nfn announce(shape: dyn ma.Shape) -> string {\n    shape.name()\n}\n\nfn main() {\n    ma.show(Box { v: 1 });\n}\n";
    let mut root = hew_parser::parse(source);
    assert!(root.errors.is_empty(), "{:#?}", root.errors);
    let (Item::Import(import), _) = &mut root.program.items[0] else {
        panic!("expected module import");
    };
    import.resolved_items = Some(foreign.program.items.clone().into());
    import.resolved_source_paths = vec![std::path::PathBuf::from("ma.hew")];
    let root_id = ModulePath::root();
    let ma_id = ModulePath::new(["ma"]);
    let mut graph = ModuleGraph::new(root_id.clone());
    for (id, items, path) in [
        (ma_id.clone(), foreign.program.items, "ma.hew"),
        (root_id.clone(), root.program.items.clone(), "main.hew"),
    ] {
        graph
            .add_module(Module {
                id,
                items,
                imports: Vec::new(),
                source_paths: vec![std::path::PathBuf::from(path)],
                doc: None,
            })
            .unwrap();
    }
    graph.topo_order = vec![ma_id, root_id];
    root.program.module_graph = Some(graph);
    let output = Checker::new(ModuleRegistry::new(vec![])).check_program(&root.program);
    assert!(output.errors.is_empty(), "{:#?}", output.errors);
    let foreign_trait = output.defs.lookup_path("ma.Shape").expect("foreign trait");
    let show = output
        .defs
        .lookup_path("ma.show")
        .expect("foreign function");
    let Ty::TraitObject { traits } = &output.fn_sigs[&show].params[0].ty else {
        panic!("foreign parameter should be a trait object");
    };
    assert_eq!(traits[0].trait_id, Some(foreign_trait));
    let annotation = source.find("dyn ma.Shape").unwrap() + "dyn ma.".len();
    assert_eq!(
        output.resolutions.get(&SpanKey::in_module(
            &(annotation..annotation + "Shape".len()),
            0
        )),
        Some(&crate::check::scope::Resolution::Def(foreign_trait))
    );
    let coercion = output
        .dyn_trait_coercions
        .values()
        .next()
        .expect("concrete argument to foreign trait object");
    let layout = &output.trait_object_layouts[&coercion.target];
    assert_eq!(layout.closure, [foreign_trait]);
    assert_eq!(
        layout
            .slots
            .iter()
            .map(|slot| output.defs.name(slot.method).to_string())
            .collect::<Vec<_>>(),
        ["name", "kind"]
    );
    assert!(layout
        .slots
        .iter()
        .all(|slot| output.defs.owner(slot.method) == Some(foreign_trait)));
}

#[test]
fn dyn_trait_return_signature_is_admitted() {
    let source = r#"trait Named {
    fn name(self) -> string;
}

type Person {
    name: string;
}

impl Named for Person {
    fn name(self) -> string {
        self.name
    }
}

fn make_person() -> dyn Named {
    Person { name: "Ada" }
}
"#;

    let (errors, _) = parse_and_check(source);
    assert!(
        errors.is_empty(),
        "a dyn-returning signature must type-check: {errors:#?}"
    );
}

#[test]
fn nested_dyn_trait_return_signature_is_admitted() {
    let source = r#"trait Named {
    fn name(self) -> string;
}

type Person {
    name: string;
}

impl Named for Person {
    fn name(self) -> string {
        self.name
    }
}

fn maybe_person() -> Option<dyn Named> {
    .Some(Person { name: "Ada" })
}
"#;

    let (errors, _) = parse_and_check(source);
    assert!(
        errors.is_empty(),
        "a signature returning a carrier containing dyn Trait must type-check: {errors:#?}"
    );
}

#[test]
fn structural_satisfies_e1_guard_associated_types() {
    let (mut checker, trait_id) = make_checker_with_trait("Indexed", &["get"], true, false);
    assert!(
        !checker.type_structurally_satisfies(&checker.test_named("MyType", vec![]), trait_id),
        "E1 guard: traits with associated types must return false"
    );
}

#[test]
fn structural_satisfies_e1_guard_generic_methods() {
    let (mut checker, trait_id) = make_checker_with_trait("Mapper", &["map"], false, true);
    assert!(
        !checker.type_structurally_satisfies(&checker.test_named("MyType", vec![]), trait_id),
        "E1 guard: traits with generic methods must return false"
    );
}

#[test]
fn structural_satisfies_e1_guard_method_only_trait_unknown_type_returns_false() {
    // In E2, the placeholder is replaced with real method-presence matching.
    // An unregistered type still returns false because no methods are found.
    let (mut checker, trait_id) = make_checker_with_trait("Greet", &["hello"], false, false);
    assert!(
        !checker.type_structurally_satisfies(&checker.test_named("MyType", vec![]), trait_id),
        "unregistered type must not satisfy structural check even after E2"
    );
}

#[test]
fn type_satisfies_trait_bound_nominal_path_unchanged() {
    // Verify that existing nominal conformance still works after the
    // structural fallback was wired into type_satisfies_trait_bound.
    let source = r"
        trait Greet {
            fn hello(self);
        }

        type Greeter {}

        impl Greet for Greeter {
            fn hello(self) {}
        }

        fn use_greet<T: Greet>(t: T) {}

        fn main() {
            let g = Greeter {};
            use_greet(g);
        }
    ";

    let result = hew_parser::parse(source);
    assert!(
        result.errors.is_empty(),
        "parse errors: {:?}",
        result.errors
    );
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let output = checker.check_program(&result.program);
    assert!(
        output.errors.is_empty(),
        "nominal trait conformance must still succeed after E1 scaffold: {:?}",
        output.errors
    );
}

#[test]
fn type_satisfies_trait_bound_missing_impl_still_fails() {
    // A type that has no impl and no structural match must still fail the
    // bound — E1 must not silently accept it.
    let source = r"
        trait Greet {
            fn hello(self);
        }

        type Stranger {}

        fn use_greet<T: Greet>(t: T) {}

        fn main() {
            let s = Stranger {};
            use_greet(s);
        }
    ";

    let result = hew_parser::parse(source);
    assert!(
        result.errors.is_empty(),
        "parse errors: {:?}",
        result.errors
    );
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let output = checker.check_program(&result.program);
    assert!(
        !output.errors.is_empty(),
        "E1 must not accept a type with no impl and no structural match; expected errors"
    );
}

// -------------------------------------------------------------------------
// Primitive bound-satisfiability tests
//
// Guard the path where a primitive type (i64, f64, bool, string) satisfies a
// user-defined trait bound via an explicit `impl Trait for <primitive>`.
// Before the fix, the `_` arm in `type_satisfies_trait_bound` only consulted
// the `MarkerTrait` table and never checked `trait_impls_set`, causing all
// user-trait bounds on primitives to be falsely rejected.
// -------------------------------------------------------------------------

#[test]
fn primitive_i64_with_impl_satisfies_user_trait_bound() {
    // Positive: an explicit `impl Show for i64` must allow `i64` to satisfy
    // the `T: Show` bound on a generic function.
    let source = r#"
        trait Show {
            fn show(self) -> string;
        }

        impl Show for i64 {
            fn show(self) -> string { "i64" }
        }

        fn display<T: Show>(x: T) -> string {
            x.show()
        }

        fn main() -> i64 {
            let s = display(5);
            if s == "i64" { 0 } else { 1 }
        }
    "#;

    let result = hew_parser::parse(source);
    assert!(
        result.errors.is_empty(),
        "parse errors: {:?}",
        result.errors
    );
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let output = checker.check_program(&result.program);
    let bound_errors: Vec<_> = output
        .errors
        .iter()
        .filter(|e| matches!(e.kind, TypeErrorKind::BoundsNotSatisfied))
        .collect();
    assert!(
        bound_errors.is_empty(),
        "i64 with explicit impl must satisfy user-trait bound; got: {bound_errors:?}"
    );
}

#[test]
fn primitive_f64_bool_string_with_impl_satisfy_user_trait_bound() {
    // Positive: f64, bool, and string each satisfy the bound when an impl exists.
    let source = r#"
        trait Label {
            fn label(self) -> string;
        }

        impl Label for f64    { fn label(self)    -> string { "f64"    } }
        impl Label for bool   { fn label(self)   -> string { "bool"   } }
        impl Label for string { fn label(self) -> string { "string" } }

        fn tag<T: Label>(x: T) -> string {
            x.label()
        }

        fn main() -> i64 {
            let a = tag(1.5);
            let b = tag(true);
            let c = tag("hi");
            if a == "f64" && b == "bool" && c == "string" { 0 } else { 1 }
        }
    "#;

    let result = hew_parser::parse(source);
    assert!(
        result.errors.is_empty(),
        "parse errors: {:?}",
        result.errors
    );
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let output = checker.check_program(&result.program);
    let bound_errors: Vec<_> = output
        .errors
        .iter()
        .filter(|e| matches!(e.kind, TypeErrorKind::BoundsNotSatisfied))
        .collect();
    assert!(
        bound_errors.is_empty(),
        "f64/bool/string with explicit impl must satisfy user-trait bound; got: {bound_errors:?}"
    );
}

#[test]
fn primitive_without_impl_still_rejected_for_user_trait_bound() {
    // Negative: a primitive with no `impl Trait for <primitive>` must still
    // produce a `BoundsNotSatisfied` error — the fix must not weaken the gate.
    let source = r"
        trait Show {
            fn show(self) -> string;
        }

        fn display<T: Show>(x: T) -> string {
            x.show()
        }

        fn main() {
            let _ = display(5);
        }
    ";

    let result = hew_parser::parse(source);
    assert!(
        result.errors.is_empty(),
        "parse errors: {:?}",
        result.errors
    );
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let output = checker.check_program(&result.program);
    let bound_errors: Vec<_> = output
        .errors
        .iter()
        .filter(|e| matches!(e.kind, TypeErrorKind::BoundsNotSatisfied))
        .collect();
    assert!(
        !bound_errors.is_empty(),
        "primitive without a matching impl must still be rejected with BoundsNotSatisfied"
    );
}

#[test]
fn marker_trait_bounds_on_primitives_unaffected() {
    // Regression: built-in marker traits (e.g. `Ord`) on primitives must
    // still be satisfied via the `MarkerTrait` table, not just through
    // `trait_impls_set`.  The fix adds a pre-check for user impls but must
    // not remove or skip the `MarkerTrait` fallback.
    let source = r"
        fn max_val<T: Ord>(a: T, b: T) -> T {
            if a > b { a } else { b }
        }

        fn main() -> i64 {
            max_val(3, 7)
        }
    ";

    let result = hew_parser::parse(source);
    assert!(
        result.errors.is_empty(),
        "parse errors: {:?}",
        result.errors
    );
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let output = checker.check_program(&result.program);
    let bound_errors: Vec<_> = output
        .errors
        .iter()
        .filter(|e| matches!(e.kind, TypeErrorKind::BoundsNotSatisfied))
        .collect();
    assert!(
        bound_errors.is_empty(),
        "built-in Ord marker on i64 must still satisfy bound after primitive-impl fix; got: {bound_errors:?}"
    );
}

#[test]
fn partial_ord_marker_bounds_accept_i64_and_f64() {
    let source = r"
        fn smaller<T: PartialOrd>(a: T, b: T) -> T {
            if a < b { a } else { b }
        }

        fn main() -> i64 {
            let i = smaller(3, 7);
            let f = smaller(3.5, 2.0);
            if i == 3 && f > 2.0 { 0 } else { 1 }
        }
    ";

    let output = check_source(source);
    assert!(
        output.errors.is_empty(),
        "PartialOrd marker bound should accept i64 and f64 comparisons; got: {:?}",
        output.errors
    );
}

#[test]
fn unknown_trait_bound_reports_unknown_trait_not_missing_impl() {
    let source = r"
        fn passthrough<T: Mystery>(x: T) -> T { x }

        fn main() {
            let _ = passthrough(5);
        }
    ";

    let output = check_source(source);
    assert!(
        output.errors.iter().any(|e| {
            e.kind == TypeErrorKind::UndefinedType && e.message.contains("unknown trait `Mystery`")
        }),
        "unknown trait bound should report an unknown trait diagnostic; got: {:?}",
        output.errors
    );
    assert!(
        !output
            .errors
            .iter()
            .any(|e| e.message.contains("does not implement trait `Mystery`")),
        "unknown trait bound must not be reported as a missing impl; got: {:?}",
        output.errors
    );
}

#[test]
fn unbounded_generic_ordering_requires_partial_ord_bound() {
    let source = r"
        fn smaller<T>(a: T, b: T) -> T {
            if a < b { a } else { b }
        }

        fn main() -> i64 {
            smaller(3, 7)
        }
    ";

    let output = check_source(source);
    assert!(
        output.errors.iter().any(|e| {
            e.kind == TypeErrorKind::InvalidOperation
                && e.message.contains("requires type parameter `T`")
                && e.message.contains("`PartialOrd`")
                && e.span.start < e.span.end
        }),
        "unbounded generic ordering should report a spanned PartialOrd-bound error; got: {:?}",
        output.errors
    );
    assert!(
        !output
            .errors
            .iter()
            .any(|e| e.message.contains("IntCmp lhs is not an integer")),
        "generic ordering must not leak the backend IntCmp diagnostic; got: {:?}",
        output.errors
    );
}

// -------------------------------------------------------------------------
// E2 structural method-presence tests
//
// These exercises the live structural-satisfaction logic that replaced the
// E1 placeholder.  Programs use `impl Type { fn method }` (no trait) so
// the method is registered in `type_defs.methods` without a nominal impl.
// -------------------------------------------------------------------------

#[test]
fn structural_e2_single_method_match_satisfies_bound() {
    // Positive: a type that has the required method via a bare impl block
    // (no explicit `impl Trait for Type`) must satisfy the bound structurally.
    let source = r"
        trait Area {
            fn area(self) -> i64;
        }

        type Square {}

        impl Square {
            fn area(self) -> i64 { 1 }
        }

        fn measure<T: Area>(s: T) -> i64 {
            s.area()
        }

        fn main() {
            let sq = Square {};
            let _ = measure(sq);
        }
    ";

    let result = hew_parser::parse(source);
    assert!(
        result.errors.is_empty(),
        "parse errors: {:?}",
        result.errors
    );
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let output = checker.check_program(&result.program);
    let bound_err = output
        .errors
        .iter()
        .any(|e| matches!(e.kind, TypeErrorKind::BoundsNotSatisfied));
    assert!(
        !bound_err,
        "structural method match must satisfy Area bound; got: {:?}",
        output.errors
    );
}

#[test]
fn structural_e2_multi_method_trait_all_present_satisfies_bound() {
    // Positive: all required methods present → bound satisfied.
    let source = r#"
        trait Named {
            fn label(self) -> string;
            fn code(self) -> i64;
        }

        type Widget {}

        impl Widget {
            fn label(self) -> string { "w" }
            fn code(self) -> i64 { 0 }
        }

        fn print_label<T: Named>(t: T) -> string {
            t.label()
        }

        fn main() {
            let w = Widget {};
            let _ = print_label(w);
        }
    "#;

    let result = hew_parser::parse(source);
    assert!(
        result.errors.is_empty(),
        "parse errors: {:?}",
        result.errors
    );
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let output = checker.check_program(&result.program);
    let bound_err = output
        .errors
        .iter()
        .any(|e| matches!(e.kind, TypeErrorKind::BoundsNotSatisfied));
    assert!(
        !bound_err,
        "all methods present → Named bound must be satisfied; got: {:?}",
        output.errors
    );
}

#[test]
fn structural_e2_method_with_non_self_param_satisfies_bound() {
    // Positive: trait method has a non-receiver parameter; the type's method
    // must have the same arity and parameter type.
    let source = r"
        trait Scalable {
            fn scale(self, factor: i64) -> i64;
        }

        type Brick {}

        impl Brick {
            fn scale(self, factor: i64) -> i64 { factor }
        }

        fn resize<T: Scalable>(t: T) -> i64 {
            t.scale(2)
        }

        fn main() {
            let b = Brick {};
            let _ = resize(b);
        }
    ";

    let result = hew_parser::parse(source);
    assert!(
        result.errors.is_empty(),
        "parse errors: {:?}",
        result.errors
    );
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let output = checker.check_program(&result.program);
    let bound_err = output
        .errors
        .iter()
        .any(|e| matches!(e.kind, TypeErrorKind::BoundsNotSatisfied));
    assert!(
        !bound_err,
        "matching non-receiver param must satisfy Scalable bound; got: {:?}",
        output.errors
    );
}

#[test]
fn structural_e2_nominal_impl_still_preferred_over_structural() {
    // Positive: an explicit `impl Trait for Type` still works; E2 must not
    // break the nominal path.
    let source = r"
        trait Area {
            fn area(self) -> i64;
        }

        type Circle {}

        impl Area for Circle {
            fn area(self) -> i64 { 3 }
        }

        fn measure<T: Area>(s: T) -> i64 {
            s.area()
        }

        fn main() {
            let c = Circle {};
            let _ = measure(c);
        }
    ";

    let result = hew_parser::parse(source);
    assert!(
        result.errors.is_empty(),
        "parse errors: {:?}",
        result.errors
    );
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let output = checker.check_program(&result.program);
    let bound_err = output
        .errors
        .iter()
        .any(|e| matches!(e.kind, TypeErrorKind::BoundsNotSatisfied));
    assert!(
        !bound_err,
        "explicit impl must still satisfy bound in E2; got: {:?}",
        output.errors
    );
}

#[test]
fn structural_e2_wrong_return_type_does_not_satisfy_bound() {
    // Negative: the type has a method with the right name but wrong return type;
    // the bound must not be satisfied.
    let source = r#"
        trait Area {
            fn area(self) -> i64;
        }

        type Triangle {}

        impl Triangle {
            fn area(self) -> string { "big" }
        }

        fn measure<T: Area>(s: T) -> i64 {
            s.area()
        }

        fn main() {
            let t = Triangle {};
            let _ = measure(t);
        }
    "#;

    let result = hew_parser::parse(source);
    assert!(
        result.errors.is_empty(),
        "parse errors: {:?}",
        result.errors
    );
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let output = checker.check_program(&result.program);
    assert!(
        output
            .errors
            .iter()
            .any(|e| matches!(e.kind, TypeErrorKind::BoundsNotSatisfied)),
        "wrong return type must not satisfy Area bound; got: {:?}",
        output.errors
    );
}

#[test]
fn structural_e2_wrong_arity_does_not_satisfy_bound() {
    // Negative: the type's method has one extra non-receiver parameter;
    // the arity mismatch must cause the bound to fail.
    let source = r"
        trait Ping {
            fn ping(self) -> i64;
        }

        type Server {}

        impl Server {
            fn ping(self, timeout: i64) -> i64 { 1 }
        }

        fn use_ping<T: Ping>(t: T) -> i64 {
            t.ping()
        }

        fn main() {
            let s = Server {};
            let _ = use_ping(s);
        }
    ";

    let result = hew_parser::parse(source);
    assert!(
        result.errors.is_empty(),
        "parse errors: {:?}",
        result.errors
    );
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let output = checker.check_program(&result.program);
    assert!(
        output
            .errors
            .iter()
            .any(|e| matches!(e.kind, TypeErrorKind::BoundsNotSatisfied)),
        "arity mismatch must not satisfy Ping bound; got: {:?}",
        output.errors
    );
}

#[test]
fn structural_e2_missing_one_of_two_methods_does_not_satisfy_bound() {
    // Negative: a multi-method trait where only one of two required methods is present.
    let source = r#"
        trait Named {
            fn label(self) -> string;
            fn code(self) -> i64;
        }

        type Partial {}

        impl Partial {
            fn label(self) -> string { "p" }
            // `code` is intentionally missing
        }

        fn use_named<T: Named>(t: T) -> string {
            t.label()
        }

        fn main() {
            let p = Partial {};
            let _ = use_named(p);
        }
    "#;

    let result = hew_parser::parse(source);
    assert!(
        result.errors.is_empty(),
        "parse errors: {:?}",
        result.errors
    );
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let output = checker.check_program(&result.program);
    assert!(
        output
            .errors
            .iter()
            .any(|e| matches!(e.kind, TypeErrorKind::BoundsNotSatisfied)),
        "partial method set must not satisfy Named bound; got: {:?}",
        output.errors
    );
}

#[test]
fn structural_e2_all_default_methods_still_requires_explicit_impl() {
    // Negative (conservative): a trait whose every method has a default body
    // has no required methods.  E2 returns false in that case — an explicit
    // `impl Trait for Type` is still needed, keeping explicit impls authoritative
    // for default-only and marker-like traits.
    let source = r#"
        trait WithDefault {
            fn greet(self) -> string { "hello" }
        }

        type Thingy {}

        impl Thingy {
            fn greet(self) -> string { "world" }
        }

        fn use_it<T: WithDefault>(t: T) {}

        fn main() {
            let t = Thingy {};
            use_it(t);
        }
    "#;

    let result = hew_parser::parse(source);
    assert!(
        result.errors.is_empty(),
        "parse errors: {:?}",
        result.errors
    );
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let output = checker.check_program(&result.program);
    assert!(
        output
            .errors
            .iter()
            .any(|e| matches!(e.kind, TypeErrorKind::BoundsNotSatisfied)),
        "all-default-method trait must require explicit impl; got: {:?}",
        output.errors
    );
}

// -------------------------------------------------------------------------
// Bound-diagnostic clarity tests (v0.3.0 slice: bound-diagnostic-clarity)
//
// These tests verify that BoundsNotSatisfied errors carry a diagnostic hint
// (in `suggestions`) that distinguishes the concrete failure mode:
//   • missing method(s)
//   • arity mismatch
//   • return-type / signature mismatch
//   • E1 guard requiring an explicit `impl` declaration
// -------------------------------------------------------------------------

#[test]
fn bound_diagnostic_missing_method_hint() {
    // A type that has no method at all should produce a hint naming the missing method.
    let source = r"
        trait Ping {
            fn ping(self) -> i64;
        }

        type Widget {}

        fn use_ping<T: Ping>(t: T) -> i64 { 0 }

        fn main() {
            let w = Widget {};
            let _ = use_ping(w);
        }
    ";

    let result = hew_parser::parse(source);
    assert!(
        result.errors.is_empty(),
        "parse errors: {:?}",
        result.errors
    );
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let output = checker.check_program(&result.program);

    let err = output
        .errors
        .iter()
        .find(|e| matches!(e.kind, TypeErrorKind::BoundsNotSatisfied))
        .expect("expected BoundsNotSatisfied error");

    assert!(
        err.suggestions
            .iter()
            .any(|s| s.contains("ping") && s.contains("missing")),
        "suggestion should mention missing method `ping`; got suggestions: {:?}",
        err.suggestions
    );
}

#[test]
fn bound_diagnostic_arity_mismatch_hint() {
    // A type whose method has the right name but the wrong number of parameters
    // should produce a hint mentioning the arity mismatch.
    let source = r"
        trait Measure {
            fn measure(self) -> i64;
        }

        type Ruler {}

        impl Ruler {
            fn measure(self, scale: i64) -> i64 { scale }
        }

        fn use_measure<T: Measure>(t: T) -> i64 { 0 }

        fn main() {
            let r = Ruler {};
            let _ = use_measure(r);
        }
    ";

    let result = hew_parser::parse(source);
    assert!(
        result.errors.is_empty(),
        "parse errors: {:?}",
        result.errors
    );
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let output = checker.check_program(&result.program);

    let err = output
        .errors
        .iter()
        .find(|e| matches!(e.kind, TypeErrorKind::BoundsNotSatisfied))
        .expect("expected BoundsNotSatisfied error");

    assert!(
        err.suggestions.iter().any(|s| s.contains("arity")),
        "suggestion should mention arity mismatch; got: {:?}",
        err.suggestions
    );
}

#[test]
fn bound_diagnostic_return_type_mismatch_hint() {
    // A type whose method has the right name and arity but returns the wrong type
    // should produce a hint mentioning the return-type mismatch.
    let source = r#"
        trait Label {
            fn label(self) -> string;
        }

        type Tag {}

        impl Tag {
            fn label(self) -> i64 { 0 }
        }

        fn use_label<T: Label>(t: T) -> string { "" }

        fn main() {
            let tag = Tag {};
            let _ = use_label(tag);
        }
    "#;

    let result = hew_parser::parse(source);
    assert!(
        result.errors.is_empty(),
        "parse errors: {:?}",
        result.errors
    );
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let output = checker.check_program(&result.program);

    let err = output
        .errors
        .iter()
        .find(|e| matches!(e.kind, TypeErrorKind::BoundsNotSatisfied))
        .expect("expected BoundsNotSatisfied error");

    assert!(
        err.suggestions.iter().any(|s| s.contains("return-type")),
        "suggestion should mention return-type mismatch; got: {:?}",
        err.suggestions
    );
}

#[test]
fn bound_diagnostic_e1_associated_type_requires_explicit_impl_hint() {
    // A trait that declares an associated type triggers the E1 guard.
    // The diagnostic hint should tell the user an explicit impl is needed.
    let source = r"
        trait Container {
            type Item;
            fn get(self) -> i64;
        }

        type Box {}

        fn use_container<T: Container>(t: T) -> i64 { 0 }

        fn main() {
            let b = Box {};
            let _ = use_container(b);
        }
    ";

    let result = hew_parser::parse(source);
    assert!(
        result.errors.is_empty(),
        "parse errors: {:?}",
        result.errors
    );
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let output = checker.check_program(&result.program);

    let err = output
        .errors
        .iter()
        .find(|e| matches!(e.kind, TypeErrorKind::BoundsNotSatisfied))
        .expect("expected BoundsNotSatisfied error");

    assert!(
        err.suggestions
            .iter()
            .any(|s| s.contains("explicit") && s.contains("impl")),
        "suggestion should mention explicit impl for E1 (associated type) guard; got: {:?}",
        err.suggestions
    );
}

#[test]
fn trait_method_where_clause_bound_enforced_negative() {
    let source = r#"
        trait Printable {
            fn print(self) -> string;
        }

        trait Formatter {
            fn apply<U>(self, value: U) -> string where U: Printable;
        }

        type Printer {}
        type Page {}
        type Rock {}

        impl Printable for Page {
            fn print(self) -> string { "page" }
        }

        impl Formatter for Printer {
            fn apply<U>(self, value: U) -> string where U: Printable {
                "formatted"
            }
        }

        fn run<T: Formatter>(item: T) {
            let _ = item.apply(Rock {});
        }
    "#;

    let result = hew_parser::parse(source);
    assert!(
        result.errors.is_empty(),
        "parse errors: {:?}",
        result.errors
    );

    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let output = checker.check_program(&result.program);
    let err = output
        .errors
        .iter()
        .find(|e| matches!(e.kind, TypeErrorKind::BoundsNotSatisfied))
        .expect("expected BoundsNotSatisfied error");

    assert!(
        err.message.contains("Printable") && err.message.contains('U'),
        "expected bound error to mention the method-level bound, got {err:?}"
    );
}

#[test]
fn trait_method_where_clause_bound_enforced_positive() {
    let source = r#"
        trait Printable {
            fn print(self) -> string;
        }

        trait Formatter {
            fn apply<U>(self, value: U) -> string where U: Printable;
        }

        type Printer {}
        type Page {}

        impl Printable for Page {
            fn print(self) -> string { "page" }
        }

        impl Formatter for Printer {
            fn apply<U>(self, value: U) -> string where U: Printable {
                "formatted"
            }
        }

        fn run<T: Formatter>(item: T) {
            let ok = item.apply(Page {});
            println(ok);
        }
    "#;

    let result = hew_parser::parse(source);
    assert!(
        result.errors.is_empty(),
        "parse errors: {:?}",
        result.errors
    );

    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let output = checker.check_program(&result.program);
    assert!(
        output.errors.is_empty(),
        "expected method-level where-clause bound to be satisfied, got {:?}",
        output.errors
    );
    assert!(
        output
            .call_type_args
            .values()
            .any(|args| args == &vec![crate::ty::Ty::named_in(&output.defs, "Page", vec![])]),
        "expected method-level bound call to infer U=Page, got {:?}",
        output.call_type_args
    );
}

#[test]
fn named_method_lookup_prefers_type_defs_before_fn_sigs() {
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));

    let mut methods = HashMap::new();
    methods.insert(
        "hello".to_string(),
        FnSig {
            return_type: Ty::String,
            ..FnSig::default()
        },
    );
    let __id = checker.test_declaration("Speaker");
    checker
        .type_defs
        .insert(__id, make_test_type_def("Speaker", vec![], methods));
    checker.test_fn_sig(
        "Speaker::hello",
        FnSig {
            return_type: Ty::I64,
            ..FnSig::default()
        },
    );

    let sig = checker
        .lookup_named_method_sig(
            Ty::named_in(&checker.defs, "Speaker", Vec::new())
                .head()
                .unwrap(),
            &[],
            "hello",
        )
        .expect("type_defs method should resolve");
    assert_eq!(sig.return_type, Ty::String);
}

#[test]
fn named_type_with_get_method_rejects_bracket_index_via_type_def() {
    // m[k] on a named type that has a `.get()` method is no longer accepted;
    // the checker must emit a diagnostic pointing at `.get(k)`.
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));

    let mut methods = HashMap::new();
    methods.insert(
        "get".to_string(),
        FnSig {
            param_names: vec!["index".to_string()],
            params: vec![crate::CallableParameter::borrowed(Ty::I64)],
            return_type: Ty::param(crate::ParamHead::for_test("T")),
            ..FnSig::default()
        },
    );
    let __id = checker.test_declaration("Boxy");
    checker.type_defs.insert(
        __id,
        make_test_type_def("Boxy", vec![crate::ParamHead::for_test("T")], methods),
    );
    checker.env.define(
        Ident::new("boxy"),
        checker.test_named("Boxy", vec![Ty::String]),
        false,
    );

    let expr = Expr::Index {
        object: hew_parser::chain::Chain::new((Expr::Ident(Ident::new("boxy")), 0..4)),
        index: Box::new(make_int_literal(0, 5..6)),
    };

    let ty = checker.synthesize(&expr, &(0..6));
    assert_eq!(
        ty,
        Ty::Error,
        "bracket-index on named type must produce Ty::Error"
    );
    assert!(
        !checker.errors.is_empty(),
        "expected a diagnostic for bracket-index on named type with .get()"
    );
    let msg = &checker.errors[0].message;
    assert!(
        msg.contains(".get(k)"),
        "diagnostic should point at .get(k), got: {msg}"
    );
}

#[test]
fn named_type_with_get_method_rejects_bracket_index_via_fn_sig() {
    // Same as above but the `get` method is registered via fn_sigs rather than
    // inline on the type_def (the fn_sig-fallback path in lookup_named_method_sig).
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let __id = checker.test_declaration("Wrapper");
    checker.type_defs.insert(
        __id,
        make_test_type_def(
            "Wrapper",
            vec![crate::ParamHead::for_test("T")],
            HashMap::new(),
        ),
    );
    checker.test_method_sig(
        __id,
        "get",
        FnSig {
            param_names: vec!["index".to_string()],
            params: vec![crate::CallableParameter::borrowed(Ty::I64)],
            return_type: Ty::param(crate::ParamHead::for_test("T")),
            ..FnSig::default()
        },
    );
    checker.env.define(
        Ident::new("wrapper"),
        checker.test_named("Wrapper", vec![Ty::String]),
        false,
    );

    let expr = Expr::Index {
        object: hew_parser::chain::Chain::new((Expr::Ident(Ident::new("wrapper")), 0..7)),
        index: Box::new(make_int_literal(0, 8..9)),
    };

    let ty = checker.synthesize(&expr, &(0..9));
    assert_eq!(
        ty,
        Ty::Error,
        "bracket-index on named type must produce Ty::Error"
    );
    assert!(
        !checker.errors.is_empty(),
        "expected a diagnostic for bracket-index on named type with .get() via fn_sigs"
    );
    let msg = &checker.errors[0].message;
    assert!(
        msg.contains(".get(k)"),
        "diagnostic should point at .get(k), got: {msg}"
    );
}

#[test]
fn hashmap_bracket_index_is_a_compile_error() {
    // m[k] on HashMap<string, i64> must be a compile error since the
    // named-type .get() fallback is removed. The explicit m.get(k) is the
    // correct form (returns Option<i64>).
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));

    // Register HashMap with a string-keyed .get() method (as the stdlib defines it).
    // Return type is Option<V>, represented as the Named form.
    let option_v = Ty::Named {
        head: crate::TypeHead::Builtin(crate::BuiltinType::Option),
        args: vec![Ty::param(crate::ParamHead::for_test("V"))],
    };
    let mut methods = HashMap::new();
    methods.insert(
        "get".to_string(),
        FnSig {
            param_names: vec!["key".to_string()],
            params: vec![crate::CallableParameter::borrowed(Ty::String)],
            return_type: option_v,
            ..FnSig::default()
        },
    );
    let __id = checker.test_declaration("HashMap");
    checker.type_defs.insert(
        __id,
        make_test_type_def(
            "HashMap",
            vec![
                crate::ParamHead::for_test("K"),
                crate::ParamHead::for_test("V"),
            ],
            methods,
        ),
    );
    checker.env.define(
        Ident::new("m"),
        checker.test_named("HashMap", vec![Ty::String, Ty::I64]),
        false,
    );

    // Use an i64 index so the only diagnostic comes from the named-type guard,
    // not from a type mismatch on the index expression itself.
    let expr = Expr::Index {
        object: hew_parser::chain::Chain::new((Expr::Ident(Ident::new("m")), 0..1)),
        index: Box::new(make_int_literal(0, 2..3)),
    };

    let ty = checker.synthesize(&expr, &(0..8));
    assert_eq!(ty, Ty::Error, "m[k] on HashMap must produce Ty::Error");
    assert!(
        !checker.errors.is_empty(),
        "m[k] on HashMap<string, i64> must produce a diagnostic"
    );
    let msg = &checker.errors[0].message;
    assert!(
        msg.contains(".get(k)"),
        "diagnostic should point at .get(k), got: {msg}"
    );
}

#[test]
fn index_trait_user_impl_runs() {
    let output = check_source(
        r"type Grid {
    bias: i32;
}

impl Index<i32> for Grid {
    type Output = i32;

    fn get(self, index: i32) -> Option<i32> {
        .Some(self.bias + index)
    }

    fn at(self, index: i32) -> i32 {
        self.bias + index
    }
}

fn f() -> i32 {
    let g = Grid { bias: 40 };
    g[2]
}
",
    );
    assert!(
        output.errors.is_empty(),
        "user Index impl should type-check: {:?}",
        output.errors
    );
}

#[test]
fn index_dispatch_via_trait_for_vec() {
    let output = check_source("fn f(xs: Vec<i32>) -> i32 { xs[0] }");
    assert!(
        output.errors.is_empty(),
        "Vec indexing should continue to type-check through the auto-impl path: {:?}",
        output.errors
    );
}

#[test]
fn hashmap_string_key_index_yields_bare_value_not_option() {
    let bare = check_source(r#"fn f(m: HashMap<string, i32>) -> i32 { m["k"] }"#);
    assert!(
        bare.errors.is_empty(),
        "HashMap<string, _> read indexing should type-check as bare V: {:?}",
        bare.errors
    );

    let option = check_source(r#"fn f(m: HashMap<string, i32>) -> Option<i32> { m["k"] }"#);
    assert!(
        !option.errors.is_empty(),
        "HashMap read index returns bare V, so an Option<i32> return must mismatch: {:?}",
        option.errors
    );
}

#[test]
fn dyn_index_with_output_binding() {
    let output = check_source("fn f(idx: dyn Index<i64, Output = i32>) -> i32 { idx[2] }");
    assert!(
        output.errors.is_empty(),
        "dyn Index<i64, Output = i32> indexing should type-check: {:?}",
        output.errors
    );
    assert!(
        output
            .dyn_trait_method_calls
            .values()
            .any(|call| call.trait_name == "Index" && call.method_name == "at"),
        "checker should record a dyn Index::at vtable dispatch for []"
    );
}

#[test]
fn generic_calls_project_the_selected_trait_application() {
    let declarations = r"trait Tagged<Tag> { type Item; }
type Reading {}
impl Tagged<string> for Reading { type Item = string; }
impl Tagged<i64> for Reading { type Item = bool; }
fn take<T: Tagged<i64>>(r: T, v: T.Item) -> T.Item { v }
fn take_str<T: Tagged<string>>(r: T, v: T.Item) -> T.Item { v }
";

    for (callee, valid, invalid, item, mismatch) in [
        (
            "take",
            "true",
            r#""wrong""#,
            Ty::Bool,
            "expected `bool`, found `string`",
        ),
        (
            "take_str",
            r#""ok""#,
            "true",
            Ty::String,
            "expected `string`, found `bool`",
        ),
    ] {
        let call = format!("{callee}(Reading {{}}, {valid})");
        let source = format!("{declarations}fn test() -> {item} {{ {call} }}");
        let output = check_source(&source);
        assert!(output.errors.is_empty(), "{call}: {:?}", output.errors);
        let site = source.find(&call).unwrap();
        let key = SpanKey::in_module(&(site..site + call.len()), 0);
        let type_args = &output.call_type_args[&key];
        assert_eq!(type_args.len(), 2, "{call}: {type_args:?}");
        assert_eq!(type_args[1], item, "{call}");

        let call = format!("{callee}(Reading {{}}, {invalid})");
        let output = check_source(&format!("{declarations}fn test() {{ {call}; }}"));
        assert_eq!(output.errors.len(), 1, "{call}: {:?}", output.errors);
        assert!(matches!(
            output.errors[0].kind,
            TypeErrorKind::Mismatch { .. }
        ));
        assert!(
            output.errors[0].message.contains(mismatch),
            "{call}: {:?}",
            output.errors
        );
    }
}

#[test]
fn generic_call_projection_waits_for_later_arguments() {
    let declarations = r"trait Tagged<Tag> { type Item; }
type Reading {}
impl Tagged<i64> for Reading { type Item = bool; }
impl Tagged<string> for Reading { type Item = string; }
fn take<T: Tagged<i64>>(v: T.Item, r: T) -> T.Item { v }
fn take_tag<Tag, T: Tagged<Tag>>(v: T.Item, r: T, tag: Tag) -> T.Item { v }
";
    for (valid, invalid, result, mismatch) in [
        (
            "take(true, Reading {})",
            r#"take("wrong", Reading {})"#,
            "bool",
            "expected `bool`, found `string`",
        ),
        (
            r#"take_tag("ok", Reading {}, tag)"#,
            "take_tag(true, Reading {}, tag)",
            "string",
            "expected `string`, found `bool`",
        ),
    ] {
        let output = check_source(&format!(
            "{declarations}fn test(tag: string) -> {result} {{ {valid} }}"
        ));
        assert!(output.errors.is_empty(), "{valid}: {:?}", output.errors);

        let output = check_source(&format!(
            "{declarations}fn test(tag: string) {{ {invalid}; }}"
        ));
        assert_eq!(output.errors.len(), 1, "{invalid}: {:?}", output.errors);
        assert!(matches!(
            output.errors[0].kind,
            TypeErrorKind::Mismatch { .. }
        ));
        assert!(
            output.errors[0].message.contains(mismatch),
            "{invalid}: {:?}",
            output.errors
        );
    }
}

#[test]
fn qualified_inherited_projection_requires_the_written_trait_application() {
    let declarations = r"trait Tagged<Tag> { type Item; }
trait Child<Tag>: Tagged<Tag> { fn marker(self) -> i64; }
type Reading {}
impl Tagged<i64> for Reading { type Item = Option<bool>; }
impl Tagged<string> for Reading { type Item = Option<bool>; }
";
    let child_impl = "impl Child<i64> for Reading { fn marker(self) -> i64 { 1 } }\n";
    let concrete = "fn read() -> <Reading as Child<i64>>.Item { .None }\n";
    let generic = "fn keep<T: Child<i64>>(item: <T as Child<i64>>.Item) -> T.Item { item }";
    let output = check_source(&format!("{declarations}{child_impl}{concrete}{generic}"));
    assert!(output.errors.is_empty(), "{:?}", output.errors);

    for source in [
        format!("{declarations}{concrete}fn main() {{ assert(read() == .None); }}"),
        format!(
            "{declarations}{child_impl}{}",
            concrete.replace("Child<i64>", "Child<string>")
        ),
        format!(
            "{declarations}{}",
            generic.replace("T: Child<i64>", "T: Tagged<i64>")
        ),
    ] {
        let output = check_source(&source);
        assert!(
            output
                .errors
                .iter()
                .any(|error| error.message.contains("does not satisfy")
                    && error.message.contains("Child<")),
            "{:?}",
            output.errors
        );
    }
}

#[test]
fn contextual_variant_uses_the_projection_inferred_from_later_arguments() {
    let declarations = r"trait Tagged<Tag> { type Item; }
type Reading {}
impl Tagged<i64> for Reading { type Item = Option<bool>; }
impl Tagged<string> for Reading { type Item = Option<string>; }
fn take<T: Tagged<i64>>(v: T.Item, r: T) -> T.Item { v }
fn take_tag<Tag, T: Tagged<Tag>>(v: T.Item, r: T, tag: Tag) -> T.Item { v }
";
    for (valid, invalid, result) in [
        (
            "take(.None, Reading {})",
            "take(.Some(1), Reading {})",
            "Option<bool>",
        ),
        (
            r#"take_tag(.Some("ok"), Reading {}, tag)"#,
            "take_tag(.Some(false), Reading {}, tag)",
            "Option<string>",
        ),
    ] {
        let output = check_source(&format!(
            "{declarations}fn test(tag: string) -> {result} {{ {valid} }}"
        ));
        assert!(output.errors.is_empty(), "{valid}: {:?}", output.errors);

        let output = check_source(&format!(
            "{declarations}fn test(tag: string) {{ {invalid}; }}"
        ));
        assert_eq!(output.errors.len(), 1, "{invalid}: {:?}", output.errors);
        assert!(matches!(
            output.errors[0].kind,
            TypeErrorKind::Mismatch { .. }
        ));
    }
}

#[test]
fn nested_contextual_variants_use_projections_inferred_from_later_arguments() {
    let declarations = r"trait Tagged<Tag> { type Item; }
type Reading {}
impl Tagged<i64> for Reading { type Item = Option<bool>; }
impl Tagged<string> for Reading { type Item = Option<string>; }
fn take<T: Tagged<i64>>(v: T.Item, r: T) {}
fn take_nested<Tag, T: Tagged<Tag>>(v: (bool, Option<T.Item>), r: T, tag: Tag) {}
";
    for call in [
        "take(if flag { .None } else { .Some(true) }, Reading {})",
        "take(match n { 0 => .None, _ => .Some(true) }, Reading {})",
        "take({ .None }, Reading {})",
        r#"take_nested((flag, .Some(if flag { .None } else { .Some("ok") })), Reading {}, tag)"#,
    ] {
        let output = check_source(&format!(
            "{declarations}fn test(flag: bool, n: i64, tag: string) {{ {call}; }}"
        ));
        assert!(output.errors.is_empty(), "{call}: {:?}", output.errors);
    }

    let output = check_source(&format!(
        r#"{declarations}fn test(flag: bool) {{
            take(if flag {{ .None }} else {{ .Some("bad") }}, Reading {{}});
        }}"#
    ));
    assert_eq!(output.errors.len(), 1, "{:?}", output.errors);
    assert!(matches!(
        output.errors[0].kind,
        TypeErrorKind::Mismatch { .. }
    ));
    assert!(
        output.errors[0]
            .message
            .contains("expected `bool`, found `string`"),
        "{:?}",
        output.errors
    );
}

#[test]
fn projection_argument_inference_preserves_source_order_ownership() {
    let declarations = r"trait Source { type Item; }
type Reading {}
impl Source for Reading { type Item = Option<bool>; }
#[resource]
type Sensor {}
impl Sensor {
    fn reading(self) -> Reading { Reading {} }
    fn close(consume self) {}
}
fn take<T: Source>(v: T.Item, r: T) {}
";
    let moved = "v: { sensor.close(); .None }";
    let borrowed = "r: sensor.reading()";
    let output = check_source(&format!(
        "{declarations}fn test(consume sensor: Sensor) {{ take({borrowed}, {moved}); }}"
    ));
    assert!(output.errors.is_empty(), "{:?}", output.errors);

    let source =
        format!("{declarations}fn test(consume sensor: Sensor) {{ take({moved}, {borrowed}); }}");
    let output = check_source(&source);
    assert_eq!(output.errors.len(), 1, "{:?}", output.errors);
    let error = &output.errors[0];
    assert_eq!(error.kind, TypeErrorKind::UseAfterMove, "{error:?}");
    let borrow = source.rfind("sensor.reading()").unwrap();
    assert_eq!(error.span, borrow..borrow + "sensor".len());
}

#[test]
fn tuple_argument_projects_an_associated_type_from_its_receiver_element() {
    let declarations = r"trait Tagged<Tag> { type Item; }
type Reading {}
impl Tagged<i64> for Reading { type Item = string; }
impl Tagged<string> for Reading { type Item = bool; }
fn take<T: Tagged<i64>>(pair: (T, T.Item)) -> T.Item { pair.1 }
";
    for (valid, invalid) in [
        (r#"take((Reading {}, "ok"))"#, "take((Reading {}, true))"),
        ("take(pair)", "take(wrong)"),
    ] {
        let output = check_source(&format!(
            "{declarations}fn test(pair: (Reading, string)) -> string {{ {valid} }}"
        ));
        assert!(output.errors.is_empty(), "{valid}: {:?}", output.errors);

        let output = check_source(&format!(
            "{declarations}fn test(wrong: (Reading, bool)) {{ {invalid}; }}"
        ));
        assert_eq!(output.errors.len(), 1, "{invalid}: {:?}", output.errors);
        assert!(matches!(
            output.errors[0].kind,
            TypeErrorKind::Mismatch { .. }
        ));
    }
}

#[test]
fn qualified_projection_uses_the_written_or_bound_trait_application() {
    for (bound, qualifier, valid, invalid, result, mismatch) in [
        (
            "Tagged<i64>",
            "Tagged",
            "true",
            r#""wrong""#,
            "bool",
            "expected `bool`, found `string`",
        ),
        (
            "Tagged<i64> + Tagged<string>",
            "Tagged<string>",
            r#""ok""#,
            "true",
            "string",
            "expected `string`, found `bool`",
        ),
    ] {
        let declarations = format!(
            r"trait Tagged<Tag> {{ type Item; }}
type Reading {{}}
impl Tagged<i64> for Reading {{ type Item = bool; }}
impl Tagged<string> for Reading {{ type Item = string; }}
fn take<T: {bound}>(r: T, v: <T as {qualifier}>.Item) -> <T as {qualifier}>.Item {{ v }}
"
        );
        let output = check_source(&format!(
            "{declarations}fn test() -> {result} {{ take(Reading {{}}, {valid}) }}"
        ));
        assert!(output.errors.is_empty(), "{qualifier}: {:?}", output.errors);

        let output = check_source(&format!(
            "{declarations}fn test() {{ take(Reading {{}}, {invalid}); }}"
        ));
        assert_eq!(output.errors.len(), 1, "{qualifier}: {:?}", output.errors);
        assert!(matches!(
            output.errors[0].kind,
            TypeErrorKind::Mismatch { .. }
        ));
        assert!(
            output.errors[0].message.contains(mismatch),
            "{qualifier}: {:?}",
            output.errors
        );
    }
}

#[test]
fn trait_method_self_projection_uses_each_impls_trait_arguments() {
    let source = r#"trait Tagged<Tag> { type Item; fn get(self) -> Self.Item; }
type Reading {}
impl Tagged<i64> for Reading { type Item = bool; fn get(self) -> bool { true } }
impl Tagged<string> for Reading { type Item = string; fn get(self) -> string { "ok" } }
"#;
    let output = check_source(source);
    assert!(output.errors.is_empty(), "{:?}", output.errors);

    for (valid, invalid, expected, actual) in [
        ("bool { true }", r#"string { "wrong" }"#, "bool", "string"),
        (r#"string { "ok" }"#, "bool { true }", "string", "bool"),
    ] {
        let output = check_source(&source.replace(valid, invalid));
        assert_eq!(output.errors.len(), 1, "{:?}", output.errors);
        assert!(matches!(
            output.errors[0].kind,
            TypeErrorKind::TraitImplSignatureMismatch { .. }
        ));
        assert!(
            output.errors[0].message.contains(&format!(
                "returns `{actual}` but trait `Tagged` requires `{expected}`"
            )),
            "{:?}",
            output.errors
        );
    }
}

#[test]
fn generic_calls_substitute_args_of_an_inherited_trait_application() {
    let source = r"trait Tagged<Tag> { type Item; }
trait Child<Tag>: Tagged<Tag> {}
type Reading {}
impl Tagged<string> for Reading { type Item = string; }
impl Tagged<i64> for Reading { type Item = bool; }
impl Child<i64> for Reading {}
fn take<Tag, T: Child<Tag>>(tag: Tag, r: T, v: T.Item) -> T.Item { v }
fn forward<Tag, T: Child<Tag>>(tag: Tag, r: T, v: T.Item) -> T.Item { take(tag, r, v) }
fn test(tag: i64) -> bool { forward(tag, Reading {}, true) }
";
    let output = check_source(source);
    assert!(output.errors.is_empty(), "{:?}", output.errors);
    let call = "forward(tag, Reading {}, true)";
    let start = source.find(call).unwrap();
    let key = SpanKey::in_module(&(start..start + call.len()), 0);
    let type_args = &output.call_type_args[&key];
    assert_eq!(type_args.len(), 3, "{type_args:?}");
    assert_eq!(type_args[2], Ty::Bool);
}

#[test]
fn generic_forwarder_keeps_distinct_applications_of_the_same_trait() {
    let source = r"trait Tagged<Tag> { type Item; }
type Reading {}
impl Tagged<string> for Reading { type Item = string; }
impl Tagged<i64> for Reading { type Item = bool; }
fn int_slot<T: Tagged<i64>>(r: T) { let _slot: Option<T.Item> = .None; }
fn str_slot<T: Tagged<string>>(r: T) { let _slot: Option<T.Item> = .None; }
fn forward<T: Tagged<i64> + Tagged<string>>(r: T) {
    int_slot(r);
    str_slot(r);
}
fn test() { forward(Reading {}); }
";
    let output = check_source(source);
    assert!(output.errors.is_empty(), "{:?}", output.errors);
    let call_type_args = |call: &str| {
        let start = source.find(call).unwrap();
        let key = SpanKey::in_module(&(start..start + call.len()), 0);
        &output.call_type_args[&key]
    };
    let int_slot = &call_type_args("int_slot(r)")[1];
    let str_slot = &call_type_args("str_slot(r)")[1];
    assert_ne!(int_slot, str_slot);
    let forward = call_type_args("forward(Reading {})");
    assert_eq!(forward.len(), 3, "{forward:?}");
    assert!(forward.contains(&Ty::Bool) && forward.contains(&Ty::String));
}

#[test]
fn dyn_coercion_projects_the_selected_trait_application() {
    let source = r"trait Tagged<Tag> { type Item; }
type Reading {}
impl Tagged<string> for Reading { type Item = string; }
impl Tagged<i64> for Reading { type Item = bool; }
fn erase(reading: Reading) -> dyn Tagged<i64, Item = bool> { reading }";
    let output = check_source(source);
    assert!(output.errors.is_empty(), "{:?}", output.errors);
    assert_eq!(output.dyn_trait_coercions.len(), 1);

    let output = check_source(&source.replace("Item = bool>", "Item = string>"));
    assert!(!output.errors.is_empty());
    assert!(output.dyn_trait_coercions.is_empty());
}

#[test]
fn named_method_lookup_substitutes_type_params_for_fn_sig_fallback() {
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let __id = checker.test_declaration("Wrapper");
    checker.type_defs.insert(
        __id,
        make_test_type_def(
            "Wrapper",
            vec![crate::ParamHead::for_test("T")],
            HashMap::new(),
        ),
    );
    checker.test_method_sig(
        __id,
        "value",
        FnSig {
            param_names: vec!["next".to_string()],
            params: vec![crate::CallableParameter::borrowed(Ty::param(
                crate::ParamHead::for_test("T"),
            ))],
            return_type: Ty::param(crate::ParamHead::for_test("T")),
            ..FnSig::default()
        },
    );

    let sig = checker
        .lookup_named_method_sig(
            Ty::named_in(&checker.defs, "Wrapper", Vec::new())
                .head()
                .unwrap(),
            &[Ty::String],
            "value",
        )
        .expect("fn_sigs fallback should resolve");
    assert_eq!(
        sig.params,
        vec![crate::CallableParameter::borrowed(Ty::String)]
    );
    assert_eq!(sig.return_type, Ty::String);
}

#[test]
fn module_qualified_named_type_method_rejects_leaf_method_retry() {
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let __id = checker.test_declaration("Thing");
    checker
        .type_defs
        .insert(__id, make_test_type_def("Thing", vec![], HashMap::new()));
    checker.test_fn_sig(
        "Thing::label",
        FnSig {
            return_type: Ty::String,
            ..FnSig::default()
        },
    );
    checker.env.define(
        Ident::new("thing"),
        checker.test_named("widgets.Thing", vec![]),
        false,
    );

    let receiver = (Expr::Ident(Ident::new("thing")), 0..5);
    let ty = checker.check_method_call(&receiver, "label", None, &[], &(0..13));

    assert_eq!(ty, Ty::Error);
    assert!(
        !checker.errors.is_empty(),
        "a missing canonical widgets.Thing::label declaration must fail closed"
    );
    assert!(
        !checker
            .method_call_rewrites
            .values()
            .any(|rewrite| matches!(
                rewrite,
                MethodCallRewrite::RewriteToFunction { c_symbol, .. } if c_symbol == "Thing::label"
            )),
        "the bare Thing::label key must not become a fallback authority"
    );
    assert!(
        !checker
            .method_call_rewrites
            .values()
            .any(|rewrite| matches!(
                rewrite,
                MethodCallRewrite::RewriteToFunction { c_symbol, .. } if c_symbol == "widgets.Thing::label"
            )),
        "no synthetic qualified linker label may conceal the missing declaration"
    );
    assert!(
        checker
            .errors
            .iter()
            .any(|error| error.message.contains("label")),
        "expected method-resolution diagnostic, got: {:?}",
        checker.errors
    );
}

#[test]
fn generic_named_method_calls_record_impl_and_method_type_args() {
    let source = r#"type Wrapper<T> {
    value: T;
}

impl<T> Wrapper<T> {
    fn map<U>(self, mapper: fn(T) -> U) -> U {
        mapper(self.value)
    }
}

fn to_len(value: string) -> i64 {
    value.len()
}

fn main() {
    let wrapper = Wrapper { value: "hew" };
    let len = wrapper.map(to_len);
}
"#;

    let result = hew_parser::parse(source);
    assert!(
        result.errors.is_empty(),
        "parse errors: {:?}",
        result.errors
    );

    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let output = checker.check_program(&result.program);
    assert!(
        output.errors.is_empty(),
        "generic method call should type-check cleanly: {:?}",
        output.errors
    );
    let call = "wrapper.map(to_len)";
    let start = source.find(call).unwrap();
    let key = SpanKey::in_module(&(start..start + call.len()), 0);
    assert_eq!(
        output.call_type_args.get(&key).map(Vec::as_slice),
        Some([Ty::String, Ty::I64].as_slice()),
        "the selected call records impl arguments followed by method arguments"
    );
}

#[test]
fn impl_dispatch_preserves_inline_method_bounds() {
    let source = r"
        trait Show {
            fn show(self);
        }

        type Wrapper {}

        impl Wrapper {
            fn map<U: Show>(self, value: U) -> U {
                value
            }
        }
    ";

    let result = hew_parser::parse(source);
    assert!(
        result.errors.is_empty(),
        "parse errors: {:?}",
        result.errors
    );

    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let output = checker.check_program(&result.program);
    assert!(
        output.errors.is_empty(),
        "inline-bounded impl method should register without checker errors: {:?}",
        output.errors
    );

    let receiver = Ty::named_head(output.visible_type_head("Wrapper").unwrap(), vec![]);
    let sig = output
        .dispatched_method_sig(&receiver, Symbol::intern("map"))
        .expect("dispatch must select the impl method");
    let u = sig
        .type_params
        .iter()
        .find(|parameter| parameter.spelling.as_str() == "U")
        .expect("map declares U");
    assert_eq!(sig.bounds.of(u.id).count(), 1);
}

// -------------------------------------------------------------------------
// Structural-hardening tests (qualified names + super-trait walk)
// -------------------------------------------------------------------------

#[test]
fn structural_hardening_uses_fn_sigs_named_method_fallback() {
    let (mut checker, trait_id) = make_checker_with_trait("Greet", &["hello"], false, false);
    let __id = checker.test_declaration("Speaker");
    checker
        .type_defs
        .insert(__id, make_test_type_def("Speaker", vec![], HashMap::new()));
    checker.test_method_sig(__id, "hello", FnSig::default());

    let speaker = checker.test_named("Speaker", vec![]);
    assert!(
        checker.type_structurally_satisfies(&speaker, trait_id),
        "structural check should reuse named-method fn_sigs fallback"
    );
}

#[test]
fn structural_hardening_prefers_builtin_method_surface_for_imported_handle() {
    let (mut checker, trait_id) = make_checker_with_trait("Closer", &["close"], false, false);

    let mut methods = HashMap::new();
    methods.insert(
        "close".to_string(),
        FnSig {
            return_type: Ty::I32,
            ..FnSig::default()
        },
    );
    let __id = checker.test_declaration("Sink");
    checker
        .type_defs
        .insert(__id, make_test_type_def("Sink", vec![], methods));
    checker.test_fn_sig(
        "Sink::close",
        FnSig {
            return_type: Ty::I32,
            ..FnSig::default()
        },
    );

    let sink = Ty::named_head(crate::TypeHead::Builtin(crate::BuiltinType::Sink), vec![]);
    assert!(
        checker.type_structurally_satisfies(&sink, trait_id),
        "structural check should prefer builtin Sink::close over imported stubs"
    );
}

#[test]
fn structural_hardening_super_trait_methods_required() {
    // If trait B extends A, a type must provide A's required methods to
    // structurally satisfy B.  Before the fix, only B's own methods were
    // checked and A's were silently skipped.
    let source = r"
        trait Printable {
            fn print(self);
        }

        trait PrettyPrintable: Printable {
            fn pretty_print(self);
        }

        type Doc {}

        impl Doc {
            fn pretty_print(self) {}
            // `print` (from super-trait Printable) is intentionally missing
        }

        fn use_pp<T: PrettyPrintable>(t: T) {}

        fn main() {
            let d = Doc {};
            use_pp(d);
        }
    ";

    let result = hew_parser::parse(source);
    assert!(
        result.errors.is_empty(),
        "parse errors: {:?}",
        result.errors
    );
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let output = checker.check_program(&result.program);
    assert!(
        output
            .errors
            .iter()
            .any(|e| matches!(e.kind, TypeErrorKind::BoundsNotSatisfied)),
        "missing super-trait method must fail structural check; got: {:?}",
        output.errors
    );
}

#[test]
fn structural_hardening_super_trait_methods_all_present_succeeds() {
    // When ALL required methods across the super-trait chain are present the
    // structural check must succeed without an explicit impl.
    let source = r"
        trait Printable {
            fn print(self);
        }

        trait PrettyPrintable: Printable {
            fn pretty_print(self);
        }

        type Doc {}

        impl Doc {
            fn print(self) {}
            fn pretty_print(self) {}
        }

        fn use_pp<T: PrettyPrintable>(t: T) {}

        fn main() {
            let d = Doc {};
            use_pp(d);
        }
    ";

    let result = hew_parser::parse(source);
    assert!(
        result.errors.is_empty(),
        "parse errors: {:?}",
        result.errors
    );
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let output = checker.check_program(&result.program);
    assert!(
        output.errors.is_empty(),
        "all super-trait methods present must pass structural check: {:?}",
        output.errors
    );
}

#[test]
fn structural_hardening_child_default_overrides_super_required_method() {
    // If a child trait provides a default implementation for a super-trait
    // method, that inherited requirement is satisfied by the trait itself and
    // must not be re-required structurally from the concrete type.
    let source = r"
        trait Printable {
            fn print(self);
        }

        trait PrettyPrintable: Printable {
            fn print(self) {}
            fn pretty_print(self);
        }

        type Doc {}

        impl Doc {
            fn pretty_print(self) {}
        }

        fn use_pp<T: PrettyPrintable>(t: T) {}

        fn main() {
            let d = Doc {};
            use_pp(d);
        }
    ";

    let result = hew_parser::parse(source);
    assert!(
        result.errors.is_empty(),
        "parse errors: {:?}",
        result.errors
    );
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let output = checker.check_program(&result.program);
    assert!(
        output.errors.is_empty(),
        "child default override should satisfy inherited structural requirement: {:?}",
        output.errors
    );
}

#[test]
fn structural_hardening_diamond_sibling_shadowing_merges_across_supers() {
    // In a diamond, sibling default branches must cover inherited methods
    // collectively so only the root trait's still-required methods remain.
    let source = r"
        trait A {
            fn a(self);
            fn b(self);
        }

        trait B: A {
            fn a(self) {}
        }

        trait C: A {
            fn b(self) {}
        }

        trait D: B + C {
            fn d(self);
        }

        type Doc {}

        impl Doc {
            fn d(self) {}
        }

        fn use_d<T: D>(t: T) {}

        fn main() {
            let d = Doc {};
            use_d(d);
        }
    ";

    let result = hew_parser::parse(source);
    assert!(
        result.errors.is_empty(),
        "parse errors: {:?}",
        result.errors
    );
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let output = checker.check_program(&result.program);
    assert!(
        output.errors.is_empty(),
        "diamond sibling shadowing should merge across supers: {:?}",
        output.errors
    );
}

#[test]
fn structural_hardening_super_trait_e1_guard_propagates() {
    // If a super-trait has an associated type, the E1 guard must veto the
    // entire structural check — even if the immediate trait has no assoc types.
    use hew_parser::ast::{Param, Path, TraitDecl, TraitItem, TraitMethod, TypeExpr};
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));

    // Build super-trait with an associated type.
    let assoc_super = TraitDecl {
        visibility: hew_parser::ast::Visibility::Private,
        name: Ident::new("AssocSuper"),
        type_params: None,
        super_traits: None,
        items: vec![
            TraitItem::AssociatedType {
                name: Ident::new("Output"),
                default: None,
                bounds: vec![],
                span: 0..0,
            },
            TraitItem::Method(TraitMethod {
                attributes: vec![],
                consumes_self: false,
                suspends: false,
                name: Ident::new("do_it"),
                type_params: None,
                params: vec![Param {
                    default: None,
                    default_provider: None,
                    name: Ident::new("val"),
                    name_span: 0..0,
                    ty: (
                        TypeExpr::Named {
                            path: Path::single(Ident::new("Self"), 0..0),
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
            }),
        ],
        doc_comment: None,
        lang_item: None,
    };
    let info_super = checker.trait_info_from_decl(&assoc_super, None, 0);
    let super_id = checker.test_trait_def("AssocSuper", info_super);

    // Child trait with no assoc types of its own.
    let child = TraitDecl {
        visibility: hew_parser::ast::Visibility::Private,
        name: Ident::new("ChildTrait"),
        type_params: None,
        super_traits: Some(vec![hew_parser::ast::TraitBound {
            path: Path::single(Ident::new("AssocSuper"), 0..0),
            type_args: None,
            assoc_type_bindings: vec![],
        }]),
        items: vec![TraitItem::Method(TraitMethod {
            attributes: vec![],
            consumes_self: false,
            suspends: false,
            name: Ident::new("run"),
            type_params: None,
            params: vec![Param {
                default: None,
                default_provider: None,
                name: Ident::new("val"),
                name_span: 0..0,
                ty: (
                    TypeExpr::Named {
                        path: Path::single(Ident::new("Self"), 0..0),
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
        })],
        doc_comment: None,
        lang_item: None,
    };
    let info_child = checker.trait_info_from_decl(&child, None, 0);
    let child_id = checker.test_trait_def("ChildTrait", info_child);
    checker
        .trait_super
        .insert(child_id, vec![TraitRef::bare(super_id)]);

    let any = checker.test_named("AnyType", vec![]);
    assert!(
        !checker.type_structurally_satisfies(&any, child_id),
        "E1 guard in super-trait must veto structural check for child trait"
    );
}

#[test]
fn structural_hardening_super_trait_generic_method_guard_propagates() {
    // If a super-trait has a generic method, the E1 guard must veto the whole
    // structural check for the child trait too.
    use hew_parser::ast::{Param, Path, TraitDecl, TraitItem, TraitMethod, TypeExpr, TypeParam};
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));

    let generic_super = TraitDecl {
        visibility: hew_parser::ast::Visibility::Private,
        name: Ident::new("GenericSuper"),
        type_params: None,
        super_traits: None,
        items: vec![TraitItem::Method(TraitMethod {
            attributes: vec![],
            consumes_self: false,
            suspends: false,
            name: Ident::new("map"),
            type_params: Some(vec![TypeParam {
                name: Ident::new("U"),
                span: 0..0,
                bounds: vec![],
            }]),
            params: vec![Param {
                default: None,
                default_provider: None,
                name: Ident::new("val"),
                name_span: 0..0,
                ty: (
                    TypeExpr::Named {
                        path: Path::single(Ident::new("Self"), 0..0),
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
        })],
        doc_comment: None,
        lang_item: None,
    };
    let info_super = checker.trait_info_from_decl(&generic_super, None, 0);
    let super_id = checker.test_trait_def("GenericSuper", info_super);

    let child = TraitDecl {
        visibility: hew_parser::ast::Visibility::Private,
        name: Ident::new("ChildTrait"),
        type_params: None,
        super_traits: Some(vec![hew_parser::ast::TraitBound {
            path: Path::single(Ident::new("GenericSuper"), 0..0),
            type_args: None,
            assoc_type_bindings: vec![],
        }]),
        items: vec![TraitItem::Method(TraitMethod {
            attributes: vec![],
            consumes_self: false,
            suspends: false,
            name: Ident::new("run"),
            type_params: None,
            params: vec![Param {
                default: None,
                default_provider: None,
                name: Ident::new("val"),
                name_span: 0..0,
                ty: (
                    TypeExpr::Named {
                        path: Path::single(Ident::new("Self"), 0..0),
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
        })],
        doc_comment: None,
        lang_item: None,
    };
    let info_child = checker.trait_info_from_decl(&child, None, 0);
    let child_id = checker.test_trait_def("ChildTrait", info_child);
    checker
        .trait_super
        .insert(child_id, vec![TraitRef::bare(super_id)]);

    let any = checker.test_named("AnyType", vec![]);
    assert!(
        !checker.type_structurally_satisfies(&any, child_id),
        "generic-method guard in super-trait must veto structural check for child trait"
    );
}

#[test]
fn cyclic_trait_hierarchy_bound_check_surfaces_diagnostic() {
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let empty = || TraitInfo {
        source_module: None,
        file_index: 0,
        methods: Vec::new(),
        associated_types: Vec::new(),
        type_params: Vec::new(),
    };
    let trait_a = checker.test_trait_def("TraitA", empty());
    let trait_b = checker.test_trait_def("TraitB", empty());
    let missing = checker.test_trait_def("MissingTrait", empty());
    checker
        .trait_super
        .insert(trait_a, vec![TraitRef::bare(trait_b)]);
    checker
        .trait_super
        .insert(trait_b, vec![TraitRef::bare(trait_a)]);
    let thing = checker.test_named("Thing", vec![]);
    checker.record_trait_impl(
        &thing,
        &crate::check::TraitRef::bare(trait_a),
        Vec::new(),
        crate::check::ParamBounds::default(),
    );

    let param = crate::ParamHead::for_test("T");
    let mut bounds = crate::check::ParamBounds::default();
    bounds.push(param.id, crate::check::TraitRef::bare(missing));
    let sig = FnSig {
        type_params: vec![param],
        bounds,
        ..Default::default()
    };

    checker.enforce_type_param_bounds(&sig, &[thing], &(0..0));

    assert!(
        checker
            .errors
            .iter()
            .any(|error| error.kind == TypeErrorKind::BoundsNotSatisfied
                && error.message.contains("MissingTrait")),
        "expected cyclic trait hierarchy bound check to fail with a diagnostic; got {:?}",
        checker.errors
    );
}

// ── Generator formally implements Iterator (#2352) ───────────────────────────
//
// `Generator<Y, R>` satisfies the `Iterator` trait bound through the real
// `impl Iterator for Generator<Y, R>` block in `std/builtins.hew`, not a checker-level special
// case. These regressions pin both halves of the bug found during grounding:
// `type_satisfies_trait_bound` must return true for a real reason (an
// `impl_type_params_map` entry is required for `builtin_generic_type_params`
// to find), AND the `Item` associated-type projection must resolve to the
// receiver's concrete yield type — not the literal impl type-param name ("Y")
// — which is only true once `builtin_generic_type_params` knows Generator's
// param names. A function requiring `I: Iterator<Item = i64>` type-checks
// against a `Generator<i64, ()>` argument only when
// both halves hold.

#[test]
fn vec_iter_satisfies_iterator_bound_through_its_explicit_impl() {
    let source = r"
        fn takes_i64_iterator<I>(it: I) -> i64 where I: Iterator<Item = i64> {
            0
        }

        fn main() {
            let values: Vec<i64> = Vec.new();
            takes_i64_iterator(values.into_iter());
        }
    ";
    let result = hew_parser::parse(source);
    assert!(
        result.errors.is_empty(),
        "parse errors: {:?}",
        result.errors
    );
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let output = checker.check_program(&result.program);
    assert!(
        output.errors.is_empty(),
        "VecIter<i64> must reach ordinary explicit-impl lookup for Iterator; got {:?}",
        output.errors
    );
}

#[test]
fn identity_builtins_reach_explicit_display_impl_lookup() {
    let source = r#"
        impl Display for NodeId {
            fn fmt(self) -> string { "node" }
        }

        impl Display for Location {
            fn fmt(self) -> string { "location" }
        }

        fn accepts_display<T>(value: T) where T: Display {}

        fn check(node: NodeId, location: Location) {
            accepts_display(node);
            accepts_display(location);
        }
    "#;
    let result = hew_parser::parse(source);
    assert!(
        result.errors.is_empty(),
        "parse errors: {:?}",
        result.errors
    );
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let output = checker.check_program(&result.program);
    assert!(
        output.errors.is_empty(),
        "non-marker Display bounds on builtin identity carriers must reach explicit impl lookup; got {:?}",
        output.errors
    );
}

#[test]
fn generator_satisfies_iterator_bound_with_item_resolved_to_concrete_yield_type() {
    let source = concat!(
        "gen fn counter(n: i64) -> i64 {\n",
        "    var i: i64 = 0;\n",
        "    while i < n {\n",
        "        yield i;\n",
        "        i = i + 1;\n",
        "    }\n",
        "}\n",
        "fn takes_i64_iterator<I>(it: I) -> i64 where I: Iterator<Item = i64> {\n",
        "    0\n",
        "}\n",
        "fn main() {\n",
        "    takes_i64_iterator(counter(3));\n",
        "}\n"
    );
    let result = hew_parser::parse(source);
    assert!(
        result.errors.is_empty(),
        "parse errors: {:?}",
        result.errors
    );
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let output = checker.check_program(&result.program);
    assert!(
        output.errors.is_empty(),
        "Generator<i64, ()> should satisfy `Iterator<Item = i64>` through the \
         real impl with a correctly-substituted associated type; got {:?}",
        output.errors
    );
}

#[test]
fn generator_iterator_item_mismatch_is_rejected() {
    // The converse of the test above: if `Item` resolution silently fell back
    // to an unsubstituted or wrong type, a mismatched bound would incorrectly
    // pass. Requiring `Item = string` against a `Generator<i64, ()>` must fail.
    let source = concat!(
        "gen fn counter(n: i64) -> i64 {\n",
        "    var i: i64 = 0;\n",
        "    while i < n {\n",
        "        yield i;\n",
        "        i = i + 1;\n",
        "    }\n",
        "}\n",
        "fn takes_string_iterator<I>(it: I) -> i64 where I: Iterator<Item = string> {\n",
        "    0\n",
        "}\n",
        "fn main() {\n",
        "    takes_string_iterator(counter(3));\n",
        "}\n"
    );
    let result = hew_parser::parse(source);
    assert!(
        result.errors.is_empty(),
        "parse errors: {:?}",
        result.errors
    );
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let output = checker.check_program(&result.program);
    assert!(
        !output.errors.is_empty(),
        "Generator<i64, ()> must not satisfy `Iterator<Item = string>`"
    );
}

// ── Top-level type-alias marker-derivation coverage ────────────────────────
//
// `TraitRegistry` has no alias table of its own: structural marker derivation
// (Send/Copy/Frozen/Sync/Eq/Hash/Clone) walks a named type's registered
// member-type list, and until this fix that list carried an alias field's
// unexpanded `Ty::Named { Label }` presentation, which the registry treated
// as an unknown nominal and derived conservatively false for every marker
// (`cannot send AppConfig to actor: type is not Send` even when the aliased
// field was `string`). Registration now expands aliases into the
// registry-facing member list (`expand_for_marker_registration`) while
// `type_def.fields` keeps the unexpanded alias for identity-preserving sites
// (field access, impl-on-alias). One test proves both directions for every
// marker that derives structurally from field types: an alias-of-`i64` field
// must derive every marker true (matching an unaliased `i64` field), and an
// alias-of-`Rc<i64>` field must derive every marker false except
// `Clone`/`Drop` (matching an unaliased `Rc<i64>` field) — `Rc` is the one
// builtin whose marker set is `Clone | Drop` only (see `implements_marker_guarded`),
// so it exercises the false branch of every other marker in one repro.
#[test]
fn record_field_marker_derivation_expands_top_level_alias() {
    let source = r"type GoodAlias = i64;

type BadAlias = Rc<i64>;

type Good {
    v: GoodAlias;
}

type Bad {
    v: BadAlias;
}

fn main() {}
";
    let parsed = hew_parser::parse(source);
    assert!(
        parsed.errors.is_empty(),
        "parse errors: {:?}",
        parsed.errors
    );
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let output = checker.check_program(&parsed.program);
    assert!(
        output.errors.is_empty(),
        "typecheck errors: {:?}",
        output.errors
    );

    let good = Ty::named_in(&checker.defs, "Good", vec![]);
    let bad = Ty::named_in(&checker.defs, "Bad", vec![]);

    for marker in [
        crate::traits::MarkerTrait::Send,
        crate::traits::MarkerTrait::Copy,
        crate::traits::MarkerTrait::Frozen,
        crate::traits::MarkerTrait::Sync,
        crate::traits::MarkerTrait::Eq,
        crate::traits::MarkerTrait::Hash,
        crate::traits::MarkerTrait::Clone,
    ] {
        assert!(
            checker.registry.implements_marker(&good, marker),
            "`Good {{ v: GoodAlias }}` (GoodAlias = i64) must derive {marker:?} — \
             alias expansion must reach the marker registry"
        );
    }
    // `Rc<i64>` derives ONLY Clone/Drop; every other marker must stay false
    // through the SAME alias-expansion path — proves the fix does not launder
    // a genuinely non-Send/non-Copy/... aliased field into a false accept.
    for marker in [
        crate::traits::MarkerTrait::Send,
        crate::traits::MarkerTrait::Copy,
        crate::traits::MarkerTrait::Frozen,
        crate::traits::MarkerTrait::Sync,
        crate::traits::MarkerTrait::Eq,
        crate::traits::MarkerTrait::Hash,
    ] {
        assert!(
            !checker.registry.implements_marker(&bad, marker),
            "`Bad {{ v: BadAlias }}` (BadAlias = Rc<i64>) must NOT derive {marker:?} \
             — alias expansion must not paper over a genuinely non-{marker:?} field"
        );
    }
    assert!(
        checker
            .registry
            .implements_marker(&bad, crate::traits::MarkerTrait::Clone),
        "`Bad {{ v: BadAlias }}` must still derive Clone — Rc supports Clone/Drop"
    );
}

// ── D429: an impl block naming a trait that does not exist ────────────────────

#[test]
fn impl_of_undeclared_trait_is_rejected() {
    let parsed = hew_parser::parse(
        r"type Point {
    x: i64;
}

impl Nonexistent for Point {
    fn shift(self) -> i64 {
        self.x
    }
}

fn main() {
    let p = Point { x: 1 };
    let _ = p.shift();
}
",
    );
    assert!(
        parsed.errors.is_empty(),
        "fixture parse: {:?}",
        parsed.errors
    );
    let mut checker = Checker::new(test_registry());
    let output = checker.check_program(&parsed.program);
    assert!(
        output.errors.iter().any(|error| matches!(
            &error.kind,
            TypeErrorKind::UnknownTraitInImpl { trait_name, type_name }
                if trait_name == "Nonexistent" && type_name == "Point"
        )),
        "an impl of an undeclared trait must be rejected: {:?}",
        output.errors
    );
}

#[test]
fn impl_of_marker_trait_without_declared_methods_is_accepted() {
    // Negative control for the check above: marker traits (`Eq`, `Hash`, ...)
    // declare no method set, so their absence from `trait_defs` must not be
    // read as an undeclared trait.
    let parsed = hew_parser::parse(
        r"type Key {
    id: i64;
}

impl Eq for Key {
    fn eq(self, right: Key) -> bool {
        self.id == right.id
    }
}

fn main() {
    let a = Key { id: 1 };
    let b = Key { id: 1 };
    let _ = a.eq(b);
}
",
    );
    assert!(
        parsed.errors.is_empty(),
        "fixture parse: {:?}",
        parsed.errors
    );
    let mut checker = Checker::new(test_registry());
    let output = checker.check_program(&parsed.program);
    assert!(
        !output
            .errors
            .iter()
            .any(|error| matches!(&error.kind, TypeErrorKind::UnknownTraitInImpl { .. })),
        "`impl Eq` must not be reported as an undeclared trait: {:?}",
        output.errors
    );
}

/// Build a two-module graph: `pkg.thing` declares `Thing` and `make`, and the
/// root implements a LOCAL trait for that imported type through the module
/// binding (`impl Tagged for thing.Thing`).
fn foreign_impl_program(root_source: &str) -> TypeCheckOutput {
    let thing_path: std::path::PathBuf = "pkgs/thing.hew".into();
    let mut thing = hew_parser::parse(
        r"pub type Thing {
    v: i64;
}

pub fn make() -> Thing {
    Thing { v: 7 }
}
",
    );
    let mut root = hew_parser::parse(root_source);
    for parsed in [&thing, &root] {
        assert!(
            parsed.errors.is_empty(),
            "fixture parse: {:?}",
            parsed.errors
        );
    }

    let thing_item_count = thing.program.items.len();
    let root_import = root
        .program
        .items
        .iter_mut()
        .find_map(|(item, _)| match item {
            Item::Import(import) => Some(import),
            _ => None,
        })
        .expect("root import");
    root_import.resolved_items = Some(thing.program.items.clone().into());
    root_import.resolved_item_source_paths =
        std::iter::repeat_n(thing_path.clone(), thing_item_count).collect();
    root_import.resolved_source_paths = vec![thing_path.clone()];

    let root_id = ModulePath::root();
    let thing_id = ModulePath::new(["pkg", "thing"]);
    let mut graph = ModuleGraph::new(root_id.clone());
    graph
        .add_module(Module {
            id: thing_id.clone(),
            items: std::mem::take(&mut thing.program.items),
            imports: vec![],
            source_paths: vec![thing_path.clone()],
            doc: None,
        })
        .expect("thing module");
    graph
        .add_module(Module {
            id: root_id.clone(),
            items: vec![],
            imports: vec![],
            source_paths: vec!["main.hew".into()],
            doc: None,
        })
        .expect("root module");
    graph.item_sources.insert(
        "pkg.thing".to_string(),
        std::iter::repeat_n(thing_path, thing_item_count).collect(),
    );
    graph.topo_order = vec![thing_id, root_id];

    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    checker.check_program(&Program {
        expansions: hew_parser::macro_syntax::ExpansionMap::default(),
        items: root.program.items,
        module_graph: Some(graph),
        module_doc: None,
    })
}

#[test]
fn local_trait_implemented_for_an_imported_type_dispatches() {
    let output = foreign_impl_program(
        r#"
        import pkg.thing;

        trait Tagged {
            fn tag(self) -> string;
        }

        impl Tagged for thing.Thing {
            fn tag(self) -> string { "thing" }
        }

        fn main() {
            let value = thing.make();
            println(value.tag());
        }
        "#,
    );
    assert!(
        output.errors.is_empty(),
        "a local trait implemented for an imported type must dispatch: {:#?}",
        output.errors
    );
    assert!(
        output.sigs().contains("pkg.thing.Thing::tag"),
        "the impl method must register under the target's identity: {:?}",
        output
            .sigs()
            .entries()
            .map(|(key, _)| key)
            .filter(|key| key.ends_with("::tag"))
            .collect::<Vec<_>>()
    );
    // Declaration IDs register under the target's canonical identity (`pkg.thing.Thing::tag`),
    // never under the caller's surface module spelling (`thing.Thing::tag`).
    assert!(
        output
            .impl_method_declaration_ids
            .contains_key("pkg.thing.Thing::tag"),
        "the canonical identity must select a declaration: {:?}",
        output.impl_method_declaration_ids
    );
    assert_eq!(
        output.impl_method_declaration_ids.get("thing.Thing::tag"),
        None,
        "surface alias key must not be registered: {:?}",
        output.impl_method_declaration_ids
    );
}

#[test]
fn imported_type_without_the_implemented_method_still_fails() {
    let output = foreign_impl_program(
        r#"
        import pkg.thing;

        trait Tagged {
            fn tag(self) -> string;
        }

        impl Tagged for thing.Thing {
            fn tag(self) -> string { "thing" }
        }

        fn main() {
            let value = thing.make();
            println(value.missing());
        }
        "#,
    );
    let error = output
        .errors
        .iter()
        .find(|error| error.kind == TypeErrorKind::UndefinedMethod)
        .expect("a method the impl does not provide must still fail");
    assert!(
        error.message.contains("missing"),
        "diagnostic names the missing method: {}",
        error.message
    );
}

/// R6: a trait object renders when `Display` is in its bounds' supertrait
/// closure (`dyn Error` through `Error: Display`).
#[test]
fn dyn_error_is_display_through_its_supertrait_closure() {
    let output = check_source(
        r#"
type Boom { code: i64; }
impl Display for Boom { fn fmt(self) -> string { f"boom {self.code}" } }
impl Error for Boom {}
fn show(e: dyn Error) -> string { f"got {e}" }
fn shout(e: dyn Error) { println(e); }
"#,
    );
    assert!(output.errors.is_empty(), "{:?}", output.errors);
}

/// Control: a trait object whose closure lacks `Display` does not render.
#[test]
fn dyn_without_display_in_its_closure_is_not_display() {
    let output = check_source(
        r#"
trait Tick { fn tick(self) -> i64; }
fn show(t: dyn Tick) -> string { f"{t}" }
fn shout(t: dyn Tick) { println(t); }
"#,
    );
    let messages: Vec<_> = output.errors.iter().map(|e| e.message.as_str()).collect();
    assert_eq!(messages.len(), 2, "{messages:?}");
    assert!(
        messages.iter().all(|m| m.contains("does not implement")),
        "{messages:?}"
    );
}

/// R11: a trait object in a `receive fn` signature cannot cross the actor
/// boundary; the hint points at a declared failure enum.
#[test]
fn receive_fn_refuses_a_trait_object_in_its_signature() {
    let output = check_source(
        r#"
type Boom { code: i64; }
impl Display for Boom { fn fmt(self) -> string { f"boom {self.code}" } }
impl Error for Boom {}
actor Store {
    receive fn put(n: i64) fails dyn Error {
        if n < 0 { return error Boom { code: n }; }
    }
    receive fn take(e: dyn Error) {}
}
"#,
    );
    let refusals: Vec<_> = output
        .errors
        .iter()
        .filter(|e| e.message.starts_with("E_DYN_NOT_SEND"))
        .collect();
    assert_eq!(refusals.len(), 2, "{:?}", output.errors);
    assert!(refusals
        .iter()
        .all(|e| e.suggestions.iter().any(|s| s.contains("declare an enum"))));
}

/// Control: a declared failure enum crosses the boundary.
#[test]
fn receive_fn_admits_a_declared_failure_enum() {
    let output = check_source(
        r#"
enum StoreError { Full; Closed; }
impl Display for StoreError { fn fmt(self) -> string { "store" } }
impl Error for StoreError {}
actor Store {
    receive fn put(n: i64) fails StoreError {
        if n < 0 { return error StoreError.Full; }
    }
}
"#,
    );
    assert!(output.errors.is_empty(), "{:?}", output.errors);
}
