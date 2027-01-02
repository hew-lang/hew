#[allow(
    clippy::wildcard_imports,
    reason = "submodules mirror the legacy check namespace during the split"
)]
pub(super) use super::*;

pub(super) fn check_source_with_stdlib(source: &str) -> TypeCheckOutput {
    let parse_result = hew_parser::parse(source);
    assert!(
        parse_result.errors.is_empty(),
        "stdlib-backed source should parse cleanly, got: {:#?}",
        parse_result.errors
    );
    let mut checker = Checker::new(test_registry());
    checker.check_program(&parse_result.program)
}

#[test]
fn pipe_send_only_consumes_elements_without_an_available_copy() {
    let source = include_str!(
        "../../../../../tests/core-acceptance/cases/stream-send-consumes-on-failure.hew"
    );
    let output = check_source_with_stdlib(source);
    assert_eq!(output.errors.len(), 2, "{:#?}", output.errors);
    for (error, retry) in output
        .errors
        .iter()
        .zip(["output.try_send(item)", "output.send(item);"])
    {
        assert_eq!(error.kind, TypeErrorKind::UseAfterMove);
        assert_eq!(
            error.span.start,
            source.find(retry).unwrap() + retry.find("item").unwrap()
        );
        assert!(error.suggestions.is_empty(), "{error:?}");
    }
    let source = "fn duplicate<T: Clone>(consume value: T, sink: Sink<T>) { let _ = sink.send(value); let _ = sink.try_send(value); } fn main() {}";
    let output = check_source_with_stdlib(source);
    assert!(output.errors.is_empty(), "{:#?}", output.errors);
}

#[test]
fn vec_index_admits_pipe_endpoints_as_interior_borrows() {
    let output = check_source_with_stdlib(include_str!(
        "../../../../../tests/core-acceptance/cases/vector-pipe-borrowed-index.hew"
    ));
    assert!(
        output.errors.is_empty(),
        "indexed pipe operations must retain their vector owners: {:#?}",
        output.errors
    );
}

#[test]
fn chained_vector_pipelines_carry_their_respective_source_snapshots() {
    let source = r#"fn main() { let items = ["tea"]; let sum = items.map(|s| s.len()).fold(0, |a, x| a + x); println(sum); }"#;
    let output = check_source_with_stdlib(source);
    assert!(output.errors.is_empty(), "{:#?}", output.errors);
    for (call, expected_op, element) in [
        ("items.map(|s| s.len())", VecHigherOrderOp::Map, "String"),
        (
            "items.map(|s| s.len()).fold(0, |a, x| a + x)",
            VecHigherOrderOp::Fold,
            "i64",
        ),
    ] {
        let start = source.find(call).unwrap();
        let key = SpanKey::in_module(&(start..start + call.len()), 0);
        let Some(MethodCallRewrite::BuiltinVecHigherOrder {
            op, source_clone, ..
        }) = output.method_call_rewrites.get(&key)
        else {
            panic!("missing pipeline for {call}")
        };
        assert_eq!(*op, expected_op);
        assert_eq!(
            source_clone.type_args,
            vec![TyPattern::Primitive(element.to_string())]
        );
    }
}

#[test]
fn value_mutation_requires_a_mutable_root_for_runtime_and_declared_methods() {
    for (value_type, initializer, operation) in [
        ("bytes", "bytes.new()", "push(7 as u8)"),
        (
            "value.Value",
            "value.object()",
            "set(\"answer\", value.null()).expect(\"set succeeds\")",
        ),
        ("Vec<i64>", "Vec.new()", "push(7)"),
        (
            "HashMap<string, i64>",
            "HashMap.new()",
            "get_or_insert_with(\"coffee\", || 1)",
        ),
        (
            "HashMap<string, i64>",
            "HashMap.new()",
            "update(\"coffee\", |value| value + 1)",
        ),
    ] {
        for (binding, mutable) in [("var", true), ("let", false)] {
            for (declaration, receiver) in [
                (
                    format!("{binding} owner: {value_type} = {initializer};"),
                    "owner",
                ),
                (
                    format!("{binding} owner = Box {{ value: {initializer} }};"),
                    "owner.value",
                ),
            ] {
                let source = format!(
                    "import std.encoding.value;\n\
                     type Box {{ value: {value_type}; }}\n\
                     fn main() {{ {declaration} {receiver}.{operation}; }}"
                );
                let output = check_source_with_stdlib(&source);
                if mutable {
                    assert!(output.errors.is_empty(), "{source}: {:?}", output.errors);
                } else {
                    assert_eq!(output.errors.len(), 1, "{source}: {:?}", output.errors);
                    assert_eq!(output.errors[0].kind, TypeErrorKind::MutabilityError);
                    assert!(output.errors[0].message.contains("`var`"));
                }
            }
        }
    }
}

#[test]
fn pipe_result_preserves_endpoint_type_parameter() {
    for (element_source, element_type) in [("i64", Ty::I64), ("string", Ty::String)] {
        let source = format!(
            r"
            import std.stream;

            fn main() {{
                let _result: Result<(stream.Sink<{element_source}>, stream.Stream<{element_source}>), stream.PipeError> =
                    stream.pipe(1);
            }}
            "
        );
        let output = check_source_with_stdlib(&source);
        assert!(
            output.errors.is_empty(),
            "stream.pipe should preserve Result while inferring {element_source} endpoints: {:#?}",
            output.errors
        );

        let call = "stream.pipe(1)";
        let call_start = source.find(call).expect("pipe constructor call in source");
        let call_span = call_start..call_start + call.len();
        let pipe_error_id = crate::NominalId::of_declaration(
            output
                .defs
                .lookup_path("std.stream.PipeError")
                .expect("std.stream.PipeError should be declared in stdlib"),
        );
        let expected = Ty::result(
            Ty::Tuple(vec![
                Ty::Named {
                    args: vec![element_type.clone()],
                    head: crate::TypeHead::Builtin(BuiltinType::Sink),
                },
                Ty::Named {
                    args: vec![element_type],
                    head: crate::TypeHead::Builtin(BuiltinType::Stream),
                },
            ]),
            Ty::named_head(
                crate::TypeHead::Nominal(crate::NominalHead::new(
                    pipe_error_id,
                    "std.stream.PipeError",
                )),
                vec![],
            ),
        );
        assert_eq!(
            output.expr_types.get(&SpanKey::in_module(&call_span, 0)),
            Some(&expected),
            "stream.pipe should record the complete resolved {element_source} Result type: {:?}",
            output.expr_types
        );
    }
}

#[test]
fn pipe_result_does_not_coerce_to_endpoint_tuple() {
    let output = check_source_with_stdlib(
        r"
        import std.stream;

        fn main() {
            let _pair: (stream.Sink<i64>, stream.Stream<i64>) = stream.pipe(1);
        }
        ",
    );

    assert!(
        output
            .errors
            .iter()
            .any(|error| matches!(error.kind, TypeErrorKind::Mismatch { .. })),
        "stream.pipe must retain its Result wrapper instead of coercing to a tuple: {:#?}",
        output.errors
    );
}

#[test]
fn literal_coercion_array_literal_to_fixed_array() {
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let span = 0..6;
    let expected = Ty::Array(Box::new(Ty::I64), 2);
    let expr = Expr::Array(vec![
        ArrayElement::Value(make_int_literal(1, 1..2)),
        ArrayElement::Value(make_int_literal(2, 4..5)),
    ]);

    let result = checker.check_against(&expr, &span, &expected);

    assert_eq!(result, expected);
    assert!(
        checker.errors.is_empty(),
        "array literal should coerce to fixed array cleanly: {:#?}",
        checker.errors
    );
    assert_eq!(
        checker.expr_types.get(&SpanKey::in_module(&span, 0)),
        Some(&expected)
    );
}

#[test]
fn literal_coercion_array_literal_length_mismatch() {
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let span = 0..9;
    let expected = Ty::Array(Box::new(Ty::I64), 2);
    let expr = Expr::Array(vec![
        ArrayElement::Value(make_int_literal(1, 1..2)),
        ArrayElement::Value(make_int_literal(2, 4..5)),
        ArrayElement::Value(make_int_literal(3, 7..8)),
    ]);

    let result = checker.check_against(&expr, &span, &expected);

    assert_eq!(result, Ty::Error);
    assert_eq!(
        checker.errors.len(),
        1,
        "length mismatch should emit one targeted diagnostic: {:#?}",
        checker.errors
    );
    let error = &checker.errors[0];
    assert_eq!(error.kind, TypeErrorKind::ArrayLength);
    assert_eq!(error.span, span);
    assert!(
        error.message.contains("expected 2") && error.message.contains("found 3"),
        "diagnostic should name expected and actual arity: {error:#?}"
    );
}

#[test]
fn literal_coercion_array_literal_element_mismatch() {
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let span = 0..8;
    let string_span = 1..4;
    let expected = Ty::Array(Box::new(Ty::I64), 2);
    let expr = Expr::Array(vec![
        ArrayElement::Value((
            Expr::Literal(Literal::String("x".to_string())),
            string_span.clone(),
        )),
        ArrayElement::Value(make_int_literal(2, 6..7)),
    ]);

    let result = checker.check_against(&expr, &span, &expected);

    assert_eq!(result, expected);
    assert_eq!(
        checker.errors.len(),
        1,
        "element mismatch should emit one element diagnostic: {:#?}",
        checker.errors
    );
    let error = &checker.errors[0];
    assert_eq!(error.span, string_span);
    assert!(
        matches!(
            &error.kind,
            TypeErrorKind::Mismatch { expected, actual }
                if expected == "i64" && actual == "string"
        ),
        "element mismatch should cite the element type mismatch: {error:#?}"
    );
}

#[test]
fn vec_and_collection_constructors_and_clear_arity() {
    for (label, source) in [
        (
            "Vec<CopyRecord>::new",
            "type Point { x: i64; y: i64; }\nfn main() { let points: Vec<Point> = Vec.new(); let _ = points.len(); }",
        ),
        (
            "Vec<(string, string)>::new",
            "fn main() { let headers: Vec<(string, string)> = Vec.new(); let _ = headers.len(); }",
        ),
        (
            "HashMap<K, V>::new turbofish",
            "type Key { id: i64; }\nfn main() { let _m = HashMap<Key, i64>.new(); }",
        ),
        ("HashSet<T>::new turbofish", "fn main() { let _s = HashSet<i64>.new(); }"),
        (
            "HashMap.clear()",
            "fn main() { var m: HashMap<string, i64> = HashMap.new(); m.clear(); }",
        ),
        (
            "HashSet.clear()",
            "fn main() { var s: HashSet<i64> = HashSet.new(); s.clear(); }",
        ),
    ] {
        let output = check_source(source);
        assert!(
            output.errors.is_empty(),
            "{label} should type-check cleanly: {:#?}",
            output.errors
        );
    }

    for (label, source) in [
        (
            "HashMap<K>::new arity",
            "fn main() { let _m = HashMap<i64>.new(); }",
        ),
        (
            "HashSet<T, U>::new arity",
            "fn main() { let _s = HashSet<i64, i64>.new(); }",
        ),
    ] {
        let output = check_source(source);
        assert!(
            !output.errors.is_empty(),
            "{label} must produce an arity diagnostic"
        );
    }

    for (method, source) in [
        (
            "HashMap.clear",
            "fn main() { var m: HashMap<string, i64> = HashMap.new(); m.clear(123); }",
        ),
        (
            "HashSet.clear",
            "fn main() { var s: HashSet<i64> = HashSet.new(); s.clear(456); }",
        ),
    ] {
        let output = check_source(source);
        assert!(
            output
                .errors
                .iter()
                .any(|error| error.kind == TypeErrorKind::ArityMismatch
                    && error.message.contains(method)),
            "{method} with an extra argument must emit ArityMismatch: {:#?}",
            output.errors
        );
    }
}

#[test]
fn hashset_for_in_preserves_receiver_types_across_place_shapes() {
    let source = r"type SetBox {
    s: HashSet<i64>;
}

type Outer {
    inner: SetBox;
}

fn direct(s: HashSet<i64>) {
    for x in s {
        let _ = x;
    }
}

fn field(b: SetBox) {
    for x in b.s {
        let _ = x;
    }
}

fn nested(o: Outer) {
    for x in o.inner.s {
        let _ = x;
    }
}

fn tuple_field(pair: (HashSet<i64>, i64)) {
    for x in pair.0 {
        let _ = x;
    }
}
";
    let parsed = hew_parser::parse(source);
    assert!(
        parsed.errors.is_empty(),
        "parse errors: {:#?}",
        parsed.errors
    );

    let iterable_spans: Vec<_> = parsed
        .program
        .items
        .iter()
        .filter_map(|(item, _)| match item {
            Item::Function(function)
                if matches!(
                    function.name.name.as_str(),
                    "direct" | "field" | "nested" | "tuple_field"
                ) =>
            {
                function.body.stmts.iter().find_map(|(statement, _)| {
                    let Stmt::For { iterable, .. } = statement else {
                        return None;
                    };
                    Some((function.name, iterable.1.clone()))
                })
            }
            _ => None,
        })
        .collect();
    assert_eq!(iterable_spans.len(), 4);

    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let output = checker.check_program(&parsed.program);
    assert!(
        output.errors.is_empty(),
        "all HashSet place shapes must type-check: {:#?}",
        output.errors
    );

    for (function_name, iterable_span) in iterable_spans {
        let iterable_ty = output
            .expr_types
            .get(&SpanKey::in_module(&iterable_span, 0))
            .unwrap_or_else(|| panic!("missing real iterable type for `{function_name}`"));
        assert!(
            matches!(
                iterable_ty,
                Ty::Named { args, head: crate::TypeHead::Builtin(BuiltinType::HashSet), .. } if args == &[Ty::I64]
            ),
            "`{function_name}` real iterable span must remain HashSet<i64>, got {iterable_ty:?}"
        );
    }
}

#[test]
fn vec_new_with_error_element_remains_error_typed() {
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let span = 0..8;
    let func = (
        Expr::FieldAccess {
            object: hew_parser::chain::Chain::new((Expr::Ident(Ident::new("Vec")), 0..3)),
            field: (Ident::new("new"), 0..0),
        },
        span.clone(),
    );
    let expected = Ty::named_for_test("Vec", vec![Ty::Error]);

    let result = checker
        .check_call_against_expected_constructor(&func, None, &[], &expected, &span)
        .expect("Vec::new should be recognized as a constructor");

    assert_eq!(result, Ty::Error);
    assert_eq!(
        checker.expr_types.get(&SpanKey::in_module(&span, 0)),
        Some(&Ty::Error),
        "Ty::Error element should record the call as error-typed"
    );
    assert!(
        checker.errors.iter().all(|error| {
            !error.message.contains("layout-managed Vec construction")
                && !error.message.contains("hew_vec_new_with_layout")
        }),
        "Ty::Error element must not be classified as a valid layout Vec element: {:#?}",
        checker.errors
    );
}

#[test]
fn vec_owned_record_new_admitted_via_owned_abi() {
    // An owned record element (`Person { name: string }`) carries a
    // synthesizable clone/drop thunk path, so `Vec<Person>::new()` constructs
    // through the owned-element ABI (`hew_vec_new_with_elem_layout`) instead of
    // failing closed with the layout-managed Copy-gate diagnostic.
    let output = check_source(
        r"type Person {
    name: string;
}

fn main() {
    let people: Vec<Person> = Vec.new();
    let _ = people.len();
}
",
    );

    assert!(
        !output.errors.iter().any(|error| {
            error.message.contains("not `Copy`")
                && error.message.contains("layout-managed Vec construction")
        }),
        "owned record Vec::new must be admitted via the owned ABI, got {:#?}",
        output.errors
    );
}

#[test]
fn vec_record_clear_has_semantic_contract() {
    let output = check_source(
        r"type Point {
    x: i64;
    y: i64;
}

fn main() {
    var points: Vec<Point> = [];
    points.push(Point { x: 1, y: 2 });
    points.clear();
}
",
    );

    assert!(output.errors.is_empty(), "{:#?}", output.errors);
    assert!(
        output
            .resolved_calls
            .values()
            .any(|call| { call.method_target.family == MethodTargetFamily::Vec(VecMethod::Clear) }),
        "missing semantic Vec::Clear: {:#?}",
        output.resolved_calls
    );
}

#[test]
#[expect(
    clippy::too_many_lines,
    reason = "one eligibility matrix exercises the distinct element layouts"
)]
fn vec_contains_eq_eligibility_classifies_layout_elements() {
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let __id = checker.test_declaration("Point");
    checker.type_defs.insert(
        __id,
        TypeDef {
            kind: TypeDefKind::Struct,
            name: "Point".to_string(),
            type_params: vec![],
            bounds: crate::check::ParamBounds::default(),
            fields: HashMap::from_iter([("x".to_string(), Ty::I64), ("y".to_string(), Ty::I64)]),
            variants: HashMap::default(),
            implicit_variant_fields: HashMap::default(),
            methods: HashMap::default(),
            doc_comment: None,
            field_order: vec![],
            is_indirect: false,
        },
    );
    let __id = checker.test_declaration("WithFloat");
    checker.type_defs.insert(
        __id,
        TypeDef {
            kind: TypeDefKind::Struct,
            name: "WithFloat".to_string(),
            type_params: vec![],
            bounds: crate::check::ParamBounds::default(),
            fields: HashMap::from_iter([("x".to_string(), Ty::F32)]),
            variants: HashMap::default(),
            implicit_variant_fields: HashMap::default(),
            methods: HashMap::default(),
            doc_comment: None,
            field_order: vec![],
            is_indirect: false,
        },
    );
    let __id = checker.test_declaration("Handle");
    checker.type_defs.insert(
        __id,
        TypeDef {
            kind: TypeDefKind::Struct,
            name: "Handle".to_string(),
            type_params: vec![],
            bounds: crate::check::ParamBounds::default(),
            fields: HashMap::default(),
            variants: HashMap::default(),
            implicit_variant_fields: HashMap::default(),
            methods: HashMap::default(),
            doc_comment: None,
            field_order: vec![],
            is_indirect: true,
        },
    );

    let point = Ty::named_for_test("Point", vec![]);
    let with_float = Ty::named_for_test("WithFloat", vec![]);
    let handle = Ty::named_for_test("Handle", vec![]);
    let unknown = Ty::named_for_test("Unknown", vec![]);

    assert_eq!(
        ty_is_eq_eligible(&point, checker.type_def_view()),
        EqEligibility::Eligible
    );
    // Floats are equality-eligible: structural equality bit-casts the float
    // and compares the bit pattern (bitwise/total semantics).
    assert_eq!(
        ty_is_eq_eligible(&Ty::Tuple(vec![Ty::I32, Ty::F64]), checker.type_def_view()),
        EqEligibility::Eligible
    );
    assert_eq!(
        ty_is_eq_eligible(&with_float, checker.type_def_view()),
        EqEligibility::Eligible
    );
    assert_eq!(
        ty_is_eq_eligible(
            &Ty::Tuple(vec![Ty::I32, Ty::String]),
            checker.type_def_view()
        ),
        EqEligibility::Eligible
    );
    assert_eq!(
        ty_is_eq_eligible(
            &Ty::Tuple(vec![Ty::I32, Ty::Bytes]),
            checker.type_def_view()
        ),
        EqEligibility::IneligibleManaged(Ty::Bytes)
    );
    let nested_failure = crate::eq_eligibility::ty_eq_ineligibility(
        &Ty::Named {
            args: vec![Ty::Tuple(vec![Ty::I32, Ty::Bytes])],
            head: crate::TypeHead::Builtin(BuiltinType::Option),
        },
        checker.type_def_view(),
    )
    .expect("bytes member must reject structural equality");
    assert_eq!(nested_failure.member, "Some.1");
    assert_eq!(
        nested_failure.reason,
        EqEligibility::IneligibleManaged(Ty::Bytes)
    );
    assert_eq!(
        ty_is_eq_eligible(&handle, checker.type_def_view()),
        EqEligibility::IneligibleOwned(handle)
    );
    assert_eq!(
        ty_is_eq_eligible(&unknown, checker.type_def_view()),
        EqEligibility::IneligibleUnknown
    );
}

#[test]
fn generic_record_clone_concrete_instantiation_is_admissible() {
    // A generic record whose type params resolve to concrete,
    // clonable types is admissible — the per-mono clone thunk is synthesized
    // per instantiation.
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let __id = checker.test_declaration("Pair");
    checker.type_defs.insert(
        __id,
        TypeDef {
            kind: TypeDefKind::Record,
            name: "Pair".to_string(),
            type_params: vec![
                crate::ParamHead::for_test("A"),
                crate::ParamHead::for_test("B"),
            ],
            bounds: crate::check::ParamBounds::default(),
            fields: HashMap::from_iter([
                ("a".to_string(), Ty::param(crate::ParamHead::for_test("A"))),
                ("b".to_string(), Ty::param(crate::ParamHead::for_test("B"))),
            ]),
            variants: HashMap::default(),
            implicit_variant_fields: HashMap::default(),
            methods: HashMap::default(),
            doc_comment: None,
            field_order: vec!["a".to_string(), "b".to_string()],
            is_indirect: false,
        },
    );
    let span = Span::from(0..0);
    assert!(matches!(
        checker.record_clone_admissibility(
            checker.test_named("Pair", vec![]).head().unwrap(),
            &[Ty::I64, Ty::I64],
            &span
        ),
        RecordCloneAdmissibility::Admissible
    ));
}

#[test]
fn explicit_record_clone_rejects_resource_and_linear_in_both_syntaxes() {
    let output = check_source(
        r"#[resource]
type ResourceToken {
    id: i64;
}

impl ResourceToken {
    fn close(consume self) {}
}

#[linear]
type LinearTicket {
    id: i64;
}

impl LinearTicket {
    fn redeem(consume self) -> i64 {
        self.id
    }
}

fn main() {
    let r1 = ResourceToken { id: 1 };
    let _r1_copy = r1.clone();
    let r2 = ResourceToken { id: 2 };
    let _r2_copy = clone r2;
    let l1 = LinearTicket { id: 3 };
    let _l1_copy = l1.clone();
    let _ = l1.redeem();
    let l2 = LinearTicket { id: 4 };
    let _l2_copy = clone l2;
    let _ = l2.redeem();
}
",
    );

    let affine_clone_errors: Vec<_> = output
        .errors
        .iter()
        .filter(|error| error.message.contains("cannot be cloned"))
        .collect();
    assert_eq!(
        affine_clone_errors.len(),
        4,
        "method and prefix clone must each reject resource and linear records: {:#?}",
        output.errors
    );
    assert!(
        affine_clone_errors.iter().any(|error| {
            error.message.contains("`#[resource]`")
                && error.message.contains("affine close contract")
        }),
        "resource rejection must name its close contract: {affine_clone_errors:#?}"
    );
    assert!(
        affine_clone_errors.iter().any(|error| {
            error.message.contains("`#[linear]`") && error.message.contains("consumed exactly once")
        }),
        "linear rejection must name its exact-once contract: {affine_clone_errors:#?}"
    );
}

#[test]
fn generic_record_clone_rejects_substituted_affine_fields() {
    let output = check_source(
        r"#[resource]
type ResourceToken {
    id: i64;
}

impl ResourceToken {
    fn close(consume self) {}
}

#[linear]
type LinearTicket {
    id: i64;
}

impl LinearTicket {
    fn redeem(consume self) -> i64 {
        self.id
    }
}

type Wrapper<T> {
    value: T;
}

fn main() {
    let resource: Wrapper<ResourceToken> = Wrapper { value: ResourceToken { id: 1 } };
    let _resource_copy = resource.clone();
    let linear: Wrapper<LinearTicket> = Wrapper { value: LinearTicket { id: 2 } };
    let _linear_copy = clone linear;
}
",
    );

    let affine_clone_errors: Vec<_> = output
        .errors
        .iter()
        .filter(|error| error.message.contains("cannot be cloned"))
        .collect();
    assert_eq!(
        affine_clone_errors.len(),
        2,
        "concrete generic substitutions must expose nested affine fields: {:#?}",
        output.errors
    );
    assert!(
        affine_clone_errors
            .iter()
            .any(|error| error.message.contains("ResourceToken")),
        "resource substitution must be named: {affine_clone_errors:#?}"
    );
    assert!(
        affine_clone_errors
            .iter()
            .any(|error| error.message.contains("LinearTicket")),
        "linear substitution must be named: {affine_clone_errors:#?}"
    );
}

#[test]
fn builtin_container_clone_rejects_affine_payloads() {
    let output = check_source(
        r#"#[resource]
type ResourceToken {
    id: i64;
}

impl ResourceToken {
    fn close(consume self) {}
}

#[linear]
type LinearTicket {
    id: i64;
}

impl LinearTicket {
    fn redeem(consume self) -> i64 {
        self.id
    }
}

fn main() {
    var resources: Vec<ResourceToken> = Vec.new();
    resources.push(ResourceToken { id: 1 });
    let _resources_copy = resources.clone();
    var tickets: HashMap<string, LinearTicket> = HashMap.new();
    tickets.insert("one", LinearTicket { id: 2 });
    let _tickets_copy = clone tickets;
    let optional: Option<ResourceToken> = .Some(ResourceToken { id: 3 });
    let _optional_copy = optional.clone();
    let (sender, _receiver): (channel.Sender<ResourceToken>, channel.Receiver<ResourceToken>) = channel.new(8);
    let _sender_copy = sender.clone();
    // Checker visitation order differs from runtime order here. The
    // clone arm is checked while `late_values` is still Vec<Var>, but
    // the first runtime iteration populates it through the else arm
    // before the second iteration clones it.
    var late_values = Vec.new();
    var i = 0;
    while i < 2 {
        if i == 1 {
            let _late_copy = late_values.clone();
        } else {
            late_values.push(ResourceToken { id: 4 });
        }
        i = i + 1;
    }
    var late_tickets = HashMap.new();
    let _ = late_tickets.contains_key("seed");
    i = 0;
    while i < 2 {
        if i == 1 {
            let _late_map_copy = late_tickets.clone();
        } else {
            late_tickets.insert("two", LinearTicket { id: 5 });
        }
        i = i + 1;
    }
}
"#,
    );

    let affine_clone_errors: Vec<_> = output
        .errors
        .iter()
        .filter(|error| error.message.contains("cannot be cloned"))
        .collect();
    assert_eq!(
        affine_clone_errors.len(),
        5,
        "builtin clone dispatch must not bypass affine payload checks: {:#?}",
        output.errors
    );
    for receiver in [
        "Vec<ResourceToken>",
        "HashMap<string, LinearTicket>",
        "Option<ResourceToken>",
    ] {
        assert!(
            affine_clone_errors
                .iter()
                .any(|error| error.message.contains(receiver)),
            "missing affine clone rejection for {receiver}: {affine_clone_errors:#?}"
        );
    }
}

#[test]
fn deferred_builtin_clone_admission_preserves_cloneable_payloads() {
    let output = check_source(
        r#"
        fn main() {
            var values = Vec.new();
            var i = 0;
            while i < 2 {
                if i == 1 {
                    let _copy = values.clone();
                } else {
                    values.push(7);
                }
                i = i + 1;
            }

            var labels = HashMap.new();
            let _ = labels.contains_key("seed");
            i = 0;
            while i < 2 {
                if i == 1 {
                    let _copy = labels.clone();
                } else {
                    labels.insert("answer", 42);
                }
                i = i + 1;
            }
        }
        "#,
    );

    assert!(
        output.errors.is_empty(),
        "post-inference admission must preserve ordinary cloneable payloads: {:#?}",
        output.errors
    );
}

fn record_type_def_with_field(name: &str, field_name: &str, field_ty: Ty) -> TypeDef {
    TypeDef {
        kind: TypeDefKind::Record,
        name: name.to_string(),
        type_params: vec![],
        bounds: crate::check::ParamBounds::default(),
        fields: HashMap::from_iter([(field_name.to_string(), field_ty)]),
        variants: HashMap::default(),
        implicit_variant_fields: HashMap::default(),
        methods: HashMap::default(),
        doc_comment: None,
        field_order: vec![field_name.to_string()],
        is_indirect: false,
    }
}

#[test]
fn record_clone_affine_veto_recognizes_qualified_markers() {
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let declaration = checker.test_declaration("owner.ResourceToken");
    checker.registry.register_resource_type(declaration);
    let declaration = checker.test_declaration("owner.LinearTicket");
    checker.registry.register_linear_type(declaration);

    let span = Span::from(0..0);
    assert!(matches!(
        checker.record_clone_admissibility(
            checker
                .test_named("owner.ResourceToken", vec![])
                .head()
                .unwrap(),
            &[],
            &span
        ),
        RecordCloneAdmissibility::AffineValue {
            marker: hew_parser::ast::ResourceMarker::Resource,
            ..
        }
    ));
    assert!(matches!(
        checker.record_clone_admissibility(
            checker
                .test_named("owner.LinearTicket", vec![])
                .head()
                .unwrap(),
            &[],
            &span
        ),
        RecordCloneAdmissibility::AffineValue {
            marker: hew_parser::ast::ResourceMarker::Linear,
            ..
        }
    ));
}

#[test]
fn record_clone_affine_veto_is_transitive_but_stops_at_rc() {
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let declaration = checker.test_declaration("owner.ResourceToken");
    checker.registry.register_resource_type(declaration);
    let declaration = checker.test_declaration("owner.LinearTicket");
    checker.registry.register_linear_type(declaration);
    let __id = checker.test_declaration("ResourceWrapper");
    checker.type_defs.insert(
        __id,
        record_type_def_with_field(
            "ResourceWrapper",
            "resource",
            checker.test_named("owner.ResourceToken", vec![]),
        ),
    );
    let __id = checker.test_declaration("LinearWrapper");
    checker.type_defs.insert(
        __id,
        record_type_def_with_field(
            "LinearWrapper",
            "linear",
            checker.test_named("owner.LinearTicket", vec![]),
        ),
    );
    let __id = checker.test_declaration("SharedWrapper");
    checker.type_defs.insert(
        __id,
        record_type_def_with_field(
            "SharedWrapper",
            "shared",
            Ty::rc(checker.test_named("owner.ResourceToken", vec![])),
        ),
    );

    let span = Span::from(0..0);
    assert!(matches!(
        checker.record_clone_admissibility(checker.test_named("ResourceWrapper", vec![]).head().unwrap(), &[], &span),
        RecordCloneAdmissibility::AffineValue {
            type_name,
            marker: hew_parser::ast::ResourceMarker::Resource,
            member,
        } if type_name == "owner.ResourceToken" && member == "resource"
    ));
    assert!(matches!(
        checker.record_clone_admissibility(checker.test_named("LinearWrapper", vec![]).head().unwrap(), &[], &span),
        RecordCloneAdmissibility::AffineValue {
            type_name,
            marker: hew_parser::ast::ResourceMarker::Linear,
            member,
        } if type_name == "owner.LinearTicket" && member == "linear"
    ));
    // The AFFINE veto still stops at `Rc`: a shared handle to a resource is not
    // itself affine, and cloning it retains, so the wrapper is admissible.
    assert!(matches!(
        checker.record_clone_admissibility(
            checker.test_named("SharedWrapper", vec![]).head().unwrap(),
            &[],
            &span
        ),
        RecordCloneAdmissibility::Admissible
    ));
}

#[test]
fn record_clone_affine_veto_descends_enum_tuple_and_array_storage() {
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let declaration = checker.test_declaration("ResourceToken");
    checker.registry.register_resource_type(declaration);
    let declaration = checker.test_declaration("LinearTicket");
    checker.registry.register_linear_type(declaration);
    let __id = checker.test_declaration("Envelope");
    checker.type_defs.insert(
        __id,
        TypeDef {
            kind: TypeDefKind::Enum,
            name: "Envelope".to_string(),
            type_params: vec![],
            bounds: crate::check::ParamBounds::default(),
            fields: HashMap::default(),
            implicit_variant_fields: HashMap::default(),
            variants: HashMap::from_iter([(
                "Full".to_string(),
                VariantDef::Tuple(vec![checker.test_named("ResourceToken", vec![])]),
            )]),
            methods: HashMap::default(),
            doc_comment: None,
            field_order: vec![],
            is_indirect: false,
        },
    );
    let __id = checker.test_declaration("TupleWrapper");
    checker.type_defs.insert(
        __id,
        record_type_def_with_field(
            "TupleWrapper",
            "value",
            Ty::Tuple(vec![Ty::I64, checker.test_named("Envelope", vec![])]),
        ),
    );
    let __id = checker.test_declaration("ArrayWrapper");
    checker.type_defs.insert(
        __id,
        record_type_def_with_field(
            "ArrayWrapper",
            "values",
            Ty::Array(Box::new(checker.test_named("LinearTicket", vec![])), 2),
        ),
    );

    let span = Span::from(0..0);
    for name in ["Envelope", "TupleWrapper", "ArrayWrapper"] {
        assert!(
            matches!(
                checker.record_clone_admissibility(
                    checker.test_named(name, vec![]).head().unwrap(),
                    &[],
                    &span
                ),
                RecordCloneAdmissibility::AffineValue { .. }
            ),
            "{name} must expose its transitively stored affine value"
        );
    }
}

#[test]
fn record_clone_affine_veto_preserves_semantic_handle_clones_and_phantom_tags() {
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let declaration = checker.test_declaration("ResourceToken");
    checker.registry.register_resource_type(declaration);
    let resource = checker.test_named("ResourceToken", vec![]);
    let __id = checker.test_declaration("HandleWrapper");
    checker.type_defs.insert(
        __id,
        TypeDef {
            kind: TypeDefKind::Record,
            name: "HandleWrapper".to_string(),
            type_params: vec![],
            bounds: crate::check::ParamBounds::default(),
            fields: HashMap::from_iter([
                ("rc".to_string(), Ty::rc(resource.clone())),
                ("weak".to_string(), Ty::weak(resource.clone())),
                (
                    "local".to_string(),
                    Ty::actor_for_test("ResourceToken", vec![]),
                ),
                (
                    "lambda".to_string(),
                    Ty::actor_fn(resource.clone(), resource.clone()),
                ),
                (
                    "actor".to_string(),
                    Ty::builtin_named(BuiltinType::HewActor, vec![]),
                ),
            ]),
            variants: HashMap::default(),
            implicit_variant_fields: HashMap::default(),
            methods: HashMap::default(),
            doc_comment: None,
            field_order: vec![
                "rc".to_string(),
                "weak".to_string(),
                "local".to_string(),
                "lambda".to_string(),
                "actor".to_string(),
            ],
            is_indirect: false,
        },
    );
    let __id = checker.test_declaration("PhantomKey");
    checker.type_defs.insert(
        __id,
        TypeDef {
            kind: TypeDefKind::Record,
            name: "PhantomKey".to_string(),
            type_params: vec![crate::ParamHead::for_test("T")],
            bounds: crate::check::ParamBounds::default(),
            fields: HashMap::from_iter([("id".to_string(), Ty::I64)]),
            variants: HashMap::default(),
            implicit_variant_fields: HashMap::default(),
            methods: HashMap::default(),
            doc_comment: None,
            field_order: vec!["id".to_string()],
            is_indirect: false,
        },
    );

    let span = Span::from(0..0);
    // Semantic-handle fields are not affine-clone blockers: cloning an `Rc`
    // field retains the shared allocation.
    assert!(matches!(
        checker.record_clone_admissibility(
            checker.test_named("HandleWrapper", vec![]).head().unwrap(),
            &[],
            &span
        ),
        RecordCloneAdmissibility::Admissible
    ));
    assert!(matches!(
        checker.record_clone_admissibility(
            checker.test_named("PhantomKey", vec![]).head().unwrap(),
            &[resource],
            &span
        ),
        RecordCloneAdmissibility::Admissible
    ));
}

/// Both pipe halves are affine members, and the refusal names the endpoint
/// rather than its payload: a `Sink` gains a producer only through
/// `sink.clone()` on the handle itself, and nothing lowers a per-field retain,
/// so a record holding either half has no copy operation whatever it carries.
#[test]
fn record_clone_refuses_either_pipe_half_by_the_endpoint() {
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let declaration = checker.test_declaration("ResourceToken");
    checker.registry.register_resource_type(declaration);
    let resource = checker.test_named("ResourceToken", vec![]);
    for (name, builtin) in [
        ("SinkWrapper", BuiltinType::Sink),
        ("StreamWrapper", BuiltinType::Stream),
    ] {
        let __id = checker.test_declaration(name);
        checker.type_defs.insert(
            __id,
            record_type_def_with_field(
                name,
                "half",
                Ty::builtin_named(builtin, vec![resource.clone()]),
            ),
        );
        assert!(
            matches!(
                checker.record_clone_admissibility(checker.test_named(name, vec![]).head().unwrap(), &[], &Span::from(0..0)),
                RecordCloneAdmissibility::MissingClone { ref member, .. } if member == "half"
            ),
            "{name} must refuse the clone at its pipe-half member, not at the payload"
        );
    }
}

#[test]
fn generic_record_clone_opaque_instantiation_fails_closed() {
    // The opaque-leaf walk is substitution-aware: `Box<Handle>` instantiates
    // the declared field `item: T` to `item: Handle` before checking, so the
    // transitive opaque leaf is detected even though the declared field type
    // is the abstract param `T`.
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    checker
        .opaque_type_ids
        .insert(crate::NominalId::for_test("Handle"));
    let __id = checker.test_declaration("Handle");
    checker.type_defs.insert(
        __id,
        TypeDef {
            kind: TypeDefKind::Struct,
            name: "Handle".to_string(),
            type_params: vec![],
            bounds: crate::check::ParamBounds::default(),
            fields: HashMap::default(),
            variants: HashMap::default(),
            implicit_variant_fields: HashMap::default(),
            methods: HashMap::default(),
            doc_comment: None,
            field_order: vec![],
            is_indirect: true,
        },
    );
    let __id = checker.test_declaration("Box");
    checker.type_defs.insert(
        __id,
        TypeDef {
            kind: TypeDefKind::Record,
            name: "Box".to_string(),
            type_params: vec![crate::ParamHead::for_test("T")],
            bounds: crate::check::ParamBounds::default(),
            fields: HashMap::from_iter([(
                "item".to_string(),
                Ty::param(crate::ParamHead::for_test("T")),
            )]),
            variants: HashMap::default(),
            implicit_variant_fields: HashMap::default(),
            methods: HashMap::default(),
            doc_comment: None,
            field_order: vec!["item".to_string()],
            is_indirect: false,
        },
    );
    let span = Span::from(0..0);
    let handle = checker.test_named("Handle", vec![]);
    assert!(matches!(
        checker.record_clone_admissibility(
            checker.test_named("Box", vec![]).head().unwrap(),
            std::slice::from_ref(&handle),
            &span
        ),
        RecordCloneAdmissibility::OpaqueField { .. }
    ));
}

#[test]
fn generic_record_clone_unresolved_var_is_nyi() {
    // An unresolved receiver (a generic record whose type args are still
    // inference vars) keeps the `GenericRecord` NYI diagnostic; the
    // substitution-aware opaque walk must not regress this clean reject.
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let __id = checker.test_declaration("Pair");
    checker.type_defs.insert(
        __id,
        TypeDef {
            kind: TypeDefKind::Record,
            name: "Pair".to_string(),
            type_params: vec![
                crate::ParamHead::for_test("A"),
                crate::ParamHead::for_test("B"),
            ],
            bounds: crate::check::ParamBounds::default(),
            fields: HashMap::from_iter([
                ("a".to_string(), Ty::param(crate::ParamHead::for_test("A"))),
                ("b".to_string(), Ty::param(crate::ParamHead::for_test("B"))),
            ]),
            variants: HashMap::default(),
            implicit_variant_fields: HashMap::default(),
            methods: HashMap::default(),
            doc_comment: None,
            field_order: vec!["a".to_string(), "b".to_string()],
            is_indirect: false,
        },
    );
    let span = Span::from(0..0);
    let args = [Ty::Var(crate::ty::TypeVar(0)), Ty::I64];
    assert!(matches!(
        checker.record_clone_admissibility(
            checker.test_named("Pair", vec![]).head().unwrap(),
            &args,
            &span
        ),
        RecordCloneAdmissibility::GenericRecord
    ));
}

#[test]
fn vec_contains_f64_typechecks() {
    let output = check_source(
        r"
        fn main() {
            let values: Vec<f64> = Vec.new();
            let _ = values.contains(1.5);
        }
        ",
    );

    assert!(
        output.errors.is_empty(),
        "scalar Vec<f64>::contains should remain accepted: {:#?}",
        output.errors
    );

    // Checking retains the method identity; physical lowering chooses the
    // selected element equality and its ABI after concrete type demand.
    assert!(
        output.resolved_calls.values().any(|call| {
            call.method_name == "contains"
                && call.target
                    == crate::CallTarget::RuntimeCollection(MethodTargetFamily::Vec(
                        VecMethod::Contains,
                    ))
        }),
        "Vec<f64>::contains must retain its resolved collection method identity: {:#?}",
        output.resolved_calls
    );
}

#[test]
fn vec_contains_float_record_now_typechecks() {
    // A record with an `f32` field is equality-eligible (floats compare on
    // their bit pattern) and Copy, so `Vec::contains` is admitted.
    let output = check_source(
        r"type Measurement {
    value: f32;
}

fn main() {
    let values: Vec<Measurement> = Vec.new();
    let needle = Measurement { value: 1.0 };
    let _ = values.contains(needle);
}
",
    );

    assert!(
        output.errors.is_empty(),
        "float-record Vec::contains should compile under bitwise float equality: {:#?}",
        output.errors
    );
}

#[test]
fn stream_elements_must_be_value_types() {
    for element in ["Iterator", "ActorState", "MachineState"] {
        let source = format!("fn read(s: Stream<{element}>) {{ for _ in s {{}} }}");
        let output = check_source_with_stdlib(&source);
        let [error] = output.errors.as_slice() else {
            panic!("{source}: {:?}", output.errors)
        };
        assert_eq!(error.kind, TypeErrorKind::CollectionElement);
        assert!(error.message.contains(element), "{error:?}");
    }
}

#[test]
fn unknown_stream_element_has_only_the_type_lookup_error() {
    let output = check_source("fn read(s: Stream<Missing>) { for x in s { println(x); } }");
    let [error] = output.errors.as_slice() else {
        panic!("{:?}", output.errors)
    };
    assert_eq!(error.kind, TypeErrorKind::UndefinedType);
}

#[test]
fn byte_and_array_literals_require_explicit_elements() {
    for target in ["bytes", "[u8; 2]"] {
        let source = format!("fn build(xs: Vec<u8>) -> {target} {{ [..xs] }}");
        let output = check_source(&source);
        let [error] = output.errors.as_slice() else {
            panic!("{source}: {:?}", output.errors)
        };
        assert_eq!(error.kind, TypeErrorKind::LiteralSpread);
    }
}

#[test]
fn vec_contains_layout_managed_record_rejected_with_eq_eligibility_diagnostic() {
    let output = check_source(
        r"type Packet {
    data: bytes;
}

fn has_packet(values: Vec<Packet>, needle: Packet) -> bool {
    values.contains(needle)
}
",
    );

    assert!(
        output.errors.iter().any(|error| {
            error.kind == TypeErrorKind::ElementEquality && error.message.contains("bytes")
        }),
        "layout-managed Vec::contains should cite managed ineligibility: {:#?}",
        output.errors
    );
}

#[test]
fn vec_owned_record_push_has_semantic_contract() {
    let output = check_source(
        r#"type Person {
    name: string;
}

fn main() {
    var people: Vec<Person> = [];
    let p = Person { name: "ada" };
    people.push(p);
}
"#,
    );

    assert!(output.errors.is_empty(), "{:#?}", output.errors);
    assert!(
        output
            .resolved_calls
            .values()
            .any(|call| { call.method_target.family == MethodTargetFamily::Vec(VecMethod::Push) }),
        "missing semantic Vec::Push: {:#?}",
        output.resolved_calls
    );
}

#[test]
fn vec_generic_record_methods_keep_semantic_identity() {
    let output = check_source(
        r"type Wrap<T> {
    v: T;
}

type Pair<A, B> {
    a: A;
    b: B;
}

type Point {
    x: i64;
    y: i64;
}

type Holder<T> {
    value: T;
}

fn main() {
    var wraps: Vec<Wrap<i64>> = [];
    wraps.push(Wrap { v: 1 });
    wraps.set(0, Wrap { v: 2 });
    let _wg = wraps.get(0);
    let _wi = wraps[0];
    let _wp = wraps.pop();
    var pairs: Vec<Pair<i64, i64>> = [];
    pairs.push(Pair { a: 3, b: 4 });
    var holders: Vec<Holder<Point>> = [];
    holders.push(Holder { value: Point { x: 5, y: 6 } });
    var nested: Vec<Wrap<Wrap<i64>>> = [];
    nested.push(Wrap { v: Wrap { v: 7 } });
}
",
    );

    assert!(
        output.errors.is_empty(),
        "concrete generic BitCopy record Vec operations must type-check: {:#?}",
        output.errors
    );

    for method in [
        VecMethod::Push,
        VecMethod::Set,
        VecMethod::Get,
        VecMethod::Pop,
    ] {
        assert!(
            output
                .resolved_calls
                .values()
                .any(|call| { call.method_target.family == MethodTargetFamily::Vec(method) }),
            "missing semantic Vec::{method:?}: {:#?}",
            output.resolved_calls
        );
    }
}

#[test]
fn vec_actor_handle_push_keeps_semantic_identity() {
    let output = check_source(
        r"
        actor Worker {
            receive fn ping() {}
        }

        fn main() {
            var v: Vec<Worker> = Vec.new();
            let w = spawn Worker;
            v.push(w);
            let _ = v.len();
        }
        ",
    );

    assert!(output.errors.is_empty(), "{:#?}", output.errors);
    assert!(
        output
            .resolved_calls
            .values()
            .any(|call| { call.method_target.family == MethodTargetFamily::Vec(VecMethod::Push) }),
        "missing semantic Vec::Push: {:#?}",
        output.resolved_calls
    );
}

#[test]
fn vec_self_recursive_enum_push_has_semantic_contract() {
    let output = check_source(
        r"enum RedisReply {
    Nil;
    Int(i64);
    Array(Vec<RedisReply>);
}

fn main() {
    var v: Vec<RedisReply> = [];
    v.push(RedisReply.Int(7));
}
",
    );

    assert!(output.errors.is_empty(), "{:#?}", output.errors);
    assert!(
        output
            .resolved_calls
            .values()
            .any(|call| { call.method_target.family == MethodTargetFamily::Vec(VecMethod::Push) }),
        "missing semantic Vec::Push: {:#?}",
        output.resolved_calls
    );
}

#[test]
fn vec_record_collection_field_push_has_semantic_contract() {
    let output = check_source(
        r"type Boxed {
    payload: Vec<i64>;
}

fn main() {
    var xs: Vec<Boxed> = [];
    let src = Boxed { payload: [10, 20] };
    xs.push(src);
}
",
    );

    assert!(output.errors.is_empty(), "{:#?}", output.errors);
    assert!(
        output
            .resolved_calls
            .values()
            .any(|call| { call.method_target.family == MethodTargetFamily::Vec(VecMethod::Push) }),
        "missing semantic Vec::Push: {:#?}",
        output.resolved_calls
    );
}

#[test]
fn vec_iter_admits_recursive_enum_through_its_vec_field() {
    // `VecIter::next` clones its item out. The `Array(Vec<RedisReply>)`
    // back-edge is therefore admissible only because it closes through the
    // Vec buffer and its element clone/drop descriptor; this exercises both
    // Vec construction and the iterator's clone-totality gate.
    let output = check_source(
        r"enum RedisReply {
    Nil;
    Int(i64);
    Array(Vec<RedisReply>);
}

fn main() {
    var replies: Vec<RedisReply> = [];
    replies.push(RedisReply.Int(7));
    for reply in replies {
        match reply {
            RedisReply.Nil => {}
            RedisReply.Int(_) => {}
            RedisReply.Array(_) => {}
        }
    }
}
",
    );

    assert!(
        output.errors.is_empty(),
        "a Vec-indirected recursive enum must be iterable: {:#?}",
        output.errors
    );
}

#[test]
fn recursive_collection_admission_through_entry_record() {
    let output = check_source(
        r#"enum Carrier {
    Text(string);
    Sequence(Vec<Carrier>);
    Fields(Vec<Entry>);
}

type Entry {
    key: string;
    value: Carrier;
}

fn main() {
    var children: Vec<Carrier> = Vec.new();
    children.push(Carrier.Text("retained"));
    var entries: Vec<Entry> = Vec.new();
    entries.push(Entry { key: "child", value: Carrier.Sequence(children) });
    var roots: Vec<Carrier> = Vec.new();
    roots.push(Carrier.Fields(entries));
    let copied = roots.clone();
    for value in copied {
        match value {
            Carrier.Text(_) => {}
            Carrier.Sequence(_) => {}
            Carrier.Fields(_) => {}
        }
    }
}
"#,
    );
    assert!(output.errors.is_empty(), "{:#?}", output.errors);
}

#[test]
fn recursive_collection_admission_through_generic_entry_record() {
    let output = check_source(
        r#"enum Carrier<T> {
    Leaf(T);
    Fields(Vec<Entry<T>>);
}

type Entry<T> {
    key: string;
    value: Carrier<T>;
}

fn main() {
    var entries: Vec<Entry<string>> = Vec.new();
    entries.push(Entry { key: "child", value: Carrier.Leaf("retained") });
    var roots: Vec<Carrier<string>> = Vec.new();
    roots.push(Carrier.Fields(entries));
    let copied = roots.clone();
    for _ in copied {
        let seen: i64 = 0;
    }
}
"#,
    );
    assert!(output.errors.is_empty(), "{:#?}", output.errors);
}

/// An inline cycle (`type Bad { next: Bad }`) has no finite layout, and the
/// declaration checker owns that fact. The element rule reads the value class,
/// which treats a recursive occurrence as an owning edge, so it deliberately
/// does not re-derive declaration finiteness; an outer `Vec` cannot hide the
/// declaration's own diagnostic.
#[test]
fn recursive_collection_admission_rejects_inline_cycles_after_outer_vec() {
    for declarations in [
        "type Root {\n    children: Vec<Bad>;\n}\n\ntype Bad {\n    next: Bad;\n}\n",
        "type Root {\n    children: Vec<Bad>;\n}\n\ntype Bad {\n    next: Peer;\n}\n\ntype Peer {\n    next: Bad;\n}\n",
        "type Root {\n    children: Vec<Bad<string>>;\n}\n\ntype Bad<T> {\n    next: Inline<Bad<T>>;\n}\n\ntype Inline<T> {\n    value: T;\n}\n",
        "type Root {\n    children: Vec<Bad<string>>;\n}\n\ntype Bad<T> {\n    next: Inline<Bad<Vec<T>>>;\n}\n\ntype Inline<T> {\n    value: T;\n}\n",
        "type Root {\n    children: Vec<Bad<string>>;\n}\n\ntype Bad<T> {\n    valid: Vec<Bad<T>>;\n    invalid: Inline<Bad<T>>;\n}\n\ntype Inline<T> {\n    value: T;\n}\n",
    ] {
        let parsed = hew_parser::parse(declarations);
        assert!(parsed.errors.is_empty(), "{:#?}", parsed.errors);
        let mut checker = Checker::new(ModuleRegistry::new(vec![]));
        let output = checker.check_program(&parsed.program);
        assert!(
            output.errors.iter().any(|error| matches!(error.kind, TypeErrorKind::RecursiveValueType { .. } | TypeErrorKind::ClassRecursion)),
            "the inline declaration must itself be rejected: {declarations}: {:#?}",
            output.errors,
        );
    }
}

#[test]
fn recursive_collection_admission_preserves_finite_nested_generic_copy_layout() {
    let output = check_source(
        r"type Wrap<T> {
    value: T;
}

type Outer<T> {
    child: Wrap<T>;
}

fn main() {
    var direct: Vec<Wrap<Wrap<i64>>> = Vec.new();
    direct.push(Wrap { value: Wrap { value: 1 } });
    var mixed: Vec<Outer<Outer<i64>>> = Vec.new();
    mixed.push(Outer { child: Wrap { value: Outer { child: Wrap { value: 2 } } } });
    for _ in direct {
        let seen: i64 = 0;
    }
    for _ in mixed {
        let seen: i64 = 0;
    }
}
",
    );
    assert!(output.errors.is_empty(), "{:#?}", output.errors);
}

#[test]
fn recursive_collection_admission_borrows_a_nested_resource_element() {
    // `for value in vec` does not require a semantic clone. An
    // element with none — here a `#[resource]` type reached through nested
    // heap indirection — is bound as a borrowed loan of the slot instead of
    // being refused.
    let output = check_source(
        r"#[resource]
type Token {
    id: i64;
}

impl Token {
    fn close(consume self) {}
}

enum Carrier<T> {
    Leaf(T);
    Fields(Vec<Entry<T>>);
}

type Entry<T> {
    value: Carrier<T>;
}

fn scan(values: Vec<Carrier<Token>>) {
    for _ in values {
        let seen: i64 = 0;
    }
}

fn main() {}
",
    );
    assert!(
        output.errors.is_empty(),
        "borrowed iteration over a recursively nested resource element must be admitted: {:#?}",
        output.errors,
    );
}

#[test]
fn vec_iter_admits_generic_mutual_vec_and_hashmap_value_recursion() {
    // The active-nominal witness is per declaration: `A -> Vec<B>` crosses
    // one heap buffer, then `B -> HashMap<i64, A>` closes through the map's
    // VALUE buffer. Neither type is recursively embedded inline.
    let output = check_source(
        r"type A<T> {
    children: Vec<B<T>>;
}

type B<T> {
    parents: HashMap<i64, A<T>>;
}

fn main() {
    var roots: Vec<A<i64>> = [];
    for _ in roots {
        let seen: i64 = 0;
    }
}
",
    );

    assert!(
        output.errors.is_empty(),
        "mutual recursion closed only through Vec/map-value buffers must be iterable: {:#?}",
        output.errors
    );
}

#[test]
fn vec_iter_rejects_qualified_diverging_generic_value_cycle() {
    // Uses can carry `pkg.Wrap<...>` while a declaration's members retain the
    // local `Wrap<...>` spelling. The active stack must use the resolved
    // declaration identity, or the progressively larger instantiations below
    // evade the cycle guard.
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    checker.modules.insert("pkg".to_string());
    let wrap = checker.test_declaration("Wrap");
    checker.type_defs.insert(
        wrap,
        TypeDef {
            kind: TypeDefKind::Record,
            name: "Wrap".to_string(),
            type_params: vec![crate::ParamHead::for_test("T")],
            bounds: crate::check::ParamBounds::default(),
            fields: HashMap::from_iter([(
                "next".to_string(),
                Ty::named_for_test(
                    "Wrap",
                    vec![Ty::named_for_test(
                        "Wrap",
                        vec![Ty::param(crate::ParamHead::for_test("T"))],
                    )],
                ),
            )]),
            field_order: vec!["next".to_string()],
            variants: HashMap::default(),
            implicit_variant_fields: HashMap::default(),
            methods: HashMap::default(),
            doc_comment: None,
            is_indirect: false,
        },
    );
    let __id = checker.test_declaration("pkg.Wrap");
    checker.type_defs.insert(
        __id,
        checker
            .type_defs
            .get(&wrap)
            .expect("local fixture definition")
            .clone(),
    );
    let ty = Ty::named_for_test("pkg.Wrap", vec![Ty::I64]);

    assert_eq!(
        checker.vec_iteration_element_mode(&ty, &Span::from(0..0)),
        Some(crate::check::types::VecIterationMode::Borrow),
        "a qualified, diverging generic value cycle has no clone, so the cursor \
         moves each element out — and the walk terminates instead of overflowing"
    );
}

#[test]
fn vec_iter_rejects_inline_recursive_declarations() {
    // Neither direct self-containment (`Direct -> Direct`) nor mutual inline
    // containment (`A -> B -> A`) crosses a heap-indirected collection slot, so
    // `for _ in vec` must stay a recursive-type diagnostic without overflowing.
    for (label, source) in [
        (
            "direct",
            "type Direct {\n    next: Direct;\n}\n\nfn main() {\n    var nodes: Vec<Direct> = [];\n    for _ in nodes {\n        let seen: i64 = 0;\n    }\n}\n",
        ),
        (
            "mutual",
            "type A {\n    nested: B;\n}\n\ntype B {\n    outer: A;\n}\n\nfn main() {\n    var roots: Vec<A> = [];\n    for _ in roots {\n        let seen: i64 = 0;\n    }\n}\n",
        ),
    ] {
        let output = check_source(source);
        assert!(
            output
                .errors
                .iter()
                .any(|error| matches!(
                    error.kind,
                    TypeErrorKind::RecursiveValueType { .. } | TypeErrorKind::ClassRecursion
                ) || error.message.contains("recursive")),
            "{label} inline recursion must be rejected, got: {:#?}",
            output.errors
        );
    }
}

#[test]
fn vec_record_hashmap_field_push_admitted() {
    // A record whose field is a `HashMap` is admitted — the map arg types
    // (`string`/`string`) are clonable, so the collection field is clonable.
    let output = check_source(
        r"type M {
    rows: HashMap<string, string>;
}

fn main() {
    var xs: Vec<M> = [];
    xs.push(M { rows: HashMap.new() });
}
",
    );

    assert!(
        !output
            .errors
            .iter()
            .any(|error| error.message.contains("cannot be a `Vec` element")),
        "record-with-HashMap-field Vec element must be admitted: {:#?}",
        output.errors
    );
}

#[test]
fn array_repeat_collection_bearing_record_is_admitted() {
    // With the aliasing repeat-value temp eliminated, array-repeat
    // clonability is identical to Vec-storage admissibility: both route the
    // per-slot clone through the same `hew_vec_push_owned` deep copy-in. A
    // collection-bearing record `[Bag; N]` is therefore admitted exactly like
    // `Bag.push` -- each slot is an independent deep clone and the source drops
    // once. A collection-free record `[Point; N]` and an Rc-bearing record
    // repeat through the same semantic clone path.
    let bag = check_source(
        r"type Bag {
    items: Vec<i64>;
}

fn main() {
    let b = Bag { items: [1, 2, 3] };
    let bs = [b; 3];
}
",
    );
    assert!(
        !bag.errors.iter().any(|error| {
            error
                .message
                .contains("array repeat requires the element type to be Clone")
        }),
        "[Bag; N] array-repeat of a collection-bearing record must be admitted: {:#?}",
        bag.errors
    );

    let point = check_source(
        r"type Point {
    x: i64;
    y: i64;
}

fn main() {
    let p = Point { x: 1, y: 2 };
    let ps = [p; 3];
}
",
    );
    assert!(
        !point.errors.iter().any(|error| {
            error
                .message
                .contains("array repeat requires the element type to be Clone")
        }),
        "[Point; N] array-repeat of a collection-free record must remain admitted: {:#?}",
        point.errors
    );

    let shared = check_source(
        r"type Shared {
    handle: Rc<i64>;
}

fn main() {
    let s = Shared { handle: Rc.new(7) };
    let ss = [s; 3];
}
",
    );
    assert!(
        !shared.errors.iter().any(|error| {
            error
                .message
                .contains("array repeat requires the element type to be Clone")
        }),
        "[Shared; N] array-repeat must use the Rc field clone/drop thunks: {:#?}",
        shared.errors
    );
}

#[test]
fn vec_record_function_collection_field_defers_executable_admission() {
    let output = check_source(
        r"type Holder {
    cbs: Vec<fn() -> i64>;
}

fn main() {
    var xs: Vec<Holder> = [];
    let h = Holder { cbs: [] };
    xs.push(h);
}
",
    );

    assert!(output.errors.is_empty(), "{:#?}", output.errors);
    assert!(
        output
            .resolved_calls
            .values()
            .any(|call| { call.method_target.family == MethodTargetFamily::Vec(VecMethod::Push) }),
        "missing semantic Vec::Push: {:#?}",
        output.resolved_calls
    );
}

#[test]
fn vec_iter_clone_totality_accepts_nested_owned_collections() {
    let output = check_source(
        r"
        fn scan(
            rows: Vec<Vec<string>>,
            maps: Vec<HashMap<string, Vec<string>>>,
            sets: Vec<HashSet<string>>,
            refs: Vec<Rc<string>>,
            weak_refs: Vec<Weak<string>>,
            pairs: Vec<(string, string)>,
        ) {
            for row in rows {
                let _ = row.len();
            }
            for map in maps.iter() {
                let _ = map.len();
            }
            var it = sets.into_iter();
            let _ = it.next();
            for retained in refs {
                let _ = retained;
            }
            for retained in weak_refs.iter() {
                let _ = retained;
            }
            for pair in pairs.iter() {
                let _ = pair.0.len();
            }
        }
        ",
    );

    assert!(
        output.errors.is_empty(),
        "nested collections, Rc/Weak, and owned tuples have semantic clone/drop paths: {:#?}",
        output.errors
    );
}

#[test]
fn vec_iter_clone_totality_defers_genuine_function_type_parameter() {
    let output = check_source(
        r"
        fn count<T>(items: Vec<T>) -> i64 {
            var count = 0;
            for _item in items {
                count = count + 1;
            }
            count
        }

        fn main() {
            let items: Vec<i64> = Vec.new();
            let _ = count(items);
        }
        ",
    );

    assert!(
        output.errors.is_empty(),
        "a genuine generic parameter must be checked after concrete \
         monomorphisation, not rejected as an unregistered nominal: {:#?}",
        output.errors
    );
}

#[test]
fn user_vec_iter_name_does_not_bypass_into_iterator() {
    let output = check_source(
        r"type VecIter<T> {
    value: T;
}

fn main() {
    let iter = VecIter { value: 1 };
    for value in iter {
        let _ = value;
    }
}
",
    );

    assert!(
        output.errors.iter().any(|error| {
            error.kind == TypeErrorKind::NotIterable && error.message.contains("`VecIter<i64>`")
        }),
        "a same-spelling user VecIter without IntoIterator must not acquire the builtin loop path: {:#?}",
        output.errors
    );
}

#[test]
fn bare_vec_iter_annotation_matches_the_compiler_cursor_without_a_source_shadow() {
    let output = check_source(
        r"
        fn returned(values: Vec<Rc<i64>>) -> VecIter<Rc<i64>> {
            values.iter()
        }
        ",
    );

    assert!(
        output.errors.is_empty(),
        "the public cursor spelling must denote the compiler cursor when no \
         source declaration owns it: {:#?}",
        output.errors
    );
}

#[test]
fn vec_iter_borrows_direct_function_element() {
    // A function/closure element has no semantic clone, so direct
    // `for` iteration binds it as a borrowed loan instead of refusing at a
    // clone-totality boundary.
    let output = check_source(
        r"
        fn scan(callbacks: Vec<fn(i64) -> i64>) {
            for callback in callbacks {
                let _ = callback;
            }
        }
        ",
    );
    assert!(
        output.errors.is_empty(),
        "direct iteration over a function/closure element must borrow, not refuse: {:#?}",
        output.errors
    );
}

#[test]
fn vec_iter_takes_an_opaque_resource_element() {
    let output = check_source(
        r"#[resource]
#[opaque]
type Handle {
}

impl Handle {
    fn close(consume self) {}
}

fn scan(consume handles: Vec<Handle>) {
    var it = handles.into_iter();
    let taken = it.next();
    match taken {
        Option.Some(handle) => handle.close(),
        Option.None => {}
    }
}
",
    );

    assert!(
        output.errors.is_empty(),
        "an opaque/resource element is moved out by the cursor, not refused: {:#?}",
        output.errors
    );
}

/// A marked value has no clone, so the cursor moves it out instead of copying
/// it — directly and through a record that carries one.
#[test]
fn vec_iter_drains_marked_resource_direct_and_wrapped() {
    let output = check_source(
        r"#[resource]
type Tok {
    id: i64;
}

impl Tok {
    fn close(consume self) {}
}

type Wrap {
    token: Tok;
}

fn scan(consume xs: Vec<Tok>, consume wrapped: Vec<Wrap>) {
    for token in xs.into_iter() {
        token.close();
    }
    for item in wrapped.into_iter() {
        item.token.close();
    }
}
",
    );
    assert!(
        output.errors.is_empty(),
        "a clone-free element drains through the consuming iterator: {:#?}",
        output.errors
    );
}

/// `Grow<T>` reaches itself as `Grow<Vec<T>>`, so its member walk has no finite
/// fixpoint. The checker must terminate on it rather than walk for ever, and it
/// must say why: §1.1 refuses the declaration under `E_LIMIT_CLASS_RECURSION`
/// rather than publishing no row and letting a later stage guess. Reaching this
/// assertion at all is the termination proof.
#[test]
fn vec_clone_growing_recursive_generic_terminates_and_names_the_refusal() {
    let output = check_source(
        r"enum Grow<T> {
    Node(Vec<Grow<Vec<T>>>);
    Leaf(T);
}

fn main() {
    let xs: Vec<Grow<i64>> = [];
    let _ys = xs.clone();
}
",
    );
    let refusals: Vec<_> = output
        .errors
        .iter()
        .filter(|error| error.kind == TypeErrorKind::ClassRecursion)
        .collect();
    assert_eq!(
        1,
        refusals.len(),
        "one refusal naming the declaration: {:#?}",
        output.errors
    );
    assert!(
        refusals[0].message.contains("`Grow`"),
        "{}",
        refusals[0].message
    );
}

/// A growing declaration whose arguments are not settled enough to classify
/// (an open literal, or a hole that inference reports) still stops the cleanup
/// walk: expanding its members never repeats a type.
#[test]
fn cleanup_of_a_growing_declaration_with_unsettled_arguments_terminates() {
    let output = check_source(
        "type Grow<T> { v: T; next: Vec<Grow<Vec<T>>>; }\n\
         fn main() { let g = Grow { v: 1, next: [] }; println(g.next.len()); }\n",
    );
    let [error] = output.errors.as_slice() else {
        panic!("expected one error, got: {:#?}", output.errors);
    };
    assert_eq!(error.kind, TypeErrorKind::ClassRecursion);
    assert!(error.message.contains("`Grow`"), "{}", error.message);

    let output = check_source(
        "type Grow<T> { v: Option<T>; next: Vec<Grow<Vec<T>>>; }\n\
         fn main() { let g = Grow { v: .None, next: [] }; println(g.next.len()); }\n",
    );
    assert!(
        output
            .errors
            .iter()
            .any(|error| error.kind == TypeErrorKind::InferenceFailed),
        "{:#?}",
        output.errors
    );
}

/// A closure payload inside a positional record leaves the record without a
/// clone, so the cursor drains it rather than copying each element out.
#[test]
fn vec_iter_drains_a_function_inside_a_positional_record() {
    let output = check_source(
        r"
        type Callback(fn(i64) -> i64);

        fn scan(consume callbacks: Vec<Callback>) {
            for callback in callbacks.into_iter() {
                let _ = callback;
            }
        }
        ",
    );

    assert!(
        output.errors.is_empty(),
        "a clone-free positional record drains through the consuming iterator: {:#?}",
        output.errors
    );
}

#[test]
fn vec_iter_cursor_takes_a_qualified_opaque_element() {
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    checker
        .opaque_type_ids
        .insert(crate::NominalId::for_test("pkg.Handle"));
    let ty = checker.test_named("pkg.Handle", vec![]);

    assert_eq!(
        checker.vec_iteration_element_mode(&ty, &Span::from(0..0)),
        Some(crate::check::types::VecIterationMode::Borrow),
        "a qualified use must resolve against the declaration-local opaque name"
    );
    assert_eq!(
        checker.errors.len(),
        0,
        "an opaque element is drained, not refused: {:#?}",
        checker.errors
    );
}

#[test]
fn vec_trait_object_element_is_admitted_at_checker_boundary() {
    let output = check_source(
        r"
        trait Speaker {
            fn say(self) -> string;
        }

        fn main() {
            let v: Vec<dyn Speaker> = Vec.new();
            let _ = v.len();
        }
        ",
    );

    assert!(output.errors.is_empty(), "{:#?}", output.errors);
}

#[test]
fn plain_trait_objects_lend_the_slot_to_get_and_direct_iteration() {
    let output = check_source(
        r"
        trait Speaker { fn speak(self) -> i64; }
        fn read(values: Vec<dyn Speaker>) {
            if let .Some(first) = values.get(0) { println(first.speak()); }
            for value in values { println(value.speak()); }
        }
        ",
    );
    assert!(output.errors.is_empty(), "{:#?}", output.errors);
    assert_eq!(output.borrowed_element_option_reads.len(), 1);
    assert!(output.for_loop_plans.values().any(|plan| matches!(
        plan.kind,
        crate::CheckedForLoopKind::Sequence { borrowed: true, .. }
    )));
}

#[test]
fn only_direct_callable_iteration_can_borrow_the_vector() {
    let output = check_source(
        r"
        fn walk(calls: Vec<fn() -> i64>) {
            for call in calls.iter() { println(call()); }
            let _snapshot = calls.iter();
        }
        ",
    );
    assert_eq!(output.errors.len(), 1, "{:#?}", output.errors);
    assert_eq!(output.errors[0].kind, TypeErrorKind::ElementNoCopy);
    assert!(output.for_loop_plans.values().any(|plan| matches!(
        plan.kind,
        crate::CheckedForLoopKind::Sequence {
            borrowed: true,
            iter_receiver: true,
            ..
        }
    )));
}

#[test]
fn plain_trait_object_copy_diagnostics_name_the_shared_bound() {
    let output = check_source(
        r"
        trait Speaker { fn speak(self) -> i64; }
        fn copy(values: Vec<dyn Speaker>, value: dyn Speaker) {
            let _copied = values.clone();
            let _cursor = values.iter();
            let _mapped = values.map(|item| item.speak());
            let _repeated = [value; 2];
        }
        ",
    );
    for operation in ["Vec.clone", "Vec.iter", "Vec.map", "array repeat"] {
        assert!(
            output
                .errors
                .iter()
                .any(|error| error.message.contains(operation)
                    && error.message.contains("dyn (Speaker + Clone)")),
            "{operation}: {:#?}",
            output.errors
        );
    }
}

#[test]
fn dyn_trait_function_parameter_still_admitted() {
    // Control case for `vec_trait_object_element_is_admitted_at_checker_boundary`:
    // `dyn Trait` as a bare function parameter (not wrapped in `Vec`) is a
    // supported, monomorphized-per-call-site shape and must not be caught by
    // the `Vec`-scoped trait-object reject.
    let output = check_source(
        r#"trait Speaker {
    fn say(self) -> string;
}

type Cat {
    name: string;
}

impl Speaker for Cat {
    fn say(self) -> string {
        self.name
    }
}

fn announce(s: dyn Speaker) {
    let _ = s.say();
}

fn main() {
    announce(Cat { name: "Tom" });
}
"#,
    );

    assert!(
        !output.errors.iter().any(|e| e
            .message
            .contains("trait-object elements are not supported")),
        "a bare `dyn Trait` function parameter must not be rejected: {:#?}",
        output.errors
    );
}

#[test]
fn actor_handle_dispatch_uses_builtin_discriminator() {
    let output = check_source(
        r"
        actor Worker {
            receive fn ping() {}
        }

        fn main() {
            let worker = spawn Worker;
            let _ = worker.ping();
        }
        ",
    );

    assert!(output.errors.is_empty(), "type errors: {:?}", output.errors);
    assert!(
        output.actor_method_dispatch.values().any(
            |dispatch| matches!(dispatch, ActorMethodKind::Ask { method, .. } if output.defs.path(*method) == "Worker::ping")
        ),
        "Worker actor dispatch must be recorded by typed builtin discriminator: {:?}",
        output.actor_method_dispatch
    );
}

#[test]
fn location_does_not_fall_through_to_local_actor_dispatch() {
    let output = check_source(
        r"
        actor Worker {
            receive fn ping() {}
        }

        fn main() {
            let remote: Location;
            remote.ping();
        }
        ",
    );

    assert!(
        output.actor_method_dispatch.is_empty(),
        "Location must not be treated as a local actor dispatch receiver: {:?}",
        output.actor_method_dispatch
    );
    assert!(
        output
            .errors
            .iter()
            .any(|error| error.kind == TypeErrorKind::UndefinedMethod),
        "discovery metadata dispatch should be rejected as an undefined method; got: {:?}",
        output.errors
    );
}

#[test]
fn location_cannot_be_used_as_an_actor_handle() {
    let output = check_source(
        r"
        actor Counter {
            receive fn inc() {}
        }

        fn forge(location: Location) -> Counter {
            location
        }
        ",
    );
    assert!(
        output
            .errors
            .iter()
            .any(|error| matches!(error.kind, TypeErrorKind::Mismatch { .. })),
        "discovery metadata must not manufacture an actor handle; got: {:?}",
        output.errors
    );
}

#[test]
fn actor_ask_in_match_types_as_result() {
    // Regression guard: an actor ask is an ordinary call and must resolve to
    // `Result<i64, ActorError>` so that `Ok`/`Err` arms type-check.
    let output = check_source(
        r"
        actor Doubler {
            receive fn process(n: i64) -> i64 {
                n * 2
            }
        }

        fn main() {
            let doubler = spawn Doubler;
            let r = match doubler.process(5) {
                .Ok(v) => v,
                .Err(_) => -1,
            };
        }
        ",
    );

    assert!(
        output.errors.is_empty(),
        "an actor ask in match must type-check without errors; got: {:?}",
        output.errors
    );
}

#[test]
fn user_method_on_builtin_result_wrapper_is_rejected() {
    // A user package may declare its own `type Result` and `impl` methods on
    // it (the sqlite ecosystem package does exactly this). An actor ask
    // (`await db.query(...)`) is typed as the builtin wrapper
    // `Result<UserResult, ActorError>`. Calling the user method `free` on that
    // wrapper must be rejected: `free` is not part of the builtin `Result`
    // surface, and admitting it (via the bare-name `Result::free` key the user
    // impl registers in `fn_sigs`) produces an ill-typed call that passes the
    // wrapper aggregate where the inner success value is required — codegen
    // then rejects the LLVM module. The checker must reject this with an
    // `UndefinedMethod` diagnostic naming the builtin `Result<...>` receiver.
    let output = check_source(
        r#"type Result {
    handle: i64;
}

impl Result {
    fn free(self) {}
}

actor Db {
    receive fn query(sql: string) -> Result {
        Result { handle: 0 }
    }
}

fn main() {
    let db = spawn Db;
    let r = db.query("SELECT 1");
    r.free();
}
"#,
    );

    assert!(
        output.errors.iter().any(|error| {
            error.kind == TypeErrorKind::UndefinedMethod
                && error.message.contains("no method `free`")
                && error.message.contains("Result<")
        }),
        "user method `free` on a builtin `Result<...>` ask-wrapper must be \
         rejected as UndefinedMethod; got: {:#?}",
        output.errors
    );
    // The colliding user method must NOT be recorded as a dispatch rewrite —
    // that is the ill-typed call codegen-front would reject.
    assert!(
        !super::root_values(&output.method_call_rewrites).any(|rewrite| matches!(
            rewrite,
            MethodCallRewrite::RewriteToFunction { c_symbol, .. } if c_symbol == "Result::free"
        )),
        "no `Result::free` rewrite must be recorded for a builtin Result \
         receiver; got: {:#?}",
        output.method_call_rewrites
    );
}

#[test]
fn builtin_result_methods_resolve_on_actor_ask_wrapper() {
    // A user package may declare its own `type Result` with a method whose name
    // COLLIDES with the builtin surface but whose signature differs — here
    // `fn is_ok(self) -> i64`. Both land in `fn_sigs` under the bare key
    // `Result::is_ok`. An actor ask (`await d.process(5)`) is typed as the
    // builtin wrapper `Result<i64, ActorError>`. Calling `r.is_ok()` on that
    // builtin receiver must resolve to the BUILTIN `bool`-returning method, not
    // the user `i64`-returning one.
    //
    // Resolution must be origin-based, not a name allowlist: `is_ok` IS a
    // builtin method name, so a name-only gate would still consult `fn_sigs`
    // and select the colliding user `is_ok` — the `let ok: bool` annotation
    // then fails with `found i64`. Confining the lookup to the stdlib snapshot
    // for builtin `Result`/`Option` receivers selects the builtin method for
    // ALL method names.
    let output = check_source_allowing_prelude_redeclaration(
        r#"type Result {
    handle: i64;
}

impl Result {
    fn is_ok(self) -> i64 {
        self.handle
    }
}

actor Doubler {
    receive fn process(n: i64) -> i64 {
        n * 2
    }
}

fn main() {
    let d = spawn Doubler;
    let r = d.process(5);
    let ok: bool = r.is_ok();
    let v = r.expect("the value is present");
}
"#,
    );

    assert!(
        output.errors.is_empty(),
        "builtin Result methods on an actor-ask wrapper must resolve to the \
         builtin surface even when a user `type Result` declares a colliding \
         `is_ok` with a different return type; got: {:#?}",
        output.errors
    );
    // The `is_ok` call must dispatch to the std.result declaration, never
    // the user `Result::is_ok` body: that call would be ill-typed downstream.
    let is_ok_targets: Vec<&str> = super::root_values(&output.method_call_rewrites)
        .filter_map(|rewrite| match rewrite {
            MethodCallRewrite::RewriteToFunction {
                target: CallTarget::ImplMethod(declaration),
                ..
            } if output.defs.path(*declaration).ends_with("::is_ok") => {
                Some(output.defs.path(*declaration))
            }
            _ => None,
        })
        .collect();
    assert!(
        !is_ok_targets.is_empty()
            && is_ok_targets
                .iter()
                .all(|path| path.starts_with("std.result.")),
        "`r.is_ok()` on a builtin Result receiver must dispatch to std.result; got: {is_ok_targets:?}"
    );
}

#[test]
fn builtin_option_extractors_consume_the_receiver() {
    let output = check_source(
        r#"
        fn take(consume value: Option<string>) -> string {
            value.expect("the value is present")
        }

        fn take_or(consume value: Option<string>, consume err: string) -> Result<string, string> {
            value.ok_or(err)
        }
        "#,
    );
    assert!(
        output.errors.is_empty(),
        "builtin Option extractors must type-check: {:#?}",
        output.errors
    );
    for method in ["expect", "ok_or"] {
        let consumes = output
            .method_call_rewrites
            .iter()
            .filter(|(key, _)| key.module_idx == 0)
            .find_map(|(_, rewrite)| match rewrite {
                MethodCallRewrite::RewriteToFunction {
                    target: CallTarget::ImplMethod(declaration),
                    consumes_receiver,
                    ..
                } if output
                    .defs
                    .path(*declaration)
                    .ends_with(&format!("::{method}")) =>
                {
                    Some(*consumes_receiver)
                }
                _ => None,
            })
            .unwrap_or_else(|| panic!("missing std Option dispatch for {method}"));
        assert!(consumes, "expected {method} rewrite to consume receiver");
    }
}

#[test]
fn builtin_option_extractors_copy_ordinary_borrowed_receivers() {
    let output = check_source(
        r#"
        fn take(value: Option<string>) -> string {
            let first = value.expect("the value is present");
            value.expect(first)
        }
        "#,
    );
    assert!(output.errors.is_empty(), "{:#?}", output.errors);
}

#[test]
fn unwrap_is_refused_and_points_at_expect() {
    let output = check_source(
        r"
        fn take(value: Option<string>) -> string {
            value.unwrap()
        }
        ",
    );
    let error = output
        .errors
        .iter()
        .find(|e| e.message.contains("no method `unwrap`"))
        .expect("`unwrap` must be refused on Option");
    assert!(
        error
            .suggestions
            .iter()
            .any(|s| s.contains("expect(\"reason\")")),
        "the refusal must point at `expect(reason)`; got: {:?}",
        error.suggestions
    );
}

#[test]
fn user_option_and_result_methods_do_not_get_builtin_rewrites() {
    let output = check_source_allowing_prelude_redeclaration(
        r"type Option {
    value: i64;
}

impl Option {
    fn is_some(self) -> i64 {
        self.value
    }
}

type Result {
    value: i64;
}

impl Result {
    fn is_ok(self) -> i64 {
        self.value
    }
}

fn main() {
    let option = Option { value: 1 };
    let result = Result { value: 2 };
    let a: i64 = option.is_some();
    let b: i64 = result.is_ok();
}
",
    );

    assert!(
        output.errors.is_empty(),
        "same-spelling user Option/Result methods must retain their declared signatures: {:#?}",
        output.errors
    );
    assert!(
        !super::root_values(&output.method_call_rewrites).any(|rewrite| matches!(
            rewrite,
            MethodCallRewrite::RewriteToFunction {
                target: CallTarget::ImplMethod(declaration),
                ..
            } if output.defs.path(*declaration).starts_with("std.")
        )),
        "same-spelling user types must not dispatch to std Option/Result methods: {:#?}",
        output.method_call_rewrites
    );
}

#[test]
fn user_generic_option_variant_constructors_preserve_source_nominal_identity() {
    let output = check_source_allowing_prelude_redeclaration(
        r"enum Option<T> {
    Some(T);
    None;
}

fn main() -> i64 {
    let inferred = Option.Some(6);
    let inner: Option<i64> = Option.Some(5);
    let outer: Option<Option<i64>> = Option.Some(inner);
    match outer {
        Option.Some(v) => match v {
            Option.Some(n) => n,
            Option.None => 0,
        }
        Option.None => -1,
    }
}
",
    );

    assert!(
        output.errors.is_empty(),
        "nested constructors for a source-defined Option<T> must typecheck: {:#?}",
        output.errors
    );
    let option_types: Vec<&Ty> = root_values(&output.expr_types)
        .filter(|ty| matches!(ty, Ty::Named { head: name_head, .. } if name_head.spelling() == "Option"))
        .collect();
    assert!(
        !option_types.is_empty()
            && option_types.iter().all(|ty| matches!(
                ty,
                Ty::Named {
                    head: crate::TypeHead::Nominal(_) | crate::TypeHead::Param(_),
                    ..
                }
            )),
        "every source Option<T> constructor/annotation must retain user nominal identity: {:#?}",
        output.expr_types
    );
}

#[test]
fn builtin_nested_option_variant_constructors_retain_builtin_identity() {
    let output = check_source(
        r"fn main() -> i64 {
    let inner: Option<i64> = .Some(5);
    let outer: Option<Option<i64>> = .Some(inner);
    match outer {
        .Some(v) => match v {
            .Some(n) => n,
            .None => 0,
        }
        .None => -1,
    }
}
",
    );

    assert!(
        output.errors.is_empty(),
        "true builtin Option<T> constructors must remain valid: {:#?}",
        output.errors
    );
    let option_types: Vec<&Ty> = root_values(&output.expr_types)
        .filter(|ty| matches!(ty, Ty::Named { head: name_head, .. } if name_head.spelling() == "Option"))
        .collect();
    assert!(
        !option_types.is_empty()
            && option_types.iter().all(|ty| matches!(
                ty,
                Ty::Named {
                    head: crate::TypeHead::Builtin(BuiltinType::Option),
                    ..
                }
            )),
        "builtin Option<T> must retain its discriminator through nested constructors: {:#?}",
        output.expr_types
    );
}

#[test]
fn expected_constructor_rebuild_preserves_renamed_builtin_presentation() {
    let renamed_option = Ty::Named {
        args: vec![Ty::Var(TypeVar::fresh())],
        head: crate::TypeHead::Builtin(BuiltinType::Option),
    };
    let rebuilt = Checker::variant_nominal_from_expected(&renamed_option, vec![Ty::I64])
        .expect("a named expected type must rebuild as a named constructor result");
    assert_eq!(
        rebuilt,
        Ty::Named {
            args: vec![Ty::I64],
            head: crate::TypeHead::Builtin(BuiltinType::Option)
        },
        "constructor inference may resolve type arguments, but must retain both the renamed \
         presentation and builtin Option authority"
    );
}

#[test]
fn constructor_pattern_against_non_enum_still_errors() {
    // Negative: an `.Ok`/`.Err` pattern against a plain integer literal must
    // still be refused. The block-unwrap in the await arm must not loosen the
    // check for non-await match scrutinees.
    //
    // The contextual spelling resolves its enum from the scrutinee type, so a
    // non-enum scrutinee is refused where that resolution fails and the
    // diagnostic names the type it found. The bare spelling this test used to
    // write reached the non-enum arm of the constructor path instead; it is
    // `E_BARE_VARIANT_PATTERN` since v0.6.0 and no longer reaches either.
    let output = check_source(
        r"
        fn main() {
            let r = match 42 {
                .Ok(v) => v,
                .Err(_) => -1,
            };
        }
        ",
    );

    assert!(
        output.errors.iter().any(|e| {
            e.kind == TypeErrorKind::ContextVariantNoType && e.message.contains("`i64`")
        }),
        "`.Ok`/`.Err` against i64 must be refused, naming the non-enum scrutinee type; got: {:?}",
        output.errors
    );
}

#[test]
fn supervisor_wired_to_rejects_location_by_role() {
    let output = check_source(
        r"actor Db {
    receive fn query() {}
}

actor Api {
    init(db: Location) {}
}

supervisor App {
    child db: Db;
    child api: Api wired_to: { db: db };
}
",
    );

    assert!(
        output.errors.iter().any(|error| {
            error.kind
                == TypeErrorKind::SupervisorError {
                    subkind: SupervisorErrorKind::WiredToTypeMismatch,
                }
                && error
                    .message
                    .contains("E_SUPERVISOR_WIRED_TO_TYPE_MISMATCH")
                && error.message.contains("Location")
        }),
        "wired_to must reject Location rather than accepting actor-pid spelling: {:?}",
        output.errors
    );
}

#[test]
fn machine_state_user_machine_stays_nominal_not_builtin_marker() {
    let output = check_source_allowing_prelude_redeclaration(
        r#"machine MachineState {
    events {
        Tick;
    }

    state Idle;
    state Running;

    on Tick: Idle => .Running;
    on Tick: Running => .Idle;
}

fn main() {
    var m = MachineState.Idle;
    m.step(.Tick).expect("machine step failed");
}
"#,
    );

    assert!(output.errors.is_empty(), "type errors: {:?}", output.errors);
    assert!(
        output.type_def_at_path("MachineState").is_some(),
        "user machine named MachineState must still register as a nominal type: {:?}",
        output.type_defs.keys().collect::<Vec<_>>()
    );
    assert_eq!(
        Ty::named_for_test("MachineState", vec![]),
        Ty::Named {
            head: crate::TypeHead::Builtin(crate::BuiltinType::MachineState),
            args: vec![]
        },
        "the builtin handle marker remains available separately"
    );
}

#[test]
fn register_type_decl_marks_transitive_handle_bearing_structs() {
    let parsed = hew_parser::parse(
        r"
        import std.text.regex;
        type Inner { pattern: regex.Pattern; }
        type Outer { inner: Inner; }
        type Plain { count: i64; }
    ",
    );
    assert!(parsed.errors.is_empty(), "{:?}", parsed.errors);
    let root = std::path::Path::new(env!("CARGO_MANIFEST_DIR"))
        .ancestors()
        .nth(2)
        .unwrap()
        .to_path_buf();
    let output = Checker::new(ModuleRegistry::new(vec![root])).check_program(&parsed.program);
    assert!(output.errors.is_empty(), "{:?}", output.errors);
    for (name, expected) in [("Inner", true), ("Outer", true), ("Plain", false)] {
        let id = output
            .defs
            .lookup_path(name)
            .map(crate::NominalId::of_declaration)
            .expect("source declaration");
        assert_eq!(
            output.handle_bearing_structs.contains(&id),
            expected,
            "{name}"
        );
    }
}

#[test]
fn vec_owned_element_admits_rc_and_weak_handles() {
    let checker = Checker::new(ModuleRegistry::new(vec![]));
    for handle in [Ty::rc(Ty::I64), Ty::weak(Ty::I64)] {
        assert_eq!(checker.element_admission_refusal(&handle), None);
        assert!(checker.element_owns_heap(&handle));
        assert_eq!(checker.element_clone_blocker(&handle), None);
    }
}

#[test]
fn hashset_len_method_records_lowering_fact() {
    let parsed = hew_parser::parse(
        r"
        fn main() -> i64 {
            let s: HashSet<i64> = HashSet.new();
            s.len()
        }
        ",
    );
    assert!(
        parsed.errors.is_empty(),
        "parse errors: {:?}",
        parsed.errors
    );

    let call_span = match &parsed.program.items[0].0 {
        Item::Function(function) => function
            .body
            .trailing_expr
            .as_ref()
            .map(|expr| expr.1.clone())
            .expect("expected trailing s.len() call"),
        other => panic!("expected function item, got: {other:?}"),
    };

    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let output = checker.check_program(&parsed.program);
    assert!(output.errors.is_empty(), "type errors: {:?}", output.errors);

    let fact = output
        .lowering_facts
        .get(&SpanKey::in_module(&call_span, 0))
        .expect("expected s.len() to record a lowering fact");
    assert_eq!(fact.kind, crate::LoweringKind::HashSet);
    assert_eq!(fact.element_type, crate::HashSetElementType::I64);
    assert_eq!(fact.abi_variant, crate::HashSetAbi::Int64);
    assert_eq!(fact.drop_kind, crate::DropKind::HashSetFree);
}

#[test]
fn concrete_hashset_validation_reaches_pointer_wrapped_hashset() {
    // `HashSet<bool>` is admitted (bool implements Hash + Eq). The traversal
    // still reaches the wrapped HashSet — exercised here by verifying the
    // pointer wrapper walks into the element type without panicking. Tests
    // for unsupported elements live at the resolver site
    // (`record_resolved_hashset_call` emitting `BoundsNotSatisfied`).
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let ty = Ty::Pointer {
        is_mutable: false,
        pointee: Box::new(Ty::Named {
            head: crate::TypeHead::Builtin(crate::BuiltinType::HashSet),
            args: vec![Ty::Bool],
        }),
    };

    assert!(checker.validate_concrete_hashset_type(&ty, &(0..0)));
    assert!(
        checker.errors.is_empty(),
        "Stage C3: HashSet<bool> must admit cleanly; errors: {:?}",
        checker.errors
    );
}

#[test]
fn concrete_hashmap_validation_reaches_tuple_wrapped_hashmap() {
    // `HashMap<i64, String>` is admitted (i64 implements Hash + Eq). Verifies
    // the traversal still walks into the tuple-wrapped HashMap; rejection-shape
    // tests live
    // at the resolver site (BoundsNotSatisfied with witness attribution).
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let ty = Ty::Tuple(vec![
        Ty::Named {
            head: crate::TypeHead::Builtin(crate::BuiltinType::HashMap),
            args: vec![Ty::I64, Ty::String],
        },
        Ty::Unit,
    ]);

    assert!(checker.validate_concrete_hashmap_type(&ty, &(0..0)));
    assert!(
        checker.errors.is_empty(),
        "Stage C3: HashMap<i64, String> must admit cleanly; errors: {:?}",
        checker.errors
    );
}

#[test]
fn non_root_private_rc_record_is_admitted_during_body_checking() {
    let parsed = hew_parser::parse(
        r"type Holder {
    value: Rc<i64>;
}

fn helper() {
    var v = Vec.new();
    let h = Holder { value: Rc.new(1) };
    v.push(h);
}
",
    );
    assert!(
        parsed.errors.is_empty(),
        "module parse errors: {:?}",
        parsed.errors
    );

    let root_id = ModulePath::root();
    let mod_id = ModulePath::new(["helpers"]);
    let module = Module {
        id: mod_id.clone(),
        items: parsed.program.items.into(),
        imports: vec![],
        source_paths: vec![],
        doc: None,
    };
    let mut mg = ModuleGraph::new(root_id.clone());
    mg.add_module(module).expect("the value is present");
    mg.topo_order = vec![mod_id, root_id];
    let program = Program {
        expansions: hew_parser::macro_syntax::ExpansionMap::default(),
        module_graph: Some(mg),
        items: vec![],
        module_doc: None,
    };

    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let output = checker.check_program(&program);
    assert!(
        output.errors.is_empty(),
        "expected non-root private Rc record to use semantic Vec clone/drop, got: {:?}",
        output.errors
    );
}

#[test]
fn imported_module_record_seeds_send_marker_for_actor_ask_reply() {
    // An imported package actor whose `ask` replies with an imported `pub type`
    // record is gated on the reply being `Send` at the dispatch site
    // (`record_actor_method_dispatch`, `E_DUPLEX_NON_SEND`). Send derives from
    // the named type's structural member set; imported module types are
    // registered through `pre_register_type_decl`, which must seed the
    // trait-registry member set so the derivation resolves through the
    // imported record's fields instead of conservatively failing on an unknown
    // name. The record is named `Result` to mirror the prelude-shadowing
    // fixture (`tests/pkg-import/imported_actor_ask_record.hew`) that surfaced
    // the over-rejection: a plainly-Send `i64`-field record was rejected
    // because the importer's registry had no entry under the bare name.
    let parsed = hew_parser::parse(
        r"pub type Result {
    handle: i64;
}

fn helper() {}
",
    );
    assert!(
        parsed.errors.is_empty(),
        "module parse errors: {:?}",
        parsed.errors
    );

    let root_id = ModulePath::root();
    let mod_id = ModulePath::new(["testffi"]);
    let module = Module {
        id: mod_id.clone(),
        items: parsed.program.items.into(),
        imports: vec![],
        source_paths: vec![],
        doc: None,
    };
    let mut mg = ModuleGraph::new(root_id.clone());
    mg.add_module(module).expect("the value is present");
    mg.topo_order = vec![mod_id, root_id];
    let program = Program {
        expansions: hew_parser::macro_syntax::ExpansionMap::default(),
        module_graph: Some(mg),
        items: vec![],
        module_doc: None,
    };

    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let _ = checker.check_program(&program);

    let result_ty = Ty::named_for_test("Result", vec![]);
    assert!(
        checker
            .registry
            .implements_marker(&result_ty, crate::traits::MarkerTrait::Send),
        "imported record `Result {{ handle: i64 }}` must derive Send so an \
         imported actor ask-reply is not spuriously rejected with \
         E_DUPLEX_NON_SEND"
    );
}

#[test]
fn same_bare_name_imported_replies_derive_send_per_module() {
    // Two imported packages each export a `pub type Reply`: one non-Send
    // (`Rc<i64>`), one Send (`i64`). The ask-reply Send gate
    // (`record_actor_method_dispatch`, `E_DUPLEX_NON_SEND`) derives Send from a
    // named type's structural member set. Keying that derivation on the bare
    // name `Reply` collides across the two modules — the trait registry's
    // `type_fields` is last-write-wins — so a Send lookup on the bare name reads
    // whichever module won the race: a non-Send reply could derive `Send` from
    // the other module's fields and slip the gate. The marker tables are
    // seeded under each type's module-qualified key (`badpkg.Reply`,
    // `goodpkg.Reply`) so the derivation is collision-free. Assert the registry derives the
    // qualified identities correctly: non-Send for the `Rc` module, Send for the
    // `i64` module — the load-bearing negative case the bare key cannot express.
    let bad = hew_parser::parse(
        r"pub type Reply {
    field: Rc<i64>;
}
",
    );
    assert!(
        bad.errors.is_empty(),
        "badpkg parse errors: {:?}",
        bad.errors
    );
    let good = hew_parser::parse(
        r"pub type Reply {
    handle: i64;
}
",
    );
    assert!(
        good.errors.is_empty(),
        "goodpkg parse errors: {:?}",
        good.errors
    );

    let root_id = ModulePath::root();
    let bad_id = ModulePath::new(["badpkg"]);
    let good_id = ModulePath::new(["goodpkg"]);
    let mut mg = ModuleGraph::new(root_id.clone());
    mg.add_module(Module {
        id: bad_id.clone(),
        items: bad.program.items.into(),
        imports: vec![],
        source_paths: vec![],
        doc: None,
    })
    .expect("the value is present");
    mg.add_module(Module {
        id: good_id.clone(),
        items: good.program.items.into(),
        imports: vec![],
        source_paths: vec![],
        doc: None,
    })
    .expect("the value is present");
    mg.topo_order = vec![bad_id, good_id, root_id];
    let program = Program {
        expansions: hew_parser::macro_syntax::ExpansionMap::default(),
        module_graph: Some(mg),
        items: vec![],
        module_doc: None,
    };

    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let _ = checker.check_program(&program);

    let qualified = |name: &str| Ty::named_in(&checker.defs, name, vec![]);
    assert!(
        !checker
            .registry
            .implements_marker(&qualified("badpkg.Reply"), crate::traits::MarkerTrait::Send),
        "`badpkg.Reply {{ field: Rc<i64> }}` must NOT derive Send — its qualified \
         marker set must hold its OWN Rc field, not the sibling module's i64"
    );
    assert!(
        checker.registry.implements_marker(
            &qualified("goodpkg.Reply"),
            crate::traits::MarkerTrait::Send
        ),
        "`goodpkg.Reply {{ handle: i64 }}` must derive Send — its qualified marker \
         set must hold its OWN i64 field, immune to the bare-name collision"
    );
}

#[test]
fn actor_handle_layout_does_not_recurse_into_actor_rc_state() {
    let parsed = hew_parser::parse(
        r"actor Worker {
    let value: Rc<i64>;
    receive fn ping() {}
}

fn main() {}
",
    );
    assert!(
        parsed.errors.is_empty(),
        "program parse errors: {:?}",
        parsed.errors
    );

    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let _ = checker.check_program(&parsed.program);
    let actor_handle_ty = Ty::actor_for_test("Worker", vec![]);

    let vec_ty = checker.make_vec_type(actor_handle_ty, &(0..0));
    assert!(matches!(
        vec_ty,
        Ty::Named {
            head: crate::TypeHead::Builtin(BuiltinType::Vec),
            ..
        }
    ));
    assert!(
        !checker.errors.iter().any(|err| err.message.contains("Vec")),
        "Worker should not inspect Worker state for Vec layout, got: {:?}",
        checker.errors
    );
}

/// A `Vec::new()` whose element type is still an unbound inference variable at
/// check time — the shape a generic record-literal field initializer produces
/// (`Bag { items: Vec::new() }` with `type Bag<T> { items: Vec<T> }`) — must
/// still publish its canonical `VecNew` runtime target.
///
/// The expected-type constructor path defers the element type here, but the
/// callee identity does not depend on it: HIR treats a call reaching ordinary
/// lowering with no `direct_call_targets` entry as a checker boundary
/// violation, so deferring the fact along with the element type turns a
/// well-typed program into `E_HIR: checker admitted an ordinary call without
/// its canonical target`.
#[test]
fn vec_new_with_deferred_element_type_publishes_its_runtime_target() {
    let output = check_source(
        r"type Bag<T> {
    items: Vec<T>;
}

fn main() {
    var b = Bag { items: Vec.new() };
    b.items.push(7);
}
",
    );

    assert!(
        output.errors.is_empty(),
        "generic record field seeded from `Vec::new()` must typecheck: {:#?}",
        output.errors
    );
    assert!(
        super::root_values(&output.direct_call_targets).any(|target| matches!(
            target,
            crate::check::dispatch::CallTarget::Runtime(
                crate::runtime_call::RuntimeCallFamily::VecNew
            )
        )),
        "deferred-element `Vec::new()` must publish its canonical target: {:#?}",
        output.direct_call_targets
    );
}

/// Same property one level of nesting deeper: the inner record literal's field
/// initializer is checked against `Vec<?T>` exactly as the outer one is, so it
/// shares the deferral and must share the fact.
#[test]
fn nested_generic_record_vec_new_publishes_its_runtime_target() {
    let output = check_source(
        r"type Inner<T> {
    xs: Vec<T>;
}

type Outer<T> {
    inner: Inner<T>;
}

fn main() {
    var o = Outer { inner: Inner { xs: Vec.new() } };
    o.inner.xs.push(3);
}
",
    );

    assert!(
        output.errors.is_empty(),
        "nested generic record field seeded from `Vec::new()` must typecheck: {:#?}",
        output.errors
    );
    assert!(
        super::root_values(&output.direct_call_targets).any(|target| matches!(
            target,
            crate::check::dispatch::CallTarget::Runtime(
                crate::runtime_call::RuntimeCallFamily::VecNew
            )
        )),
        "nested deferred-element `Vec::new()` must publish its canonical target: {:#?}",
        output.direct_call_targets
    );
}

/// `HashMap.new()` and `HashSet.new()` without a turbofish take their type
/// arguments from the expected type — an annotated binding, or a record-literal
/// field whose declared type supplies the shape. Both must publish the canonical
/// runtime constructor target: a call that reaches semantic lowering carrying
/// only the builtin catalog endpoint has no ownership contract and fails closed
/// with `E_SIR_UNSUPPORTED`.
#[test]
fn annotated_map_and_set_constructors_publish_their_runtime_targets() {
    let output = check_source(
        r#"
        fn main() {
            var labels: HashMap<string, i64> = HashMap.new();
            var members: HashSet<string> = HashSet.new();
            labels.insert("one", 1);
            members.insert("one");
        }
        "#,
    );

    assert!(
        output.errors.is_empty(),
        "annotated map and set constructors must typecheck: {:#?}",
        output.errors
    );
    for family in [
        crate::runtime_call::RuntimeCallFamily::HashMapNew,
        crate::runtime_call::RuntimeCallFamily::HashSetNew,
    ] {
        assert!(
            super::root_values(&output.direct_call_targets).any(|target| matches!(
                target,
                crate::check::dispatch::CallTarget::Runtime(published) if *published == family
            )),
            "annotated constructor must publish {family:?}: {:#?}",
            output.direct_call_targets
        );
    }
}

/// The same property through a record-literal field initializer, the shape the
/// collection-field acceptance cases use. The field's declared type is the
/// expected type, so the constructor resolves there and nowhere else.
#[test]
fn record_field_map_and_set_constructors_publish_their_runtime_targets() {
    let output = check_source(
        r#"type Registry {
    labels: HashMap<string, string>;
    members: HashSet<string>;
}

fn main() {
    var r = Registry { labels: HashMap.new(), members: HashSet.new() };
    r.members.insert("one");
}
"#,
    );

    assert!(
        output.errors.is_empty(),
        "record field map and set constructors must typecheck: {:#?}",
        output.errors
    );
    for family in [
        crate::runtime_call::RuntimeCallFamily::HashMapNew,
        crate::runtime_call::RuntimeCallFamily::HashSetNew,
    ] {
        assert!(
            super::root_values(&output.direct_call_targets).any(|target| matches!(
                target,
                crate::check::dispatch::CallTarget::Runtime(published) if *published == family
            )),
            "record field constructor must publish {family:?}: {:#?}",
            output.direct_call_targets
        );
    }
}

/// Negative control: a map constructor whose expected type is not a `HashMap`
/// is a type error, and the mismatch does not change which callee was written.
/// `HashMap.new` is the map constructor whatever the annotation says, so the
/// published target stays the map family and the diagnostic carries the refusal.
#[test]
fn map_constructor_against_a_non_map_expectation_is_rejected() {
    let output = check_source(
        r"
        fn main() {
            var wrong: Vec<i64> = HashMap.new();
        }
        ",
    );

    assert!(
        !output.errors.is_empty(),
        "a map constructor assigned to a `Vec` binding must be rejected"
    );
    assert!(
        super::root_values(&output.direct_call_targets).any(|target| matches!(
            target,
            crate::check::dispatch::CallTarget::Runtime(
                crate::runtime_call::RuntimeCallFamily::HashMapNew
            )
        )),
        "the map constructor keeps its callee identity under a mismatch: {:#?}",
        output.direct_call_targets
    );
}

/// `finalize_hashmap_admission` replays deferred `HashMap` key admission
/// after inference settles, on a scope it rebuilds from the type parameters
/// recorded at the deferred site. The declared bounds must survive to the
/// deferred check, or a generic actor's `K: Hash + Eq` field key is checked
/// against an empty bound set and spuriously rejected.
#[test]
fn generic_actor_hashmap_field_key_bounds_survive_deferred_admission() {
    let output = check_source(
        r"actor Cache<K: Hash + Eq, V: Clone> {
    var entries: HashMap<K, V>;
}

fn main() -> i64 {
    0
}
",
    );

    assert!(
        output.errors.is_empty(),
        "K: Hash + Eq must satisfy HashMap key admission for a generic actor field; got: {:#?}",
        output.errors
    );
}

/// Negative control for the above: a key type parameter declared without
/// `Hash` must still be refused as a `HashMap` key, so the fix does not
/// disable the admission check itself.
#[test]
fn generic_actor_hashmap_field_key_without_hash_bound_is_still_rejected() {
    let output = check_source(
        r"actor Cache<K: Eq, V: Clone> {
    var entries: HashMap<K, V>;
}

fn main() -> i64 {
    0
}
",
    );

    assert!(
        !output.errors.is_empty(),
        "K without a Hash bound must still be rejected as a HashMap key"
    );
}

#[test]
fn list_literal_typed_bytes_checks_each_element_as_u8() {
    let output = check_source(
        r"
        fn main() {
            let tag: u8 = 7;
            let _ok: bytes = [0, 255, tag];
            let _wide: bytes = [1, 256];
            let _signed: bytes = [-1];
            let _spread: bytes = [.._ok, 1];
        }
        ",
    );
    let messages: Vec<&str> = output.errors.iter().map(|e| e.message.as_str()).collect();
    assert_eq!(messages.len(), 3, "{messages:#?}");
    assert!(
        messages[0].contains("`256` does not fit in `u8`"),
        "{messages:#?}"
    );
    assert!(messages[1].contains("`u8`"), "{messages:#?}");
    assert!(
        messages[2].contains("spread `..` is not allowed in a `bytes` literal"),
        "{messages:#?}"
    );
}

#[test]
fn bytes_add_is_concatenation_and_other_operators_are_refused() {
    let output = check_source(
        r#"
        fn main() {
            let a = b"\x01";
            let _joined: bytes = a + a;
            let _bad = a - a;
        }
        "#,
    );
    assert_eq!(output.errors.len(), 1, "{:#?}", output.errors);
    assert_eq!(output.errors[0].kind, TypeErrorKind::BinaryOperandTypes);
    assert!(
        output.errors[0].message.contains("`-`") && output.errors[0].message.contains("bytes"),
        "{:#?}",
        output.errors
    );
}

#[test]
fn a_list_literal_joined_to_bytes_is_a_bytes_literal() {
    let output = check_source(
        r#"
        fn main() {
            let a = b"\x01";
            let _tail: bytes = a + [2, 3];
            let _head = [0] + a;
            let _both: bytes = [1] + [2];
            let _wide = a + [256];
        }
        "#,
    );
    assert_eq!(output.errors.len(), 1, "{:#?}", output.errors);
    assert_eq!(output.errors[0].kind, TypeErrorKind::LiteralOutOfRange);
    assert!(
        output.errors[0].message.contains("256") && output.errors[0].message.contains("u8"),
        "{:#?}",
        output.errors
    );
}

#[test]
fn compound_assignment_takes_only_the_operators_its_target_admits() {
    let output = check_source(
        r#"
        type Point { x: i64; }
        fn main() {
            var b = b"\x01";
            b += b"\x02";
            b += [3];
            b -= b"\x01";
            b *= b"\x01";
            var s = "a";
            s += "b";
            s -= "a";
            var v: Vec<i64> = [1];
            v += [2];
            var p = Point { x: 1 };
            p += p;
            var flag = true;
            flag |= false;
            flag += true;
            var f = 1.5;
            f *= 2.0;
            f |= 1.0;
            var n = 6;
            n <<= 1;
        }
        "#,
    );
    let expected = [
        ("-=", "bytes"),
        ("*=", "bytes"),
        ("-=", "string"),
        ("+=", "Vec<i64>"),
        ("+=", "Point"),
        ("+=", "bool"),
        ("|=", "f64"),
    ];
    assert_eq!(output.errors.len(), expected.len(), "{:#?}", output.errors);
    for (err, (op, ty)) in output.errors.iter().zip(expected) {
        assert_eq!(err.kind, TypeErrorKind::BinaryOperandTypes, "{err:?}");
        assert!(
            err.message.contains(op) && err.message.contains(ty),
            "expected `{op}` on `{ty}`, got: {err:?}"
        );
    }
}

#[test]
fn hashmap_snapshot_iteration_requires_cloneable_keys_and_values() {
    for (key_type, value_type, setup) in [
        (
            "string",
            "Token",
            "values.insert(\"key\", Token { id: 1 });",
        ),
        (
            "Token",
            "string",
            "values.insert(Token { id: 1 }, \"value\");",
        ),
    ] {
        for iteration in [
            "let _cursor = values.into_iter();",
            "for _item in values { break; }",
            "demand(values);",
        ] {
            let source = format!(
                r"
#[resource]
type Token {{ id: i64; }}
impl Token {{ fn close(consume self) {{}} }}
impl Hash for Token {{ fn hash(self) -> i64 {{ self.id }} }}
impl Eq for Token {{ fn eq(self, other: Token) -> bool {{ self.id == other.id }} }}
fn demand<I: IntoIterator>(input: I) {{ let _ = input; }}
fn main() {{
    var values: HashMap<{key_type}, {value_type}> = HashMap.new();
    {setup}
    {iteration}
}}
"
            );
            let output = check_source_with_stdlib(&source);
            assert!(
                !output.errors.is_empty(),
                "snapshotting an affine element must fail: {source}"
            );
            assert!(
                output
                    .errors
                    .iter()
                    .any(|error| error.message.contains("Clone")
                        || error.kind == TypeErrorKind::NotIterable
                        || error.message.contains("IntoIterator")),
                "snapshot refusal must identify the unavailable contract: {:?}",
                output.errors
            );
        }
    }
}

#[test]
fn hashset_snapshot_iteration_requires_cloneable_elements() {
    for (element, value, accepted) in [
        ("string", "\"entry\"", true),
        ("Token", "Token { id: 1 }", false),
    ] {
        for iteration in [
            "let _cursor = values.into_iter();",
            "for _item in values { break; }",
            "demand(values);",
        ] {
            let source = format!(
                r"
#[resource]
type Token {{ id: i64; }}
impl Token {{ fn close(consume self) {{}} }}
impl Hash for Token {{ fn hash(self) -> i64 {{ self.id }} }}
impl Eq for Token {{ fn eq(self, other: Token) -> bool {{ self.id == other.id }} }}
fn demand<I: IntoIterator>(input: I) {{ let _ = input; }}
fn main() {{
    var values: HashSet<{element}> = HashSet.new();
    values.insert({value});
    {iteration}
}}
"
            );
            let output = check_source_with_stdlib(&source);
            if accepted {
                assert!(output.errors.is_empty(), "{:?}", output.errors);
            } else {
                assert!(
                    output
                        .errors
                        .iter()
                        .any(|error| error.message.contains("Clone")
                            || error.kind == TypeErrorKind::NotIterable
                            || error.message.contains("IntoIterator")),
                    "snapshotting affine set elements must refuse the unavailable contract: {:?}",
                    output.errors
                );
            }
        }
    }
}

#[test]
fn bounded_builtin_trait_method_keeps_copyable_record_receivers() {
    let output = check_source_with_stdlib(
        r#"
type Label { text: string; }
trait First { type Item; fn first(self) -> Self.Item; }
impl<T: Clone> First for Vec<T> {
    type Item = T;
    fn first(self) -> T { self[0] }
}
fn copy_first<T: Clone>(values: Vec<T>) -> T { values.first() }
fn main() {
    let values = [Label { text: "kept" }];
    let copied = copy_first(values);
    assert(copied.text == "kept");
}
"#,
    );
    assert!(output.errors.is_empty(), "{:?}", output.errors);
}

#[test]
fn hashmap_iterator_bound_waits_for_receiver_inference() {
    for (value, accepted) in [("7", true), ("Token { id: 7 }", false)] {
        let source = format!(
            r#"
#[resource]
type Token {{ id: i64; }}
impl Token {{ fn close(consume self) {{}} }}
fn main() {{
    var values = HashMap.new();
    let cursor = values.into_iter();
    values.insert("entry", {value});
    let _ = cursor;
}}
"#,
        );
        let output = check_source_with_stdlib(&source);
        if accepted {
            assert!(output.errors.is_empty(), "{:?}", output.errors);
        } else {
            assert!(
                output
                    .errors
                    .iter()
                    .any(|error| error.message.contains("IntoIterator")),
                "{:?}",
                output.errors
            );
        }
    }
}

#[test]
fn builtin_impl_receiver_bounds_keep_associated_equalities() {
    for (item, accepted) in [("string", true), ("i64", false)] {
        for call in ["let _ = rows.label();", "demand(rows);"] {
            let source = format!(
                r"
type Cursor {{ done: bool; }}
impl Iterator for Cursor {{
    type Item = {item};
    fn next(var self) -> Option<{item}> {{ .None }}
}}
trait StringRows {{ fn label(self) -> i64; }}
impl<T: Iterator<Item = string>> StringRows for Vec<T> {{
    fn label(self) -> i64 {{ 1 }}
}}
fn demand<R: StringRows>(rows: R) {{ let _ = rows; }}
fn main() {{
    let rows: Vec<Cursor> = [];
    {call}
}}
",
            );
            let output = check_source_with_stdlib(&source);
            if accepted {
                assert!(output.errors.is_empty(), "{:?}", output.errors);
            } else {
                let required = if call.contains("label") {
                    "string"
                } else {
                    "StringRows"
                };
                assert!(
                    output
                        .errors
                        .iter()
                        .any(|error| error.kind == TypeErrorKind::BoundsNotSatisfied
                            && error.message.contains(required)),
                    "{:?}",
                    output.errors
                );
            }
        }
    }
}

#[test]
fn builtin_impl_exists_independently_of_conditional_methods() {
    for call_method in [false, true] {
        let call = if call_method {
            "let other: Vec<Token> = []; let _ = other.inspect();"
        } else {
            ""
        };
        let source = format!(
            r"
#[resource]
type Token {{ id: i64; }}
impl Token {{ fn close(consume self) {{}} }}
trait Inspect<Tag> {{ fn inspect(self) -> i64 where Tag: Clone; }}
impl<T> Inspect<T> for Vec<T> {{
    fn inspect(self) -> i64 where T: Clone {{ 0 }}
}}
fn accept<X: Inspect<Token>>(consume value: X) {{}}
fn main() {{
    let values: Vec<Token> = [];
    accept(values);
    {call}
}}
",
        );
        let output = check_source_with_stdlib(&source);
        if call_method {
            assert!(
                output
                    .errors
                    .iter()
                    .any(|error| error.kind == TypeErrorKind::BoundsNotSatisfied
                        && error.message.contains("Clone")),
                "{:?}",
                output.errors
            );
            assert!(
                !output
                    .errors
                    .iter()
                    .any(|error| error.message.contains("Inspect<Token>")),
                "{:?}",
                output.errors
            );
        } else {
            assert!(output.errors.is_empty(), "{:?}", output.errors);
        }
    }
}

#[test]
fn builtin_impl_receiver_bounds_check_projected_item_copyability() {
    for (item, accepted) in [("string", true), ("Token", false)] {
        for call in ["let _ = rows.count();", "demand(rows);"] {
            let source = format!(
                r"
#[resource]
type Token {{ id: i64; }}
impl Token {{ fn close(consume self) {{}} }}
type Cursor {{ done: bool; }}
impl Iterator for Cursor {{
    type Item = {item};
    fn next(var self) -> Option<{item}> {{ .None }}
}}
trait CloneItems {{ fn count(self) -> i64; }}
impl<T: Iterator> CloneItems for Vec<T> where T.Item: Clone {{
    fn count(self) -> i64 {{ 0 }}
}}
fn demand<R: CloneItems>(rows: R) {{ let _ = rows; }}
fn main() {{
    let rows: Vec<Cursor> = [];
    {call}
}}
",
            );
            let output = check_source_with_stdlib(&source);
            if accepted {
                assert!(output.errors.is_empty(), "{:?}", output.errors);
            } else {
                let required = if call.contains("count") {
                    "Clone"
                } else {
                    "CloneItems"
                };
                assert!(
                    output
                        .errors
                        .iter()
                        .any(|error| error.kind == TypeErrorKind::BoundsNotSatisfied
                            && error.message.contains(required)),
                    "{:?}",
                    output.errors
                );
            }
        }
    }
}

#[test]
fn generic_index_owned_results_require_cloneable_collection_elements() {
    for (container, value) in [
        ("Vec<Token>", "[Token { id: 1 }]"),
        ("HashMap<i64, Token>", "HashMap.new()"),
    ] {
        let source = format!(
            r"
#[resource]
type Token {{ id: i64; }}
impl Token {{ fn close(consume self) {{}} }}
fn demand<I: Index<i64>>(input: I) {{ let _ = input; }}
fn main() {{ let values: {container} = {value}; demand(values); }}
"
        );
        let output = check_source_with_stdlib(&source);
        assert!(
            output
                .errors
                .iter()
                .any(|error| error.message.contains("Index") || error.message.contains("Clone")),
            "{:?}",
            output.errors
        );
    }
}

#[test]
fn dyn_vector_iterator_slots_use_concrete_element_cleanup() {
    let source = r"
fn erase<T>(consume cursor: VecIter<T>) -> dyn DoubleEndedIterator<Item = T> {
    cursor
}
fn main() {
    var direct: dyn DoubleEndedIterator<Item = i64> = [1, 2].into_iter();
    let _ = direct.next();
    let _ = direct.next_back();
    var forwarded = erase([3, 4].into_iter());
    let _ = forwarded.next();
    let _ = forwarded.next_back();
}
";
    let output = check_source_with_stdlib(source);
    assert!(output.errors.is_empty(), "{:?}", output.errors);
}

#[test]
fn collection_updates_require_the_declared_generic_bounds() {
    for (parameters, missing) in [
        ("K: Eq, V: Clone", "Hash"),
        ("K: Hash, V: Clone", "Eq"),
        ("K: Hash + Eq, V", "Clone"),
    ] {
        for (callback, call) in [
            (
                "factory: fn() -> V",
                "values.get_or_insert_with(key, factory)",
            ),
            (
                "transform: fn(consume V) -> V",
                "values.update(key, transform)",
            ),
        ] {
            let source = format!(
                "fn missing<{parameters}>(var values: HashMap<K, V>, consume key: K, {callback}) {{ let _ = {call}; }} fn main() {{}}"
            );
            let output = check_source_with_stdlib(&source);
            assert!(
                output.errors.iter().any(|error| {
                    error.kind == TypeErrorKind::BoundsNotSatisfied
                        && error.message.contains(missing)
                }),
                "{source}: missing {missing} must be refused: {:?}",
                output.errors
            );
        }
    }
}

#[test]
fn vec_unknown_iter_method_suggests_the_iterator() {
    for (call, expected_example) in [
        ("xs.enumerate()", "vec.iter().enumerate()"),
        ("xs.take(2)", "vec.iter().take(...)"),
    ] {
        let source = format!("fn main() {{ let xs = [1, 2, 3]; let _ = {call}; }}");
        let output = check_source_with_stdlib(&source);
        let err = output
            .errors
            .iter()
            .find(|error| error.kind == TypeErrorKind::UndefinedMethod)
            .expect("expected UndefinedMethod");
        assert!(
            err.suggestions.iter().any(|s| s.contains(expected_example)),
            "expected iterator hint `{expected_example}` in {:?}",
            err.suggestions
        );
        assert!(
            err.fixes.is_empty(),
            "prose hint must not produce code fixes"
        );
    }
}

#[test]
fn standalone_regex_literal_resolves_pattern_without_exposing_regex_module() {
    let literal_src = r#"fn check_regex() -> bool {
        let re = re"a+";
        re.is_match("aaa")
    }"#;
    let output = check_source(literal_src);
    assert!(
        output.errors.is_empty(),
        "standalone regex literal should typecheck without explicit import: {:#?}",
        output.errors
    );
    let re_start = literal_src.find("re\"a+\"").expect("regex literal offset");
    let re_span = re_start..re_start + "re\"a+\"".len();
    let re_ty = output
        .expr_types
        .get(&SpanKey::in_module(&re_span, 0))
        .expect("regex literal should have a recorded type");
    assert!(
        !re_ty.contains_error(),
        "regex literal must not produce Ty::Error: {re_ty:?}"
    );
    assert_eq!(re_ty.user_facing().to_string(), "std.text.regex.Pattern");
    let canonical_path = match re_ty {
        Ty::Named { head, .. } => head.nominal().map(|id| output.defs.path(id.declaration())),
        _ => None,
    };
    assert_eq!(canonical_path, Some("std.text.regex.Pattern"));

    let bare_call = check_source(
        r#"fn main() {
        let _re = regex.new("a+");
    }"#,
    );
    assert!(
        !bare_call.errors.is_empty(),
        "bare regex.new without `import std.text.regex;` must still fail"
    );

    let sibling_bare_call = check_source(
        r#"fn main() {
        let _lit = re"a+";
        let _re = regex.new("a+");
    }"#,
    );
    assert!(
        !sibling_bare_call.errors.is_empty(),
        "implicit embedded regex registration for `re\"...\"` must not expose bare `regex.new(...)`"
    );
}

#[test]
fn generator_send_survives_qualified_constructor_selection() {
    let source = r"
        import std.stream;
        fn main() {
            let f: fn(consume Generator<i64, ()>) -> Stream<i64> = stream.from_generator;
            let r = Rc.new(7);
            let out = f(gen { yield r.get(); });
            out.close();
        }";
    let output = check_source_with_stdlib(source);
    let [error] = output.errors.as_slice() else {
        panic!("{:?}", output.errors)
    };
    assert_eq!(error.kind, TypeErrorKind::InvalidSend);
    assert_eq!(&source[error.span.clone()], "stream.from_generator");
    assert!(
        error
            .message
            .contains("written `Generator` type is local-only"),
        "{error:?}"
    );
}

#[test]
fn generator_stream_checks_the_producer_before_erasing_it() {
    let written = include_str!(
        "../../../../../tests/core-acceptance/cases/generator-stream-written-reject.hew"
    );
    let local =
        include_str!("../../../../../tests/core-acceptance/cases/generator-stream-local.hew");
    for (source, argument, reason) in [
        (written, "g", "written `Generator` type is local-only"),
        (local, "gen { yield local.get(); }", "captured `Rc<i64>`"),
    ] {
        let errors = check_source_with_stdlib(source).errors;
        assert_eq!(errors.len(), 1, "{errors:?}");
        let error = &errors[0];
        assert_eq!(error.kind, TypeErrorKind::InvalidSend);
        assert_eq!(&source[error.span.clone()], argument);
        assert!(error.message.contains(reason), "{error:?}");
    }
}

#[test]
fn a_type_that_cannot_be_a_key_is_reported_once_for_each_collection() {
    let output = check_source(
        r"
fn size(set: HashSet<fn(i64) -> i64>) -> i64 { set.len() }
fn main() {
    let first: HashSet<fn(i64) -> i64> = HashSet.new();
    let _ = size(first);
    let map: HashMap<fn(i64) -> i64, i64> = HashMap.new();
    let _ = map.len();
}
",
    );
    let messages: Vec<_> = output.errors.iter().map(|e| e.message.as_str()).collect();
    assert_eq!(
        messages,
        [
            "`fn(i64) -> i64` cannot be an element of a `HashSet`: it does not implement `Hash` or `Eq`",
            "`fn(i64) -> i64` cannot be a `HashMap` key: it does not implement `Hash` or `Eq`",
        ]
    );
}
