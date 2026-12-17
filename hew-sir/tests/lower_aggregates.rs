#[path = "support/checked.rs"]
mod checked;

use hew_hir::{lower_program_host_target, ResolutionCtx};
use hew_sir::{
    lower_module, verify_module, AggregateShapeRef, BoundaryDecision, CallResult, SemOpKind,
    SemParamPassing, SemTerminator, SirLoweringStatus,
};
use hew_types::{module_registry::ModuleRegistry, Checker};

fn lower_source(source: &str) -> hew_sir::LoweredModule {
    let parsed = hew_parser::parse(source);
    assert!(
        parsed.errors.is_empty(),
        "parse errors: {:#?}",
        parsed.errors
    );
    let mut checker = Checker::new(ModuleRegistry::new(Vec::new()));
    let facts = checker.check_program(&parsed.program);
    assert!(facts.errors.is_empty(), "type errors: {:#?}", facts.errors);
    let hir = lower_program_host_target(&parsed.program, &facts, &ResolutionCtx);
    assert!(
        hir.diagnostics.is_empty(),
        "HIR errors: {:#?}",
        hir.diagnostics
    );
    lower_module(&hir.module, &facts)
}

fn assert_main_lowered(lowered: &hew_sir::LoweredModule) {
    assert!(
        matches!(
            lowered.statuses.iter().find(|status| status.name == "main"),
            Some(status) if matches!(status.status, SirLoweringStatus::Lowered)
        ),
        "main must lower: {:#?}",
        lowered.statuses
    );
    assert!(
        verify_module(&lowered.module).is_empty(),
        "aggregate source must produce verified SIR: {:#?}",
        verify_module(&lowered.module)
    );
}

#[test]
fn pattern_guard_can_replace_a_sibling_but_not_its_borrowed_field() {
    let mut lowered = lower_source(
        r"#[resource]
type Ticket {
    id: i64;
}

impl Ticket {
    fn close(consume self) {}
}

type Pair {
    first: Ticket;
    second: Ticket;
}

fn main() {
    var pair = Pair { first: Ticket { id: 1 }, second: Ticket { id: 2 } };
    match pair {
        Pair { first: ticket, .. } if {
            pair.second = Ticket { id: 3 };
            true
        } => ticket.close(),
        _ => {}
    }
}
",
    );
    assert_main_lowered(&lowered);
    let main = lowered
        .module
        .functions
        .iter_mut()
        .find(|function| lowered.module.defs.path(function.declaration) == "main")
        .unwrap();
    let borrowed = main
        .blocks
        .iter()
        .flat_map(hew_sir::SemBlock::operations)
        .find_map(|op| match op.kind {
            SemOpKind::LoadBorrow { place } => Some(place),
            _ => None,
        })
        .expect("the guard borrows the selected affine field");
    let replacement = main
        .blocks
        .iter_mut()
        .flat_map(hew_sir::SemBlock::operations_mut)
        .find_map(|op| match &mut op.kind {
            SemOpKind::StoreAssign { place, .. } => Some(place),
            _ => None,
        })
        .expect("the guard replaces a sibling");
    *replacement = borrowed;
    assert!(
        verify_module(&lowered.module)
            .iter()
            .any(|diagnostic| matches!(
                &diagnostic.kind,
                hew_sir::SirDiagnosticKind::PlaceLifetime { place, reason, .. }
                    if *place == borrowed && reason.contains("dependent borrow is live")
            )),
        "overwriting the borrowed field must remain invalid"
    );
}

#[test]
fn owned_tuple_construction_and_repeated_borrows_are_explicit() {
    let lowered = lower_source(
        r#"
        fn keep_text(value: string) {}
        fn keep_bytes(value: bytes) {}

        fn main() {
            let original = "original";
            let pair = (original, b"A");
            keep_text(original);
            keep_text(pair.0);
            keep_text(pair.0);
            keep_bytes(pair.1);
        }
        "#,
    );
    assert_main_lowered(&lowered);

    let main = lowered
        .module
        .functions
        .iter()
        .find(|function| lowered.module.defs.path(function.declaration) == "main")
        .expect("main must have a body");
    assert!(main
        .blocks
        .iter()
        .flat_map(hew_sir::SemBlock::operations)
        .any(|op| {
            matches!(
                op.kind,
                SemOpKind::AggregateMake {
                    shape: AggregateShapeRef::Tuple,
                    ..
                }
            )
        }));
    let plan = hew_sir::place_plan(
        &lowered.module.defs,
        main,
        &lowered.module.aggregate_shapes,
        &lowered.module.type_facts,
    )
    .unwrap();
    let fields: Vec<_> = main
        .blocks
        .iter()
        .flat_map(hew_sir::SemBlock::operations)
        .filter_map(|op| match &op.kind {
            SemOpKind::LoadBorrow { place } => {
                let projection = plan.projection(*place).unwrap();
                if projection.path.is_empty() {
                    return None;
                }
                assert_eq!(projection.path.len(), 1);
                assert_eq!(projection.path[0].shape, AggregateShapeRef::Tuple);
                assert_eq!(op.results[0].own, hew_sir::OwnKind::Guaranteed);
                Some((projection.root, projection.path[0].field))
            }
            _ => None,
        })
        .collect();
    assert_eq!(
        fields.iter().map(|(_, field)| *field).collect::<Vec<_>>(),
        [0, 0, 1]
    );
    assert!(
        fields.iter().all(|(root, _)| *root == fields[0].0),
        "repeated reads borrow the same tuple owner"
    );
}

#[test]
#[expect(
    clippy::too_many_lines,
    reason = "verifies record field declaration order and copy/borrow place plan together"
)]
fn owned_record_shape_and_field_order_are_exact() {
    let lowered = lower_source(
        r#"type Packet {
    label: string;
    payload: bytes;
}

fn keep_text(value: string) {}

fn keep_bytes(value: bytes) {}

fn main() {
    let original_label = "label";
    let original_payload = b"A";
    let packet = Packet { payload: original_payload, label: original_label };
    let packet_copy = packet;
    keep_text(original_label);
    keep_bytes(original_payload);
    keep_text(packet.label);
    keep_text(packet.label);
    keep_bytes(packet.payload);
    keep_text(packet_copy.label);
}
"#,
    );
    assert_main_lowered(&lowered);

    // Name the shape this source demands rather than indexing the table.
    let module = &lowered.module;
    let packets: Vec<_> = module
        .aggregate_shapes
        .iter()
        .filter(|shape| {
            shape.instance.as_ref().is_some_and(|instance| {
                module.defs.path(instance.nominal.declaration()) == "Packet"
            })
        })
        .collect();
    let [shape] = packets.as_slice() else {
        panic!("one demanded record type must publish exactly one shape")
    };
    assert_eq!(
        shape
            .fields
            .iter()
            .map(|field| field.name.as_str())
            .collect::<Vec<_>>(),
        ["label", "payload"],
        "the descriptor must retain declaration order, not initializer order"
    );
    let main = lowered
        .module
        .functions
        .iter()
        .find(|f| lowered.module.defs.path(f.declaration) == "main")
        .unwrap();
    let plan = hew_sir::place_plan(
        &lowered.module.defs,
        main,
        &lowered.module.aggregate_shapes,
        &lowered.module.type_facts,
    )
    .unwrap();
    let fields: Vec<_> = main
        .blocks
        .iter()
        .flat_map(hew_sir::SemBlock::operations)
        .filter_map(|op| match &op.kind {
            SemOpKind::LoadBorrow { place } => {
                let projection = plan.projection(*place).unwrap();
                if projection.path.is_empty() {
                    return None;
                }
                assert_eq!(projection.path.len(), 1);
                assert_eq!(
                    projection.path[0].shape,
                    AggregateShapeRef::Record(shape.id)
                );
                Some((projection.root, projection.path[0].field))
            }
            _ => None,
        })
        .collect();
    assert_eq!(
        fields.iter().map(|(_, field)| *field).collect::<Vec<_>>(),
        [0, 0, 1, 0]
    );
    assert_eq!(fields[0].0, fields[1].0);
    assert_eq!(fields[0].0, fields[2].0);
    assert_ne!(
        fields[0].0, fields[3].0,
        "the copied record must have an independent owner"
    );
    assert!(
        lowered.module.functions.iter().any(|function| {
            function
                .blocks
                .iter()
                .flat_map(hew_sir::SemBlock::operations)
                .any(|op| {
                    matches!(op.kind, SemOpKind::LoadCopy { .. })
                        && op.results.first().is_some_and(|result| {
                            result.ty == shape.aggregate_ty && result.own == hew_sir::OwnKind::Owned
                        })
                })
        }),
        "an ordinary aggregate binding alias must be one explicit whole-value copy"
    );
}

#[test]
fn owned_projection_refuses_a_missing_clone_recipe() {
    let mut lowered = lower_source(
        r#"type Packet {
    label: string;
}

fn keep_text(value: string) {}

fn main() {
    let packet = Packet { label: "label" };
    let label = packet.label;
    keep_text(label);
}
"#,
    );
    let projection = lowered
        .module
        .functions
        .iter()
        .flat_map(|function| &function.blocks)
        .flat_map(hew_sir::SemBlock::operations)
        .find(|op| matches!(op.kind, SemOpKind::LoadCopy { .. }))
        .expect("source must produce an aggregate projection")
        .id;
    lowered
        .module
        .type_facts
        .get_mut(&hew_types::TypeInstanceKey(hew_types::ResolvedTy::String))
        .expect("checker must publish string facts")
        .clone = hew_types::CloneKind::None;

    assert!(verify_module(&lowered.module).iter().any(|diagnostic| {
        matches!(
            &diagnostic.kind,
            hew_sir::SirDiagnosticKind::InvalidOperation { op, reason }
                if *op == projection && reason.contains("has no copy operation")
        )
    }));
}

#[test]
fn aggregate_call_borrows_caller_and_returns_an_independent_owner() {
    let lowered = lower_source(
        r#"type Packet {
    label: string;
    payload: bytes;
}

fn echo(value: Packet) -> Packet {
    value
}

fn unused(value: Packet) -> Packet {
    value
}

fn keep_text(value: string) {}

fn main() {
    let original = Packet { label: "label", payload: b"A" };
    let returned = echo(original);
    keep_text(original.label);
    keep_text(returned.label);
}
"#,
    );
    assert_main_lowered(&lowered);

    let echo = lowered
        .module
        .callables
        .iter()
        .find(|callable| lowered.module.defs.path(callable.declaration) == "echo")
        .expect("echo must have an exact callable header");
    assert_eq!(echo.signature.params[0].passing, SemParamPassing::Borrow);
    assert_eq!(
        echo.signature.return_ty,
        lowered.module.aggregate_shapes[0].aggregate_ty
    );
    let echo_body = lowered
        .module
        .functions
        .iter()
        .find(|function| function.callable == echo.id)
        .expect("echo must have a demanded body");
    assert!(echo_body
        .blocks
        .iter()
        .flat_map(hew_sir::SemBlock::operations)
        .any(|op| {
            matches!(op.kind, SemOpKind::CopyValue { .. })
                && op.results.first().is_some_and(|result| {
                    result.ty == echo.signature.return_ty && result.own == hew_sir::OwnKind::Owned
                })
        }));

    let main = lowered
        .module
        .functions
        .iter()
        .find(|function| lowered.module.defs.path(function.declaration) == "main")
        .expect("main must have a body");
    assert!(main.blocks.iter().any(|block| {
        matches!(
            &block.terminator,
            SemTerminator::Call {
                args,
                result: CallResult::Value(result),
                ..
            } if args.len() == 1
                && args[0].decision == BoundaryDecision::Borrow
                && result.ty == echo.signature.return_ty
                && result.own == hew_sir::OwnKind::Owned
        )
    }));

    assert!(matches!(
        lowered
            .statuses
            .iter()
            .find(|status| status.name == "unused")
            .map(|status| &status.status),
        Some(SirLoweringStatus::NotReached)
    ));

    let mut missing_shape = lowered.module.clone();
    missing_shape.aggregate_shapes.clear();
    assert!(verify_module(&missing_shape).iter().any(|diagnostic| {
        matches!(
            &diagnostic.kind,
            hew_sir::SirDiagnosticKind::InvalidCallable { callable, reason }
                if *callable == echo.id
                    && reason.contains("outside the owned-call SIR surface")
        )
    }));
}

#[test]
fn aggregate_patterns_read_named_fields_and_preserve_siblings() {
    let lowered = lower_source(
        r#"type Packet {
    label: string;
    payload: bytes;
}

fn make_packet() -> Packet {
    Packet { label: "label", payload: b"payload" }
}

fn keep_text(value: string) {}

fn keep_bytes(value: bytes) {}

fn main() {
    let original = make_packet();
    let { label, payload } = original;
    keep_text(original.label);
    keep_text(label);
    keep_bytes(payload);
    let nested = (("nested", b"inner"), b"outer");
    let ((nested_label, nested_payload), outer_payload) = nested;
    let original_inner = nested.0;
    keep_text(original_inner.0);
    keep_text(nested_label);
    keep_bytes(nested_payload);
    keep_bytes(outer_payload);
    let ignored = ("kept", b"discarded");
    let (kept, _) = ignored;
    keep_text(kept);
}
"#,
    );
    assert_main_lowered(&lowered);

    let main = lowered
        .module
        .functions
        .iter()
        .find(|function| lowered.module.defs.path(function.declaration) == "main")
        .expect("main must have a body");
    let field_reads = main
        .blocks
        .iter()
        .flat_map(hew_sir::SemBlock::operations)
        .filter(|operation| match operation.kind {
            SemOpKind::LoadCopy { place } => matches!(
                main.places[place.0 as usize].origin,
                hew_sir::PlaceOrigin::Aggregate { .. }
            ),
            _ => false,
        })
        .collect::<Vec<_>>();
    assert!(
        !field_reads.is_empty(),
        "named fields must be copied from their places"
    );
    assert!(
        main.blocks
            .iter()
            .flat_map(hew_sir::SemBlock::operations)
            .all(|operation| !matches!(operation.kind, SemOpKind::Destructure { .. })),
        "a place destructure must preserve independently readable fields"
    );
}

#[test]
fn aggregate_destructure_refuses_a_result_outside_the_exact_shape() {
    let mut lowered = lower_source(
        r#"type Packet {
    label: string;
    payload: bytes;
}

fn main() {
    let { label, payload } = Packet { label: "label", payload: b"payload" };
}
"#,
    );
    let destructure = lowered
        .module
        .functions
        .iter_mut()
        .flat_map(|function| &mut function.blocks)
        .flat_map(hew_sir::SemBlock::operations_mut)
        .find(|operation| matches!(operation.kind, SemOpKind::Destructure { .. }))
        .expect("source must produce an aggregate destructure");
    let operation = destructure.id;
    destructure.results[0].ty = hew_types::ResolvedTy::I64;

    assert!(verify_module(&lowered.module).iter().any(|diagnostic| {
        matches!(
            &diagnostic.kind,
            hew_sir::SirDiagnosticKind::InvalidOperation { op, reason }
                if *op == operation
                    && reason.contains("aggregate.destructure result 0")
                    && reason.contains("expected `string`")
        )
    }));
}

#[test]
#[allow(
    clippy::too_many_lines,
    reason = "keep the nested source and both runtime cleanup edges in one proof"
)]
fn nested_record_and_tuple_argument_loans_close_on_both_runtime_edges() {
    let lowered = lower_source(
        r#"type Inner {
    items: Vec<string>;
}

type Outer {
    pair: (Inner, string);
}

fn main() -> i64 {
    let outer = Outer { pair: (Inner { items: ["first"] }, "sibling") };
    outer.pair.0.items[0].len()
}
"#,
    );
    assert_main_lowered(&lowered);
    let main = lowered
        .module
        .functions
        .iter()
        .find(|f| lowered.module.defs.path(f.declaration) == "main")
        .unwrap();
    let loans: Vec<_> = main
        .blocks
        .iter()
        .flat_map(hew_sir::SemBlock::operations)
        .filter(|op| matches!(op.kind, SemOpKind::LoadBorrow { .. }))
        .map(|op| {
            assert_eq!(op.results[0].own, hew_sir::OwnKind::Guaranteed);
            op.results[0].id
        })
        .collect();
    assert_eq!(
        loans.len(),
        1,
        "the leaf borrows directly from its owning root"
    );
    let plan = hew_sir::place_plan(
        &lowered.module.defs,
        main,
        &lowered.module.aggregate_shapes,
        &lowered.module.type_facts,
    )
    .unwrap();
    let place = main
        .blocks
        .iter()
        .flat_map(hew_sir::SemBlock::operations)
        .find_map(|op| match &op.kind {
            SemOpKind::LoadBorrow { place } if op.results[0].id == loans[0] => Some(*place),
            _ => None,
        })
        .unwrap();
    let projection = plan.projection(place).unwrap();
    let owner = projection.root;
    assert_eq!(
        projection
            .path
            .iter()
            .map(|step| step.field)
            .collect::<Vec<_>>(),
        [0, 0, 0]
    );
    assert_eq!(projection.recipe.own, hew_sir::OwnKind::Owned);
    assert_eq!(
        plan.leaves(owner).unwrap().len(),
        2,
        "include the retained tuple sibling"
    );
    let (normal, fault) = main
        .blocks
        .iter()
        .find_map(|b| match &b.terminator {
            SemTerminator::RtCall {
                family: hew_types::RuntimeCallFamily::Vector(hew_types::VecValueOp::Index),
                normal,
                unwind: hew_sir::CallUnwind::Cleanup(fault),
                result: CallResult::Value(result),
                ..
            } => {
                assert_eq!(
                    result.own,
                    hew_sir::OwnKind::Owned,
                    "index still extracts an independent item"
                );
                Some((normal.target, fault.target))
            }
            _ => None,
        })
        .unwrap();
    for target in [normal, fault] {
        let block = main.blocks.iter().find(|b| b.id == target).unwrap();
        let ended: Vec<_> = block
            .ops
            .iter()
            .take(loans.len())
            .map(|op| match &op.kind {
                SemOpKind::EndBorrow { borrow } => borrow.value,
                other => panic!("loans must end before owner cleanup: {other:?}"),
            })
            .collect();
        assert_eq!(ended, loans.iter().rev().copied().collect::<Vec<_>>());
    }
}

#[test]
fn borrowed_temporary_fields_can_return_an_independent_owner() {
    let lowered = lower_source(
        r#"type Inner {
    text: string;
}

type Outer {
    inner: Inner;
}

fn make() -> Outer {
    Outer { inner: Inner { text: "kept" } }
}

fn echo(value: string) -> string {
    value
}

fn main() -> i64 {
    let kept = echo(make().inner.text);
    kept.len()
}
"#,
    );
    assert_main_lowered(&lowered);
    let main = lowered
        .module
        .functions
        .iter()
        .find(|f| lowered.module.defs.path(f.declaration) == "main")
        .unwrap();
    assert_eq!(
        main.blocks
            .iter()
            .flat_map(hew_sir::SemBlock::operations)
            .filter(|op| { matches!(op.kind, SemOpKind::AggregateProjectBorrow { .. }) })
            .count(),
        2
    );
    let echo = lowered
        .module
        .functions
        .iter()
        .find(|f| lowered.module.defs.path(f.declaration) == "echo")
        .unwrap();
    assert!(
        echo.blocks
            .iter()
            .flat_map(hew_sir::SemBlock::operations)
            .any(|op| {
                matches!(op.kind, SemOpKind::CopyValue { .. })
                    && op.results[0].own == hew_sir::OwnKind::Owned
            }),
        "the callee must copy the guaranteed parameter before returning it"
    );
}

#[test]
fn earlier_arguments_capture_owned_fields_only_before_later_writes() {
    // A later write requires a snapshot; a read that can only fault keeps
    // the earlier field and its loan available to failure cleanup.
    for (later, captures) in [
        (r#"{ holder.items = ["new"]; 0 }"#, true),
        ("indices[99]", false),
        ("indices[0] / zero", false),
    ] {
        let lowered = lower_source(&format!(
            r#"
            type Holder {{ items: Vec<string>; }}
            fn read(items: Vec<string>, index: i64) -> string {{ items[index] }}
            fn main() -> i64 {{
                var holder = Holder {{ items: ["old"] }};
                let indices = [0];
                let zero = 0;
                let kept = read(holder.items, {later});
                kept.len() + holder.items[0].len()
            }}
            "#,
        ));
        assert_main_lowered(&lowered);
        let read = lowered
            .module
            .callables
            .iter()
            .find(|c| lowered.module.defs.path(c.declaration) == "read")
            .unwrap();
        let main = lowered
            .module
            .functions
            .iter()
            .find(|f| lowered.module.defs.path(f.declaration) == "main")
            .unwrap();
        let captured = main
            .blocks
            .iter()
            .find_map(|b| match &b.terminator {
                SemTerminator::Call { callee, args, .. } if *callee == read.id => {
                    Some(args[0].operand.value)
                }
                _ => None,
            })
            .unwrap();
        assert_eq!(
            main.blocks
                .iter()
                .flat_map(hew_sir::SemBlock::operations)
                .any(|op| {
                    matches!(op.kind, SemOpKind::LoadCopy { .. })
                        && op.results[0].id == checked::source(main, captured)
                        && op.results[0].own == hew_sir::OwnKind::Owned
                }),
            captures,
            "`{later}`: only a later write requires a captured independent value"
        );
    }
}

#[test]
fn scalar_arguments_copy_the_exact_nested_leaf() {
    let lowered = lower_source(
        r#"type Inner {
    items: Vec<string>;
    count: i64;
}

type Outer {
    inner: Inner;
}

fn echo(value: i64) -> i64 {
    value
}

fn main() -> i64 {
    let outer = Outer { inner: Inner { items: ["kept"], count: 7 } };
    echo(outer.inner.count)
}
"#,
    );
    assert_main_lowered(&lowered);
    let main = lowered
        .module
        .functions
        .iter()
        .find(|f| lowered.module.defs.path(f.declaration) == "main")
        .unwrap();
    let operations: Vec<_> = main
        .blocks
        .iter()
        .flat_map(hew_sir::SemBlock::operations)
        .collect();
    let plan = hew_sir::place_plan(
        &lowered.module.defs,
        main,
        &lowered.module.aggregate_shapes,
        &lowered.module.type_facts,
    )
    .unwrap();
    let scalar = operations
        .iter()
        .find(|op| {
            matches!(op.kind, SemOpKind::LoadCopy { .. })
                && op.results[0].own == hew_sir::OwnKind::None
        })
        .unwrap();
    let SemOpKind::LoadCopy { place } = scalar.kind else {
        unreachable!()
    };
    let projection = plan.projection(place).unwrap();
    assert_eq!(
        projection
            .path
            .iter()
            .map(|step| step.field)
            .collect::<Vec<_>>(),
        [0, 1]
    );
    assert_eq!(projection.recipe.own, hew_sir::OwnKind::None);
    assert!(
        !operations
            .iter()
            .any(|op| matches!(op.kind, SemOpKind::LoadBorrow { .. })),
        "reading a scalar leaf needs no intermediate owner loan"
    );
    assert!(
        operations.iter().any(|op| {
            matches!(op.kind, SemOpKind::LoadCopy { .. })
                && op.results[0].own == hew_sir::OwnKind::None
                && op.results[0].ty == hew_types::ResolvedTy::I64
        }),
        "the scalar field is still an independent bit copy"
    );
}

#[test]
fn runtime_read_keeps_bindings_replaced_by_index_evaluation() {
    let lowered = lower_source(
        r#"type Holder {
    items: Vec<string>;
}

fn main() -> i64 {
    var holder = Holder { items: ["old"] };
    let kept = holder.items[{
        holder.items = ["new"];
        0
    }];
    kept.len() + holder.items[0].len()
}
"#,
    );
    assert_main_lowered(&lowered);
    let main = lowered
        .module
        .functions
        .iter()
        .find(|f| lowered.module.defs.path(f.declaration) == "main")
        .unwrap();
    assert!(
        main.blocks
            .iter()
            .flat_map(hew_sir::SemBlock::operations)
            .any(|op| {
                matches!(op.kind, SemOpKind::LoadCopy { .. })
                    && op.results[0].own == hew_sir::OwnKind::Owned
            }),
        "the receiver must be captured before the index expression replaces it"
    );
}

fn function<'a>(lowered: &'a hew_sir::LoweredModule, name: &str) -> &'a hew_sir::SemFunction {
    lowered
        .module
        .functions
        .iter()
        .find(|function| lowered.module.defs.path(function.declaration) == name)
        .unwrap_or_else(|| panic!("`{name}` must have a body"))
}

fn count_ops(function: &hew_sir::SemFunction, matches: impl Fn(&SemOpKind) -> bool) -> usize {
    function
        .blocks
        .iter()
        .flat_map(hew_sir::SemBlock::operations)
        .filter(|op| matches(&op.kind))
        .count()
}

#[test]
fn functional_update_copies_carried_fields_from_a_live_base() {
    let lowered = lower_source(
        r#"type Holder {
    items: Vec<i64>;
    tag: string;
    count: i64;
}

fn keep(value: Holder) {}

fn main() {
    var seed: Vec<i64> = Vec.new();
    let base = Holder { items: seed, tag: "base", count: 1 };
    let retagged = Holder { ..base, tag: "retagged" };
    let refilled = Holder { ..base, count: 2 };
    keep(retagged);
    keep(refilled);
    keep(base);
}
"#,
    );
    assert_main_lowered(&lowered);
    let main = function(&lowered, "main");
    assert_eq!(
        count_ops(main, |kind| matches!(
            kind,
            SemOpKind::AggregateProjectCopy { .. }
        )),
        4,
        "each carried field is one independent copy"
    );
    assert_eq!(
        count_ops(main, |kind| matches!(kind, SemOpKind::Destructure { .. })),
        0,
        "a live base is read, never consumed"
    );
}

#[test]
fn functional_update_consumes_a_temporary_and_a_non_copyable_base() {
    let lowered = lower_source(
        r#"type Job {
    name: string;
    run: fn() -> string;
}

fn make() -> Job {
    Job { name: "made", run: || -> string {
        "answer"
    } }
}

fn keep(value: Job) {}

fn main() {
    let first = Job { ..make(), name: "first" };
    let seed = make();
    let second = Job { ..seed, name: "second" };
    keep(first);
    keep(second);
}
"#,
    );
    assert_main_lowered(&lowered);
    let main = function(&lowered, "main");
    assert_eq!(
        count_ops(main, |kind| matches!(kind, SemOpKind::Destructure { .. })),
        2,
        "the temporary and the non-copyable binding are both destructured"
    );
    assert_eq!(
        count_ops(main, |kind| matches!(
            kind,
            SemOpKind::AggregateProjectCopy { .. }
        )),
        0,
        "a consumed base transfers its carried fields"
    );
    assert!(
        count_ops(main, |kind| matches!(kind, SemOpKind::DestroyValue { .. })) >= 2,
        "each overridden owned field is destroyed at the construction site"
    );
}

#[test]
fn functional_update_refuses_to_transfer_a_non_copyable_field_from_a_borrowed_base() {
    let lowered = lower_source(
        r#"type Job {
    name: string;
    run: fn() -> string;
}

fn make() -> Job {
    Job { name: "made", run: || -> string {
        "answer"
    } }
}

fn renamed(job: Job) -> Job {
    Job { ..job, name: "renamed" }
}

fn keep(value: Job) {}

fn main() {
    let job = make();
    keep(renamed(job));
}
"#,
    );
    let status = lowered
        .statuses
        .iter()
        .find(|status| status.name == "renamed")
        .expect("renamed has a lowering status");
    assert!(
        matches!(
            &status.status,
            SirLoweringStatus::Failed { reason, .. } if reason.to_string().contains("E_OWN_CONSUME_BORROWED")
        ),
        "a borrowed base cannot give up its closure field: {:#?}",
        status.status
    );
}
