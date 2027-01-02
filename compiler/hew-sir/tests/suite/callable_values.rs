use hew_hir::{lower_program_host_target, ResolutionCtx};
use hew_sir::{lower_module, verify_module, BoundaryDecision, SemModule, SemOpKind, SemTerminator};
use hew_types::{module_registry::ModuleRegistry, Checker};

fn lower_unverified(source: &str) -> SemModule {
    let parsed = hew_parser::parse(source);
    assert!(parsed.errors.is_empty(), "{:?}", parsed.errors);
    let mut checker = Checker::new(ModuleRegistry::new(Vec::new()));
    let facts = checker.check_program(&parsed.program);
    assert!(facts.errors.is_empty(), "{:?}", facts.errors);
    let hir = lower_program_host_target(&parsed.program, &facts, &ResolutionCtx);
    assert!(hir.diagnostics.is_empty(), "{:?}", hir.diagnostics);
    let lowered = lower_module(&hir.module, &facts);
    assert!(
        lowered.statuses.iter().any(|status| status.name == "main"
            && matches!(status.status, hew_sir::SirLoweringStatus::Lowered)),
        "{:?}",
        lowered.statuses
    );
    assert!(
        lowered
            .callable_statuses
            .iter()
            .all(|(_, status)| !matches!(status, hew_sir::SirLoweringStatus::Failed { .. })),
        "{:?}",
        lowered.callable_statuses
    );
    lowered.module
}

fn lower_source(source: &str) -> SemModule {
    let module = lower_unverified(source);
    let diagnostics = verify_module(&module);
    assert!(
        diagnostics.is_empty(),
        "{diagnostics:?}\n{}",
        hew_sir::dump_sir(&module)
    );
    module
}

#[test]
fn deferred_callback_copy_uses_the_actual_argument_release_effect() {
    let program = |body: &str| {
        format!(
            "fn apply(f: fn[clone]() -> i64) -> i64 {{ let copy = f; copy() }}
             fn callback() -> i64 {{ {body} }}
             fn main() {{ defer println(apply(callback)); }}"
        )
    };
    lower_source(&program("42"));
    let waiting = lower_unverified(&program("sleep(1ms); 42"));
    assert!(verify_module(&waiting).iter().any(|diagnostic| {
        matches!(
            diagnostic.kind,
            hew_sir::SirDiagnosticKind::InvalidTerminator { .. }
        )
    }));
}

#[test]
fn defer_verifies_the_body_reached_through_a_callback_parameter() {
    let mut module = lower_source(
        "fn apply(f: fn(i64) -> i64) -> i64 { f(2) }
         fn delayed(x: i64) -> i64 { sleep(1ms); x }
         fn main() { defer println(apply(|x| x + 1)); println(delayed(0)); }",
    );
    let callable = |name: &str| {
        module
            .functions
            .iter()
            .find(|f| module.defs.name(f.declaration).as_str() == name)
            .unwrap()
            .callable
    };
    let (delayed, main) = (callable("delayed"), callable("main"));
    let apply = module
        .functions
        .iter_mut()
        .find(|f| module.defs.name(f.declaration).as_str() == "apply")
        .unwrap();
    let targets = apply
        .blocks
        .iter_mut()
        .find_map(|block| match &mut block.terminator {
            SemTerminator::IndirectCall { targets, .. } => Some(targets),
            _ => None,
        })
        .unwrap();
    targets.known.push(delayed);
    // The unchanged module verifies; once `apply` may reach a suspending body,
    // the deferred call in `main` is refused.
    assert!(verify_module(&module)
        .iter()
        .any(|d| d.callable == Some(main)
            && matches!(d.kind, hew_sir::SirDiagnosticKind::InvalidTerminator { .. })));
}

#[test]
fn function_values_demand_their_bodies_and_share_indirect_call_cleanup() {
    let module = lower_source(
        r"
        fn increment(value: i64) -> i64 { value + 1 }
        fn unrelated(value: i64) -> i64 { value - 1 }
        fn apply(callback: fn(i64) -> i64, value: i64) -> i64 { callback(callback(value)) }
        fn factory() -> fn(i64) -> i64 { increment }
        fn main() -> i64 {
            let selected = increment;
            let erased: fn(i64) -> i64 = selected;
            let returned = factory();
            apply(erased, returned(40))
        }
    ",
    );
    assert!(module
        .functions
        .iter()
        .any(|function| module.defs.path(function.declaration) == "increment"));
    assert!(!module
        .functions
        .iter()
        .any(|function| module.defs.path(function.declaration) == "unrelated"));
    assert!(module
        .functions
        .iter()
        .flat_map(|function| &function.blocks)
        .flat_map(hew_sir::SemBlock::operations)
        .any(|operation| matches!(operation.kind, SemOpKind::FunctionMake { .. })));
    assert!(module
        .functions
        .iter()
        .flat_map(|function| &function.blocks)
        .flat_map(hew_sir::SemBlock::operations)
        .any(|operation| matches!(operation.kind, SemOpKind::CallableCoerce { .. })));
    assert!(module.functions.iter().flat_map(|function| &function.blocks)
        .any(|block| matches!(&block.terminator, SemTerminator::IndirectCall { callee, .. } if callee.decision == BoundaryDecision::Borrow)));
}

#[test]
fn call_once_erasure_consumes_the_receiver_on_both_continuations() {
    let module = lower_source(
        r"
        fn ticket() -> i64 { 7 }
        fn main() -> i64 {
            let invoke: fn[once]() -> i64 = ticket;
            invoke()
        }
    ",
    );
    assert!(module.functions.iter().flat_map(|function| &function.blocks)
        .any(|block| matches!(&block.terminator, SemTerminator::IndirectCall { callee, .. } if callee.decision == BoundaryDecision::Move)));
}

#[test]
fn captured_snapshots_and_escaped_environments_have_exact_body_instances() {
    let module = lower_source(
        r#"
        fn heading() -> fn() -> string {
            var text = "Draft";
            let read = || text;
            text = "Published";
            read
        }
        fn main() -> i64 {
            let read = heading();
            println(read());
            println(read());
            let amount = 40;
            let add = |value: i64| value + amount;
            add(2)
        }
    "#,
    );
    assert_eq!(module.closures.len(), 2);
    for closure in &module.closures {
        let body = module
            .functions
            .iter()
            .find(|body| body.callable == closure.entries[0].body)
            .unwrap();
        assert_eq!(body.places.len(), closure.fields.len());
        assert!(body
            .blocks
            .iter()
            .flat_map(hew_sir::SemBlock::operations)
            .any(|operation| matches!(operation.kind, SemOpKind::LoadCopy { .. })));
    }
}

#[test]
fn copied_private_counter_uses_mutable_receiver_and_capture_storage() {
    let module = lower_source(
        r"
        fn make_counter(start: i64) -> fn[var, clone]() -> i64 {
            let count = start;
            || { count = count + 1; count }
        }
        fn main() -> i64 {
            var first = make_counter(10);
            println(first());
            var second = first;
            println(first());
            println(first());
            second()
        }
    ",
    );
    assert!(module
        .functions
        .iter()
        .flat_map(|function| &function.blocks)
        .flat_map(hew_sir::SemBlock::operations)
        .any(|op| matches!(op.kind, SemOpKind::StoreAssign { .. })));
    assert!(module.functions.iter().flat_map(|function| &function.blocks)
        .any(|block| matches!(&block.terminator, SemTerminator::IndirectCall { callee, .. } if callee.decision == BoundaryDecision::BorrowMut)));
}

#[test]
fn nested_owned_closure_can_outlive_the_environment_that_created_it() {
    let module = lower_source(
        r#"
        fn factory() -> fn() -> fn() -> string {
            let word = "Ready";
            || { let local = word; || local }
        }
        fn main() -> i64 {
            let outer = factory();
            let inner = outer();
            println(inner());
            0
        }
    "#,
    );
    assert_eq!(module.closures.len(), 2);
    assert_eq!(
        module.closures[1].instance.enclosing,
        module.closures[0].entries[0].body
    );
}

#[test]
fn consuming_capture_is_taken_before_invocation_and_environment_cleanup() {
    let module = lower_source(
        r"
        fn answer() -> i64 { 42 }
        fn main() -> i64 {
            let callback: fn[once]() -> i64 = answer;
            let outer = move || callback();
            outer()
        }
    ",
    );
    let closure = &module.closures[0];
    let body = module
        .functions
        .iter()
        .find(|function| function.callable == closure.entries[0].body)
        .unwrap();
    assert_eq!(body.params[0].own, hew_sir::OwnKind::Owned);
    assert!(body
        .blocks
        .iter()
        .flat_map(hew_sir::SemBlock::operations)
        .any(|op| matches!(op.kind, SemOpKind::LoadTake { .. })));
}

#[test]
fn captured_receiver_loan_ends_when_argument_evaluation_faults() {
    lower_source(
        r"
        fn increment(value: i64) -> i64 { value + 1 }
        fn main() -> i64 {
            let callback = increment;
            let outer = move |divisor: i64| callback(100 / divisor);
            outer(0)
        }
    ",
    );
}

#[test]
fn remaining_capture_can_be_borrowed_after_another_capture_is_consumed() {
    lower_source(
        r"
        fn answer() -> i64 { 41 }
        fn increment(value: i64) -> i64 { value + 1 }
        fn main() -> i64 {
            let once: fn[once]() -> i64 = answer;
            let read = increment;
            let outer = move || { let value = once(); read(value) };
            outer()
        }
    ",
    );
}

#[test]
fn callable_captures_compose_with_conditional_result_and_optional_payloads() {
    for body in [
        "if flag { .Ok(.Some(|| { count = count + 1; count })) } else { .Ok(.None) }",
        "match flag { true => .Ok(.Some(|| { count = count + 1; count })), false => .Ok(.None), }",
        "match flag { selected if selected => .Ok(.Some(|| { count = count + 1; count })), _ => .Ok(.None), }",
    ] {
        lower_source(&format!(r"
            fn choose(flag: bool) -> Result<Option<fn[var, clone]() -> i64>, string> {{
                let count: i64 = 0;
                {body}
            }}
            fn main() -> i64 {{
                match choose(true) {{
                    .Ok(.Some(callback)) => {{ var counter = callback; counter() }}
                    _ => 0,
                }}
            }}
        "));
    }
}

#[test]
fn callable_values_coerce_in_records_and_explicit_clone_preserves_capabilities() {
    lower_source(
        r"type Holder {
    callback: fn[clone](i64) -> i64;
}

fn increment(value: i64) -> i64 {
    value + 1
}

fn main() -> i64 {
    let holder = Holder { callback: increment };
    let copied = clone holder.callback;
    copied(41)
}
",
    );
}

#[test]
fn mutable_callable_field_invocation_borrows_the_stored_environment() {
    let module = lower_source(
        r"type Holder {
    next: fn[var, clone]() -> i64;
}

fn main() -> i64 {
    let count = 0;
    var holder = Holder { next: || {
        count = count + 1;
        count
    } };
    println(holder.next());
    holder.next()
}
",
    );
    let main = module
        .functions
        .iter()
        .find(|function| module.defs.path(function.declaration) == "main")
        .unwrap();
    let plan = hew_sir::place_plan(
        &module.defs,
        main,
        &module.aggregate_shapes,
        &module.type_facts,
    )
    .unwrap();
    let mut receivers = Vec::new();
    for block in &main.blocks {
        if let SemTerminator::IndirectCall { callee, .. } = &block.terminator {
            assert_eq!(callee.decision, hew_sir::BoundaryDecision::BorrowMut);
            let borrow = main
                .blocks
                .iter()
                .flat_map(hew_sir::SemBlock::operations)
                .find(|op| {
                    op.results
                        .iter()
                        .any(|value| value.id == callee.operand.value)
                })
                .expect("stored receiver loan");
            let SemOpKind::LoadBorrow { place } = &borrow.kind else {
                panic!("mutable field call must borrow its stored owner");
            };
            let projection = plan.projection(*place).unwrap();
            let hew_sir::OwnerRoot::Local(root) = projection.root else {
                panic!("holder must own local storage")
            };
            assert!(main.bindings.iter().any(|binding| binding.name == "holder"
                && binding.target == hew_sir::BindingTarget::Place(root)));
            assert_eq!(projection.path.len(), 1);
            assert_eq!(projection.path[0].field, 0);
            receivers.push(*place);
        }
    }
    assert_eq!(receivers.len(), 2);
    assert_eq!(receivers[0], receivers[1]);
}

/// A value and an operation identity unused anywhere in `function`.
fn fresh_ids(function: &hew_sir::SemFunction) -> (hew_sir::ValueId, hew_sir::OpId) {
    let value = function
        .params
        .iter()
        .map(|param| param.value.0)
        .chain(function.blocks.iter().flat_map(|block| {
            block.args.iter().map(|arg| arg.value.0).chain(
                block
                    .operations()
                    .flat_map(|op| op.results.iter().map(|result| result.id.0)),
            )
        }))
        .max()
        .unwrap();
    let op = function
        .blocks
        .iter()
        .flat_map(|block| block.operations().map(|op| op.id.0))
        .max()
        .unwrap();
    (hew_sir::ValueId(value + 1_000), hew_sir::OpId(op + 1_000))
}

/// The verifier's diagnostics for `module` must be exactly one, for `reason`.
fn only_diagnostic_is(module: &SemModule, reason: &str) {
    let found: Vec<String> = verify_module(module)
        .iter()
        .map(|diagnostic| format!("{diagnostic:?}"))
        .collect();
    assert!(
        found.len() == 1 && found[0].contains(reason),
        "expected only `{reason}`, found {found:#?}\n{}",
        hew_sir::dump_sir(module)
    );
}

const PREPARED_MUTATION: &str = "prepared mutable call differs from its checked receiver contract";

/// A bit-copy record whose `var self` method is raced in a `select`. The
/// prepared mutable call borrows `h.count` in place; a copy of it would take
/// the step and leave the stored count unchanged.
const COUNTING_SELECT: &str = r"type Count {
    n: i64;
}

impl Count {
    fn step_later(var self) -> i64 {
        let amount = fork {
            1
        };
        self.n = self.n + await amount;
        self.n
    }
}

type Holder {
    count: Count;
}

fn main() -> i64 {
    var h = Holder { count: Count { n: 0 } };
    let picked = select {
        n from h.count.step_later() => n,
    };
    picked + h.count.n
}
";

/// The place loan the prepared mutable call in `main` borrows its receiver
/// from, located so a test can replace how that receiver is produced.
struct ReceiverLoan<'m> {
    function: &'m mut hew_sir::SemFunction,
    block: usize,
    op: usize,
}

impl<'m> ReceiverLoan<'m> {
    fn find(module: &'m mut SemModule) -> Self {
        let function = module
            .functions
            .iter_mut()
            .find(|function| function.name == "__hew_fn_main")
            .unwrap();
        let mut receiver = function
            .blocks
            .iter()
            .flat_map(hew_sir::SemBlock::operations)
            .find_map(|op| match &op.kind {
                SemOpKind::TaskInvoke {
                    callee: hew_sir::InvocationCallee::Mutable { receiver, .. },
                    ..
                } => Some(receiver.operand.value),
                _ => None,
            })
            .expect("the select arm prepares a mutable call");
        // Follow value borrows back to the load of the stored field.
        loop {
            let (block, op) = function
                .blocks
                .iter()
                .enumerate()
                .find_map(|(index, block)| {
                    block
                        .ops
                        .iter()
                        .position(|op| op.results.iter().any(|result| result.id == receiver))
                        .map(|op| (index, op))
                })
                .unwrap();
            match &function.blocks[block].ops[op].kind {
                SemOpKind::BeginBorrow { owner } => receiver = owner.value,
                SemOpKind::LoadBorrow { .. } => {
                    return Self {
                        function,
                        block,
                        op,
                    }
                }
                other => panic!("the receiver borrows a stored place, not {other:?}"),
            }
        }
    }

    fn loan(&self) -> &hew_sir::SemOp {
        &self.function.blocks[self.block].ops[self.op]
    }

    fn place(&self) -> hew_sir::PlaceId {
        let SemOpKind::LoadBorrow { place } = self.loan().kind else {
            unreachable!()
        };
        place
    }

    /// An operation reading `place` by copy, with the loan's provenance.
    fn copy(&self, place: hew_sir::PlaceId, ty: hew_types::ResolvedTy) -> hew_sir::SemOp {
        let (value, op) = fresh_ids(self.function);
        hew_sir::SemOp {
            id: op,
            results: vec![hew_sir::ValueDef {
                id: value,
                ty,
                own: hew_sir::OwnKind::None,
            }],
            kind: SemOpKind::LoadCopy { place },
            provenance: self.loan().provenance.clone(),
        }
    }

    /// Replace the loan with `ops`, the last of which defines the borrowed
    /// value as a bit-copy value rather than a loan.
    fn replace(self, mut ops: Vec<hew_sir::SemOp>) {
        let loan = self.loan().results[0].clone();
        let last = ops.last_mut().unwrap();
        last.results = vec![hew_sir::ValueDef {
            own: hew_sir::OwnKind::None,
            ..loan.clone()
        }];
        self.function.blocks[self.block]
            .ops
            .splice(self.op..=self.op, ops);
        self.end_no_loan(loan.id);
    }

    /// Drop the loan, end its block there, and pass `value` along a jump to
    /// a new last block whose argument stands for the borrowed value and
    /// which runs the rest of the block, the mutable call included.
    fn pass_along_an_edge(self, prefix: Vec<hew_sir::SemOp>, value: hew_sir::ValueId) {
        let loan = self.loan().results[0].clone();
        let target = hew_sir::BlockId(u32::try_from(self.function.blocks.len()).unwrap());
        let source = &mut self.function.blocks[self.block];
        let rest = source.ops.split_off(self.op + 1);
        source.ops.pop();
        source.ops.extend(prefix);
        let terminator = std::mem::replace(
            &mut source.terminator,
            SemTerminator::Goto(hew_sir::Edge {
                target,
                args: vec![hew_sir::Operand { value }],
            }),
        );
        let terminator_provenance = source.terminator_provenance.clone();
        self.function.blocks.push(hew_sir::SemBlock {
            id: target,
            args: vec![hew_sir::BlockArg {
                value: loan.id,
                ty: loan.ty,
                own: hew_sir::OwnKind::None,
            }],
            ops: rest,
            terminator,
            terminator_provenance,
        });
        self.end_no_loan(loan.id);
    }

    fn end_no_loan(self, value: hew_sir::ValueId) {
        for block in &mut self.function.blocks {
            block.ops.retain(
                |op| !matches!(&op.kind, SemOpKind::EndBorrow { borrow } if borrow.value == value),
            );
        }
    }
}

#[test]
fn a_mutable_call_on_a_copy_read_from_a_place_is_refused() {
    let mut module = lower_source(COUNTING_SELECT);
    let loan = ReceiverLoan::find(&mut module);
    let copy = loan.copy(loan.place(), loan.loan().results[0].ty.clone());
    loan.replace(vec![copy]);
    only_diagnostic_is(&module, PREPARED_MUTATION);
}

#[test]
fn a_mutable_call_on_a_part_of_a_copy_read_from_a_place_is_refused() {
    // Taking a bit-copy holder apart does not make its part an owner: the
    // part still belongs to the copy read from the place.
    let mut module = lower_source(COUNTING_SELECT);
    let loan = ReceiverLoan::find(&mut module);
    let places = &loan.function.places;
    let hew_sir::PlaceOrigin::Aggregate {
        base: hew_sir::PlaceBase::Place(holder),
        shape,
        ..
    } = places
        .iter()
        .find(|decl| decl.id == loan.place())
        .unwrap()
        .origin
    else {
        panic!("the field is a part of the holder's place");
    };
    let holder_ty = places
        .iter()
        .find(|decl| decl.id == holder)
        .unwrap()
        .ty
        .clone();
    let copy = loan.copy(holder, holder_ty);
    let (_, part) = fresh_ids(loan.function);
    let part = hew_sir::SemOp {
        id: hew_sir::OpId(part.0 + 1),
        results: Vec::new(),
        kind: SemOpKind::Destructure {
            shape,
            aggregate: hew_sir::Operand {
                value: copy.results[0].id,
            },
        },
        provenance: copy.provenance.clone(),
    };
    loan.replace(vec![copy, part]);
    only_diagnostic_is(&module, PREPARED_MUTATION);
}

#[test]
fn a_mutable_call_on_a_copy_passed_along_an_edge_is_refused() {
    let mut module = lower_source(COUNTING_SELECT);
    let loan = ReceiverLoan::find(&mut module);
    let copy = loan.copy(loan.place(), loan.loan().results[0].ty.clone());
    let value = copy.results[0].id;
    loan.pass_along_an_edge(vec![copy], value);
    only_diagnostic_is(&module, PREPARED_MUTATION);
}

#[test]
fn declared_consuming_parameters_own_their_normal_and_fault_cleanup() {
    for argument in ["41", "{ let zero = 0; 100 / zero }"] {
        let module = lower_source(&format!(
            r#"
            fn invoke(consume callback: fn[once](i64) -> i64, value: i64) -> i64 {{
                let local = "callee owner";
                let answer = callback(value);
                println(local);
                answer
            }}
            fn main() -> i64 {{
                let text = "captured owner";
                let callback: fn[once, clone](i64) -> i64 = move |value: i64| {{
                    println(text);
                    value + 1
                }};
                invoke(callback, {argument})
            }}
        "#
        ));
        let invoke = module
            .functions
            .iter()
            .find(|function| module.defs.path(function.declaration) == "invoke")
            .unwrap();
        assert_eq!(invoke.params[0].own, hew_sir::OwnKind::Owned);
        assert_eq!(
            module.callable(invoke.callable).unwrap().signature.params[0].passing,
            hew_sir::SemParamPassing::Consume
        );
    }
}

#[test]
fn generic_consuming_parameter_preserves_its_concrete_owned_contract() {
    lower_source(
        r#"
        fn forward<T>(consume value: T) -> T { value }
        fn main() -> i64 {
            let text = "owned generic value";
            let result = forward(text);
            println(result);
            println(forward(42));
            0
        }
    "#,
    );
}

#[test]
fn captured_callable_transfers_into_a_declared_consuming_parameter() {
    lower_source(
        r"
        fn take(consume callback: fn[once]() -> i64) -> i64 { callback() }
        fn answer() -> i64 { 42 }
        fn main() -> i64 {
            let callback: fn[once, clone]() -> i64 = answer;
            let outer = move || take(callback);
            outer()
        }
    ",
    );
}

#[test]
fn mutable_callable_parameters_keep_private_state_without_caller_visible_borrows() {
    let module = lower_source(
        r"
        fn advance(var callback: fn[var, clone]() -> i64) -> i64 { callback(); callback() }
        fn consume_advance(consume var callback: fn[var]() -> i64) -> i64 { callback(); callback() }
        fn main() -> i64 {
            let count = 10;
            var counter: fn[var, clone]() -> i64 = || { count += 1; count };
            println(advance(counter));
            println(counter());
            consume_advance(counter)
        }
    ",
    );
    let advance = module
        .functions
        .iter()
        .find(|function| module.defs.path(function.declaration) == "advance")
        .unwrap();
    assert_eq!(advance.params[0].own, hew_sir::OwnKind::Owned);
    assert!(!advance.blocks.iter().flat_map(hew_sir::SemBlock::operations)
        .any(|op| matches!(&op.kind, SemOpKind::CopyValue { source } if source.value == advance.params[0].value)));
    let private = advance
        .blocks
        .iter()
        .flat_map(hew_sir::SemBlock::operations)
        .find_map(|op| match op.kind {
            SemOpKind::StoreInit { place, ref value } if value.value == advance.params[0].value => {
                Some(place)
            }
            _ => None,
        })
        .expect("the incoming owner must initialize local storage");
    for block in &advance.blocks {
        if let SemTerminator::IndirectCall { callee, .. } = &block.terminator {
            assert_eq!(callee.decision, hew_sir::BoundaryDecision::BorrowMut);
            assert!(block.ops.iter().any(
                |op| matches!(op.kind, SemOpKind::LoadBorrow { place } if place == private)
                    && op.results[0].id == callee.operand.value
            ));
        }
    }
    let consuming = module
        .functions
        .iter()
        .find(|function| module.defs.path(function.declaration) == "consume_advance")
        .unwrap();
    assert_eq!(consuming.params[0].own, hew_sir::OwnKind::Owned);
    assert!(!consuming.blocks.iter().flat_map(hew_sir::SemBlock::operations)
        .any(|op| matches!(&op.kind, SemOpKind::CopyValue { source } if source.value == consuming.params[0].value)));
}

#[test]
fn borrowed_callable_replacements_share_local_storage_across_branches() {
    let module = lower_source(include_str!(
        "../../../../tests/core-acceptance/cases/callable-private-parameter-replacement.hew"
    ));
    for (name, replacements) in [("replace_both", 2), ("replace_or_return", 1)] {
        let function = module
            .functions
            .iter()
            .find(|function| module.defs.path(function.declaration) == name)
            .unwrap();
        assert_eq!(function.params[0].own, hew_sir::OwnKind::Guaranteed);
        let hew_sir::BindingTarget::Place(local) = function
            .bindings
            .iter()
            .find(|binding| binding.name == "cb")
            .unwrap()
            .target
        else {
            panic!("private replacements must share one declaration's storage")
        };
        let entry = &function.blocks[0];
        assert!(entry
            .ops
            .iter()
            .any(|op| matches!(op.kind, SemOpKind::AllocPlace { place } if place == local)));
        assert!(
            !entry
                .ops
                .iter()
                .any(|op| matches!(op.kind, SemOpKind::StoreInit { place, .. } if place == local)),
            "a non-copyable input must not initialize an owned slot"
        );
        assert_eq!(
            function
                .blocks
                .iter()
                .flat_map(hew_sir::SemBlock::operations)
                .filter(
                    |op| matches!(op.kind, SemOpKind::StoreAssign { place, .. } if place == local)
                )
                .count(),
            replacements
        );
        for block in &function.blocks {
            if let SemTerminator::IndirectCall { callee, .. } = &block.terminator {
                assert_eq!(callee.decision, BoundaryDecision::BorrowMut);
                assert!(block.ops.iter().any(
                    |op| matches!(op.kind, SemOpKind::LoadBorrow { place } if place == local)
                        && op.results[0].id == callee.operand.value
                ));
            }
        }
        assert!(
            function
                .blocks
                .iter()
                .flat_map(hew_sir::SemBlock::operations)
                .any(|op| matches!(op.kind, SemOpKind::EndLifetime { place } if place == local)),
            "a replacement that acquires the private slot must clean it on its active exits"
        );
        hew_sir::place_lifetimes(&module, function)
            .expect("all private replacement paths must have checked cleanup");
    }
}

#[test]
fn mixed_borrowed_and_replaced_parameters_are_not_silently_joined() {
    for body in [
        "if flag { cb = fresh(); } else {}",
        "if flag {} else { cb = fresh(); }",
    ] {
        for use_value in ["cb()", "observe(cb)"] {
            let source = format!(
                r"
                fn fresh() -> fn[var]() -> i64 {{ let count = 0; || {{ count += 1; count }} }}
                fn observe(cb: fn[var]() -> i64) -> i64 {{ 0 }}
                fn inspect(var cb: fn[var]() -> i64, flag: bool) -> i64 {{ {body} {use_value} }}
                fn main() -> i64 {{ inspect(fresh(), true) }}
            "
            );
            let parsed = hew_parser::parse(&source);
            assert!(parsed.errors.is_empty(), "{:?}", parsed.errors);
            let facts =
                Checker::new(ModuleRegistry::new(Vec::new())).check_program(&parsed.program);
            if use_value == "cb()" {
                assert!(facts
                    .errors
                    .iter()
                    .any(|error| error.kind == hew_types::error::TypeErrorKind::OwnMutateBorrowed));
                continue;
            }
            assert!(facts.errors.is_empty(), "{:?}", facts.errors);
            let hir = lower_program_host_target(&parsed.program, &facts, &ResolutionCtx);
            assert!(hir.diagnostics.is_empty(), "{:?}", hir.diagnostics);
            let lowered = lower_module(&hir.module, &facts);
            let status = &lowered
                .statuses
                .iter()
                .find(|status| status.name == "inspect")
                .unwrap()
                .status;
            assert!(
                matches!(
                    status,
                    hew_sir::SirLoweringStatus::Failed {
                        reason: hew_sir::SirLoweringError::Ownership {
                            kind: hew_sir::SirOwnershipError::ConsumeBorrowed,
                            ..
                        },
                        span: Some(span),
                        ..
                    } if &source[span.clone()] == "cb"
                ),
                "{body}: {status:?}"
            );
        }
    }
}

#[test]
fn private_replacement_keeps_pre_assignment_reads_borrowed() {
    let module = lower_source(
        r"
        fn fresh() -> fn[var]() -> i64 { let count = 0; || { count += 1; count } }
        fn observe(cb: fn[var]() -> i64) -> i64 { 0 }
        fn replace(var cb: fn[var]() -> i64) -> i64 {
            let before = observe(cb);
            cb = fresh();
            before + cb()
        }
        fn main() -> i64 { replace(fresh()) }
    ",
    );
    let function = module
        .functions
        .iter()
        .find(|function| module.defs.path(function.declaration) == "replace")
        .unwrap();
    let first_call = function
        .blocks
        .iter()
        .find_map(|block| match &block.terminator {
            SemTerminator::Call { args, .. } if !args.is_empty() => Some(args),
            _ => None,
        })
        .unwrap();
    assert_eq!(first_call[0].decision, BoundaryDecision::Borrow);
    assert_eq!(first_call[0].operand.value, function.params[0].value);
    hew_sir::place_lifetimes(&module, function)
        .expect("the empty slot must end on a pre-assignment call fault");
}

#[test]
fn mutable_aggregate_parameters_keep_callable_fields_private_across_control_flow() {
    lower_source(
        r#"type Holder {
    next: fn[var, clone]() -> i64;
    label: string;
}

fn advance(var holder: Holder, flag: bool) -> i64 {
    if flag {
        holder.next();
    }
    println(holder.label);
    holder.next()
}

fn advance_pair(var pair: (fn[var, clone]() -> i64, string)) -> i64 {
    for i in 0 .. 2 {
        pair.0();
    }
    println(pair.1);
    pair.0()
}

fn main() -> i64 {
    let count = 10;
    var holder = Holder { next: || {
        count += 1;
        count
    }, label: "private record" };
    println(advance(holder, true));
    println(holder.next());
    var pair: (fn[var, clone]() -> i64, string) = (holder.next, "private tuple");
    println(advance_pair(pair));
    pair.0()
}
"#,
    );
}

#[test]
fn consumed_mutable_callable_is_not_revived_by_a_later_unit_if() {
    lower_source(
        r#"
        fn answer() -> i64 { 42 }
        fn probe(flag: bool) -> i64 {
            var callback: fn[once]() -> i64 = answer;
            callback();
            if flag { println("yes"); } else { println("no"); }
            0
        }
        fn main() -> i64 { probe(true) + probe(false) }
    "#,
    );
}

#[test]
fn non_clone_callable_can_transfer_through_either_if_arm() {
    lower_source(
        r"
        fn answer() -> i64 { 42 }
        fn probe(flag: bool) -> i64 {
            let callback: fn[once]() -> i64 = answer;
            let selected = if flag { callback } else { callback };
            selected()
        }
        fn main() -> i64 { probe(true) + probe(false) }
    ",
    );
}

#[test]
fn generator_producer_descriptor_rejects_changed_contracts() {
    let mut module = lower_source(
        r"
        gen fn values() -> i64 { yield 1; }
        fn main() { for value in values() { println(value); } }
    ",
    );
    for change_return in [false, true] {
        let mut malformed = module.clone();
        let producer = malformed
            .closures
            .iter_mut()
            .find(|closure| closure.generator_yield().is_some())
            .unwrap();
        let Some(hew_types::ResolvedTy::Generator {
            returns, producers, ..
        }) = &mut producer.generator_type
        else {
            unreachable!()
        };
        if change_return {
            **returns = hew_types::ResolvedTy::I64;
        } else {
            producers.clear();
        }
        assert!(verify_module(&malformed).iter().any(|diagnostic| {
            format!("{diagnostic:?}")
                .contains("generator construction changes its producer contract")
        }));
    }
    let producer = module
        .closures
        .iter_mut()
        .find(|closure| closure.generator_yield().is_some())
        .unwrap();
    let hew_types::ResolvedTy::Closure { capabilities, .. } = &mut producer.ty else {
        unreachable!()
    };
    capabilities.call = hew_types::CallableCallMode::Read;
    assert!(!verify_module(&module).is_empty());
}

#[test]
fn a_capture_mutation_takes_the_capture_and_restores_it_on_failure() {
    let module = lower_source(
        r#"
        fn main() -> i64 {
            let counts: HashMap<string, i64> = HashMap.new();
            let words: Vec<string> = [];
            var add = |word: string| -> i64 {
                counts.insert(word, 1);
                words.push("seen");
                counts.len() + words.len()
            };
            add("a") + add("b")
        }
    "#,
    );
    let callable = module
        .callables
        .iter()
        .find(|entry| matches!(entry.instance, hew_sir::CallableInstance::Closure(_)))
        .unwrap()
        .id;
    let function = module
        .functions
        .iter()
        .find(|function| function.callable == callable)
        .unwrap();
    let capture = |field| {
        function
            .places
            .iter()
            .find(|place| {
                matches!(place.origin,
                    hew_sir::PlaceOrigin::Capture { field: at, .. } if at == field)
            })
            .unwrap()
            .id
    };
    let producer = |value: hew_sir::ValueId| {
        function
            .blocks
            .iter()
            .flat_map(hew_sir::SemBlock::operations)
            .find(|op| op.results.iter().any(|result| result.id == value))
            .map(|op| &op.kind)
    };
    // Every receiver transform keeps its receiver on its failure edge, so a
    // mutation takes the capture in place. Both a key callback failure and a
    // managed-storage refusal restore it, so a call after a recovered fault
    // reads the capture again.
    let mut taken = Vec::new();
    let mut restored = Vec::new();
    for block in &function.blocks {
        let SemTerminator::RtCall { args, unwind, .. } = &block.terminator else {
            continue;
        };
        let Some(SemOpKind::Move { source }) = producer(args[0].operand.value) else {
            continue;
        };
        let Some(SemOpKind::LoadTake { place }) = producer(source.value) else {
            panic!("a capture mutation takes the capture in place");
        };
        taken.push(*place);
        if let hew_sir::CallUnwind::Cleanup(edge) = unwind {
            let failure = function
                .blocks
                .iter()
                .find(|block| block.id == edge.target)
                .unwrap();
            let moved = args[0].operand.value;
            assert!(
                failure.ops.iter().any(|op| matches!(op.kind,
                    SemOpKind::StoreInit { place: at, ref value } if at == *place && value.value == moved)),
                "the failure edge hands the capture its receiver back"
            );
            restored.push(*place);
        }
    }
    assert_eq!(taken, [capture(0), capture(1)]);
    assert_eq!(restored, taken);
}

#[test]
fn borrowed_callable_weakening_preserves_parameter_ownership() {
    let mut module = lower_source(
        r"
        fn increment(value: i64) -> i64 { value + 1 }
        fn apply(callback: fn[suspends](i64) -> i64, value: i64) -> i64 {
            callback(value)
        }
        fn reuse(callback: fn[send](i64) -> i64) -> i64 {
            apply(callback, 1) + callback(2)
        }
        fn main() -> i64 { reuse(increment) }
        ",
    );
    let function = module
        .functions
        .iter_mut()
        .find(|function| module.defs.path(function.declaration) == "reuse")
        .expect("reusable borrowed callback body");
    let result = function.blocks.iter_mut()
        .flat_map(hew_sir::SemBlock::operations_mut)
        .filter(|operation| matches!(operation.kind, SemOpKind::BeginBorrow { .. }))
        .flat_map(|operation| &mut operation.results)
        .find(|result| matches!(&result.ty, hew_types::ResolvedTy::Function { capabilities, .. } if !capabilities.send))
        .expect("forgetting Send must retain a borrow");
    let hew_types::ResolvedTy::Function { params, .. } = &mut result.ty else {
        unreachable!()
    };
    assert_eq!(params[0].ownership, hew_types::ParameterOwnership::Borrow);
    params[0].ownership = hew_types::ParameterOwnership::Consume;
    let diagnostics = verify_module(&module);
    assert!(
        diagnostics
            .iter()
            .any(|diagnostic| format!("{diagnostic:?}")
                .contains("begin_borrow must preserve its storage and callable argument contract")),
        "a borrowed callable must not change parameter ownership: {diagnostics:?}"
    );
}

#[test]
fn move_closure_captures_an_extern_function_value() {
    lower_source(
        r#"extern "C" { fn read_counter() -> i64; }
           fn main() {
               let f = unsafe { read_counter };
               let g = move |ms: i64| (unsafe { f() }) + ms;
               println(g(5));
           }"#,
    );
}
