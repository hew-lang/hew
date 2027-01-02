//! Mutable methods transfer their exact receiver and write it back on return.

use hew_hir::{lower_program_host_target, ResolutionCtx};
use hew_sir::{
    lower_module, verify_module, BindingTarget, BoundaryDecision, CallUnwind, OwnKind, SemModule,
    SemOpKind, SemTerminator, SirLoweringStatus,
};
use hew_types::{module_registry::ModuleRegistry, Checker};

fn lower(source: &str) -> SemModule {
    let parsed = hew_parser::parse(source);
    assert!(parsed.errors.is_empty(), "{:?}", parsed.errors);
    let checked = Checker::new(ModuleRegistry::new(Vec::new())).check_program(&parsed.program);
    assert!(checked.errors.is_empty(), "{:?}", checked.errors);
    let hir = lower_program_host_target(&parsed.program, &checked, &ResolutionCtx);
    assert!(hir.diagnostics.is_empty(), "{:?}", hir.diagnostics);
    let lowered = lower_module(&hir.module, &checked);
    assert!(
        lowered
            .callable_statuses
            .iter()
            .all(|(_, status)| !matches!(status, SirLoweringStatus::Failed { .. })),
        "{:?}",
        lowered.callable_statuses
    );
    let errors = verify_module(&lowered.module);
    assert!(
        errors.is_empty(),
        "{errors:?}\n{}",
        hew_sir::dump_sir(&lowered.module)
    );
    lowered.module
}

fn cleanup_region(
    function: &hew_sir::SemFunction,
    start: hew_sir::BlockId,
) -> Vec<&hew_sir::SemBlock> {
    let mut pending = vec![start];
    let mut seen = Vec::new();
    let mut blocks = Vec::new();
    while let Some(target) = pending.pop() {
        if seen.contains(&target) {
            continue;
        }
        seen.push(target);
        let block = &function.blocks[target.0 as usize];
        block
            .terminator
            .visit_successors(|edge| pending.push(edge.target));
        blocks.push(block);
    }
    blocks
}

#[test]
fn scalar_record_method_returns_its_result_and_updated_receiver() {
    lower(
        r"type Counter {
    n: i64;
}

trait Bump {
    fn bump(var self, amount: i64) -> i64;
}

impl Bump for Counter {
    fn bump(var self, amount: i64) -> i64 {
        self.n += amount;
        self.n
    }
}

fn main() -> i64 {
    var counter = Counter { n: 10 };
    let first = counter.bump(2);
    first + counter.bump(3) + counter.n
}
",
    );
}

#[test]
fn owning_record_method_returns_owned_results_and_preserves_siblings() {
    lower(
        r#"type Text {
    value: string;
}

type Outer {
    text: Text;
    sibling: string;
}

trait Replace {
    fn replace(var self, value: string) -> string;
}

impl Replace for Text {
    fn replace(var self, value: string) -> string {
        let old = self.value;
        self.value = value;
        old
    }
}

fn main() -> i64 {
    var outer = Outer { text: Text { value: "first".to_upper() }, sibling: "keep".to_upper() };
    var text = outer.text;
    let old = text.replace("second".to_upper());
    old.len() + text.value.len() + outer.sibling.len()
}
"#,
    );
}

#[test]
fn generic_unit_method_preserves_scalar_and_owned_receivers() {
    lower(
        r#"trait Touch {
    fn touch(var self, early: bool);
}

type Holder<T> {
    payload: T;
}

impl<T> Touch for Holder<T> {
    fn touch(var self, early: bool) {
        if early {}
    }
}

fn main() -> i64 {
    var owned = Holder { payload: "kept".to_upper() };
    owned.touch(true);
    owned.touch(false);
    var scalar = Holder { payload: 7 };
    scalar.touch(false);
    owned.payload.len() + scalar.payload
}
"#,
    );
}

#[test]
fn argument_alias_and_nested_mutation_precede_the_receiver_take() {
    let module = lower(
        r#"type Text {
    value: string;
}

trait Replace {
    fn replace(var self, value: string) -> i64;
}

impl Replace for Text {
    fn replace(var self, value: string) -> i64 {
        self.value = value;
        self.value.len()
    }
}

fn main() -> i64 {
    var text = Text { value: "initial".to_upper() };
    text.replace(text.value);
    text.replace({
        text.replace("nested".to_upper());
        "final".to_upper()
    });
    text.value.len()
}
"#,
    );
    let main = module
        .functions
        .iter()
        .find(|function| module.defs.path(function.declaration) == "main")
        .unwrap();
    let BindingTarget::Place(receiver) = main
        .bindings
        .iter()
        .find(|binding| binding.name == "text")
        .unwrap()
        .target
    else {
        panic!("owning receiver requires canonical local storage")
    };
    let mut calls = 0;
    for block in &main.blocks {
        let SemTerminator::Call {
            normal,
            unwind: CallUnwind::Cleanup(unwind),
            ..
        } = &block.terminator
        else {
            continue;
        };
        calls += 1;
        assert!(block
            .ops
            .iter()
            .any(|op| matches!(op.kind, SemOpKind::LoadTake { place } if place == receiver)));
        let normal = &main.blocks[normal.as_ref().expect("returning call").target.0 as usize];
        assert!(normal
            .ops
            .iter()
            .any(|op| matches!(op.kind, SemOpKind::StoreInit { place, .. } if place == receiver)));
        let cleanup = cleanup_region(main, unwind.target);
        assert!(cleanup
            .iter()
            .any(|block| matches!(block.terminator, SemTerminator::ResumeUnwind { .. })));
        assert!(!cleanup
            .iter()
            .copied()
            .flat_map(hew_sir::SemBlock::operations)
            .any(|op| matches!(op.kind, SemOpKind::StoreAssign { .. })));
    }
    assert_eq!(
        calls, 3,
        "the alias, nested and outer mutations must all be reached"
    );
}

#[test]
fn argument_and_callee_faults_preserve_the_ordinary_cleanup_contract() {
    lower(
        r#"type Text {
    value: string;
}

trait Replace {
    fn replace(var self, consume value: string, divisor: i64) -> i64;
}

impl Replace for Text {
    fn replace(var self, consume value: string, divisor: i64) -> i64 {
        self.value = value;
        8 / divisor
    }
}

fn argument_failure(divisor: i64) -> i64 {
    var text = Text { value: "original".to_upper() };
    text.replace("captured".to_upper(), 12 / divisor)
}

fn main() -> i64 {
    let result = argument_failure(2);
    var text = Text { value: "original".to_upper() };
    result + text.replace("replacement".to_upper(), 0)
}
"#,
    );
}

#[test]
fn failing_method_hands_its_receiver_back_into_the_callers_place() {
    let module = lower(
        r#"type Text {
    value: string;
}

trait Replace {
    fn replace(var self, divisor: i64) -> i64;
}

impl Replace for Text {
    fn replace(var self, divisor: i64) -> i64 {
        self.value = "changed".to_upper();
        8 / divisor
    }
}

fn main() -> i64 {
    var text = Text { value: "original".to_upper() };
    text.replace(0) + text.value.len()
}
"#,
    );
    let main = module
        .functions
        .iter()
        .find(|f| module.defs.path(f.declaration) == "main")
        .unwrap();
    let BindingTarget::Place(receiver) = main
        .bindings
        .iter()
        .find(|binding| binding.name == "text")
        .unwrap()
        .target
    else {
        panic!("owning receiver requires canonical local storage")
    };
    let (unwind, handback) = main
        .blocks
        .iter()
        .find_map(|block| match &block.terminator {
            SemTerminator::Call {
                unwind: CallUnwind::Cleanup(unwind),
                handback: Some(handback),
                ..
            } => Some((unwind.clone(), handback.clone())),
            _ => None,
        })
        .expect("the `var self` call receives its handed-back receiver");
    assert_eq!(unwind.args.len(), 1);
    assert_eq!(unwind.args[0].value, handback.id);
    let failure = &main.blocks[unwind.target.0 as usize];
    let returned = failure.args[0].value;
    assert!(failure.ops.iter().any(|op| matches!(&op.kind,
        SemOpKind::StoreInit { place, value } if *place == receiver && value.value == returned)));

    let method = module
        .functions
        .iter()
        .find(|f| module.defs.path(f.declaration).ends_with("replace"))
        .unwrap();
    let exits: Vec<_> = method
        .blocks
        .iter()
        .filter_map(|block| match &block.terminator {
            SemTerminator::ResumeUnwind { handback } => Some(handback.is_some()),
            _ => None,
        })
        .collect();
    assert!(!exits.is_empty() && exits.iter().all(|handed_back| *handed_back));

    let mut dropped_call = module.clone();
    for block in dropped_call
        .functions
        .iter_mut()
        .flat_map(|f| &mut f.blocks)
    {
        if let SemTerminator::Call { handback, .. } = &mut block.terminator {
            *handback = None;
        }
    }
    assert!(verify_module(&dropped_call)
        .iter()
        .any(|diagnostic| matches!(
            &diagnostic.kind,
            hew_sir::SirDiagnosticKind::InvalidOperation { reason, .. }
                if reason.contains("must carry exactly the `var self` receiver")
        )));

    let mut released = module.clone();
    for block in released
        .functions
        .iter_mut()
        .filter(|f| module.defs.path(f.declaration).ends_with("replace"))
        .flat_map(|f| &mut f.blocks)
    {
        if let SemTerminator::ResumeUnwind { handback } = &mut block.terminator {
            *handback = None;
        }
    }
    assert!(verify_module(&released).iter().any(|diagnostic| matches!(
        &diagnostic.kind,
        hew_sir::SirDiagnosticKind::InvalidTerminator { reason }
            if reason.contains("hands back exactly the `var self` receiver")
    )));
}

#[test]
fn generic_method_transfers_receiver_on_explicit_and_fallthrough_returns() {
    lower(
        r#"trait Advance {
    fn advance(var self, early: bool) -> i64;
}

type Holder<T> {
    payload: T;
}

impl<T> Advance for Holder<T> {
    fn advance(var self, early: bool) -> i64 {
        if early {
            return 1;
        }
        2
    }
}

fn main() -> i64 {
    var holder = Holder { payload: "owned".to_upper() };
    holder.advance(true) + holder.advance(false) + holder.payload.len()
}
"#,
    );
}

#[test]
fn unit_method_result_cannot_acquire_a_payload_or_ownership() {
    let module = lower(
        r"type Marker {
    n: i64;
}

trait Touch {
    fn touch(var self);
}

impl Touch for Marker {
    fn touch(var self) {}
}

fn main() {
    var marker = Marker { n: 1 };
    marker.touch();
}
",
    );
    for ownership_error in [false, true] {
        let mut invalid = module.clone();
        let operation = invalid
            .functions
            .iter_mut()
            .flat_map(|f| &mut f.blocks)
            .flat_map(hew_sir::SemBlock::operations_mut)
            .find(|op| matches!(op.kind, SemOpKind::ConstUnit))
            .unwrap();
        let id = operation.id;
        if ownership_error {
            operation.results[0].own = hew_sir::OwnKind::Owned;
        } else {
            operation.results[0].ty = hew_types::ResolvedTy::I64;
        }
        assert!(verify_module(&invalid).iter().any(|diagnostic| matches!(
            &diagnostic.kind,
            hew_sir::SirDiagnosticKind::InvalidOperation { op, reason }
                if *op == id && reason.contains("const unit")
        )));
    }
}

#[test]
fn scalar_field_and_tuple_receivers_preserve_later_argument_updates() {
    lower(
        r"type Counter {
    n: i64;
}

type Outer {
    counter: Counter;
    sibling: i64;
}

trait Bump {
    fn bump(var self, amount: i64) -> i64;
}

impl Bump for Counter {
    fn bump(var self, amount: i64) -> i64 {
        self.n += amount;
        self.n
    }
}

fn main() -> i64 {
    var pair = (Outer { counter: Counter { n: 10 }, sibling: 20 }, 40);
    let result = pair.0.counter.bump({
        pair.0.sibling = 30;
        pair.0.counter.bump(2);
        3
    });
    result + pair.0.counter.n + pair.0.sibling + pair.1
}
",
    );
}

#[test]
fn owning_field_and_tuple_receivers_preserve_aliases_and_replaced_roots() {
    lower(
        r#"type Text {
    value: string;
}

type Outer {
    text: Text;
    sibling: string;
}

trait Replace {
    fn replace(var self, value: string) -> i64;
}

impl Replace for Text {
    fn replace(var self, value: string) -> i64 {
        self.value = value;
        self.value.len()
    }
}

fn main() -> i64 {
    var pair = (Outer { text: Text { value: "first".to_upper() }, sibling: "keep".to_upper() }, "tail".to_upper());
    let copied = pair;
    pair.0.text.replace(pair.0.text.value);
    pair.0.text.replace({
        pair.0.sibling = "changed".to_upper();
        pair.0.text.replace("nested".to_upper());
        "final".to_upper()
    });
    pair.0.text.replace({
        pair = (Outer { text: Text { value: "fresh".to_upper() }, sibling: "new".to_upper() }, "new tail".to_upper());
        copied.0.text.value
    });
    pair.0.text.value.len() + pair.0.sibling.len() + pair.1.len() + copied.0.text.value.len()
}
"#,
    );
}

#[test]
fn projected_receiver_faults_clean_the_retained_sibling_and_arguments() {
    lower(
        r#"type Text {
    value: string;
}

type Outer {
    text: Text;
    sibling: string;
}

trait Replace {
    fn replace(var self, consume value: string, divisor: i64) -> i64;
}

impl Replace for Text {
    fn replace(var self, consume value: string, divisor: i64) -> i64 {
        self.value = value;
        8 / divisor
    }
}

fn attempt(divisor: i64) -> i64 {
    var state = Outer { text: Text { value: "original".to_upper() }, sibling: "keep".to_upper() };
    state.text.replace("captured".to_upper(), 12 / divisor)
}

fn main() -> i64 {
    let first = attempt(2);
    var state = Outer { text: Text { value: "original".to_upper() }, sibling: "keep".to_upper() };
    first + state.text.replace("replacement".to_upper(), 0)
}
"#,
    );
}

#[test]
fn unit_method_bare_return_keeps_the_exact_result_and_receiver_pair() {
    lower(
        r#"trait Touch {
    fn touch(var self, early: bool);
}

type Holder<T> {
    payload: T;
}

impl<T> Touch for Holder<T> {
    fn touch(var self, early: bool) {
        if early {
            return;
        }
    }
}

fn main() -> i64 {
    var holder = Holder { payload: "kept".to_upper() };
    holder.touch(true);
    holder.touch(false);
    holder.payload.len()
}
"#,
    );
}

#[test]
fn primitive_receiver_transfer_keeps_bitcopy_semantics() {
    lower(
        r"
        trait Bump { fn bump(var self, amount: i64) -> i64; }
        impl Bump for i64 {
            fn bump(var self, amount: i64) -> i64 {
                self += amount;
                if amount == 2 { return self; }
                self
            }
        }
        fn main() -> i64 { var value: i64 = 10; value.bump(2) + value.bump(3) + value }
    ",
    );
}

#[test]
fn returning_self_as_the_method_result_preserves_an_independent_receiver() {
    lower(
        r#"type Text {
    value: string;
}

trait Snapshot {
    fn snapshot(var self, early: bool) -> Text;
}

impl Snapshot for Text {
    fn snapshot(var self, early: bool) -> Text {
        if early {
            return self;
        }
        self
    }
}

fn main() -> i64 {
    var text = Text { value: "original".to_upper() };
    let early = text.snapshot(true);
    let late = text.snapshot(false);
    text.value.len() + early.value.len() + late.value.len()
}
"#,
    );
}

#[test]
#[allow(
    clippy::too_many_lines,
    reason = "keep source, failure handback and invalid ownership controls in one proof"
)]
fn a_plain_receiver_is_copied_back_into_its_place_when_the_method_fails() {
    let module = lower(
        r"type Point {
    x: i64;
    y: i64;
}

trait Bump {
    fn bump(var self, divisor: i64) -> i64;
}

impl Bump for Point {
    fn bump(var self, divisor: i64) -> i64 {
        self.x = self.x + 1;
        8 / divisor
    }
}

fn main() -> i64 {
    var point = Point { x: 1, y: 2 };
    point.bump(0) + point.x
}
",
    );
    let main = module
        .functions
        .iter()
        .find(|f| module.defs.path(f.declaration) == "main")
        .unwrap();
    let BindingTarget::Place(receiver) = main
        .bindings
        .iter()
        .find(|binding| binding.name == "point")
        .unwrap()
        .target
    else {
        panic!("a mutable binding has canonical local storage")
    };
    let (unwind, handback) = main
        .blocks
        .iter()
        .find_map(|block| match &block.terminator {
            SemTerminator::Call {
                unwind: CallUnwind::Cleanup(unwind),
                handback: Some(handback),
                ..
            } => Some((unwind.clone(), handback.clone())),
            _ => None,
        })
        .expect("the plain `var self` call receives its handed-back receiver");
    assert_eq!(handback.own, OwnKind::None);
    let failure = &main.blocks[unwind.target.0 as usize];
    let returned = failure.args[0].value;
    assert!(failure.ops.iter().any(|op| matches!(&op.kind,
        SemOpKind::StoreInit { place, value } if *place == receiver && value.value == returned)));

    let method = module
        .functions
        .iter()
        .find(|f| module.defs.path(f.declaration).ends_with("bump"))
        .unwrap();
    assert!(method
        .blocks
        .iter()
        .filter_map(|block| match &block.terminator {
            SemTerminator::ResumeUnwind { handback } => Some(handback),
            _ => None,
        })
        .all(|handback| handback
            .as_ref()
            .is_some_and(|handback| handback.decision == BoundaryDecision::Copy)));

    // A plain receiver is never handed back as an owner.
    let mut owned_call = module.clone();
    for block in owned_call.functions.iter_mut().flat_map(|f| &mut f.blocks) {
        if let SemTerminator::Call {
            handback: Some(handback),
            ..
        } = &mut block.terminator
        {
            handback.own = OwnKind::Owned;
        }
    }
    assert!(verify_module(&owned_call).iter().any(|diagnostic| matches!(
        &diagnostic.kind,
        hew_sir::SirDiagnosticKind::InvalidOperation { reason, .. }
            if reason.contains("must carry exactly the `var self` receiver")
    )));
    let mut moved_exit = module;
    let defs = std::sync::Arc::clone(&moved_exit.defs);
    for block in moved_exit
        .functions
        .iter_mut()
        .filter(|f| defs.path(f.declaration).ends_with("bump"))
        .flat_map(|f| &mut f.blocks)
    {
        if let SemTerminator::ResumeUnwind {
            handback: Some(handback),
        } = &mut block.terminator
        {
            handback.decision = BoundaryDecision::Move;
        }
    }
    assert!(verify_module(&moved_exit).iter().any(|diagnostic| matches!(
        &diagnostic.kind,
        hew_sir::SirDiagnosticKind::InvalidTerminator { reason }
            if reason.contains("hands back exactly the `var self` receiver")
    )));
}

#[test]
fn fields_beneath_a_whole_owner_are_mutated_in_place() {
    let module = lower(
        r#"type Meta {
    tag: string;
    count: i64;
}

trait Retag {
    fn retag(var self, tag: string);
}

impl Retag for Meta {
    fn retag(var self, tag: string) {
        self.tag = tag;
        self.count = self.count + 1;
    }
}

#[resource]
type Pool {
    ids: [i64];
    meta: Meta;
}

impl Pool {
    fn close(consume self) {
        println(self.meta.tag);
    }
}

fn main() -> i64 {
    var pool = Pool { ids: [], meta: Meta { tag: "new", count: 0 } };
    pool.ids.push(1);
    pool.meta.retag("pushed");
    pool.meta.count
}
"#,
    );
    let main = module
        .functions
        .iter()
        .find(|f| module.defs.path(f.declaration) == "main")
        .unwrap();
    let BindingTarget::Place(pool) = main
        .bindings
        .iter()
        .find(|binding| binding.name == "pool")
        .unwrap()
        .target
    else {
        panic!("a resource binding has canonical local storage")
    };
    let ops = || main.blocks.iter().flat_map(hew_sir::SemBlock::operations);
    // The owner is taken and re-initialized around each mutation; neither it
    // nor the mutated field is ever copied.
    assert!(!ops().any(|op| matches!(op.kind, SemOpKind::LoadCopy { place } if place == pool)));
    assert!(!ops()
        .any(|op| matches!(op.kind, SemOpKind::CopyValue { .. })
            && op.results[0].own == OwnKind::Owned));
    assert_eq!(
        ops()
            .filter(|op| matches!(op.kind, SemOpKind::LoadTake { place } if place == pool))
            .count(),
        2
    );
    // The `var self` call closes the owner around the handed-back field.
    let unwind = main
        .blocks
        .iter()
        .find_map(|block| match &block.terminator {
            SemTerminator::Call {
                unwind: CallUnwind::Cleanup(unwind),
                handback: Some(_),
                ..
            } => Some(unwind.target),
            _ => None,
        })
        .expect("the field's `var self` call receives its handed-back receiver");
    let failure = &main.blocks[unwind.0 as usize];
    assert!(failure
        .ops
        .iter()
        .any(|op| matches!(op.kind, SemOpKind::AggregateMake { .. })));
    assert!(failure
        .ops
        .iter()
        .any(|op| matches!(op.kind, SemOpKind::StoreInit { place, .. } if place == pool)));
}

/// A `var self` method whose deferred action writes its receiver.
fn deferred_receiver_write() -> (SemModule, usize, hew_sir::PlaceId) {
    let module = lower(
        r"type Point {
    x: i64;
    y: i64;
}

trait Bump {
    fn bump(var self) -> i64;
}

impl Bump for Point {
    fn bump(var self) -> i64 {
        defer {
            self.y = self.x;
        }
        self.x = self.x + 1;
        self.x
    }
}

fn main() -> i64 {
    var point = Point { x: 1, y: 2 };
    point.bump() + point.y
}
",
    );
    let method = module
        .functions
        .iter()
        .position(|f| module.defs.path(f.declaration).ends_with("bump"))
        .unwrap();
    let BindingTarget::Place(receiver) = module.functions[method]
        .bindings
        .iter()
        .find(|binding| binding.name == "self")
        .unwrap()
        .target
    else {
        panic!("a mutated receiver has canonical local storage")
    };
    (module, method, receiver)
}

#[test]
fn a_receiver_is_handed_back_as_its_defers_leave_it() {
    let (module, method, receiver) = deferred_receiver_write();
    let function = &module.functions[method];
    let takes: Vec<_> = function
        .blocks
        .iter()
        .flat_map(hew_sir::SemBlock::operations)
        .filter(|op| matches!(op.kind, SemOpKind::LoadTake { place } if place == receiver))
        .map(|op| op.results[0].id)
        .collect();
    // Every exit hands the caller the receiver taken from its place, the
    // return as the second field of its result.
    for block in &function.blocks {
        match &block.terminator {
            SemTerminator::ResumeUnwind { handback } => {
                let handback = handback.as_ref().expect("a `var self` fault hands back");
                assert_eq!(handback.decision, BoundaryDecision::Copy);
                assert!(takes.contains(&handback.operand.value));
            }
            SemTerminator::Return { value: Some(value) } => {
                let made = function
                    .blocks
                    .iter()
                    .flat_map(hew_sir::SemBlock::operations)
                    .find(|op| op.results.iter().any(|r| r.id == value.operand.value))
                    .unwrap();
                let SemOpKind::AggregateMake { fields, .. } = &made.kind else {
                    panic!("{made:?}")
                };
                assert!(takes.contains(&fields[1].value));
            }
            _ => {}
        }
    }
    // No path takes the receiver while the defer it registered is pending.
    let mut pending = vec![(function.entry, false)];
    let mut seen = std::collections::BTreeSet::new();
    while let Some((id, mut deferred)) = pending.pop() {
        if !seen.insert((id, deferred)) {
            continue;
        }
        let block = &function.blocks[id.0 as usize];
        for op in block.operations() {
            match op.kind {
                SemOpKind::RegisterDefer { .. } => deferred = true,
                SemOpKind::LoadTake { place } if place == receiver => assert!(!deferred),
                _ => {}
            }
        }
        if matches!(block.terminator, SemTerminator::FinishDefer { .. }) {
            deferred = false;
        }
        block
            .terminator
            .visit_successors(|edge| pending.push((edge.target, deferred)));
    }
}

#[test]
fn taking_a_receiver_before_its_defer_runs_is_refused() {
    let (mut module, method, receiver) = deferred_receiver_write();
    // Move the return's take ahead of the deferred action that writes the
    // receiver: the action then finds an ended place.
    let function = &mut module.functions[method];
    let late = function
        .blocks
        .iter()
        .position(|block| {
            block.ops.first().is_some_and(
                |op| matches!(op.kind, SemOpKind::LoadTake { place } if place == receiver),
            ) && matches!(block.terminator, SemTerminator::CleanupDispatch { .. })
        })
        .unwrap();
    let moved: Vec<_> = function.blocks[late].ops.drain(..2).collect();
    let body = function
        .blocks
        .iter()
        .position(|block| {
            block
                .ops
                .iter()
                .any(|op| matches!(op.kind, SemOpKind::Destructure { .. }))
        })
        .unwrap();
    function.blocks[body].ops.extend(moved);
    let within_receiver = |place: hew_sir::PlaceId| {
        place == receiver
            || module.functions[method].places.iter().any(|decl| {
                decl.id == place
                    && matches!(decl.origin, hew_sir::PlaceOrigin::Aggregate {
                        base: hew_sir::PlaceBase::Place(base), ..
                    } if base == receiver)
            })
    };
    let diagnostics = verify_module(&module);
    assert!(
        diagnostics.iter().any(|diagnostic| matches!(
            diagnostic.kind,
            hew_sir::SirDiagnosticKind::PlaceLifetime { place, .. } if within_receiver(place)
        )),
        "{diagnostics:#?}"
    );
}

#[test]
fn indexed_field_writes_take_the_collection_and_restore_it_on_faults() {
    let module = lower(
        r"type Node {
    edges: HashMap<char, i64>;
    terminal: bool;
}

type Trie {
    nodes: Vec<Node>;
}

impl Trie {
    fn mark(var self, at: i64) {
        self.nodes[at].terminal = true;
    }

    fn link(var self, from: i64, label: char, to: i64) {
        self.nodes[from].edges.insert(label, to);
    }
}

fn main() -> i64 {
    var trie = Trie { nodes: [Node { edges: HashMap.new(), terminal: false }] };
    trie.mark(0);
    trie.link(0, 'a', 0);
    trie.nodes.len()
}
",
    );
    let mut checked = 0;
    // Each `var self` method returns its unit result paired with the receiver.
    for function in module.functions.iter().filter(|function| {
        matches!(&function.return_ty, hew_types::ResolvedTy::Tuple(fields) if fields.len() == 2)
    }) {
        let nodes: Vec<_> = function
            .places
            .iter()
            .filter(|place| {
                matches!(place.origin, hew_sir::PlaceOrigin::Aggregate { .. })
                    && matches!(&place.ty, hew_types::ResolvedTy::Named { args, .. } if args.len() == 1)
            })
            .map(|place| place.id)
            .collect();
        let ops = || function.blocks.iter().flat_map(hew_sir::SemBlock::operations);
        // Taking the collection field avoids an extra owner, permitting an
        // in-place update when no actual snapshot shares the buffer.
        assert!(!ops()
            .any(|op| matches!(op.kind, SemOpKind::LoadCopy { place } if nodes.contains(&place))));
        let taken: Vec<_> = ops()
            .filter_map(|op| match op.kind {
                SemOpKind::LoadTake { place } if nodes.contains(&place) => Some(place),
                _ => None,
            })
            .collect();
        assert_eq!(taken.len(), 1, "{}", hew_sir::dump_sir(&module));
        // Every edge after the take re-initializes the field: the publish on
        // the normal edge and the unchanged collection on each fault edge.
        let stores = ops()
            .filter(|op| matches!(op.kind, SemOpKind::StoreInit { place, .. } if place == taken[0]))
            .count();
        assert!(stores >= 2, "{}", hew_sir::dump_sir(&module));
        checked += 1;
    }
    assert_eq!(checked, 2, "{}", hew_sir::dump_sir(&module));
}

/// The ownership refusal SIR gives `source`: its kind, the refused step's
/// text and the text its note labels.
fn refusal(source: &str) -> (hew_sir::SirOwnershipError, String, Option<String>) {
    let parsed = hew_parser::parse(source);
    assert!(parsed.errors.is_empty(), "{:?}", parsed.errors);
    let checked = Checker::new(ModuleRegistry::new(Vec::new())).check_program(&parsed.program);
    assert!(checked.errors.is_empty(), "{:?}", checked.errors);
    let hir = lower_program_host_target(&parsed.program, &checked, &ResolutionCtx);
    let lowered = lower_module(&hir.module, &checked);
    let mut refusals = lowered.callable_statuses.iter().filter_map(|(_, status)| {
        let SirLoweringStatus::Failed {
            reason: hew_sir::SirLoweringError::Ownership { kind, detail, .. },
            span: Some(span),
            ..
        } = status
        else {
            return None;
        };
        Some((
            *kind,
            source[span.clone()].to_string(),
            detail
                .as_ref()
                .and_then(|detail| detail.step.as_ref())
                .map(|note| source[note.span.clone()].to_string()),
        ))
    });
    let refused = refusals
        .next()
        .unwrap_or_else(|| panic!("no ownership refusal: {:?}", lowered.callable_statuses));
    assert!(refusals.next().is_none(), "one refused callable");
    refused
}

const HOLDER: &str = r"#[resource]
type Conn {
    fd: i64;
}

impl Conn {
    fn close(consume self) {}
    fn weight(self) -> i64 {
        self.fd
    }
}

type Holder {
    conn: Conn;
    count: i64;
    spare: Option<Conn>;
    items: Vec<i64>;
    pool: Vec<Conn>;
}

fn work() -> i64 {
    1
}

trait Touch {
    fn touch(var self, divisor: i64) -> i64;
}

fn main() -> i64 {
    var holder = Holder { conn: Conn { fd: 1 }, count: 0, spare: .Some(Conn { fd: 5 }), items: [4], pool: [Conn { fd: 6 }] };
    holder.touch(2)
}
";

fn touch(body: &str) -> String {
    format!("{HOLDER}impl Touch for Holder {{ fn touch(var self, divisor: i64) -> i64 {{ {body} }} }}\n")
}

#[test]
fn a_receiver_field_moved_out_is_refused_at_the_step_that_can_fail() {
    for (body, step) in [
        (
            "let conn = self.conn; self.count = 8 / divisor; self.conn = conn; 0",
            "8 / divisor",
        ),
        (
            "let conn = self.conn; let n = work(); self.conn = conn; n",
            "work()",
        ),
        (
            "let conn = self.conn; let n = self.items[0]; self.conn = conn; n",
            "self.items[0]",
        ),
        (
            "let conn = self.conn; self.count += 1; self.conn = conn; 0",
            "self.count += 1",
        ),
        // Releasing the replaced value can run an authored `close`.
        (
            "let conn = self.conn; self.spare = .Some(Conn { fd: 2 }); self.conn = conn; 0",
            "self.spare = .Some(Conn { fd: 2 })",
        ),
        (
            "let conn = self.conn; { let extra = Conn { fd: 3 }; } self.conn = conn; 0",
            "{ let extra = Conn { fd: 3 }; }",
        ),
        (
            "let conn = self.conn; let n = conn.weight(); self.conn = conn; n",
            "conn.weight()",
        ),
        (
            "let conn = self.conn; let label = f\"{divisor}\"; self.conn = conn; label.len()",
            "divisor",
        ),
        // Clearing releases elements that can reach a `close`.
        (
            "let conn = self.conn; self.pool.clear(); self.conn = conn; 0",
            "self.pool.clear()",
        ),
        // The step is the operation that can fail, not its statement.
        (
            "let c = self.conn; let n = c.fd + work(); self.conn = c; n",
            "work()",
        ),
    ] {
        let (kind, refused, labelled) = refusal(&touch(body));
        assert_eq!(kind, hew_sir::SirOwnershipError::ReceiverHole, "{body}");
        assert_eq!(refused, step, "{body}");
        assert_eq!(labelled, None, "{body}");
    }
}

#[test]
fn a_receiver_kept_whole_where_steps_can_fail_lowers() {
    for body in [
        // Replaced before anything that can fail.
        "let old = self.conn; self.conn = Conn { fd: divisor }; old.fd * 2",
        // Fields stay in place.
        "self.count += 1; self.conn.fd = self.conn.fd + work(); self.count",
        // A runtime operation fails only where its contract says so.
        "let conn = self.conn; self.count = self.items.len(); self.conn = conn; 0",
        "let label = f\"{divisor}\"; let conn = self.conn; self.count = label.len(); self.conn = conn; 0",
        // Clearing a shared plain vector needs no payload reservation.
        "let conn = self.conn; self.items.clear(); self.conn = conn; 0",
    ] {
        lower(&touch(body));
    }
}

#[test]
fn a_receiver_hole_across_a_selected_display_is_refused_at_the_interpolation() {
    for (parameter, argument) in [("Caption", "Caption {}"), ("i64", "3")] {
        for suffix in ["", ":?"] {
            let source = format!(
                r#"#[resource]
type Conn {{ fd: i64; }}
impl Conn {{ fn close(consume self) {{}} }}
type Caption {{}}
impl Display for Caption {{ fn fmt(self) -> string {{ "caption" }} }}
type Holder {{ conn: Conn; }}
impl Holder {{
    fn render(var self, caption: {parameter}) -> string {{
        let conn = self.conn;
        let label = f"{{caption{suffix}}}";
        self.conn = conn;
        label
    }}
}}
fn main() -> i64 {{
    var holder = Holder {{ conn: Conn {{ fd: 1 }} }};
    holder.render({argument}).len()
}}
"#
            );
            let (kind, refused, _) = refusal(&source);
            assert_eq!(kind, hew_sir::SirOwnershipError::ReceiverHole, "{source}");
            // The step is the selected `Display` call on the interpolated value.
            assert_eq!(refused, "caption", "{source}");
            lower(
                &source
                    .replace("let conn = self.conn;\n        let label =", "let label =")
                    .replace(
                        "self.conn = conn;",
                        "let conn = self.conn; self.conn = conn;",
                    ),
            );
        }
    }
}

#[test]
fn a_receiver_field_a_deferred_action_leaves_unsettled_names_the_step_that_can_fail() {
    let source = format!(
        "{HOLDER}impl Touch for Holder {{ fn touch(var self, divisor: i64) -> i64 {{ \
         defer {{ let c = self.conn; let n = divisor + 1; self.conn = c; self.count = n; }} 0 }} }}\n"
    );
    let (kind, refused, labelled) = refusal(&source);
    assert_eq!(kind, hew_sir::SirOwnershipError::UnsettledSeat);
    // The return has no step of its own: the refusal is the step that can
    // fail, and the note names the deferred action that ran after it.
    assert_eq!(refused, "divisor + 1");
    assert_eq!(
        labelled.as_deref(),
        Some("{ let c = self.conn; let n = divisor + 1; self.conn = c; self.count = n; }")
    );
}

#[test]
fn a_later_use_of_an_unsettled_local_labels_the_step_that_can_fail() {
    let source = format!(
        "{HOLDER}impl Touch for Holder {{ fn touch(var self, divisor: i64) -> i64 {{ \
         var c = Conn {{ fd: 1 }}; \
         let r = scope {{ let n = c.fd; let old = c; let v = 8 / divisor; c = old; n + v }} handle _ {{ -1 }}; \
         r + c.fd }} }}\n"
    );
    let (kind, refused, labelled) = refusal(&source);
    assert_eq!(kind, hew_sir::SirOwnershipError::UnsettledLocal);
    assert_eq!(refused, "c.fd");
    assert_eq!(labelled.as_deref(), Some("8 / divisor"));
}

#[test]
fn a_receiver_field_a_recovered_scope_leaves_unsettled_notes_the_handle_block() {
    let source = format!(
        "{HOLDER}fn consume_conn(consume c: Conn) -> i64 {{ c.fd }}\n\
         impl Touch for Holder {{ fn touch(var self, divisor: i64) -> i64 {{ \
         scope {{ let n = consume_conn(self.conn); self.conn = Conn {{ fd: 8 / divisor }}; n }} \
         handle _ {{ -1 }} }} }}\n"
    );
    let (kind, refused, labelled) = refusal(&source);
    assert_eq!(kind, hew_sir::SirOwnershipError::UnsettledSeat);
    // The return is refused at the first step that can fail while the field
    // is empty, the call that moves it, and the note names the `handle`
    // block that continued after it.
    assert_eq!(refused, "consume_conn(self.conn)");
    assert_eq!(labelled.as_deref(), Some("{ -1 }"));
}

#[test]
fn nested_indexed_pop_refills_both_slots_before_fault_cleanup() {
    use hew_types::{runtime_call::VecValueOp, RuntimeCallFamily};

    let module = lower(include_str!(
        "../../../../tests/core-acceptance/cases/indexed-nested-compound.hew"
    ));
    let (function, unwind) = module
        .functions
        .iter()
        .find_map(|function| {
            function
                .blocks
                .iter()
                .find_map(|block| match &block.terminator {
                    SemTerminator::RtCall {
                        family: RuntimeCallFamily::Vector(VecValueOp::Pop),
                        unwind: CallUnwind::Cleanup(edge),
                        ..
                    } => Some((function, edge.target)),
                    _ => None,
                })
        })
        .expect("pop must have a failure edge");
    let refills = cleanup_region(function, unwind)
        .into_iter()
        .filter(|block| {
            matches!(
                block.terminator,
                SemTerminator::RtCall {
                    family: RuntimeCallFamily::Vector(VecValueOp::RefillSlot),
                    ..
                }
            )
        })
        .count();
    assert_eq!(refills, 2, "{}", hew_sir::dump_sir(&module));
}

#[test]
fn indexed_add_keeps_the_original_live_across_an_inferred_consuming_call() {
    let mut module = lower(include_str!(
        "../../../../tests/core-acceptance/cases/indexed-consuming-add.hew"
    ));
    let add = module
        .callables
        .iter()
        .find(|c| module.defs.name(c.declaration).to_string() == "add")
        .expect("Add implementation");
    assert_eq!(
        add.signature.params[0].passing,
        hew_sir::SemParamPassing::Consume
    );
    let main = module
        .functions
        .iter_mut()
        .find(|f| module.defs.path(f.declaration) == "main")
        .unwrap();
    assert_eq!(
        main.blocks
            .iter()
            .filter(
                |b| matches!(b.terminator, SemTerminator::Call { callee, .. } if callee == add.id)
            )
            .count(),
        3
    );

    // Recreate the bad transfer. Recovery must never refill from a moved owner.
    let copy = main
        .blocks
        .iter_mut()
        .flat_map(hew_sir::SemBlock::operations_mut)
        .find(|op| {
            matches!(op.kind, SemOpKind::CopyValue { .. })
                && op.results[0].ty == add.signature.params[0].ty
        })
        .expect("the consuming call needs an independent Label");
    let SemOpKind::CopyValue { source } = &copy.kind else {
        unreachable!()
    };
    let original = source.value;
    copy.kind = SemOpKind::Move {
        source: source.clone(),
    };
    let errors = verify_module(&module);
    assert!(errors.iter().any(|error| matches!(error.kind, hew_sir::SirDiagnosticKind::OwnershipLifetime { value, .. } if value == original)), "{errors:?}");
}
