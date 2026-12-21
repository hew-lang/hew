//! Fault exits share one cleanup ladder per body. A fault site jumps to the
//! rung for its remaining cleanup, so sites that owe the same releases reach
//! the same blocks and a body unwinds through one `resume_unwind`.

use hew_hir::{lower_program_host_target, ResolutionCtx};
use hew_sir::{
    place_lifetimes, verify_function_in_module, verify_module, BlockId, BoundaryDecision,
    ResourceRelease, SemBlock, SemFunction, SemModule, SemOpKind, SemTerminator, SirDiagnosticKind,
    SirLoweringStatus, SuspendKind,
};
use hew_types::{
    module_registry::ModuleRegistry, BuiltinType, Checker, ResolvedTy, TypeFactContext,
    TypeFactService,
};
use std::collections::BTreeMap;

const PRELUDE: &str = r#"#[resource]
type Lease {
    name: string;
}

impl Lease {
    fn close(consume self) {
        println("closed " + self.name);
    }
}

actor Store {
    receive fn get(key: string) -> i64 {
        key.len()
    }
}

fn join(text: string, n: i64) -> i64 {
    text.len() + n
}
"#;

/// Lower `body` with a `main` that runs `call` against a spawned `store`, so
/// the function under test is demanded.
fn lower_source(body: &str, call: &str) -> SemModule {
    let source = format!(
        "{PRELUDE}\n{body}\n\nfn main() {{\n    let store = spawn Store;\n    {call};\n}}\n"
    );
    let parsed = hew_parser::parse(&source);
    assert!(parsed.errors.is_empty(), "{:?}", parsed.errors);
    let mut checker = Checker::new(ModuleRegistry::new(Vec::new()));
    let facts = checker.check_program(&parsed.program);
    assert!(facts.errors.is_empty(), "{:?}", facts.errors);
    let hir = lower_program_host_target(&parsed.program, &facts, &ResolutionCtx);
    assert!(hir.diagnostics.is_empty(), "{:?}", hir.diagnostics);
    let lowered = hew_sir::lower_module(&hir.module, &facts);
    for status in &lowered.statuses {
        assert!(
            !matches!(status.status, SirLoweringStatus::Failed { .. }),
            "{}: {:?}",
            status.name,
            status.status
        );
    }
    let errors = verify_module(&lowered.module);
    assert!(errors.is_empty(), "{errors:#?}");
    lowered.module
}

fn function<'m>(module: &'m SemModule, suffix: &str) -> &'m SemFunction {
    module
        .functions
        .iter()
        .find(|function| function.name.ends_with(suffix))
        .unwrap_or_else(|| panic!("no function ends with {suffix}"))
}

fn block(function: &SemFunction, id: BlockId) -> &SemBlock {
    function
        .blocks
        .iter()
        .find(|block| block.id == id)
        .expect("block")
}

/// The block a fault landing jumps to: the top rung of its cleanup.
fn rung(function: &SemFunction, landing: BlockId) -> BlockId {
    match &block(function, landing).terminator {
        SemTerminator::Goto(edge) => edge.target,
        other => panic!("fault landing bb{} is not a jump: {other:?}", landing.0),
    }
}

/// Each ask borrows its stable receiver. Cancellation and unwind enter the
/// same cleanup suffix without destroying that receiver.
fn ask_suffixes(function: &SemFunction) -> Vec<BlockId> {
    function
        .blocks
        .iter()
        .filter_map(|site| match &site.terminator {
            SemTerminator::Suspend {
                kind: SuspendKind::Ask { .. },
                inputs,
                cancel,
                unwind,
                ..
            } => {
                let target = inputs.first().expect("ask target");
                assert_eq!(target.decision, BoundaryDecision::Borrow);
                let cancel = rung(function, cancel.target);
                let unwind = rung(function, unwind.target);
                assert_eq!(
                    cancel, unwind,
                    "one ask shares cancellation and unwind cleanup"
                );
                let destroys_target = chain(function, cancel)
                    .into_iter()
                    .flat_map(|id| &block(function, id).ops)
                    .any(|op| matches!(&op.kind, SemOpKind::DestroyValue { value } if value == &target.operand));
                assert!(
                    !destroys_target,
                    "ask cleanup must not destroy a borrowed receiver"
                );
                Some(cancel)
            }
            _ => None,
        })
        .collect()
}

fn resume_unwinds(function: &SemFunction) -> usize {
    function
        .blocks
        .iter()
        .filter(|block| matches!(block.terminator, SemTerminator::ResumeUnwind { .. }))
        .count()
}

/// The blocks a rung chain visits from `start`, following plain jumps.
fn chain(function: &SemFunction, start: BlockId) -> Vec<BlockId> {
    let mut visited = vec![start];
    let mut current = start;
    while let SemTerminator::Goto(edge) = &block(function, current).terminator {
        current = edge.target;
        visited.push(current);
    }
    visited
}

#[test]
fn borrowed_asks_share_the_remaining_fault_cleanup_suffix() {
    let module = lower_source(
        r#"fn pair(first: Store, second: Store) -> i64 fails ActorError {
    let lease = Lease { name: "a" };
    let one = first.get("k")?;
    let two = second.get("jj")?;
    one + two
}"#,
        "let _ = pair(store, store)",
    );
    let pair = function(&module, "pair");
    let rungs = ask_suffixes(pair);
    assert_eq!(rungs.len(), 2);
    let shared = rungs[0];
    assert!(
        rungs.iter().all(|&suffix| suffix == shared),
        "both borrowed asks enter the same remaining cleanup suffix: {rungs:?}"
    );
    assert_eq!(resume_unwinds(pair), 1, "one body, one unwind");
    let ends = chain(pair, shared)
        .into_iter()
        .flat_map(|id| &block(pair, id).ops)
        .filter(|op| matches!(op.kind, SemOpKind::EndLifetime { .. }))
        .count();
    assert_eq!(ends, 1, "the shared chain ends the lease once");
}

#[test]
fn a_site_with_one_more_temporary_enters_one_rung_above_the_shared_suffix() {
    let module = lower_source(
        r#"fn temp(store: Store) -> i64 fails ActorError {
    let lease = Lease { name: "a" };
    let one = store.get("k")?;
    join(f"t{one}", store.get("j")?)
}"#,
        "let _ = temp(store)",
    );
    let temp = function(&module, "temp");
    let rungs = ask_suffixes(temp);
    assert_eq!(rungs.len(), 2);
    let (without, with) = (chain(temp, rungs[0]), chain(temp, rungs[1]));
    let releases = |chain: &[BlockId], kind: fn(&SemOpKind) -> bool| {
        chain
            .iter()
            .filter(|&&id| block(temp, id).ops.iter().any(|op| kind(&op.kind)))
            .copied()
            .collect::<Vec<_>>()
    };
    let destroys = |kind: &SemOpKind| matches!(kind, SemOpKind::DestroyValue { .. });
    let ends = |kind: &SemOpKind| matches!(kind, SemOpKind::EndLifetime { .. });
    assert!(releases(&without, destroys).is_empty());
    assert_eq!(
        releases(&with, destroys).len(),
        1,
        "only the second ask still owns the temporary: {with:?}"
    );
    let lease = releases(&without, ends);
    assert_eq!(lease.len(), 1);
    assert_eq!(
        releases(&with, ends),
        lease,
        "after the temporary, the second ask continues into the first ask's lease rung"
    );
    assert_eq!(resume_unwinds(temp), 1);
}

#[test]
fn a_defer_rung_dispatches_its_outcome_and_no_other_fault_rung_does() {
    let module = lower_source(
        r#"fn deferred(store: Store) -> i64 fails ActorError {
    let lease = Lease { name: "a" };
    defer println("deferred");
    let one = store.get("k")?;
    let two = store.get("j")?;
    one + two
}"#,
        "let _ = deferred(store)",
    );
    let deferred = function(&module, "deferred");
    let rungs = ask_suffixes(deferred);
    assert_eq!(rungs.len(), 2);
    assert!(rungs.iter().all(|&suffix| suffix == rungs[0]));
    assert_eq!(resume_unwinds(deferred), 1);
    let after_finish = deferred
        .blocks
        .iter()
        .filter_map(|block| match &block.terminator {
            SemTerminator::FinishDefer { next, .. } => Some(next.target),
            _ => None,
        })
        .collect::<Vec<_>>();
    for block in &deferred.blocks {
        if let SemTerminator::CleanupDispatch { normal, fault } = &block.terminator {
            if normal.target == fault.target {
                assert!(
                    after_finish.contains(&block.id),
                    "bb{} dispatches a fault path that ran no defer",
                    block.id.0
                );
            }
        }
    }
}

#[test]
fn a_defer_reading_rewritten_places_keeps_one_shared_suffix() {
    // The deferred body reads `n` and `text` through their places, so every
    // ask borrows its target and runs the same deferred body whatever has
    // been stored there since.
    let mut module = lower_source(
        r#"fn track(store: Store, label: string) -> i64 fails ActorError {
    var n = 1;
    var text = label;
    defer println(f"{text} {n}");
    let one = store.get("k")?;
    n = 2;
    let two = store.get("jj")?;
    text = "replaced";
    let three = store.get("jjj")?;
    one + two + three + n
}"#,
        "let _ = track(store, \"label\")",
    );
    let track = function(&module, "track");
    let rungs = ask_suffixes(track);
    assert_eq!(rungs.len(), 3);
    assert!(rungs.iter().all(|&suffix| suffix == rungs[0]), "{rungs:?}");
    assert_eq!(resume_unwinds(track), 1);

    // A bare error has no affine request. Raw SIR can copy the error at
    // each `?`, with a fault exit for each copy. Last-use transfer turns
    // those reads into moves and retires the extra cleanup paths.
    hew_sir::transfer_module_dead_local_reads(&mut module);
    let errors = verify_module(&module);
    assert!(errors.is_empty(), "{errors:#?}");
    let track = function(&module, "track");
    let defers = track
        .blocks
        .iter()
        .filter(|block| matches!(block.terminator, SemTerminator::EnterDefer { .. }))
        .count();
    // One shared fault rung, one error return per `?` and the final value.
    assert_eq!(defers, 1 + rungs.len() + 1);
    assert_eq!(resume_unwinds(track), 1);
}

#[test]
fn moved_out_immutable_bindings_share_one_fault_defer_ladder() {
    // An immutable binding that every path has moved out, and that no pending
    // defer names, ends before the drain's defers run so earlier moves do not
    // multiply the fault defer rungs.
    let module = lower_source(
        r#"fn take_lease(consume lease: Lease) -> i64 {
    lease.name.len()
}

fn moved_sequence(store: Store) -> i64 fails ActorError {
    defer println("cleanup");
    let a = Lease { name: "a" };
    let t1 = take_lease(a);
    let one = store.get("k")?;
    let b = Lease { name: "b" };
    let t2 = take_lease(b);
    let two = store.get("jj")?;
    let c = Lease { name: "c" };
    let t3 = take_lease(c);
    let three = store.get("jjj")?;
    t1 + one + t2 + two + t3 + three
}"#,
        "let _ = moved_sequence(store)",
    );
    let moved = function(&module, "moved_sequence");
    let rungs = ask_suffixes(moved);
    assert_eq!(rungs.len(), 3);
    let enter_defer = |start| {
        chain(moved, start)
            .into_iter()
            .find(|id| {
                matches!(
                    block(moved, *id).terminator,
                    SemTerminator::EnterDefer { .. }
                )
            })
            .expect("defer rung")
    };
    let defer_rungs: Vec<_> = rungs.iter().map(|&start| enter_defer(start)).collect();
    assert!(
        defer_rungs.iter().all(|&id| id == defer_rungs[0]),
        "all three asks share one fault defer rung: {defer_rungs:?}"
    );
    assert_eq!(resume_unwinds(moved), 1);
}

const FAULTING_RESOURCE: &str = r#"
#[resource]
type R { fault: bool; }
impl R {
    fn close(consume self) {
        if self.fault { panic("close failed"); }
    }
}
"#;

#[test]
fn raw_sir_requires_the_actor_call_release_recipe() {
    let mut module = lower_source("", "let _ = store.get(\"k\")");
    let result = ResolvedTy::named_builtin(
        BuiltinType::Result,
        vec![ResolvedTy::I64, ResolvedTy::String],
    );
    let ty = ResolvedTy::named_builtin(BuiltinType::ActorCall, vec![result]);
    let mut facts = TypeFactService::new(TypeFactContext::default(), BTreeMap::new());
    facts.require(&ty).unwrap();
    module.type_facts.extend(facts.into_rows());
    module
        .resources
        .insert(ty.clone(), ResourceRelease::ActorCall);
    module.release_effects = module.derive_release_effects();
    let diagnostics = verify_module(&module);
    assert!(diagnostics.is_empty(), "{diagnostics:#?}");
    assert!(module.release_effects[&ty].whole.may_fault);

    module.resources.remove(&ty).unwrap();
    // Recomputing the effects must not certify the missing recipe.
    module.release_effects = module.derive_release_effects();
    assert!(!module.release_effects[&ty].whole.may_fault);
    let diagnostics = verify_module(&module);
    assert!(
        diagnostics.iter().any(|diagnostic| matches!(
            &diagnostic.kind,
            SirDiagnosticKind::InvalidResourceType { ty: rejected, reason }
                if rejected == &ty && reason == "resource type has no checked release contract"
        )),
        "{diagnostics:#?}"
    );
}

#[test]
fn raw_sir_rejects_forged_or_missing_release_effects() {
    let mut module = lower_source(
        &format!("{FAULTING_RESOURCE}\nfn finish(consume resource: R) {{}}"),
        "finish(R { fault: true })",
    );
    let ty = function(&module, "finish").params[0].ty.clone();
    let finish = module
        .functions
        .iter_mut()
        .find(|body| body.name.ends_with("finish"))
        .unwrap();
    let dispatch = finish
        .blocks
        .iter_mut()
        .find(|block| matches!(block.terminator, SemTerminator::CleanupDispatch { .. }))
        .unwrap();
    let SemTerminator::CleanupDispatch { normal, .. } = &dispatch.terminator else {
        unreachable!()
    };
    dispatch.terminator = SemTerminator::Goto(normal.clone());
    assert!(
        !verify_module(&module).is_empty(),
        "unwind is required with genuine effects"
    );

    let effects = module.release_effects.get_mut(&ty).unwrap();
    assert!(effects.whole.may_fault);
    effects.whole.may_fault = false;
    let assert_refused = |module: &SemModule, expected: &str| {
        let body = function(module, "finish");
        for (query, diagnostics) in [
            ("verify_module", verify_module(module)),
            (
                "verify_function_in_module",
                verify_function_in_module(module, body),
            ),
            (
                "place_lifetimes",
                place_lifetimes(module, body).unwrap_err(),
            ),
        ] {
            assert!(
                diagnostics.iter().any(|diagnostic| matches!(
                    &diagnostic.kind,
                    SirDiagnosticKind::InvalidResourceType { ty: rejected, reason }
                        if rejected == &ty && reason == expected
                )),
                "{query}: {diagnostics:#?}"
            );
        }
    };
    assert_refused(
        &module,
        "release effects disagree with the checked release recipe",
    );
    module.release_effects.remove(&ty).unwrap();
    assert_refused(&module, "managed type has no release effects row");
}

#[test]
fn projected_cleanup_dispatches_only_for_occupied_faulting_leaves() {
    let module = lower_source(
        &format!(r"{FAULTING_RESOURCE}
type Pair {{ r: R; }}
type Two {{ r: R; remaining: R; }}
fn take(consume pair: Pair) -> R {{ pair.r }}
fn take_one(consume pair: Two) -> R {{ pair.r }}"),
        "take(Pair { r: R { fault: false } }).close();\n    take_one(Two { r: R { fault: false }, remaining: R { fault: true } }).close()",
    );
    let dispatches = |name| {
        function(&module, name)
            .blocks
            .iter()
            .filter(|block| matches!(block.terminator, SemTerminator::CleanupDispatch { .. }))
            .count()
    };
    assert_eq!(dispatches("take"), 0);
    assert_eq!(dispatches("take_one"), 1);
}
