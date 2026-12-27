//! Small, verifier-backed SIR canonicalization passes.
//!
//! This module intentionally starts with CFG canonicalization rather than a
//! general pass manager. A pass assumes a module that already verifies and
//! rewrites it in place; the caller verifies once after the last pass, so a
//! pipeline pays for one whole-module verification, not one per pass.

use std::collections::{BTreeMap, BTreeSet};

use crate::element_loans::next_identities;
use crate::ownership::TypeFactTable;
use crate::verify::verify_cfg_discard_safety;
use crate::{
    build_cfg_index, BlockId, CallableId, SemFunction, SemModule, SemOpKind, SemTerminator,
    SirDiagnostic, ValueId,
};

/// Stable result facts from one constant-CFG canonicalization.
///
/// `removed_blocks` and `block_remap` refer to the input function's block
/// identities. Value and operation identities are intentionally not remapped:
/// they are semantic identities rather than vector positions.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct CfgCanonicalizationReport {
    /// Number of direct constant boolean branches replaced with their selected
    /// edge.
    pub folded_branches: usize,
    /// Former identities of blocks unreachable after branch folding.
    pub removed_blocks: Vec<BlockId>,
    /// Every retained former block identity and its canonical new identity.
    pub block_remap: BTreeMap<BlockId, BlockId>,
}

/// Canonicalize every body of a verified module in place.
///
/// The module form preserves callable-table validation around direct calls and
/// is the intended SIR-to-MIR pipeline boundary. The module must already pass
/// [`crate::verify_module`] and the caller verifies it again after the last pass.
///
/// # Errors
///
/// Returns the diagnostics of the first body whose canonical form no longer
/// verifies. The module is then partly rewritten and must be discarded.
pub fn canonicalize_module_constant_cfg(
    module: &mut SemModule,
) -> Result<Vec<(CallableId, CfgCanonicalizationReport)>, Vec<SirDiagnostic>> {
    let SemModule {
        defs,
        type_facts,
        aggregate_shapes,
        variant_shapes,
        resources,
        callables,
        closures,
        callable_specializations,
        actors,
        supervisors,
        vtables,
        offloads,
        release_effects,
        functions,
        ..
    } = module;
    // The callables are not touched by a CFG rewrite, so one index over them
    // serves every body.
    let context = crate::verify::callable_context(
        defs,
        callables,
        closures,
        callable_specializations,
        actors,
        supervisors,
        vtables,
        offloads,
        release_effects,
    );
    let mut reports = Vec::with_capacity(functions.len());
    for function in functions {
        let report = canonicalize_verified_function(
            defs,
            function,
            Some(&context),
            type_facts,
            aggregate_shapes,
            variant_shapes,
            resources,
        )?;
        reports.push((function.callable, report));
    }
    Ok(reports)
}

fn canonicalize_verified_function(
    defs: &hew_types::DefTable,
    function: &mut SemFunction,
    callable_context: Option<&crate::verify::CallableContext<'_>>,
    facts: &TypeFactTable,
    aggregate_shapes: &[crate::SemAggregateShape],
    variant_shapes: &[crate::SemVariantShape],
    resources: &std::collections::BTreeMap<hew_types::ResolvedTy, crate::ResourceRelease>,
) -> Result<CfgCanonicalizationReport, Vec<SirDiagnostic>> {
    let before_folding = function.clone();
    let constants = direct_bool_constants(function);
    let initial_cfg = build_cfg_index(function);
    let mut folded_branches = 0;

    for block in &mut function.blocks {
        if !initial_cfg.is_reachable(block.id) {
            continue;
        }
        let selected = match &block.terminator {
            SemTerminator::Branch {
                condition,
                then_target,
                else_target,
            } => constants.get(&condition.value).map(|is_true| {
                if *is_true {
                    then_target.clone()
                } else {
                    else_target.clone()
                }
            }),
            SemTerminator::Return { .. }
            | SemTerminator::Materialize { .. }
            | SemTerminator::CheckedBinary { .. }
            | SemTerminator::SwitchVariant { .. }
            | SemTerminator::Call { .. }
            | SemTerminator::WireCodec { .. }
            | SemTerminator::RtCall { .. }
            | SemTerminator::ExternCall { .. }
            | SemTerminator::ActorCall { .. }
            | SemTerminator::ValueCall { .. }
            | SemTerminator::IndirectCall { .. }
            | SemTerminator::DynCall { .. }
            | SemTerminator::Goto(_)
            | SemTerminator::Trap { .. }
            | SemTerminator::EnterDefer { .. }
            | SemTerminator::FinishDefer { .. }
            | SemTerminator::CleanupDispatch { .. }
            | SemTerminator::RecoverFault { .. }
            | SemTerminator::CheckedRaiseFault { .. }
            | SemTerminator::Panic { .. }
            | SemTerminator::Safepoint { .. }
            | SemTerminator::Suspend { .. }
            | SemTerminator::ResumeUnwind { .. }
            | SemTerminator::Unreachable => None,
        };
        if let Some(edge) = selected {
            // Retain the whole selected edge: its forwarded values are part of
            // the CFG meaning, and §1.4 pins their ownership kinds to the
            // target's block arguments.
            block.terminator = SemTerminator::Goto(edge);
            folded_branches += 1;
        }
    }

    // Keep the verifier boundary at the actual CFG rewrite, not only at the
    // public call boundary. This deliberately makes dead-block compaction a
    // separate audited transformation: later passes can follow this shape
    // without inventing a second validation convention.
    // A body with no folded branch is the verified input, byte for byte.
    if folded_branches > 0 {
        let diagnostics = crate::verify::verify_function_with_context(
            defs,
            function,
            callable_context,
            facts,
            aggregate_shapes,
            variant_shapes,
            resources,
        );
        if !diagnostics.is_empty() {
            return Err(diagnostics);
        }
    }
    if folded_branches > 0 && !verify_cfg_discard_safety(&before_folding, function).is_empty() {
        // Constant folding is optional. If removing the unselected region
        // would erase a trap or ownership obligation, retain the original
        // verified CFG instead of turning a refused optimization into a
        // compilation failure.
        *function = before_folding;
        folded_branches = 0;
    }

    let post_fold_cfg = build_cfg_index(function);
    let (removed_blocks, block_remap) = compact_unreachable(function, post_fold_cfg.reachable());
    let compacted = !removed_blocks.is_empty() || block_remap.iter().any(|(old, new)| old != new);
    if compacted {
        let diagnostics = crate::verify::verify_function_with_context(
            defs,
            function,
            callable_context,
            facts,
            aggregate_shapes,
            variant_shapes,
            resources,
        );
        if !diagnostics.is_empty() {
            return Err(diagnostics);
        }
    }
    Ok(CfgCanonicalizationReport {
        folded_branches,
        removed_blocks,
        block_remap,
    })
}

fn direct_bool_constants(function: &SemFunction) -> BTreeMap<ValueId, bool> {
    let mut constants = BTreeMap::new();
    for operation in function.blocks.iter().flat_map(crate::SemBlock::operations) {
        if let (SemOpKind::ConstBool(value), [result]) =
            (&operation.kind, operation.results.as_slice())
        {
            constants.insert(result.id, *value);
        }
    }
    constants
}

fn compact_unreachable(
    function: &mut SemFunction,
    reachable: &BTreeSet<BlockId>,
) -> (Vec<BlockId>, BTreeMap<BlockId, BlockId>) {
    let removed_blocks = function
        .blocks
        .iter()
        .filter_map(|block| (!reachable.contains(&block.id)).then_some(block.id))
        .collect::<Vec<_>>();

    // Make the entry block `bb0` while retaining former order for all other
    // reachable blocks. That gives deterministic dumps even for hand-built
    // SIR whose entry started at a nonzero canonical block index.
    let mut retained = Vec::with_capacity(function.blocks.len() - removed_blocks.len());
    let entry = function.entry;
    retained.extend(
        function
            .blocks
            .iter()
            .filter(|block| block.id == entry && reachable.contains(&block.id))
            .cloned(),
    );
    retained.extend(
        function
            .blocks
            .iter()
            .filter(|block| block.id != entry && reachable.contains(&block.id))
            .cloned(),
    );

    let block_remap = retained
        .iter()
        .enumerate()
        .map(|(index, block)| {
            (
                block.id,
                BlockId(
                    u32::try_from(index)
                        .expect("SIR block count exceeds the module-local ID range"),
                ),
            )
        })
        .collect::<BTreeMap<_, _>>();

    for block in &mut retained {
        let former = block.id;
        block.id = *block_remap
            .get(&former)
            .expect("every retained SIR block must have a canonical remap");
        block.terminator.visit_successors_mut(|edge| {
            edge.target = *block_remap
                .get(&edge.target)
                .expect("a verified reachable SIR edge must target a retained block");
        });
    }
    function.entry = *block_remap
        .get(&entry)
        .expect("a verified SIR entry must be reachable");
    function.blocks = retained;
    // A registration and its elaborated body are one fact. When every entry
    // for an action is proven unreachable — the drain sits behind a diverging
    // sibling body, say — the registration leaves with them.
    let entered = function
        .blocks
        .iter()
        .filter_map(|block| match block.terminator {
            SemTerminator::EnterDefer { defer, .. } => defer,
            _ => None,
        })
        .collect::<BTreeSet<_>>();
    for block in &mut function.blocks {
        block.ops.retain(|op| match op.kind {
            SemOpKind::RegisterDefer { defer, .. } => entered.contains(&defer),
            _ => true,
        });
    }
    // Source binding rows name definitions, including loop-carried versions.
    // Once a proven unreachable block is removed, its value-only debug rows
    // must leave with it; otherwise they name values absent from valid IR.
    let mut values = function
        .params
        .iter()
        .map(|param| param.value)
        .collect::<BTreeSet<_>>();
    for block in &function.blocks {
        values.extend(block.args.iter().map(|arg| arg.value));
        values.extend(
            block
                .ops
                .iter()
                .flat_map(|op| op.results.iter().map(|result| result.id)),
        );
        block.terminator.visit_results(|result| {
            values.insert(result.id);
        });
    }
    function.bindings.retain(|binding| match binding.target {
        crate::BindingTarget::Value(value) => values.contains(&value),
        crate::BindingTarget::Place(_) => true,
    });

    (removed_blocks, block_remap)
}

/// Local roots whose copying read became a transfer, per body.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct DeadLocalTransferReport {
    /// Operations rewritten from `load.copy` to `load.take`.
    pub transferred_reads: Vec<crate::OpId>,
}

/// Transfer a local's contents at its last read instead of copying them.
///
/// A local place read as a copy hands the consumer an independent owner and
/// leaves the place holding its own. When nothing reads the place again before
/// it is overwritten or its lifetime ends, the copy's remaining consumer is
/// the release that follows, so the read transfers the contents instead and
/// the place is left uninitialized.
///
/// Whole local roots with structural copies or immutable value retains can
/// transfer. Affine retains keep their observable count and close contracts.
///
/// # Errors
///
/// The module must already pass [`crate::verify_module`] and the caller verifies it
/// again after the last pass.
pub fn transfer_module_dead_local_reads(
    module: &mut SemModule,
) -> Vec<(CallableId, DeadLocalTransferReport)> {
    let SemModule {
        defs,
        type_facts,
        aggregate_shapes,
        resources,
        functions,
        ..
    } = module;
    functions
        .iter_mut()
        .map(|function| {
            let transferred_reads =
                transfer_dead_local_reads(defs, function, aggregate_shapes, type_facts, resources);
            (
                function.callable,
                DeadLocalTransferReport { transferred_reads },
            )
        })
        .collect()
}

/// Apply the transfers that `propose` finds and the verifier accepts.
///
/// `propose` rewrites the given reads, or every read it can. A refused
/// proposal is halved until the reads that stand in its way are alone.
fn transfer_accepted(
    checks: &crate::verify::BodyChecks<'_>,
    function: &mut SemFunction,
    propose: &mut Proposer<'_>,
) {
    let mut attempts = crate::element_loans::MAX_ATTEMPTS;
    let mut pending: Vec<Option<Vec<crate::OpId>>> = vec![None];
    while let Some(only) = pending.pop() {
        let Some((proposed, transferred)) = propose(function, only.as_deref()) else {
            continue;
        };
        attempts -= 1;
        if checks.accept(&proposed) {
            *function = proposed;
        } else if transferred.len() > 1 {
            let (first, second) = transferred.split_at(transferred.len() / 2);
            pending.push(Some(second.to_vec()));
            pending.push(Some(first.to_vec()));
        }
        if attempts == 0 {
            return;
        }
    }
}

type Proposer<'a> =
    dyn FnMut(&SemFunction, Option<&[crate::OpId]>) -> Option<(SemFunction, Vec<crate::OpId>)> + 'a;

/// Transfer a field's contents at its last read instead of copying them.
///
/// The rest of the record stays where it is, so this only applies while the
/// verifier can account for the hole: until the field or the whole local is
/// written again or the local ends. A body it refuses keeps those copies.
pub(crate) fn transfer_module_dead_field_reads(module: &mut SemModule) {
    let (checks, functions) = crate::verify::BodyChecks::split(module);
    let mut silent = checks.silent_types();
    for function in functions {
        // A moved field is released before the record that held it, so this
        // must not be observable.
        let copied: BTreeSet<_> = function
            .blocks
            .iter()
            .flat_map(crate::SemBlock::operations)
            .filter_map(|operation| match operation.kind {
                SemOpKind::LoadCopy { place } => Some(place),
                _ => None,
            })
            .filter(|place| {
                let place = &function.places[place.0 as usize];
                matches!(place.origin, crate::PlaceOrigin::Aggregate { .. })
                    && silent.contains(&place.ty)
            })
            .collect();
        if copied.is_empty() {
            continue;
        }
        transfer_accepted(&checks, function, &mut |function, only| {
            let mut proposed = function.clone();
            let transferred = transfer_dead_reads(
                checks.defs,
                &mut proposed,
                checks.aggregates,
                checks.facts,
                checks.resources,
                &|plan, roots, place, operation| {
                    copied.contains(&place)
                        && only.is_none_or(|only| only.contains(&operation))
                        && plan.projection(place).is_some_and(|found| {
                            !found.path.is_empty()
                                && matches!(found.root, crate::OwnerRoot::Local(root)
                                    if roots.contains(&root))
                        })
                },
            );
            (!transferred.is_empty()).then_some((proposed, transferred))
        });
    }
}

/// Let a match consume the enum it tests when only its empty arms keep it.
///
/// An arm without an owned payload can rebuild the value from its tag, so the
/// arms that do carry one receive the original contents instead of a copy.
/// A match the verifier refuses keeps its copy.
pub(crate) fn transfer_module_matched_locals(module: &mut SemModule) {
    let (checks, functions) = crate::verify::BodyChecks::split(module);
    let mut silent = checks.silent_types();
    for function in functions {
        transfer_accepted(&checks, function, &mut |function, only| {
            transfer_matched_locals(&checks, &mut silent, function, only)
        });
    }
}

/// One match whose scrutinee is a copy of a local.
struct MatchedLocal {
    /// The copy of the local, its block and the edge taken once it is made.
    operation: crate::OpId,
    source: BlockId,
    normal: crate::Edge,
    place: crate::PlaceId,
    /// The block that switches on the copy, and the arms that must rebuild it.
    switch: BlockId,
    rebuilt: Vec<usize>,
}

fn transfer_matched_locals(
    checks: &crate::verify::BodyChecks<'_>,
    silent: &mut crate::element_loans::SilentTypes<'_>,
    function: &SemFunction,
    only: Option<&[crate::OpId]>,
) -> Option<(SemFunction, Vec<crate::OpId>)> {
    let switches = function
        .blocks
        .iter()
        .any(|block| matches!(block.terminator, SemTerminator::SwitchVariant { .. }));
    if !switches {
        return None;
    }
    let plan = crate::projection::place_plan_for_body(
        checks.defs,
        function,
        checks.aggregates,
        checks.facts,
        checks.resources,
    )
    .ok()?;
    let roots = transferable_roots(function, &plan, checks.facts);
    let mut matched = matched_locals(function, &plan, &roots)?;
    // A payload that moves out is released before the local's scope ends.
    matched.retain(|local| {
        only.is_none_or(|only| only.contains(&local.operation))
            && silent.contains(&function.places[local.place.0 as usize].ty)
    });
    if matched.is_empty() {
        return None;
    }
    let mut proposed = function.clone();
    let (mut next_value, mut next_op) = next_identities(function);
    let mut next_block = function.blocks.iter().map(|block| block.id.0).max()? + 1;
    let mut added = Vec::new();
    for local in &matched {
        let ty = &function.places[local.place.0 as usize].ty;
        for block in &mut proposed.blocks {
            if block.id == local.source {
                let SemTerminator::Materialize { operation, .. } = &block.terminator else {
                    return None;
                };
                let mut operation = operation.as_ref().clone();
                operation.kind = SemOpKind::LoadTake { place: local.place };
                block.ops.push(operation);
                block.terminator = SemTerminator::Goto(local.normal.clone());
            }
            if block.id != local.switch {
                continue;
            }
            let provenance = block.terminator_provenance.clone();
            let SemTerminator::SwitchVariant { shape, arms, .. } = &mut block.terminator else {
                return None;
            };
            for &index in &local.rebuilt {
                let arm = &mut arms[index];
                let value = ValueId(next_value);
                let target = crate::Edge {
                    target: BlockId(next_block),
                    args: Vec::new(),
                };
                added.push(crate::SemBlock {
                    id: target.target,
                    args: Vec::new(),
                    ops: vec![
                        crate::SemOp {
                            id: crate::OpId(next_op),
                            results: vec![crate::ValueDef {
                                id: value,
                                ty: ty.clone(),
                                own: crate::OwnKind::Owned,
                            }],
                            kind: SemOpKind::VariantMake {
                                shape: *shape,
                                variant: arm.variant,
                                fields: Vec::new(),
                            },
                            provenance: crate::Provenance::Synthesized,
                        },
                        crate::SemOp {
                            id: crate::OpId(next_op + 1),
                            results: Vec::new(),
                            kind: SemOpKind::StoreInit {
                                place: local.place,
                                value: crate::Operand { value },
                            },
                            provenance: crate::Provenance::Synthesized,
                        },
                    ],
                    terminator: SemTerminator::Goto(std::mem::replace(&mut arm.target, target)),
                    terminator_provenance: provenance.clone(),
                });
                next_value += 1;
                next_op += 2;
                next_block += 1;
            }
        }
    }
    proposed.blocks.extend(added);
    let reachable = build_cfg_index(&proposed).rpo().iter().copied().collect();
    compact_unreachable(&mut proposed, &reachable);
    let transferred = matched.iter().map(|local| local.operation).collect();
    Some((proposed, transferred))
}

/// Find the matches whose payload arms are finished with the local they test.
fn matched_locals(
    function: &SemFunction,
    plan: &crate::PlacePlan,
    roots: &BTreeSet<crate::PlaceId>,
) -> Option<Vec<MatchedLocal>> {
    let cfg = build_cfg_index(function);
    let blocks: BTreeMap<BlockId, &crate::SemBlock> = function
        .blocks
        .iter()
        .map(|block| (block.id, block))
        .collect();
    let mut candidates = Vec::new();
    for block in &function.blocks {
        let SemTerminator::Materialize {
            operation, normal, ..
        } = &block.terminator
        else {
            continue;
        };
        let SemOpKind::LoadCopy { place } = operation.kind else {
            continue;
        };
        let target = blocks[&normal.target];
        if let (
            SemTerminator::SwitchVariant {
                scrutinee, arms, ..
            },
            [arg],
            true,
        ) = (
            &target.terminator,
            target.args.as_slice(),
            target.ops.is_empty(),
        ) {
            if roots.contains(&place)
                && arg.value == scrutinee.value
                && cfg.predecessors_of(target.id).len() == 1
            {
                candidates.push((operation.id, block.id, normal, place, target.id, arms));
            }
        }
    }
    if candidates.is_empty() {
        return None;
    }
    let defers = crate::defer::plan(function).ok()?;
    let flow = PlaceFlow::new(function, plan, roots);
    let live = flow.live_out_sets(function, &defers);
    let mut matched = Vec::new();
    for (operation, source, normal, place, switch, arms) in candidates {
        let kept = |arm: &crate::SemVariantArm| {
            let mut needs = live.get(&arm.target.target)?.clone();
            for operation in blocks[&arm.target.target].operations().rev() {
                flow.step(&operation.kind, &mut needs);
            }
            Some(!flow.dead(place, &needs))
        };
        let rebuilt: Option<Vec<usize>> = arms
            .iter()
            .enumerate()
            .filter_map(|(index, arm)| match kept(arm) {
                Some(false) => None,
                Some(true) if arm.fields.is_empty() => Some(Some(index)),
                _ => Some(None),
            })
            .collect();
        if let Some(rebuilt) = rebuilt {
            matched.push(MatchedLocal {
                operation,
                source,
                normal: normal.clone(),
                place,
                switch,
                rebuilt,
            });
        }
    }
    (!matched.is_empty()).then_some(matched)
}

/// The copying reads of whole locals that this body can turn into moves.
pub(crate) fn dead_local_reads(
    defs: &hew_types::DefTable,
    function: &SemFunction,
    aggregate_shapes: &[crate::SemAggregateShape],
    facts: &TypeFactTable,
) -> Vec<crate::OpId> {
    // Only a record's own `close` body needs its release recipe here, and a
    // resource never transfers.
    transfer_dead_local_reads(
        defs,
        &mut function.clone(),
        aggregate_shapes,
        facts,
        &BTreeMap::new(),
    )
}

/// Rewrite one body's dead-after copying reads and report the operations moved.
fn transfer_dead_local_reads(
    defs: &hew_types::DefTable,
    function: &mut SemFunction,
    aggregate_shapes: &[crate::SemAggregateShape],
    facts: &TypeFactTable,
    resources: &std::collections::BTreeMap<hew_types::ResolvedTy, crate::ResourceRelease>,
) -> Vec<crate::OpId> {
    transfer_dead_reads(
        defs,
        function,
        aggregate_shapes,
        facts,
        resources,
        &|_, roots, place, _| roots.contains(&place),
    )
}

type Eligible<'a> =
    dyn Fn(&crate::PlacePlan, &BTreeSet<crate::PlaceId>, crate::PlaceId, crate::OpId) -> bool + 'a;

/// Transfer the reads that `eligible` admits and nothing reads after.
fn transfer_dead_reads(
    defs: &hew_types::DefTable,
    function: &mut SemFunction,
    aggregate_shapes: &[crate::SemAggregateShape],
    facts: &TypeFactTable,
    resources: &std::collections::BTreeMap<hew_types::ResolvedTy, crate::ResourceRelease>,
    eligible: &Eligible<'_>,
) -> Vec<crate::OpId> {
    let Ok(plan) =
        crate::projection::place_plan_for_body(defs, function, aggregate_shapes, facts, resources)
    else {
        return Vec::new();
    };
    let roots = transferable_roots(function, &plan, facts);
    let types: BTreeMap<_, _> = function
        .places
        .iter()
        .map(|place| (place.id, transfers(&place.ty, facts)))
        .collect();
    let transferable = |place: crate::PlaceId, operation: crate::OpId| {
        types.get(&place).copied().unwrap_or(false) && eligible(&plan, &roots, place, operation)
    };
    let reads_any = function
        .blocks
        .iter()
        .flat_map(crate::SemBlock::operations)
        .any(|operation| {
            matches!(operation.kind, SemOpKind::LoadCopy { place }
                if transferable(place, operation.id))
        });
    if !reads_any {
        return Vec::new();
    }
    let Ok(defers) = crate::defer::plan(function) else {
        return Vec::new();
    };
    let flow = PlaceFlow::new(function, &plan, &roots);
    let live = flow.live_out_sets(function, &defers);

    let mut transferred = Vec::new();
    for block in &mut function.blocks {
        let Some(live_out) = live.get(&block.id) else {
            continue;
        };
        let mut after = live_out.clone();
        // A dead local can move out without acquiring storage. Once that
        // checked copy becomes a take, its failure edge no longer exists.
        let checked_take = match &mut block.terminator {
            SemTerminator::Materialize {
                operation, normal, ..
            } => {
                let take = match operation.kind {
                    SemOpKind::LoadCopy { place }
                        if transferable(place, operation.id) && flow.dead(place, &after) =>
                    {
                        Some(place)
                    }
                    _ => None,
                };
                if let Some(place) = take {
                    operation.kind = SemOpKind::LoadTake { place };
                    transferred.push(operation.id);
                    flow.step(&operation.kind, &mut after);
                    Some((operation.as_ref().clone(), normal.clone()))
                } else {
                    flow.step(&operation.kind, &mut after);
                    None
                }
            }
            _ => None,
        };
        for operation in block.ops.iter_mut().rev() {
            if let SemOpKind::LoadCopy { place } = operation.kind {
                if transferable(place, operation.id) && flow.dead(place, &after) {
                    operation.kind = SemOpKind::LoadTake { place };
                    transferred.push(operation.id);
                }
            }
            flow.step(&operation.kind, &mut after);
        }
        if let Some((operation, normal)) = checked_take {
            block.ops.push(operation);
            block.terminator = SemTerminator::Goto(normal);
        }
    }
    if !transferred.is_empty() {
        let reachable = build_cfg_index(function).rpo().iter().copied().collect();
        compact_unreachable(function, &reachable);
    }
    transferred.sort_unstable();
    transferred
}

/// Whether moving a value of `ty` instead of copying it keeps the program's
/// observable counts and closes.
fn transfers(ty: &hew_types::ResolvedTy, facts: &TypeFactTable) -> bool {
    facts
        .get(&hew_types::TypeInstanceKey(ty.clone()))
        .is_some_and(|row| {
            matches!(
                row.clone,
                hew_types::CloneKind::DeepCopy | hew_types::CloneKind::FieldWise
            ) || (row.class == hew_types::ValueClass::CowValue
                && row.clone == hew_types::CloneKind::Retain)
        })
}

/// Whole local roots whose value copies or immutable retains can transfer.
fn transferable_roots(
    function: &SemFunction,
    plan: &crate::PlacePlan,
    facts: &TypeFactTable,
) -> BTreeSet<crate::PlaceId> {
    // A loan of any leaf reads the root's contents, so the root's eligibility
    // follows the loan's root rather than the borrowed place itself.
    let local_root = |place: crate::PlaceId| match plan.projection(place).map(|found| found.root) {
        Some(crate::OwnerRoot::Local(root)) => Some(root),
        _ => None,
    };
    // Track each loan independently. A closed loan of the same root
    // cannot stand in for another loan without an end marker.
    let mut loans = BTreeMap::new();
    let mut closed = BTreeSet::new();
    for operation in function.blocks.iter().flat_map(crate::SemBlock::operations) {
        match (&operation.kind, operation.results.as_slice()) {
            (SemOpKind::LoadBorrow { place }, [result]) => {
                if let Some(root) = local_root(*place) {
                    loans.insert(result.id, root);
                }
            }
            (SemOpKind::EndBorrow { borrow }, _) => {
                closed.insert(borrow.value);
            }
            _ => {}
        }
    }
    let open_borrows: BTreeSet<_> = loans
        .into_iter()
        .filter_map(|(value, root)| (!closed.contains(&value)).then_some(root))
        .collect();
    function
        .places
        .iter()
        .filter(|place| place.origin == crate::PlaceOrigin::Local)
        .filter(|place| {
            plan.projection(place.id)
                .is_some_and(|projection| projection.path.is_empty())
        })
        .filter(|place| {
            // A loan that never ends could still be reading the contents where
            // liveness sees nothing; leave those roots to their copies.
            !open_borrows.contains(&place.id)
        })
        .filter(|place| transfers(&place.ty, facts))
        .map(|place| place.id)
        .collect()
}

/// Something after this point needs what a place holds now.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
enum Need {
    /// The place, with everything inside it, is read.
    Contents(crate::PlaceId),
    /// The place is written, so whatever contains it must still be there.
    Container(crate::PlaceId),
}

/// Backward liveness of the contents of transferable local roots.
struct PlaceFlow<'a> {
    /// Every place in a transferable root, with that root and the fields
    /// selected below it.
    paths: BTreeMap<crate::PlaceId, (crate::PlaceId, Vec<u32>)>,
    /// Borrow values mapped to the place they read.
    borrowed: BTreeMap<ValueId, crate::PlaceId>,
    roots: &'a BTreeSet<crate::PlaceId>,
}

impl<'a> PlaceFlow<'a> {
    fn new(
        function: &SemFunction,
        plan: &crate::PlacePlan,
        roots: &'a BTreeSet<crate::PlaceId>,
    ) -> Self {
        let mut paths = BTreeMap::new();
        for place in &function.places {
            if let Some(projection) = plan.projection(place.id) {
                if let crate::OwnerRoot::Local(root) = projection.root {
                    if roots.contains(&root) {
                        let fields = projection.path.iter().map(|step| step.field).collect();
                        paths.insert(place.id, (root, fields));
                    }
                }
            }
        }
        let mut borrowed = BTreeMap::new();
        for operation in function.blocks.iter().flat_map(crate::SemBlock::operations) {
            if let (SemOpKind::LoadBorrow { place }, [result]) =
                (&operation.kind, operation.results.as_slice())
            {
                if paths.contains_key(place) {
                    borrowed.insert(result.id, *place);
                }
            }
        }
        Self {
            paths,
            borrowed,
            roots,
        }
    }

    /// Whether `outer` is `inner` or contains it.
    fn contains(&self, outer: crate::PlaceId, inner: crate::PlaceId) -> bool {
        match (self.paths.get(&outer), self.paths.get(&inner)) {
            (Some((outer_root, outer)), Some((inner_root, inner))) => {
                outer_root == inner_root && inner.starts_with(outer)
            }
            _ => false,
        }
    }

    /// Whether nothing later needs the contents of `place`.
    fn dead(&self, place: crate::PlaceId, live: &BTreeSet<Need>) -> bool {
        !live.iter().any(|need| match *need {
            Need::Contents(read) => self.contains(place, read) || self.contains(read, place),
            Need::Container(written) => {
                self.contains(place, written) && !self.contains(written, place)
            }
        })
    }

    /// Update the needs backwards across one operation.
    fn step(&self, kind: &SemOpKind, live: &mut BTreeSet<Need>) {
        // A store or a lifetime end replaces the contents without reading
        // them; every other mention needs them.
        match kind {
            SemOpKind::AllocPlace { place }
            | SemOpKind::StoreInit { place, .. }
            | SemOpKind::StoreAssign { place, .. }
            | SemOpKind::EndLifetime { place }
                if self.paths.contains_key(place) =>
            {
                live.retain(|need| match *need {
                    Need::Contents(inner) | Need::Container(inner) => !self.contains(*place, inner),
                });
                if !self.roots.contains(place) {
                    live.insert(Need::Container(*place));
                }
                return;
            }
            SemOpKind::EndBorrow { borrow } => {
                if let Some(place) = self.borrowed.get(&borrow.value) {
                    live.insert(Need::Contents(*place));
                }
            }
            _ => {}
        }
        kind.visit_places(|place| {
            if self.paths.contains_key(&place) {
                live.insert(Need::Contents(place));
            }
        });
    }

    /// Live-out sets per reachable block, to a fixed point over the CFG.
    fn live_out_sets(
        &self,
        function: &SemFunction,
        defers: &crate::defer::Plan,
    ) -> BTreeMap<BlockId, BTreeSet<Need>> {
        let cfg = build_cfg_index(function);
        let order: Vec<BlockId> = cfg.rpo().iter().rev().copied().collect();
        let mut live_in: BTreeMap<BlockId, BTreeSet<Need>> = BTreeMap::new();
        let mut live_out: BTreeMap<BlockId, BTreeSet<Need>> = BTreeMap::new();
        let blocks: BTreeMap<BlockId, &crate::SemBlock> = function
            .blocks
            .iter()
            .map(|block| (block.id, block))
            .collect();
        let mut changed = true;
        while changed {
            changed = false;
            for &id in &order {
                let Some(block) = blocks.get(&id) else {
                    continue;
                };
                let mut out = BTreeSet::new();
                for edge in cfg.successors_of(id) {
                    if let Some(target) = cfg.edge_target(*edge) {
                        if let Some(entry) = live_in.get(&target) {
                            out.extend(entry.iter().copied());
                        }
                    }
                }
                if let SemTerminator::EnterDefer {
                    defer: Some(defer), ..
                } = block.terminator
                {
                    if let Some(registration) = defers.registrations.get(&defer) {
                        out.extend(
                            registration
                                .dependencies
                                .iter()
                                .filter(|place| self.paths.contains_key(place))
                                .map(|place| Need::Contents(*place)),
                        );
                    }
                }
                let mut state = out.clone();
                for operation in block.operations().rev() {
                    self.step(&operation.kind, &mut state);
                }
                if live_out.get(&id) != Some(&out) {
                    live_out.insert(id, out);
                    changed = true;
                }
                if live_in.get(&id) != Some(&state) {
                    live_in.insert(id, state);
                    changed = true;
                }
            }
        }
        live_out
    }
}
