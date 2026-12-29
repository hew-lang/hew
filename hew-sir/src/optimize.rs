//! Small, verifier-backed SIR canonicalization passes.
//!
//! This module intentionally starts with CFG canonicalization rather than a
//! general pass manager. A pass assumes a module that already verifies and
//! rewrites it in place; the caller verifies once after the last pass, so a
//! pipeline pays for one whole-module verification, not one per pass.

use std::collections::{BTreeMap, BTreeSet};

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
/// A whole local root transfers, and so does one field of a root that nothing
/// reads again and that is never assigned whole, such as the parts a pattern
/// takes apart. A copy that only retains the `Rc` or `Weak` handles a value
/// holds, with no authored `Clone`, makes a holder the program can count:
/// when the body binds such a copy, the variable it came from keeps its own
/// until its scope ends. A last read that hands the value over (to a
/// `consume` parameter, a collection, a message, a return or back into the
/// variable itself) still moves it.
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
        variant_shapes,
        resources,
        functions,
        ..
    } = module;
    let shapes = (aggregate_shapes.as_slice(), variant_shapes.as_slice());
    functions
        .iter_mut()
        .map(|function| {
            let transferred_reads =
                transfer_dead_local_reads(defs, function, shapes, type_facts, resources);
            (
                function.callable,
                DeadLocalTransferReport { transferred_reads },
            )
        })
        .collect()
}

/// The copying reads of whole locals that this body can turn into moves.
pub(crate) fn dead_local_reads(
    defs: &hew_types::DefTable,
    function: &SemFunction,
    shapes: Shapes<'_>,
    facts: &TypeFactTable,
) -> Vec<crate::OpId> {
    // Only a record's own `close` body needs its release recipe here, and a
    // resource never transfers.
    transfer_dead_local_reads(defs, &mut function.clone(), shapes, facts, &BTreeMap::new())
}

/// Rewrite one body's dead-after copying reads and report the operations moved.
fn transfer_dead_local_reads(
    defs: &hew_types::DefTable,
    function: &mut SemFunction,
    shapes: Shapes<'_>,
    facts: &TypeFactTable,
    resources: &std::collections::BTreeMap<hew_types::ResolvedTy, crate::ResourceRelease>,
) -> Vec<crate::OpId> {
    let Ok(plan) =
        crate::projection::place_plan_for_body(defs, function, shapes.0, facts, resources)
    else {
        return Vec::new();
    };
    let roots = transferable_roots(function, &plan, facts);
    if roots.is_empty() {
        return Vec::new();
    }
    let hidden = hidden_roots(function);
    // Roots whose copy makes a holder the program counts: they transfer
    // only where the read hands the value over.
    let counted: BTreeSet<_> = function
        .places
        .iter()
        .filter(|place| roots.contains(&place.id) && !hidden.contains(&place.id))
        .filter(|place| copy_makes_counted_holder(facts, shapes, &place.ty))
        .map(|place| place.id)
        .collect();
    let handovers = if counted.is_empty() {
        BTreeSet::new()
    } else {
        handover_reads(function, &plan, &counted)
    };
    let Ok(defers) = crate::defer::plan(function) else {
        return Vec::new();
    };
    let flow = PlaceFlow::new(function, &plan, &roots);
    let live = flow.live_out_sets(function, &defers);
    let fields = transferable_fields(function, &plan, facts, shapes, &roots, &hidden);
    // A read transfers when nothing reads its root again: a whole root, or
    // one field of a root that is never assigned whole afterwards.
    let dead = |operation: &crate::SemOp, place: &crate::PlaceId, after: &BTreeSet<_>| {
        (roots.contains(place)
            && !after.contains(place)
            && (!counted.contains(place) || handovers.contains(&operation.id)))
            || fields.get(place).is_some_and(|root| !after.contains(root))
    };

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
                    SemOpKind::LoadCopy { place } if dead(operation, &place, &after) => Some(place),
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
                if dead(operation, &place, &after) {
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

/// Fields of transferable roots, each with its root, whose copies can
/// transfer once the root is dead: their own holders are silent, and the root
/// is never stored whole, so its release meets only the fields still there.
/// A field whose copy runs an authored `Clone` keeps its copy unless only the
/// compiler names its root.
fn transferable_fields(
    function: &SemFunction,
    plan: &crate::PlacePlan,
    facts: &TypeFactTable,
    shapes: Shapes<'_>,
    roots: &BTreeSet<crate::PlaceId>,
    hidden: &BTreeSet<crate::PlaceId>,
) -> BTreeMap<crate::PlaceId, crate::PlaceId> {
    let root_of = |place: crate::PlaceId| match plan.projection(place) {
        Some(found) if !found.path.is_empty() => match found.root {
            crate::OwnerRoot::Local(root) if roots.contains(&root) => Some(root),
            _ => None,
        },
        _ => None,
    };
    let mut stored = BTreeSet::new();
    for operation in function.blocks.iter().flat_map(crate::SemBlock::operations) {
        if let SemOpKind::StoreAssign { place, .. } = operation.kind {
            stored.insert(place);
            stored.extend(root_of(place));
        }
    }
    function
        .places
        .iter()
        .filter_map(|place| Some((place, root_of(place.id)?)))
        .filter(|(place, root)| !stored.contains(root) && !stored.contains(&place.id))
        .filter(|(place, root)| {
            copy_transfers(facts, &place.ty)
                && crate::ownership::holders_are_silent(class_of(facts, &place.ty))
                && (hidden.contains(root) || !copy_runs_authored_clone(facts, shapes, &place.ty))
        })
        .map(|(place, root)| (place.id, root))
        .collect()
}

/// The aggregate and variant shapes of a module.
pub(crate) type Shapes<'a> = (&'a [crate::SemAggregateShape], &'a [crate::SemVariantShape]);

/// Whether copying a `ty` value runs an authored `Clone`, directly or through
/// a part copied field by field. Taking a field instead of copying it would
/// change how many times that `Clone` runs, so such a field keeps its copy.
/// A type whose parts are unknown counts as one that does.
fn copy_runs_authored_clone(
    facts: &TypeFactTable,
    (aggregates, variants): Shapes<'_>,
    ty: &hew_types::ResolvedTy,
) -> bool {
    let mut pending = vec![ty.clone()];
    let mut seen = BTreeSet::new();
    while let Some(ty) = pending.pop() {
        if !seen.insert(ty.clone()) {
            continue;
        }
        let Some(row) = facts.get(&hew_types::TypeInstanceKey(ty.clone())) else {
            return true;
        };
        match row.clone {
            hew_types::CloneKind::DeepCopy
                if matches!(
                    ty,
                    hew_types::ResolvedTy::Named {
                        head: hew_types::TypeHead::Nominal(_),
                        ..
                    }
                ) =>
            {
                return true;
            }
            hew_types::CloneKind::FieldWise => {
                match crate::derived_capability_components(&ty, aggregates, variants) {
                    Ok(parts) => pending.extend(parts),
                    Err(_) => return true,
                }
            }
            _ => {}
        }
    }
    false
}

/// Whether a copy of a `ty` value builds a new value, or retains a shared
/// immutable one, so the place it came from can hand over its contents
/// instead. A bare `Rc` or `Weak` keeps its count, and a resource has no copy.
fn copy_transfers(facts: &TypeFactTable, ty: &hew_types::ResolvedTy) -> bool {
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

fn class_of(facts: &TypeFactTable, ty: &hew_types::ResolvedTy) -> hew_types::ValueClass {
    facts
        .get(&hew_types::TypeInstanceKey(ty.clone()))
        .map_or(hew_types::ValueClass::AffineResource, |row| row.class)
}

/// Whether a copy of `ty` only retains the counted handles it holds, so the
/// copy is a holder `strong_count()`, `Weak.upgrade()` and `close` can see.
/// A copy that runs an authored `Clone` makes a value of its own instead.
fn copy_makes_counted_holder(
    facts: &TypeFactTable,
    shapes: Shapes<'_>,
    ty: &hew_types::ResolvedTy,
) -> bool {
    !crate::ownership::holders_are_silent(class_of(facts, ty))
        && !copy_runs_authored_clone(facts, shapes, ty)
}

/// Roots only the compiler names, such as a loop's item that its pattern
/// takes apart. Nothing in the body can see them as holders, and they are
/// dead once read, so taking from them never depends on what else the body
/// does.
fn hidden_roots(function: &SemFunction) -> BTreeSet<crate::PlaceId> {
    function
        .bindings
        .iter()
        .filter(|binding| binding.origin != crate::BindingOrigin::Authored)
        .filter_map(|binding| match binding.target {
            crate::BindingTarget::Place(root) => Some(root),
            crate::BindingTarget::Value(_) => None,
        })
        .collect()
}

/// The copying reads of `roots` whose copy the body hands over rather than
/// keeps: the copy, or a record, tuple, variant or array built from it,
/// moves into a call, a message or a return, or is assigned back to the
/// root it was read from, as in `x = f(x)`. A copy the body binds stays a
/// holder.
fn handover_reads(
    function: &SemFunction,
    plan: &crate::PlacePlan,
    roots: &BTreeSet<crate::PlaceId>,
) -> BTreeSet<crate::OpId> {
    let uses = crate::analysis::build_def_use(function);
    let operations: BTreeMap<_, _> = function
        .blocks
        .iter()
        .flat_map(crate::SemBlock::operations)
        .map(|operation| (operation.id, operation))
        .collect();
    let blocks: BTreeMap<_, _> = function
        .blocks
        .iter()
        .map(|block| (block.id, block))
        .collect();
    let root_of = |place: crate::PlaceId| match plan.projection(place).map(|found| found.root) {
        Some(crate::OwnerRoot::Local(root)) => Some(root),
        _ => None,
    };
    let hands_over = |mut value: ValueId, root: crate::PlaceId| {
        let mut seen = BTreeSet::new();
        loop {
            if !seen.insert(value) {
                return false;
            }
            // A release on a failure path is not where the value goes.
            let mut sites = uses.uses_of(value).iter().filter(|site| {
                !matches!(site, crate::UseSite::Operation { op, .. }
                if operations.get(op).is_some_and(|operation| {
                    matches!(operation.kind, SemOpKind::DestroyValue { .. })
                }))
            });
            let (Some(site), None) = (sites.next(), sites.next()) else {
                return false;
            };
            match site {
                crate::UseSite::Operation { op, .. } => {
                    let Some(operation) = operations.get(op) else {
                        return false;
                    };
                    match &operation.kind {
                        SemOpKind::AggregateMake { .. }
                        | SemOpKind::TupleMake { .. }
                        | SemOpKind::VariantMake { .. }
                        | SemOpKind::ArrayMake { .. }
                        | SemOpKind::Move { .. } => match operation.results.as_slice() {
                            [result] => value = result.id,
                            _ => return false,
                        },
                        SemOpKind::StoreAssign { place, .. } => {
                            return root_of(*place) == Some(root);
                        }
                        // A pattern takes the value apart for its bindings.
                        SemOpKind::Destructure { .. } | SemOpKind::VariantDestructure { .. } => {
                            return true;
                        }
                        _ => return false,
                    }
                }
                crate::UseSite::Terminator { block, .. } => {
                    let Some(terminator) = blocks.get(block).map(|block| &block.terminator) else {
                        return false;
                    };
                    // A value forwarded along an edge continues as the target's
                    // block argument.
                    let mut forwarded = None;
                    terminator.visit_successors(|edge| {
                        if let Some(index) = edge.args.iter().position(|arg| arg.value == value) {
                            forwarded = blocks
                                .get(&edge.target)
                                .and_then(|block| block.args.get(index))
                                .map(|arg| arg.value);
                        }
                    });
                    if let Some(next) = forwarded {
                        value = next;
                        continue;
                    }
                    // A match on the value takes it apart for its arms.
                    if let crate::SemTerminator::SwitchVariant { scrutinee, .. } = terminator {
                        return scrutinee.value == value;
                    }
                    let mut moved = false;
                    terminator.visit_boundary_operands(|_, operand| {
                        moved |= operand.operand.value == value
                            && operand.decision == crate::BoundaryDecision::Move;
                    });
                    return moved;
                }
            }
        }
    };
    function
        .blocks
        .iter()
        .flat_map(crate::SemBlock::operations)
        .filter_map(
            |operation| match (&operation.kind, operation.results.as_slice()) {
                (SemOpKind::LoadCopy { place }, [result])
                    if roots.contains(place) && hands_over(result.id, *place) =>
                {
                    Some(operation.id)
                }
                _ => None,
            },
        )
        .collect()
}

/// Whole local roots whose copies can transfer without the program noticing.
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
        .filter(|place| copy_transfers(facts, &place.ty))
        .map(|place| place.id)
        .collect()
}

/// Backward liveness of transferable local roots over one body.
struct PlaceFlow<'a> {
    /// Every declared place mapped to the transferable root it belongs to.
    root_of: BTreeMap<crate::PlaceId, crate::PlaceId>,
    /// Borrow values mapped to the root their place belongs to.
    borrow_root: BTreeMap<ValueId, crate::PlaceId>,
    roots: &'a BTreeSet<crate::PlaceId>,
}

impl<'a> PlaceFlow<'a> {
    fn new(
        function: &SemFunction,
        plan: &crate::PlacePlan,
        roots: &'a BTreeSet<crate::PlaceId>,
    ) -> Self {
        let mut root_of = BTreeMap::new();
        for place in &function.places {
            if let Some(crate::OwnerRoot::Local(root)) =
                plan.projection(place.id).map(|projection| projection.root)
            {
                if roots.contains(&root) {
                    root_of.insert(place.id, root);
                }
            }
        }
        let mut borrow_root = BTreeMap::new();
        for operation in function.blocks.iter().flat_map(crate::SemBlock::operations) {
            if let (SemOpKind::LoadBorrow { place }, [result]) =
                (&operation.kind, operation.results.as_slice())
            {
                if let Some(root) = root_of.get(place) {
                    borrow_root.insert(result.id, *root);
                }
            }
        }
        Self {
            root_of,
            borrow_root,
            roots,
        }
    }

    /// Update the live set backwards across one operation.
    fn step(&self, kind: &SemOpKind, live: &mut BTreeSet<crate::PlaceId>) {
        // A whole-root store or lifetime end replaces the contents without
        // reading them; every other mention keeps them live.
        match kind {
            SemOpKind::AllocPlace { place }
            | SemOpKind::StoreInit { place, .. }
            | SemOpKind::StoreAssign { place, .. }
            | SemOpKind::EndLifetime { place }
                if self.roots.contains(place) =>
            {
                live.remove(place);
                return;
            }
            SemOpKind::EndBorrow { borrow } => {
                if let Some(root) = self.borrow_root.get(&borrow.value) {
                    live.insert(*root);
                }
            }
            _ => {}
        }
        kind.visit_places(|place| {
            if let Some(root) = self.root_of.get(&place) {
                live.insert(*root);
            }
        });
    }

    /// Live-out sets per reachable block, to a fixed point over the CFG.
    fn live_out_sets(
        &self,
        function: &SemFunction,
        defers: &crate::defer::Plan,
    ) -> BTreeMap<BlockId, BTreeSet<crate::PlaceId>> {
        let cfg = build_cfg_index(function);
        let order: Vec<BlockId> = cfg.rpo().iter().rev().copied().collect();
        let mut live_in: BTreeMap<BlockId, BTreeSet<crate::PlaceId>> = BTreeMap::new();
        let mut live_out: BTreeMap<BlockId, BTreeSet<crate::PlaceId>> = BTreeMap::new();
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
                                .filter_map(|place| self.root_of.get(place))
                                .copied(),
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
