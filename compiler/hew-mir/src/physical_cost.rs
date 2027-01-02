//! Target-independent per-line cost projection: waits, copies and closes.
//!
//! Reads verified, optimized ownership SIR together with [`PhysicalPlan`]'s
//! target-independent recipe inventory (`build_glue`, `clone_action_for_type`,
//! `destroy_action_for_type`) without requiring any target layout or LLVM.

use std::collections::{BTreeMap, BTreeSet};
use std::ops::Range;

use hew_sir::{
    ActorCallProtocol, ActorOperation, BlockId, BoundaryDecision, CallableId, CallableInstance,
    CleanupMode, LeafContents, OpId, PlaceBase, PlaceId, PlaceLifetimes, Provenance,
    ReleaseDisposition, ResourceRelease, SemBlock, SemFunction, SemModule, SemOp, SemOpKind,
    SemTerminator, SnapshotDecision, SuspendKind, TaskScopeJoinMode, ValueId,
};
use hew_types::actor_delivery::SendPolicy;
use hew_types::check::effects::SuspensionEffect;
use hew_types::check::SlotEffect;
use hew_types::runtime_call::{
    sequence_element_type, ArrayValueOp, EncodingOp, MapValueOp, SetValueOp, VecValueOp,
};
use hew_types::{BuiltinType, CloneKind, ResolvedTy, RuntimeCallFamily, TypeInstanceKey};

use super::debug_names::{display_names, DisplayName};
use super::module_lower::{
    build_glue, clone_action_for_type, destroy_action_for_type, PhysicalGlue,
};
use super::{CloneAction, DestroyAction, PhysicalError, PhysicalTypeInventory};

/// Top-level category of a verified compiler cost decision.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum CostCategory {
    Wait,
    Copy,
    Close,
}

impl CostCategory {
    #[must_use]
    pub const fn as_str(self) -> &'static str {
        match self {
            Self::Wait => "wait",
            Self::Copy => "copy",
            Self::Close => "close",
        }
    }
}

/// Specific verified compiler decision behind a cost event.
#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum CostAction {
    // --- Waits ---
    ActorAsk {
        sealed: bool,
        reject_when_full: bool,
    },
    ActorSubmitWait,
    ActorStreamStart,
    ActorLifecycleWait,
    ActorObservationWait,
    SupervisorWait,
    Sleep,
    SleepUntil,
    TaskAwait,
    ScopeJoin(TaskScopeJoinMode),
    Select {
        has_timeout: bool,
    },
    StreamRecv,
    StreamSend,
    GeneratorNext,
    GeneratorYield,
    NativeIo,
    Offload,
    SemaphoreAcquire,
    ServiceCall,
    SuspendingCall,
    SuspendingIndirectCall,
    SuspendingDynCall,
    // --- Copies ---
    BitCopy,
    Retain,
    StructuralCopy,
    ElementCopy,
    DeepCopy,
    UserClone,
    ConditionalDetach,
    // --- Closes ---
    ScopeExitClose,
    EarlyReturnClose,
    ReplacementClose,
    TemporaryClose,
    ExplicitClose,
    AbandonClose,
    ExceptionalClose,
}

impl CostAction {
    #[must_use]
    pub const fn as_str(&self) -> &'static str {
        match self {
            Self::ActorAsk { .. } => "actor_ask",
            Self::ActorSubmitWait => "actor_submit_wait",
            Self::ActorStreamStart => "actor_stream_start",
            Self::ActorLifecycleWait => "actor_lifecycle_wait",
            Self::ActorObservationWait => "actor_observation_wait",
            Self::SupervisorWait => "supervisor_wait",
            Self::Sleep => "sleep",
            Self::SleepUntil => "sleep_until",
            Self::TaskAwait => "task_await",
            Self::ScopeJoin(_) => "scope_join",
            Self::Select { .. } => "select",
            Self::StreamRecv => "stream_recv",
            Self::StreamSend => "stream_send",
            Self::GeneratorNext => "generator_next",
            Self::GeneratorYield => "generator_yield",
            Self::NativeIo => "native_io",
            Self::Offload => "offload",
            Self::SemaphoreAcquire => "semaphore_acquire",
            Self::ServiceCall => "service_call",
            Self::SuspendingCall => "suspending_call",
            Self::SuspendingIndirectCall => "suspending_indirect_call",
            Self::SuspendingDynCall => "suspending_dyn_call",
            Self::BitCopy => "bit_copy",
            Self::Retain => "retain",
            Self::StructuralCopy => "structural_copy",
            Self::ElementCopy => "element_copy",
            Self::DeepCopy => "deep_copy",
            Self::UserClone => "user_clone",
            Self::ConditionalDetach => "conditional_detach",
            Self::ScopeExitClose => "scope_exit_close",
            Self::EarlyReturnClose => "early_return_close",
            Self::ReplacementClose => "replacement_close",
            Self::TemporaryClose => "temporary_close",
            Self::ExplicitClose => "explicit_close",
            Self::AbandonClose => "abandon_close",
            Self::ExceptionalClose => "exceptional_close",
        }
    }
}

/// One verified compiler cost event projected from optimized SIR + physical recipes.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct PhysicalCostEvent {
    pub file: Option<u32>,
    pub span: Option<Range<usize>>,
    /// True when the event comes from a compiler-generated body or unattributed
    /// internal work rather than an authored source site.
    pub generated: bool,
    /// True when a scope-exit span is a zero-width placeholder after the final
    /// statement (e.g. `if` branch with an `else`), so a source-aware host may
    /// snap it forward past whitespace/comments to its closing `}`.
    pub snap_to_closing_brace: bool,
    pub callable: CallableId,
    pub callable_name: String,
    pub generic_args: Vec<String>,
    pub category: CostCategory,
    pub action: CostAction,
    pub subject: Option<String>,
    pub ty: Option<String>,
    pub detail: String,
    /// True for conditional leaves or potential runtime `CoW` detaches.
    pub conditional: bool,
    pub block: BlockId,
    pub op: Option<OpId>,
}

/// Verified ownership decision at a mailbox send boundary, shared with
/// `hew query cow` so it needs no private producer reconstruction.
#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord)]
pub struct PhysicalBoundarySend {
    pub file: u32,
    pub offset: u32,
    pub index: usize,
    pub ty: String,
    pub action: &'static str,
    pub preparation: &'static str,
}

/// Target-independent cost report for a verified module.
#[derive(Debug, Clone, PartialEq, Eq, Default)]
pub struct PhysicalCostReport {
    pub events: Vec<PhysicalCostEvent>,
    pub boundary_sends: Vec<PhysicalBoundarySend>,
}

/// Project waits, copies, closes and boundary ownership facts from verified SIR
/// and its target-independent recipe inventory.
///
/// # Errors
/// Returns [`PhysicalError`] if a verified type lacks a required glue descriptor.
pub(crate) fn project_cost_report(
    checked: &hew_sir::CheckedModule<'_>,
    inventory: &PhysicalTypeInventory,
    values_outlive_code: bool,
) -> Result<PhysicalCostReport, PhysicalError> {
    let module = checked.module();
    let glue = build_glue(module, inventory, values_outlive_code)?;
    let names = display_names(module);
    let waiting = waiting_callables(checked);
    let adapters = borrowing_adapters(module);

    let mut report = PhysicalCostReport::default();

    for function in &module.functions {
        let Some(certificate) = checked.function(function.callable) else {
            continue;
        };
        let lifetimes = certificate.place_lifetimes();
        let place_plan = certificate.place_plan();
        let display = names.get(&function.callable);
        let callable_name = display
            .map(|entry| entry.text.clone())
            .filter(|text| !text.is_empty())
            .unwrap_or_else(|| function.name.clone());
        let artificial = adapters.contains(&function.callable)
            || display.is_some_and(|entry| entry.artificial)
            || is_artificial_callable(module, function.callable);
        let generic_args = callable_generic_args(module, function.callable);

        let types = function.value_types();
        let indexed = index_function_producers(function);

        // Track places that already have a normal lexical scope-exit close so
        // their mirrored fault-ladder unwind cleanup does not duplicate the
        // exact same scope-exit close line.
        let mut normal_scope_closed_places: BTreeSet<PlaceId> = BTreeSet::new();
        for block in function
            .blocks
            .iter()
            .filter(|block| lifetimes.is_reachable(block.id))
        {
            for op in block.operations() {
                if let SemOpKind::EndLifetime { place } = op.kind {
                    if matches!(
                        lifetimes.cleanup(op.id),
                        Some(CleanupMode::Ordinary | CleanupMode::TerminalReceiver)
                    ) && !is_all_leaves_absent(lifetimes, place_plan, op.id, place)
                    {
                        normal_scope_closed_places.insert(place);
                    }
                }
            }
        }

        let mut seen_value_closes: BTreeSet<(ValueId, CostAction)> = BTreeSet::new();
        let mut seen_exceptional_place_closes: BTreeSet<PlaceId> = BTreeSet::new();
        let ctx = FunctionCostCtx {
            module,
            glue: &glue,
            names: &names,
            waiting: &waiting,
            function,
            lifetimes,
            place_plan,
            types: &types,
            producers: &indexed.producers,
            copy_sources: &indexed.copy_sources,
            forwarded: &indexed.forwarded,
            call_starts: &indexed.call_starts,
            copied_places: &indexed.copied_places,
            copied_values: &indexed.copied_values,
            normal_scope_closed_places: &normal_scope_closed_places,
            callable_name: &callable_name,
            generic_args: &generic_args,
            artificial,
        };

        for block in function
            .blocks
            .iter()
            .filter(|block| lifetimes.is_reachable(block.id))
        {
            ctx.collect_block_events(
                block,
                &mut seen_value_closes,
                &mut seen_exceptional_place_closes,
                &mut report,
            )?;
        }
    }

    report.events.sort_by(|left, right| {
        left.file
            .cmp(&right.file)
            .then_with(|| {
                left.span
                    .as_ref()
                    .map(|span| (span.start, span.end))
                    .cmp(&right.span.as_ref().map(|span| (span.start, span.end)))
            })
            .then_with(|| left.category.cmp(&right.category))
            .then_with(|| left.callable.cmp(&right.callable))
            .then_with(|| left.block.cmp(&right.block))
            .then_with(|| left.op.cmp(&right.op))
            .then_with(|| left.action.cmp(&right.action))
            .then_with(|| left.detail.cmp(&right.detail))
    });
    report.boundary_sends.sort();
    report.boundary_sends.dedup();
    Ok(report)
}

struct FunctionCostCtx<'a> {
    module: &'a SemModule,
    glue: &'a PhysicalGlue,
    names: &'a BTreeMap<CallableId, DisplayName>,
    waiting: &'a BTreeSet<CallableId>,
    function: &'a SemFunction,
    lifetimes: &'a PlaceLifetimes,
    place_plan: &'a hew_sir::PlacePlan,
    types: &'a BTreeMap<ValueId, &'a ResolvedTy>,
    producers: &'a BTreeMap<ValueId, &'a SemOpKind>,
    copy_sources: &'a BTreeMap<ValueId, (Provenance, Option<OpId>)>,
    forwarded: &'a BTreeMap<ValueId, Option<ValueId>>,
    call_starts: &'a BTreeMap<ValueId, (Option<ValueId>, ActorCallProtocol)>,
    copied_places: &'a BTreeSet<PlaceId>,
    copied_values: &'a BTreeSet<ValueId>,
    normal_scope_closed_places: &'a BTreeSet<PlaceId>,
    callable_name: &'a str,
    generic_args: &'a [String],
    artificial: bool,
}

impl FunctionCostCtx<'_> {
    #[expect(
        clippy::too_many_arguments,
        reason = "populates all PhysicalCostEvent metadata fields in one constructor"
    )]
    fn make_event(
        &self,
        provenance: &Provenance,
        category: CostCategory,
        action: CostAction,
        subject: Option<String>,
        ty: Option<String>,
        detail: String,
        conditional: bool,
        block: BlockId,
        op: Option<OpId>,
    ) -> PhysicalCostEvent {
        let site = self.module.debug.site_source(provenance);
        let file = site.and_then(|source| source.file);
        let span = site.map(|source| source.span.clone());
        let snap_to_closing_brace = matches!(action, CostAction::ScopeExitClose)
            && span.as_ref().is_some_and(|range| range.start == range.end);
        let generated = self.artificial || site.is_none();
        PhysicalCostEvent {
            file,
            span,
            generated,
            snap_to_closing_brace,
            callable: self.function.callable,
            callable_name: self.callable_name.to_string(),
            generic_args: self.generic_args.to_vec(),
            category,
            action,
            subject,
            ty,
            detail,
            conditional,
            block,
            op,
        }
    }

    fn collect_block_events(
        &self,
        block: &SemBlock,
        seen_value_closes: &mut BTreeSet<(ValueId, CostAction)>,
        seen_exceptional_place_closes: &mut BTreeSet<PlaceId>,
        report: &mut PhysicalCostReport,
    ) -> Result<(), PhysicalError> {
        // 1. Inspect every operation in `block.operations()` so checked
        //    `Materialize` operations participate identically to ordinary ops.
        for op in block.operations() {
            self.collect_op_copies(block.id, op, &mut report.events)?;
            self.collect_op_closes(
                block.id,
                op,
                seen_value_closes,
                seen_exceptional_place_closes,
                &mut report.events,
            );
        }

        // 2. Inspect the block's terminator for waits, boundary copies,
        //    explicit closes, and `hew query cow` boundary sends.
        self.collect_terminator_waits(block, &mut report.events);
        self.collect_terminator_copies(block, &mut report.events)?;
        self.collect_terminator_explicit_closes(block, &mut report.events);
        self.collect_boundary_sends(block, &mut report.boundary_sends)?;
        Ok(())
    }

    #[expect(
        clippy::too_many_lines,
        reason = "exhaustive copy classification over semantic operations"
    )]
    fn collect_op_copies(
        &self,
        block: BlockId,
        op: &SemOp,
        events: &mut Vec<PhysicalCostEvent>,
    ) -> Result<(), PhysicalError> {
        match &op.kind {
            SemOpKind::LoadCopy { place } => {
                let place_decl = &self.function.places[place.0 as usize];
                let subject = self.place_binding_name(*place);
                if let Some((action, detail)) =
                    describe_clone(self.module, self.glue, &place_decl.ty)?
                {
                    events.push(self.make_event(
                        &op.provenance,
                        CostCategory::Copy,
                        action,
                        subject,
                        Some(place_decl.ty.user_facing().to_string()),
                        detail,
                        false,
                        block,
                        Some(op.id),
                    ));
                }
            }
            SemOpKind::DynClone { source } => {
                let Some(ty) = self.types.get(&source.value).copied() else {
                    return Ok(());
                };
                events.push(self.make_event(
                    &op.provenance,
                    CostCategory::Copy,
                    CostAction::UserClone,
                    self.value_binding_name(source.value),
                    Some(ty.user_facing().to_string()),
                    format!("clone {} payload", ty.user_facing()),
                    false,
                    block,
                    Some(op.id),
                ));
            }
            SemOpKind::CopyValue { source } => {
                let Some(ty) = self.types.get(&source.value).copied() else {
                    return Ok(());
                };
                let subject = self.value_binding_name(source.value);
                if let Some((action, detail)) = describe_clone(self.module, self.glue, ty)? {
                    events.push(self.make_event(
                        &op.provenance,
                        CostCategory::Copy,
                        action,
                        subject,
                        Some(ty.user_facing().to_string()),
                        detail,
                        false,
                        block,
                        Some(op.id),
                    ));
                }
            }
            SemOpKind::AggregateProjectCopy {
                aggregate,
                shape,
                field,
            } => {
                // Skip compiler-synthesized field unpacking of `Range<T>`
                // iterator scaffolding (e.g. `for k in 0..3`, `.rev()`,
                // `.step_by(...)`), while preserving authored field accesses
                // such as `r.start` and `r.end`.
                if matches!(op.provenance, Provenance::Synthesized)
                    && self
                        .types
                        .get(&aggregate.value)
                        .is_some_and(|ty| ty.is_builtin(BuiltinType::Range))
                {
                    return Ok(());
                }
                let Some(result) = op.results.first() else {
                    return Ok(());
                };
                let subject = self.aggregate_field_subject(aggregate.value, *shape, *field);
                if let Some((action, detail)) = describe_clone(self.module, self.glue, &result.ty)?
                {
                    events.push(self.make_event(
                        &op.provenance,
                        CostCategory::Copy,
                        action,
                        subject,
                        Some(result.ty.user_facing().to_string()),
                        detail,
                        false,
                        block,
                        Some(op.id),
                    ));
                }
            }
            SemOpKind::VariantProjectCopy { source, .. } => {
                let Some(result) = op.results.first() else {
                    return Ok(());
                };
                let subject = self.value_binding_name(source.value);
                if let Some((action, detail)) = describe_clone(self.module, self.glue, &result.ty)?
                {
                    events.push(self.make_event(
                        &op.provenance,
                        CostCategory::Copy,
                        action,
                        subject,
                        Some(result.ty.user_facing().to_string()),
                        detail,
                        false,
                        block,
                        Some(op.id),
                    ));
                }
            }
            SemOpKind::Fork { source } => {
                let Some(ty) = self.types.get(&source.value).copied() else {
                    return Ok(());
                };
                let subject = self.value_binding_name(source.value);
                events.push(self.make_event(
                    &op.provenance,
                    CostCategory::Copy,
                    CostAction::ConditionalDetach,
                    subject,
                    Some(ty.user_facing().to_string()),
                    format!("possible detach on shared {}", ty.user_facing()),
                    true,
                    block,
                    Some(op.id),
                ));
            }
            SemOpKind::VariantDestructure { source, .. } => {
                events.extend(self.node_detach(&op.provenance, source, block, op.id));
            }
            SemOpKind::ArrayRepeat { value } => {
                let Some(result) = op.results.first() else {
                    return Ok(());
                };
                let ResolvedTy::Array(element, len) = &result.ty else {
                    return Ok(());
                };
                if *len > 1 {
                    let subject = self.value_binding_name(value.value);
                    if let Some((action, detail)) = describe_clone(self.module, self.glue, element)?
                    {
                        events.push(self.make_event(
                            &op.provenance,
                            CostCategory::Copy,
                            action,
                            subject,
                            Some(element.user_facing().to_string()),
                            format!("{detail} (repeat {len})"),
                            false,
                            block,
                            Some(op.id),
                        ));
                    }
                }
            }
            _ => {}
        }
        Ok(())
    }

    #[expect(
        clippy::too_many_lines,
        reason = "exhaustive copy and detach classification over semantic terminators"
    )]
    fn collect_terminator_copies(
        &self,
        block: &SemBlock,
        events: &mut Vec<PhysicalCostEvent>,
    ) -> Result<(), PhysicalError> {
        // 0. Explicit calls to user `impl Clone` methods (e.g. `p.clone()`),
        //    matching implicit copies and structural `.clone()` reporting.
        if let SemTerminator::Call {
            id, callee, args, ..
        } = &block.terminator
        {
            for (ty, &clone_callee) in &self.module.clone_impls {
                if clone_callee == *callee {
                    let subject = args
                        .first()
                        .and_then(|arg| self.value_binding_name(arg.operand.value));
                    events.push(self.make_event(
                        &block.terminator_provenance,
                        CostCategory::Copy,
                        CostAction::UserClone,
                        subject,
                        Some(ty.user_facing().to_string()),
                        format!("clone {}", ty.user_facing()),
                        false,
                        block.id,
                        Some(*id),
                    ));
                    break;
                }
            }
        }

        // 1. Runtime operations that copy, retain, clone elements, or may
        //    detach shared buffers on write.
        if let SemTerminator::RtCall {
            id, family, args, ..
        } = &block.terminator
        {
            if let Some(receiver) = args.first() {
                if let Some(ty) = self.types.get(&receiver.operand.value).copied() {
                    if let Some((action, report_ty, detail, conditional)) =
                        self.runtime_copy_or_detach(*family, ty)?
                    {
                        if !(action == CostAction::ConditionalDetach
                            && self.is_unshared_literal_builder(receiver.operand.value))
                        {
                            let subject = self.value_binding_name(receiver.operand.value);
                            events.push(self.make_event(
                                &block.terminator_provenance,
                                CostCategory::Copy,
                                action,
                                subject,
                                Some(report_ty),
                                detail,
                                conditional,
                                block.id,
                                Some(*id),
                            ));
                        }
                    }
                    if matches!(family, RuntimeCallFamily::Vector(VecValueOp::Append)) {
                        let ty_name = ty.user_facing().to_string();
                        let subject = self.value_binding_name(receiver.operand.value);
                        events.push(self.make_event(
                            &block.terminator_provenance,
                            CostCategory::Copy,
                            CostAction::ElementCopy,
                            subject,
                            Some(ty_name.clone()),
                            format!("element copy into {ty_name}"),
                            false,
                            block.id,
                            Some(*id),
                        ));
                    }
                }
            }
        }

        // Taking a shared node apart copies it while other values hold it.
        if let SemTerminator::SwitchVariant { id, scrutinee, .. } = &block.terminator {
            events.extend(self.node_detach(&block.terminator_provenance, scrutinee, block.id, *id));
        }

        // 2. Shared trait-object mutable dispatch may detach at run time.
        if let SemTerminator::DynCall { id, receiver, .. } = &block.terminator {
            if let Some(ty) = self.types.get(&receiver.operand.value).copied() {
                if ty.is_shared_trait_object() && receiver.decision != BoundaryDecision::Borrow {
                    let subject = self.value_binding_name(receiver.operand.value);
                    events.push(self.make_event(
                        &block.terminator_provenance,
                        CostCategory::Copy,
                        CostAction::ConditionalDetach,
                        subject,
                        Some(ty.user_facing().to_string()),
                        format!("possible detach on shared {}", ty.user_facing()),
                        true,
                        block.id,
                        Some(*id),
                    ));
                }
            }
        }

        // 3. Boundary Snapshot(Share | DeepCopy) and explicit non-literal
        //    BoundaryDecision::Copy transfers not already accounted for by a
        //    producer copy op at the same site.
        let term_site = self
            .module
            .debug
            .primary_site_id(&block.terminator_provenance);
        let mut boundary_copies = Vec::new();
        block.terminator.visit_boundary_operands(|_, operand| {
            let value = operand.operand.value;
            let Some(ty) = self.types.get(&value).copied() else {
                return;
            };
            match operand.decision {
                BoundaryDecision::Snapshot(SnapshotDecision::Share) => {
                    if !self.already_copied_at_site(value, term_site) {
                        boundary_copies.push((value, ty, Some(CostAction::Retain)));
                    }
                }
                BoundaryDecision::Snapshot(SnapshotDecision::DeepCopy) => {
                    if !self.already_copied_at_site(value, term_site) {
                        boundary_copies.push((value, ty, Some(CostAction::DeepCopy)));
                    }
                }
                BoundaryDecision::Copy => {
                    // Only report boundary bit-copies for composite/aggregate
                    // values or named bindings, not raw primitive literals
                    // passed to calls like `sleep(1ms)` or `println(42)`.
                    let is_aggregate_or_variant = matches!(
                        ty,
                        ResolvedTy::Tuple(_) | ResolvedTy::Array(_, _) | ResolvedTy::Named { .. }
                    );
                    if is_aggregate_or_variant
                        && !self.already_copied_at_site(value, term_site)
                        && !self.is_pure_literal_producer(value)
                    {
                        boundary_copies.push((value, ty, None));
                    }
                }
                BoundaryDecision::Borrow
                | BoundaryDecision::BorrowMut
                | BoundaryDecision::Move
                | BoundaryDecision::Snapshot(SnapshotDecision::Transfer) => {}
            }
        });
        for (value, ty, forced_action) in boundary_copies {
            let resolved = match forced_action {
                Some(CostAction::Retain) => {
                    Some((CostAction::Retain, format!("retain {}", ty.user_facing())))
                }
                Some(CostAction::DeepCopy) => Some((
                    CostAction::DeepCopy,
                    format!("deep copy {}", ty.user_facing()),
                )),
                _ => describe_clone(self.module, self.glue, ty)?,
            };
            if let Some((action, detail)) = resolved {
                let subject = self.value_binding_name(value);
                events.push(self.make_event(
                    &block.terminator_provenance,
                    CostCategory::Copy,
                    action,
                    subject,
                    Some(ty.user_facing().to_string()),
                    detail,
                    false,
                    block.id,
                    None,
                ));
            }
        }
        Ok(())
    }

    fn collect_op_closes(
        &self,
        block: BlockId,
        op: &SemOp,
        seen_value_closes: &mut BTreeSet<(ValueId, CostAction)>,
        seen_exceptional_place_closes: &mut BTreeSet<PlaceId>,
        events: &mut Vec<PhysicalCostEvent>,
    ) {
        match &op.kind {
            SemOpKind::EndLifetime { place } => {
                let Some(mode) = self.lifetimes.cleanup(op.id) else {
                    return;
                };
                if mode == CleanupMode::Trap
                    && (self.normal_scope_closed_places.contains(place)
                        || !seen_exceptional_place_closes.insert(*place))
                {
                    return;
                }
                let subject = self.place_binding_name(*place);
                let reason = self.close_reason_for_end_lifetime(mode, &op.provenance);
                self.emit_place_resource_closes(
                    block,
                    op,
                    *place,
                    subject.as_deref(),
                    reason,
                    events,
                );
            }
            SemOpKind::StoreAssign { place, .. } => {
                let Some(mode) = self.lifetimes.cleanup(op.id) else {
                    return;
                };
                let _ = mode;
                let subject = self.place_binding_name(*place);
                self.emit_place_resource_closes(
                    block,
                    op,
                    *place,
                    subject.as_deref(),
                    CloseReason::Replacement,
                    events,
                );
            }
            SemOpKind::DestroyValue { value } | SemOpKind::Abandon { value } => {
                let Some(mode) = self.lifetimes.cleanup(op.id) else {
                    return;
                };
                if matches!(op.kind, SemOpKind::DestroyValue { .. })
                    && self
                        .lifetimes
                        .cleanup_contents(op.id)
                        .is_some_and(|leaves| {
                            !leaves.is_empty()
                                && leaves.values().all(|&state| state == LeafContents::Absent)
                        })
                {
                    return;
                }
                let Some(ty) = self.types.get(&value.value).copied() else {
                    return;
                };
                let disposition = self
                    .lifetimes
                    .release_disposition(PlaceBase::Value(value.value));
                if disposition == ReleaseDisposition::MustConsume {
                    return;
                }
                let reason = match (mode, &op.kind) {
                    (CleanupMode::Abandon, _) | (_, SemOpKind::Abandon { .. }) => {
                        CloseReason::Abandon
                    }
                    (CleanupMode::Trap, _) => CloseReason::Exceptional,
                    (CleanupMode::Ordinary | CleanupMode::TerminalReceiver, _) => {
                        CloseReason::Temporary
                    }
                };
                let is_call_start = self.is_call_start(value.value);
                if (is_call_start || reason == CloseReason::Exceptional)
                    && !seen_value_closes.insert((value.value, reason.action()))
                {
                    return;
                }
                let subject = self
                    .call_start_subject(value.value)
                    .or_else(|| self.value_binding_name(value.value));
                self.emit_type_resource_closes(
                    block,
                    &op.provenance,
                    Some(op.id),
                    ty,
                    disposition,
                    is_call_start,
                    subject.as_deref(),
                    reason,
                    events,
                );
            }
            _ => {}
        }
    }

    fn emit_place_resource_closes(
        &self,
        block: BlockId,
        op: &SemOp,
        place: PlaceId,
        subject: Option<&str>,
        reason: CloseReason,
        events: &mut Vec<PhysicalCostEvent>,
    ) {
        let contents = self.lifetimes.cleanup_contents(op.id);
        if let Some(projection) = self.place_plan.projection(place) {
            if !projection.leaves.is_empty() {
                for &leaf in &projection.leaves {
                    let state = contents
                        .as_ref()
                        .and_then(|map| map.get(&leaf).copied())
                        .unwrap_or(LeafContents::Present);
                    if state == LeafContents::Absent {
                        continue;
                    }
                    let disposition = self.lifetimes.release_disposition(PlaceBase::Place(leaf));
                    if disposition == ReleaseDisposition::MustConsume {
                        continue;
                    }
                    let leaf_ty = &self.function.places[leaf.0 as usize].ty;
                    self.emit_type_resource_closes(
                        block,
                        &op.provenance,
                        Some(op.id),
                        leaf_ty,
                        disposition,
                        state == LeafContents::Conditional,
                        subject,
                        reason,
                        events,
                    );
                }
                return;
            }
        }
        let state = contents
            .as_ref()
            .and_then(|map| map.get(&place).copied())
            .unwrap_or(LeafContents::Present);
        if state == LeafContents::Absent {
            return;
        }
        let disposition = self.lifetimes.release_disposition(PlaceBase::Place(place));
        if disposition == ReleaseDisposition::MustConsume {
            return;
        }
        let place_ty = &self.function.places[place.0 as usize].ty;
        self.emit_type_resource_closes(
            block,
            &op.provenance,
            Some(op.id),
            place_ty,
            disposition,
            state == LeafContents::Conditional,
            subject,
            reason,
            events,
        );
    }

    #[expect(
        clippy::too_many_arguments,
        reason = "emits resolved resource close events with exact site and disposition"
    )]
    fn emit_type_resource_closes(
        &self,
        block: BlockId,
        provenance: &Provenance,
        op: Option<OpId>,
        ty: &ResolvedTy,
        disposition: ReleaseDisposition,
        leaf_conditional: bool,
        subject: Option<&str>,
        reason: CloseReason,
        events: &mut Vec<PhysicalCostEvent>,
    ) {
        let mut closes = Vec::new();
        let mut visited = BTreeSet::new();
        match disposition {
            ReleaseDisposition::Whole => {
                if let Some(action) = destroy_action_for_type(ty, &self.glue.ids) {
                    collect_resource_closes(
                        self.module,
                        self.glue,
                        self.names,
                        ty,
                        action,
                        false,
                        false,
                        &mut visited,
                        &mut closes,
                    );
                }
            }
            ReleaseDisposition::Members => {
                if let Some(&agg_id) = self.glue.ids.aggregates.get(ty) {
                    let agg = &self.glue.aggregate_glue[agg_id.0 as usize];
                    for field in &agg.fields {
                        if let Some(action) = field.destroy {
                            collect_resource_closes(
                                self.module,
                                self.glue,
                                self.names,
                                &field.ty,
                                action,
                                false,
                                true,
                                &mut visited,
                                &mut closes,
                            );
                        }
                    }
                }
            }
            ReleaseDisposition::MustConsume => {}
        }

        for close in closes {
            let conditional =
                leaf_conditional || close.conditional || reason == CloseReason::Exceptional;
            let detail = if conditional {
                format!("{}, {} (conditional)", close.close_name, reason.label())
            } else {
                format!("{}, {}", close.close_name, reason.label())
            };
            events.push(self.make_event(
                provenance,
                CostCategory::Close,
                reason.action(),
                subject.map(str::to_owned),
                Some(close.resource_ty),
                detail,
                conditional,
                block,
                op,
            ));
        }
    }

    fn collect_terminator_explicit_closes(
        &self,
        block: &SemBlock,
        events: &mut Vec<PhysicalCostEvent>,
    ) {
        match &block.terminator {
            SemTerminator::Call {
                id, callee, args, ..
            } => {
                for (ty, release) in &self.module.resources {
                    if release.close_callable() == Some(*callee) {
                        let close_name = resource_close_name(self.module, self.names, ty, release);
                        let subject = args
                            .first()
                            .and_then(|arg| self.value_binding_name(arg.operand.value));
                        events.push(self.make_event(
                            &block.terminator_provenance,
                            CostCategory::Close,
                            CostAction::ExplicitClose,
                            subject,
                            Some(ty.user_facing().to_string()),
                            format!("{close_name}, explicit close"),
                            false,
                            block.id,
                            Some(*id),
                        ));
                        break;
                    }
                }
            }
            SemTerminator::ExternCall {
                id,
                signature,
                args,
                ..
            } => {
                for (ty, release) in &self.module.resources {
                    if let ResourceRelease::Nominal {
                        release: extern_rel,
                        ..
                    } = release
                    {
                        if extern_rel.declaration == signature.declaration {
                            let close_name =
                                resource_close_name(self.module, self.names, ty, release);
                            let subject = args
                                .first()
                                .and_then(|arg| self.value_binding_name(arg.operand.value));
                            events.push(self.make_event(
                                &block.terminator_provenance,
                                CostCategory::Close,
                                CostAction::ExplicitClose,
                                subject,
                                Some(ty.user_facing().to_string()),
                                format!("{close_name}, explicit close"),
                                false,
                                block.id,
                                Some(*id),
                            ));
                            break;
                        }
                    }
                }
            }
            SemTerminator::RtCall {
                id, family, args, ..
            } if matches!(
                family,
                RuntimeCallFamily::StreamClose | RuntimeCallFamily::SinkClose
            ) =>
            {
                let ty = args
                    .first()
                    .and_then(|arg| self.types.get(&arg.operand.value).copied());
                let subject = args
                    .first()
                    .and_then(|arg| self.value_binding_name(arg.operand.value));
                let close_name = if *family == RuntimeCallFamily::StreamClose {
                    "Stream.close"
                } else {
                    "Sink.close"
                };
                events.push(self.make_event(
                    &block.terminator_provenance,
                    CostCategory::Close,
                    CostAction::ExplicitClose,
                    subject,
                    ty.map(|ty| ty.user_facing().to_string()),
                    format!("{close_name}, explicit close"),
                    false,
                    block.id,
                    Some(*id),
                ));
            }
            _ => {}
        }
    }

    #[expect(
        clippy::too_many_lines,
        reason = "exhaustive wait classification over semantic terminators"
    )]
    fn collect_terminator_waits(&self, block: &SemBlock, events: &mut Vec<PhysicalCostEvent>) {
        let provenance = &block.terminator_provenance;
        match &block.terminator {
            SemTerminator::Suspend { kind, .. } => match kind {
                SuspendKind::Ask {
                    actor,
                    message,
                    policy,
                    sealed,
                } => {
                    let target = actor_handler_display(self.module, *actor, *message);
                    let reject = *policy == SendPolicy::Reject;
                    let detail = match (*sealed, reject) {
                        (true, true) => format!("{target} sealed completion (reject when full)"),
                        (true, false) => format!("{target} sealed completion"),
                        (false, true) => format!("{target} completion (reject when full)"),
                        (false, false) => format!("{target} completion"),
                    };
                    events.push(self.make_event(
                        provenance,
                        CostCategory::Wait,
                        CostAction::ActorAsk {
                            sealed: *sealed,
                            reject_when_full: reject,
                        },
                        Some(target),
                        None,
                        detail,
                        false,
                        block.id,
                        None,
                    ));
                }
                SuspendKind::Sleep => {
                    events.push(self.make_event(
                        provenance,
                        CostCategory::Wait,
                        CostAction::Sleep,
                        None,
                        None,
                        "sleep timer".into(),
                        false,
                        block.id,
                        None,
                    ));
                }
                SuspendKind::SleepUntil => {
                    events.push(self.make_event(
                        provenance,
                        CostCategory::Wait,
                        CostAction::SleepUntil,
                        None,
                        None,
                        "sleep_until deadline".into(),
                        false,
                        block.id,
                        None,
                    ));
                }
                SuspendKind::Await => {
                    events.push(self.make_event(
                        provenance,
                        CostCategory::Wait,
                        CostAction::TaskAwait,
                        None,
                        None,
                        "task await".into(),
                        false,
                        block.id,
                        None,
                    ));
                }
                SuspendKind::Join { mode, .. } => {
                    let detail = match mode {
                        TaskScopeJoinMode::Wait => "implicit task scope join",
                        TaskScopeJoinMode::CancelLosers => "task scope join (cancel losers)",
                        TaskScopeJoinMode::PropagateFault => "task scope join (fault drain)",
                    };
                    // Avoid reporting fault-drain mirror joins on the unwind
                    // ladder when a normal scope join exists, unless authored.
                    if *mode != TaskScopeJoinMode::PropagateFault {
                        events.push(self.make_event(
                            provenance,
                            CostCategory::Wait,
                            CostAction::ScopeJoin(*mode),
                            None,
                            None,
                            detail.into(),
                            false,
                            block.id,
                            None,
                        ));
                    }
                }
                SuspendKind::Select { has_timeout, .. } => {
                    let detail = if *has_timeout {
                        "select with timeout"
                    } else {
                        "select"
                    };
                    events.push(self.make_event(
                        provenance,
                        CostCategory::Wait,
                        CostAction::Select {
                            has_timeout: *has_timeout,
                        },
                        None,
                        None,
                        detail.into(),
                        false,
                        block.id,
                        None,
                    ));
                }
                SuspendKind::StreamNext { park: true } => {
                    events.push(self.make_event(
                        provenance,
                        CostCategory::Wait,
                        CostAction::StreamRecv,
                        None,
                        None,
                        "stream recv".into(),
                        false,
                        block.id,
                        None,
                    ));
                }
                SuspendKind::StreamSend { park: true } => {
                    events.push(self.make_event(
                        provenance,
                        CostCategory::Wait,
                        CostAction::StreamSend,
                        None,
                        None,
                        "stream send".into(),
                        false,
                        block.id,
                        None,
                    ));
                }
                // Non-parking stream and generator operations (`try_recv`,
                // `try_send`, non-waiting `next`) never wait.
                SuspendKind::StreamNext { park: false }
                | SuspendKind::StreamSend { park: false }
                | SuspendKind::GeneratorNext { may_wait: false } => {}
                SuspendKind::GeneratorNext { may_wait: true } => {
                    events.push(self.make_event(
                        provenance,
                        CostCategory::Wait,
                        CostAction::GeneratorNext,
                        None,
                        None,
                        "generator next".into(),
                        false,
                        block.id,
                        None,
                    ));
                }
                SuspendKind::Yield => {
                    events.push(self.make_event(
                        provenance,
                        CostCategory::Wait,
                        CostAction::GeneratorYield,
                        None,
                        None,
                        "generator yield".into(),
                        false,
                        block.id,
                        None,
                    ));
                }
                SuspendKind::NativeIo { operation } => {
                    events.push(self.make_event(
                        provenance,
                        CostCategory::Wait,
                        CostAction::NativeIo,
                        None,
                        None,
                        format!("async I/O ({operation:?})"),
                        false,
                        block.id,
                        None,
                    ));
                }
                SuspendKind::Offload { function } => {
                    let job = self.module.offloads.get(function.0 as usize);
                    let symbol = job.map_or("extern", |sig| sig.symbol.as_str());
                    let operation = if matches!(
                        job.and_then(|sig| sig.offload.as_ref()),
                        Some(hew_types::extern_table::OffloadKind::BlockingOn { .. })
                    ) {
                        "blocking_on"
                    } else {
                        "offload"
                    };
                    events.push(self.make_event(
                        provenance,
                        CostCategory::Wait,
                        CostAction::Offload,
                        Some(symbol.to_string()),
                        None,
                        format!("{operation} extern {symbol}"),
                        false,
                        block.id,
                        None,
                    ));
                }
                SuspendKind::SemaphoreAcquire { operation } => {
                    let detail = match operation {
                        hew_types::runtime_call::SemaphoreOp::Acquire => "semaphore acquire",
                        hew_types::runtime_call::SemaphoreOp::AcquireTimeout => {
                            "semaphore acquire with timeout"
                        }
                    };
                    events.push(self.make_event(
                        provenance,
                        CostCategory::Wait,
                        CostAction::SemaphoreAcquire,
                        None,
                        None,
                        detail.into(),
                        false,
                        block.id,
                        None,
                    ));
                }
                SuspendKind::ServiceAcquire { actor, .. } => {
                    let name = actor_display_name(self.module, *actor);
                    events.push(self.make_event(
                        provenance,
                        CostCategory::Wait,
                        CostAction::ServiceCall,
                        Some(name.clone()),
                        None,
                        format!("{name} service call"),
                        false,
                        block.id,
                        None,
                    ));
                }
                SuspendKind::RestartWait
                | SuspendKind::ActorSend
                | SuspendKind::Read
                | SuspendKind::Accept
                | SuspendKind::CallClosure
                | SuspendKind::Timeout
                | SuspendKind::ScopeDeadline => {
                    events.push(self.make_event(
                        provenance,
                        CostCategory::Wait,
                        CostAction::SuspendingCall,
                        None,
                        None,
                        format!("{kind:?}"),
                        false,
                        block.id,
                        None,
                    ));
                }
            },
            SemTerminator::ActorCall { id, operation, .. } if operation.may_suspend() => {
                let (action, subject, detail) = match operation {
                    ActorOperation::Submit { actor, .. } => {
                        let name = actor_display_name(self.module, *actor);
                        (
                            CostAction::ActorSubmitWait,
                            Some(name.clone()),
                            format!("{name} submission (may wait for mailbox room)"),
                        )
                    }
                    ActorOperation::AwaitStopped(..) => {
                        (CostAction::ActorLifecycleWait, None, "await stopped".into())
                    }
                    ActorOperation::AwaitRestarted(_) => (
                        CostAction::ActorLifecycleWait,
                        None,
                        "await restarted".into(),
                    ),
                    ActorOperation::SupervisorSpawn { .. } => {
                        (CostAction::SupervisorWait, None, "supervisor spawn".into())
                    }
                    ActorOperation::SupervisorStart { .. } => (
                        CostAction::SupervisorWait,
                        None,
                        "supervisor start member".into(),
                    ),
                    ActorOperation::RetryStart { .. } => (
                        CostAction::SupervisorWait,
                        None,
                        "retry start member".into(),
                    ),
                    ActorOperation::LocalObservation { .. } => (
                        CostAction::ActorObservationWait,
                        None,
                        "actor link/monitor".into(),
                    ),
                    _ => unreachable!("guarded by operation.may_suspend()"),
                };
                events.push(self.make_event(
                    provenance,
                    CostCategory::Wait,
                    action,
                    subject,
                    None,
                    detail,
                    false,
                    block.id,
                    Some(*id),
                ));
            }
            SemTerminator::Call { id, callee, .. } => {
                let checked_never = self.module.nonwaiting_applications.contains(&(
                    self.function.callable,
                    *id,
                    *callee,
                )) || self.checked_site_effect(provenance)
                    == Some(SuspensionEffect::Never);
                if !checked_never && self.waiting.contains(callee) {
                    let name = self
                        .names
                        .get(callee)
                        .map(|entry| entry.text.clone())
                        .filter(|text| !text.is_empty())
                        .unwrap_or_else(|| {
                            self.module
                                .callable(*callee)
                                .map_or_else(|| "call".into(), |c| c.symbol.clone())
                        });
                    events.push(self.make_event(
                        provenance,
                        CostCategory::Wait,
                        CostAction::SuspendingCall,
                        Some(name.clone()),
                        None,
                        format!("call {name} may wait"),
                        false,
                        block.id,
                        Some(*id),
                    ));
                }
            }
            SemTerminator::IndirectCall { id, targets, .. } => {
                let checked_never = targets.application == Some(SuspensionEffect::Never)
                    || self.checked_site_effect(provenance) == Some(SuspensionEffect::Never);
                let may_wait = !checked_never
                    && (targets
                        .known
                        .iter()
                        .any(|callee| self.waiting.contains(callee))
                        || self.checked_site_effect(provenance)
                            == Some(SuspensionEffect::MaySuspend));
                if may_wait {
                    events.push(self.make_event(
                        provenance,
                        CostCategory::Wait,
                        CostAction::SuspendingIndirectCall,
                        None,
                        None,
                        "indirect call may wait".into(),
                        false,
                        block.id,
                        Some(*id),
                    ));
                }
            }
            SemTerminator::DynCall {
                id, method, effect, ..
            } => {
                let checked_never =
                    self.checked_site_effect(provenance) == Some(SuspensionEffect::Never);
                let may_wait = !checked_never && *effect == SlotEffect::Suspends;
                if may_wait {
                    let name = short_def_name(&self.module.defs, *method);
                    events.push(self.make_event(
                        provenance,
                        CostCategory::Wait,
                        CostAction::SuspendingDynCall,
                        Some(name.clone()),
                        None,
                        format!("dynamic call {name} may wait"),
                        false,
                        block.id,
                        Some(*id),
                    ));
                }
            }
            // Structural polls (`Safepoint`), fault recovery (`RecoverFault`),
            // non-waiting `ActorCall`s (`CallStart`, `Submit { may_suspend: false }`,
            // etc.) and pure calls are deliberately excluded.
            _ => {}
        }
    }

    // A fresh call borrows the target and may borrow a trailing metadata
    // snapshot. Only the intervening payloads cross the ownership boundary.
    fn delivery_payload(args: &[hew_sir::BoundaryOperand]) -> &[hew_sir::BoundaryOperand] {
        match &args[1..] {
            [payload @ .., last] if last.decision == BoundaryDecision::Borrow => payload,
            payload => payload,
        }
    }

    fn collect_boundary_sends(
        &self,
        block: &SemBlock,
        sends: &mut Vec<PhysicalBoundarySend>,
    ) -> Result<(), PhysicalError> {
        let inputs = match &block.terminator {
            SemTerminator::Suspend {
                kind: SuspendKind::Ask { .. },
                inputs,
                ..
            } => Self::delivery_payload(inputs),
            SemTerminator::ActorCall {
                operation: ActorOperation::CallStart(_) | ActorOperation::StreamStart { .. },
                args,
                ..
            } => Self::delivery_payload(args),
            SemTerminator::ActorCall {
                operation: ActorOperation::Submit { .. },
                args,
                ..
            } => args.as_slice(),
            _ => return Ok(()),
        };
        let Some(site) = self.module.debug.site(&block.terminator_provenance) else {
            return Ok(());
        };
        for (index, input) in inputs.iter().enumerate() {
            let value = input.operand.value;
            let Some(ty) = self.types.get(&value).copied() else {
                continue;
            };
            let action = match input.decision {
                BoundaryDecision::Borrow => "borrow",
                BoundaryDecision::BorrowMut => "borrow exclusively",
                BoundaryDecision::Copy => "copy",
                BoundaryDecision::Move => "move",
                BoundaryDecision::Snapshot(SnapshotDecision::Share) => "share",
                BoundaryDecision::Snapshot(SnapshotDecision::DeepCopy) => "deep copy",
                BoundaryDecision::Snapshot(SnapshotDecision::Transfer) => "transfer",
            };
            let preparation = self.boundary_preparation(ty, value)?;
            sends.push(PhysicalBoundarySend {
                file: site.file,
                offset: site.offset,
                index: index + 1,
                ty: ty.user_facing().to_string(),
                action,
                preparation,
            });
        }
        Ok(())
    }

    fn boundary_preparation(
        &self,
        ty: &ResolvedTy,
        mut value: ValueId,
    ) -> Result<&'static str, PhysicalError> {
        let clone = self
            .module
            .type_facts
            .get(&TypeInstanceKey(ty.clone()))
            .map_or(CloneKind::None, |facts| facts.clone);
        let mut visited = BTreeSet::new();
        while visited.insert(value) {
            if let Some(Some(incoming)) = self.forwarded.get(&value) {
                value = *incoming;
                continue;
            }
            match self.producers.get(&value) {
                Some(SemOpKind::Move { source }) => value = source.value,
                Some(
                    SemOpKind::LoadCopy { .. }
                    | SemOpKind::CopyValue { .. }
                    | SemOpKind::AggregateProjectCopy { .. }
                    | SemOpKind::VariantProjectCopy { .. },
                ) => {
                    return Ok(match clone {
                        CloneKind::Bits => "bit copy",
                        CloneKind::Retain => "retain",
                        CloneKind::DeepCopy => "deep copy",
                        CloneKind::FieldWise => "field-wise copy",
                        CloneKind::None => {
                            return Err(PhysicalError::new(
                                "verified SIR copied a non-copyable value",
                            ));
                        }
                    });
                }
                Some(SemOpKind::LoadTake { .. }) => return Ok("take from storage"),
                Some(SemOpKind::Fork { .. }) => return Ok("copy on write"),
                _ if clone == CloneKind::Bits => return Ok("bit copy"),
                _ => return Ok(""),
            }
        }
        Ok("")
    }

    fn checked_site_effect(&self, provenance: &Provenance) -> Option<SuspensionEffect> {
        self.module
            .debug
            .primary_site_id(provenance)
            .and_then(|site| self.module.debug.checked_call_effects.get(&site).copied())
    }

    fn close_reason_for_end_lifetime(
        &self,
        mode: CleanupMode,
        provenance: &Provenance,
    ) -> CloseReason {
        match mode {
            CleanupMode::Abandon => CloseReason::Abandon,
            CleanupMode::Trap => CloseReason::Exceptional,
            CleanupMode::TerminalReceiver => CloseReason::ScopeExit,
            CleanupMode::Ordinary => {
                if self
                    .module
                    .debug
                    .primary_site_id(provenance)
                    .is_some_and(|site| self.module.debug.return_sites.contains(&site))
                {
                    CloseReason::EarlyReturn
                } else {
                    CloseReason::ScopeExit
                }
            }
        }
    }

    fn place_binding_name(&self, place: PlaceId) -> Option<String> {
        if let Some(binding) = self.function.binding_rooting(place) {
            return binding_subject_name(binding);
        }
        let decl = self.function.places.get(place.0 as usize)?;
        if let hew_sir::PlaceOrigin::Aggregate { base, shape, field } = &decl.origin {
            let parent = match *base {
                PlaceBase::Place(parent_place) => self.place_binding_name(parent_place)?,
                PlaceBase::Value(parent_value) => self.value_binding_name(parent_value)?,
            };
            let field_name = self.aggregate_field_name(*shape, *field);
            return Some(format!("{parent}.{field_name}"));
        }
        if let Some(projection) = self.place_plan.projection(place) {
            if let hew_sir::OwnerRoot::Local(root) = projection.root {
                if let Some(binding) = self.function.binding_rooting(root) {
                    return binding_subject_name(binding);
                }
            }
        }
        None
    }

    fn value_binding_name(&self, mut value: ValueId) -> Option<String> {
        let mut visited = BTreeSet::new();
        while visited.insert(value) {
            if let Some(binding) = self.function.binding_naming(value) {
                return binding_subject_name(binding);
            }
            if let Some(Some(incoming)) = self.forwarded.get(&value) {
                value = *incoming;
                continue;
            }
            match self.producers.get(&value) {
                Some(SemOpKind::Move { source } | SemOpKind::CopyValue { source }) => {
                    value = source.value;
                }
                Some(
                    SemOpKind::LoadCopy { place }
                    | SemOpKind::LoadTake { place }
                    | SemOpKind::LoadBorrow { place },
                ) => return self.place_binding_name(*place),
                _ => return None,
            }
        }
        None
    }

    /// The copy of one node that taking `source` apart may make. A match on a
    /// borrowed value reads the node and takes nothing out, and nothing else
    /// holds a node that was just made.
    fn node_detach(
        &self,
        provenance: &Provenance,
        source: &hew_sir::Operand,
        block: BlockId,
        op: OpId,
    ) -> Option<PhysicalCostEvent> {
        let ty = self.types.get(&source.value).copied()?;
        if let Some(SemOpKind::VariantMake { .. }) = self.producers.get(&source.value) {
            return None;
        }
        let mut enums = self.glue.variant_glue.iter();
        if !enums.any(|glue| glue.shares_node && glue.ty == *ty)
            || self.function.value_own(source.value) != Some(hew_sir::OwnKind::Owned)
        {
            return None;
        }
        Some(self.make_event(
            provenance,
            CostCategory::Copy,
            CostAction::ConditionalDetach,
            self.value_binding_name(source.value),
            Some(ty.user_facing().to_string()),
            format!("possible detach on shared {}", ty.user_facing()),
            true,
            block,
            Some(op),
        ))
    }

    fn is_unshared_literal_builder(&self, mut value: ValueId) -> bool {
        let mut visited = BTreeSet::new();
        while visited.insert(value) {
            if self.copied_values.contains(&value) {
                return false;
            }
            if let Some(binding) = self.function.binding_naming(value) {
                return binding.origin == hew_sir::BindingOrigin::LiteralBuilder;
            }
            if let Some(Some(incoming)) = self.forwarded.get(&value) {
                value = *incoming;
                continue;
            }
            match self.producers.get(&value) {
                Some(SemOpKind::Move { source }) => {
                    value = source.value;
                }
                Some(SemOpKind::LoadTake { place } | SemOpKind::LoadBorrow { place }) => {
                    if self.copied_places.contains(place) {
                        return false;
                    }
                    return self
                        .function
                        .binding_rooting(*place)
                        .is_some_and(|binding| {
                            binding.origin == hew_sir::BindingOrigin::LiteralBuilder
                        });
                }
                _ => return false,
            }
        }
        false
    }

    fn is_call_start(&self, value: ValueId) -> bool {
        self.resolve_call_start(value).is_some()
    }

    fn call_start_subject(&self, value: ValueId) -> Option<String> {
        let (receiver, protocol) = self.resolve_call_start(value)?;
        let handler = self
            .module
            .actors
            .get(protocol.actor.0 as usize)
            .and_then(|a| a.handlers.iter().find(|h| h.message_id == protocol.message))
            .map_or("message", |h| h.name.as_str());
        if let Some(recv_name) = receiver.and_then(|r| self.value_binding_name(r)) {
            return Some(format!("{recv_name}.{handler}"));
        }
        Some(actor_handler_display(
            self.module,
            protocol.actor,
            protocol.message,
        ))
    }

    fn resolve_call_start(
        &self,
        mut value: ValueId,
    ) -> Option<(Option<ValueId>, &ActorCallProtocol)> {
        let mut visited = BTreeSet::new();
        while visited.insert(value) {
            if let Some((receiver, protocol)) = self.call_starts.get(&value) {
                return Some((*receiver, protocol));
            }
            if let Some(Some(incoming)) = self.forwarded.get(&value) {
                value = *incoming;
                continue;
            }
            if let Some(SemOpKind::Move { source }) = self.producers.get(&value) {
                value = source.value;
                continue;
            }
            break;
        }
        None
    }

    fn aggregate_field_name(&self, shape: hew_sir::AggregateShapeRef, field: u32) -> String {
        match shape {
            hew_sir::AggregateShapeRef::Tuple => field.to_string(),
            hew_sir::AggregateShapeRef::Record(id) => self
                .module
                .aggregate_shapes
                .get(id.0 as usize)
                .and_then(|s| s.fields.get(field as usize))
                .map_or_else(|| field.to_string(), |f| f.name.clone()),
        }
    }

    fn aggregate_field_subject(
        &self,
        aggregate: ValueId,
        shape: hew_sir::AggregateShapeRef,
        field: u32,
    ) -> Option<String> {
        let base = self.value_binding_name(aggregate)?;
        let field_name = self.aggregate_field_name(shape, field);
        Some(format!("{base}.{field_name}"))
    }

    #[expect(
        clippy::too_many_lines,
        reason = "exhaustive runtime copy, retain, element-read and detach classification"
    )]
    fn runtime_copy_or_detach(
        &self,
        family: RuntimeCallFamily,
        receiver_ty: &ResolvedTy,
    ) -> Result<Option<(CostAction, String, String, bool)>, PhysicalError> {
        let ty_name = receiver_ty.user_facing().to_string();
        match family {
            RuntimeCallFamily::Vector(
                VecValueOp::Push
                | VecValueOp::Set
                | VecValueOp::Pop
                | VecValueOp::Remove
                | VecValueOp::Clear
                | VecValueOp::Swap
                | VecValueOp::Append
                | VecValueOp::OpenSlot,
            )
            | RuntimeCallFamily::Array(ArrayValueOp::Set | ArrayValueOp::OpenSlot)
            | RuntimeCallFamily::Map(
                MapValueOp::Insert
                | MapValueOp::InsertVacant
                | MapValueOp::Remove
                | MapValueOp::Clear
                | MapValueOp::OpenSlot
                | MapValueOp::TryOpenSlot,
            )
            | RuntimeCallFamily::Set(SetValueOp::Insert | SetValueOp::Remove | SetValueOp::Clear)
            | RuntimeCallFamily::BytesPush
            | RuntimeCallFamily::BytesSet
            | RuntimeCallFamily::BytesPop
            | RuntimeCallFamily::BytesAppend
            | RuntimeCallFamily::StringAppend
            | RuntimeCallFamily::StringPush
            | RuntimeCallFamily::StringAppendLiteral
            | RuntimeCallFamily::StringAppendI64
            | RuntimeCallFamily::StringAppendU64
            | RuntimeCallFamily::StringAppendF64
            | RuntimeCallFamily::StringAppendBool
            | RuntimeCallFamily::HashMapInsertLayout
            | RuntimeCallFamily::HashMapRemoveLayout
            | RuntimeCallFamily::HashMapClearLayout
            | RuntimeCallFamily::HashSetInsertLayout
            | RuntimeCallFamily::HashSetRemoveLayout
            | RuntimeCallFamily::HashSetClearLayout => Ok(Some((
                CostAction::ConditionalDetach,
                ty_name.clone(),
                format!("possible detach on shared {ty_name}"),
                true,
            ))),
            RuntimeCallFamily::HashMapCloneLayout
            | RuntimeCallFamily::HashSetCloneLayout
            | RuntimeCallFamily::StringClone
            | RuntimeCallFamily::RcClone
            | RuntimeCallFamily::WeakCloneRc
            | RuntimeCallFamily::SinkClone
            | RuntimeCallFamily::CancelTokenRetain => Ok(Some((
                CostAction::Retain,
                ty_name.clone(),
                format!("retain {ty_name}"),
                false,
            ))),
            RuntimeCallFamily::BytesSlice | RuntimeCallFamily::BytesSliceFrom => Ok(Some((
                CostAction::Retain,
                ty_name.clone(),
                format!("retain {ty_name} slice (conditional)"),
                true,
            ))),
            RuntimeCallFamily::BytesConcat | RuntimeCallFamily::StringConcat => Ok(Some((
                CostAction::DeepCopy,
                ty_name.clone(),
                format!("copy {ty_name} concatenation"),
                false,
            ))),
            RuntimeCallFamily::Encoding(EncodingOp::Clone) => Ok(Some((
                CostAction::DeepCopy,
                ty_name.clone(),
                format!("deep copy {ty_name}"),
                false,
            ))),
            RuntimeCallFamily::Vector(VecValueOp::Slice | VecValueOp::SliceFrom) => Ok(Some((
                CostAction::ElementCopy,
                ty_name.clone(),
                format!("element copy slice of {ty_name}"),
                false,
            ))),
            RuntimeCallFamily::Map(MapValueOp::Keys | MapValueOp::Values | MapValueOp::Entries)
            | RuntimeCallFamily::HashMapKeysLayout
            | RuntimeCallFamily::HashMapValuesLayout
            | RuntimeCallFamily::HashMapEntriesLayout
            | RuntimeCallFamily::Set(SetValueOp::Elements)
            | RuntimeCallFamily::HashSetToVecLayout => Ok(Some((
                CostAction::ElementCopy,
                ty_name.clone(),
                format!("element copy {ty_name}"),
                false,
            ))),
            RuntimeCallFamily::Vector(VecValueOp::Index | VecValueOp::Get)
            | RuntimeCallFamily::Array(ArrayValueOp::Index) => {
                let Some(elem_ty) = sequence_element_type(receiver_ty) else {
                    return Ok(None);
                };
                if is_inline_scalar_ty(elem_ty) {
                    return Ok(None);
                }
                let Some((action, detail)) = describe_clone(self.module, self.glue, elem_ty)?
                else {
                    return Ok(None);
                };
                let conditional = matches!(family, RuntimeCallFamily::Vector(VecValueOp::Get));
                let full_detail = if conditional {
                    format!("{detail} (element read, conditional)")
                } else {
                    format!("{detail} (element read)")
                };
                Ok(Some((
                    action,
                    elem_ty.user_facing().to_string(),
                    full_detail,
                    conditional,
                )))
            }
            RuntimeCallFamily::Map(MapValueOp::Index | MapValueOp::Get)
            | RuntimeCallFamily::HashMapGetLayout => {
                let ResolvedTy::Named { args, .. } = receiver_ty else {
                    return Ok(None);
                };
                let Some(val_ty) = args.get(1) else {
                    return Ok(None);
                };
                if is_inline_scalar_ty(val_ty) {
                    return Ok(None);
                }
                let Some((action, detail)) = describe_clone(self.module, self.glue, val_ty)? else {
                    return Ok(None);
                };
                let conditional = matches!(
                    family,
                    RuntimeCallFamily::Map(MapValueOp::Get) | RuntimeCallFamily::HashMapGetLayout
                );
                let full_detail = if conditional {
                    format!("{detail} (map read, conditional)")
                } else {
                    format!("{detail} (map read)")
                };
                Ok(Some((
                    action,
                    val_ty.user_facing().to_string(),
                    full_detail,
                    conditional,
                )))
            }
            RuntimeCallFamily::Map(MapValueOp::CursorNext)
            | RuntimeCallFamily::Set(SetValueOp::CursorNext) => {
                let has_owned = match receiver_ty {
                    ResolvedTy::Named { args, .. } => args.iter().any(|arg| {
                        self.module
                            .type_facts
                            .get(&TypeInstanceKey(arg.clone()))
                            .is_some_and(|f| {
                                !is_inline_scalar_ty(arg) && f.clone != CloneKind::None
                            })
                    }),
                    _ => false,
                };
                if has_owned {
                    Ok(Some((
                        CostAction::ElementCopy,
                        ty_name.clone(),
                        format!("element copy {ty_name} cursor (conditional)"),
                        true,
                    )))
                } else {
                    Ok(None)
                }
            }
            _ => Ok(None),
        }
    }

    fn already_copied_at_site(&self, mut value: ValueId, site: Option<hew_sir::SiteId>) -> bool {
        let mut visited = BTreeSet::new();
        while visited.insert(value) {
            if let Some((copy_prov, _)) = self.copy_sources.get(&value) {
                if site.is_none() || self.module.debug.primary_site_id(copy_prov) == site {
                    return true;
                }
            }
            if let Some(Some(incoming)) = self.forwarded.get(&value) {
                value = *incoming;
                continue;
            }
            if let Some(SemOpKind::Move { source }) = self.producers.get(&value) {
                value = source.value;
                continue;
            }
            break;
        }
        false
    }

    fn is_pure_literal_producer(&self, mut value: ValueId) -> bool {
        let mut visited = BTreeSet::new();
        while visited.insert(value) {
            if let Some(Some(incoming)) = self.forwarded.get(&value) {
                value = *incoming;
                continue;
            }
            return matches!(
                self.producers.get(&value),
                Some(
                    SemOpKind::ConstInteger(_)
                        | SemOpKind::ConstFloat(_)
                        | SemOpKind::ConstBool(_)
                        | SemOpKind::ConstChar(_)
                        | SemOpKind::ConstUnit
                        | SemOpKind::ConstDuration(_)
                )
            );
        }
        false
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum CloseReason {
    ScopeExit,
    EarlyReturn,
    Replacement,
    Temporary,
    Abandon,
    Exceptional,
}

impl CloseReason {
    const fn action(self) -> CostAction {
        match self {
            Self::ScopeExit => CostAction::ScopeExitClose,
            Self::EarlyReturn => CostAction::EarlyReturnClose,
            Self::Replacement => CostAction::ReplacementClose,
            Self::Temporary => CostAction::TemporaryClose,
            Self::Abandon => CostAction::AbandonClose,
            Self::Exceptional => CostAction::ExceptionalClose,
        }
    }

    const fn label(self) -> &'static str {
        match self {
            Self::ScopeExit => "scope exit",
            Self::EarlyReturn => "early return",
            Self::Replacement => "replacement",
            Self::Temporary => "temporary",
            Self::Abandon => "abandon",
            Self::Exceptional => "exceptional cleanup",
        }
    }
}

struct ResourceCloseInfo {
    resource_ty: String,
    close_name: String,
    conditional: bool,
}

#[expect(
    clippy::too_many_arguments,
    clippy::too_many_lines,
    reason = "recursive resource close resolution shares module tables and cycle guard"
)]
fn collect_resource_closes(
    module: &SemModule,
    glue: &PhysicalGlue,
    names: &BTreeMap<CallableId, DisplayName>,
    ty: &ResolvedTy,
    action: DestroyAction,
    conditional: bool,
    via_container: bool,
    visited: &mut BTreeSet<ResolvedTy>,
    out: &mut Vec<ResourceCloseInfo>,
) {
    match action {
        DestroyAction::Resource(id) => {
            if let Some(descriptor) = glue.resources.get(id.0 as usize) {
                let close_name =
                    resource_close_name(module, names, &descriptor.ty, &descriptor.release);
                let close_name = if via_container {
                    format!("{close_name} (via {})", ty.user_facing())
                } else {
                    close_name
                };
                let resource_ty = if matches!(descriptor.release, ResourceRelease::ActorCall) {
                    "ActorCall".to_string()
                } else {
                    descriptor.ty.user_facing().to_string()
                };
                out.push(ResourceCloseInfo {
                    resource_ty,
                    close_name,
                    conditional,
                });
            }
        }
        DestroyAction::Aggregate(id) => {
            if !visited.insert(ty.clone()) {
                return;
            }
            if let Some(agg) = glue.aggregate_glue.get(id.0 as usize) {
                for field in &agg.fields {
                    if let Some(field_destroy) = field.destroy {
                        collect_resource_closes(
                            module,
                            glue,
                            names,
                            &field.ty,
                            field_destroy,
                            conditional,
                            true,
                            visited,
                            out,
                        );
                    }
                }
            }
            visited.remove(ty);
        }
        DestroyAction::Variant(id) => {
            if !visited.insert(ty.clone()) {
                return;
            }
            if let Some(variant_glue) = glue.variant_glue.get(id.0 as usize) {
                for case in &variant_glue.variants {
                    for field in &case.fields {
                        if let Some(field_destroy) = field.destroy {
                            collect_resource_closes(
                                module,
                                glue,
                                names,
                                &field.ty,
                                field_destroy,
                                true,
                                true,
                                visited,
                                out,
                            );
                        }
                    }
                }
            }
            visited.remove(ty);
        }
        DestroyAction::Vector(id) | DestroyAction::Array(id) => {
            if !visited.insert(ty.clone()) {
                return;
            }
            if let Some(vec_glue) = glue.vector_glue.get(id.0 as usize) {
                if let Some(elem_destroy) = vec_glue.element.destroy {
                    collect_resource_closes(
                        module,
                        glue,
                        names,
                        &vec_glue.element.ty,
                        elem_destroy,
                        conditional,
                        true,
                        visited,
                        out,
                    );
                }
            }
            visited.remove(ty);
        }
        DestroyAction::Map(id) => {
            if !visited.insert(ty.clone()) {
                return;
            }
            if let Some(map_glue) = glue.map_glue.get(id.0 as usize) {
                for entry in [&map_glue.key, &map_glue.value] {
                    if let Some(entry_destroy) = entry.destroy {
                        collect_resource_closes(
                            module,
                            glue,
                            names,
                            &entry.ty,
                            entry_destroy,
                            conditional,
                            true,
                            visited,
                            out,
                        );
                    }
                }
            }
            visited.remove(ty);
        }
        DestroyAction::Set(id) => {
            if !visited.insert(ty.clone()) {
                return;
            }
            if let Some(set_glue) = glue.set_glue.get(id.0 as usize) {
                if let Some(elem_destroy) = set_glue.element.destroy {
                    collect_resource_closes(
                        module,
                        glue,
                        names,
                        &set_glue.element.ty,
                        elem_destroy,
                        conditional,
                        true,
                        visited,
                        out,
                    );
                }
            }
            visited.remove(ty);
        }
        DestroyAction::RcRelease(id) => {
            if !visited.insert(ty.clone()) {
                return;
            }
            if let Some(shared) = glue.shared_glue.get(id.0 as usize) {
                if let Some(payload_destroy) = shared.payload.destroy {
                    collect_resource_closes(
                        module,
                        glue,
                        names,
                        &shared.payload.ty,
                        payload_destroy,
                        true,
                        true,
                        visited,
                        out,
                    );
                }
            }
            visited.remove(ty);
        }
        DestroyAction::Callable => {
            if !visited.insert(ty.clone()) {
                return;
            }
            if let Some(env) = glue.environment_glue.iter().find(|env| &env.ty == ty) {
                for field in &env.fields {
                    if let Some(field_destroy) = field.destroy {
                        collect_resource_closes(
                            module,
                            glue,
                            names,
                            &field.ty,
                            field_destroy,
                            conditional,
                            true,
                            visited,
                            out,
                        );
                    }
                }
            }
            visited.remove(ty);
        }
        // Ordinary non-resource reference releases (string, bytes, actor
        // handle, children view, weak ref, encoding, erased non-resource
        // handles) are deliberately excluded from resource closes.
        DestroyAction::StringRelease
        | DestroyAction::BytesRelease
        | DestroyAction::ActorRelease
        | DestroyAction::ChildrenRelease
        | DestroyAction::WeakRelease
        | DestroyAction::StartKeysRelease
        | DestroyAction::Encoding
        | DestroyAction::EndHandle
        | DestroyAction::TraitObject
        | DestroyAction::SharedTraitObject => {}
    }
}

fn describe_clone(
    module: &SemModule,
    glue: &PhysicalGlue,
    ty: &ResolvedTy,
) -> Result<Option<(CostAction, String)>, PhysicalError> {
    let Some(facts) = module.type_facts.get(&TypeInstanceKey(ty.clone())) else {
        return Ok(None);
    };
    let Some(action) = clone_action_for_type(ty, facts.clone, &glue.ids)? else {
        return Ok(None);
    };
    let name = ty.user_facing();
    let result = match action {
        CloneAction::Bitwise => (CostAction::BitCopy, format!("bit copy {name}")),
        CloneAction::StringRetain => (CostAction::Retain, "retain string".into()),
        CloneAction::BytesRetain => (CostAction::Retain, "retain bytes".into()),
        // Descriptor-backed collections (`Vec`, `HashMap`, `HashSet`, `[T; N]`)
        // all share storage via an atomic refcount retain (`hew_vec_clone_owned`,
        // `hew_hashmap_clone_layout`, `hew_hashset_clone_layout`, `hew_array_clone`);
        // any O(n) element copy happens only on a later mutating detach.
        CloneAction::ActorRetain
        | CloneAction::ChildrenRetain
        | CloneAction::TraitObjectRetain
        | CloneAction::RcRetain
        | CloneAction::WeakRetain
        | CloneAction::Vector(_)
        | CloneAction::Map(_)
        | CloneAction::Set(_)
        | CloneAction::Array(_) => (CostAction::Retain, format!("retain {name}")),
        CloneAction::Variant(id) if glue.variant_glue[id.0 as usize].shares_node => {
            (CostAction::Retain, format!("retain {name}"))
        }
        CloneAction::Aggregate(_) | CloneAction::Variant(_) | CloneAction::Callable => (
            CostAction::StructuralCopy,
            format!("structural copy {name}"),
        ),
        CloneAction::Encoding => (CostAction::DeepCopy, format!("deep copy {name}")),
        CloneAction::User(_) => (CostAction::UserClone, format!("clone {name}")),
        CloneAction::TraitObjectDetach => (CostAction::UserClone, format!("clone {name} payload")),
    };
    Ok(Some(result))
}

fn binding_subject_name(binding: &hew_sir::Binding) -> Option<String> {
    if binding.origin != hew_sir::BindingOrigin::Authored || binding.name.is_empty() {
        None
    } else {
        Some(binding.name.clone())
    }
}

fn is_inline_scalar_ty(ty: &ResolvedTy) -> bool {
    matches!(
        ty,
        ResolvedTy::Unit
            | ResolvedTy::Bool
            | ResolvedTy::I8
            | ResolvedTy::I16
            | ResolvedTy::I32
            | ResolvedTy::I64
            | ResolvedTy::Isize
            | ResolvedTy::U8
            | ResolvedTy::U16
            | ResolvedTy::U32
            | ResolvedTy::U64
            | ResolvedTy::Usize
            | ResolvedTy::F32
            | ResolvedTy::F64
            | ResolvedTy::Char
            | ResolvedTy::Duration
            | ResolvedTy::Instant
    )
}

/// Compute the set of callables that can perform a language-visible wait,
/// excluding structural polls (`Safepoint`), fault recovery, non-parking
/// stream ops, and non-waiting actor operations.
fn waiting_callables(checked: &hew_sir::CheckedModule<'_>) -> BTreeSet<CallableId> {
    let module = checked.module();
    let mut direct = BTreeSet::new();
    let mut edges: BTreeMap<CallableId, Vec<CallableId>> = BTreeMap::new();

    for function in &module.functions {
        let Some(certificate) = checked.function(function.callable) else {
            continue;
        };
        let lifetimes = certificate.place_lifetimes();
        for block in function
            .blocks
            .iter()
            .filter(|block| lifetimes.is_reachable(block.id))
        {
            match &block.terminator {
                SemTerminator::Suspend { kind, .. } => match kind {
                    SuspendKind::StreamNext { park: false }
                    | SuspendKind::StreamSend { park: false }
                    | SuspendKind::GeneratorNext { may_wait: false } => {}
                    _ => {
                        direct.insert(function.callable);
                    }
                },
                SemTerminator::ActorCall { operation, .. } if operation.may_suspend() => {
                    direct.insert(function.callable);
                }
                SemTerminator::Call { id, callee, .. } => {
                    if !module
                        .nonwaiting_applications
                        .contains(&(function.callable, *id, *callee))
                    {
                        edges.entry(function.callable).or_default().push(*callee);
                    }
                }
                SemTerminator::IndirectCall { targets, .. } => {
                    if targets.application != Some(SuspensionEffect::Never) {
                        edges
                            .entry(function.callable)
                            .or_default()
                            .extend(&targets.known);
                    }
                }
                SemTerminator::DynCall { effect, method, .. } => {
                    if *effect == SlotEffect::Suspends {
                        direct.insert(function.callable);
                    } else {
                        edges.entry(function.callable).or_default().extend(
                            module
                                .vtables
                                .iter()
                                .flat_map(|table| &table.slots)
                                .filter(|slot| slot.method == *method)
                                .map(|slot| slot.callee),
                        );
                    }
                }
                _ => {}
            }
        }
    }

    loop {
        let mut changed = false;
        for (caller, callees) in &edges {
            if callees.iter().any(|callee| direct.contains(callee)) {
                changed |= direct.insert(*caller);
            }
        }
        if !changed {
            return direct;
        }
    }
}

struct ProducerIndex<'a> {
    producers: BTreeMap<ValueId, &'a SemOpKind>,
    copy_sources: BTreeMap<ValueId, (Provenance, Option<OpId>)>,
    forwarded: BTreeMap<ValueId, Option<ValueId>>,
    call_starts: BTreeMap<ValueId, (Option<ValueId>, ActorCallProtocol)>,
    copied_places: BTreeSet<PlaceId>,
    copied_values: BTreeSet<ValueId>,
}

fn index_function_producers(function: &SemFunction) -> ProducerIndex<'_> {
    let mut producers = BTreeMap::new();
    let mut copy_sources = BTreeMap::new();
    let mut forwarded = BTreeMap::new();
    let mut call_starts = BTreeMap::new();
    let mut copied_places = BTreeSet::new();
    let mut copied_values = BTreeSet::new();
    let block_args: BTreeMap<_, _> = function
        .blocks
        .iter()
        .map(|block| (block.id, &block.args))
        .collect();
    for block in &function.blocks {
        for op in block.operations() {
            match &op.kind {
                SemOpKind::LoadCopy { place } => {
                    copied_places.insert(*place);
                }
                SemOpKind::CopyValue { source } => {
                    copied_values.insert(source.value);
                }
                _ => {}
            }
            let is_copy = matches!(
                op.kind,
                SemOpKind::LoadCopy { .. }
                    | SemOpKind::CopyValue { .. }
                    | SemOpKind::AggregateProjectCopy { .. }
                    | SemOpKind::VariantProjectCopy { .. }
            );
            for result in &op.results {
                producers.insert(result.id, &op.kind);
                if is_copy {
                    copy_sources.insert(result.id, (op.provenance.clone(), Some(op.id)));
                }
            }
        }
        if let SemTerminator::ActorCall {
            operation: ActorOperation::CallStart(protocol),
            args,
            result,
            normal,
            ..
        } = &block.terminator
        {
            let receiver = args.first().map(|arg| arg.operand.value);
            if let hew_sir::CallResult::Value(def) = result {
                call_starts.insert(def.id, (receiver, protocol.clone()));
            }
            if let Some(target_args) = block_args.get(&normal.target) {
                if let Some(first_arg) = target_args.first() {
                    call_starts.insert(first_arg.value, (receiver, protocol.clone()));
                }
            }
        }
        block.terminator.visit_successors(|edge| {
            if let Some(args) = block_args.get(&edge.target) {
                for (argument, incoming) in args.iter().zip(&edge.args) {
                    forwarded
                        .entry(argument.value)
                        .and_modify(|previous| {
                            if *previous != Some(incoming.value) {
                                *previous = None;
                            }
                        })
                        .or_insert(Some(incoming.value));
                }
            }
        });
    }
    ProducerIndex {
        producers,
        copy_sources,
        forwarded,
        call_starts,
        copied_places,
        copied_values,
    }
}

fn is_all_leaves_absent(
    lifetimes: &PlaceLifetimes,
    place_plan: &hew_sir::PlacePlan,
    op: OpId,
    place: PlaceId,
) -> bool {
    let Some(contents) = lifetimes.cleanup_contents(op) else {
        return false;
    };
    if let Some(projection) = place_plan.projection(place) {
        if !projection.leaves.is_empty() {
            return projection.leaves.iter().all(|leaf| {
                contents
                    .get(leaf)
                    .is_some_and(|&state| state == LeafContents::Absent)
            });
        }
    }
    contents
        .get(&place)
        .is_some_and(|&state| state == LeafContents::Absent)
}

// Taking a function value leaves a borrowing adapter at the declared
// entry. The direct body contains the authored operations.
fn borrowing_adapters(module: &SemModule) -> BTreeSet<CallableId> {
    module
        .callables
        .iter()
        .filter_map(|callable| match callable.instance {
            CallableInstance::DirectBody { entry } => Some(entry),
            _ => None,
        })
        .collect()
}

fn is_artificial_callable(module: &SemModule, id: CallableId) -> bool {
    let Some(callable) = module.callable(id) else {
        return true;
    };
    matches!(
        callable.instance,
        CallableInstance::EntryAdapter
            | CallableInstance::ActorInterceptEntry { .. }
            | CallableInstance::ActorSupervisorIntercept { .. }
            | CallableInstance::ActorConstruction { .. }
            | CallableInstance::SupervisorChild { .. }
            | CallableInstance::SupervisorMember { .. }
            | CallableInstance::SupervisorIntensity { .. }
            | CallableInstance::SupervisorSize { .. }
            | CallableInstance::SupervisorBackoff { .. }
            | CallableInstance::SupervisorStopBound { .. }
    )
}

fn callable_generic_args(module: &SemModule, id: CallableId) -> Vec<String> {
    let Some(callable) = module.callable(id) else {
        return Vec::new();
    };
    let source = match callable.instance {
        CallableInstance::DirectBody { entry } => module.callable(entry),
        _ => Some(callable),
    };
    match source.map(|header| &header.instance) {
        Some(
            CallableInstance::Generic(hew_sir::SirInstanceKey { type_args, .. })
            | CallableInstance::ActorMember { type_args },
        ) => type_args
            .iter()
            .map(|ty| ty.user_facing().to_string())
            .collect(),
        _ => Vec::new(),
    }
}

fn short_def_name(defs: &hew_types::DefTable, id: hew_types::DefId) -> String {
    defs.name(id).to_string()
}

fn actor_display_name(module: &SemModule, actor: hew_sir::ActorId) -> String {
    module.actors.get(actor.0 as usize).map_or_else(
        || "Actor".into(),
        |a| short_def_name(&module.defs, a.declaration),
    )
}

fn actor_handler_display(module: &SemModule, actor: hew_sir::ActorId, message: u32) -> String {
    let actor_name = actor_display_name(module, actor);
    let handler = module
        .actors
        .get(actor.0 as usize)
        .and_then(|a| a.handlers.iter().find(|h| h.message_id == message))
        .map_or("message", |h| h.name.as_str());
    format!("{actor_name}.{handler}")
}

fn resource_close_name(
    module: &SemModule,
    names: &BTreeMap<CallableId, DisplayName>,
    ty: &ResolvedTy,
    release: &ResourceRelease,
) -> String {
    match release {
        ResourceRelease::RecordClose { close, .. } | ResourceRelease::OpaqueClose { close, .. } => {
            if let Some(entry) = names.get(close) {
                if !entry.text.is_empty() {
                    return entry.text.clone();
                }
            }
            format!("{}.close", ty.user_facing())
        }
        ResourceRelease::Nominal { lifecycle, .. } => {
            format!(
                "{}.close",
                short_def_name(&module.defs, lifecycle.resource_declaration)
            )
        }
        ResourceRelease::Task => "Task.close".into(),
        ResourceRelease::ActorCall => "ActorCall.close".into(),
        ResourceRelease::ActorRequest => "ActorRequest.release".into(),
        ResourceRelease::Generator => "Generator.close".into(),
        ResourceRelease::Stream => "Stream.close".into(),
        ResourceRelease::Sink => "Sink.close".into(),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn cost_projection_preserves_direct_body_sites_and_real_stream_waits() {
        let module = super::super::tests::lower_source(include_str!(
            "../../../tools/hew-cli/tests/fixtures/show_costs_collections.hew"
        ));
        let (direct, entry) = module
            .callables
            .iter()
            .find_map(|c| match c.instance {
                CallableInstance::DirectBody { entry } => Some((c.id, entry)),
                _ => None,
            })
            .expect("taking keep<string> needs a borrowing adapter");
        let plan = super::super::PhysicalPlan::new(hew_sir::check_module(&module).unwrap());
        let events = plan.cost_report().unwrap().events;
        assert!(events.iter().any(|e| e.callable == direct
            && !e.generated
            && e.generic_args == ["string"]
            && e.action == CostAction::Retain));
        assert!(events
            .iter()
            .filter(|e| e.callable == entry)
            .all(|e| e.generated));
        let waits: Vec<_> = events
            .iter()
            .filter(|e| e.category == CostCategory::Wait)
            .map(|e| &e.action)
            .collect();
        assert_eq!(waits, [&CostAction::StreamSend, &CostAction::StreamRecv]);
    }
}
