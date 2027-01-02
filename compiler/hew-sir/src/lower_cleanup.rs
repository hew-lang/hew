//! Exit cleanup order. Every exit from a lexical region owes the same kinds of
//! release in the same order: join task scopes, end argument loans, destroy
//! temporaries, then per scope (innermost first) run its defers, end its scope
//! loans and end its bindings. An argument loan a pending defer can name counts
//! as a loan of that defer's scope. Scopes that share a [`ReleaseGroup`] run
//! all their defers before any of their bindings end. The `plan_*` functions
//! compute that order from the builder's lexical state without emitting; the
//! emitters replay it.
//!
//! Ordinary exits have one continuation each and emit their steps inline.
//! Fault exits share one cleanup ladder per body: each step becomes a rung
//! block identified by the step and the rung after it, so every fault site
//! whose remaining cleanup is the same suffix jumps into the same blocks, and
//! the cleanup a body emits grows with its owners, not with its fault sites.

use std::collections::{BTreeMap, BTreeSet};

use crate::SirLoweringError;

use super::{
    BindingId, BindingTarget, Builder, Edge, PlaceOrigin, Provenance, ResolvedTy, SemOpKind,
};
use crate::{DeferId, PlaceId, SemTerminator, TaskScopeId, TaskScopeJoinMode, ValueId};

/// One release an exit owes.
#[derive(Clone, PartialEq, Eq, PartialOrd, Ord)]
pub(super) enum ExitStep {
    /// Join a task scope's children, then close it.
    JoinScope {
        scope: TaskScopeId,
        mode: TaskScopeJoinMode,
    },
    EndLoan(ValueId),
    Destroy(ValueId),
    /// Run a pending defer. `view` is the binding environment its body is
    /// lowered against.
    ///
    /// A body that assigns an emptied place initializes it, and one that
    /// assigns a present place replaces it, so the body is lowered per entry
    /// state: `seats` is the exit's place state when it began and `after`
    /// the defers it ran before this one, whose takes and stores carry into
    /// this body.
    Defer {
        id: DeferId,
        view: Vec<(BindingId, BindingTarget)>,
        /// Shared by every defer step of one drain plan.
        seats: std::rc::Rc<super::deferred::SeatState>,
        after: Vec<DeferId>,
    },
    /// End a local binding's storage, or a deferred actor-state seat (D447).
    EndLifetime(PlaceId),
    /// Take a `var self` method's receiver from its place for the caller,
    /// after the body's deferred actions have run, then end the place.
    HandBackReceiver(PlaceId),
}

/// The scopes that one source block spans. A lending `let ... else` nests the
/// rest of its block in a scope of its own, but the source opens none there:
/// every defer of the block runs before any of its locals is released.
#[derive(Clone, Copy, Default)]
pub(super) struct ReleaseGroup {
    /// The index of the group's outermost scope.
    pub(super) start: usize,
    /// The argument loans open when the group began.
    pub(super) loan_depth: usize,
}

/// Where a fault exit ends once its cleanup has run.
#[derive(Clone, Copy)]
pub(super) enum ExitEnd {
    /// Leave the body with the fault.
    Unwind,
    /// Finish the enclosing deferred body or recovery boundary.
    Finish(crate::BlockId),
}

/// The fault cleanup rungs a body has emitted: `(next rung, step)` to the
/// rung's block. A rung's block runs the step and continues at the next rung.
/// The next rung leads the key: it tells most rungs apart without comparing
/// the steps' seat states.
#[derive(Default)]
pub(super) struct CleanupLadder {
    rungs: BTreeMap<(crate::BlockId, ExitStep), crate::BlockId>,
    unwind: Option<crate::BlockId>,
    /// The seat state each deferred-body rung leaves. Other rungs leave the
    /// seats as they found them.
    defer_exits: BTreeMap<crate::BlockId, super::deferred::SeatState>,
}

/// The ordered releases of a scope drain, and whether its outcome must be
/// dispatched afterwards.
pub(super) struct DrainPlan {
    steps: Vec<ExitStep>,
    /// Owning lexical scope exit site for each entry in [`Self::steps`].
    step_sites: Vec<Option<hew_hir::SiteId>>,
    /// On a fault drain, the ends of immutable bindings that every path has
    /// moved out, which run before the drain's defers: see
    /// [`Builder::plan_scope_drain`].
    hoisted: Vec<ExitStep>,
    ran_defer: bool,
}

impl Builder<'_, '_> {
    /// Whether releasing a value of `ty` can run an authored `close`.
    pub(super) fn release_may_fault(&self, ty: &ResolvedTy) -> bool {
        self.service.release_properties(ty).may_fault
    }

    /// Join every task scope opened at or above `floor`, innermost first.
    pub(super) fn plan_task_joins(&self, floor: usize, cancel: bool) -> Vec<ExitStep> {
        self.task_scopes
            .iter()
            .rev()
            .take_while(|frame| frame.depth >= floor)
            .map(|frame| ExitStep::JoinScope {
                scope: frame.scope,
                mode: if cancel {
                    TaskScopeJoinMode::PropagateFault
                } else {
                    TaskScopeJoinMode::Wait
                },
            })
            .collect()
    }

    /// End the argument and receiver loans opened since `depth`, innermost first.
    pub(super) fn plan_argument_loans(&self, depth: usize) -> Vec<ExitStep> {
        self.argument_receiver_loans
            .get(depth..)
            .unwrap_or_default()
            .iter()
            .rev()
            .filter(|loan| !self.ended_loans.contains(loan))
            .map(|&loan| ExitStep::EndLoan(loan))
            .collect()
    }

    /// End the argument and receiver loans opened since `depth` on an exit
    /// that still owes its defers. A loan a pending defer can name, or that
    /// a scope's own loan reads through, moves to that scope, whose drain
    /// ends it after the defer has run and after the dependent loan.
    pub(super) fn end_loans_before_drain(&mut self, depth: usize) -> Result<(), SirLoweringError> {
        self.hold_outliving_loans(depth);
        self.end_loans_since(depth)
    }

    pub(super) fn hold_outliving_loans(&mut self, depth: usize) {
        // The outermost scope with a defer that can name each value, or
        // whose own loans read through it.
        let mut named = BTreeMap::<ValueId, usize>::new();
        for action in &self.defers {
            for binding in action.visible.iter() {
                let Some(BindingTarget::Value(mut value)) = self.bindings.get(binding).copied()
                else {
                    continue;
                };
                loop {
                    let scope = named.entry(value).or_insert(action.floor);
                    *scope = (*scope).min(action.floor);
                    let Some(crate::PlaceBase::Value(parent)) = self.borrow_parents.get(&value)
                    else {
                        break;
                    };
                    value = *parent;
                }
            }
        }
        // A scope's loan of an element can read through a match's payload
        // loan; the payload loan then lasts as long as that scope's loans.
        for (position, &loan) in self.scope_loans.iter().enumerate() {
            let Some(scope) = self
                .scope_loan_floors
                .partition_point(|&floor| floor <= position)
                .checked_sub(1)
            else {
                continue;
            };
            let mut value = loan;
            while let Some(crate::PlaceBase::Value(parent)) = self.borrow_parents.get(&value) {
                value = *parent;
                let held = named.entry(value).or_insert(scope);
                *held = (*held).min(scope);
            }
        }
        // A loan may read through any opened before it, so those last as long.
        let mut held = Vec::new();
        let mut scope = None;
        for index in (depth..self.argument_receiver_loans.len()).rev() {
            let loan = self.argument_receiver_loans[index];
            scope = scope.into_iter().chain(named.get(&loan).copied()).min();
            if let Some(scope) = scope {
                self.argument_receiver_loans.remove(index);
                held.push((loan, scope));
            }
        }
        // Each goes ahead of its scope's own loans, which end first; the
        // latest opened is inserted first, so it ends before the earlier ones.
        for (loan, scope) in held {
            let start = self.scope_loan_floors[scope];
            self.scope_loans.insert(start, loan);
            for floor in &mut self.scope_loan_floors[scope + 1..] {
                *floor += 1;
            }
        }
    }

    /// Destroy every live owner not in `baseline`, newest first.
    pub(super) fn plan_destroys(&self, baseline: &BTreeMap<ValueId, ResolvedTy>) -> Vec<ExitStep> {
        self.owned_live
            .keys()
            .rev()
            .filter(|value| !baseline.contains_key(value))
            .map(|&value| ExitStep::Destroy(value))
            .collect()
    }

    /// Leave the block that the scope at `floor` continues: join the block's
    /// tasks and end the loans its matches hold, since the drain of `floor`
    /// runs the block's defers.
    pub(super) fn begin_group_release(&mut self, floor: usize) -> Result<(), SirLoweringError> {
        let group = self.release_groups[floor];
        self.finish_task_scopes(group.start)?;
        self.end_loans_before_drain(group.loan_depth)
    }

    /// Drain the scopes at or above `floor`, innermost group first: run each
    /// scope's defers and end the loans taken inside it (a loan is a dependent
    /// of what it borrows), then end the group's bindings in reverse
    /// declaration order. Draining part of a group runs every defer of it.
    ///
    /// A fault drain (`hoist`) ends an immutable binding that every path has
    /// moved out, and that no pending defer can name, before any defer runs:
    /// it holds nothing, so ending it releases nothing. The fault sites of a
    /// body then reach its defers with the same seats and the same rungs
    /// below, and share one copy of each deferred body.
    pub(super) fn plan_scope_drain(&self, floor: usize, hoist: bool) -> DrainPlan {
        let mut steps = Vec::new();
        let mut step_sites = Vec::new();
        let mut hoisted = Vec::new();
        let mut ran_defer = false;
        let mut ran = Vec::new();
        if hoist {
            let named: BTreeSet<BindingId> = self
                .defers
                .iter()
                .flat_map(|action| action.visible.iter().copied())
                .collect();
            for index in (floor..self.scopes.len()).rev() {
                for binding in self.scopes[index].iter().rev() {
                    if let Some(place) = self.moved_out_binding(*binding, &named) {
                        hoisted.push(place);
                    }
                }
            }
        }
        let hoisted_set: BTreeSet<PlaceId> = hoisted.iter().copied().collect();
        let mut defers = self.defers.len();
        let mut loans = self.scope_loans.len();
        let mut seats = None;
        let mut end = self.scopes.len();
        while end > floor {
            let start = self.release_groups[end - 1].start;
            for index in (start..end).rev() {
                let scope_site = self.scope_exit_sites.get(index).copied().flatten();
                while defers > 0 && self.defers[defers - 1].floor == index {
                    defers -= 1;
                    let seats = seats.get_or_insert_with(|| {
                        std::rc::Rc::new(self.seats_after_ends(&hoisted_set))
                    });
                    steps.push(self.defer_step(&self.defers[defers], seats, &ran));
                    step_sites.push(scope_site);
                    ran.push(self.defers[defers].id);
                    ran_defer = true;
                }
                // The enclosing block may still read through its own loans.
                if index < floor && index == start {
                    break;
                }
                let loan_floor = self.scope_loan_floors[index].min(loans);
                for &loan in self.scope_loans[loan_floor..loans]
                    .iter()
                    .rev()
                    .filter(|loan| !self.ended_loans.contains(loan))
                {
                    steps.push(ExitStep::EndLoan(loan));
                    step_sites.push(scope_site);
                }
                loans = loan_floor;
            }
            for index in (start.max(floor)..end).rev() {
                let scope_site = self.scope_exit_sites.get(index).copied().flatten();
                for binding in self.scopes[index].iter().rev() {
                    let declaration = self.binding_declarations[binding];
                    if let BindingTarget::Place(place) = self.source_bindings[declaration].target {
                        let decl = &self.places[place.0 as usize];
                        if self.is_handed_back_receiver(*binding) {
                            steps.push(ExitStep::HandBackReceiver(place));
                            step_sites.push(scope_site);
                        } else if decl.origin == PlaceOrigin::Local && !hoisted_set.contains(&place)
                        {
                            steps.push(ExitStep::EndLifetime(place));
                            step_sites.push(scope_site);
                        }
                    }
                }
            }
            end = start;
        }
        DrainPlan {
            steps,
            step_sites,
            hoisted: hoisted.into_iter().map(ExitStep::EndLifetime).collect(),
            ran_defer,
        }
    }

    /// The local of an immutable `binding` that every path here has moved
    /// out, unless a pending defer can name it (`named`).
    fn moved_out_binding(
        &self,
        binding: BindingId,
        named: &BTreeSet<BindingId>,
    ) -> Option<PlaceId> {
        let declaration = &self.source_bindings[self.binding_declarations[&binding]];
        let BindingTarget::Place(place) = declaration.target else {
            return None;
        };
        (!declaration.mutable
            && self.places[place.0 as usize].origin == PlaceOrigin::Local
            && !self.is_handed_back_receiver(binding)
            && self.seats.empty.contains(&place)
            && !self.seats.unsettled.contains_key(&place)
            && !named.contains(&binding))
        .then_some(place)
    }

    /// The seat state once the `ended` locals have ended, as following their
    /// `EndLifetime` operations leaves it: nothing within them is tracked.
    fn seats_after_ends(&self, ended: &BTreeSet<PlaceId>) -> super::deferred::SeatState {
        let kept = |place: &PlaceId| {
            self.tracked_root(*place)
                .is_none_or(|root| !ended.contains(&root))
        };
        let mut seats = self.seats.clone();
        if !ended.is_empty() {
            seats.maybe_empty.retain(kept);
            seats.empty.retain(kept);
            seats.unsettled.retain(|place, _| kept(place));
        }
        seats
    }

    fn defer_step(
        &self,
        action: &super::deferred::PendingDefer,
        seats: &std::rc::Rc<super::deferred::SeatState>,
        after: &[DeferId],
    ) -> ExitStep {
        ExitStep::Defer {
            id: action.id,
            view: action
                .visible
                .iter()
                .filter_map(|binding| self.bindings.get(binding).map(|target| (*binding, *target)))
                .collect(),
            seats: std::rc::Rc::clone(seats),
            after: after.to_vec(),
        }
    }

    /// Emit one step into the current block, leaving the builder at its
    /// continuation with the lexical state the step consumed removed. On a
    /// fault path a finished defer dispatches its outcome at once: the
    /// deferred body may itself have faulted, and the remaining steps run
    /// under whichever fault is now active.
    pub(super) fn emit_exit_step(
        &mut self,
        step: &ExitStep,
        fault: bool,
        exit_site: Option<hew_hir::SiteId>,
    ) -> Result<(), SirLoweringError> {
        match step {
            ExitStep::JoinScope { scope, mode } => {
                let frame = self.task_scopes.pop().expect("active task scope");
                debug_assert_eq!(frame.scope, *scope);
                let provenance = exit_site
                    .or(frame.exit_site)
                    .map_or(Provenance::Synthesized, Provenance::Site);
                let next = self.new_block(Vec::new());
                self.set_terminator_with_provenance(
                    SemTerminator::Suspend {
                        kind: crate::SuspendKind::Join {
                            scope: *scope,
                            mode: *mode,
                        },
                        inputs: Vec::new(),
                        result: crate::CallResult::Unit,
                        resumes: vec![edge(next)],
                        cancel: edge(next),
                        unwind: edge(next),
                    },
                    provenance.clone(),
                )?;
                self.current = next;
                self.emit_place_operation(SemOpKind::TaskScopeClose { scope: *scope }, provenance)
            }
            ExitStep::EndLoan(loan) => {
                self.emit_place_operation(
                    SemOpKind::EndBorrow {
                        borrow: crate::Operand { value: *loan },
                    },
                    Provenance::Synthesized,
                )?;
                // A later take of the loan's owner on this path, such as a
                // `var self` receiver handed back, must not end it again.
                self.ended_loans.insert(*loan);
                Ok(())
            }
            ExitStep::Destroy(value) => {
                let provenance = exit_site
                    .or(self.current_site)
                    .or_else(|| self.value_provenance_site(*value))
                    .map_or(Provenance::Synthesized, Provenance::Site);
                self.emit_place_operation(
                    SemOpKind::DestroyValue {
                        value: crate::Operand { value: *value },
                    },
                    provenance,
                )?;
                self.owned_live.remove(value);
                Ok(())
            }
            ExitStep::Defer { id, .. } => {
                let index = self
                    .defers
                    .iter()
                    .rposition(|action| action.id == *id)
                    .expect("pending defer");
                let action = self.defers.remove(index);
                self.emit_deferred_body(&action, fault || self.failure_exit)?;
                if fault {
                    let next = self.new_block(Vec::new());
                    self.set_terminator(SemTerminator::CleanupDispatch {
                        normal: edge(next),
                        fault: edge(next),
                    })?;
                    self.current = next;
                }
                Ok(())
            }
            ExitStep::EndLifetime(place) => {
                self.deferred_initialized.remove(place);
                let site =
                    exit_site.or_else(|| self.place_scope_sites.get(place).copied().flatten());
                let provenance = site.map_or(Provenance::Synthesized, Provenance::Site);
                self.emit_place_operation(SemOpKind::EndLifetime { place: *place }, provenance)
            }
            ExitStep::HandBackReceiver(place) => self.take_receiver_for_caller(*place),
        }
    }

    /// Add to `keep` every live owner that a lexical loan still names, so a
    /// release that runs before the loan's scope ends leaves its parent.
    /// A closure's environment holds the captures, which its defers can name.
    pub(super) fn retain_loaned_owners(
        &self,
        keep: &mut BTreeMap<ValueId, ResolvedTy>,
    ) -> Result<(), SirLoweringError> {
        let environment = self.places.iter().find_map(|place| match place.origin {
            PlaceOrigin::Capture { environment, .. } => Some(environment),
            _ => None,
        });
        if let Some(environment) = environment {
            if let Some(ty) = self.owned_live.get(&environment) {
                keep.insert(environment, ty.clone());
            }
        }
        for loan in &self.scope_loans {
            if self.live_loans.contains(loan) {
                if let crate::OwnerRoot::Value(owner) = self.value_borrow_root(*loan)? {
                    if let Some(ty) = self.owned_live.get(&owner) {
                        keep.insert(owner, ty.clone());
                    }
                }
            }
        }
        Ok(())
    }

    /// Release an exit's temporaries, then drain its scopes down to `floor`.
    /// An owner that a binding's loan still names is released after the
    /// drain has ended that loan; the scopes are left first, so a failing
    /// release does not end their bindings again.
    pub(super) fn drain_exit_at(
        &mut self,
        floor: usize,
        preserved: &BTreeMap<ValueId, ResolvedTy>,
        exit_override: Option<hew_hir::SiteId>,
    ) -> Result<(), SirLoweringError> {
        let mut retained = preserved.clone();
        self.retain_loaned_owners(&mut retained)?;
        self.destroy_live_since_at(&retained, exit_override)?;
        self.end_scopes_at(floor, exit_override)?;
        if retained.len() > preserved.len() {
            while self.scopes.len() > floor {
                self.leave_scope();
            }
            self.destroy_live_since_at(preserved, exit_override)?;
        }
        Ok(())
    }

    /// Emit an exit's scope drain inline, without changing the declaration
    /// context used to generate another successor. A failed drain escalates
    /// through the enclosing cleanup boundary instead of resuming the exit.
    pub(super) fn end_scopes(&mut self, floor: usize) -> Result<(), SirLoweringError> {
        self.end_scopes_at(floor, None)
    }

    pub(super) fn end_scopes_at(
        &mut self,
        floor: usize,
        exit_override: Option<hew_hir::SiteId>,
    ) -> Result<(), SirLoweringError> {
        let plan = self.plan_scope_drain(floor, false);
        let entry = if self.cleanup_may_fail {
            super::Drain::FaultPending
        } else {
            super::Drain::Clean
        };
        let previous_drain = std::mem::replace(&mut self.drain, entry);
        for (step, &scope_site) in plan.steps.iter().zip(&plan.step_sites) {
            if let ExitStep::EndLifetime(place) = step {
                self.note_place_release_may_fault(*place);
                if self.cleanup_may_fail {
                    self.drain = super::Drain::FaultPending;
                }
            }
            self.emit_exit_step(step, false, exit_override.or(scope_site))?;
        }
        let loan_floor = self
            .scope_loan_floors
            .get(floor)
            .copied()
            .unwrap_or(self.scope_loans.len())
            .min(self.scope_loans.len());
        self.scope_loans.truncate(loan_floor);
        self.drain = previous_drain;
        if plan.ran_defer || self.cleanup_may_fail {
            self.cleanup_may_fail = false;
            let normal = self.new_block(Vec::new());
            let fault = self.new_block(Vec::new());
            self.set_terminator(SemTerminator::CleanupDispatch {
                normal: edge(normal),
                fault: edge(fault),
            })?;
            let saved = self.control_state();
            self.current = fault;
            while self.scopes.len() > floor {
                self.leave_scope();
            }
            self.finish_fault_exit()?;
            self.restore_control_state(&saved);
            self.current = normal;
            self.settle_clean_seats();
        }
        Ok(())
    }

    /// The releases a fault exit owes after its `var self` handback (if any)
    /// has been taken: temporaries, the scope drain and, leaving the body,
    /// the deferred state seats this path initialized (D447).
    pub(super) fn plan_fault_drain(
        &self,
        floor: usize,
        preserved: &BTreeMap<ValueId, ResolvedTy>,
        leaves_body: bool,
    ) -> Result<Vec<ExitStep>, SirLoweringError> {
        // A checked copy can fail while a lexical loan still names a
        // temporary collection snapshot. Keep that parent until its scope's
        // defers and dependent loans have finished.
        let mut retained = preserved.clone();
        self.retain_loaned_owners(&mut retained)?;
        let mut steps = self.plan_destroys(&retained);
        let drain = self.plan_scope_drain(floor, true);
        steps.extend(drain.hoisted);
        steps.extend(drain.steps);
        steps.extend(
            retained
                .keys()
                .rev()
                .filter(|owner| !preserved.contains_key(owner))
                .map(|&owner| ExitStep::Destroy(owner)),
        );
        if leaves_body {
            // Spawn-supplied fields stay with the spawn, which destroys them
            // when init reports failure.
            steps.extend(
                self.deferred_initialized
                    .iter()
                    .rev()
                    .map(|&place| ExitStep::EndLifetime(place)),
            );
        }
        Ok(steps)
    }

    /// Emit `steps` as rungs of the body's cleanup ladder ending at `end`,
    /// reusing every rung whose step and remaining cleanup were already
    /// emitted, and return the first rung with the seat state the ladder
    /// reaches `end` with. New rungs are emitted top-down from the current
    /// lexical state, which each step advances; once a rung exists, so does
    /// everything below it.
    pub(super) fn enter_cleanup_ladder(
        &mut self,
        steps: &[ExitStep],
        end: ExitEnd,
    ) -> Result<(crate::BlockId, super::deferred::SeatState), SirLoweringError> {
        let site = self.current_site.take();
        let mut seats = self.seat_state();
        let bottom = match end {
            ExitEnd::Finish(block) => block,
            ExitEnd::Unwind => self.unwind_block()?,
        };
        let mut rungs = vec![(bottom, false); steps.len() + 1];
        for (index, step) in steps.iter().enumerate().rev() {
            let key = (rungs[index + 1].0, step.clone());
            rungs[index] = if let Some(&block) = self.cleanup_ladder.rungs.get(&key) {
                (block, false)
            } else {
                let block = self.new_block(Vec::new());
                self.cleanup_ladder.rungs.insert(key, block);
                (block, true)
            };
        }
        for (index, step) in steps.iter().enumerate() {
            let (block, fresh) = rungs[index];
            if !fresh {
                break;
            }
            self.current = block;
            self.emit_exit_step(step, true, None)?;
            if matches!(step, ExitStep::Defer { .. }) {
                self.cleanup_ladder
                    .defer_exits
                    .insert(block, self.seat_state());
            }
            self.set_terminator(SemTerminator::Goto(edge(rungs[index + 1].0)))?;
        }
        if let Some(index) = steps
            .iter()
            .rposition(|step| matches!(step, ExitStep::Defer { .. }))
        {
            seats.clone_from(&self.cleanup_ladder.defer_exits[&rungs[index].0]);
        }
        self.current_site = site;
        Ok((rungs[0].0, seats))
    }

    /// The body's one `resume_unwind`, the bottom of every ladder that
    /// leaves the body.
    fn unwind_block(&mut self) -> Result<crate::BlockId, SirLoweringError> {
        if let Some(block) = self.cleanup_ladder.unwind {
            return Ok(block);
        }
        let block = self.new_block(Vec::new());
        self.current = block;
        self.set_terminator(SemTerminator::ResumeUnwind { handback: None })?;
        self.cleanup_ladder.unwind = Some(block);
        Ok(block)
    }
}

fn edge(target: crate::BlockId) -> Edge {
    Edge {
        target,
        args: Vec::new(),
    }
}
