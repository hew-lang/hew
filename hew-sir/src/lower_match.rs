//! One driver for every source `match`.
//!
//! Three roles vary with the scrutinee's shape, and nothing else does:
//!
//! * **probe** - how a candidate's predicate is tested: a scalar compare, a
//!   compiled regex, a variant tag, or an aggregate field projection. Every
//!   test reads the scrutinee without consuming it, so a candidate that fails
//!   leaves it whole for the next one.
//! * **bind** - how the arm's names are introduced from what the probe read.
//!   A candidate name only refers to the probed value: it owns nothing until
//!   no test can still fail.
//! * **select** - what the winning arm takes out of the scrutinee: an
//!   aggregate is destructured exactly once, nested payloads are transferred,
//!   and the candidate names acquire their owners.
//!
//! Candidate order, guard cleanup, control-state restore and merge, the
//! fallthrough and the match exits are the same code for every shape.

use rustc_hash::FxHashSet as HashSet;
use std::collections::{BTreeMap, BTreeSet};

use crate::{SirLoweringError, SirOwnershipError};

use super::{
    is_concrete_aggregate_type, is_concrete_variant_type, is_initial_value_type,
    is_unconstructable_variant, lower_initial_value_transfer, Builder, ControlState, MatchExit,
    OwnedBindingUse,
};
use crate::ownership::{AggregateFieldRecipe, OwnKind};
use crate::{
    AggregateShapeRef, BindingTarget, BlockArg, Operand, PlaceId, Provenance, SemOp, SemOpKind,
    SemTerminator, SemVariantShape, ValueDef, ValueId, VariantShapeId,
};
use hew_hir::{
    BindingId, HirExpr, HirExprKind, HirLiteral, HirLiteralTest, HirMatchArm, HirMatchArmBinding,
    HirMatchArmPredicate, HirPayloadPredicate, HirPayloadVariantPredicate, ResolvedRef,
};
use hew_types::ResolvedTy;

/// The scrutinee's shape, resolved from its checked type. The shape is a fact
/// of the type, not of the arms: an arm that does not fit it is malformed HIR
/// and is refused here, before anything is emitted.
enum MatchShape {
    /// A scrutinee a candidate reads whole: an integer, boolean, character or
    /// string compared with a literal or a compiled regex, or any other value
    /// that every arm only binds or ignores.
    Whole,
    /// A record or tuple scrutinee. A candidate projects its fields in place
    /// and the selected arm destructures it exactly once.
    Aggregate {
        shape: AggregateShapeRef,
        recipes: Vec<AggregateFieldRecipe>,
        /// A tuple of scalars is copied whole: there is nothing to release and
        /// nothing to take apart.
        initial_value: bool,
        /// The scrutinee's own ordered field places, when the body owns the
        /// aggregate in place and no arm names it whole. A candidate then
        /// borrows the fields it probes and the selected arm takes only the
        /// fields it binds, leaving the rest initialized for the code after
        /// the match. `None` means the match reads the whole value instead.
        places: Option<Vec<PlaceId>>,
    },
    /// An enum scrutinee. One switch on the tag gives each branch its payloads
    /// and the arms that can still match there, in source order.
    Variant {
        shape: VariantShapeId,
        descriptor: SemVariantShape,
        /// Arm indices that can still match each variant, in source order.
        candidates: Vec<Vec<usize>>,
    },
}

impl MatchShape {
    /// How the match reads its scrutinee.
    ///
    /// A shape whose selected arm takes the scrutinee apart needs an owner, so
    /// a loan is refused there as it is anywhere else a value is consumed. The
    /// rest only read what they probe, so a loan may be matched on directly.
    fn read(&self) -> OwnedBindingUse {
        match self {
            Self::Aggregate {
                initial_value: false,
                ..
            } => OwnedBindingUse::Copy,
            _ => OwnedBindingUse::Probe,
        }
    }

    /// The scrutinee's ordered field places when the match reads them in
    /// place rather than reading the whole value.
    fn field_places(&self) -> Option<&[PlaceId]> {
        match self {
            Self::Aggregate {
                places: Some(places),
                ..
            } => Some(places),
            _ => None,
        }
    }
}

/// What the candidate loop needs that does not change between arms.
struct MatchPlan {
    shape: MatchShape,
    /// The whole scrutinee value, absent when the match reads its fields in
    /// place instead of taking the aggregate out of its storage.
    scrutinee: Option<ValueId>,
    /// Scalar fields, and copyable ones when an arm has a guard, are read once
    /// before a guard can change the source. The rest stay in their places
    /// until an arm selects them.
    field_snapshots: Vec<Option<BlockArg>>,
    scrutinee_ty: ResolvedTy,
    /// The scrutinee is a loan of a value the match did not take: its payloads
    /// name that region rather than owning it.
    borrowed: bool,
    /// The scrutinee is an aggregate held by another owner, such as a closure
    /// environment, and no arm takes a field: each arm copies what it binds.
    lent: bool,
    /// The loans a borrowed scrutinee place holds for the match. Each arm path
    /// ends them: one that takes the place ends them before it takes it.
    place_loans: Vec<ValueId>,
    /// The place a borrowed scrutinee names, which an arm that binds a
    /// payload by value takes once selected.
    place: Option<PlaceId>,
    provenance: Provenance,
    site: hew_hir::SiteId,
    result_ty: ResolvedTy,
    outer_bindings: HashSet<BindingId>,
    outer_loans: usize,
    outer_live: BTreeMap<ValueId, ResolvedTy>,
}

fn observed_fields(arm: &HirMatchArm) -> BTreeSet<usize> {
    arm.bindings
        .iter()
        .map(|binding| binding.field_idx as usize)
        .chain(
            arm.payload_predicates
                .iter()
                .map(|predicate| predicate.field_idx as usize),
        )
        .chain(
            arm.payload_variant_predicates
                .iter()
                .map(|predicate| predicate.field_idx as usize),
        )
        .collect()
}

/// Whether a nested enum pattern binds a name at any depth.
fn predicate_binds(predicate: &HirPayloadVariantPredicate) -> bool {
    !predicate.bindings.is_empty() || predicate.nested.iter().any(predicate_binds)
}

/// Whether every arm is `_`, so the match never looks at its scrutinee.
fn ignores_scrutinee(arms: &[HirMatchArm]) -> bool {
    arms.iter()
        .all(|arm| matches!(arm.predicate, HirMatchArmPredicate::Wildcard))
}

impl MatchPlan {
    /// The whole scrutinee value. Every shape that asks for it is one the
    /// match read whole; asking for it in place is malformed lowering.
    fn scrutinee(&self) -> Result<ValueId, SirLoweringError> {
        self.scrutinee.ok_or_else(|| {
            SirLoweringError::from("match shape has no whole scrutinee value".to_string())
        })
    }
}

/// One ordered run of candidates sharing an entry state: the whole match for a
/// scalar or aggregate scrutinee, one switch branch for a variant one.
struct CandidateGroup {
    entry: ControlState,
    /// A switch branch's payloads arrive as block arguments, so its live set is
    /// not the state the match entered with.
    owned_live: BTreeMap<ValueId, ResolvedTy>,
    arms: Vec<usize>,
    /// The payloads a switch branch handed out; empty for the other shapes,
    /// which project their fields per candidate.
    fields: Vec<Option<BlockArg>>,
    variant: Option<u32>,
}

impl Builder<'_, '_> {
    pub(super) fn lower_match(
        &mut self,
        whole: &HirExpr,
        scrutinee_expr: &HirExpr,
        source_arms: &[HirMatchArm],
    ) -> Result<ValueId, SirLoweringError> {
        self.lower_match_control(whole, scrutinee_expr, source_arms)?
            .ok_or_else(|| {
                SirLoweringError::from("divergent match cannot produce an SSA value".to_string())
            })
    }

    /// Borrow the place an enum scrutinee names. A place this body does not
    /// own, such as a field of a borrowed receiver, is read through the loans
    /// that reach it and has no place an arm could take.
    fn borrow_scrutinee_place(
        &mut self,
        scrutinee_expr: &HirExpr,
        scrutinee_ty: &ResolvedTy,
        place_loans: &mut Vec<ValueId>,
    ) -> Result<(ValueId, Option<PlaceId>), SirLoweringError> {
        let outer = self.current_span.replace(scrutinee_expr.span.clone());
        let place = self.expression_projection(scrutinee_expr)?;
        let value = if let Some(place) = place {
            let value = self.emit_typed(
                Provenance::Site(scrutinee_expr.site),
                scrutinee_ty,
                SemOpKind::LoadBorrow { place },
            )?;
            place_loans.push(value);
            value
        } else {
            let mut read = scrutinee_expr.clone();
            read.intent = hew_hir::IntentKind::Read;
            self.lower_borrowed_read(&read, place_loans)?.value
        };
        self.current_span = outer;
        Ok((value, place))
    }

    /// Read each scalar an arm observes before any arm runs. A guard may change
    /// the source, so a match with one also copies the owning fields that have
    /// a copy; without one, only the selected arm copies what it binds.
    fn snapshot_match_fields(
        &mut self,
        scrutinee_expr: &HirExpr,
        shape: &MatchShape,
        source_arms: &[HirMatchArm],
    ) -> Result<Vec<Option<BlockArg>>, SirLoweringError> {
        let mut field_snapshots = Vec::new();
        if let MatchShape::Aggregate {
            places: Some(places),
            recipes,
            ..
        } = shape
        {
            let observed: BTreeSet<_> = source_arms.iter().flat_map(observed_fields).collect();
            let guarded = source_arms.iter().any(|arm| arm.guard.is_some());
            for (index, (place, recipe)) in places.iter().zip(recipes).enumerate() {
                let snapshot = if observed.contains(&index)
                    && recipe.clone != hew_types::CloneKind::None
                    && (guarded || recipe.own != OwnKind::Owned)
                {
                    let value = self.read_pattern_part(scrutinee_expr.site, *place, recipe)?;
                    Some(BlockArg {
                        value,
                        ty: recipe.ty.clone(),
                        own: recipe.own,
                    })
                } else {
                    None
                };
                field_snapshots.push(snapshot);
            }
        }
        Ok(field_snapshots)
    }

    /// Generic code borrows the enum it matches because its type arguments may
    /// have no copy. An instantiation that can copy reads the whole value, as
    /// concrete code does, so the last read moves the payload an arm keeps.
    /// Which read is the last one is known once the body is lowered, and a
    /// body that needs the value again is lowered once more with a loan.
    fn read_generic_scrutinee(
        &mut self,
        scrutinee: &HirExpr,
        read: OwnedBindingUse,
    ) -> Result<ValueId, SirLoweringError> {
        let mut whole = scrutinee.clone();
        whole.intent = hew_hir::IntentKind::Read;
        let first = self.ops;
        let value = lower_initial_value_transfer(self, &whole, "match scrutinee", read)?;
        self.service
            .whole_matches
            .push((scrutinee.site, first..self.ops));
        Ok(value)
    }

    /// Read an enum with a copy out of the field that holds it. The match takes
    /// the field's value when nothing reads the field again.
    fn read_field_scrutinee(
        &mut self,
        scrutinee: &HirExpr,
        shape: &MatchShape,
    ) -> Result<Option<ValueId>, SirLoweringError> {
        let names_field = matches!(
            scrutinee.kind,
            HirExprKind::FieldAccess { .. } | HirExprKind::TupleIndex { .. }
        );
        let ty = self.ty(&scrutinee.ty);
        if !names_field
            || !matches!(shape, MatchShape::Variant { .. })
            || is_initial_value_type(&ty)
            || self.has_no_copy(&ty)
        {
            return Ok(None);
        }
        let Some(place) = self.expression_projection(scrutinee)? else {
            return Ok(None);
        };
        self.emit_typed(
            Provenance::Pattern(scrutinee.site),
            &ty,
            SemOpKind::LoadCopy { place },
        )
        .map(Some)
    }

    /// Whether a match that is not its scrutinee's last read can test the enum
    /// where it is and copy only the payloads the selected arm binds. A copy no
    /// program can observe stays whole, a guard may change the variable while
    /// its arm still reads it, and a binding arm names the whole value.
    fn may_loan_scrutinee(
        &mut self,
        scrutinee: &HirExpr,
        shape: &MatchShape,
        arms: &[HirMatchArm],
    ) -> bool {
        let ty = self.ty(&scrutinee.ty);
        let named = matches!(
            scrutinee.kind,
            HirExprKind::BindingRef {
                resolved: ResolvedRef::Binding(_),
                ..
            } | HirExprKind::FieldAccess { .. }
                | HirExprKind::TupleIndex { .. }
        );
        named
            && matches!(shape, MatchShape::Variant { .. })
            && !is_initial_value_type(&ty)
            && !self.has_no_copy(&ty)
            && !self.copies_silently(&ty)
            && !arms.iter().any(|arm| {
                arm.guard.is_some() || matches!(arm.predicate, HirMatchArmPredicate::Binding { .. })
            })
    }

    /// Read an enum whole when that read moves it, and through a loan when the
    /// match is not its last read or another owner keeps it. Which it is, is
    /// known once the body is lowered; see [`Self::read_generic_scrutinee`].
    fn read_loanable_scrutinee(
        &mut self,
        scrutinee: &HirExpr,
        shape: &MatchShape,
        ty: &ResolvedTy,
        kept: bool,
        place_loans: &mut Vec<ValueId>,
    ) -> Result<(ValueId, Option<PlaceId>), SirLoweringError> {
        let loaned = self
            .service
            .loaned_matches
            .contains(&(self.callable.id, scrutinee.site));
        if kept || loaned {
            return self.borrow_scrutinee_place(scrutinee, ty, place_loans);
        }
        let first = self.ops;
        let value = if let Some(value) = self.read_field_scrutinee(scrutinee, shape)? {
            value
        } else {
            lower_initial_value_transfer(self, scrutinee, "match scrutinee", shape.read())?
        };
        self.service
            .whole_matches
            .push((scrutinee.site, first..self.ops));
        Ok((value, None))
    }

    /// Whether the scrutinee is a field another owner keeps: of a borrowed
    /// `self`, a closure's captures, an actor's state or a resource.
    fn reads_kept_field(&mut self, scrutinee: &HirExpr) -> Result<bool, SirLoweringError> {
        let field = self
            .resolve_binding_place(scrutinee)?
            .is_some_and(|place| !place.projections.is_empty());
        Ok(field && self.expression_projection(scrutinee)?.is_none())
    }

    /// A predicate-only match over a borrowed aggregate never transfers a
    /// payload, so it keeps the caller's owner intact while testing its fields.
    fn only_tests_borrowed_aggregate(
        &self,
        scrutinee: &HirExpr,
        shape: &MatchShape,
        source_arms: &[HirMatchArm],
    ) -> Result<bool, SirLoweringError> {
        let only_tests = matches!(shape, MatchShape::Aggregate { .. })
            && source_arms.iter().all(|arm| {
                arm.bindings.is_empty()
                    && arm.payload_variant_predicates.is_empty()
                    && !matches!(arm.predicate, HirMatchArmPredicate::Binding { .. })
            });
        if !only_tests {
            return Ok(false);
        }
        let HirExprKind::BindingRef {
            resolved: ResolvedRef::Binding(binding),
            ..
        } = &scrutinee.kind
        else {
            return Ok(false);
        };
        Ok(matches!(
            self.binding_target(*binding)?,
            BindingTarget::Value(value)
                if self.value_own_kind(value) == Some(OwnKind::Guaranteed)
        ))
    }

    pub(super) fn lower_match_control(
        &mut self,
        whole: &HirExpr,
        scrutinee_expr: &HirExpr,
        source_arms: &[HirMatchArm],
    ) -> Result<Option<ValueId>, SirLoweringError> {
        let scrutinee_ty = self.ty(&scrutinee_expr.ty);
        let shape = self.resolve_match_shape(scrutinee_expr, &scrutinee_ty, source_arms)?;
        let borrowed_predicate_only =
            self.only_tests_borrowed_aggregate(scrutinee_expr, &shape, source_arms)?;

        let mut lent =
            self.match_lends_aggregate(scrutinee_expr, &shape, &scrutinee_ty, source_arms)?;
        // A scrutinee that is itself a borrowed read holds a loan on the
        // collection it read. The match is what reads that loan, so it is the
        // match that ends it - not the enclosing scope, which would keep the
        // collection borrowed for the rest of the body.
        let scrutinee_loan_floor = self.scope_loans.len();
        // An enum the checker borrows is read through a loan of its place;
        // each arm path ends the loan, so an arm may take the place.
        let mut place_loans = Vec::new();
        let borrows_place = scrutinee_expr.intent == hew_hir::IntentKind::Borrow
            && matches!(shape, MatchShape::Variant { .. });
        let (scrutinee, place) = if borrows_place
            && source_arms.iter().any(|arm| arm.takes_scrutinee)
            && !self.has_no_copy(&scrutinee_ty)
            && !self
                .service
                .loaned_matches
                .contains(&(self.callable.id, scrutinee_expr.site))
        {
            (
                Some(self.read_generic_scrutinee(scrutinee_expr, shape.read())?),
                None,
            )
        } else if borrows_place {
            let (value, place) =
                self.borrow_scrutinee_place(scrutinee_expr, &scrutinee_ty, &mut place_loans)?;
            (Some(value), place)
        } else if shape.field_places().is_some()
            || (ignores_scrutinee(source_arms)
                && !matches!(shape, MatchShape::Variant { .. })
                && self.resolve_binding_place(scrutinee_expr)?.is_some())
        {
            // No arm reads the value, so the place that names it keeps it.
            (None, None)
        } else if lent {
            let outer = self.current_span.replace(scrutinee_expr.span.clone());
            let value = self
                .lower_borrowed_read(scrutinee_expr, &mut place_loans)?
                .value;
            self.current_span = outer;
            (Some(value), None)
        } else if self.may_loan_scrutinee(scrutinee_expr, &shape, source_arms) {
            lent = self.reads_kept_field(scrutinee_expr)?;
            let (value, place) = self.read_loanable_scrutinee(
                scrutinee_expr,
                &shape,
                &scrutinee_ty,
                lent,
                &mut place_loans,
            )?;
            (Some(value), place)
        } else if let Some(value) = self.read_field_scrutinee(scrutinee_expr, &shape)? {
            (Some(value), None)
        } else {
            let read = if borrowed_predicate_only {
                OwnedBindingUse::Probe
            } else {
                shape.read()
            };
            let value =
                lower_initial_value_transfer(self, scrutinee_expr, "match scrutinee", read)?;
            (Some(value), None)
        };
        let mut outer_live = self.owned_live.clone();
        if let Some(scrutinee) = scrutinee {
            outer_live.remove(&scrutinee);
        }
        let field_snapshots = self.snapshot_match_fields(scrutinee_expr, &shape, source_arms)?;
        let plan = MatchPlan {
            borrowed: scrutinee
                .is_some_and(|value| self.value_own_kind(value) == Some(OwnKind::Guaranteed)),
            lent,
            shape,
            scrutinee,
            place_loans,
            place,
            field_snapshots,
            scrutinee_ty,
            provenance: Provenance::Site(scrutinee_expr.site),
            site: scrutinee_expr.site,
            result_ty: self.ty(&whole.ty),
            outer_bindings: self.bindings.keys().copied().collect(),
            outer_loans: self.argument_receiver_loans.len(),
            outer_live,
        };

        let groups = self.open_match_groups(&plan, source_arms)?;
        // The scrutinee is read once before any candidate; every candidate
        // after it is a conditional path, where a loan may not end.
        self.branch_depth += 1;
        let mut exits = Vec::new();
        for group in groups {
            self.lower_candidate_group(&plan, source_arms, group, &mut exits)?;
        }
        self.branch_depth -= 1;

        let result = self.merge_match_exits(exits, &plan.result_ty)?;
        if self.scope_loans.len() > scrutinee_loan_floor {
            let loans = self.scope_loans.split_off(scrutinee_loan_floor);
            self.end_call_loans(&loans)?;
        }
        Ok(result)
    }

    /// Open the ordered candidate runs. Only a variant scrutinee has more than
    /// one: its tag switch gives each branch the payloads and the arms that can
    /// still match there.
    fn open_match_groups(
        &mut self,
        plan: &MatchPlan,
        source_arms: &[HirMatchArm],
    ) -> Result<Vec<CandidateGroup>, SirLoweringError> {
        let MatchShape::Variant {
            shape,
            descriptor,
            candidates,
        } = &plan.shape
        else {
            return Ok(vec![CandidateGroup {
                entry: self.control_state(),
                owned_live: self.owned_live.clone(),
                arms: (0..source_arms.len()).collect(),
                fields: Vec::new(),
                variant: None,
            }]);
        };
        let inherited = self.control_state();
        let branches = self.emit_variant_switch(*shape, descriptor, plan.scrutinee()?)?;
        branches
            .into_iter()
            .map(|branch| {
                let variant = usize::try_from(branch.variant)
                    .map_err(|_| SirLoweringError::from("variant tag exceeds usize".to_string()))?;
                let mut entry = inherited.clone();
                entry.block = branch.block;
                Ok(CandidateGroup {
                    entry,
                    owned_live: branch.owned_live,
                    arms: candidates[variant].clone(),
                    fields: branch.fields.into_iter().map(Some).collect(),
                    variant: Some(branch.variant),
                })
            })
            .collect()
    }

    /// Run one ordered group of candidates. Each candidate probes, binds,
    /// runs its guard and takes the scrutinee apart only once nothing can
    /// still reject it; a rejected candidate restores the group's entry
    /// ownership and hands the scrutinee to the next one.
    #[expect(
        clippy::too_many_lines,
        reason = "one candidate group keeps probing, selection and cleanup in order"
    )]
    fn lower_candidate_group(
        &mut self,
        plan: &MatchPlan,
        source_arms: &[HirMatchArm],
        group: CandidateGroup,
        exits: &mut Vec<MatchExit>,
    ) -> Result<(), SirLoweringError> {
        self.restore_control_state(&group.entry);
        self.owned_live = group.owned_live;
        self.argument_receiver_loans
            .extend(plan.place_loans.iter().copied());
        // A borrowed switch projects its payloads on the branch edge. Every
        // candidate may read them, and a guard or probe may exit the function
        // before an arm is selected.
        if plan.borrowed && group.variant.is_some() {
            self.argument_receiver_loans.extend(
                group
                    .fields
                    .iter()
                    .flatten()
                    .filter(|field| field.own == OwnKind::Guaranteed)
                    .map(|field| field.value),
            );
        }
        let branch_loans = self.argument_receiver_loans.len();
        let unknown = matches!((&plan.shape, group.variant),
            (MatchShape::Variant { descriptor, .. }, Some(tag))
                if descriptor.variants[tag as usize].kind == crate::SemVariantKind::UnknownWire);
        // A variant with an uninhabited payload has no values, so its branch is
        // unreachable and the source needs no arm for it.
        if group.arms.is_empty() && !unknown {
            return self.set_terminator(SemTerminator::Unreachable);
        }

        let mut root_live = self.owned_live.clone();
        let mut fields = group.fields;
        let mut fallthrough = true;
        for arm_index in group.arms {
            let arm = &source_arms[arm_index];
            let mut failures = Vec::new();
            // A whole-scrutinee binding on a switch branch rebuilds the value
            // the switch took apart, so a failed guard takes it apart again and
            // the later candidates read the payloads it gives back.
            let mut rebuilt = None;
            self.probe_match_candidate(
                plan,
                arm,
                group.variant,
                &mut fields,
                &mut rebuilt,
                &mut failures,
            )?;

            let mut guard_diverged = false;
            if let Some(guard) = &arm.guard {
                self.probe_match_pattern_bindings(&arm.pattern_bindings)?;
                // A guard runs with the candidate's names bound. What it
                // allocates and what it borrows belong to the guard, not to the
                // arm, and are released before the candidate can be rejected.
                let guard_live = self.owned_live.clone();
                let guard_loans = self.argument_receiver_loans.len();
                let guard_bindings = self.bindings.keys().copied().collect();
                let owners = if arm.takes_scrutinee {
                    self.arm_binding_values(&plan.outer_bindings)
                        .into_iter()
                        .map(|(binding, _)| binding)
                        .collect()
                } else {
                    HashSet::default()
                };
                let outer_owners = std::mem::replace(&mut self.guard_owners, owners);
                let condition = if let hew_hir::HirExprKind::Block(block) = &guard.kind {
                    self.lower_scoped_block(block, OwnedBindingUse::Copy)
                        .map(|operand| operand.map(|operand| operand.value))
                } else {
                    self.lower_read_operand(guard, "match guard")
                        .map(|operand| Some(operand.value))
                };
                self.guard_owners = outer_owners;
                let condition = condition?;
                if let Some(condition) = condition {
                    self.cleanup_match_candidate(&guard_live, guard_loans, &guard_bindings)?;
                    failures.push(self.branch_candidate_test(condition)?);
                } else {
                    // A guard that leaves the function has no false edge and
                    // its arm body is unreachable. Pattern failures recorded
                    // above still continue to later candidates.
                    guard_diverged = true;
                }
            }

            if !guard_diverged {
                self.end_loans_since(branch_loans)?;
                let taken = self.take_scrutinee_place(
                    plan,
                    arm,
                    group.variant,
                    source_arms.iter().any(|arm| arm.takes_scrutinee),
                )?;
                let selected = taken.as_ref().unwrap_or(&fields);
                self.select_match_candidate(plan, arm, selected)?;
                // Saved rejection states retain the probe declarations. The
                // selected path introduces their owned replacements once.
                let projected = arm
                    .pattern_bindings
                    .iter()
                    .filter_map(|statement| match &statement.kind {
                        hew_hir::HirStmtKind::Destructure { fields, .. } => Some(fields),
                        _ => None,
                    })
                    .flatten()
                    .filter_map(|field| field.binding.as_ref().map(|binding| binding.id))
                    .collect::<HashSet<_>>();
                self.bindings
                    .retain(|binding, _| !projected.contains(binding));
                self.binding_declarations
                    .retain(|binding, _| !projected.contains(binding));
                for scope in &mut self.scopes {
                    scope.retain(|binding| !projected.contains(binding));
                }
                // A pattern nested in a payload reads its parts through the same
                // loan when one of them has no copy to take.
                let lends = taken.is_none() && (plan.place.is_some() || plan.lent);
                let reads_parts = (lends || (plan.borrowed && taken.is_none()))
                    && self.pattern_names_owner(&arm.pattern_bindings)?;
                if reads_parts {
                    self.probe_match_pattern_bindings(&arm.pattern_bindings)?;
                }
                // An arm that leaves the place where it is copies what it
                // bound out of the loan, so its body runs with the place free
                // and may write it.
                if lends && self.copy_loaned_bindings(plan, &plan.outer_bindings)? {
                    self.end_loans_since(plan.outer_loans)?;
                }
                self.acquire_selected_match_bindings(&plan.outer_bindings)?;
                let owned_parts = if reads_parts {
                    &[]
                } else {
                    arm.pattern_bindings.as_slice()
                };
                for (index, statement) in owned_parts.iter().enumerate() {
                    let hew_hir::HirStmtKind::Destructure { value, fields } = &statement.kind
                    else {
                        return Err("match pattern binding is not an aggregate destructure".into());
                    };
                    self.lower_destructure(value, fields, &owned_parts[index + 1..])?;
                }
                let result = self.lower_selected_body(&arm.body, &plan.result_ty)?;
                if self.is_open() {
                    for value in plan.outer_live.keys() {
                        if !self.owned_live.contains_key(value) {
                            return Err(format!(
                                "match arm {arm_index} consumes an outer non-binding owner"
                            )
                            .into());
                        }
                    }
                    // The selected result survives candidate cleanup, but must
                    // still be released if closing another owner fails.
                    let mut protected_live = plan.outer_live.clone();
                    if let Some(result) = &result {
                        if let Some(ty) = self.owned_live.get(&result.value) {
                            protected_live.insert(result.value, ty.clone());
                        }
                    }
                    let arm_exit_site = match &arm.body.kind {
                        hew_hir::HirExprKind::Block(block) => {
                            block.exit.as_ref().map(|(site, _)| *site)
                        }
                        _ => Some(arm.body.site),
                    };
                    self.cleanup_match_candidate_at(
                        &protected_live,
                        plan.outer_loans,
                        &plan.outer_bindings,
                        arm_exit_site,
                    )?;
                    if let Some(result) = &result {
                        self.owned_live.remove(&result.value);
                    }
                    exits.push(MatchExit {
                        state: self.control_state(),
                        result,
                    });
                }
            }

            if failures.is_empty() {
                fallthrough = false;
                break;
            }
            let mut cleaned = Vec::with_capacity(failures.len());
            for failure in failures {
                self.restore_control_state(&failure);
                // A guard is the only test a whole-scrutinee binding arm can
                // fail, so the rebuilt value is taken apart exactly once.
                if let Some(value) = rebuilt.take() {
                    fields = self.rebuilt_scrutinee_fields(plan, group.variant, value)?;
                    root_live = self.owned_live.clone();
                }
                self.cleanup_match_candidate(&root_live, branch_loans, &plan.outer_bindings)?;
                cleaned.push(self.control_state());
            }
            self.merge_control_states(cleaned)?;
        }

        if fallthrough
            && self.is_open()
            && (unknown
                || source_arms
                    .iter()
                    .any(|arm| self.tests_open_wire(&arm.payload_variant_predicates)))
        {
            let literal = self.service.intern_string("unhandled unknown wire variant");
            let value = self.emit_typed(
                Provenance::Synthesized,
                &ResolvedTy::String,
                SemOpKind::ConstStr(literal),
            )?;
            return self.finish_panic(Operand { value }, None, &[]);
        }
        if fallthrough && self.is_open() {
            self.set_terminator(SemTerminator::Unreachable)?;
        }
        Ok(())
    }

    // A known-only nested pattern can miss a hidden case without reaching
    // the outer switch's unknown branch.
    fn tests_open_wire(&self, predicates: &[HirPayloadVariantPredicate]) -> bool {
        predicates.iter().any(|predicate| {
            self.service
                .variant_shapes_by_type
                .get(&self.ty(&predicate.payload_ty))
                .and_then(|shape| {
                    self.service.variant_shapes[shape.0 as usize]
                        .variants
                        .last()
                })
                .is_some_and(|variant| variant.kind == crate::SemVariantKind::UnknownWire)
                || self.tests_open_wire(&predicate.nested)
        })
    }

    /// Probe one candidate's predicate and introduce its names.
    ///
    /// Each failing test appends the control state its rejection lands in. The
    /// payload tests read the candidate's projected fields the same way for a
    /// record, a tuple and a variant payload, so only producing those fields
    /// and naming the whole scrutinee vary by shape.
    fn probe_match_candidate(
        &mut self,
        plan: &MatchPlan,
        arm: &HirMatchArm,
        variant: Option<u32>,
        fields: &mut Vec<Option<BlockArg>>,
        rebuilt: &mut Option<ValueId>,
        failures: &mut Vec<ControlState>,
    ) -> Result<(), SirLoweringError> {
        match &plan.shape {
            MatchShape::Whole => match &arm.predicate {
                HirMatchArmPredicate::Literal { lit, .. } => {
                    let condition = self.scalar_match_literal_test(plan, lit)?;
                    failures.push(self.branch_candidate_test(condition)?);
                }
                HirMatchArmPredicate::Range {
                    start,
                    end,
                    inclusive,
                    ..
                } => {
                    let ty = plan.scrutinee_ty.clone();
                    let value = plan.scrutinee()?;
                    for condition in self.range_conditions(value, &ty, start, end, *inclusive)? {
                        failures.push(self.branch_candidate_test(condition)?);
                    }
                }
                HirMatchArmPredicate::Regex {
                    literal_id,
                    group_indices,
                    pattern,
                } => {
                    let slot = self
                        .service
                        .module
                        .regex_slot(*literal_id, pattern)
                        .ok_or_else(|| {
                            SirLoweringError::from("missing regex pattern slot".to_owned())
                        })?;
                    self.probe_regex_arm(plan, arm, slot, group_indices, fields, failures)?;
                }
                _ => {}
            },
            MatchShape::Aggregate {
                shape,
                recipes,
                initial_value,
                places,
            } => {
                *fields = if let Some(places) = places {
                    let places = places.clone();
                    let recipes = recipes.clone();
                    self.probe_aggregate_field_places(plan, arm, &places, &recipes)?
                } else {
                    self.probe_aggregate_fields(plan.scrutinee()?, *shape, recipes, *initial_value)?
                };
            }
            // The switch already handed this branch its payloads.
            MatchShape::Variant { .. } => {}
        }

        self.bind_match_fields(&arm.bindings, fields, &arm.span)?;
        if let HirMatchArmPredicate::Binding {
            binding_id, name, ..
        } = &arm.predicate
        {
            let value = self.whole_scrutinee_value(plan, variant, fields, rebuilt)?;
            self.bind_selected_value(
                *binding_id,
                name,
                value,
                arm.span.clone(),
                crate::BindingOrigin::Authored,
            )?;
        }
        for predicate in &arm.payload_predicates {
            for condition in self.lower_payload_literal_test(fields, predicate)? {
                failures.push(self.branch_candidate_test(condition)?);
            }
        }
        for predicate in &arm.payload_variant_predicates {
            failures.extend(self.lower_nested_predicate(fields, predicate, &arm.span)?);
        }
        Ok(())
    }

    /// The value a whole-scrutinee binding names. A scalar or aggregate
    /// scrutinee is still whole; a borrowed variant scrutinee still has its
    /// value, and an owned one is rebuilt from the payloads its switch handed
    /// out so a failed guard can take it apart again.
    fn whole_scrutinee_value(
        &mut self,
        plan: &MatchPlan,
        variant: Option<u32>,
        fields: &[Option<BlockArg>],
        rebuilt: &mut Option<ValueId>,
    ) -> Result<ValueId, SirLoweringError> {
        let MatchShape::Variant { shape, .. } = &plan.shape else {
            return plan.scrutinee();
        };
        if plan.borrowed {
            return plan.scrutinee();
        }
        let variant = variant.ok_or(SirLoweringError::from(
            "variant candidate has no switch branch",
        ))?;
        let value =
            self.emit_variant_make(
                *shape,
                variant,
                &plan.scrutinee_ty,
                &fields.iter().cloned().collect::<Option<Vec<_>>>().ok_or(
                    SirLoweringError::from("variant reconstruction has missing fields"),
                )?,
            )?;
        *rebuilt = Some(value);
        Ok(value)
    }

    /// Take a rejected whole-scrutinee binding's rebuilt value apart again.
    fn rebuilt_scrutinee_fields(
        &mut self,
        plan: &MatchPlan,
        variant: Option<u32>,
        value: ValueId,
    ) -> Result<Vec<Option<BlockArg>>, SirLoweringError> {
        let MatchShape::Variant {
            shape, descriptor, ..
        } = &plan.shape
        else {
            return Err("only a variant candidate rebuilds its scrutinee"
                .to_string()
                .into());
        };
        let variant = variant.ok_or(SirLoweringError::from(
            "variant candidate has no switch branch",
        ))?;
        self.emit_variant_destructure(*shape, variant, descriptor, value)
            .map(|fields| fields.into_iter().map(Some).collect())
    }

    /// Take what the winning arm needs out of the scrutinee, once no test can
    /// still reject it. Everything the candidate probed is a loan until here.
    fn select_match_candidate(
        &mut self,
        plan: &MatchPlan,
        arm: &HirMatchArm,
        fields: &[Option<BlockArg>],
    ) -> Result<(), SirLoweringError> {
        match &plan.shape {
            MatchShape::Whole => Ok(()),
            MatchShape::Aggregate {
                shape,
                recipes,
                initial_value,
                places,
            } => {
                // No arm looked into the value, so it is released whole, a
                // resource through its `close`.
                if matches!(arm.predicate, HirMatchArmPredicate::Wildcard) {
                    return Ok(());
                }
                if plan.lent {
                    let recipes = recipes.clone();
                    let fields =
                        self.probe_aggregate_fields(plan.scrutinee()?, *shape, &recipes, false)?;
                    self.redeclare_arm_bindings(arm, &fields)?;
                    return self.transfer_selected_payloads(
                        &fields,
                        &arm.payload_variant_predicates,
                        arm.body.site,
                    );
                }
                if plan.borrowed
                    && arm.bindings.is_empty()
                    && arm.payload_variant_predicates.is_empty()
                {
                    return Ok(());
                }
                // A tuple of scalars was copied whole, and a whole-scrutinee
                // binding names the aggregate itself: neither is taken apart.
                if *initial_value || matches!(arm.predicate, HirMatchArmPredicate::Binding { .. }) {
                    return Ok(());
                }
                if let Some(places) = places {
                    let places = places.clone();
                    let recipes = recipes.clone();
                    return self.select_aggregate_field_places(plan, arm, &places, &recipes);
                }
                let transferred = self.emit_destructure_value(
                    plan.scrutinee()?,
                    &plan.scrutinee_ty,
                    *shape,
                    plan.provenance.clone(),
                )?;
                for binding in &arm.bindings {
                    let field = usize::try_from(binding.field_idx)
                        .ok()
                        .and_then(|index| transferred.get(index))
                        .ok_or_else(|| {
                            SirLoweringError::from({
                                format!(
                                    "match binding `{}` selects missing field {}",
                                    binding.name, binding.field_idx
                                )
                            })
                        })?;
                    self.redeclare_binding(binding.binding, BindingTarget::Value(field.id))?;
                }
                // The nested enums are now owned by the arm: take each apart
                // once so its own bindings own their payloads and the rest join
                // the candidate's cleanup set.
                let owned = transferred
                    .into_iter()
                    .map(|field| {
                        Some(BlockArg {
                            value: field.id,
                            ty: field.ty,
                            own: field.own,
                        })
                    })
                    .collect::<Vec<_>>();
                self.transfer_selected_payloads(
                    &owned,
                    &arm.payload_variant_predicates,
                    arm.body.site,
                )
            }
            MatchShape::Variant { .. } => self.transfer_selected_payloads(
                fields,
                &arm.payload_variant_predicates,
                arm.body.site,
            ),
        }
    }

    /// Take exactly the fields the arm binds out of the scrutinee's own
    /// places. A field the arm does not name is left where it is, so the code
    /// after the match still reads it.
    fn select_aggregate_field_places(
        &mut self,
        plan: &MatchPlan,
        arm: &HirMatchArm,
        places: &[PlaceId],
        recipes: &[AggregateFieldRecipe],
    ) -> Result<(), SirLoweringError> {
        let mut selected: BTreeSet<usize> = arm
            .bindings
            .iter()
            .map(|binding| binding.field_idx as usize)
            .collect();
        // A nested enum is read whole when the arm binds a payload with no
        // copy, when no program can observe a copy of the whole, or when the
        // read moves it. Any other stays in its field, and the arm copies just
        // the payloads it binds. Which read moves is known once the body is
        // lowered, so a body whose read copies is lowered again.
        let mut whole = BTreeSet::new();
        let loaned = self
            .service
            .loaned_matches
            .contains(&(self.callable.id, arm.body.site));
        let mut tested = BTreeSet::new();
        for predicate in &arm.payload_variant_predicates {
            let index = predicate.field_idx as usize;
            let silent = recipes
                .get(index)
                .is_some_and(|recipe| self.copies_silently(&recipe.ty));
            if self.predicate_binds_owner(predicate) || (predicate_binds(predicate) && silent) {
                selected.insert(index);
            } else if predicate_binds(predicate) && !loaned {
                whole.insert(index);
                selected.insert(index);
            } else {
                tested.insert(index);
            }
        }
        let mut owned: Vec<Option<BlockArg>> = vec![None; recipes.len()];
        let loans = self.argument_receiver_loans.len();
        let tested: Vec<usize> = tested.difference(&selected).copied().collect();
        for index in tested {
            let (Some(place), Some(recipe)) = (places.get(index), recipes.get(index)) else {
                return Err(format!("match arm selects missing aggregate field {index}").into());
            };
            if plan.field_snapshots[index].is_some() {
                selected.insert(index);
                continue;
            }
            let value = self.emit_typed(
                plan.provenance.clone(),
                &recipe.ty,
                SemOpKind::LoadBorrow { place: *place },
            )?;
            self.argument_receiver_loans.push(value);
            owned[index] = Some(BlockArg {
                value,
                ty: recipe.ty.clone(),
                own: OwnKind::Guaranteed,
            });
        }
        for index in selected {
            let (Some(place), Some(recipe)) = (places.get(index), recipes.get(index)) else {
                return Err(format!("match arm selects missing aggregate field {index}").into());
            };
            // Nothing can reject the arm any more, so it takes the snapshot.
            let value = if let Some(snapshot) = &plan.field_snapshots[index] {
                snapshot.value
            } else {
                let first = self.ops;
                let value = self.read_pattern_part(plan.site, *place, recipe)?;
                if whole.contains(&index) {
                    self.service
                        .whole_matches
                        .push((arm.body.site, first..self.ops));
                }
                value
            };
            owned[index] = Some(BlockArg {
                value,
                ty: recipe.ty.clone(),
                own: recipe.own,
            });
        }
        for binding in &arm.bindings {
            let field = usize::try_from(binding.field_idx)
                .ok()
                .and_then(|index| owned.get(index))
                .and_then(Option::as_ref)
                .ok_or_else(|| {
                    SirLoweringError::from({
                        format!(
                            "match binding `{}` selects missing field {}",
                            binding.name, binding.field_idx
                        )
                    })
                })?;
            self.redeclare_binding(binding.binding, BindingTarget::Value(field.value))?;
        }
        self.transfer_selected_payloads(&owned, &arm.payload_variant_predicates, arm.body.site)?;
        // The body runs with the fields free, so it may write them.
        if self.copy_loaned_bindings(plan, &plan.outer_bindings)? {
            self.end_loans_since(loans)?;
        }
        Ok(())
    }

    /// Whether copying a whole `ty` value, instead of the parts a pattern
    /// binds, makes no difference a program can see.
    fn copies_silently(&self, ty: &ResolvedTy) -> bool {
        let facts = self.service.checked_facts.rows();
        let shapes = (
            self.service.aggregate_shapes.as_slice(),
            self.service.variant_shapes.as_slice(),
        );
        !self.has_no_copy(ty) && crate::optimize::copies_silently(facts, shapes, ty)
    }

    /// Take a borrowed scrutinee's place for the selected arm when the arm
    /// binds a payload by value and, in this instantiation, a bound value has
    /// no copy. The match's loans of the place end first; the taken value is
    /// taken apart for the arm's variant, and the arm's names rebind to the
    /// owned payloads it gives. Returns those payloads, or `None` when the
    /// arm leaves the place where it is.
    ///
    /// When another arm takes a linear scrutinee's place, an arm whose
    /// variant holds no linear payload takes it as well: the match is the
    /// value's last use, and that variant leaves nothing to consume.
    fn take_scrutinee_place(
        &mut self,
        plan: &MatchPlan,
        arm: &HirMatchArm,
        variant: Option<u32>,
        match_takes: bool,
    ) -> Result<Option<Vec<Option<BlockArg>>>, SirLoweringError> {
        let binds_owner = arm.takes_scrutinee && self.arm_binds_owner(&plan.outer_bindings);
        let settles = match_takes && self.variant_settles_linear(plan, arm, variant);
        if !binds_owner && !settles {
            return Ok(None);
        }
        if let Some(place) = plan
            .place
            .or_else(|| plan.scrutinee.and_then(|value| self.lending_place(value)))
        {
            self.note_payload_take(plan, arm, place);
        }
        let Some(place) = plan.place else {
            return Err(SirLoweringError::Ownership {
                kind: SirOwnershipError::ConsumeBorrowed,
                message: "this match arm binds a payload by value, but its scrutinee is \
                          borrowed through a place this body cannot take from"
                    .into(),
                span: Some(arm.span.clone()),
                detail: None,
            });
        };
        let MatchShape::Variant {
            shape, descriptor, ..
        } = &plan.shape
        else {
            return Err("only an enum scrutinee is borrowed for its arms".into());
        };
        self.end_loans_since(plan.outer_loans)?;
        let value = self.emit_typed(
            plan.provenance.clone(),
            &plan.scrutinee_ty,
            SemOpKind::LoadTake { place },
        )?;
        if let HirMatchArmPredicate::Binding { binding_id, .. } = &arm.predicate {
            self.redeclare_binding(*binding_id, BindingTarget::Value(value))?;
            return Ok(Some(Vec::new()));
        }
        let variant = variant.ok_or(SirLoweringError::from(
            "variant candidate has no switch branch",
        ))?;
        let fields: Vec<Option<BlockArg>> = self
            .emit_variant_destructure(*shape, variant, descriptor, value)?
            .into_iter()
            .map(Some)
            .collect();
        self.redeclare_arm_bindings(arm, &fields)?;
        Ok(Some(fields))
    }

    /// Name the payload an arm takes out of actor state at `place`, which the
    /// source could read in place instead.
    fn note_payload_take(&mut self, plan: &MatchPlan, arm: &HirMatchArm, place: PlaceId) {
        let taken = self
            .arm_binding_values(&plan.outer_bindings)
            .into_iter()
            .find_map(|(binding, value)| {
                let ty = self.value_ty(value).filter(|ty| self.has_no_copy(ty))?;
                let declared = &self.source_bindings[*self.binding_declarations.get(&binding)?];
                // An aggregate payload has a name the source did not write.
                let name = (declared.origin == crate::BindingOrigin::Authored)
                    .then(|| declared.name.clone());
                let span = arm
                    .bindings
                    .iter()
                    .find(|bound| bound.binding == binding)
                    .map_or_else(|| declared.span.clone(), |bound| bound.span.clone());
                Some((name, ty, span))
            });
        if let Some((name, ty, span)) = taken {
            self.note_state_take(place, name, &ty, &span);
        }
    }

    /// The place a borrowed value reads.
    fn lending_place(&self, mut value: ValueId) -> Option<PlaceId> {
        loop {
            match self.borrow_parents.get(&value)? {
                crate::PlaceBase::Value(parent) => value = *parent,
                crate::PlaceBase::Place(place) => return Some(*place),
            }
        }
    }

    /// Rebind the arm's own names to the fields it selected.
    fn redeclare_arm_bindings(
        &mut self,
        arm: &HirMatchArm,
        fields: &[Option<BlockArg>],
    ) -> Result<(), SirLoweringError> {
        for binding in &arm.bindings {
            let field = usize::try_from(binding.field_idx)
                .ok()
                .and_then(|index| fields.get(index))
                .and_then(Option::as_ref)
                .ok_or_else(|| {
                    SirLoweringError::from(format!(
                        "match binding `{}` selects missing field {}",
                        binding.name, binding.field_idx
                    ))
                })?;
            self.redeclare_binding(binding.binding, BindingTarget::Value(field.value))?;
        }
        Ok(())
    }

    /// Whether a match reads an aggregate where another owner keeps it: the
    /// scrutinee has no copy, this body does not hold its fields as places of
    /// its own, and no arm takes one that has no copy.
    fn match_lends_aggregate(
        &mut self,
        scrutinee: &HirExpr,
        shape: &MatchShape,
        ty: &ResolvedTy,
        arms: &[HirMatchArm],
    ) -> Result<bool, SirLoweringError> {
        let MatchShape::Aggregate {
            shape,
            places: None,
            initial_value: false,
            ..
        } = shape
        else {
            return Ok(false);
        };
        for arm in arms {
            if self.arm_takes_field(arm)? {
                return Ok(false);
            }
        }
        self.aggregate_kept_elsewhere(scrutinee, *shape, ty)
    }

    /// Whether the arm names a value with no copy. A nested pattern's carrier
    /// is not a name; the fields it leads to are.
    fn arm_takes_field(&mut self, arm: &HirMatchArm) -> Result<bool, SirLoweringError> {
        if matches!(arm.predicate, HirMatchArmPredicate::Binding { .. }) {
            return Ok(true);
        }
        let mut names: Vec<_> = arm.bindings.iter().collect();
        let mut nested: Vec<_> = arm.payload_variant_predicates.iter().collect();
        while let Some(predicate) = nested.pop() {
            names.extend(&predicate.bindings);
            nested.extend(&predicate.nested);
        }
        for name in names {
            if self.name_takes_field(name.binding, &name.ty, &arm.pattern_bindings)? {
                return Ok(true);
            }
        }
        Ok(false)
    }

    /// Whether this arm's variant of a linear scrutinee, held in a place
    /// this body owns, carries no linear payload.
    fn variant_settles_linear(
        &self,
        plan: &MatchPlan,
        arm: &HirMatchArm,
        variant: Option<u32>,
    ) -> bool {
        let rows = self.service.checked_facts.rows();
        let linear = |ty: &hew_types::ResolvedTy| {
            rows.get(&hew_types::TypeInstanceKey(ty.clone()))
                .is_some_and(|row| row.class == hew_types::ValueClass::Linear)
        };
        let MatchShape::Variant { descriptor, .. } = &plan.shape else {
            return false;
        };
        plan.place.is_some()
            && matches!(
                arm.predicate,
                HirMatchArmPredicate::EnumVariant { .. } | HirMatchArmPredicate::Wildcard
            )
            && linear(&plan.scrutinee_ty)
            && variant
                .and_then(|variant| usize::try_from(variant).ok())
                .and_then(|index| descriptor.variants.get(index))
                .is_some_and(|declared| !declared.fields.iter().any(|field| linear(&field.ty)))
    }

    /// Whether a nested enum pattern binds, at any depth, a payload with no
    /// copy in this instantiation.
    fn predicate_binds_owner(&self, predicate: &HirPayloadVariantPredicate) -> bool {
        predicate.bindings.iter().any(|binding| {
            self.service
                .checked_facts
                .rows()
                .get(&hew_types::TypeInstanceKey(self.ty(&binding.ty)))
                .is_some_and(|row| row.clone == hew_types::CloneKind::None)
        }) || predicate
            .nested
            .iter()
            .any(|nested| self.predicate_binds_owner(nested))
    }

    /// The names the candidate bound and their values, in declaration order.
    fn arm_binding_values(&self, outer_bindings: &HashSet<BindingId>) -> Vec<(BindingId, ValueId)> {
        let mut values: Vec<_> = self
            .bindings
            .iter()
            .filter(|(binding, _)| !outer_bindings.contains(binding))
            .filter_map(|(binding, target)| match target {
                BindingTarget::Value(value) => Some((*binding, *value)),
                BindingTarget::Place(_) => None,
            })
            .collect();
        values.sort_unstable_by_key(|(binding, _)| self.binding_declarations.get(binding).copied());
        values
    }

    /// Whether `ty` has no copy in this instantiation.
    pub(super) fn has_no_copy(&self, ty: &ResolvedTy) -> bool {
        self.service
            .checked_facts
            .rows()
            .get(&hew_types::TypeInstanceKey(ty.clone()))
            .is_some_and(|row| row.clone == hew_types::CloneKind::None)
    }

    /// Whether the candidate bound a value with no copy in this
    /// instantiation, which only an owner of the scrutinee can hand out.
    fn arm_binds_owner(&self, outer_bindings: &HashSet<BindingId>) -> bool {
        self.arm_binding_values(outer_bindings)
            .into_iter()
            .filter_map(|(_, value)| self.value_ty(value))
            .any(|ty| self.has_no_copy(&ty))
    }

    /// Give each name the selected arm bound through the scrutinee's loan a
    /// copy of its own. Returns whether no name still reads through the loan;
    /// a value with no copy stays a loan, read where the place keeps it.
    fn copy_loaned_bindings(
        &mut self,
        plan: &MatchPlan,
        outer_bindings: &HashSet<BindingId>,
    ) -> Result<bool, SirLoweringError> {
        let mut free = true;
        for (binding, value) in self.arm_binding_values(outer_bindings) {
            if self.value_own_kind(value) != Some(OwnKind::Guaranteed) {
                continue;
            }
            let ty = self
                .value_ty(value)
                .ok_or_else(|| SirLoweringError::from("match binding has no type"))?;
            if self.has_no_copy(&ty) {
                free = false;
                continue;
            }
            let copy = self.emit_typed(
                plan.provenance.clone(),
                &ty,
                SemOpKind::CopyValue {
                    source: Operand { value },
                },
            )?;
            self.redeclare_binding(binding, BindingTarget::Value(copy))?;
        }
        Ok(free)
    }

    /// Resolve the scrutinee's shape and check every arm against it.
    fn resolve_match_shape(
        &mut self,
        scrutinee_expr: &HirExpr,
        scrutinee_ty: &ResolvedTy,
        arms: &[HirMatchArm],
    ) -> Result<MatchShape, SirLoweringError> {
        if scrutinee_ty.is_integer()
            || scrutinee_ty.is_float()
            || matches!(
                scrutinee_ty,
                ResolvedTy::Bool
                    | ResolvedTy::Char
                    | ResolvedTy::String
                    | ResolvedTy::Duration
                    | ResolvedTy::Instant
                    | ResolvedTy::Unit
            )
        {
            self.check_whole_arms(scrutinee_ty, arms)?;
            return Ok(MatchShape::Whole);
        }
        if is_concrete_variant_type(
            self.service.module,
            &self.service.checked_facts,
            scrutinee_ty,
        ) {
            return self.resolve_variant_shape(scrutinee_ty, arms);
        }
        // A value with no record, tuple or variant shape, such as a `Vec`,
        // has no part an arm can test: each arm binds it whole or ignores it.
        // An aggregate every arm ignores is not taken apart either.
        if (!is_concrete_aggregate_type(
            self.service.module,
            &self.service.checked_facts,
            scrutinee_ty,
        ) && arms.iter().all(|arm| {
            matches!(
                arm.predicate,
                HirMatchArmPredicate::Wildcard | HirMatchArmPredicate::Binding { .. }
            )
        })) || (!arms.is_empty() && ignores_scrutinee(arms))
        {
            self.check_whole_arms(scrutinee_ty, arms)?;
            return Ok(MatchShape::Whole);
        }
        let shape = self.service.require_aggregate_shape(scrutinee_ty)?;
        let recipes = crate::aggregate_field_recipes(
            shape,
            scrutinee_ty,
            &self.service.aggregate_shapes,
            self.service.checked_facts.rows(),
        )?;
        self.check_aggregate_arms(scrutinee_ty, &recipes, arms)?;
        let initial_value = is_initial_value_type(scrutinee_ty);
        // An arm that names the whole scrutinee needs the aggregate as one
        // value, so that match reads it whole. Every other aggregate match
        // over storage this body owns reads the fields where they live.
        let names_whole_scrutinee = arms
            .iter()
            .any(|arm| matches!(arm.predicate, HirMatchArmPredicate::Binding { .. }));
        let places = if initial_value || names_whole_scrutinee {
            None
        } else {
            self.aggregate_field_places(scrutinee_expr, shape, &recipes)?
        };
        Ok(MatchShape::Aggregate {
            shape,
            recipes,
            initial_value,
            places,
        })
    }

    /// A binding arm names the whole scrutinee, so it names the scrutinee's
    /// exact type and takes nothing out of it.
    fn check_whole_scrutinee_binding(
        &mut self,
        arm: &HirMatchArm,
        binding_ty: &ResolvedTy,
        scrutinee_ty: &ResolvedTy,
    ) -> Result<(), SirLoweringError> {
        if self.ty(binding_ty) != *scrutinee_ty {
            return Err(format!(
                "whole-scrutinee binding has `{}`, its scrutinee is `{}`",
                self.ty(binding_ty).user_facing(),
                scrutinee_ty.user_facing()
            )
            .into());
        }
        if !arm.bindings.is_empty()
            || !arm.payload_predicates.is_empty()
            || !arm.payload_variant_predicates.is_empty()
        {
            return Err(
                "whole-scrutinee binding arm carries impossible payload metadata"
                    .to_string()
                    .into(),
            );
        }
        Ok(())
    }

    fn check_whole_arms(
        &mut self,
        scrutinee_ty: &ResolvedTy,
        arms: &[HirMatchArm],
    ) -> Result<(), SirLoweringError> {
        // Only an uninhabited scrutinee can have no arms, and only the variant
        // shape has one: a scalar always has values to select over.
        if arms.is_empty() {
            return Err("scalar match has no source arms".to_string().into());
        }
        for arm in arms {
            if (!arm.bindings.is_empty()
                && !matches!(arm.predicate, HirMatchArmPredicate::Regex { .. }))
                || !arm.payload_predicates.is_empty()
                || !arm.payload_variant_predicates.is_empty()
            {
                return Err("scalar arm carries aggregate payload metadata"
                    .to_string()
                    .into());
            }
            match &arm.predicate {
                HirMatchArmPredicate::Wildcard => {}
                HirMatchArmPredicate::Literal { ty, .. } | HirMatchArmPredicate::Range { ty, .. } => {
                    if self.ty(ty) != *scrutinee_ty {
                        return Err("scalar match literal type differs from its scrutinee".into());
                    }
                }
                HirMatchArmPredicate::Binding { ty, .. } => {
                    self.check_whole_scrutinee_binding(arm, ty, scrutinee_ty)?;
                }
                HirMatchArmPredicate::Regex { .. } if *scrutinee_ty == ResolvedTy::String => {}
                _ => {
                    return Err(
                        "scalar match requires a matching scalar literal, binding or wildcard predicate"
                            .to_string().into(),)
                }
            }
        }
        Ok(())
    }

    fn check_aggregate_arms(
        &mut self,
        scrutinee_ty: &ResolvedTy,
        recipes: &[AggregateFieldRecipe],
        arms: &[HirMatchArm],
    ) -> Result<(), SirLoweringError> {
        // A record or tuple always has values, so it always has arms.
        if arms.is_empty() {
            return Err("aggregate match has no source arms".to_string().into());
        }
        for arm in arms {
            match &arm.predicate {
                HirMatchArmPredicate::RecordProject { ty } => {
                    if self.ty(ty) != *scrutinee_ty {
                        return Err(format!(
                            "record pattern arm has `{}`, scrutinee has `{}`",
                            self.ty(ty).user_facing(),
                            scrutinee_ty.user_facing()
                        )
                        .into());
                    }
                }
                HirMatchArmPredicate::TupleProject { arity } => {
                    if usize::try_from(*arity).ok() != Some(recipes.len()) {
                        return Err(format!(
                            "tuple pattern arm has arity {arity}, scrutinee `{}` has {}",
                            scrutinee_ty.user_facing(),
                            recipes.len()
                        )
                        .into());
                    }
                }
                HirMatchArmPredicate::Binding { ty, .. } => {
                    self.check_whole_scrutinee_binding(arm, ty, scrutinee_ty)?;
                }
                HirMatchArmPredicate::Wildcard => {
                    if !arm.bindings.is_empty() || !arm.payload_predicates.is_empty() {
                        return Err("wildcard aggregate arm carries impossible field metadata"
                            .to_string()
                            .into());
                    }
                }
                _ => return Err(
                    "aggregate match requires record, tuple, binding or wildcard arm predicates"
                        .to_string()
                        .into(),
                ),
            }
        }
        Ok(())
    }

    fn resolve_variant_shape(
        &mut self,
        scrutinee_ty: &ResolvedTy,
        arms: &[HirMatchArm],
    ) -> Result<MatchShape, SirLoweringError> {
        let shape = self.service.require_variant_shape(scrutinee_ty)?;
        let descriptor = self
            .service
            .variant_shapes
            .get(
                usize::try_from(shape.0)
                    .map_err(|_| SirLoweringError::from("variant shape id exceeds usize"))?,
            )
            .filter(|descriptor| descriptor.id == shape)
            .cloned()
            .ok_or_else(|| {
                SirLoweringError::from(format!(
                    "variant shape {} disappeared during lowering",
                    shape.0
                ))
            })?;
        for arm in arms {
            match &arm.predicate {
                HirMatchArmPredicate::EnumVariant {
                    variant_match,
                    variant_idx,
                } => {
                    let variant = descriptor
                        .variants
                        .get(usize::try_from(*variant_idx).map_err(|_| {
                            SirLoweringError::from("match variant index exceeds usize".to_string())
                        })?)
                        .ok_or_else(|| {
                            SirLoweringError::from({
                                format!(
                                    "match arm tag {variant_idx} is absent from `{}`",
                                    scrutinee_ty.user_facing()
                                )
                            })
                        })?;
                    if variant.name != variant_match.variant_name {
                        return Err(format!(
                            "match tag {variant_idx} names `{}`, exact descriptor names `{}`",
                            variant_match.variant_name, variant.name
                        )
                        .into());
                    }
                }
                HirMatchArmPredicate::Wildcard => {
                    if !arm.bindings.is_empty()
                        || !arm.payload_predicates.is_empty()
                        || !arm.payload_variant_predicates.is_empty()
                    {
                        return Err("wildcard variant arm carries impossible payload metadata"
                            .to_string()
                            .into());
                    }
                }
                HirMatchArmPredicate::Binding { ty, .. } => {
                    self.check_whole_scrutinee_binding(arm, ty, scrutinee_ty)?;
                }
                _ => {
                    return Err(
                        "non-variant match predicates are outside the variant-switch SIR contract"
                            .to_string()
                            .into(),
                    );
                }
            }
        }

        let candidates = (0..descriptor.variants.len())
            .map(|variant| {
                arms.iter()
                    .enumerate()
                    .filter_map(|(index, arm)| match arm.predicate {
                        HirMatchArmPredicate::EnumVariant { variant_idx, .. }
                            if usize::try_from(variant_idx).ok() == Some(variant) =>
                        {
                            Some(index)
                        }
                        HirMatchArmPredicate::Wildcard | HirMatchArmPredicate::Binding { .. } => {
                            Some(index)
                        }
                        _ => None,
                    })
                    .collect::<Vec<_>>()
            })
            .collect::<Vec<_>>();
        for (variant, candidates) in candidates.iter().enumerate() {
            if candidates.is_empty()
                && descriptor.variants[variant].kind != crate::SemVariantKind::UnknownWire
                && !is_unconstructable_variant(self.service.module, &descriptor.variants[variant])
            {
                return Err(format!("match is missing exhaustive variant tag {variant}").into());
            }
        }
        Ok(MatchShape::Variant {
            shape,
            descriptor,
            candidates,
        })
    }

    /// Read every field of a candidate's aggregate without consuming it.
    /// Owning fields are borrowed until the candidate fails or the arm is
    /// selected; the rest are independent copies.
    fn probe_aggregate_fields(
        &mut self,
        scrutinee: ValueId,
        shape: AggregateShapeRef,
        recipes: &[AggregateFieldRecipe],
        initial_value: bool,
    ) -> Result<Vec<Option<BlockArg>>, SirLoweringError> {
        let source = Operand { value: scrutinee };
        let mut fields = Vec::with_capacity(recipes.len());
        for (index, recipe) in recipes.iter().enumerate() {
            let field = u32::try_from(index)
                .map_err(|_| SirLoweringError::from("aggregate field exceeds u32"))?;
            let owning = recipe.own == OwnKind::Owned;
            let kind = if initial_value {
                SemOpKind::TupleGet {
                    tuple: source.clone(),
                    index: field,
                }
            } else if owning {
                SemOpKind::AggregateProjectBorrow {
                    shape,
                    aggregate: source.clone(),
                    field,
                }
            } else {
                SemOpKind::AggregateProjectCopy {
                    shape,
                    aggregate: source.clone(),
                    field,
                }
            };
            let value = self.emit_typed(Provenance::Synthesized, &recipe.ty, kind)?;
            if owning && !initial_value {
                self.argument_receiver_loans.push(value);
            }
            fields.push(Some(BlockArg {
                value,
                ty: recipe.ty.clone(),
                own: if owning && !initial_value {
                    OwnKind::Guaranteed
                } else {
                    OwnKind::None
                },
            }));
        }
        Ok(fields)
    }

    /// Read every field of a candidate's aggregate from the scrutinee's own
    /// places, without consuming any of them. Owning fields are borrowed until
    /// the candidate fails or the arm is selected; the rest are copies.
    fn probe_aggregate_field_places(
        &mut self,
        plan: &MatchPlan,
        arm: &HirMatchArm,
        places: &[PlaceId],
        recipes: &[AggregateFieldRecipe],
    ) -> Result<Vec<Option<BlockArg>>, SirLoweringError> {
        let mut fields = Vec::with_capacity(recipes.len());
        let observed = observed_fields(arm);
        for (index, (place, recipe)) in places.iter().zip(recipes).enumerate() {
            if !observed.contains(&index) {
                fields.push(None);
                continue;
            }
            let owning = recipe.own == OwnKind::Owned;
            let value = if let Some(snapshot) = &plan.field_snapshots[index] {
                if owning {
                    self.emit_typed(
                        Provenance::Synthesized,
                        &recipe.ty,
                        SemOpKind::BeginBorrow {
                            owner: Operand {
                                value: snapshot.value,
                            },
                        },
                    )?
                } else {
                    snapshot.value
                }
            } else {
                self.emit_typed(
                    Provenance::Synthesized,
                    &recipe.ty,
                    SemOpKind::LoadBorrow { place: *place },
                )?
            };
            if owning {
                self.argument_receiver_loans.push(value);
            }
            fields.push(Some(BlockArg {
                value,
                ty: recipe.ty.clone(),
                own: if owning {
                    OwnKind::Guaranteed
                } else {
                    OwnKind::None
                },
            }));
        }
        Ok(fields)
    }

    fn probe_regex_arm(
        &mut self,
        plan: &MatchPlan,
        arm: &HirMatchArm,
        literal_id: u32,
        group_indices: &[u32],
        fields: &mut Vec<Option<BlockArg>>,
        failures: &mut Vec<ControlState>,
    ) -> Result<(), SirLoweringError> {
        use crate::BoundaryDecision::{Borrow, Copy};
        use hew_types::RuntimeCallFamily as F;
        let text = plan.scrutinee()?;
        let integer = |value| SemOpKind::ConstInteger(i128::from(value));
        let literal = self.emit_typed(
            plan.provenance.clone(),
            &ResolvedTy::I64,
            integer(literal_id),
        )?;
        // The candidate group reuses this vector. A previous arm's match
        // object was released on rejection and has no slot in this arm.
        fields.clear();
        let args = [(literal, Copy), (text, Borrow)];
        if arm.bindings.is_empty() {
            let matched = self.regex_call(F::RegexMatch, &args, &ResolvedTy::Bool)?;
            failures.push(self.branch_candidate_test(matched.value)?);
            return Ok(());
        }
        // One search supplies group zero and every named group. The owned
        // offsets and copied strings follow ordinary candidate cleanup on a
        // declined guard, unwind, or successful arm exit.
        let spans_ty =
            ResolvedTy::named_builtin(hew_types::BuiltinType::Vec, vec![ResolvedTy::I64]);
        let spans = self
            .regex_call(F::RegexCaptureSpans, &args, &spans_ty)?
            .value;
        let whole = self.emit_typed(plan.provenance.clone(), &ResolvedTy::I64, integer(0))?;
        let matched = self.regex_call(
            F::RegexGroupPresent,
            &[(spans, Borrow), (whole, Copy)],
            &ResolvedTy::Bool,
        )?;
        failures.push(self.branch_candidate_test(matched.value)?);
        let [binding] = arm.bindings.as_slice() else {
            return Err("regex arm requires one match object".into());
        };
        let object_ty = self.ty(&binding.ty);
        let shape = self.service.require_aggregate_shape(&object_ty)?;
        let AggregateShapeRef::Record(record) = shape else {
            return Err("regex match object requires a record shape".into());
        };
        let members = self.service.aggregate_shapes[record.0 as usize]
            .fields
            .clone();
        if members.len() != group_indices.len() {
            return Err("regex capture indices disagree with match object fields".into());
        }
        let mut operands = Vec::with_capacity(members.len());
        for (member, &group) in members.iter().zip(group_indices) {
            let index =
                self.emit_typed(plan.provenance.clone(), &ResolvedTy::I64, integer(group))?;
            let capture = if member.ty == ResolvedTy::String {
                self.regex_call(
                    F::RegexGroupText,
                    &[(spans, Borrow), (index, Copy), (text, Borrow)],
                    &member.ty,
                )?
            } else {
                self.optional_regex_group(spans, index, text, &member.ty)?
            };
            operands.push(Operand {
                value: capture.value,
            });
        }
        for operand in &operands {
            self.owned_live.remove(&operand.value);
        }
        let value = self.emit_typed(
            plan.provenance.clone(),
            &object_ty,
            SemOpKind::AggregateMake {
                shape,
                fields: operands,
            },
        )?;
        let own = OwnKind::of_ty(&object_ty, self.service.checked_facts.rows())?;
        fields.push(Some(BlockArg {
            value,
            ty: object_ty,
            own,
        }));
        Ok(())
    }

    fn optional_regex_group(
        &mut self,
        spans: ValueId,
        index: ValueId,
        text: ValueId,
        ty: &ResolvedTy,
    ) -> Result<BlockArg, SirLoweringError> {
        use crate::BoundaryDecision::{Borrow, Copy};
        use hew_types::RuntimeCallFamily as F;
        let shape = self.service.require_variant_shape(ty)?;
        let variant = &self.service.variant_shapes[shape.0 as usize];
        let some = variant
            .runtime_tag(crate::RuntimeVariantRole::OptionSome)
            .ok_or(SirLoweringError::from("regex capture lacks Option.Some"))?;
        let none = variant
            .runtime_tag(crate::RuntimeVariantRole::OptionNone)
            .ok_or(SirLoweringError::from("regex capture lacks Option.None"))?;
        let present = self.regex_call(
            F::RegexGroupPresent,
            &[(spans, Borrow), (index, Copy)],
            &ResolvedTy::Bool,
        )?;
        let absent = self.branch_candidate_test(present.value)?;
        let capture = self.regex_call(
            F::RegexGroupText,
            &[(spans, Borrow), (index, Copy), (text, Borrow)],
            &ResolvedTy::String,
        )?;
        let some = self.emit_variant_make(shape, some, ty, &[capture])?;
        self.owned_live.remove(&some);
        let found = MatchExit {
            state: self.control_state(),
            result: Some(Operand { value: some }),
        };
        self.restore_control_state(&absent);
        let none = self.emit_variant_make(shape, none, ty, &[])?;
        self.owned_live.remove(&none);
        let missing = MatchExit {
            state: self.control_state(),
            result: Some(Operand { value: none }),
        };
        let value = self
            .merge_match_exits(vec![found, missing], ty)?
            .ok_or(SirLoweringError::from("regex capture join lost its result"))?;
        Ok(BlockArg {
            value,
            ty: ty.clone(),
            own: OwnKind::Owned,
        })
    }

    fn regex_call(
        &mut self,
        family: hew_types::RuntimeCallFamily,
        args: &[(ValueId, crate::BoundaryDecision)],
        ty: &ResolvedTy,
    ) -> Result<BlockArg, SirLoweringError> {
        self.service.require_type_facts(ty)?;
        let own = OwnKind::of_ty(ty, self.service.checked_facts.rows())?;
        let raw = self.fresh_value();
        let output = BlockArg {
            value: self.fresh_value(),
            ty: ty.clone(),
            own,
        };
        let normal = self.new_block(vec![output.clone()]);
        let failure = match family.semantic_contract() {
            Some(contract) if contract.failures.is_empty() => None,
            Some(contract) if contract.propagates_fault() => Some(self.new_block(Vec::new())),
            _ => return Err("regex call has no supported failure contract".into()),
        };
        let unwind = failure.map_or(crate::CallUnwind::NotApplicable, |target| {
            crate::CallUnwind::Cleanup(crate::Edge {
                target,
                args: Vec::new(),
            })
        });
        let id = crate::OpId(self.ops);
        self.ops += 1;
        self.set_terminator(SemTerminator::RtCall {
            id,
            family,
            args: args
                .iter()
                .map(|&(value, decision)| crate::BoundaryOperand {
                    operand: Operand { value },
                    decision,
                })
                .collect(),
            result: crate::CallResult::Value(ValueDef {
                id: raw,
                ty: ty.clone(),
                own,
            }),
            normal: crate::Edge {
                target: normal,
                args: vec![Operand { value: raw }],
            },
            unwind,
        })?;
        self.current = normal;
        if let Some(block) = failure {
            let success = self.control_state();
            self.current = block;
            self.finish_fault_exit()?;
            self.restore_control_state(&success);
        }
        if own == OwnKind::Owned {
            self.owned_live.insert(output.value, ty.clone());
        }
        Ok(output)
    }

    fn scalar_match_literal_test(
        &mut self,
        plan: &MatchPlan,
        literal: &HirLiteral,
    ) -> Result<ValueId, SirLoweringError> {
        let ty = &plan.scrutinee_ty;
        if matches!((literal, ty), (HirLiteral::Unit, ResolvedTy::Unit)) {
            return self.emit_typed(
                plan.provenance.clone(),
                &ResolvedTy::Bool,
                SemOpKind::ConstBool(true),
            );
        }
        let constant = match literal {
            HirLiteral::Integer(value) if ty.is_integer() => SemOpKind::ConstInteger(*value),
            HirLiteral::Float(value) if ty.is_float() => SemOpKind::ConstFloat(*value),
            HirLiteral::Duration(value) if *ty == ResolvedTy::Duration => {
                SemOpKind::ConstDuration(*value)
            }
            HirLiteral::Bool(value) if *ty == ResolvedTy::Bool => SemOpKind::ConstBool(*value),
            HirLiteral::Char(value) if *ty == ResolvedTy::Char => SemOpKind::ConstChar(*value),
            HirLiteral::String(value) if *ty == ResolvedTy::String => {
                SemOpKind::ConstStr(self.service.intern_string(value))
            }
            _ => {
                return Err(
                    "literal match predicate does not agree with its checked scalar type".into(),
                )
            }
        };
        let value = self.emit_typed(plan.provenance.clone(), ty, constant)?;
        if *ty == ResolvedTy::String {
            let equals = self.lower_string_equals_values(plan.scrutinee()?, value)?;
            self.emit_destroy(value)?;
            return Ok(equals);
        }
        self.emit_typed(
            plan.provenance.clone(),
            &ResolvedTy::Bool,
            SemOpKind::Binary {
                op: hew_parser::ast::BinaryOp::Equal,
                lhs: Operand {
                    value: plan.scrutinee()?,
                },
                rhs: Operand { value },
            },
        )
    }

    fn bind_match_fields(
        &mut self,
        bindings: &[HirMatchArmBinding],
        fields: &[Option<BlockArg>],
        span: &std::ops::Range<usize>,
    ) -> Result<(), SirLoweringError> {
        for binding in bindings {
            let field = usize::try_from(binding.field_idx)
                .ok()
                .and_then(|index| fields.get(index))
                .and_then(Option::as_ref)
                .ok_or_else(|| {
                    SirLoweringError::from({
                        format!(
                            "match binding `{}` selects missing field {}",
                            binding.name, binding.field_idx
                        )
                    })
                })?;
            let binding_ty = self.ty(&binding.ty);
            if binding_ty != field.ty {
                return Err(format!(
                    "match binding `{}` has `{}`, expected `{}`",
                    binding.name,
                    binding_ty.user_facing(),
                    field.ty.user_facing()
                )
                .into());
            }
            let value = field.value;
            self.bind_selected_value(
                binding.binding,
                &binding.name,
                value,
                span.clone(),
                binding.origin,
            )?;
        }
        Ok(())
    }

    /// Whether a pattern nested in a payload names a part with no copy.
    fn pattern_names_owner(
        &mut self,
        statements: &[hew_hir::HirStmt],
    ) -> Result<bool, SirLoweringError> {
        for (index, statement) in statements.iter().enumerate() {
            if let hew_hir::HirStmtKind::Destructure { fields, .. } = &statement.kind {
                if self.destructure_takes_field(fields, &statements[index + 1..])? {
                    return Ok(true);
                }
            }
        }
        Ok(false)
    }

    /// A nested aggregate pattern's names are loans until its guard succeeds.
    /// The selected arm uses the same ordered destructures to acquire owners.
    fn probe_match_pattern_bindings(
        &mut self,
        statements: &[hew_hir::HirStmt],
    ) -> Result<(), SirLoweringError> {
        for statement in statements {
            let hew_hir::HirStmtKind::Destructure { value, fields } = &statement.kind else {
                return Err("match pattern binding is not an aggregate destructure".into());
            };
            let HirExprKind::BindingRef {
                resolved: ResolvedRef::Binding(source),
                ..
            } = &value.kind
            else {
                return Err("match pattern destructure has no source binding".into());
            };
            let BindingTarget::Value(source) = self.binding_target(*source)? else {
                return Err("match pattern carrier is not an SSA value".into());
            };
            let ty = self.ty(&value.ty);
            let shape = self.service.require_aggregate_shape(&ty)?;
            let recipes = crate::aggregate_field_recipes(
                shape,
                &ty,
                &self.service.aggregate_shapes,
                self.service.checked_facts.rows(),
            )?;
            let projected =
                self.probe_aggregate_fields(source, shape, &recipes, is_initial_value_type(&ty))?;
            if fields.len() != recipes.len() {
                return Err(
                    "match pattern destructure field count disagrees with its shape".into(),
                );
            }
            for (index, field) in fields.iter().enumerate() {
                let expected = match shape {
                    AggregateShapeRef::Tuple => {
                        hew_hir::HirDestructureSelector::Tuple(u32::try_from(index).map_err(
                            |_| SirLoweringError::from("pattern field index exceeds u32"),
                        )?)
                    }
                    AggregateShapeRef::Record(id) => hew_hir::HirDestructureSelector::Record(
                        self.service.aggregate_shapes[id.0 as usize].fields[index]
                            .name
                            .clone(),
                    ),
                };
                if field.selector != expected {
                    return Err(
                        "match pattern destructure selector disagrees with its shape".into(),
                    );
                }
                if let Some(binding) = &field.binding {
                    self.bind_match_fields(
                        &[HirMatchArmBinding {
                            span: binding.span.clone(),
                            binding: binding.id,
                            field_idx: u32::try_from(index).map_err(|_| {
                                SirLoweringError::from("pattern field index exceeds u32")
                            })?,
                            name: binding.name.clone(),
                            ty: binding.ty.clone(),
                            origin: binding.origin,
                        }],
                        &projected,
                        &binding.span,
                    )?;
                }
            }
        }
        Ok(())
    }

    /// Give the selected arm's names their own owners, in declaration order.
    fn acquire_selected_match_bindings(
        &mut self,
        outer_bindings: &HashSet<BindingId>,
    ) -> Result<(), SirLoweringError> {
        let mut selected = self
            .binding_declarations
            .iter()
            .filter(|(binding, _)| !outer_bindings.contains(binding))
            .map(|(binding, declaration)| (*binding, *declaration))
            .collect::<Vec<_>>();
        selected.sort_unstable_by_key(|(_, declaration)| *declaration);
        for (binding, _) in selected {
            let BindingTarget::Value(value) = self.bindings[&binding] else {
                continue;
            };
            if self.value_own_kind(value) != Some(OwnKind::Owned) {
                continue;
            }
            let target = self.acquire_binding_target(value)?;
            self.redeclare_binding(binding, target)?;
        }
        Ok(())
    }

    /// The conditions a literal test of one projected field makes: one
    /// equality, or a lower and an upper bound for a range. Each failing
    /// condition rejects the candidate.
    fn lower_payload_literal_test(
        &mut self,
        fields: &[Option<BlockArg>],
        predicate: &HirPayloadPredicate,
    ) -> Result<Vec<ValueId>, SirLoweringError> {
        let field = usize::try_from(predicate.field_idx)
            .ok()
            .and_then(|index| fields.get(index))
            .and_then(Option::as_ref)
            .ok_or_else(|| {
                SirLoweringError::from(format!(
                    "payload literal selects missing field {}",
                    predicate.field_idx
                ))
            })?;
        let ty = self.ty(&predicate.ty);
        if field.ty != ty {
            return Err(format!(
                "payload literal field has `{}`, predicate expects `{}`",
                field.ty.user_facing(),
                ty.user_facing()
            )
            .into());
        }
        let value = field.value;
        match &predicate.test {
            HirLiteralTest::Equal(literal) => {
                let literal = self.payload_literal_constant(literal, &ty)?;
                if ty == ResolvedTy::String {
                    let equals = self.lower_string_equals_values(value, literal)?;
                    self.emit_destroy(literal)?;
                    Ok(vec![equals])
                } else {
                    Ok(vec![self.compare_values(
                        hew_parser::ast::BinaryOp::Equal,
                        value,
                        literal,
                    )?])
                }
            }
            HirLiteralTest::Range {
                start,
                end,
                inclusive,
            } => self.range_conditions(value, &ty, start, end, *inclusive),
        }
    }

    /// `value >= start` and `value <= end` (or `value < end`) for an integer
    /// or `char` range pattern.
    fn range_conditions(
        &mut self,
        value: ValueId,
        ty: &ResolvedTy,
        start: &HirLiteral,
        end: &HirLiteral,
        inclusive: bool,
    ) -> Result<Vec<ValueId>, SirLoweringError> {
        if !(ty.is_integer() || *ty == ResolvedTy::Char) {
            return Err(format!(
                "range pattern has no ordered comparison for `{}`",
                ty.user_facing()
            )
            .into());
        }
        let low = self.payload_literal_constant(start, ty)?;
        let high = self.payload_literal_constant(end, ty)?;
        let upper = if inclusive {
            hew_parser::ast::BinaryOp::LessEqual
        } else {
            hew_parser::ast::BinaryOp::Less
        };
        Ok(vec![
            self.compare_values(hew_parser::ast::BinaryOp::GreaterEqual, value, low)?,
            self.compare_values(upper, value, high)?,
        ])
    }

    fn compare_values(
        &mut self,
        op: hew_parser::ast::BinaryOp,
        lhs: ValueId,
        rhs: ValueId,
    ) -> Result<ValueId, SirLoweringError> {
        self.emit_typed(
            Provenance::Synthesized,
            &ResolvedTy::Bool,
            SemOpKind::Binary {
                op,
                lhs: Operand { value: lhs },
                rhs: Operand { value: rhs },
            },
        )
    }

    /// The constant a payload literal test compares its field against.
    fn payload_literal_constant(
        &mut self,
        literal: &HirLiteral,
        ty: &ResolvedTy,
    ) -> Result<ValueId, SirLoweringError> {
        let ty = ty.clone();
        match literal {
            HirLiteral::Integer(value) if ty.is_integer() => self.emit_typed(
                Provenance::Synthesized,
                &ty,
                SemOpKind::ConstInteger(*value),
            ),
            HirLiteral::Bool(value) if ty == ResolvedTy::Bool => {
                self.emit_typed(Provenance::Synthesized, &ty, SemOpKind::ConstBool(*value))
            }
            HirLiteral::Float(value) if ty.is_float() => {
                self.emit_typed(Provenance::Synthesized, &ty, SemOpKind::ConstFloat(*value))
            }
            HirLiteral::Char(value) if ty == ResolvedTy::Char => {
                self.emit_typed(Provenance::Synthesized, &ty, SemOpKind::ConstChar(*value))
            }
            HirLiteral::String(value) if ty == ResolvedTy::String => {
                let literal = self.service.intern_string(value);
                self.emit_typed(
                    Provenance::Synthesized,
                    &ResolvedTy::String,
                    SemOpKind::ConstStr(literal),
                )
            }
            HirLiteral::Duration(value) if ty == ResolvedTy::Duration => self.emit_typed(
                Provenance::Synthesized,
                &ty,
                SemOpKind::ConstDuration(*value),
            ),
            _ => Err(format!(
                "payload literal has no verified equality operation for `{}`",
                ty.user_facing()
            )
            .into()),
        }
    }

    /// Probe one nested payload variant without consuming its enum. The tag
    /// test and every projected field leave the owner live for a later
    /// candidate; owning fields are borrowed until the candidate fails or
    /// [`Self::transfer_selected_payloads`] takes them.
    fn lower_nested_predicate(
        &mut self,
        parent_fields: &[Option<BlockArg>],
        predicate: &HirPayloadVariantPredicate,
        span: &std::ops::Range<usize>,
    ) -> Result<Vec<ControlState>, SirLoweringError> {
        let field = usize::try_from(predicate.field_idx)
            .ok()
            .and_then(|index| parent_fields.get(index))
            .and_then(Option::as_ref)
            .ok_or_else(|| {
                SirLoweringError::from(format!(
                    "nested variant predicate selects missing field {}",
                    predicate.field_idx
                ))
            })?;
        let payload_ty = self.ty(&predicate.payload_ty);
        if field.ty != payload_ty {
            return Err(format!(
                "nested variant field has `{}`, predicate expects `{}`",
                field.ty.user_facing(),
                payload_ty.user_facing()
            )
            .into());
        }
        let (shape, desired) = self.nested_variant(&payload_ty, predicate)?;
        let source = Operand { value: field.value };
        let condition = self.emit_typed(
            Provenance::Synthesized,
            &ResolvedTy::Bool,
            SemOpKind::VariantIs {
                shape,
                variant: predicate.variant_idx,
                source: source.clone(),
            },
        )?;
        let mut failures = vec![self.branch_candidate_test(condition)?];
        let fields =
            self.borrow_variant_payload_fields(shape, predicate.variant_idx, &source, &desired)?;
        for literal in &predicate.literals {
            for condition in self.lower_payload_literal_test(&fields, literal)? {
                failures.push(self.branch_candidate_test(condition)?);
            }
        }
        self.bind_match_fields(&predicate.bindings, &fields, span)?;
        for nested in &predicate.nested {
            failures.extend(self.lower_nested_predicate(&fields, nested, span)?);
        }
        Ok(failures)
    }

    fn borrow_variant_payload_fields(
        &mut self,
        shape: VariantShapeId,
        variant: u32,
        source: &Operand,
        desired: &crate::SemVariant,
    ) -> Result<Vec<Option<BlockArg>>, SirLoweringError> {
        let mut fields = Vec::with_capacity(desired.fields.len());
        for (index, field) in desired.fields.iter().enumerate() {
            self.service.require_type_facts(&field.ty)?;
            let field_index = u32::try_from(index)
                .map_err(|_| SirLoweringError::from("variant field exceeds u32"))?;
            let owning =
                OwnKind::of_ty(&field.ty, self.service.checked_facts.rows())? == OwnKind::Owned;
            let kind = if owning {
                SemOpKind::VariantProjectBorrow {
                    shape,
                    variant,
                    source: source.clone(),
                    field: field_index,
                }
            } else {
                SemOpKind::VariantProjectCopy {
                    shape,
                    variant,
                    source: source.clone(),
                    field: field_index,
                }
            };
            let value = self.emit_typed(Provenance::Synthesized, &field.ty, kind)?;
            if owning {
                self.argument_receiver_loans.push(value);
            }
            fields.push(Some(BlockArg {
                value,
                ty: field.ty.clone(),
                own: if owning {
                    OwnKind::Guaranteed
                } else {
                    OwnKind::None
                },
            }));
        }
        Ok(fields)
    }

    fn nested_variant(
        &mut self,
        payload_ty: &ResolvedTy,
        predicate: &HirPayloadVariantPredicate,
    ) -> Result<(VariantShapeId, crate::SemVariant), SirLoweringError> {
        let shape = self.service.require_variant_shape(payload_ty)?;
        let descriptor = self
            .service
            .variant_shapes
            .get(
                usize::try_from(shape.0)
                    .map_err(|_| SirLoweringError::from("variant shape id exceeds usize"))?,
            )
            .filter(|descriptor| descriptor.id == shape)
            .ok_or_else(|| {
                SirLoweringError::from(format!(
                    "variant shape {} disappeared during lowering",
                    shape.0
                ))
            })?;
        let desired = descriptor
            .variants
            .get(usize::try_from(predicate.variant_idx).map_err(|_| {
                SirLoweringError::from("nested variant index exceeds usize".to_string())
            })?)
            .ok_or_else(|| {
                SirLoweringError::from(format!(
                    "nested variant tag {} is absent from `{}`",
                    predicate.variant_idx,
                    payload_ty.user_facing()
                ))
            })?;
        if desired.name != predicate.variant_match.variant_name {
            return Err(format!(
                "nested variant tag {} names `{}`, exact descriptor names `{}`",
                predicate.variant_idx, predicate.variant_match.variant_name, desired.name
            )
            .into());
        }
        Ok((shape, desired.clone()))
    }

    /// Transfer every probed nested payload into the selected arm exactly
    /// once. Each nested enum is consumed after its probe loans have ended;
    /// bound fields become the arm's owners and unbound owning fields join the
    /// candidate's cleanup set.
    fn transfer_selected_payloads(
        &mut self,
        parent_fields: &[Option<BlockArg>],
        predicates: &[HirPayloadVariantPredicate],
        arm: hew_hir::SiteId,
    ) -> Result<(), SirLoweringError> {
        for predicate in predicates {
            let source = parent_fields
                .get(predicate.field_idx as usize)
                .and_then(Option::as_ref)
                .ok_or_else(|| {
                    SirLoweringError::from(format!(
                        "nested payload predicate selects field {} the arm does not own",
                        predicate.field_idx
                    ))
                })?
                .value;
            let payload_ty = self.ty(&predicate.payload_ty);
            let (shape, desired) = self.nested_variant(&payload_ty, predicate)?;
            let fields = if self.value_own_kind(source) == Some(OwnKind::Guaranteed) {
                self.borrow_variant_payload_fields(
                    shape,
                    predicate.variant_idx,
                    &Operand { value: source },
                    &desired,
                )?
            } else {
                let mut fields = Vec::with_capacity(desired.fields.len());
                for field in &desired.fields {
                    fields.push(ValueDef {
                        id: self.fresh_value(),
                        ty: field.ty.clone(),
                        own: OwnKind::of_ty(&field.ty, self.service.checked_facts.rows())?,
                    });
                }
                let id = crate::OpId(self.ops);
                self.append_op(SemOp {
                    id,
                    results: fields.clone(),
                    kind: SemOpKind::VariantDestructure {
                        shape,
                        variant: predicate.variant_idx,
                        source: Operand { value: source },
                    },
                    provenance: Provenance::Site(arm),
                })?;
                self.ops += 1;
                self.owned_live.remove(&source);
                fields
                    .into_iter()
                    .map(|field| {
                        if field.own == OwnKind::Owned {
                            self.owned_live.insert(field.id, field.ty.clone());
                        }
                        Some(BlockArg {
                            value: field.id,
                            ty: field.ty,
                            own: field.own,
                        })
                    })
                    .collect::<Vec<_>>()
            };
            for binding in &predicate.bindings {
                let slot = fields
                    .get(binding.field_idx as usize)
                    .and_then(Option::as_ref)
                    .ok_or_else(|| {
                        SirLoweringError::from(format!(
                            "nested payload binding `{}` selects missing slot {}",
                            binding.name, binding.field_idx
                        ))
                    })?;
                self.redeclare_binding(binding.binding, BindingTarget::Value(slot.value))?;
            }
            self.transfer_selected_payloads(&fields, &predicate.nested, arm)?;
        }
        Ok(())
    }
}
