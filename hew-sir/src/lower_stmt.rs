//! Statement, block and assignment lowering.

use crate::SirLoweringError;

use super::{
    lower_initial_value_transfer, require_initial_scalar_read, tasks, AggregateSelection,
    BindingId, BindingLoans, BindingPlace, BindingTarget, Builder, CallTarget, Edge, HirBlock,
    HirExpr, HirExprKind, HirStmtKind, IntentKind, Operand, OwnKind, OwnedBindingUse, PlaceOrigin,
    Provenance, ResolvedRef, ResolvedTy, ScalarAggregateParent, SemOpKind, SemTerminator,
    TypeInstanceKey, ValueId,
};

impl Builder<'_, '_> {
    /// Lower one `let` statement: evaluate its initializer, name the value and
    /// record any loan the initializer took on a collection.
    pub(super) fn lower_let_statement(
        &mut self,
        binding: &hew_hir::HirBinding,
        value: Option<&HirExpr>,
    ) -> Result<(), SirLoweringError> {
        if let Some(expr) = value.filter(|expr| self.ty(&expr.ty) == ResolvedTy::Never) {
            self.lower_discarded_expr(expr)?;
            if self.is_open() {
                return Err(
                    "Never-typed binding initializer did not terminate its SIR block"
                        .to_string()
                        .into(),
                );
            }
            return Ok(());
        }
        if value.is_none() {
            if let Some(&place) = self.session_places.get(&binding.id) {
                return self.bind_source_target(binding, BindingTarget::Place(place));
            }
            let place = self.allocate_local(self.ty(&binding.ty))?;
            return self.bind_source_target(binding, BindingTarget::Place(place));
        }
        let loan_floor = self.scope_loans.len();
        let value = value
            .map(|expr| {
                if !binding.is_consume {
                    if let HirExprKind::BindingRef {
                        resolved: ResolvedRef::Binding(source),
                        ..
                    } = &expr.kind
                    {
                        if let BindingTarget::Value(source) = self.binding_target(*source)? {
                            let ty = self.ty(&expr.ty);
                            self.service.require_type_facts(&ty)?;
                            if self.value_own_kind(source) == Some(OwnKind::Guaranteed)
                                && self.service.checked_facts.rows()[&TypeInstanceKey(ty)].clone
                                    == hew_types::CloneKind::None
                            {
                                return self
                                    .lower_expr_with_binding_use(expr, OwnedBindingUse::Probe);
                            }
                        }
                    }
                }
                lower_initial_value_transfer(
                    self,
                    expr,
                    "binding initializer",
                    if binding.is_consume {
                        OwnedBindingUse::Move
                    } else {
                        OwnedBindingUse::Copy
                    },
                )
            })
            .transpose()?
            .expect("initialized binding has an initializer");
        // §1.6: the value a binding names carries the binding's name, span and
        // mutability, so a rule 2, 3, 4 or 6 violation rooted in it renders its
        // `E_OWN_*` code rather than `E_SIR_ICE`, and rule 6a has a mutability
        // bit to read. A `let` aliases the SSA value its initializer produced
        // rather than defining one of its own, so the provenance lands on that
        // definition — and only when it has none, because `let y = x` must not
        // rename the parameter `x` already named.
        let value = self.coerce_value(value, &self.ty(&binding.ty), Provenance::Synthesized)?;
        // The binding names the initializer's loans: they end at its last use
        // rather than at this scope's exit.
        if self.scope_loans.len() > loan_floor {
            let loans = self.scope_loans[loan_floor..].to_vec();
            self.binding_loans.push(BindingLoans {
                loans,
                loop_depth: self.loops.len(),
                branch_depth: self.branch_depth,
            });
        }
        self.bind_source_value(binding, value)
    }

    pub(super) fn lower_block(
        &mut self,
        block: &HirBlock,
        tail_binding_use: OwnedBindingUse,
    ) -> Result<Option<Operand>, SirLoweringError> {
        self.lower_block_with_temporaries(block, tail_binding_use, true)
    }

    pub(super) fn lower_block_with_temporaries(
        &mut self,
        block: &HirBlock,
        tail_binding_use: OwnedBindingUse,
        release_temporaries: bool,
    ) -> Result<Option<Operand>, SirLoweringError> {
        for (index, statement) in block.statements.iter().enumerate() {
            if !self.is_open() {
                break;
            }
            let live_before = release_temporaries.then(|| self.owned_live.clone());
            match &statement.kind {
                HirStmtKind::Let(binding, value) => {
                    self.lower_let_statement(binding, value.as_ref())?;
                }
                HirStmtKind::Expr(expr) => {
                    let loan_floor = self.scope_loans.len();
                    self.lower_discarded_expr(expr)?;
                    // A discarded expression cannot retain a borrowed result.
                    // End its interior element loans before the next statement,
                    // so an indexed field read does not freeze its collection.
                    if self.is_open() && self.scope_loans.len() > loan_floor {
                        let loans = self.scope_loans.split_off(loan_floor);
                        self.end_call_loans(&loans)?;
                    }
                }
                HirStmtKind::Return { value, site } => {
                    self.lower_function_return(value.as_ref(), false, *site)?;
                }
                HirStmtKind::Assign {
                    compound,
                    target,
                    value,
                    first_store,
                } => {
                    let outer = self.current_span.replace(statement.span.clone());
                    if let Some(op) = compound {
                        self.lower_indexed_compound(target, *op, value)?;
                    } else {
                        self.lower_assignment(target, value, *first_store)?;
                    }
                    self.current_span = outer;
                }
                HirStmtKind::Destructure { value, fields } => {
                    self.lower_destructure(value, fields, &block.statements[index + 1..])?;
                }
                HirStmtKind::Defer {
                    body,
                    scope_id,
                    failure_only,
                } => {
                    self.register_defer(body, scope_id.0, *failure_only)?;
                }
            }
            if self.is_open() {
                if let Some(live_before) = live_before {
                    self.end_evaluation_temporaries(live_before)?;
                }
            }
        }
        if self.is_open() {
            match block.tail.as_deref() {
                Some(expr) if matches!(self.ty(&expr.ty), ResolvedTy::Unit | ResolvedTy::Never) => {
                    let divergent = self.ty(&expr.ty) == ResolvedTy::Never;
                    self.lower_discarded_expr(expr)?;
                    if divergent && self.is_open() {
                        return Err("Never-typed block tail did not terminate its SIR block"
                            .to_string()
                            .into());
                    }
                    Ok(None)
                }
                Some(expr) => Ok(Some(Operand {
                    value: lower_initial_value_transfer(
                        self,
                        expr,
                        "block tail value",
                        tail_binding_use,
                    )?,
                })),
                None => Ok(None),
            }
        } else {
            Ok(None)
        }
    }

    pub(super) fn lower_scoped_block(
        &mut self,
        block: &HirBlock,
        tail_binding_use: OwnedBindingUse,
    ) -> Result<Option<Operand>, SirLoweringError> {
        self.lower_scoped_block_with_temporaries(block, tail_binding_use, true)
    }

    pub(super) fn lower_scoped_block_with_temporaries(
        &mut self,
        block: &HirBlock,
        tail_binding_use: OwnedBindingUse,
        release_temporaries: bool,
    ) -> Result<Option<Operand>, SirLoweringError> {
        let floor = self.scopes.len();
        let live_before = release_temporaries.then(|| self.owned_live.clone());
        let exit_site = block.exit.as_ref().map(|(site, _)| *site);
        self.open_block_scope(block);
        let result =
            self.lower_block_with_temporaries(block, tail_binding_use, release_temporaries)?;
        if self.is_open() {
            if let Some(result) = &result {
                self.preserve_block_result_loan(result.value, floor, live_before.as_ref())?;
            }
            if block.continues {
                self.begin_group_release(floor)?;
            }
            self.end_scopes(floor)?;
            self.leave_scope();
            if let Some(live_before) = live_before {
                self.destroy_temporaries_since_at(live_before, result.as_ref(), exit_site)?;
            }
        } else {
            self.leave_scope();
        }
        Ok(result)
    }

    /// A block tail may lend an element from an enclosing collection. Move
    /// only that loan and its ancestors to the surrounding scope, keeping
    /// unrelated loans in this block's drain.
    fn preserve_block_result_loan(
        &mut self,
        result: ValueId,
        floor: usize,
        live_before: Option<&std::collections::BTreeMap<ValueId, ResolvedTy>>,
    ) -> Result<(), SirLoweringError> {
        let start = self.scope_loan_floors[floor];
        if !self.scope_loans[start..].contains(&result) {
            return Ok(());
        }
        let expires = match self.value_borrow_root(result)? {
            crate::OwnerRoot::Local(place) => self.scopes[floor].iter().any(|binding| {
                self.source_bindings[self.binding_declarations[binding]].target
                    == BindingTarget::Place(place)
            }),
            crate::OwnerRoot::Value(value) => {
                self.owned_live.contains_key(&value)
                    && live_before.is_some_and(|before| !before.contains_key(&value))
            }
            crate::OwnerRoot::Session(_) => false,
        };
        if expires {
            return Err(SirLoweringError::Ownership {
                kind: crate::SirOwnershipError::ConsumeBorrowed,
                message: "this borrowed result outlives its owner in the block".into(),
                span: self.current_span.clone(),
                detail: None,
            });
        }
        let mut loan = result;
        let mut chain = Vec::new();
        loop {
            chain.push(loan);
            let Some(crate::PlaceBase::Value(parent)) = self.borrow_parents.get(&loan) else {
                break;
            };
            loan = *parent;
        }
        let loans = &mut self.scope_loans[start..];
        loans.sort_by_key(|loan| !chain.contains(loan));
        self.scope_loan_floors[floor] +=
            loans.iter().take_while(|loan| chain.contains(loan)).count();
        Ok(())
    }

    /// Temporaries end with their evaluation, in reverse creation order
    /// (D630(5), D632(2), D634(2)): a statement, or one evaluation of a
    /// `while` condition. Calls and runtime operations do not end their
    /// argument temporaries early. Only what the evaluation bound or stored
    /// survives; a temporary that a binding's loan still names lives on with
    /// that loan and ends with the block.
    pub(super) fn end_evaluation_temporaries(
        &mut self,
        mut keep: std::collections::BTreeMap<ValueId, ResolvedTy>,
    ) -> Result<(), SirLoweringError> {
        self.retain_loaned_owners(&mut keep)?;
        self.destroy_live_since(&keep)
    }

    /// Temporaries that a block's result expression created, and those a
    /// binding's loan kept past their statement, die with the block after
    /// its bindings. Only the block's own result leaves; without this a
    /// conditional block hands its leftover owners to the join, which then
    /// sees predecessors with different live temporaries. The block's scope
    /// has already ended, so a failing release does not end its bindings
    /// again.
    pub(super) fn destroy_temporaries_since_at(
        &mut self,
        mut keep: std::collections::BTreeMap<ValueId, ResolvedTy>,
        result: Option<&Operand>,
        exit_site: Option<hew_hir::SiteId>,
    ) -> Result<(), SirLoweringError> {
        if let Some(result) = result {
            if let Some(ty) = self.owned_live.get(&result.value) {
                keep.insert(result.value, ty.clone());
            }
        }
        self.destroy_live_since_at(&keep, exit_site)
    }

    pub(super) fn lower_assignment(
        &mut self,
        target: &HirExpr,
        value: &HirExpr,
        first_store: bool,
    ) -> Result<(), SirLoweringError> {
        if let HirExprKind::Index { container, index } = &target.kind {
            let family = match self.ty(&container.ty) {
                ResolvedTy::Array(_, _) => Some(hew_types::RuntimeCallFamily::Array(
                    hew_types::runtime_call::ArrayValueOp::Set,
                )),
                ResolvedTy::Bytes => Some(hew_types::RuntimeCallFamily::BytesSet),
                ResolvedTy::Named {
                    head: hew_types::TypeHead::Builtin(hew_types::BuiltinType::Vec),
                    ..
                } => Some(hew_types::RuntimeCallFamily::Vector(
                    hew_types::runtime_call::VecValueOp::Set,
                )),
                _ => None,
            };
            if let Some(family) = family {
                let mut operation = target.clone();
                operation.ty = ResolvedTy::Unit;
                let mut replacement = value.clone();
                replacement.intent = IntentKind::Read;
                self.lower_runtime_operation(
                    &operation,
                    family,
                    &[container.as_ref(), index.as_ref(), &replacement],
                    false,
                )?;
                return Ok(());
            }
        }
        if matches!(
            target.kind,
            HirExprKind::FieldAccess { .. } | HirExprKind::TupleIndex { .. }
        ) {
            return self.lower_field_assignment(target, value);
        }
        let HirExprKind::BindingRef {
            resolved: ResolvedRef::Binding(binding),
            ..
        } = &target.kind
        else {
            return Err("assignment requires a resolved local binding target".into());
        };
        let declaration = *self.binding_declarations.get(binding).ok_or_else(|| {
            SirLoweringError::from("assignment target has no declaration".to_string())
        })?;
        if !self.source_bindings[declaration].mutable && !first_store {
            return Err("assignment target is not mutable".into());
        }
        let target = self.binding_target(*binding)?;
        let ty = self.target_ty(target)?;
        let new =
            lower_initial_value_transfer(self, value, "assignment value", OwnedBindingUse::Copy)?;
        let new = self.coerce_value(new, &ty, Provenance::Site(value.site))?;
        match target {
            // A seat every path emptied has no previous value to release.
            BindingTarget::Place(place)
                if first_store || (self.is_seat(place) && self.seats.empty.contains(&place)) =>
            {
                let initialized = match self.places[place.0 as usize].origin {
                    PlaceOrigin::ActorState { initialized, .. } => initialized,
                    PlaceOrigin::Local if first_store => true,
                    _ if !first_store && self.in_var_self_receiver(place) => true,
                    _ => return Err("a first store requires local or actor state storage".into()),
                };
                self.emit_place_operation(
                    SemOpKind::StoreInit {
                        place,
                        value: Operand { value: new },
                    },
                    Provenance::Site(value.site),
                )?;
                self.owned_live.remove(&new);
                if !initialized {
                    self.deferred_initialized.insert(place);
                }
                Ok(())
            }
            BindingTarget::Place(place) => {
                self.store_projected(place, new, Provenance::Site(value.site))
            }
            BindingTarget::Value(_) => {
                if self.value_own_kind(new) == Some(OwnKind::Owned) {
                    let BindingTarget::Place(place) = self.source_bindings[declaration].target
                    else {
                        return Err("owned assignment has no lexical storage declaration".into());
                    };
                    self.store_projected(place, new, Provenance::Site(value.site))?;
                    self.bindings.insert(*binding, BindingTarget::Place(place));
                    return Ok(());
                }
                self.bindings.insert(*binding, BindingTarget::Value(new));
                self.record_binding_version(*binding, new)
            }
        }
    }

    /// Assignment and runtime receiver mutation resolve and rebuild the same
    /// mutable place. Evaluate the RHS before taking its current root apart.
    pub(super) fn lower_field_assignment(
        &mut self,
        target: &HirExpr,
        value: &HirExpr,
    ) -> Result<(), SirLoweringError> {
        let path = self.resolve_writable_path(target)?;
        if Self::path_is_indexed(&path) {
            let replacement = lower_initial_value_transfer(
                self,
                value,
                "indexed field assignment",
                OwnedBindingUse::Copy,
            )?;
            let replacement = self.coerce_value(
                replacement,
                &self.ty(&target.ty),
                Provenance::Site(value.site),
            )?;
            let provenance = Provenance::Site(target.site);
            let (old, writeback) = self.acquire_indexed_path(path, &provenance)?;
            self.publish_indexed_path(writeback, replacement, &provenance)?;
            if self.owned_live.contains_key(&old) {
                self.emit_destroy(old)?;
            }
            return Ok(());
        }
        let place = path.base;
        let replacement = lower_initial_value_transfer(
            self,
            value,
            "record field assignment",
            OwnedBindingUse::Copy,
        )?;
        let replacement =
            self.coerce_value(replacement, &place.leaf_ty, Provenance::Site(value.site))?;
        let provenance = Provenance::Site(target.site);
        if let Some(projected) = self.owned_projection(&place)? {
            return self.store_projected(projected, replacement, provenance);
        }
        if let Some(root) = self.whole_owner_root(&place)? {
            return self.assign_through_whole_owner(root, &place, replacement, provenance);
        }
        let (_, parents) = self.take_scalar_place(&place, &provenance)?;
        self.replace_scalar_aggregate_leaf(place.binding, replacement, parents, &provenance)
    }

    pub(super) fn resolve_mutable_place(
        &mut self,
        target: &HirExpr,
    ) -> Result<BindingPlace, SirLoweringError> {
        let place = self.resolve_binding_place(target)?.ok_or_else(|| {
            SirLoweringError::from("mutable place requires a local binding root".to_string())
        })?;
        let declaration = *self
            .binding_declarations
            .get(&place.binding)
            .ok_or_else(|| {
                SirLoweringError::from(format!(
                    "mutable place root `{}` has no source declaration",
                    place.binding
                ))
            })?;
        let binding = &self.source_bindings[declaration];
        if !binding.mutable {
            return Err(format!("mutable place root `{}` is not mutable", place.binding).into());
        }
        // A clone-less `var` parameter owns a private place only once it is
        // replaced whole; until then it reads the caller's borrowed value.
        // The checker refuses this for a known type; a generic body is
        // refused here, per instantiation.
        if matches!(binding.target, BindingTarget::Place(_))
            && matches!(self.bindings.get(&place.binding), Some(BindingTarget::Value(value))
                if self.value_own_kind(*value) == Some(crate::OwnKind::Guaranteed))
        {
            let name = &binding.name;
            return Err(SirLoweringError::Ownership {
                kind: crate::SirOwnershipError::MutateBorrowed,
                message: format!(
                    "cannot mutate through borrowed parameter `{name}`: its type has no \
                     independent clone in this instantiation; add `consume` to parameter \
                     `{name}` to transfer ownership"
                ),
                span: Some(target.span.clone()),
                detail: None,
            });
        }
        Ok(place)
    }

    /// The aggregate selections between `target` and the expression they are
    /// rooted at, outermost first. The root is whatever the chain reaches: a
    /// binding, a collection element, or any other expression.
    pub(super) fn projection_chain<'expr>(
        &mut self,
        target: &'expr HirExpr,
    ) -> Result<(&'expr HirExpr, Vec<AggregateSelection>), SirLoweringError> {
        let mut root = target;
        let mut projections = Vec::new();
        loop {
            let (object, shape, index) = match &root.kind {
                HirExprKind::FieldAccess { object, field } => {
                    let (shape, index) = self.aggregate_projection_shape(root, object, field)?;
                    (object.as_ref(), shape, index)
                }
                HirExprKind::TupleIndex { tuple, index } => {
                    let index = self.tuple_projection_index(root, tuple, *index)?;
                    let shape = self.service.require_aggregate_shape(&self.ty(&tuple.ty))?;
                    (tuple.as_ref(), shape, index)
                }
                HirExprKind::SubsumedValue { source } => {
                    root = source;
                    continue;
                }
                _ => break,
            };
            projections.push((
                self.ty(&object.ty),
                shape,
                usize::try_from(index)
                    .map_err(|_| SirLoweringError::from("mutable place field exceeds usize"))?,
            ));
            root = object;
        }
        projections.reverse();
        Ok((root, projections))
    }

    pub(super) fn resolve_binding_place(
        &mut self,
        target: &HirExpr,
    ) -> Result<Option<BindingPlace>, SirLoweringError> {
        let (root, projections) = self.projection_chain(target)?;
        let HirExprKind::BindingRef {
            resolved: ResolvedRef::Binding(binding),
            ..
        } = root.kind
        else {
            return Ok(None);
        };
        Ok(Some(BindingPlace {
            binding,
            root_ty: self.ty(&root.ty),
            leaf_ty: self.ty(&target.ty),
            projections,
        }))
    }

    /// Extract a scalar leaf and retain its non-owning sibling fields.
    pub(super) fn take_scalar_place(
        &mut self,
        place: &BindingPlace,
        provenance: &Provenance,
    ) -> Result<(ValueId, Vec<ScalarAggregateParent>), SirLoweringError> {
        let mut current = self.scalar_binding(place.binding)?;
        if self.value_own_kind(current) != Some(OwnKind::None)
            || self.value_ty(current).as_ref() != Some(&place.root_ty)
        {
            return Err("scalar aggregate update requires a non-owning root".into());
        }
        let mut parents = Vec::new();
        for (ty, shape, index) in &place.projections {
            let fields = self.emit_destructure_value(current, ty, *shape, provenance.clone())?;
            if fields.iter().any(|field| field.own != OwnKind::None) {
                return Err("scalar aggregate update cannot acquire ownership".into());
            }
            current = fields[*index].id;
            parents.push(ScalarAggregateParent {
                ty: ty.clone(),
                shape: *shape,
                index: *index,
                fields,
            });
        }
        Ok((current, parents))
    }

    /// Rebuild a non-owning aggregate after a scalar field assignment.
    pub(super) fn replace_scalar_aggregate_leaf(
        &mut self,
        binding: BindingId,
        replacement: ValueId,
        parents: Vec<ScalarAggregateParent>,
        provenance: &Provenance,
    ) -> Result<(), SirLoweringError> {
        if self.value_own_kind(replacement) != Some(OwnKind::None) {
            return Err("scalar aggregate replacement cannot carry ownership".into());
        }
        let mut updated = replacement;
        for ScalarAggregateParent {
            ty,
            shape,
            index,
            fields,
        } in parents.into_iter().rev()
        {
            let fields = fields
                .into_iter()
                .enumerate()
                .map(|(position, field)| Operand {
                    value: if position == index { updated } else { field.id },
                })
                .collect();
            updated = self.emit_typed(
                provenance.clone(),
                &ty,
                SemOpKind::AggregateMake { shape, fields },
            )?;
        }
        self.bindings.insert(binding, BindingTarget::Value(updated));
        self.record_binding_version(binding, updated)
    }

    /// Lower an expression whose value is intentionally discarded.
    ///
    /// Scalar expressions keep their ordinary one-result SSA operation even
    /// when the result is unused.  A unit direct call is different: there is
    /// no semantic value to define, but the call itself must remain in SIR so
    /// later lowering can realize its call/continuation CFG edge.
    pub(super) fn lower_discarded_expr(&mut self, expr: &HirExpr) -> Result<(), SirLoweringError> {
        let outer = self.current_span.replace(expr.span.clone());
        hew_parser::stack::ensure_sufficient_stack(|| self.lower_discarded_expr_inner(expr))?;
        self.current_span = outer;
        Ok(())
    }

    #[expect(
        clippy::too_many_lines,
        reason = "effect-position dispatch keeps control flow and cleanup together"
    )]
    fn lower_discarded_expr_inner(&mut self, expr: &HirExpr) -> Result<(), SirLoweringError> {
        // A statement whose value is discarded reaches several lowerings that
        // do not go through `lower_expr_inner`, so stamp its source point here
        // as well: a call statement's terminator must name its own line.
        self.current_site = Some(expr.site);
        match &expr.kind {
            HirExprKind::ActorDelivery {
                operation:
                    hew_types::actor_delivery::ActorDeliveryCall::AwaitStopped
                    | hew_types::actor_delivery::ActorDeliveryCall::AwaitRestarted,
                ..
            } => {
                if let Some(value) = self.lower_actor_boundary(expr)? {
                    if self.owned_live.contains_key(&value) {
                        self.emit_destroy(value)?;
                    }
                }
                return Ok(());
            }
            HirExprKind::ActorDelivery { .. } => {
                let value = self.lower_actor_delivery(expr)?;
                if self.owned_live.contains_key(&value) {
                    self.emit_destroy(value)?;
                }
                return Ok(());
            }
            HirExprKind::Yield { value, yield_ty } => {
                return self.lower_generator_yield(expr, value.as_deref(), yield_ty)
            }
            HirExprKind::ScopeRecovery {
                scope,
                error,
                handler,
            } if matches!(self.ty(&expr.ty), ResolvedTy::Unit | ResolvedTy::Never) => {
                self.lower_scope_recovery(expr, scope, error, handler)?;
                return Ok(());
            }

            HirExprKind::Select(select)
                if matches!(self.ty(&expr.ty), ResolvedTy::Unit | ResolvedTy::Never) =>
            {
                self.lower_task_select(expr, select)?;
                return Ok(());
            }
            HirExprKind::AwaitTask { operand, .. }
                if matches!(self.ty(&expr.ty), ResolvedTy::Unit | ResolvedTy::Never) =>
            {
                self.lower_task_await(expr, operand)?;
                return Ok(());
            }
            HirExprKind::Scope {
                body,
                result_lifetime,
            } if matches!(self.ty(&expr.ty), ResolvedTy::Unit | ResolvedTy::Never)
                || tasks::contains_task(&self.ty(&expr.ty)) =>
            {
                self.lower_task_scope(body, *result_lifetime, false)?;
                return Ok(());
            }
            HirExprKind::ScopeDeadline {
                duration,
                body,
                result_lifetime,
            } if matches!(self.ty(&expr.ty), ResolvedTy::Unit | ResolvedTy::Never)
                || tasks::contains_task(&self.ty(&expr.ty)) =>
            {
                self.lower_task_scope_with_deadline(body, Some(duration), *result_lifetime, false)?;
                return Ok(());
            }
            HirExprKind::SubsumedValue { source } => {
                if self.ty(&source.ty) != self.ty(&expr.ty) {
                    return Err(
                        "transparent discarded expression must preserve its exact type".into(),
                    );
                }
                return self.lower_discarded_expr(source);
            }

            HirExprKind::Return { value, failure } => {
                return self.lower_function_return(value.as_deref(), *failure, Some(expr.site))
            }
            HirExprKind::Call {
                target: CallTarget::Builtin { endpoint },
                args,
                ..
            } if endpoint == "panic" => return self.lower_panic(expr, args),
            HirExprKind::Call {
                target: CallTarget::Builtin { endpoint },
                args,
                ..
            } if endpoint == "assertion_panic" => return self.lower_panic(expr, args),
            _ => {}
        }
        if expr.intent != IntentKind::Consume {
            require_initial_scalar_read(expr.intent).map_err(|reason| {
                SirLoweringError::from(format!("discarded expression: {reason}"))
            })?;
        }
        let live_before_expression: std::collections::HashSet<_> =
            self.owned_live.keys().copied().collect();
        if expr.intent == IntentKind::Consume
            && !matches!(self.ty(&expr.ty), ResolvedTy::Unit | ResolvedTy::Never)
        {
            // A consuming discard takes the value and releases it here.
            let value =
                lower_initial_value_transfer(self, expr, "discarded value", OwnedBindingUse::Move)?;
            if self.owned_live.contains_key(&value) && !live_before_expression.contains(&value) {
                self.emit_destroy(value)?;
            }
            return Ok(());
        }
        let names_field = matches!(
            expr.kind,
            HirExprKind::FieldAccess { .. } | HirExprKind::TupleIndex { .. }
        );
        let names_place = match &expr.kind {
            HirExprKind::BindingRef {
                resolved: ResolvedRef::Binding(_),
                ..
            } => true,
            _ => names_field && self.resolve_binding_place(expr)?.is_some(),
        };
        match &expr.kind {
            _ if names_place => {
                // A place in effect position keeps its value. Borrow it so
                // availability is still checked.
                let mut loans = Vec::new();
                self.lower_borrowed_read(expr, &mut loans)?;
                return self.end_call_loans(&loans);
            }
            HirExprKind::With {
                snapshot,
                bindings,
                body,
            } => {
                if let Some(value) =
                    self.lower_with(snapshot, bindings, body, OwnedBindingUse::Copy)?
                {
                    if self.owned_live.contains_key(&value.value)
                        && !live_before_expression.contains(&value.value)
                    {
                        self.emit_destroy(value.value)?;
                    }
                }
                return Ok(());
            }
            HirExprKind::Block(block) | HirExprKind::CollectionLiteralBlock(block) => {
                let release_temporaries = matches!(expr.kind, HirExprKind::Block(_));
                if let Some(value) = self.lower_scoped_block_with_temporaries(
                    block,
                    OwnedBindingUse::Copy,
                    release_temporaries,
                )? {
                    if self.owned_live.contains_key(&value.value)
                        && !live_before_expression.contains(&value.value)
                    {
                        self.emit_destroy(value.value)?;
                    }
                }
                return Ok(());
            }
            HirExprKind::If {
                condition,
                then_expr,
                else_expr,
            } if matches!(self.ty(&expr.ty), ResolvedTy::Unit | ResolvedTy::Never) => {
                return self.lower_unit_if(condition, then_expr, else_expr.as_deref());
            }
            HirExprKind::Match { scrutinee, arms }
                if matches!(self.ty(&expr.ty), ResolvedTy::Unit | ResolvedTy::Never) =>
            {
                self.lower_match_control(expr, scrutinee, arms)?;
                return Ok(());
            }
            HirExprKind::Break { label } => {
                return self.lower_loop_exit_at(false, label.as_deref(), Some(expr.site));
            }
            HirExprKind::Continue { label } => {
                return self.lower_loop_exit_at(true, label.as_deref(), Some(expr.site));
            }
            HirExprKind::While {
                label,
                condition,
                body,
            } => {
                return self.lower_while(expr.node, label.as_deref(), Some(condition), body);
            }
            HirExprKind::Loop { label, body } => {
                return self.lower_while(expr.node, label.as_deref(), None, body);
            }
            HirExprKind::ForRange {
                label,
                binding,
                range,
                body,
                walks,
            } => {
                // Hold the collection until the loop statement ends. Each element
                // reborrows through this loan instead of borrowing its owner again.
                let walk = if let Some(source) = walks {
                    let mut loans = Vec::new();
                    let collection = self.lower_borrowed_read(source, &mut loans)?;
                    self.scope_loans.extend(loans);
                    Some(collection.value)
                } else {
                    None
                };
                return self.lower_for_range(
                    expr.node,
                    label.as_deref(),
                    binding,
                    range,
                    body,
                    walk,
                );
            }
            _ => {}
        }
        if matches!(
            expr.kind,
            HirExprKind::Call { .. } | HirExprKind::CallTraitMethodStatic { .. }
        ) {
            if let Some(value) = self.lower_call(expr, false)? {
                if self.owned_live.contains_key(&value) && !live_before_expression.contains(&value)
                {
                    self.emit_destroy(value)?;
                }
            }
            return Ok(());
        }
        // A field of a temporary leaves its owner, which is released here.
        let value = if names_field && self.ty(&expr.ty) == ResolvedTy::Unit {
            self.lower_owned_transfer(expr, OwnedBindingUse::Copy)?
        } else if names_field {
            lower_initial_value_transfer(self, expr, "discarded projection", OwnedBindingUse::Copy)?
        } else {
            self.lower_expr(expr)?
        };
        if self.owned_live.contains_key(&value) && !live_before_expression.contains(&value) {
            self.emit_destroy(value)?;
        }
        Ok(())
    }

    /// Preserve the panic message before releasing its owner and propagating
    /// the active fault through the ordinary function cleanup boundary.
    pub(super) fn lower_panic(
        &mut self,
        expr: &HirExpr,
        args: &[HirExpr],
    ) -> Result<(), SirLoweringError> {
        let (message, assertion) = match args {
            [message] => (message, None),
            [message, operator, left, right] => (message, Some([operator, left, right])),
            _ => return Err("panic requires a message and optional assertion operands".into()),
        };
        if self.ty(&message.ty) != ResolvedTy::String
            || assertion.is_some_and(|values| {
                values
                    .iter()
                    .any(|value| self.ty(&value.ty) != ResolvedTy::String)
            })
            || self.ty(&expr.ty) != ResolvedTy::Never
        {
            return Err("panic requires string operands and a Never result".into());
        }
        let mut loans = Vec::new();
        let operand = self.lower_call_read(message, &mut loans, true, true)?;
        let assertion = if let Some([operator, left, right]) = assertion {
            Some([
                self.lower_call_read(operator, &mut loans, true, true)?,
                self.lower_call_read(left, &mut loans, true, true)?,
                self.lower_call_read(right, &mut loans, true, true)?,
            ])
        } else {
            None
        };
        self.finish_panic(operand, assertion, &loans)
    }

    pub(super) fn finish_panic(
        &mut self,
        operand: Operand,
        assertion: Option<[Operand; 3]>,
        loans: &[ValueId],
    ) -> Result<(), SirLoweringError> {
        let cleanup = self.new_block(Vec::new());
        self.set_terminator(SemTerminator::Panic {
            message: crate::BoundaryOperand {
                operand,
                decision: crate::BoundaryDecision::Borrow,
            },
            assertion: assertion.map(|values| {
                values.map(|operand| crate::BoundaryOperand {
                    operand,
                    decision: crate::BoundaryDecision::Borrow,
                })
            }),
            cleanup: Edge {
                target: cleanup,
                args: Vec::new(),
            },
        })?;
        self.current = cleanup;
        self.end_call_loans(loans)?;
        self.finish_fault_exit()
    }

    /// Seal the current block with the one function-return cleanup contract.
    /// Both statement returns and Never-typed HIR return expressions use this
    /// path, so a divergent expression cannot manufacture a placeholder SSA
    /// value or continue evaluating sibling operands.
    pub(super) fn lower_function_return(
        &mut self,
        value: Option<&HirExpr>,
        failure: bool,
        return_site: Option<hew_hir::SiteId>,
    ) -> Result<(), SirLoweringError> {
        if self.in_deferred_body() {
            return Err("return and error propagation cannot escape a deferred body".into());
        }
        let mut value = match value {
            Some(expr) if self.ty(&expr.ty) == ResolvedTy::Unit => {
                self.lower_discarded_expr(expr)?;
                None
            }
            Some(expr) => Some(crate::BoundaryOperand {
                operand: Operand {
                    value: lower_initial_value_transfer(
                        self,
                        expr,
                        "return value",
                        OwnedBindingUse::Return,
                    )?,
                },
                decision: crate::BoundaryDecision::Move,
            }),
            None => None,
        };
        if let Some(value) = &mut value {
            value.operand.value = self.coerce_value(
                value.operand.value,
                &self.callable.signature.return_ty.clone(),
                Provenance::Synthesized,
            )?;
        }
        let previous = self.failure_exit;
        self.failure_exit = failure;
        let outcome = self.finish_return_value_at(value, return_site);
        self.failure_exit = previous;
        outcome
    }
}
