//! Builder construction, bindings, control-state, cleanup and loan bookkeeping.

use crate::{SirLoweringError, SirOwnershipError};

use super::{
    lower_initial_value_transfer, projection, require_initial_scalar_read, tasks, BTreeMap,
    BTreeSet, Binding, BindingId, BindingTarget, BlockArg, BlockId, BodySource, Builder,
    CallableInstance, ControlState, Cow, Drain, Edge, HashMap, HirBinding, HirExpr, HirExprKind,
    HirFn, InstanceService, OpId, Operand, OwnKind, OwnedBindingUse, PendingBlock, PlaceId,
    PlaceOrigin, Provenance, ResolvedRef, ResolvedTy, SemCallable, SemFunction, SemOp, SemOpKind,
    SemTerminator, TypeInstanceKey, TypeSubstitution, ValueId,
};

impl<'hir, 'service> Builder<'hir, 'service> {
    #[expect(
        clippy::too_many_lines,
        reason = "constructs the complete body state and binds its checked ABI once"
    )]
    pub(super) fn new(
        function: Cow<'hir, HirFn>,
        callable: SemCallable,
        substitution: TypeSubstitution,
        source: &BodySource,
        service: &'service mut InstanceService<'hir>,
    ) -> Result<Self, SirLoweringError> {
        let source_params = source.parameters(&function)?.to_vec();
        let receiver_count = usize::from(matches!(
            source,
            BodySource::Closure(_) | BodySource::Actor { .. } | BodySource::Session(_)
        ));
        // A stream producer owns the caller's sink as an implicit trailing
        // parameter with no source binding.
        let stream = match source {
            BodySource::Actor { stream, .. } => stream.clone(),
            BodySource::Function
            | BodySource::Closure(_)
            | BodySource::EntryAdapter(_)
            | BodySource::Session(_) => None,
        };
        if source_params.len() + receiver_count + usize::from(stream.is_some())
            != callable.signature.params.len()
        {
            return Err(format!(
                "SIR callable `{}` has {} parameter ABI facts, but its HIR template has {} parameter(s)",
                callable.symbol,
                callable.signature.params.len(),
                source_params.len()
            ).into());
        }
        service.require_signature_shapes(&callable.signature)?;
        let entry = BlockId(0);
        let mut values = u32::try_from(receiver_count).expect("at most one receiver");
        let mut bindings = HashMap::default();
        let params = source_params.iter()
            .zip(callable.signature.params.iter().skip(receiver_count))
            .enumerate()
            .map(|(index, (param, abi))| {
                let ty = substitution.apply(&param.ty);
                if ty != abi.ty {
                    return Err(format!(
                        "SIR callable `{}` parameter {index} has `{}`, but its substituted HIR template has `{}`",
                        callable.symbol,
                        abi.ty.user_facing(),
                        ty.user_facing()
                    ).into());
                }
                let value = ValueId(values);
                values += 1;
                bindings.insert(param.id, BindingTarget::Value(value));
                // The header decides whether the caller retains the obligation
                // or transfers it to this body's normal and fault cleanup.
                let own = OwnKind::of_param(&ty, abi.passing, service.checked_facts.rows())?;
                Ok((
                    BlockArg { value, ty, own },
                    Binding {
                        hir_id: Some(param.id),
                        id: crate::BindingId(u32::try_from(index).map_err(|_| SirLoweringError::from("SIR source binding count exceeds u32".to_string()))?),
                        name: param.name.clone(),
                        span: param.span.clone(),
                        mutable: param.mutable,
                        target: crate::BindingTarget::Value(value),
                        origin: param.origin,
                    },
                ))
            })
            .collect::<Result<Vec<(BlockArg, Binding)>, SirLoweringError>>()?;
        let (mut params, source_bindings): (Vec<BlockArg>, Vec<Binding>) =
            params.into_iter().unzip();
        let stream_sink = stream.map(|element| {
            let sink = BlockArg {
                value: ValueId(values),
                ty: callable.signature.params[callable.signature.params.len() - 1]
                    .ty
                    .clone(),
                own: OwnKind::Owned,
            };
            values += 1;
            let seat = sink.value;
            params.push(sink);
            (seat, element)
        });
        let owned_live = params
            .iter()
            .filter(|param| param.own == OwnKind::Owned)
            .map(|param| (param.value, param.ty.clone()))
            .collect();
        let binding_declarations = source_params
            .iter()
            .enumerate()
            .map(|(index, param)| (param.id, index))
            .collect();
        let body_exit_site = match source {
            BodySource::Closure(expression) => match &expression.kind {
                HirExprKind::Closure { body, .. } => match &body.kind {
                    HirExprKind::Block(block) => block.exit.as_ref().map(|(site, _)| *site),
                    _ => Some(expression.site),
                },
                _ => Some(expression.site),
            },
            _ => function.body.exit.as_ref().map(|(site, _)| *site),
        };
        let mut builder = Self {
            function,
            service,
            callable,
            substitution,
            blocks: vec![PendingBlock::new(entry, Vec::new())],
            current_site: None,
            current_span: None,
            failing_step: None,
            loop_edge_seats: Vec::new(),
            current: entry,
            values,
            ops: 0,
            bindings,
            binding_declarations,
            owned_live,
            live_loans: BTreeSet::new(),
            borrow_parents: HashMap::default(),
            value_sites: HashMap::default(),
            value_authored_sites: HashMap::default(),
            scope_loans: Vec::new(),
            metadata: None,
            scope_loan_floors: vec![0],
            release_groups: vec![super::cleanup::ReleaseGroup::default()],
            binding_loans: Vec::new(),
            ended_loans: rustc_hash::FxHashSet::default(),
            branch_depth: 0,
            scopes: vec![Vec::new()],
            scope_exit_sites: vec![body_exit_site],
            place_scope_sites: HashMap::default(),
            source_bindings,
            params,
            loops: Vec::new(),
            places: Vec::new(),
            capture_places: HashMap::default(),
            session_places: HashMap::default(),
            argument_receiver_loans: Vec::new(),
            pattern_loans: Vec::new(),
            pattern_carriers: rustc_hash::FxHashSet::default(),
            guard_owners: rustc_hash::FxHashSet::default(),
            defers: Vec::new(),
            defer_bodies: Vec::new(),
            recovery_bodies: Vec::new(),
            task_scopes: Vec::new(),
            cleanup_may_fail: false,
            drain: Drain::Idle,
            failure_exit: false,
            deferred_initialized: BTreeSet::new(),
            seats: super::deferred::SeatState::default(),
            state_takes: BTreeMap::new(),
            slot_recovery: Vec::new(),
            indexed_receiver_loans: HashMap::default(),
            scope_parks: BTreeMap::new(),
            stream_sink,
            receiver_seat: None,
            returned_receiver: None,
            cleanup_ladder: super::cleanup::CleanupLadder::default(),
        };
        builder.bind_captures(source)?;
        builder.bind_actor_state(source)?;
        builder.bind_session_places(source)?;
        for parameter in &source_params {
            // Only the discovery pass and declared callable boundaries
            // can need private storage for a borrowed, mutable value.
            if !builder
                .service
                .direct_bodies
                .contains_key(&builder.callable.id)
            {
                builder.bind_private_value_parameter(parameter)?;
            }
            if let BindingTarget::Value(value) = builder.binding_target(parameter.id)? {
                if (parameter.mutable && builder.value_own_kind(value) == Some(OwnKind::None))
                    || builder.value_own_kind(value) == Some(OwnKind::Owned)
                {
                    let target = if parameter.mutable {
                        builder.acquire_local_target(value)?
                    } else {
                        builder.acquire_binding_target(value)?
                    };
                    builder.bindings.insert(parameter.id, target);
                    let declaration = builder.binding_declarations[&parameter.id];
                    builder.source_bindings[declaration].target = target;
                }
            }
            if builder.callable.signature.hands_back_receiver()
                && builder.function.var_self_receiver == Some(parameter.id)
            {
                let BindingTarget::Place(place) = builder.binding_target(parameter.id)? else {
                    return Err("a `var self` receiver must live in a place".into());
                };
                builder.receiver_seat = Some(place);
            }
            builder.declare_in_scope(parameter.id);
        }
        Ok(builder)
    }

    /// Discovery and closures with a declared ABI need a private slot.
    /// Direct bodies already receive their owner or only read the argument.
    pub(super) fn bind_private_value_parameter(
        &mut self,
        parameter: &HirBinding,
    ) -> Result<(), SirLoweringError> {
        if !parameter.mutable || parameter.is_consume {
            return Ok(());
        }
        let ty = self.ty(&parameter.ty);
        if self.service.inferred(&self.callable) && self.service.ordinary(&ty) {
            // A proven read-only parameter needs no loop-carried versions.
            let index = self.binding_declarations[&parameter.id];
            if let BindingTarget::Value(value) = self.binding_target(parameter.id)? {
                if self.value_own_kind(value) == Some(OwnKind::Guaranteed) {
                    self.source_bindings[index].mutable = false;
                }
            }
            return Ok(());
        }
        let BindingTarget::Value(source) = self.binding_target(parameter.id)? else {
            return Ok(());
        };
        if self.value_own_kind(source) != Some(OwnKind::Guaranteed) {
            return Ok(());
        }
        self.service.require_type_facts(&ty)?;
        if self.service.checked_facts.rows()[&hew_types::TypeInstanceKey(ty.clone())].clone
            == hew_types::CloneKind::None
        {
            // Replacements own one parameter-scope slot. The incoming
            // borrow remains the readable value until this path assigns.
            let place = self.allocate_local(ty)?;
            let declaration = self.binding_declarations[&parameter.id];
            self.source_bindings[declaration].target = BindingTarget::Place(place);
            return Ok(());
        }
        let copied = self.emit_typed(
            Provenance::Synthesized,
            &ty,
            SemOpKind::CopyValue {
                source: Operand { value: source },
            },
        )?;
        let target = self.acquire_binding_target(copied)?;
        self.bindings.insert(parameter.id, target);
        let declaration = self.binding_declarations[&parameter.id];
        self.source_bindings[declaration].target = target;
        Ok(())
    }

    pub(super) fn bind_captures(&mut self, source: &BodySource) -> Result<(), SirLoweringError> {
        let BodySource::Closure(expression) = source else {
            return Ok(());
        };
        let HirExprKind::Closure { captures, .. } = &expression.kind else {
            unreachable!()
        };
        let abi = &self.callable.signature.params[0];
        let own = OwnKind::of_param(&abi.ty, abi.passing, self.service.checked_facts.rows())?;
        self.params.insert(
            0,
            BlockArg {
                value: ValueId(0),
                ty: abi.ty.clone(),
                own,
            },
        );
        if own == OwnKind::Owned {
            self.owned_live.insert(ValueId(0), abi.ty.clone());
        }
        for (index, capture) in captures.iter().enumerate() {
            if self.service.metadata_bindings.contains(&capture.binding) {
                self.metadata = Some(capture.binding);
            }
            let field = u32::try_from(index)
                .map_err(|_| SirLoweringError::from("capture count exceeds u32".to_string()))?;
            let place = PlaceId(
                u32::try_from(self.places.len())
                    .map_err(|_| SirLoweringError::from("place count exceeds u32"))?,
            );
            self.places.push(crate::PlaceDecl {
                id: place,
                ty: self.ty(&capture.ty),
                origin: crate::PlaceOrigin::Capture {
                    environment: ValueId(0),
                    field,
                },
            });
            self.capture_places.insert(capture.binding, place);
            self.bindings
                .insert(capture.binding, BindingTarget::Place(place));
            self.source_bindings.push(Binding {
                hir_id: None,
                id: crate::BindingId(u32::try_from(self.source_bindings.len()).map_err(|_| {
                    SirLoweringError::from("binding count exceeds u32".to_string())
                })?),
                name: capture.name.clone(),
                span: expression.span.clone(),
                mutable: capture.access == hew_types::ClosureCaptureAccess::Var,
                target: crate::BindingTarget::Place(place),
                origin: crate::BindingOrigin::Authored,
            });
            let declaration = self.source_bindings.len() - 1;
            self.binding_declarations
                .insert(capture.binding, declaration);
            self.declare_in_scope(capture.binding);
        }
        for capture in captures {
            if capture.consumption == hew_types::ClosureCaptureConsumption::Consumed {
                let value = self.load_capture(capture.binding, Provenance::Synthesized, true)?;
                self.capture_places.remove(&capture.binding);
                let target = self.acquire_binding_target(value)?;
                self.bindings.insert(capture.binding, target);
                let declaration = self.binding_declarations[&capture.binding];
                self.source_bindings[declaration].target = target;
            }
        }
        Ok(())
    }

    fn lower_body(&mut self, source: BodySource) -> Result<(), SirLoweringError> {
        let named_tail = match &source {
            BodySource::Closure(expression) => match &expression.kind {
                HirExprKind::Closure { body, .. } => match &body.kind {
                    HirExprKind::Block(block) => block.tail.as_deref(),
                    _ => Some(body.as_ref()),
                },
                _ => None,
            },
            _ => self.function.body.tail.as_deref(),
        }
        .filter(|tail| matches!(tail.kind, HirExprKind::BindingRef { .. }))
        .map(|tail| tail.site);
        self.enter_task_scope()?;
        self.lower_safepoint(true)?;
        let result = if let Some(&body) = self.service.direct_bodies.get(&self.callable.id) {
            self.lower_passing_adapter(body)?
        } else {
            self.lower_source_body(source)?
        };
        let result = result
            .map(|operand| {
                self.coerce_value(
                    operand.value,
                    &self.callable.signature.return_ty.clone(),
                    Provenance::Synthesized,
                )
                .map(|value| Operand { value })
            })
            .transpose()?;
        if self.is_open() {
            self.finish_return_value(result.map(|operand| crate::BoundaryOperand {
                operand,
                decision: crate::BoundaryDecision::Move,
            }))?;
            // The body returns at its closing brace. A tail that only names a
            // value has no operation of its own, so the return stands for it
            // unless cleanup has already run at the brace.
            if let Some(tail) = named_tail {
                let brace = self.scope_exit_sites.first().copied().flatten();
                let has_code = self.blocks.iter().flat_map(|block| &block.ops).any(|op| {
                    op.provenance == Provenance::Site(tail)
                        || brace.is_some_and(|brace| op.provenance == Provenance::Site(brace))
                            && !matches!(op.kind, SemOpKind::TaskScopeClose { .. })
                });
                if !has_code {
                    // Leaving the body's scope runs before the return.
                    for block in &mut self.blocks {
                        if brace.is_some_and(|brace| {
                            block.terminator_provenance == Provenance::Site(brace)
                        }) && matches!(
                            block.terminator,
                            Some(SemTerminator::Suspend {
                                kind: crate::SuspendKind::Join { .. },
                                ..
                            })
                        ) {
                            block.terminator_provenance = Provenance::Site(tail);
                        }
                    }
                    self.current_block_mut().terminator_provenance = Provenance::Site(tail);
                }
            }
        }
        Ok(())
    }

    pub(super) fn lower(mut self, source: BodySource) -> Result<SemFunction, SirLoweringError> {
        if self.callable.function != self.function.id
            || self.callable.declaration != self.function.declaration
        {
            return Err(
                "SIR callable provenance does not match the HIR function's checked identity"
                    .to_string()
                    .into(),
            );
        }
        if self.function.intrinsic_id.is_some() {
            return Err("floor intrinsic has no checked SIR operation contract"
                .to_string()
                .into());
        }
        match (
            &self.callable.instance,
            self.function.type_params.is_empty(),
        ) {
            (
                CallableInstance::Monomorphic
                | CallableInstance::SupervisorChild { .. }
                | CallableInstance::SupervisorIntensity { .. }
                | CallableInstance::SupervisorSize { .. }
                | CallableInstance::SupervisorMember { .. }
                | CallableInstance::SupervisorBackoff { .. }
                | CallableInstance::SupervisorStopBound { .. }
                | CallableInstance::ActorConstruction { .. },
                true,
            )
            | (CallableInstance::DirectBody { .. }, _) => {}
            (
                CallableInstance::ActorMember { .. }
                | CallableInstance::ActorInterceptEntry { .. }
                | CallableInstance::ActorSupervisorIntercept { .. },
                true,
            ) if matches!(source, BodySource::Actor { .. }) => {}
            (CallableInstance::Closure(_), _) if matches!(source, BodySource::Closure(_)) => {}
            (CallableInstance::EntryAdapter, _)
                if matches!(source, BodySource::EntryAdapter(_)) => {}
            (CallableInstance::Generic(key), false)
                if key.template.declaration == self.function.declaration
                    && key.type_args == self.substitution.args => {}
            _ => return Err(
                "SIR callable instance does not match its HIR template and semantic substitution"
                    .to_string()
                    .into(),
            ),
        }
        if matches!(source, BodySource::Function)
            && self.callable.signature.return_ty != self.ty(&self.function.return_ty)
        {
            return Err(format!(
                "SIR callable `{}` return type `{}` differs from substituted HIR template return `{}`",
                self.callable.symbol,
                self.callable.signature.return_ty.user_facing(),
                self.ty(&self.function.return_ty).user_facing()
            ).into());
        }
        let span = match &source {
            BodySource::Closure(expression) => expression.span.clone(),
            _ => self.function.span.clone(),
        };
        if let Err(error) = self.lower_body(source) {
            // A refusal names the source step that made it.
            return Err(error.at(self.current_span.clone()));
        }
        let blocks = std::mem::take(&mut self.blocks)
            .into_iter()
            .map(PendingBlock::into_sem_block)
            .collect::<Result<Vec<_>, SirLoweringError>>()?;
        let mut function = SemFunction {
            id: self.function.id,
            callable: self.callable.id,
            declaration: self.function.declaration,
            name: self.callable.symbol.clone(),
            span,
            source_origin: self.callable.source_origin.clone(),
            terminal_receiver: self.terminal_linear_receiver(),
            params: self.params,
            return_ty: self.callable.signature.return_ty.clone(),
            entry: BlockId(0),
            blocks,
            places: self.places,
            bindings: self.source_bindings,
        };
        super::deferred::remove_unentered_registrations(&mut function);
        tasks::remove_empty_scopes(&mut function);
        projection::complete_edge_partitions(
            &mut function,
            &self.service.aggregate_shapes,
            self.service.checked_facts.rows(),
        )?;
        Ok(function)
    }

    pub(super) fn lower_source_body(
        &mut self,
        source: BodySource,
    ) -> Result<Option<Operand>, SirLoweringError> {
        match source {
            BodySource::Actor {
                weave: Some(super::ActorWeave::Interface),
                ..
            } => {
                self.set_terminator(SemTerminator::Unreachable)?;
                Ok(None)
            }
            BodySource::Actor {
                actor,
                weave:
                    Some(super::ActorWeave::Entry {
                        handler,
                        interceptor,
                    }),
                ..
            } => {
                self.lower_intercept_entry(actor, handler, interceptor)?;
                Ok(None)
            }
            BodySource::Function | BodySource::Actor { .. } | BodySource::Session(_) => {
                match &self.function {
                    Cow::Borrowed(function) => {
                        let body = &function.body;
                        self.lower_block(body, OwnedBindingUse::Return)
                    }
                    Cow::Owned(function) => {
                        let body = function.body.clone();
                        self.lower_block(&body, OwnedBindingUse::Return)
                    }
                }
            }
            BodySource::EntryAdapter(adapter) => {
                self.lower_entry_adapter(&adapter)?;
                Ok(None)
            }
            BodySource::Closure(expression) => {
                let HirExprKind::Closure { body, ret_ty, .. } = &expression.kind else {
                    unreachable!()
                };
                if self.ty(ret_ty) != self.callable.signature.return_ty {
                    return Err("closure body return differs from its exact signature"
                        .to_string()
                        .into());
                }
                if matches!(self.ty(&body.ty), ResolvedTy::Unit | ResolvedTy::Never) {
                    self.lower_discarded_expr(body)?;
                    return Ok(None);
                }
                // A return or fault can make a checked value tail unreachable.
                // Preserve the block's terminated control flow without asking
                // a divergent body to produce a placeholder return value.
                if let HirExprKind::Block(block) = &body.kind {
                    return self.lower_scoped_block(block, OwnedBindingUse::Return);
                }
                Ok(Some(Operand {
                    value: lower_initial_value_transfer(
                        self,
                        body,
                        "closure body result",
                        OwnedBindingUse::Return,
                    )?,
                }))
            }
        }
    }

    /// Lower one HIR expression in a semantic operand position.
    ///
    /// Only read uses are admitted, but every HIR intent is translated before
    /// a non-read one is rejected, so a source move, borrow or discharge is
    /// never silently weakened into a reusable value.
    pub(super) fn lower_read_operand(
        &mut self,
        expr: &HirExpr,
        context: &str,
    ) -> Result<Operand, SirLoweringError> {
        require_initial_scalar_read(expr.intent)
            .map_err(|reason| SirLoweringError::from(format!("{context}: {reason}")))?;
        Ok(Operand {
            value: self.lower_expr(expr)?,
        })
    }

    /// Reuse a live loan for a probe, including a payload borrowed from
    /// another match. Transfers still need an owning, selected binding.
    pub(super) fn read_bound_loan(
        &mut self,
        binding: BindingId,
        source: ValueId,
        binding_use: OwnedBindingUse,
    ) -> Result<Option<ValueId>, SirLoweringError> {
        if binding_use == OwnedBindingUse::Probe
            && self.value_own_kind(source) == Some(OwnKind::Guaranteed)
        {
            if self.ended_loans.contains(&source) {
                return Err(self.ended_loan_error(binding, None));
            }
            return Ok(Some(source));
        }
        self.require_selected_binding(binding, source)?;
        if self.value_own_kind(source) != Some(OwnKind::Owned) {
            return Err(self.borrowed_transfer(binding, source));
        }
        Ok(None)
    }

    /// Refuse a read of a binding after the collection it borrows from was
    /// taken or changed.
    pub(super) fn ended_loan_error(
        &self,
        binding: BindingId,
        span: impl Into<Option<hew_parser::ast::Span>>,
    ) -> SirLoweringError {
        let declared = &self.source_bindings[self.binding_declarations[&binding]];
        let name = &declared.name;
        let detail = (declared.span.len() == name.len()).then(|| {
            Box::new(crate::SirRefusalDetail {
                step: Some(crate::SirRefusalNote {
                    span: declared.span.clone(),
                    message: format!("`{name}` borrows from the collection here"),
                }),
                help: vec![format!(
                    "read what you need from `{name}` before the collection moves or changes"
                )],
                source: None,
            })
        });
        SirLoweringError::Ownership {
            kind: SirOwnershipError::ConsumeBorrowed,
            message: format!(
                "`{name}` cannot be read once the collection it borrows from has moved or changed"
            ),
            span: span.into(),
            detail,
        }
    }

    /// Refuse a transfer out of a binding that only borrows its value.
    fn borrowed_transfer(&self, binding: BindingId, source: ValueId) -> SirLoweringError {
        let mut binding = binding;
        let mut declared = &self.source_bindings[self.binding_declarations[&binding]];
        // A loop or pattern carries the value under a name the source did not
        // write. Speak of the parameter it came from, if it came from one.
        if declared.origin != crate::BindingOrigin::Authored {
            let parameter = self.source_bindings.iter().find(|candidate| {
                candidate.origin == crate::BindingOrigin::Authored
                    && matches!(candidate.target, crate::BindingTarget::Value(value) if value == source)
                    && self.function.params.iter().any(|param| Some(param.id) == candidate.hir_id)
            });
            if let Some((parameter, id)) = parameter.and_then(|found| Some((found, found.hir_id?)))
            {
                declared = parameter;
                binding = id;
            }
        }
        let subject = if declared.origin == crate::BindingOrigin::Authored {
            format!("`{}`", declared.name)
        } else {
            "the value this pattern takes apart".to_string()
        };
        let detail = self
            .value_ty(source)
            .and_then(|ty| self.borrowed_binding_remedy(binding, source, &ty, None));
        let within = self
            .service
            .checked_facts
            .context()
            .inherited_default(self.function.declaration)
            .map_or_else(String::new, |default| format!(" in {default}"));
        SirLoweringError::Ownership {
            kind: SirOwnershipError::ConsumeBorrowed,
            message: format!(
                "{subject} is borrowed here{within}; a value with no copy operation transfers only from an owning binding"
            ),
            span: None,
            detail,
        }
    }

    /// How to own a borrowed binding's value. A borrowed parameter becomes
    /// owned by declaring it `consume`, and a plain function value can also
    /// promise a copy with `fn[clone]`. Any other borrowed binding names a
    /// value its owner keeps, so the refusal points at where it was borrowed.
    /// `holder` names the closure or generator a capture moves into.
    pub(super) fn borrowed_binding_remedy(
        &self,
        binding: BindingId,
        source: ValueId,
        ty: &ResolvedTy,
        holder: Option<&str>,
    ) -> Option<Box<crate::SirRefusalDetail>> {
        let declared = self
            .binding_declarations
            .get(&binding)
            .and_then(|&declaration| self.source_bindings.get(declaration))?;
        let name = &declared.name;
        if !self.params.iter().any(|param| param.value == source) {
            // A `let` binder spans its own name. A pattern binder records its
            // whole arm, which would not point at the loan.
            if declared.span.len() != name.len() {
                return None;
            }
            return crate::SirRefusalDetail::step(
                declared.span.clone(),
                format!("`{name}` borrows here; its owner keeps the value"),
            );
        }
        let (moved, copied) = holder.map_or_else(
            || {
                (
                    "so this function owns it".to_string(),
                    "so it can be copied".to_string(),
                )
            },
            |holder| {
                (
                    format!("to move it into the {holder}"),
                    format!("so the {holder} can copy it"),
                )
            },
        );
        // Spell the parameter as declared: a generic instance names its type
        // parameter, and only a `Clone` bound on the declaration promises
        // every instance a copy.
        let declared_ty = self
            .function
            .params
            .iter()
            .find(|param| param.id == binding)
            .map_or(ty, |param| &param.ty);
        let mut help = vec![if name == "self" {
            format!("declare the receiver `consume self` {moved}")
        } else {
            format!(
                "declare the parameter `consume {name}: {}` {moved}",
                declared_ty.user_facing()
            )
        }];
        if let ResolvedTy::TypeParam { .. } = declared_ty {
            help.push(format!(
                "or bound the declaration `{}: Clone` {copied}",
                declared_ty.user_facing()
            ));
        } else if let ResolvedTy::Function {
            capabilities,
            params,
            ret,
        } = ty
        {
            let cloneable = ResolvedTy::Function {
                capabilities: hew_types::CallableCapabilities {
                    clone: true,
                    ..*capabilities
                },
                params: params.clone(),
                ret: ret.clone(),
            };
            help.push(format!(
                "or declare it `{name}: {}` {copied}",
                cloneable.user_facing()
            ));
        }
        Some(Box::new(crate::SirRefusalDetail {
            step: None,
            help,
            source: None,
        }))
    }

    /// A match that only probes a copy-less state field reads it through a
    /// loan; the seat keeps its owner and the match ends the loan.
    pub(super) fn probe_state_field(
        &mut self,
        expr: &HirExpr,
        ty: &ResolvedTy,
    ) -> Result<Option<ValueId>, SirLoweringError> {
        let Some(place) = self.expression_projection(expr)? else {
            return Ok(None);
        };
        if !matches!(
            self.places[place.0 as usize].origin,
            crate::PlaceOrigin::ActorState { .. }
        ) {
            return Ok(None);
        }
        let value = self.emit_typed(
            Provenance::Site(expr.site),
            ty,
            SemOpKind::LoadBorrow { place },
        )?;
        self.scope_loans.push(value);
        Ok(Some(value))
    }

    #[expect(
        clippy::too_many_lines,
        reason = "keeps the verified owned-value transfer alternatives in one lowering path"
    )]
    pub(super) fn lower_owned_transfer(
        &mut self,
        expr: &HirExpr,
        binding_use: OwnedBindingUse,
    ) -> Result<ValueId, SirLoweringError> {
        let mut expr = expr;
        while let HirExprKind::SubsumedValue { source } = &expr.kind {
            if self.ty(&source.ty) != self.ty(&expr.ty) {
                return Err("transparent value transfer must preserve its exact type".into());
            }
            expr = source;
        }
        let ty = self.ty(&expr.ty);
        let own = OwnKind::of_ty(&ty, self.service.checked_facts.rows())?;
        if let HirExprKind::FieldAccess { object, field } = &expr.kind {
            if hew_types::actor_protocol::is_interceptor_view(&self.ty(&object.ty), field) {
                let mut loans = Vec::new();
                let value = self.lower_borrowed_read(expr, &mut loans)?.value;
                self.scope_loans.extend(loans);
                return Ok(value);
            }
        }
        let movable_owner = self
            .service
            .checked_facts
            .rows()
            .get(&TypeInstanceKey(ty.clone()))
            .is_some_and(|row| row.clone == hew_types::CloneKind::None);
        if own == OwnKind::Owned {
            let movable = movable_owner;
            if movable {
                if binding_use == OwnedBindingUse::Probe {
                    if let Some(value) = self.probe_state_field(expr, &ty)? {
                        return Ok(value);
                    }
                }
                if let Some(value) = self.lower_consuming_projection(expr)? {
                    return Ok(value);
                }
            }
            if let HirExprKind::BindingRef {
                resolved: ResolvedRef::Binding(binding),
                ..
            } = &expr.kind
            {
                match self.binding_target(*binding)? {
                    BindingTarget::Place(place) => {
                        let ends = match binding_use {
                            OwnedBindingUse::Move => true,
                            OwnedBindingUse::Return => self.defers.is_empty(),
                            OwnedBindingUse::ScopeResult => {
                                self.defers.is_empty()
                                    && self
                                        .scopes
                                        .last()
                                        .is_some_and(|scope| scope.contains(binding))
                            }
                            OwnedBindingUse::Copy | OwnedBindingUse::Probe => false,
                        };
                        let mut take = movable || ends;
                        if take {
                            if let Some((_, field)) = self.capture_field(*binding) {
                                if field.consumption
                                    != hew_types::ClosureCaptureConsumption::Consumed
                                {
                                    if movable {
                                        return Err(SirLoweringError::Ownership {
                                            kind: SirOwnershipError::ConsumeBorrowed,
                                            message: "capture transfer requires consuming access"
                                                .into(),
                                            span: None,
                                            detail: None,
                                        });
                                    }
                                    take = false;
                                }
                            }
                        }
                        take = take && !self.state_field_leaves_as_copy(place, expr)?;
                        let value = self.emit(
                            expr,
                            if take {
                                SemOpKind::LoadTake { place }
                            } else {
                                SemOpKind::LoadCopy { place }
                            },
                        )?;
                        return Ok(value);
                    }
                    BindingTarget::Value(source) => {
                        // A probe only reads a guaranteed binding. Reuse its
                        // loan even when the type would also permit a deep copy.
                        if movable
                            || (binding_use == OwnedBindingUse::Probe
                                && self.value_own_kind(source) == Some(OwnKind::Guaranteed))
                        {
                            if let Some(loan) =
                                self.read_bound_loan(*binding, source, binding_use)?
                            {
                                return Ok(loan);
                            }
                        }
                        return self.emit(
                            expr,
                            SemOpKind::CopyValue {
                                source: Operand { value: source },
                            },
                        );
                    }
                }
            }
        }
        let loan_floor = self.scope_loans.len();
        let source = self.lower_expr_with_binding_use(expr, binding_use)?;
        // A loan of a clone-free value has no owned copy to make: the binding
        // holds the loan and the wall against consuming it is the loan itself.
        if own == OwnKind::Owned
            && !movable_owner
            && self.value_own_kind(source) == Some(OwnKind::Guaranteed)
        {
            let copy = self.emit(
                expr,
                SemOpKind::CopyValue {
                    source: Operand { value: source },
                },
            )?;
            // This snapshot owns its contents. Loans created only to evaluate
            // the read no longer support a live result; keeping them would
            // falsely tie the snapshot to its collection across branches.
            // Loans that existed before this expression still belong to their
            // original binding or enclosing read and remain live.
            self.end_expression_loans(loan_floor)?;
            Ok(copy)
        } else {
            Ok(source)
        }
    }

    pub(super) fn capture_field(
        &self,
        binding: BindingId,
    ) -> Option<(crate::PlaceId, crate::SemCaptureField)> {
        let place = *self.capture_places.get(&binding)?;
        let PlaceOrigin::Capture { field, .. } = self.places.get(place.0 as usize)?.origin else {
            return None;
        };
        let CallableInstance::Closure(id) = self.callable.instance else {
            return None;
        };
        self.service
            .closures
            .get(id.0 as usize)?
            .fields
            .get(field as usize)
            .cloned()
            .map(|field| (place, field))
    }

    /// Refuse to take a value out of a capture the closure must keep for its
    /// next call. The checker refuses this at every instantiation it follows
    /// from a written call; an impl that only an operator or an interpolation
    /// selects is refused here, for the instance being lowered.
    pub(super) fn refuse_repeated_take(
        &self,
        place: crate::PlaceId,
        ty: &ResolvedTy,
    ) -> Result<(), SirLoweringError> {
        let mut root = place;
        let field = loop {
            match self.places.get(root.0 as usize).map(|decl| &decl.origin) {
                Some(PlaceOrigin::Aggregate {
                    base: crate::PlaceBase::Place(parent),
                    ..
                }) => root = *parent,
                Some(PlaceOrigin::Capture { field, .. }) => break *field,
                _ => return Ok(()),
            }
        };
        let CallableInstance::Closure(id) = self.callable.instance else {
            return Ok(());
        };
        let closure = &self.service.closures[id.0 as usize];
        let (_, _, capabilities) = crate::callable_parts(&closure.ty)?;
        if capabilities.call != hew_types::CallableCallMode::Read {
            return Ok(());
        }
        let binding = closure.fields[field as usize].binding;
        let name = self
            .binding_declarations
            .get(&binding)
            .map_or("a capture", |declaration| {
                self.source_bindings[*declaration].name.as_str()
            });
        Err(SirLoweringError::Ownership {
            kind: SirOwnershipError::ConsumeBorrowed,
            message: format!(
                "the closure takes its capture `{name}` each time it runs, but `{ty}` has no \
                 copy; read `{name}` instead of taking it, or declare the closure's type \
                 `fn[once]`"
            ),
            span: None,
            detail: None,
        })
    }

    pub(super) fn load_capture(
        &mut self,
        binding: BindingId,
        provenance: Provenance,
        take: bool,
    ) -> Result<ValueId, SirLoweringError> {
        let (place, field) = self.capture_field(binding).ok_or_else(|| {
            SirLoweringError::from("capture binding has no exact environment field".to_string())
        })?;
        if take && field.consumption != hew_types::ClosureCaptureConsumption::Consumed {
            return Err("capture extraction lacks checker-selected consuming access"
                .to_string()
                .into());
        }
        self.emit_typed(
            provenance,
            &field.ty,
            if take {
                SemOpKind::LoadTake { place }
            } else {
                SemOpKind::LoadCopy { place }
            },
        )
    }

    pub(super) fn lower_closure(
        &mut self,
        expression: &HirExpr,
    ) -> Result<ValueId, SirLoweringError> {
        let HirExprKind::Closure { captures, .. } = &expression.kind else {
            unreachable!()
        };
        let closure =
            self.service
                .request_closure(self.callable.id, expression, &self.substitution)?;
        let mut fields = Vec::with_capacity(captures.len());
        for capture in captures {
            let ty = self.ty(&capture.ty);
            let owned = OwnKind::of_ty(&ty, self.service.checked_facts.rows())? == OwnKind::Owned;
            let take = owned && capture.acquisition == hew_types::ClosureCaptureAcquisition::Move;
            let provenance = Provenance::Site(expression.site);
            let target = self.binding_target(capture.binding)?;
            if self.target_ty(target)? != ty {
                return Err("closure acquisition changes its captured binding type".into());
            }
            let cloneable = self.service.checked_facts.rows()[&TypeInstanceKey(ty.clone())].clone
                != hew_types::CloneKind::None;
            let value = match target {
                BindingTarget::Place(place) => {
                    if take {
                        if let Some((_, field)) = self.capture_field(capture.binding) {
                            if field.consumption != hew_types::ClosureCaptureConsumption::Consumed {
                                return Err("capture extraction lacks consuming access".into());
                            }
                        }
                    }
                    self.emit_typed(
                        provenance,
                        &ty,
                        if take {
                            SemOpKind::LoadTake { place }
                        } else {
                            SemOpKind::LoadCopy { place }
                        },
                    )?
                }
                BindingTarget::Value(source) => {
                    if take && self.value_own_kind(source) == Some(OwnKind::Owned) {
                        source
                    } else if owned {
                        if !cloneable && self.value_own_kind(source) == Some(OwnKind::Guaranteed) {
                            let holder = if self.service.closures[closure.0 as usize]
                                .generator_type
                                .is_some()
                            {
                                "generator"
                            } else {
                                "closure"
                            };
                            let detail = self.borrowed_binding_remedy(
                                capture.binding,
                                source,
                                &ty,
                                Some(holder),
                            );
                            return Err(SirLoweringError::Ownership {
                                kind: SirOwnershipError::ConsumeBorrowed,
                                message: format!(
                                    "capture `{}` is borrowed and has no independent copy; transfer an owned value into the environment",
                                    capture.name,
                                ),
                                span: Some(capture.use_span.clone()),
                                detail,
                            });
                        }
                        self.emit_typed(
                            provenance,
                            &ty,
                            SemOpKind::CopyValue {
                                source: Operand { value: source },
                            },
                        )?
                    } else {
                        source
                    }
                }
            };
            fields.push(Operand { value });
        }
        // Every acquired capture remains a temporary owner while subsequent
        // captures can still fail. The constructor commits them together.
        for field in &fields {
            self.owned_live.remove(&field.value);
        }
        self.emit(expression, SemOpKind::ClosureMake { closure, fields })
    }

    pub(super) fn coerce_value(
        &mut self,
        value: ValueId,
        target: &ResolvedTy,
        provenance: Provenance,
    ) -> Result<ValueId, SirLoweringError> {
        let source = self.value_ty(value).ok_or_else(|| {
            SirLoweringError::from("coercion has no typed source value".to_string())
        })?;
        if crate::call_boundary_types_match(&source, target) {
            return Ok(value);
        }
        if source.can_implicitly_numeric_normalize_to(target) {
            return self.emit_typed(
                provenance,
                target,
                SemOpKind::Cast {
                    value: Operand { value },
                    to: target.clone(),
                },
            );
        }
        if let (ResolvedTy::Tuple(source_fields), ResolvedTy::Tuple(target_fields)) =
            (&source, target)
        {
            if source_fields.len() != target_fields.len() {
                return Err("tuple coercion changes the number of fields".into());
            }
            return self.coerce_tuple(value, &source, target, target_fields, provenance);
        }
        self.service.require_type_facts(target)?;
        let generator = crate::generator_parts(&source).is_some();
        crate::verify_value_coercion(&source, target, self.service.checked_facts.rows())?;
        self.service.register_callable_coercion(&source, target)?;
        self.owned_live.remove(&value);
        self.emit_typed(
            provenance,
            target,
            if generator {
                SemOpKind::GeneratorCoerce {
                    source: Operand { value },
                }
            } else {
                SemOpKind::CallableCoerce {
                    source: Operand { value },
                    specialization: None,
                }
            },
        )
    }

    /// A pattern binding names its probed payload until the arm is selected;
    /// an owning payload transfers exactly once, after every guard has passed.
    pub(super) fn require_selected_binding(
        &self,
        binding: BindingId,
        value: ValueId,
    ) -> Result<(), SirLoweringError> {
        let borrowed = self.value_own_kind(value) == Some(OwnKind::Guaranteed);
        if borrowed
            || self.value_own_kind(value) == Some(OwnKind::Owned)
            || self.argument_receiver_loans.contains(&value)
        {
            let name = &self.source_bindings[self.binding_declarations[&binding]].name;
            if borrowed && !self.guard_owners.contains(&binding) {
                // A loaned payload never becomes an owner, in a guard or in the
                // arm body: the consume wall, not the guard rule, is what it
                // meets.
                if !self.argument_receiver_loans.contains(&value) {
                    return Ok(());
                }
                return Err(self.borrowed_transfer(binding, value));
            }
            return Err(SirLoweringError::Ownership {
                kind: SirOwnershipError::GuardConsume,
                message: format!(
                "match guard consumes pattern binding `{name}`; a guard can only read its bindings"
            ),
                span: None,
                detail: None,
            });
        }
        Ok(())
    }

    /// A value is defined once; `value_sites` records where, so a lookup does
    /// not search the body built so far.
    pub(super) fn value_own_kind(&self, value: ValueId) -> Option<OwnKind> {
        if let Some(param) = self.params.iter().find(|param| param.value == value) {
            return Some(param.own);
        }
        match *self.value_sites.get(&value)? {
            super::ValueSite::Argument(block, index) => {
                Some(self.blocks[block.0 as usize].args[index].own)
            }
            super::ValueSite::Result(block, op, result) => {
                Some(self.blocks[block.0 as usize].ops[op].results[result].own)
            }
            super::ValueSite::Terminator(_) => None,
        }
    }

    /// The authored HIR site where `value` was created, if known.
    pub(super) fn value_provenance_site(&self, value: ValueId) -> Option<hew_hir::SiteId> {
        if let Some(&site) = self.value_authored_sites.get(&value) {
            return Some(site);
        }
        let provenance = match *self.value_sites.get(&value)? {
            super::ValueSite::Result(block, op, _) => {
                &self.blocks[block.0 as usize].ops[op].provenance
            }
            super::ValueSite::Terminator(block) => {
                &self.blocks[block.0 as usize].terminator_provenance
            }
            super::ValueSite::Argument(_, _) => return None,
        };
        match provenance {
            Provenance::Site(site) | Provenance::Pattern(site) => Some(*site),
            Provenance::Derived(sites) => sites.first().copied(),
            Provenance::Synthesized => None,
        }
    }

    pub(super) fn value_ty(&self, value: ValueId) -> Option<ResolvedTy> {
        if let Some(param) = self.params.iter().find(|param| param.value == value) {
            return Some(param.ty.clone());
        }
        match *self.value_sites.get(&value)? {
            super::ValueSite::Argument(block, index) => {
                Some(self.blocks[block.0 as usize].args[index].ty.clone())
            }
            super::ValueSite::Result(block, op, result) => Some(
                self.blocks[block.0 as usize].ops[op].results[result]
                    .ty
                    .clone(),
            ),
            super::ValueSite::Terminator(block) => {
                let mut found = None;
                self.blocks[block.0 as usize]
                    .terminator
                    .as_ref()?
                    .visit_results(|result| {
                        if result.id == value {
                            found = Some(result.ty.clone());
                        }
                    });
                found
            }
        }
    }

    pub(super) fn record_binding_version(
        &mut self,
        binding: BindingId,
        value: ValueId,
    ) -> Result<(), SirLoweringError> {
        let declaration = *self.binding_declarations.get(&binding).ok_or_else(|| {
            SirLoweringError::from(format!(
                "binding `{binding}` has no source declaration in SIR lowering"
            ))
        })?;
        let source = self.source_bindings[declaration].clone();
        self.source_bindings.push(Binding {
            hir_id: source.hir_id,
            id: crate::BindingId(u32::try_from(self.source_bindings.len()).map_err(|_| {
                SirLoweringError::from("SIR source binding count exceeds u32".to_string())
            })?),
            name: source.name,
            span: source.span,
            mutable: source.mutable,
            target: crate::BindingTarget::Value(value),
            origin: source.origin,
        });
        Ok(())
    }

    pub(super) fn bind_source_value(
        &mut self,
        binding: &HirBinding,
        value: ValueId,
    ) -> Result<(), SirLoweringError> {
        if let Some(&place) = self.session_places.get(&binding.id) {
            self.emit_place_operation(
                SemOpKind::StoreInit {
                    place,
                    value: Operand { value },
                },
                Provenance::Synthesized,
            )?;
            self.owned_live.remove(&value);
            return self.bind_source_target(binding, BindingTarget::Place(place));
        }
        if binding.mutable && self.value_own_kind(value) == Some(OwnKind::Guaranteed) {
            // Like an affine borrowed parameter, the incoming loan remains the
            // readable value; only a replacement initializes this local owner.
            let ty = self
                .value_ty(value)
                .ok_or(SirLoweringError::from("borrowed binding has no type"))?;
            let place = self.allocate_local(ty)?;
            self.bind_source_target(binding, BindingTarget::Place(place))?;
            self.bindings
                .insert(binding.id, BindingTarget::Value(value));
            return Ok(());
        }
        let target = if binding.mutable {
            self.acquire_local_target(value)?
        } else {
            self.acquire_binding_target(value)?
        };
        self.bind_source_target(binding, target)
    }

    pub(super) fn bind_source_target(
        &mut self,
        binding: &HirBinding,
        target: BindingTarget,
    ) -> Result<(), SirLoweringError> {
        let declaration = self.source_bindings.len();
        self.source_bindings.push(Binding {
            hir_id: Some(binding.id),
            id: crate::BindingId(
                u32::try_from(declaration)
                    .map_err(|_| SirLoweringError::from("binding count exceeds u32"))?,
            ),
            name: binding.name.clone(),
            span: binding.span.clone(),
            mutable: binding.mutable,
            target,
            origin: binding.origin,
        });
        self.binding_declarations.insert(binding.id, declaration);
        self.bindings.insert(binding.id, target);
        self.declare_in_scope(binding.id);
        Ok(())
    }

    /// The mutable bindings held as SSA values, whose versions meet at a join.
    pub(super) fn mutable_bindings(&self) -> Vec<BindingId> {
        self.mutable_values(false)
    }

    /// The `var` bindings that still read a caller's loan. Replacing one moves
    /// it to its own place, so the loan itself has a single version.
    pub(super) fn borrowed_mutable_bindings(&self) -> Vec<BindingId> {
        self.mutable_values(true)
    }

    fn mutable_values(&self, borrowed: bool) -> Vec<BindingId> {
        let mut bindings = self
            .binding_declarations
            .iter()
            .filter_map(|(binding, &index)| {
                (self.source_bindings[index].mutable
                    && matches!(self.bindings.get(binding), Some(BindingTarget::Value(value))
                        if (self.value_own_kind(*value) == Some(OwnKind::Guaranteed)) == borrowed))
                .then_some(*binding)
            })
            .collect::<Vec<_>>();
        bindings.sort_unstable();
        bindings
    }

    pub(super) fn terminal_linear_receiver(&self) -> Option<ValueId> {
        let receiver = self.function.terminal_receiver?;
        let index = self
            .function
            .params
            .iter()
            .position(|param| param.id == receiver)?;
        let param = self.params.get(index)?;
        (self
            .service
            .checked_facts
            .declaration_marker(&param.ty)
            .ok()
            == Some(hew_types::DeclarationMarker::Linear))
        .then_some(param.value)
    }

    pub(super) fn emit_destroy(&mut self, value: ValueId) -> Result<(), SirLoweringError> {
        self.emit_destroy_at(value, None)
    }

    pub(super) fn emit_destroy_at(
        &mut self,
        value: ValueId,
        site: Option<hew_hir::SiteId>,
    ) -> Result<(), SirLoweringError> {
        self.emit_release_at(
            SemOpKind::DestroyValue {
                value: Operand { value },
            },
            site,
        )
    }

    /// The explicit `abandon(value)`: the value's implicit release.
    pub(super) fn emit_abandon(&mut self, value: ValueId) -> Result<(), SirLoweringError> {
        self.emit_release_at(
            SemOpKind::Abandon {
                value: Operand { value },
            },
            None,
        )
    }

    fn emit_release_at(
        &mut self,
        kind: SemOpKind,
        site: Option<hew_hir::SiteId>,
    ) -> Result<(), SirLoweringError> {
        let (SemOpKind::DestroyValue { value } | SemOpKind::Abandon { value }) = &kind else {
            return Err("a release names the value it consumes".into());
        };
        let value = value.value;
        if let Some(ty) = self.value_ty(value) {
            self.note_release_may_fault(&ty);
        }
        let id = OpId(self.ops);
        self.append_op(SemOp {
            id,
            results: Vec::new(),
            kind,
            provenance: site
                .or(self.current_site)
                .map_or(Provenance::Synthesized, Provenance::Site),
        })?;
        self.ops += 1;
        self.owned_live.remove(&value);
        if self.cleanup_may_fail && self.drain == Drain::Idle {
            self.dispatch_value_cleanup()?;
        }
        Ok(())
    }

    pub(super) fn control_state(&self) -> ControlState {
        ControlState {
            block: self.current,
            source_site: self.current_site,
            bindings: self.bindings.clone(),
            binding_declarations: self.binding_declarations.clone(),
            owned_live: self.owned_live.clone(),
            live_loans: self.live_loans.clone(),
            loans: self.argument_receiver_loans.clone(),
            scopes: self.scopes.clone(),
            scope_exit_sites: self.scope_exit_sites.clone(),
            scope_loans: self.scope_loans.clone(),
            scope_loan_floors: self.scope_loan_floors.clone(),
            release_groups: self.release_groups.clone(),
            ended_loans: self.ended_loans.clone(),
            defers: self.defers.clone(),
            task_scopes: self.task_scopes.clone(),
            cleanup_may_fail: self.cleanup_may_fail,
            drain: self.drain,
            deferred_initialized: self.deferred_initialized.clone(),
            seats: self.seats.clone(),
            slot_recovery: self.slot_recovery.clone(),
        }
    }

    pub(super) fn restore_control_state(&mut self, state: &ControlState) {
        self.current = state.block;
        self.current_site = state.source_site;
        self.bindings.clone_from(&state.bindings);
        self.binding_declarations
            .clone_from(&state.binding_declarations);
        self.owned_live = state.owned_live.clone();
        self.live_loans.clone_from(&state.live_loans);
        self.argument_receiver_loans.clone_from(&state.loans);
        self.scopes.clone_from(&state.scopes);
        self.scope_exit_sites.clone_from(&state.scope_exit_sites);
        self.scope_loans.clone_from(&state.scope_loans);
        self.scope_loan_floors.clone_from(&state.scope_loan_floors);
        self.release_groups.clone_from(&state.release_groups);
        self.ended_loans.clone_from(&state.ended_loans);
        self.defers.clone_from(&state.defers);
        self.task_scopes.clone_from(&state.task_scopes);
        self.cleanup_may_fail = state.cleanup_may_fail;
        self.drain = state.drain;
        self.deferred_initialized
            .clone_from(&state.deferred_initialized);
        self.seats.clone_from(&state.seats);
        self.slot_recovery.clone_from(&state.slot_recovery);
    }

    /// The fault park of a deferred action's cleanup scope. Parks are
    /// numbered per body in the order they are first used.
    pub(super) fn scope_park(&mut self, scope: Option<crate::DeferScopeId>) -> crate::FaultParkId {
        let next = self.next_park();
        *self.scope_parks.entry(scope).or_insert(next)
    }

    fn next_park(&self) -> crate::FaultParkId {
        let used = self.scope_parks.len();
        crate::FaultParkId(u32::try_from(used).expect("fault parks fit in u32"))
    }

    pub(super) fn retain_bindings(
        bindings: &HashMap<BindingId, BindingTarget>,
        retained: &rustc_hash::FxHashSet<BindingId>,
    ) -> HashMap<BindingId, BindingTarget> {
        bindings
            .iter()
            .filter(|(binding, _)| retained.contains(binding))
            .map(|(binding, value)| (*binding, *value))
            .collect()
    }

    /// End the loans opened since `depth`, innermost first.
    pub(super) fn end_loans_since(&mut self, depth: usize) -> Result<(), SirLoweringError> {
        // A continued block's exit has already ended the loans of the matches
        // around it.
        let depth = depth.min(self.argument_receiver_loans.len());
        let loans = self.argument_receiver_loans.split_off(depth);
        self.end_call_loans(&loans)
    }

    pub(super) fn cleanup_match_candidate(
        &mut self,
        root_live: &BTreeMap<ValueId, ResolvedTy>,
        root_loans: usize,
        outer_bindings: &rustc_hash::FxHashSet<BindingId>,
    ) -> Result<(), SirLoweringError> {
        self.cleanup_match_candidate_at(root_live, root_loans, outer_bindings, None)
    }

    pub(super) fn cleanup_match_candidate_at(
        &mut self,
        root_live: &BTreeMap<ValueId, ResolvedTy>,
        root_loans: usize,
        outer_bindings: &rustc_hash::FxHashSet<BindingId>,
        exit_site: Option<hew_hir::SiteId>,
    ) -> Result<(), SirLoweringError> {
        self.end_loans_since(root_loans)?;
        let keep = root_live
            .iter()
            .filter(|(value, _)| self.owned_live.contains_key(value))
            .map(|(value, ty)| (*value, ty.clone()))
            .collect();
        self.destroy_live_since(&keep)?;
        let leaving = self
            .scopes
            .iter()
            .rev()
            .flat_map(|scope| scope.iter().rev())
            .filter(|binding| !outer_bindings.contains(binding))
            .copied()
            .collect::<Vec<_>>();
        for binding in leaving {
            self.end_binding_scope_at(binding, exit_site)?;
        }
        for scope in &mut self.scopes {
            scope.retain(|binding| outer_bindings.contains(binding));
        }
        self.bindings = Self::retain_bindings(&self.bindings, outer_bindings);
        self.binding_declarations
            .retain(|binding, _| outer_bindings.contains(binding));
        if self.cleanup_may_fail && self.drain == Drain::Idle {
            self.dispatch_value_cleanup()?;
        }
        Ok(())
    }

    pub(super) fn merge_control_states(
        &mut self,
        states: Vec<ControlState>,
    ) -> Result<(), SirLoweringError> {
        let Some(first) = states.first() else {
            return Err("control-flow join has no live predecessor"
                .to_string()
                .into());
        };
        if states.len() == 1 {
            self.restore_control_state(first);
            return Ok(());
        }
        let edge_args = vec![Vec::new(); states.len()];
        self.join_control_states(states, Vec::new(), edge_args)
    }

    /// Every predecessor of a join must expose the same declarations and live
    /// temporaries.
    fn check_join_predecessors(&self, states: &[ControlState]) -> Result<(), SirLoweringError> {
        let first = &states[0];
        let keys = first.bindings.keys().copied().collect::<BTreeSet<_>>();
        if states.iter().any(|state| {
            state.bindings.keys().copied().collect::<BTreeSet<_>>() != keys
                || state.binding_declarations != first.binding_declarations
                || state.scopes != first.scopes
        }) {
            return Err("control-flow predecessors expose different lexical declarations".into());
        }
        if states
            .iter()
            .any(|state| state.owned_live != first.owned_live)
        {
            return Err("control-flow predecessors leave different temporary owners live".into());
        }
        if states
            .iter()
            .any(|state| state.deferred_initialized != first.deferred_initialized)
        {
            return Err(
                "control-flow predecessors disagree on which deferred actor fields are initialized"
                    .into(),
            );
        }
        for binding in &keys {
            if states
                .iter()
                .any(|state| matches!(state.bindings[binding], BindingTarget::Place(_)))
                && states
                    .iter()
                    .any(|state| state.bindings[binding] != first.bindings[binding])
            {
                if states.iter().any(|state| {
                    matches!(state.bindings[binding], BindingTarget::Value(value)
                        if self.value_own_kind(value) == Some(OwnKind::Guaranteed))
                }) {
                    let declaration = &self.source_bindings[first.binding_declarations[binding]];
                    return Err(SirLoweringError::Ownership {
                        kind: SirOwnershipError::ConsumeBorrowed,
                        message: format!(
                            "`{}` remains borrowed on an incoming path; assign its owning replacement on every path that reaches the join",
                            declaration.name,
                        ),
                        span: Some(declaration.span.clone()),
                        detail: None,
                    });
                }
                return Err("lexical place identity changed across a control-flow edge".into());
            }
        }
        Ok(())
    }

    pub(super) fn join_control_states(
        &mut self,
        states: Vec<ControlState>,
        mut block_args: Vec<BlockArg>,
        mut edge_args: Vec<Vec<Operand>>,
    ) -> Result<(), SirLoweringError> {
        let first = states.first().ok_or_else(|| {
            SirLoweringError::from("control-flow join has no predecessor".to_string())
        })?;
        if edge_args.len() != states.len() {
            return Err("control-flow join has inconsistent edge metadata".into());
        }
        self.check_join_predecessors(&states)?;
        let seats = super::deferred::SeatState::meet(
            &states
                .iter()
                .map(|state| state.seats.clone())
                .collect::<Vec<_>>(),
        )?;
        let mut joined = first.clone();
        joined.cleanup_may_fail = states.iter().any(|state| state.cleanup_may_fail);
        joined.seats = seats;
        self.binding_declarations
            .clone_from(&first.binding_declarations);
        self.bindings.clone_from(&first.bindings);
        for binding in self.mutable_bindings() {
            let values = states
                .iter()
                .map(|state| match state.bindings[&binding] {
                    BindingTarget::Value(value) => Ok(value),
                    BindingTarget::Place(_) => {
                        Err("scalar join received a place binding".to_string().into())
                    }
                })
                .collect::<Result<Vec<_>, SirLoweringError>>()?;
            let ty = self.value_ty(values[0]).ok_or_else(|| {
                SirLoweringError::from("scalar join value has no type".to_string())
            })?;
            if values.iter().any(|value| {
                self.value_ty(*value).as_ref() != Some(&ty)
                    || self.value_own_kind(*value) == Some(OwnKind::Owned)
            }) {
                return Err("scalar binding join has inconsistent type or ownership".into());
            }
            let own = self.value_own_kind(values[0]).ok_or_else(|| {
                SirLoweringError::from("scalar join has no ownership facts".to_string())
            })?;
            let value = self.fresh_value();
            block_args.push(BlockArg { value, ty, own });
            for (args, value) in edge_args.iter_mut().zip(values) {
                args.push(Operand { value });
            }
            joined.bindings.insert(binding, BindingTarget::Value(value));
            self.record_binding_version(binding, value)?;
        }
        let join = self.new_block(block_args);
        for (state, args) in states.into_iter().zip(edge_args) {
            self.current = state.block;
            self.current_site = state.source_site;
            self.set_terminator(SemTerminator::Goto(Edge { target: join, args }))?;
        }
        joined.block = join;
        self.restore_control_state(&joined);
        Ok(())
    }
}
