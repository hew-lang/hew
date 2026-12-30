//! Call, dyn-dispatch and runtime-operation lowering.

use crate::{SirLoweringError, SirOwnershipError};

use super::{
    collection_type_arguments, dyn_boundary_passing, evaluation_sequence, is_initial_value_type,
    lower_initial_value_transfer, positional_call_target, require_type_facts, BindingTarget,
    BlockArg, Builder, CallResult, CallTarget, CallUnwind, DefId, Edge, FaultHandback, HirExpr,
    HirExprKind, IntentKind, OpId, Operand, OwnKind, OwnedBindingUse, PlaceId, PlaceOrigin,
    PreparedCallee, Provenance, ResolvedRef, ResolvedTy, SemAbiParam, SemCallable, SemCallableKind,
    SemOpKind, SemParamPassing, SemSignature, SemTerminator, TypeInstanceKey, ValueDef, ValueId,
    WritableRoot,
};

enum ReceiverCall {
    Runtime(hew_types::RuntimeCallFamily),
    Direct,
}

impl Builder<'_, '_> {
    /// Finish a flat spine of ordinary value operations from its receiver
    /// outwards. Each step still uses its call contract's argument order,
    /// ownership decisions and failure cleanup; only the Rust call stack goes
    /// away. Borrowed results and receiver mutations retain their ordinary
    /// lowering, because their place/loan continuation is not an owned value.
    #[expect(
        clippy::too_many_lines,
        reason = "one receiver spine preserves call admission, evaluation order and temporary cleanup"
    )]
    pub(super) fn lower_receiver_chain(
        &mut self,
        expr: &HirExpr,
    ) -> Result<Option<ValueId>, SirLoweringError> {
        use hew_types::{RuntimeArgumentEffect as A, RuntimeResultEffect as R};

        let mut chain = Vec::new();
        let mut current = expr;
        loop {
            let (family, args, order) = match &current.kind {
                HirExprKind::Call {
                    target,
                    args,
                    evaluation_order,
                    ..
                } => {
                    if args.is_empty()
                        || (positional_call_target(target) && !evaluation_order.is_empty())
                    {
                        break;
                    }
                    let operation = match target {
                        CallTarget::Runtime(family)
                        | CallTarget::DeclaredRuntime {
                            family,
                            actor_endpoints: None,
                            ..
                        } => ReceiverCall::Runtime(*family),
                        CallTarget::User(declaration) | CallTarget::ImplMethod(declaration) => {
                            let target =
                                self.resolve_direct_user_call(*declaration, current.site)?;
                            if !matches!(
                                target.kind,
                                SemCallableKind::HewDirect | SemCallableKind::HewClosure
                            ) || target.signature.params.len() != args.len()
                                || target.signature.params.first().is_none_or(|param| {
                                    param.passing == SemParamPassing::BorrowMut
                                        || self.ty(&args[0].ty) != param.ty
                                })
                                || matches!(
                                    target.signature.return_ty,
                                    ResolvedTy::Unit | ResolvedTy::Never
                                )
                                // A consumed receiver that a later argument
                                // reads moves after it (§12.11), which the
                                // ordinary argument lowering arranges.
                                || target.signature.params[0].passing
                                    == SemParamPassing::Consume
                                    && args[1..]
                                        .iter()
                                        .any(|arg| Self::may_name_variable_of(&args[0], arg))
                            {
                                break;
                            }
                            ReceiverCall::Direct
                        }
                        CallTarget::Builtin { endpoint } => {
                            let Some(family) =
                                hew_types::RuntimeCallFamily::from_catalog_endpoint(endpoint)
                            else {
                                break;
                            };
                            ReceiverCall::Runtime(family)
                        }
                        _ => break,
                    };
                    (
                        operation,
                        args.iter().collect::<Vec<_>>(),
                        evaluation_order.as_slice(),
                    )
                }
                HirExprKind::RcIntrinsic {
                    op,
                    receiver: Some(receiver),
                    value: None,
                    ..
                } => (
                    ReceiverCall::Runtime(super::shared_handle_family(*op)),
                    vec![receiver.as_ref()],
                    &[][..],
                ),
                _ => break,
            };
            if let ReceiverCall::Runtime(family) = family {
                let row = family.row();
                let Some(contract) = row.contract else { break };
                if args
                    .first()
                    .is_none_or(|receiver| receiver.intent != IntentKind::Read)
                    || row.authority != hew_types::runtime_call::RuntimeAuthority::Value
                    || !matches!(
                        contract.result,
                        R::FreshOwned(_) | R::IndependentValue(_) | R::BitCopy(_)
                    )
                    || contract.arguments.len() != args.len()
                    || !contract
                        .arguments
                        .iter()
                        .all(|arg| matches!(arg.effect, A::Borrow | A::Copy))
                {
                    break;
                }
            }
            if args.is_empty() || evaluation_sequence(order, args.len()).first() != Some(&0) {
                break;
            }
            // `lower_runtime_operation_with_temporaries` tests this slice in
            // place, so do not lower it as a receiver of its own.
            if matches!(family, ReceiverCall::Runtime(family)
                if Self::slice_prefix_test(family, &args).is_some())
            {
                chain.push((current, family, args, order));
                break;
            }
            let receiver = args[0];
            chain.push((current, family, args, order));
            current = receiver;
        }
        if chain.len() < 2 {
            return Ok(None);
        }

        // Lower the innermost call normally, including its receiver's binding
        // or projection semantics. The remaining receivers are independent
        // temporary results rather than places that later arguments can replace.
        let (inner, _, _, _) = chain.pop().expect("nonempty receiver chain");
        let mut value = self.lower_expr(inner)?;
        for (call, family, args, order) in chain.into_iter().rev() {
            let loan_floor = self.scope_loans.len();
            self.current_site = Some(call.site);
            let result = match family {
                ReceiverCall::Runtime(family) => self.lower_runtime_operation_with(
                    call,
                    family,
                    (&args, order),
                    true,
                    &[(0, value)],
                )?,
                ReceiverCall::Direct => self.lower_direct_call_in_scope(
                    call,
                    true,
                    None,
                    &mut Vec::new(),
                    Some((value, &[], None)),
                )?,
            }
            .ok_or_else(|| SirLoweringError::from("receiver call has no result"))?;
            value = self.finish_expression_value(call, result, loan_floor)?;
        }
        Ok(Some(value))
    }

    /// The slice's five arguments and `p`, if a call is
    /// `s[a..b].starts_with(p)` and can read `s` in place: `p` cannot run
    /// code, fault, or change `s`.
    fn slice_prefix_test<'e>(
        family: hew_types::RuntimeCallFamily,
        args: &[&'e HirExpr],
    ) -> Option<[&'e HirExpr; 6]> {
        let (hew_types::RuntimeCallFamily::StringStartsWith, &[slice, prefix]) = (family, args)
        else {
            return None;
        };
        let [text, start, end, inclusive, open_end] = Self::string_slice_range_args(slice)?;
        Self::is_pure_string_operand(prefix)
            .then_some([text, start, end, inclusive, open_end, prefix])
    }

    /// If `expr` is a checker-resolved `StringSliceRange(s, start, end,
    /// inclusive, open_end)` call in standard argument order, return its five
    /// slice arguments.
    pub(super) fn string_slice_range_args(expr: &HirExpr) -> Option<[&HirExpr; 5]> {
        let HirExprKind::Call {
            target: CallTarget::Runtime(hew_types::RuntimeCallFamily::StringSliceRange),
            args,
            evaluation_order,
            ..
        } = &expr.kind
        else {
            return None;
        };
        if !evaluation_order.is_empty() {
            return None;
        }
        let [text, start, end, inclusive, open_end] = args.as_slice() else {
            return None;
        };
        Some([text, start, end, inclusive, open_end])
    }

    /// Whether `expr` can neither run user code, fault, nor mutate or move any
    /// binding: a literal, a constant, or a plain read of a local, parameter,
    /// actor field, capture, or field thereof.
    pub(super) fn is_pure_string_operand(expr: &HirExpr) -> bool {
        if expr.intent != IntentKind::Read {
            return false;
        }
        match &expr.kind {
            HirExprKind::Literal(_) => true,
            HirExprKind::BindingRef { resolved, .. } => {
                matches!(resolved, ResolvedRef::Binding(_) | ResolvedRef::Const(_))
            }
            HirExprKind::FieldAccess { object, .. } => Self::is_pure_string_operand(object),
            HirExprKind::TupleIndex { tuple, .. } => Self::is_pure_string_operand(tuple),
            _ => false,
        }
    }

    /// These expressions cannot write or consume a prior argument's place, so
    /// an earlier argument may be read in place while they run. Arithmetic,
    /// numeric casts and builtin indexed reads may fault; that exits the call
    /// before entry, with the owner and its loan still available for cleanup.
    /// Blocks, calls and mutating methods retain ordinary snapshot or loan
    /// protection because they can replace a prior argument's owner.
    pub(super) fn stable_argument_read(expr: &HirExpr) -> bool {
        hew_parser::stack::ensure_sufficient_stack(|| Self::stable_argument_read_inner(expr))
    }

    /// Whether a later argument leaves an earlier argument's place readable
    /// until entry. An argument the call moves takes its owner away, so an
    /// earlier read of a part of it is evaluated to a value first.
    pub(super) fn stable_later_argument(expr: &HirExpr, moves: bool) -> bool {
        !moves && Self::stable_argument_read(expr)
    }

    /// Whether every later argument leaves the owner `earlier` reads in
    /// place until the call is entered, so `earlier` can stay on loan
    /// instead of being copied first. Each later argument is given with
    /// whether the call moves it.
    ///
    /// A later argument of any shape leaves a local alone when it does not
    /// name it: a callee reaches a caller's local only through an argument,
    /// and a closure holds its own copy of what it captures. The copy stays
    /// for a later argument that names the local, such as `f(v, { v.push(1); 0 })`
    /// or `f(t, take(t))`, where the two values differ.
    pub(super) fn later_arguments_leave<'e>(
        &self,
        earlier: &HirExpr,
        later: impl IntoIterator<Item = (&'e HirExpr, bool)>,
    ) -> Result<bool, SirLoweringError> {
        let root = self.independent_argument_root(earlier)?;
        Ok(later.into_iter().all(|(arg, moves)| {
            Self::stable_later_argument(arg, moves)
                || root.is_some_and(|binding| !Self::may_name_binding(arg, binding))
        }))
    }

    /// The local or parameter an argument reads through a field chain, when
    /// only an expression naming it can change it. Actor state, captures and
    /// loans into another owner can change through calls that never name the
    /// binding, so they have no such root.
    fn independent_argument_root(
        &self,
        expr: &HirExpr,
    ) -> Result<Option<hew_hir::BindingId>, SirLoweringError> {
        let mut expr = expr;
        let binding = loop {
            match &expr.kind {
                HirExprKind::FieldAccess { object, .. }
                | HirExprKind::TupleIndex { tuple: object, .. }
                | HirExprKind::SubsumedValue { source: object } => expr = object,
                HirExprKind::BindingRef {
                    resolved: ResolvedRef::Binding(binding),
                    ..
                } => break *binding,
                _ => return Ok(None),
            }
        };
        let independent = match self.binding_target(binding)? {
            BindingTarget::Place(place) => self
                .places
                .get(place.0 as usize)
                .is_some_and(|place| place.origin == PlaceOrigin::Local),
            BindingTarget::Value(value) => {
                self.value_own_kind(value) == Some(OwnKind::Owned)
                    || self.params.iter().any(|param| param.value == value)
            }
        };
        Ok(independent.then_some(binding))
    }

    /// Whether `expr` may name `binding`. Only plain value forms are looked
    /// into; any other form is assumed to name it.
    fn may_name_binding(expr: &HirExpr, binding: hew_hir::BindingId) -> bool {
        Self::may_use_binding(expr, binding, false)
    }

    /// Whether `expr` may change `binding`: a plain read of it does not, and
    /// any form not looked into is assumed to.
    pub(super) fn may_change_binding(expr: &HirExpr, binding: hew_hir::BindingId) -> bool {
        Self::may_use_binding(expr, binding, true)
    }

    /// With `changes`, a plain read of the binding does not count, while
    /// a move of it does, and so does a method on it that may update its
    /// receiver: a `var self` method, or a builtin collection method such as
    /// `push` or `pop`.
    fn may_use_binding(expr: &HirExpr, binding: hew_hir::BindingId, changes: bool) -> bool {
        hew_parser::stack::ensure_sufficient_stack(|| {
            let names = |expr: &HirExpr| Self::may_use_binding(expr, binding, changes);
            match &expr.kind {
                HirExprKind::Literal(_) | HirExprKind::RegexLiteralRef { .. } => false,
                HirExprKind::BindingRef { resolved, .. } => {
                    *resolved == ResolvedRef::Binding(binding)
                        && (!changes || expr.intent == IntentKind::Consume)
                }
                HirExprKind::VarSelfMethodCall { receiver, .. }
                    if changes && Self::may_use_binding(receiver, binding, false) =>
                {
                    true
                }
                HirExprKind::ResolvedImplCall {
                    receiver,
                    target_family,
                    ..
                } if changes
                    && Self::may_use_binding(receiver, binding, false)
                    && Self::may_update_receiver(target_family.runtime_family()) =>
                {
                    true
                }
                HirExprKind::Call { target, args, .. }
                    if changes
                        && args
                            .first()
                            .is_some_and(|receiver| Self::may_use_binding(receiver, binding, false))
                        && Self::builtin_may_update_receiver(target) =>
                {
                    true
                }
                HirExprKind::FieldAccess { object: child, .. }
                | HirExprKind::TupleIndex { tuple: child, .. }
                | HirExprKind::SubsumedValue { source: child }
                | HirExprKind::Unary { operand: child, .. }
                | HirExprKind::NumericCast { value: child, .. }
                | HirExprKind::SaturatingWidthCast { value: child, .. }
                | HirExprKind::TryWidthCast { value: child, .. }
                | HirExprKind::ArrayRepeat { value: child }
                | HirExprKind::RecordCloneCall { src: child, .. }
                | HirExprKind::CallableSpecialize { source: child, .. } => names(child),
                HirExprKind::Index { container, index }
                | HirExprKind::BorrowedIndex { container, index } => {
                    names(container) || names(index)
                }
                HirExprKind::Binary { first, steps } => {
                    HirExprKind::binary_operands(first, steps).any(names)
                }
                HirExprKind::TupleLiteral { elements } | HirExprKind::ArrayLiteral { elements } => {
                    elements.iter().any(names)
                }
                HirExprKind::Call {
                    callee: receiver,
                    args,
                    ..
                }
                | HirExprKind::CallDynMethod { receiver, args, .. }
                | HirExprKind::VarSelfMethodCall { receiver, args, .. }
                | HirExprKind::ResolvedImplCall { receiver, args, .. } => {
                    names(receiver) || args.iter().any(names)
                }
                HirExprKind::CallTraitMethodStatic { receiver, args, .. } => {
                    matches!(receiver, hew_hir::StaticTraitSelf::Receiver(receiver) if names(receiver))
                        || args.iter().any(names)
                }
                HirExprKind::StructInit { fields, base, .. } => {
                    fields.iter().any(|(_, value)| names(value))
                        || base.as_deref().is_some_and(names)
                }
                HirExprKind::Interpolation { segments } => segments.iter().any(|segment| {
                    matches!(segment, hew_hir::HirInterpolationSegment::Append { value, .. } if names(value))
                }),
                _ => true,
            }
        })
    }

    /// Whether a call to a builtin operation may update its first argument,
    /// the receiver of a method such as `v.pop()`.
    fn builtin_may_update_receiver(target: &CallTarget) -> bool {
        match target {
            CallTarget::Runtime(family) | CallTarget::DeclaredRuntime { family, .. } => {
                Self::may_update_receiver(Some(*family))
            }
            CallTarget::Builtin { endpoint } => Self::may_update_receiver(
                hew_types::RuntimeCallFamily::from_catalog_endpoint(endpoint),
            ),
            CallTarget::RuntimeCollection(family) => {
                Self::may_update_receiver(family.runtime_family())
            }
            _ => false,
        }
    }

    /// Whether a builtin method may update its receiver, the first argument
    /// of its runtime operation. One with no runtime contract is assumed to.
    fn may_update_receiver(family: Option<hew_types::RuntimeCallFamily>) -> bool {
        family
            .and_then(hew_types::RuntimeCallFamily::semantic_contract)
            .is_none_or(|contract| {
                matches!(
                    contract.result,
                    hew_types::RuntimeResultEffect::UpdatedReceiver(_)
                        | hew_types::RuntimeResultEffect::UpdatedReceiverAndValue(_)
                ) || contract.arguments.first().is_some_and(|receiver| {
                    receiver.effect == hew_types::RuntimeArgumentEffect::Move
                })
            })
    }

    /// Whether `arg` may name the variable `variable` names.
    fn may_name_variable_of(variable: &HirExpr, arg: &HirExpr) -> bool {
        matches!(
            &variable.kind,
            HirExprKind::BindingRef {
                resolved: ResolvedRef::Binding(binding),
                ..
            } if Self::may_name_binding(arg, *binding)
        )
    }

    /// Whether a consumed receiver variable moves after the arguments, which
    /// may still read it (§12.11). When an argument may change it, the call
    /// keeps the value it was given, so the receiver moves first.
    fn receiver_moves_last<'e>(
        &self,
        receiver: &HirExpr,
        args: impl IntoIterator<Item = &'e HirExpr>,
    ) -> Result<bool, SirLoweringError> {
        let HirExprKind::BindingRef {
            resolved: ResolvedRef::Binding(binding),
            ..
        } = &receiver.kind
        else {
            return Ok(false);
        };
        // Actor state or a capture may change through a call that never
        // names it, so only a variable no other path reaches moves last.
        Ok(self.independent_argument_root(receiver)? == Some(*binding)
            && !args
                .into_iter()
                .any(|arg| Self::may_change_binding(arg, *binding)))
    }

    fn stable_argument_read_inner(expr: &HirExpr) -> bool {
        match &expr.kind {
            HirExprKind::Literal(_) | HirExprKind::BindingRef { .. } => true,
            HirExprKind::FieldAccess { object, .. } => Self::stable_argument_read(object),
            HirExprKind::TupleIndex { tuple, .. } => Self::stable_argument_read(tuple),
            HirExprKind::SubsumedValue { source, .. } => Self::stable_argument_read(source),
            HirExprKind::Binary { first, steps } => {
                steps.iter().all(|step| step.dispatch.is_none())
                    && HirExprKind::binary_operands(first, steps).all(Self::stable_argument_read)
            }
            HirExprKind::Unary { operand, .. } => Self::stable_argument_read(operand),
            HirExprKind::NumericCast { value, .. }
            | HirExprKind::SaturatingWidthCast { value, .. }
            | HirExprKind::TryWidthCast { value, .. } => Self::stable_argument_read(value),
            HirExprKind::Index { container, index } => {
                Self::stable_argument_read(container) && Self::stable_argument_read(index)
            }
            _ => false,
        }
    }

    /// A call-local projection keeps its immediate parent live. Recursing over
    /// a field chain therefore protects its root without copying intermediate
    /// owning records. Whole-value operands already have the call's borrow
    /// boundary and do not need an additional projection loan.
    pub(super) fn lower_borrowed_read(
        &mut self,
        expr: &HirExpr,
        loans: &mut Vec<ValueId>,
    ) -> Result<Operand, SirLoweringError> {
        self.lower_place_read(expr, loans, false)
    }

    pub(super) fn lower_place_read(
        &mut self,
        expr: &HirExpr,
        loans: &mut Vec<ValueId>,
        exclusive: bool,
    ) -> Result<Operand, SirLoweringError> {
        hew_parser::stack::ensure_sufficient_stack(|| {
            self.lower_place_read_inner(expr, loans, exclusive)
        })
    }

    #[expect(
        clippy::too_many_lines,
        reason = "one borrow boundary covers bindings, projections and computed supervisor roles"
    )]
    fn lower_place_read_inner(
        &mut self,
        expr: &HirExpr,
        loans: &mut Vec<ValueId>,
        exclusive: bool,
    ) -> Result<Operand, SirLoweringError> {
        // Declared child access computes a stable role; it does not borrow a
        // field from the supervisor handle's physical representation.
        if self
            .service
            .module
            .supervisor_child_slots
            .contains_key(&expr.site)
        {
            return self.lower_expr(expr).map(|value| Operand { value });
        }
        if let Some(place) = self.expression_projection(expr)? {
            let owning = OwnKind::of_ty(&self.ty(&expr.ty), self.service.checked_facts.rows())?
                == OwnKind::Owned;
            let kind = if owning || exclusive {
                SemOpKind::LoadBorrow { place }
            } else {
                SemOpKind::LoadCopy { place }
            };
            let value = self.emit(expr, kind)?;
            if owning || exclusive {
                loans.push(value);
            }
            return Ok(Operand { value });
        }
        if let HirExprKind::BindingRef {
            resolved: ResolvedRef::Binding(binding),
            ..
        } = &expr.kind
        {
            if let Some((place, field)) = self.capture_field(*binding) {
                if OwnKind::of_ty(&field.ty, self.service.checked_facts.rows())? == OwnKind::Owned
                    || exclusive
                {
                    let value = self.emit_typed(
                        Provenance::Site(expr.site),
                        &field.ty,
                        SemOpKind::LoadBorrow { place },
                    )?;
                    loans.push(value);
                    return Ok(Operand { value });
                }
                return Ok(Operand {
                    value: self.load_capture(*binding, Provenance::Site(expr.site), false)?,
                });
            }
            if let BindingTarget::Value(value) = self.binding_target(*binding)? {
                if self.ended_loans.contains(&value) {
                    return Err(self.ended_loan_error(*binding, expr.span.clone()));
                }
                return Ok(Operand { value });
            }
        }
        if !exclusive {
            if let Some(family) = self.lent_element_family(expr)? {
                return self.lower_lent_element(expr, family, loans);
            }
        }
        let (object, shape, field) = match &expr.kind {
            HirExprKind::FieldAccess { object, field } => {
                let (shape, field) = self.aggregate_projection_shape(expr, object, field)?;
                (object.as_ref(), shape, field)
            }
            HirExprKind::TupleIndex { tuple, index } => {
                let field = self.tuple_projection_index(expr, tuple, *index)?;
                let ty = self.ty(&tuple.ty);
                if is_initial_value_type(&ty) && !exclusive {
                    return self.lower_expr(expr).map(|value| Operand { value });
                }
                (
                    tuple.as_ref(),
                    self.service.require_aggregate_shape(&ty)?,
                    field,
                )
            }
            HirExprKind::SubsumedValue { source, .. } => {
                if self.ty(&source.ty) != self.ty(&expr.ty) {
                    return Err("transparent borrowed value must preserve its exact type".into());
                }
                return self.lower_place_read(source, loans, exclusive);
            }
            _ if expr.intent == IntentKind::Read => {
                return self.lower_read_operand(expr, "borrowed call argument")
            }
            _ => {
                return Ok(Operand {
                    value: lower_initial_value_transfer(
                        self,
                        expr,
                        "borrowed call argument",
                        OwnedBindingUse::Copy,
                    )?,
                })
            }
        };
        let aggregate = self.lower_place_read(object, loans, exclusive)?;
        let owning = OwnKind::of_ty(&self.ty(&expr.ty), self.service.checked_facts.rows())?
            == OwnKind::Owned;
        let kind = if owning || exclusive {
            SemOpKind::AggregateProjectBorrow {
                shape,
                aggregate,
                field,
            }
        } else {
            SemOpKind::AggregateProjectCopy {
                shape,
                aggregate,
                field,
            }
        };
        let value = self.emit(expr, kind)?;
        if owning || exclusive {
            loans.push(value);
        }
        Ok(Operand { value })
    }

    /// The borrowing read for `a[i]` or `m[k]` read in place from a
    /// variable's collection, when a copy of the element would show: it
    /// runs an authored `Clone`, or the element's holders can be counted,
    /// as an `Rc` inside it is. A field read, or a call that borrows the
    /// element, copies nothing, so no `Clone` runs and no count rises
    /// (§3.4.3). Other elements are lent after lowering, where the copy is
    /// unobservable.
    fn lent_element_family(
        &mut self,
        expr: &HirExpr,
    ) -> Result<Option<hew_types::RuntimeCallFamily>, SirLoweringError> {
        use hew_types::runtime_call::{ArrayValueOp, MapValueOp};
        use hew_types::{BuiltinType, RuntimeCallFamily, VecValueOp};
        let HirExprKind::Index { container, .. } = &expr.kind else {
            return Ok(None);
        };
        // Only a collection a variable holds: a temporary, such as
        // `xs.clone()[0]`, is a copy the program wrote.
        let mut root = container.as_ref();
        loop {
            match &root.kind {
                HirExprKind::FieldAccess { object, .. }
                | HirExprKind::TupleIndex { tuple: object, .. }
                | HirExprKind::Index {
                    container: object, ..
                } => root = object,
                HirExprKind::BindingRef { .. } => break,
                _ => return Ok(None),
            }
        }
        let family = match self.ty(&container.ty) {
            ResolvedTy::Array(..) => RuntimeCallFamily::Array(ArrayValueOp::IndexBorrow),
            ty => match collection_type_arguments(&ty) {
                Some((BuiltinType::Vec, _)) => RuntimeCallFamily::Vector(VecValueOp::IndexBorrow),
                Some((BuiltinType::HashMap, _)) => RuntimeCallFamily::Map(MapValueOp::IndexBorrow),
                _ => return Ok(None),
            },
        };
        let ty = self.ty(&expr.ty);
        self.service.require_type_facts(&ty)?;
        let counted = !crate::ownership::holders_are_silent(
            self.service.checked_facts.rows()[&TypeInstanceKey(ty.clone())].class,
        );
        Ok((counted || self.service.copy_reaches_authored_clone(&ty, &|| false)).then_some(family))
    }

    /// Borrow the element `expr` names. The loan and the collection's loan
    /// end with the caller's `loans`.
    fn lower_lent_element(
        &mut self,
        expr: &HirExpr,
        family: hew_types::RuntimeCallFamily,
        loans: &mut Vec<ValueId>,
    ) -> Result<Operand, SirLoweringError> {
        let HirExprKind::Index { container, index } = &expr.kind else {
            return Err("element loan requires an index read".into());
        };
        let floor = self.scope_loans.len();
        let walk = self
            .walk_collection(index)
            .map(|collection| (0, collection));
        let value = self
            .lower_runtime_operation_with(
                expr,
                family,
                (&[container.as_ref(), index.as_ref()], &[]),
                true,
                walk.as_slice(),
            )?
            .ok_or_else(|| SirLoweringError::from("element loan must produce a value"))?;
        // The loans end with the caller's, and any failure before then ends
        // them as live loans.
        let held = self.scope_loans.split_off(floor);
        self.live_loans.extend(held.iter().copied());
        loans.extend(held);
        Ok(Operand { value })
    }

    /// End the loans a `let` binding holds on `taken`, on a part of it or on
    /// a place holding it, before `taken` is taken or mutated. The take is
    /// past the binding's last use, so the loan ends here; a read of the
    /// binding afterwards is refused by name. A loan of a sibling field is
    /// unaffected.
    pub(super) fn end_binding_loans_on(&mut self, taken: PlaceId) -> Result<(), SirLoweringError> {
        self.end_loans_where(
            |builder, loan| builder.loan_overlaps(loan, taken),
            borrowed_collection_error,
        )
    }

    /// End the binding loans `holds` selects, before what they borrow is
    /// taken, mutated or lent exclusively; a selected loan that must stay
    /// live is refused with `held`.
    fn end_loans_where(
        &mut self,
        holds: impl Fn(&Self, ValueId) -> Result<bool, SirLoweringError>,
        held: fn() -> SirLoweringError,
    ) -> Result<(), SirLoweringError> {
        let mut ending = Vec::new();
        for group in &self.binding_loans {
            if !holds(self, group.loans[0])? {
                continue;
            }
            // A loan its scope already ended is not this take's concern.
            let live: Vec<ValueId> = group
                .loans
                .iter()
                .copied()
                .filter(|loan| !self.ended_loans.contains(loan) && self.scope_loans.contains(loan))
                .collect();
            if live.is_empty() {
                continue;
            }
            // Ending it inside a branch or a loop would leave it live on the
            // sibling path, so a take there meets the loan instead.
            if group.loop_depth != self.loops.len() || group.branch_depth != self.branch_depth {
                return Err(held());
            }
            ending.extend(live);
        }
        if !ending.is_empty() {
            self.end_call_loans(&ending)?;
            self.ended_loans.extend(ending);
        }
        // Any other selected loan is still held: a loop walking the
        // collection, or a read in progress.
        for &loan in &self.scope_loans {
            if !self.ended_loans.contains(&loan) && holds(self, loan)? {
                return Err(held());
            }
        }
        Ok(())
    }

    /// Whether `loan` borrows `place`, a part of it, or a place holding it.
    pub(super) fn loan_overlaps(
        &self,
        mut loan: ValueId,
        place: PlaceId,
    ) -> Result<bool, SirLoweringError> {
        loop {
            match self.borrow_parents.get(&loan).copied() {
                Some(crate::PlaceBase::Value(parent)) => loan = parent,
                Some(crate::PlaceBase::Place(borrowed)) => {
                    return Ok(
                        self.place_within(borrowed, place) || self.place_within(place, borrowed)
                    );
                }
                None => return Ok(self.place_borrow_root(place)? == crate::OwnerRoot::Value(loan)),
            }
        }
    }

    /// Whether a call borrowing the actor state `fields` exclusively, or the
    /// whole owner when `None`, may change what `loan` borrows. A loan of
    /// the whole state meets every such call.
    fn call_reaches_loan(&self, mut loan: ValueId, fields: Option<&[u32]>) -> bool {
        let Some(fields) = fields else {
            return true;
        };
        let field = loop {
            match self.borrow_parents.get(&loan).copied() {
                Some(crate::PlaceBase::Value(parent)) => loan = parent,
                Some(crate::PlaceBase::Place(borrowed)) => break self.state_field(borrowed),
                None => break None,
            }
        };
        field.is_none_or(|field| fields.binary_search(&field).is_ok())
    }

    pub(super) fn end_call_loans(&mut self, loans: &[ValueId]) -> Result<(), SirLoweringError> {
        for &value in loans.iter().rev() {
            // A binding's loan may have ended at its last use already.
            if self.ended_loans.contains(&value) {
                continue;
            }
            self.emit_place_operation(
                SemOpKind::EndBorrow {
                    borrow: Operand { value },
                },
                Provenance::Synthesized,
            )?;
        }
        Ok(())
    }

    /// Capture an earlier value before a later argument can replace its owner.
    /// An affine argument cannot be snapshotted: its loan remains live during
    /// later evaluation, which must not consume or replace the borrowed owner.
    pub(super) fn lower_call_read(
        &mut self,
        expr: &HirExpr,
        loans: &mut Vec<ValueId>,
        later_arguments_are_stable: bool,
        can_borrow_projection: bool,
    ) -> Result<Operand, SirLoweringError> {
        let scope_loan_floor = self.scope_loans.len();
        let call_loan_floor = loans.len();
        let ty = self.ty(&expr.ty);
        self.service.require_type_facts(&ty)?;
        let affine = self.service.checked_facts.rows()[&TypeInstanceKey(ty)].clone
            == hew_types::CloneKind::None
            || self.opaque_projection_owner(expr).is_some();
        // An immutable parameter already borrowed from the caller cannot
        // be displaced by evaluating a later argument.
        let stable_parameter = matches!(&expr.kind, HirExprKind::BindingRef {
            resolved: ResolvedRef::Binding(binding), ..
        } if matches!(self.binding_target(*binding)?, BindingTarget::Value(value)
            if self.params.iter().any(|p| p.value == value && p.own == OwnKind::Guaranteed)));
        let operand = if !later_arguments_are_stable && !affine && !stable_parameter {
            Ok(Operand {
                value: lower_initial_value_transfer(
                    self,
                    expr,
                    "call argument snapshot",
                    OwnedBindingUse::Copy,
                )?,
            })
        } else if can_borrow_projection || affine {
            let mut operand = self.lower_borrowed_read(expr, loans)?;
            if affine && self.value_own_kind(operand.value) == Some(OwnKind::Owned) {
                operand.value = self.emit(
                    expr,
                    SemOpKind::BeginBorrow {
                        owner: operand.clone(),
                    },
                )?;
                loans.push(operand.value);
            }
            Ok(operand)
        } else {
            self.lower_read_operand(expr, "call argument")
        }?;
        // Interior loans created while evaluating an argument belong to this
        // call. An independent return cannot keep them alive in the caller's
        // lexical scope; a borrowed runtime result explicitly promotes the
        // call's loans when it needs them.
        if self.scope_loans.len() > scope_loan_floor {
            let interior = self.scope_loans.split_off(scope_loan_floor);
            // New projected field loans depend on these interior parents.
            loans.splice(call_loan_floor..call_loan_floor, interior);
        }
        Ok(operand)
    }

    pub(super) fn lower_value_comparison(
        &mut self,
        expr: &HirExpr,
        args: [&HirExpr; 2],
        capability: hew_types::ValueCapability,
    ) -> Result<ValueId, SirLoweringError> {
        let ty = self.ty(&args[0].ty);
        if self.ty(&args[1].ty) != ty || self.ty(&expr.ty) != ResolvedTy::Bool {
            return Err("selected comparison requires matching operands and a bool result".into());
        }
        self.service.require_value_capability(&ty, capability)?;
        let mut loans = Vec::new();
        let mut lowered_args = Vec::new();
        let argument_loan_depth = self.argument_receiver_loans.len();
        for (index, arg) in args.iter().enumerate() {
            let loan_floor = loans.len();
            let stable_tail =
                self.later_arguments_leave(arg, args[index + 1..].iter().map(|arg| (*arg, false)))?;
            let operand = self.lower_call_read(arg, &mut loans, stable_tail, true)?;
            lowered_args.push(crate::BoundaryOperand {
                operand,
                decision: crate::BoundaryDecision::Borrow,
            });
            self.argument_receiver_loans
                .extend_from_slice(&loans[loan_floor..]);
        }
        self.argument_receiver_loans.truncate(argument_loan_depth);
        let live_at_call = self.owned_live.clone();
        let raw = self.fresh_value();
        let continuation = self.fresh_value();
        let normal = self.new_block(vec![BlockArg {
            value: continuation,
            ty: ResolvedTy::Bool,
            own: OwnKind::None,
        }]);
        let unwind = self.new_block(Vec::new());
        let id = OpId(self.ops);
        self.ops += 1;
        self.set_terminator(SemTerminator::ValueCall {
            id,
            ty,
            capability,
            args: lowered_args,
            result: CallResult::Value(ValueDef {
                id: raw,
                ty: ResolvedTy::Bool,
                own: OwnKind::None,
            }),
            normal: Edge {
                target: normal,
                args: vec![Operand { value: raw }],
            },
            unwind: CallUnwind::Cleanup(Edge {
                target: unwind,
                args: Vec::new(),
            }),
        })?;
        self.current = unwind;
        self.owned_live = live_at_call.clone();
        self.end_call_loans(&loans)?;
        self.finish_fault_exit()?;
        self.current = normal;
        self.owned_live = live_at_call;
        self.end_call_loans(&loans)?;
        Ok(continuation)
    }

    /// A projected consume needs a verified transfer of the selected field.
    /// Check before evaluating the receiver: ordinary projection lowering is a
    /// copy and must never manufacture an owner for a consuming field call.
    pub(super) fn reject_projected_callable_consume(
        &self,
        callee: &HirExpr,
    ) -> Result<(), SirLoweringError> {
        let mut root = callee;
        let mut projected = false;
        loop {
            root = match &root.kind {
                HirExprKind::SubsumedValue { source } => source,
                HirExprKind::FieldAccess { object, .. } => {
                    projected = true;
                    object
                }
                HirExprKind::TupleIndex { tuple, .. } => {
                    projected = true;
                    tuple
                }
                _ => break,
            };
        }
        if !projected {
            return Ok(());
        }
        if let HirExprKind::BindingRef {
            resolved: ResolvedRef::Binding(binding),
            ..
        } = &root.kind
        {
            if self
                .bindings
                .get(binding)
                .is_some_and(|target| matches!(target, BindingTarget::Value(value) if self.value_own_kind(*value) == Some(OwnKind::Guaranteed)))
            {
                return Err(SirLoweringError::Ownership { kind: SirOwnershipError::ConsumeBorrowed, message: "a borrowed aggregate field cannot be consumed; acquire an owned aggregate and destructure it first".into(), span: None, detail: None });
            }
        }
        Err(SirLoweringError::Ownership { kind: SirOwnershipError::PartialConsume, message: "a live aggregate field cannot be consumed; destructure the aggregate into owning bindings before calling the once field".into(), span: None, detail: None })
    }

    /// A state field the body cannot publish back leaves as a copy, so the seat
    /// keeps its value for the actor's lifetime. A field without a copy cannot
    /// leave that way: every owned transfer of it - a `let`, a consuming
    /// argument, an aggregate field - takes it out of its mutable seat.
    pub(super) fn state_field_leaves_as_copy(
        &mut self,
        place: PlaceId,
        expression: &HirExpr,
    ) -> Result<bool, SirLoweringError> {
        if self.state_field(place).is_none() {
            return Ok(false);
        }
        let ty = self.ty(&expression.ty);
        self.service.require_type_facts(&ty)?;
        if self.has_no_copy(&ty) {
            let read = self.place_name(place);
            self.note_state_take(place, read, &ty, &expression.span);
            return Ok(false);
        }
        Ok(true)
    }

    /// Remember that this body takes `place`, or part of it, out of actor
    /// state at `span`, for a refusal where a path returns without storing a
    /// replacement. `read` names the value taken, of type `ty`.
    pub(super) fn note_state_take(
        &mut self,
        place: PlaceId,
        read: Option<String>,
        ty: &ResolvedTy,
        span: &hew_parser::ast::Span,
    ) {
        if self.state_field(place).is_some() {
            self.state_takes
                .entry(place)
                .or_insert_with(|| super::StateTake {
                    read,
                    ty: ty.clone(),
                    span: span.clone(),
                });
        }
    }

    /// Refuse a return that leaves the actor state at `place` empty: the actor
    /// keeps it for its next message. The checker refuses this where the types
    /// are known, so only an instantiation whose type has no copy gets here.
    pub(super) fn state_hole_error(&mut self, place: PlaceId) -> SirLoweringError {
        let name = self
            .place_name(place)
            .unwrap_or_else(|| "a state field".to_string());
        let taken = self.state_takes.get(&place).cloned();
        let help = taken.as_ref().map(|taken| {
            let read = taken.read.clone().unwrap_or_else(|| name.clone());
            let field = self
                .copied_field(&taken.ty)
                .map_or_else(String::new, |field| format!(", as in `{read}.{field}`,"));
            format!(
                "in this instantiation `{}` has no copy; read `{read}` in place{field} pass it to \
                 a function that borrows it, or re-initialize `{name}` before every exit",
                taken.ty.user_facing()
            )
        });
        SirLoweringError::Ownership {
            kind: SirOwnershipError::UnsettledSeat,
            message: format!(
                "actor state `{name}` is consumed here and is not re-initialized on every exit"
            ),
            span: taken.map(|taken| taken.span),
            detail: help.map(|help| {
                Box::new(crate::SirRefusalDetail {
                    step: None,
                    help: vec![help],
                    source: None,
                })
            }),
        }
    }

    /// The first field of record `ty` this body can read that has a copy.
    fn copied_field(&mut self, ty: &ResolvedTy) -> Option<String> {
        let ResolvedTy::Named { head, .. } = ty else {
            return None;
        };
        let nominal = head.nominal()?;
        let crate::AggregateShapeRef::Record(id) = self.service.require_aggregate_shape(ty).ok()?
        else {
            return None;
        };
        let defs = &self.service.module.defs;
        let accessor = defs.module(self.function.declaration);
        self.service.aggregate_shapes[id.0 as usize]
            .fields
            .iter()
            .find(|field| {
                defs.inaccessible_record_field(nominal, &field.name, accessor)
                    .is_none()
                    && !self.has_no_copy(&field.ty)
            })
            .map(|field| field.name.clone())
    }

    /// Whether a place is a `var self` method's receiver seat or lies beneath
    /// it. Its method hands that seat back when it fails, so the seat must be
    /// whole wherever the method can fail.
    pub(super) fn in_var_self_receiver(&self, place: PlaceId) -> bool {
        let Some(receiver) = self.receiver_seat else {
            return false;
        };
        let mut current = place;
        loop {
            if current == receiver {
                return true;
            }
            match self.places[current.0 as usize].origin {
                PlaceOrigin::Aggregate {
                    base: crate::PlaceBase::Place(base),
                    ..
                } => current = base,
                _ => return false,
            }
        }
    }

    /// Taking a field from an owned temporary transfers its siblings into the
    /// existing cleanup relation. No temporary container remains to own them.
    pub(super) fn lower_consuming_projection(
        &mut self,
        expression: &HirExpr,
    ) -> Result<Option<ValueId>, SirLoweringError> {
        if let Some(place) = self.expression_projection(expression)? {
            if self.state_field_leaves_as_copy(place, expression)? {
                return self
                    .emit(expression, SemOpKind::LoadCopy { place })
                    .map(Some);
            }
            let value = self.emit(expression, SemOpKind::LoadTake { place })?;
            return Ok(Some(value));
        }
        let mut root = expression;
        let mut projections = Vec::new();
        loop {
            let (object, shape, field) = match &root.kind {
                HirExprKind::SubsumedValue { source } => {
                    root = source;
                    continue;
                }
                HirExprKind::FieldAccess { object, field } => {
                    let (shape, field) = self.aggregate_projection_shape(root, object, field)?;
                    (object.as_ref(), shape, field)
                }
                HirExprKind::TupleIndex { tuple, index } => {
                    let field = self.tuple_projection_index(root, tuple, *index)?;
                    let shape = self.service.require_aggregate_shape(&self.ty(&tuple.ty))?;
                    (tuple.as_ref(), shape, field)
                }
                _ => break,
            };
            projections.push((self.ty(&object.ty), shape, field));
            root = object;
        }
        if projections.is_empty() {
            return Ok(None);
        }
        if matches!(root.kind, HirExprKind::BindingRef { .. }) {
            // Local roots need persistent projected-place availability.
            self.reject_projected_callable_consume(expression)?;
        }
        let mut value = self.lower_expr_with_binding_use(root, OwnedBindingUse::Move)?;
        if self.value_own_kind(value) != Some(OwnKind::Owned) {
            return Err(SirLoweringError::Ownership {
                kind: SirOwnershipError::ConsumeBorrowed,
                message: "projected consumption requires an owned aggregate".into(),
                span: None,
                detail: None,
            });
        }
        for (ty, shape, field) in projections.into_iter().rev() {
            let fields =
                self.emit_destructure_value(value, &ty, shape, Provenance::Site(expression.site))?;
            value = fields[usize::try_from(field)
                .map_err(|_| SirLoweringError::from("aggregate field exceeds usize"))?]
            .id;
        }
        Ok(Some(value))
    }

    /// Acquire the callee's owner before evaluating later arguments. Ordinary
    /// values copy when needed; affine values transfer their existing owner.
    /// The acquired value stays live for argument-failure cleanup until entry.
    pub(super) fn lower_consuming_value(
        &mut self,
        argument: &HirExpr,
    ) -> Result<ValueId, SirLoweringError> {
        self.lower_consuming_value_inner(argument)
            .map_err(|error| error.at_transfer(&argument.span))
    }

    fn lower_consuming_value_inner(
        &mut self,
        argument: &HirExpr,
    ) -> Result<ValueId, SirLoweringError> {
        let value = if argument.intent == IntentKind::Discharge {
            // Closing a resource releases its existing obligation rather than
            // acquiring an ordinary value copy for a source call.
            self.require_consuming_capture(argument)?;
            match self.lower_consuming_projection(argument)? {
                Some(value) => value,
                None => self.lower_expr_with_binding_use(argument, OwnedBindingUse::Move)?,
            }
        } else {
            lower_initial_value_transfer(
                self,
                argument,
                "owning call argument",
                OwnedBindingUse::Copy,
            )?
        };
        self.transfer_consuming_value(argument, value)
    }

    fn transfer_consuming_value(
        &mut self,
        argument: &HirExpr,
        value: ValueId,
    ) -> Result<ValueId, SirLoweringError> {
        if self.value_own_kind(value) != Some(OwnKind::Owned) {
            let message = if matches!(argument.kind, HirExprKind::BorrowedIndex { .. }) {
                let ty = self.ty(&argument.ty);
                let mut message = format!(
                    "indexing borrows `{}` from its collection and cannot transfer ownership",
                    ty.user_facing()
                );
                if let Some(shared) = ty.shared_object_alternative() {
                    message = format!("{message}. Use `{shared}` for a copyable element");
                }
                message
            } else {
                "a consuming argument requires an owned value; declare the forwarding parameter consume".into()
            };
            return Err(SirLoweringError::Ownership {
                kind: SirOwnershipError::ConsumeBorrowed,
                message,
                span: None,
                detail: None,
            });
        }
        self.owned_live.remove(&value);
        self.emit(
            argument,
            SemOpKind::Move {
                source: Operand { value },
            },
        )
    }

    pub(super) fn require_consuming_capture(
        &self,
        expression: &HirExpr,
    ) -> Result<(), SirLoweringError> {
        let mut source = expression;
        while let HirExprKind::SubsumedValue { source: inner } = &source.kind {
            source = inner;
        }
        if let HirExprKind::BindingRef {
            resolved: ResolvedRef::Binding(binding),
            ..
        } = &source.kind
        {
            if let Some((_, field)) = self.capture_field(*binding) {
                if field.consumption != hew_types::ClosureCaptureConsumption::Consumed {
                    return Err(SirLoweringError::Ownership {
                        kind: SirOwnershipError::ConsumeBorrowed,
                        message:
                            "consuming a captured argument requires an owning capture transfer"
                                .into(),
                        span: None,
                        detail: None,
                    });
                }
            }
        }
        Ok(())
    }

    /// Erase one owned concrete value into a trait object.
    pub(super) fn lower_dyn_make(
        &mut self,
        expr: &HirExpr,
        value: &HirExpr,
        concrete_type: &ResolvedTy,
    ) -> Result<ValueId, SirLoweringError> {
        let dyn_ty = self.ty(&expr.ty);
        let concrete_ty = self.ty(concrete_type);
        // The generic Iterator implementation takes Generator<Y, R>. Keep
        // the narrower producer evidence through the ownership check, then
        // move that handle to the exact receiver view the vtable expects.
        let boxed_ty = match &concrete_ty {
            ResolvedTy::Generator {
                yields, returns, ..
            } => ResolvedTy::named_builtin(
                hew_types::BuiltinType::Generator,
                vec![(**yields).clone(), (**returns).clone()],
            ),
            _ => concrete_ty.clone(),
        };
        self.service.require_type_facts(&concrete_ty)?;
        let vtable = self.service.request_vtable(
            &expr.ty,
            &dyn_ty,
            &boxed_ty,
            expr.site,
            &self.substitution,
        )?;
        if boxed_ty.generator_parts().is_some()
            && self.service.vtables[vtable.0 as usize]
                .slots
                .iter()
                .any(|slot| self.service.callable_facts.iterator_next_method() == Some(slot.method))
            && !self.service.nonwaiting_generator(value.site)
        {
            return Err("erased generator lacks a synchronous pull proof".into());
        }
        if self.ty(&value.ty) != concrete_ty {
            return Err(format!(
                "erasure input `{}` differs from the checker's concrete type `{}`",
                self.ty(&value.ty).user_facing(),
                concrete_ty.user_facing()
            )
            .into());
        }
        // A trait object's drop slot releases what it holds, so it cannot
        // carry a linear value's obligation to an explicit consuming call.
        if self
            .service
            .checked_facts
            .rows()
            .get(&hew_types::TypeInstanceKey(concrete_ty.clone()))
            .is_some_and(|row| row.class == hew_types::ValueClass::Linear)
        {
            return Err(SirLoweringError::Ownership {
                kind: SirOwnershipError::LinearErasure,
                message: hew_types::linear_erasure_message(&concrete_ty, &dyn_ty),
                span: Some(value.span.clone()),
                detail: None,
            });
        }
        // A bit-copy concrete value carries no obligation to transfer; the
        // box holds its bits and the table's drop slot has nothing to run.
        let source =
            if OwnKind::of_ty(&concrete_ty, self.service.checked_facts.rows())? == OwnKind::Owned {
                let source = self.lower_consuming_value(value)?;
                let source = self.coerce_value(source, &boxed_ty, Provenance::Site(value.site))?;
                self.owned_live.remove(&source);
                source
            } else {
                self.lower_expr(value)?
            };
        self.emit(
            expr,
            SemOpKind::DynMake {
                vtable,
                value: Operand { value: source },
            },
        )
    }

    /// The erased dispatch boundary for one trait method.
    ///
    /// Parameter transfer follows the same rule the implementations were
    /// admitted under, so the verifier can compare this boundary against every
    /// table that erases into the receiver's trait object.
    fn dyn_dispatch_signature(
        &mut self,
        signature: &hew_types::FnSig,
        return_ty: &ResolvedTy,
    ) -> Result<SemSignature, SirLoweringError> {
        let mut params = Vec::with_capacity(signature.params.len());
        for param in &signature.params {
            // The slot supplies the erased type. A closure argument can have
            // a different environment and stronger capabilities at each call.
            let ty = ResolvedTy::from_ty(&param.ty).map_err(|error| {
                SirLoweringError::from(format!("unresolved trait-object parameter: {error:?}"))
            })?;
            let ty = self.ty(&ty);
            self.service.require_type_facts(&ty)?;
            let own = OwnKind::of_ty(&ty, self.service.checked_facts.rows())?;
            params.push(SemAbiParam {
                passing: dyn_boundary_passing(own, param.ownership),
                ty,
                caller_visible_projection: false,
            });
        }
        Ok(SemSignature {
            failure_domain: hew_types::CallableFailureDomain::HewFault,
            params,
            return_ty: return_ty.clone(),
        })
    }

    /// Dispatch one trait method through the receiver's vtable slot.
    pub(super) fn lower_dyn_call(
        &mut self,
        expr: &HirExpr,
        receiver: &HirExpr,
        target: &hew_types::CallTarget,
        args: &[HirExpr],
        evaluation_order: &[usize],
        value_required: bool,
    ) -> Result<Option<ValueId>, SirLoweringError> {
        self.lower_dyn_call_in_scope(
            expr,
            receiver,
            target,
            args,
            evaluation_order,
            value_required,
            None,
            &mut Vec::new(),
        )
    }

    #[allow(
        clippy::too_many_arguments,
        reason = "normal and prepared dispatch share the checked receiver and argument boundary"
    )]
    pub(super) fn lower_dyn_call_in_scope(
        &mut self,
        expr: &HirExpr,
        receiver: &HirExpr,
        target: &hew_types::CallTarget,
        args: &[HirExpr],
        evaluation_order: &[usize],
        value_required: bool,
        scope: Option<crate::TaskScopeId>,
        retained_loans: &mut Vec<ValueId>,
    ) -> Result<Option<ValueId>, SirLoweringError> {
        let hew_types::CallTarget::DynamicVtable { method, slot, .. } = target else {
            return Err("dynamic dispatch carries no checker vtable target"
                .to_string()
                .into());
        };
        let mut loans = Vec::new();
        let return_ty = self.ty(&expr.ty);
        // Receiver access and callback types both come from the checked trait slot.
        let layouts = std::sync::Arc::clone(&self.service.module.trait_object_layouts);
        let layout_slot = layouts
            .get(&receiver.ty)
            .or_else(|| layouts.get(&self.ty(&receiver.ty)))
            .and_then(|layout| layout.slots.get(*slot as usize))
            .ok_or_else(|| {
                SirLoweringError::from(format!(
                    "the checker published no slot {slot} for `{}`",
                    receiver.ty.user_facing()
                ))
            })?;
        let dispatch = self.dyn_dispatch_signature(&layout_slot.signature, &return_ty)?;
        let decision = match layout_slot.receiver {
            hew_types::DynReceiver::Consume => crate::BoundaryDecision::Move,
            hew_types::DynReceiver::BorrowMut => crate::BoundaryDecision::BorrowMut,
            hew_types::DynReceiver::Borrow => crate::BoundaryDecision::Borrow,
        };
        let effect = layout_slot.effect;
        let (receiver, lowered_args) = self.lower_dyn_inputs(
            receiver,
            decision,
            args,
            evaluation_order,
            &dispatch,
            &mut loans,
        )?;
        if let Some(scope) = scope {
            retained_loans.extend(loans);
            return self
                .emit_prepared_call(
                    expr,
                    scope,
                    crate::InvocationCallee::Dyn {
                        receiver,
                        slot: *slot,
                        method: *method,
                    },
                    dispatch,
                    lowered_args,
                    retained_loans,
                )
                .map(Some);
        }
        self.finish_user_call(
            PreparedCallee::Dyn {
                receiver,
                slot: *slot,
                method: *method,
                effect,
                site: Some(expr.site),
            },
            dispatch,
            lowered_args,
            &loans,
            &[],
            value_required,
            None,
        )
    }

    fn lower_dyn_inputs(
        &mut self,
        receiver: &HirExpr,
        decision: crate::BoundaryDecision,
        args: &[HirExpr],
        evaluation_order: &[usize],
        dispatch: &SemSignature,
        loans: &mut Vec<ValueId>,
    ) -> Result<(crate::BoundaryOperand, Vec<crate::BoundaryOperand>), SirLoweringError> {
        let mutable = decision == crate::BoundaryDecision::BorrowMut;
        let (value, lowered_args) = if mutable
            && matches!(
                self.projection_chain(receiver)?.0.kind,
                HirExprKind::Index { .. } | HirExprKind::BorrowedIndex { .. }
            ) {
            // Evaluate each index once, then acquire the current element after
            // argument effects. Its exclusive loan lasts until handback, even
            // when a prepared invocation waits or loses a selection.
            let path = self.resolve_writable_path(receiver)?;
            let mut arguments =
                self.lower_user_arguments(args, evaluation_order, &dispatch.params, loans)?;
            let provenance = Provenance::Site(receiver.site);
            let (owner, writeback) =
                self.acquire_indexed_receiver(path, &mut arguments, loans, &provenance)?;
            let loan = self.emit_typed(
                provenance,
                &self.ty(&receiver.ty),
                SemOpKind::BeginBorrow {
                    owner: Operand { value: owner },
                },
            )?;
            self.indexed_receiver_loans.insert(loan, (owner, writeback));
            loans.push(loan);
            (loan, arguments)
        } else {
            // Consuming an indexed value takes an ordinary owned read. A
            // cloneable element leaves the collection intact, and a loan
            // cannot cross this boundary as an owner. A consumed variable
            // moves after the arguments, which may still read it (§12.11).
            if decision == crate::BoundaryDecision::Move
                && self.receiver_moves_last(receiver, args)?
            {
                let arguments =
                    self.lower_user_arguments(args, evaluation_order, &dispatch.params, loans)?;
                (self.lower_consuming_value(receiver)?, arguments)
            } else {
                let value = if decision == crate::BoundaryDecision::Move {
                    self.lower_consuming_value(receiver)?
                } else {
                    self.lower_place_read(receiver, loans, mutable)?.value
                };
                let arguments =
                    self.lower_user_arguments(args, evaluation_order, &dispatch.params, loans)?;
                (value, arguments)
            }
        };
        Ok((
            crate::BoundaryOperand {
                operand: Operand { value },
                decision,
            },
            lowered_args,
        ))
    }

    /// Direct and indirect user calls share argument capture and both cleanup paths.
    pub(super) fn lower_direct_call(
        &mut self,
        expr: &HirExpr,
        value_required: bool,
    ) -> Result<Option<ValueId>, SirLoweringError> {
        self.lower_direct_call_in_scope(expr, value_required, None, &mut Vec::new(), None)
    }

    pub(super) fn lower_select_call(
        &mut self,
        expr: &HirExpr,
        scope: crate::TaskScopeId,
        loans: &mut Vec<ValueId>,
    ) -> Result<ValueId, SirLoweringError> {
        let result = if let HirExprKind::CallDynMethod {
            receiver,
            target,
            args,
            evaluation_order,
            ..
        } = &expr.kind
        {
            self.lower_dyn_call_in_scope(
                expr,
                receiver,
                target,
                args,
                evaluation_order,
                true,
                Some(scope),
                loans,
            )?
        } else if matches!(expr.kind, HirExprKind::VarSelfMethodCall { .. }) {
            return self.lower_prepared_var_self_call(expr, scope, loans);
        } else if matches!(expr.kind, HirExprKind::CallTraitMethodStatic { .. }) {
            self.lower_static_trait_call_in_scope(expr, true, Some(scope), loans)?
        } else {
            self.lower_direct_call_in_scope(expr, true, Some(scope), loans, None)?
        };
        result.ok_or_else(|| SirLoweringError::from("prepared select call has no task handle"))
    }

    /// Actor-private declarations belong to their concrete instance; all other
    /// direct declarations use ordinary callable admission.
    fn resolve_direct_user_call(
        &mut self,
        declaration: DefId,
        site: hew_hir::SiteId,
    ) -> Result<SemCallable, SirLoweringError> {
        if let SemCallableKind::HewActor(actor) = self.callable.kind {
            let type_args = self
                .service
                .module
                .call_site_type_args
                .get(&site)
                .into_iter()
                .flatten()
                .map(|argument| self.substitution.apply(argument))
                .collect();
            if let Some(method) =
                self.service
                    .request_actor_method(actor, declaration, type_args)?
            {
                return Ok(method);
            }
        }
        self.service
            .resolve_direct_call(declaration, site, &self.substitution)
    }

    #[allow(
        clippy::too_many_lines,
        reason = "one user-call boundary owns evaluation order, receiver transfer and both continuations"
    )]
    pub(super) fn lower_direct_call_in_scope(
        &mut self,
        expr: &HirExpr,
        value_required: bool,
        scope: Option<crate::TaskScopeId>,
        retained_loans: &mut Vec<ValueId>,
        prelowered_receiver: Option<(ValueId, &[ValueId], Option<ValueId>)>,
    ) -> Result<Option<ValueId>, SirLoweringError> {
        let HirExprKind::Call {
            target,
            callee,
            args,
            evaluation_order,
        } = &expr.kind
        else {
            return Err("user-call lowering received a non-call".to_string().into());
        };
        let mut intermediates = Vec::new();
        let mut loans = prelowered_receiver.map_or_else(Vec::new, |(_, loans, _)| loans.to_vec());
        let (callee, signature, actor) = match target {
            CallTarget::User(declaration) | CallTarget::ImplMethod(declaration) => {
                let target = self.resolve_direct_user_call(*declaration, expr.site)?;
                let target = self.service.direct_body(target);
                let actor = match target.kind {
                    SemCallableKind::HewActor(actor) => Some(actor),
                    SemCallableKind::HewDirect | SemCallableKind::HewClosure => None,
                };
                (
                    PreparedCallee::Direct {
                        target: target.id,
                        site: Some(expr.site),
                    },
                    target.signature,
                    actor,
                )
            }
            CallTarget::IndirectFunctionValue => {
                let ty = self.ty(&callee.ty);
                self.service.require_type_facts(&ty)?;
                let (invocation_ty, specialization) =
                    if matches!(ty, ResolvedTy::GenericCallable { .. }) {
                        let arguments = self
                            .service
                            .module
                            .call_site_type_args
                            .get(&expr.site)
                            .ok_or_else(|| {
                                SirLoweringError::from(
                                    "generic callable invocation has no checked type arguments"
                                        .to_string(),
                                )
                            })?
                            .iter()
                            .map(|argument| self.ty(argument))
                            .collect::<Vec<_>>();
                        let invocation = ty.instantiate_callable(&arguments).ok_or_else(|| {
                            SirLoweringError::from(
                                "generic callable arguments disagree with its quantifiers"
                                    .to_string(),
                            )
                        })?;
                        let specialization = self
                            .service
                            .request_callable_specialization(&ty, arguments)?;
                        (invocation, Some(specialization))
                    } else {
                        (ty.clone(), None)
                    };
                let signature = crate::callable_value_signature(
                    &invocation_ty,
                    self.service.checked_facts.rows(),
                )?;
                let (_, _, capabilities) = crate::callable_parts(&ty)?;
                let value = if capabilities.call == hew_types::CallableCallMode::Once {
                    self.lower_consuming_value(callee)?
                } else {
                    self.lower_borrowed_read(callee, &mut loans)?.value
                };
                let decision = match capabilities.call {
                    hew_types::CallableCallMode::Read => crate::BoundaryDecision::Borrow,
                    hew_types::CallableCallMode::Var => crate::BoundaryDecision::BorrowMut,
                    hew_types::CallableCallMode::Once => crate::BoundaryDecision::Move,
                };
                (
                    PreparedCallee::Indirect {
                        receiver: crate::BoundaryOperand {
                            operand: Operand { value },
                            decision,
                        },
                        site: expr.site,
                        specialization,
                    },
                    signature,
                    None,
                )
            }
            _ => {
                return Err(
                    "user-call lowering requires a resolved direct or indirect target"
                        .to_string()
                        .into(),
                )
            }
        };
        let result_ty = self.ty(&expr.ty);
        // An actor method's first parameter is the caller's own state seat.
        let seats = usize::from(actor.is_some());
        let timed = self.service.module.io_timeouts.contains(&expr.site);
        if args.len() + seats != signature.params.len() + usize::from(timed)
            || !crate::call_boundary_types_match(&result_ty, &signature.return_ty)
        {
            let name = match target {
                CallTarget::User(declaration) | CallTarget::ImplMethod(declaration) => {
                    self.service.module.defs.path(*declaration)
                }
                _ => "<function value>",
            };
            return Err(format!(
                "user call to `{name}` differs from its semantic signature: {} arguments, expected {}; result {result_ty:?}, expected {:?}",
                args.len(), signature.params.len(), signature.return_ty
            ).into());
        }
        // The two spellings of a channel half denote one value; the call site's
        // is the one that carries the message type, so the produced value
        // takes it and every downstream shape agrees with the scrutinee.
        let mut signature = signature;
        if signature.return_ty != result_ty {
            signature.return_ty = result_ty.clone();
        }
        // The literal shortcut lowers its receiver from source. A spine has
        // already evaluated that receiver, so retain the ordinary boundary
        // below instead of repeating its effects or storage declarations.
        if scope.is_none()
            && prelowered_receiver.is_none()
            && args.len() == 2
            && matches!(
                args[1].kind,
                HirExprKind::Literal(hew_hir::HirLiteral::String(_))
            )
        {
            if let CallTarget::ImplMethod(declaration) | CallTarget::User(declaration) = target {
                if let Some(role) = self
                    .service
                    .callable_facts
                    .literal_expect_role(*declaration)
                {
                    return self.lower_literal_expect(
                        expr,
                        &callee,
                        &signature,
                        args,
                        role,
                        value_required,
                    );
                }
            }
        }
        // Use the normal argument evaluation order even if the option was
        // written before another named argument. Remove it before invocation.
        let deadline = prelowered_receiver.and_then(|(_, _, deadline)| deadline);
        let (args, evaluation_order) = if deadline.is_some() {
            // The selected receiver and its expiry were evaluated together.
            (&args[..1], &[][..])
        } else {
            (args.as_slice(), evaluation_order.as_slice())
        };
        let timed = timed && deadline.is_none();
        if timed {
            signature.params.push(SemAbiParam {
                ty: ResolvedTy::Duration,
                passing: SemParamPassing::ReadOnly,
                caller_visible_projection: false,
            });
        }
        let mut lowered_args = self.lower_user_arguments_with_prefix(
            args,
            evaluation_order,
            &signature.params[seats..],
            &mut loans,
            prelowered_receiver.map(|(value, _, _)| (0, value)),
        )?;
        let timeout = if timed {
            signature.params.pop();
            Some(
                lowered_args
                    .pop()
                    .ok_or("missing operation timeout")?
                    .operand
                    .value,
            )
        } else {
            None
        };
        if let Some(actor) = actor {
            if self.callable.kind != SemCallableKind::HewActor(actor) {
                return Err("actor method is entered only from its own actor's bodies".into());
            }
            let method_fields = match &callee {
                PreparedCallee::Direct { target, .. } => {
                    self.refuse_unavailable_method_fields(actor, *target)?;
                    self.service.actors[actor.0 as usize]
                        .method_fields
                        .get(target)
                        .cloned()
                }
                _ => None,
            };
            let fields = method_fields.as_deref();
            let state = ValueId(0);
            let root = crate::OwnerRoot::Value(state);
            // The callee mutates the fields it names exclusively, all of
            // state when it names none: arguments read from them travel as
            // independent copies, and no other loan of them outlives the
            // call. A loan of another field stays live across it.
            intermediates = self.snapshot_arguments_reached_by(
                root,
                fields,
                &mut lowered_args,
                &mut loans,
                &Provenance::Site(expr.site),
            )?;
            self.end_loans_where(
                |builder, loan| {
                    Ok(builder.value_borrow_root(loan)? == root
                        && builder.call_reaches_loan(loan, fields))
                },
                borrowed_state_error,
            )?;
            lowered_args.insert(
                0,
                crate::BoundaryOperand {
                    operand: Operand { value: state },
                    decision: crate::BoundaryDecision::BorrowMut,
                },
            );
        }
        if let Some(scope) = scope {
            if actor.is_some() {
                return Err("a prepared ordinary call cannot borrow actor state".into());
            }
            retained_loans.extend(loans);
            let previous = self.enter_io_deadline(timeout)?;
            let task = self.start_prepared_call(
                expr,
                scope,
                callee,
                signature,
                lowered_args,
                retained_loans,
            )?;
            self.leave_io_deadline(previous)?;
            return Ok(Some(task));
        }
        let previous = if let Some(expiry) = deadline {
            self.deadline_call(
                "hew_io_deadline_enter_at",
                Some((expiry, ResolvedTy::I64)),
                ResolvedTy::I64,
            )?
        } else {
            self.enter_io_deadline(timeout)?
        };
        self.finish_call_with_timeout(
            callee,
            signature,
            lowered_args,
            &loans,
            &intermediates,
            value_required,
            None,
            previous,
        )
    }

    fn start_prepared_call(
        &mut self,
        expr: &HirExpr,
        scope: crate::TaskScopeId,
        callee: PreparedCallee,
        signature: SemSignature,
        lowered_args: Vec<crate::BoundaryOperand>,
        loans: &mut Vec<ValueId>,
    ) -> Result<ValueId, SirLoweringError> {
        let callee = match callee {
            PreparedCallee::Direct { target, site } => {
                if let Some(site) = site {
                    self.service
                        .record_checked_call(self.callable.id, site, target);
                }
                crate::InvocationCallee::Direct(target)
            }
            PreparedCallee::Indirect {
                receiver,
                specialization,
                ..
            } => crate::InvocationCallee::Indirect {
                receiver,
                specialization,
            },
            PreparedCallee::Dyn { .. } => {
                return Err("prepared dyn call has no invocation adapter".into())
            }
        };
        self.emit_prepared_call(expr, scope, callee, signature, lowered_args, loans)
    }

    pub(super) fn emit_prepared_call(
        &mut self,
        expr: &HirExpr,
        scope: crate::TaskScopeId,
        mut callee: crate::InvocationCallee,
        signature: SemSignature,
        mut lowered_args: Vec<crate::BoundaryOperand>,
        loans: &mut Vec<ValueId>,
    ) -> Result<ValueId, SirLoweringError> {
        let task_ty = ResolvedTy::Task(Box::new(signature.return_ty.clone()));
        self.service.require_type_facts(&task_ty)?;
        for argument in callee.receiver_mut().into_iter().chain(&mut lowered_args) {
            if self
                .indexed_receiver_loans
                .contains_key(&argument.operand.value)
            {
                continue;
            }
            if matches!(
                argument.decision,
                crate::BoundaryDecision::Borrow | crate::BoundaryDecision::BorrowMut
            ) {
                let ty = self
                    .value_ty(argument.operand.value)
                    .ok_or(SirLoweringError::from(
                        "prepared input lacks its checked type",
                    ))?;
                let loan = self.emit_typed(
                    Provenance::Site(expr.site),
                    &ty,
                    SemOpKind::BeginBorrow {
                        owner: argument.operand.clone(),
                    },
                )?;
                argument.operand.value = loan;
                loans.push(loan);
            }
        }
        for argument in &lowered_args {
            if argument.decision == crate::BoundaryDecision::Move {
                self.owned_live.remove(&argument.operand.value);
            }
        }
        if let Some(receiver) = callee.receiver() {
            if receiver.decision == crate::BoundaryDecision::Move {
                self.owned_live.remove(&receiver.operand.value);
            }
        }
        let task = self.emit_typed(
            Provenance::Site(expr.site),
            &task_ty,
            SemOpKind::TaskInvoke {
                scope,
                callee,
                args: lowered_args,
                signature,
            },
        )?;
        Ok(task)
    }

    /// Specializing a bound with an erased type preserves the trait method's
    /// identity. Only the vtable knows the concrete implementation.
    pub(super) fn instantiated_dyn_target(
        &self,
        receiver: &ResolvedTy,
        target: &CallTarget,
    ) -> Result<Option<CallTarget>, SirLoweringError> {
        let CallTarget::StaticTraitMethod {
            declaring_trait,
            method,
        } = *target
        else {
            return Ok(None);
        };
        let ty = self.ty(receiver);
        if !matches!(ty, ResolvedTy::TraitObject { .. }) {
            return Ok(None);
        }
        let slot = self
            .service
            .module
            .trait_object_layouts
            .get(&ty)
            .and_then(|layout| layout.slot_of(method))
            .ok_or_else(|| {
                SirLoweringError::from(format!(
                    "no vtable slot for `{}` on `{}`",
                    self.service.module.defs.path(method),
                    ty.user_facing()
                ))
            })?;
        Ok(Some(CallTarget::DynamicVtable {
            declaring_trait,
            method,
            slot,
        }))
    }

    /// Clone a value whose type has no copy of its own, such as one that holds
    /// a closure, by calling the `Clone` its author wrote. A type with a copy
    /// runs that `Clone` as part of the copy.
    pub(super) fn lower_authored_clone(
        &mut self,
        expr: &HirExpr,
        source: &HirExpr,
    ) -> Result<Option<ValueId>, SirLoweringError> {
        let ty = self.ty(&expr.ty);
        if self
            .service
            .checked_facts
            .require(&ty)
            .map_err(|error| SirLoweringError::from(error.to_string()))?
            .clone
            != hew_types::CloneKind::None
        {
            return Ok(None);
        }
        let Some(id) = self.service.authored_clone(&ty)? else {
            return Ok(None);
        };
        self.service.request_body(id);
        let callee = self.service.table.callables[id.0 as usize].clone();
        let callee = self.service.direct_body(callee);
        let signature = callee.signature.clone();
        let mut loans = Vec::new();
        let args = self.lower_user_arguments(
            std::slice::from_ref(source),
            &[],
            &signature.params,
            &mut loans,
        )?;
        self.finish_user_call(
            PreparedCallee::Direct {
                target: callee.id,
                site: Some(expr.site),
            },
            signature,
            args,
            &loans,
            &[],
            true,
            None,
        )
    }

    /// Lower a trait-method call reached through a where-clause bound.
    ///
    /// Once the implementation is selected the receiver is simply its first
    /// parameter, so the call enters the same argument transfer and call
    /// boundary as any other direct call.
    pub(super) fn lower_static_trait_call(
        &mut self,
        expr: &HirExpr,
        value_required: bool,
    ) -> Result<Option<ValueId>, SirLoweringError> {
        self.lower_static_trait_call_in_scope(expr, value_required, None, &mut Vec::new())
    }

    /// The order a static trait call evaluates its receiver and arguments
    /// in. A receiver variable that the call consumes moves after the
    /// arguments, which may still read it (§12.11).
    fn static_receiver_order(
        &self,
        arguments: &[HirExpr],
        receiver_offset: usize,
        receiver_passing: Option<SemParamPassing>,
        evaluation_order: &[usize],
    ) -> Result<Vec<usize>, SirLoweringError> {
        let receiver_moves_last = receiver_offset == 1
            && receiver_passing == Some(SemParamPassing::Consume)
            && self.receiver_moves_last(&arguments[0], &arguments[1..])?;
        if receiver_moves_last {
            let tail: Vec<usize> = if evaluation_order.is_empty() {
                (1..arguments.len()).collect()
            } else {
                evaluation_order.iter().map(|index| index + 1).collect()
            };
            Ok(tail.into_iter().chain(std::iter::once(0)).collect())
        } else if evaluation_order.is_empty() || receiver_offset == 0 {
            Ok(evaluation_order.to_vec())
        } else {
            Ok(std::iter::once(0)
                .chain(evaluation_order.iter().map(|index| index + 1))
                .collect())
        }
    }

    fn lower_static_trait_call_in_scope(
        &mut self,
        expr: &HirExpr,
        value_required: bool,
        scope: Option<crate::TaskScopeId>,
        retained_loans: &mut Vec<ValueId>,
    ) -> Result<Option<ValueId>, SirLoweringError> {
        let HirExprKind::CallTraitMethodStatic {
            receiver,
            trait_args,
            target,
            args,
            evaluation_order,
            ..
        } = &expr.kind
        else {
            return Err("static trait call lowering received a non-call".into());
        };
        let CallTarget::StaticTraitMethod {
            declaring_trait,
            method,
        } = target
        else {
            return Err("static trait call requires a checker-selected trait method".into());
        };
        if let Some(object) = receiver.receiver() {
            if let Some(dynamic) = self.instantiated_dyn_target(receiver.self_ty(), target)? {
                return self.lower_dyn_call_in_scope(
                    expr,
                    object,
                    &dynamic,
                    args,
                    evaluation_order,
                    value_required,
                    scope,
                    retained_loans,
                );
            }
        }
        let self_ty = self.ty(receiver.self_ty());
        let trait_args: Vec<ResolvedTy> = trait_args.iter().map(|arg| self.ty(arg)).collect();
        let callee = self.service.resolve_static_trait_call(
            *declaring_trait,
            *method,
            &self_ty,
            &trait_args,
            expr.site,
            &self.substitution,
        )?;
        let callee = self.service.direct_body(callee);
        let signature = callee.signature.clone();
        let result_ty = self.ty(&expr.ty);
        let leading = receiver.receiver().cloned();
        let receiver_offset = usize::from(leading.is_some());
        let arguments: Vec<HirExpr> = leading.into_iter().chain(args.iter().cloned()).collect();
        if arguments.len() != signature.params.len() || result_ty != signature.return_ty {
            return Err(format!(
                "static trait call to `{}` differs from its semantic signature: {} arguments, expected {}; result {result_ty:?}, expected {:?}",
                self.service.module.defs.path(callee.declaration),
                arguments.len(),
                signature.params.len(),
                signature.return_ty
            ).into());
        }
        let mut loans = Vec::new();
        let evaluation_order = self.static_receiver_order(
            &arguments,
            receiver_offset,
            signature.params.first().map(|param| param.passing),
            evaluation_order,
        )?;
        let lowered_args = self.lower_user_arguments(
            &arguments,
            &evaluation_order,
            &signature.params,
            &mut loans,
        )?;
        if let Some(scope) = scope {
            retained_loans.extend(loans);
            return self
                .start_prepared_call(
                    expr,
                    scope,
                    PreparedCallee::Direct {
                        target: callee.id,
                        site: Some(expr.site),
                    },
                    signature,
                    lowered_args,
                    retained_loans,
                )
                .map(Some);
        }
        self.finish_user_call(
            PreparedCallee::Direct {
                target: callee.id,
                site: Some(expr.site),
            },
            signature,
            lowered_args,
            &loans,
            &[],
            value_required,
            None,
        )
    }

    /// A literal diagnostic has no authored effects. Construct it only in the
    /// failing variant; the selected stdlib body still owns panic formatting.
    fn lower_literal_expect(
        &mut self,
        expr: &HirExpr,
        callee: &PreparedCallee,
        signature: &SemSignature,
        args: &[HirExpr],
        success: crate::RuntimeVariantRole,
        value_required: bool,
    ) -> Result<Option<ValueId>, SirLoweringError> {
        let PreparedCallee::Direct { target, site } = callee else {
            return Err("canonical expect must name a direct callable".into());
        };
        let mut receiver_loans = Vec::new();
        let receiver_argument = self.lower_user_arguments(
            &args[..1],
            &[],
            &signature.params[..1],
            &mut receiver_loans,
        )?;
        let receiver = receiver_argument[0].operand.value;
        let receiver_decision = receiver_argument[0].decision;
        let receiver_ty = self.ty(&args[0].ty);
        let shape = self.service.require_variant_shape(&receiver_ty)?;
        let descriptor = self.service.variant_shapes[shape.0 as usize].clone();
        let success = descriptor
            .runtime_tags
            .iter()
            .find_map(|(role, variant)| (*role == success).then_some(*variant))
            .ok_or_else(|| SirLoweringError::from("canonical expect lacks its success variant"))?;
        let entry = self.control_state();
        let branches = self.emit_variant_switch(shape, &descriptor, receiver)?;
        let mut exits = Vec::new();
        for branch in branches {
            self.restore_control_state(&entry);
            self.current = branch.block;
            self.owned_live = branch.owned_live;
            let result = if branch.variant == success {
                let [field] = branch.fields.as_slice() else {
                    return Err("canonical expect success must have one payload".into());
                };
                if self.ty(&expr.ty) == ResolvedTy::Unit {
                    None
                } else {
                    Some(field.value)
                }
            } else {
                let receiver =
                    self.emit_variant_make(shape, branch.variant, &receiver_ty, &branch.fields)?;
                // This path alone evaluates the reason, so its temporaries
                // end before the paths rejoin.
                let mut path_floor = self.owned_live.clone();
                let mut loans = Vec::new();
                let mut arguments =
                    self.lower_user_arguments(&args[1..], &[], &signature.params[1..], &mut loans)?;
                arguments.insert(
                    0,
                    crate::BoundaryOperand {
                        operand: Operand { value: receiver },
                        decision: receiver_decision,
                    },
                );
                let result = self.finish_user_call(
                    PreparedCallee::Direct {
                        target: *target,
                        site: *site,
                    },
                    signature.clone(),
                    arguments,
                    &loans,
                    &[],
                    value_required,
                    None,
                )?;
                if let Some(result) = result {
                    if let Some(ty) = self.owned_live.get(&result) {
                        path_floor.insert(result, ty.clone());
                    }
                }
                if self.is_open() {
                    self.destroy_live_since(&path_floor)?;
                }
                result
            };
            self.end_call_loans(&receiver_loans)?;
            if let Some(result) = result {
                self.owned_live.remove(&result);
            }
            exits.push(super::MatchExit {
                state: self.control_state(),
                result: result.map(|value| Operand { value }),
            });
        }
        self.merge_match_exits(exits, &self.ty(&expr.ty))
    }

    /// Capture arguments in their evaluation order while keeping earlier
    /// consumed values live until the call, and pass them in parameter order.
    pub(super) fn lower_user_arguments(
        &mut self,
        args: &[HirExpr],
        evaluation_order: &[usize],
        params: &[SemAbiParam],
        loans: &mut Vec<ValueId>,
    ) -> Result<Vec<crate::BoundaryOperand>, SirLoweringError> {
        self.lower_user_arguments_with_prefix(args, evaluation_order, params, loans, None)
    }

    #[expect(
        clippy::too_many_lines,
        reason = "one argument boundary owns receiver transfer, coercions and loan tracking"
    )]
    pub(super) fn lower_user_arguments_with_prefix(
        &mut self,
        args: &[HirExpr],
        evaluation_order: &[usize],
        params: &[SemAbiParam],
        loans: &mut Vec<ValueId>,
        prelowered: Option<(usize, ValueId)>,
    ) -> Result<Vec<crate::BoundaryOperand>, SirLoweringError> {
        if args.len() != params.len() {
            return Err("call arguments differ from the callee's parameters".into());
        }
        let receiver_loan_depth = self.argument_receiver_loans.len();
        self.argument_receiver_loans.extend(loans.iter().copied());
        let mut order = evaluation_sequence(evaluation_order, args.len());
        // A variable the call consumes moves after the arguments that read
        // it (§12.11), whether `consume` is declared or inferred.
        let mut moved_last = Vec::new();
        let others = |index: usize| {
            args.iter()
                .enumerate()
                .filter(move |(other, _)| *other != index)
                .map(|(_, arg)| arg)
        };
        let movable = (0..args.len())
            .map(|index| self.receiver_moves_last(&args[index], others(index)))
            .collect::<Result<Vec<_>, _>>()?;
        order.retain(|&index| {
            let last = params[index].passing == SemParamPassing::Consume
                && prelowered.is_none_or(|(slot, _)| slot != index)
                && movable[index]
                && others(index).any(|arg| Self::may_name_variable_of(&args[index], arg));
            if last {
                moved_last.push(index);
            }
            !last
        });
        order.extend(moved_last);
        let mut lowered_args = vec![None; args.len()];
        for (position, &index) in order.iter().enumerate() {
            let (arg, expected) = (&args[index], &params[index]);
            let loan_floor = loans.len();
            let stable_tail = self.later_arguments_leave(
                arg,
                order[position + 1..].iter().map(|&later| {
                    (
                        &args[later],
                        params[later].passing == SemParamPassing::Consume,
                    )
                }),
            )?;
            let operand = if let Some((_, value)) = prelowered.filter(|(slot, _)| *slot == index) {
                if self.value_ty(value).as_ref() != Some(&expected.ty) {
                    return Err("prelowered argument differs from its parameter type".into());
                }
                if expected.passing == SemParamPassing::Consume {
                    // An inferred owning operator can take a chain prefix,
                    // but a displaced slot still needs its owner on failure.
                    let value = if self
                        .slot_recovery
                        .last()
                        .is_some_and(|(leaf, _)| *leaf == value)
                    {
                        self.emit(
                            arg,
                            SemOpKind::CopyValue {
                                source: Operand { value },
                            },
                        )?
                    } else {
                        value
                    };
                    Operand {
                        value: self.transfer_consuming_value(arg, value)?,
                    }
                } else {
                    self.service.require_type_facts(&expected.ty)?;
                    let affine = self.service.checked_facts.rows()
                        [&TypeInstanceKey(expected.ty.clone())]
                        .clone
                        == hew_types::CloneKind::None;
                    if affine && self.value_own_kind(value) == Some(OwnKind::Owned) {
                        let value = self.emit(
                            arg,
                            SemOpKind::BeginBorrow {
                                owner: Operand { value },
                            },
                        )?;
                        loans.push(value);
                        Operand { value }
                    } else {
                        Operand { value }
                    }
                }
            } else if expected.passing == SemParamPassing::Consume {
                let value = self.lower_consuming_value(arg)?;
                Operand {
                    value: self.coerce_value(value, &expected.ty, Provenance::Site(arg.site))?,
                }
            } else if expected.passing == SemParamPassing::ReadOnly
                && arg.intent == IntentKind::Consume
            {
                Operand {
                    value: lower_initial_value_transfer(
                        self,
                        arg,
                        "trivial consuming argument",
                        OwnedBindingUse::Copy,
                    )?,
                }
            } else if self.ty(&arg.ty) == expected.ty {
                self.lower_call_read(arg, loans, stable_tail, true)?
            } else if expected.passing == SemParamPassing::Borrow
                && matches!(
                    self.ty(&arg.ty).callable_body(),
                    ResolvedTy::Function { .. } | ResolvedTy::Closure { .. }
                )
            {
                let source = self.ty(&arg.ty);
                self.service.require_type_facts(&source)?;
                self.service.require_type_facts(&expected.ty)?;
                crate::verify_callable_coercion(
                    &source,
                    &expected.ty,
                    self.service.checked_facts.rows(),
                )?;
                self.service
                    .register_callable_coercion(&source, &expected.ty)?;
                let owner = self.lower_call_read(arg, loans, stable_tail, true)?;
                let value = self.emit_typed(
                    Provenance::Site(arg.site),
                    &expected.ty,
                    SemOpKind::BeginBorrow { owner },
                )?;
                loans.push(value);
                Operand { value }
            } else {
                let value = lower_initial_value_transfer(
                    self,
                    arg,
                    "call argument coercion",
                    OwnedBindingUse::Copy,
                )?;
                Operand {
                    value: self.coerce_value(value, &expected.ty, Provenance::Site(arg.site))?,
                }
            };
            lowered_args[index] = Some(crate::BoundaryOperand {
                operand,
                decision: match expected.passing {
                    SemParamPassing::ReadOnly => crate::BoundaryDecision::Copy,
                    SemParamPassing::Borrow => crate::BoundaryDecision::Borrow,
                    SemParamPassing::Consume => crate::BoundaryDecision::Move,
                    SemParamPassing::BorrowMut => {
                        return Err("direct parameter transfer requires its source contract"
                            .to_string()
                            .into())
                    }
                },
            });
            self.argument_receiver_loans
                .extend_from_slice(&loans[loan_floor..]);
        }
        self.argument_receiver_loans.truncate(receiver_loan_depth);
        let lowered_args: Vec<_> = lowered_args.into_iter().flatten().collect();
        self.refuse_arguments_from_taken_owner(args, &lowered_args)?;
        Ok(lowered_args)
    }

    /// An argument may name an element whose collection another argument of
    /// the same call takes. The take ends the element's loan before entry.
    fn refuse_arguments_from_taken_owner(
        &self,
        args: &[HirExpr],
        lowered: &[crate::BoundaryOperand],
    ) -> Result<(), SirLoweringError> {
        for (arg, lowered) in args.iter().zip(lowered) {
            let mut loan = lowered.operand.value;
            while !self.ended_loans.contains(&loan) {
                let Some(crate::PlaceBase::Value(parent)) = self.borrow_parents.get(&loan) else {
                    break;
                };
                loan = *parent;
            }
            if !self.ended_loans.contains(&loan) {
                continue;
            }
            let mut root = arg;
            while let HirExprKind::FieldAccess { object: part, .. }
            | HirExprKind::TupleIndex { tuple: part, .. } = &root.kind
            {
                root = part;
            }
            if let HirExprKind::BindingRef {
                resolved: ResolvedRef::Binding(binding),
                ..
            } = &root.kind
            {
                return Err(self.ended_loan_error(*binding, root.span.clone()));
            }
            return Err(borrowed_collection_error());
        }
        Ok(())
    }

    /// One user-call boundary owns both continuations and the call's own
    /// intermediates, such as snapshot copies. Argument temporaries made from
    /// source subexpressions end with their evaluation (D634(2)).
    #[allow(
        clippy::too_many_lines,
        reason = "normal and fault continuations share one ownership boundary"
    )]
    #[allow(
        clippy::too_many_arguments,
        reason = "every user call shape shares this boundary; the handback is its unwind half"
    )]
    pub(super) fn finish_user_call(
        &mut self,
        callee: PreparedCallee,
        signature: SemSignature,
        lowered_args: Vec<crate::BoundaryOperand>,
        loans: &[ValueId],
        intermediates: &[ValueId],
        value_required: bool,
        handback: Option<FaultHandback>,
    ) -> Result<Option<ValueId>, SirLoweringError> {
        self.finish_call_with_timeout(
            callee,
            signature,
            lowered_args,
            loans,
            intermediates,
            value_required,
            handback,
            None,
        )
    }

    #[allow(
        clippy::too_many_lines,
        clippy::too_many_arguments,
        reason = "normal and fault continuations share one ownership and deadline boundary"
    )]
    fn finish_call_with_timeout(
        &mut self,
        callee: PreparedCallee,
        signature: SemSignature,
        lowered_args: Vec<crate::BoundaryOperand>,
        loans: &[ValueId],
        intermediates: &[ValueId],
        value_required: bool,
        handback: Option<FaultHandback>,
        previous: Option<ValueId>,
    ) -> Result<Option<ValueId>, SirLoweringError> {
        for argument in &lowered_args {
            if argument.decision == crate::BoundaryDecision::Move {
                self.owned_live.remove(&argument.operand.value);
            }
        }
        if let PreparedCallee::Indirect { receiver, .. } | PreparedCallee::Dyn { receiver, .. } =
            &callee
        {
            if receiver.decision == crate::BoundaryDecision::Move {
                self.owned_live.remove(&receiver.operand.value);
            }
        }
        let live_at_call = self.owned_live.clone();
        let intermediates: Vec<_> = intermediates
            .iter()
            .filter(|value| live_at_call.contains_key(value))
            .copied()
            .collect();
        let return_ty = signature.return_ty.clone();
        let (result, normal, continuation) = if return_ty == ResolvedTy::Never {
            (CallResult::Never, None, None)
        } else if return_ty == ResolvedTy::Unit {
            if value_required {
                return Err("unit-valued call cannot produce an SSA value"
                    .to_string()
                    .into());
            }
            (
                CallResult::Unit,
                Some(Edge {
                    target: self.new_block(Vec::new()),
                    args: vec![],
                }),
                None,
            )
        } else {
            self.service.require_type_facts(&return_ty)?;
            let own = OwnKind::of_ty(&return_ty, self.service.checked_facts.rows())?;
            let raw = self.fresh_value();
            let continuation = self.fresh_value();
            let normal = self.new_block(vec![BlockArg {
                value: continuation,
                ty: return_ty.clone(),
                own,
            }]);
            (
                CallResult::Value(ValueDef {
                    id: raw,
                    ty: return_ty.clone(),
                    own,
                }),
                Some(Edge {
                    target: normal,
                    args: vec![Operand { value: raw }],
                }),
                Some((continuation, own)),
            )
        };
        let normal_block = normal.as_ref().map(|edge| edge.target);
        let handback_def = handback.as_ref().map(|handback| ValueDef {
            id: self.fresh_value(),
            ty: handback.ty.clone(),
            own: handback.own,
        });
        let returned_receiver = handback_def.as_ref().map(|def| BlockArg {
            value: self.fresh_value(),
            ty: def.ty.clone(),
            own: def.own,
        });
        let unwind = self.new_block(returned_receiver.iter().cloned().collect());
        let id = OpId(self.ops);
        self.ops += 1;
        if let PreparedCallee::Direct { target, site } = &callee {
            if let Some(site) = site {
                self.service
                    .record_checked_call(self.callable.id, *site, *target);
                self.service
                    .record_application_effect(self.callable.id, id, *site, *target);
            } else {
                self.service.callable_facts.opaque_entries.insert(*target);
            }
        }
        if let PreparedCallee::Indirect { site, .. } = &callee {
            if let Some(key) = self.service.module.checked_sites.get(site) {
                self.service
                    .callable_facts
                    .indirect_sites
                    .insert((self.callable.id, id), key.clone());
            }
        }
        self.current_site = match &callee {
            PreparedCallee::Direct { site, .. } | PreparedCallee::Dyn { site, .. } => *site,
            PreparedCallee::Indirect { site, .. } => Some(*site),
        }
        .or(self.current_site);
        let direct = match &callee {
            PreparedCallee::Direct { target, .. } => Some(*target),
            _ => None,
        };
        self.set_terminator(
            callee.invoke(
                id,
                signature,
                lowered_args,
                result,
                normal,
                CallUnwind::Cleanup(Edge {
                    target: unwind,
                    args: handback_def
                        .iter()
                        .map(|def| Operand { value: def.id })
                        .collect(),
                }),
                handback_def,
            ),
        )?;
        self.current = unwind;
        self.owned_live = live_at_call.clone();
        // Ending an indexed receiver loan returns the element on each edge.
        // Both edges must start with the original open path.
        let before_handback = self.control_state();
        self.unwind_io_deadline(previous)?;
        self.end_call_loans(loans)?;
        if let (Some(handback), Some(receiver)) = (handback, returned_receiver) {
            if receiver.own == OwnKind::Owned {
                self.owned_live.insert(receiver.value, receiver.ty);
            }
            match handback.seat {
                Some(seat) => {
                    self.publish_receiver(seat, receiver.value, handback.provenance)?;
                }
                None if receiver.own == OwnKind::Owned => self.emit_destroy(receiver.value)?,
                None => {}
            }
        }
        if let Some(callee) = direct {
            self.note_state_emptied_by(callee);
        }
        self.finish_fault_exit()?;
        self.restore_control_state(&before_handback);
        let Some(normal_block) = normal_block else {
            self.current = self.new_block(Vec::new());
            self.set_terminator(SemTerminator::Unreachable)?;
            return Ok(None);
        };
        self.current = normal_block;
        self.owned_live = live_at_call;
        self.leave_io_deadline(previous)?;
        // A successful result already owns its value before argument cleanup.
        // Cooperative cleanup may fail, so its unwind edge must release that
        // result along with the caller's other live values.
        if let Some((value, OwnKind::Owned)) = continuation {
            self.owned_live.insert(value, return_ty);
        }
        self.end_call_loans(loans)?;
        for value in intermediates.into_iter().rev() {
            self.emit_destroy(value)?;
        }
        Ok(continuation.map(|(value, _)| value))
    }

    /// Snapshot borrowed arguments which would otherwise overlap an exclusive
    /// receiver rooted at `root`. Returns the copies, which the operation
    /// releases when it returns.
    pub(super) fn snapshot_arguments_rooted_at(
        &mut self,
        root: crate::OwnerRoot,
        lowered_args: &mut [crate::BoundaryOperand],
        loans: &mut Vec<ValueId>,
        provenance: &Provenance,
    ) -> Result<Vec<ValueId>, SirLoweringError> {
        self.snapshot_arguments_reached_by(root, None, lowered_args, loans, provenance)
    }

    /// Copy each argument borrowing what a call borrows exclusively: all of
    /// `root`, or only the actor state `fields` a private method names. An
    /// argument with no copy is refused, and a loan the call does not reach
    /// stays live across it.
    pub(super) fn snapshot_arguments_reached_by(
        &mut self,
        root: crate::OwnerRoot,
        fields: Option<&[u32]>,
        lowered_args: &mut [crate::BoundaryOperand],
        loans: &mut Vec<ValueId>,
        provenance: &Provenance,
    ) -> Result<Vec<ValueId>, SirLoweringError> {
        let mut copies = Vec::new();
        for argument in lowered_args {
            let value = argument.operand.value;
            if self.value_own_kind(value) == Some(OwnKind::Guaranteed)
                && self.value_borrow_root(value)? == root
                && self.call_reaches_loan(value, fields)
            {
                let ty = self.value_ty(value).ok_or_else(|| {
                    SirLoweringError::from("borrowed argument has no type".to_string())
                })?;
                let key = self.ty(&ty);
                self.service.require_type_facts(&key)?;
                if self.service.checked_facts.rows()[&TypeInstanceKey(key)].clone
                    == hew_types::CloneKind::None
                {
                    return Err(aliased_argument_error());
                }
                argument.operand.value = self.emit_typed(
                    provenance.clone(),
                    &ty,
                    SemOpKind::CopyValue {
                        source: Operand { value },
                    },
                )?;
                if self.owned_live.contains_key(&argument.operand.value) {
                    copies.push(argument.operand.value);
                }
            }
        }
        let related = loans
            .iter()
            .copied()
            .filter_map(|loan| match self.value_borrow_root(loan) {
                Ok(owner) if owner == root && self.call_reaches_loan(loan, fields) => {
                    Some(Ok(loan))
                }
                Ok(_) => None,
                Err(error) => Some(Err(error)),
            })
            .collect::<Result<Vec<_>, SirLoweringError>>()?;
        self.end_call_loans(&related)?;
        loans.retain(|loan| !related.contains(loan));
        Ok(copies)
    }

    pub(super) fn lower_call(
        &mut self,
        expr: &HirExpr,
        value_required: bool,
    ) -> Result<Option<ValueId>, SirLoweringError> {
        if matches!(expr.kind, HirExprKind::CallTraitMethodStatic { .. }) {
            return self.lower_static_trait_call(expr, value_required);
        }
        let HirExprKind::Call {
            target,
            args,
            evaluation_order,
            ..
        } = &expr.kind
        else {
            return Err(
                "internal SIR lowering error: call lowering received a non-call"
                    .to_string()
                    .into(),
            );
        };
        if positional_call_target(target) && !evaluation_order.is_empty() {
            return Err(format!("call target {target:?} takes positional arguments only").into());
        }
        match target {
            CallTarget::DeclaredRuntime {
                family,
                actor_endpoints: Some(endpoints),
                ..
            } => {
                self.lower_actor_attachment_runtime(expr, *family, endpoints, args, value_required)
            }
            CallTarget::Builtin { endpoint } if endpoint == "deadline_remaining" => {
                self.lower_deadline_remaining(expr)
            }
            CallTarget::Builtin { endpoint } if endpoint == "sleep" => {
                self.lower_sleep(expr, args)?;
                Ok(None)
            }
            CallTarget::Builtin { endpoint } if endpoint == "sleep_until" => {
                self.lower_sleep_until(expr, args)?;
                Ok(None)
            }
            CallTarget::Builtin { endpoint } if endpoint == "abandon" => {
                self.lower_abandon(args)?;
                Ok(None)
            }
            CallTarget::Extern {
                declaration,
                endpoint,
                ..
            } => self.lower_extern_call(
                expr,
                *declaration,
                endpoint,
                (args, evaluation_order),
                value_required,
            ),
            CallTarget::Runtime(hew_types::RuntimeCallFamily::SupervisorStop) => {
                Err("`supervisor_stop` was replaced by `stop(supervisor)`".into())
            }
            CallTarget::Runtime(family)
            | CallTarget::DeclaredRuntime {
                family,
                actor_endpoints: None,
                ..
            } => self.lower_runtime_operation_with(
                expr,
                *family,
                (&args.iter().collect::<Vec<_>>(), evaluation_order),
                value_required,
                &[],
            ),
            CallTarget::NumericMath(op) => self
                .lower_numeric_math(expr, *op, (args, evaluation_order))
                .map(Some),
            CallTarget::User(_) | CallTarget::ImplMethod(_) | CallTarget::IndirectFunctionValue => {
                self.lower_direct_call(expr, value_required)
            }
            CallTarget::Builtin { endpoint } => {
                let family = hew_types::RuntimeCallFamily::from_catalog_endpoint(endpoint)
                    .ok_or_else(|| SirLoweringError::from(format!(
                            "call target {target:?} has no verified ownership-SIR operation contract"
                        )))?;
                self.lower_runtime_operation_with(
                    expr,
                    family,
                    (&args.iter().collect::<Vec<_>>(), evaluation_order),
                    value_required,
                    &[],
                )
            }
            _ => Err(format!(
                "call target {target:?} has no verified ownership-SIR operation contract"
            )
            .into()),
        }
    }

    /// `abandon(value)` takes its argument and releases it the way an
    /// implicit release would: a resource closes and a linear value runs its
    /// abandonment action. A copy value has nothing to release.
    fn lower_abandon(&mut self, args: &[HirExpr]) -> Result<(), SirLoweringError> {
        let [input] = args else {
            return Err("`abandon` takes exactly one value".into());
        };
        let live_before: std::collections::HashSet<_> = self.owned_live.keys().copied().collect();
        let value =
            lower_initial_value_transfer(self, input, "abandoned value", OwnedBindingUse::Move)?;
        if self.owned_live.contains_key(&value) && !live_before.contains(&value) {
            self.emit_abandon(value)?;
        }
        Ok(())
    }

    /// Settle the cursor a `for` loop read to its end (`HirExprKind::SettleCursor`).
    pub(super) fn lower_settle_cursor(&mut self, cursor: &HirExpr) -> Result<(), SirLoweringError> {
        let ty = self.ty(&cursor.ty);
        self.service.require_type_facts(&ty)?;
        let exhausted_holds_nothing = matches!(ty, ResolvedTy::Generator { .. })
            || ty.is_builtin(hew_types::BuiltinType::Stream)
            || ty.is_builtin(hew_types::BuiltinType::VecIter);
        let linear = self
            .service
            .checked_facts
            .rows()
            .get(&hew_types::TypeInstanceKey(ty.clone()))
            .is_some_and(|row| row.class == hew_types::ValueClass::Linear);
        if exhausted_holds_nothing || !linear {
            self.lower_abandon(std::slice::from_ref(cursor))?;
        }
        Ok(())
    }

    pub(super) fn lower_actor_attachment_runtime(
        &mut self,
        expr: &HirExpr,
        family: hew_types::RuntimeCallFamily,
        endpoints: &hew_types::check::dispatch::ResolvedActorEndpoints,
        args: &[HirExpr],
        value_required: bool,
    ) -> Result<Option<ValueId>, SirLoweringError> {
        let [receiver, handler] = args else {
            return Err("actor attachment requires its receiver and handler".into());
        };
        let handler_ty = self.ty(&handler.ty);
        if handler_ty
            .actor_handle_instance()
            .is_none_or(|instance| instance.nominal.declaration() != endpoints.actor)
        {
            return Err("actor ingress target differs from its resolved declaration".into());
        }
        let actor = self.service.require_actor(&handler_ty)?;
        let pointer_ty = crate::static_address_type();
        let mut adapters = Vec::new();
        for (index, endpoint) in [&endpoints.data, &endpoints.close].into_iter().enumerate() {
            let adapter = crate::ActorIngressAdapter {
                actor,
                message: endpoint.msg_id,
            };
            let selected = adapter.handler(&self.service.actors)?;
            if selected.declaration != endpoint.handler {
                return Err("actor ingress endpoint differs from its resolved declaration".into());
            }
            if selected.params.is_empty() != (index == 1) {
                return Err(
                    "actor ingress data and close endpoints have incompatible payloads".into(),
                );
            }
            adapters.push(self.emit_typed(
                Provenance::Site(expr.site),
                &pointer_ty,
                SemOpKind::ActorIngressAdapter(adapter),
            )?);
        }
        self.lower_runtime_operation_with(
            expr,
            family,
            (&[receiver, handler], &[]),
            value_required,
            &[(2, adapters[0]), (3, adapters[1])],
        )
    }

    pub(super) fn lower_runtime_operation(
        &mut self,
        expr: &HirExpr,
        family: hew_types::RuntimeCallFamily,
        args: &[&HirExpr],
        value_required: bool,
    ) -> Result<Option<ValueId>, SirLoweringError> {
        self.lower_runtime_operation_with(expr, family, (args, &[]), value_required, &[])
    }

    /// As [`Self::lower_runtime_operation`], with `prelowered` naming argument
    /// positions whose value this body already produced. The named
    /// argument is transferred as it stands instead of being lowered from its
    /// expression, so an element rebuilt in place reaches the set entry rather
    /// than a second read of the slot it is replacing.
    /// Positions beyond `args` append synthesized semantic operands such as
    /// actor ingress adapters, whose existing value carries its exact type.
    #[allow(
        clippy::too_many_lines,
        reason = "runtime contract admission and its explicit success/failure CFG form one semantic boundary"
    )]
    pub(super) fn lower_runtime_operation_with(
        &mut self,
        expr: &HirExpr,
        family: hew_types::RuntimeCallFamily,
        (args, evaluation_order): (&[&HirExpr], &[usize]),
        value_required: bool,
        prelowered: &[(usize, ValueId)],
    ) -> Result<Option<ValueId>, SirLoweringError> {
        self.lower_runtime_operation_with_temporaries(
            expr,
            family,
            (args, evaluation_order),
            value_required,
            prelowered,
            &[],
        )
    }

    #[allow(
        clippy::too_many_lines,
        reason = "runtime contract admission and its explicit success/failure CFG form one semantic boundary"
    )]
    pub(super) fn lower_runtime_operation_with_temporaries(
        &mut self,
        expr: &HirExpr,
        family: hew_types::RuntimeCallFamily,
        (args, evaluation_order): (&[&HirExpr], &[usize]),
        value_required: bool,
        prelowered: &[(usize, ValueId)],
        intermediates: &[ValueId],
    ) -> Result<Option<ValueId>, SirLoweringError> {
        use hew_types::{RuntimeArgumentEffect, RuntimeResultEffect};

        let order = evaluation_sequence(evaluation_order, args.len());

        // Test the slice in place. A bad range faults at the slice, as it
        // would when copied.
        if prelowered.is_empty() && intermediates.is_empty() && order == [0, 1] {
            if let Some(slice_args) = Self::slice_prefix_test(family, args) {
                let mut slice_test = args[0].clone();
                slice_test.ty = ResolvedTy::Bool;
                return self.lower_runtime_operation_with_temporaries(
                    &slice_test,
                    hew_types::RuntimeCallFamily::StringSliceRangeStartsWith,
                    (&slice_args, &[]),
                    value_required,
                    &[],
                    &[],
                );
            }
        }

        if matches!(
            family,
            hew_types::RuntimeCallFamily::StreamClose
                | hew_types::RuntimeCallFamily::SinkClose
                | hew_types::RuntimeCallFamily::ActorCallFree
                | hew_types::RuntimeCallFamily::ActorRequestRelease
        ) {
            let [owner] = args else {
                return Err("consuming release requires exactly one owner".into());
            };
            if value_required {
                return Err("unit-valued release cannot produce an SSA value".into());
            }
            let value = if let Some((_, value)) = prelowered.iter().find(|(index, _)| *index == 0) {
                *value
            } else {
                self.lower_consuming_value(owner)?
            };
            self.current_site = Some(expr.site);
            self.emit_destroy(value)?;
            return Ok(None);
        }

        let observation = match family {
            hew_types::RuntimeCallFamily::ActorLink => Some(crate::LocalObservationKind::Link),
            hew_types::RuntimeCallFamily::ActorMonitor => {
                Some(crate::LocalObservationKind::Monitor)
            }
            hew_types::RuntimeCallFamily::ActorUnlink => Some(crate::LocalObservationKind::Unlink),
            hew_types::RuntimeCallFamily::ActorDemonitor => {
                Some(crate::LocalObservationKind::Demonitor)
            }
            _ => None,
        };
        if let Some(kind) = observation {
            let (target, kind) = match (args, kind) {
                ([target], kind) => (target, kind),
                // The checker admits only a written `LinkPartition` variant,
                // so the choice is known here and costs nothing at run time.
                ([target, choice], crate::LocalObservationKind::Link) => {
                    (target, link_partition_kind(choice)?)
                }
                _ => return Err("local observation takes one target".into()),
            };
            let operation = crate::ActorOperation::LocalObservation {
                kind,
                target: self.ty(&target.ty),
                result: self.ty(&expr.ty),
            };
            let signature = self.actor_signature(&operation)?;
            self.service.require_type_facts(&signature.return_ty)?;
            let value = self
                .lower_read_operand(target, "actor observation target")?
                .value;
            self.current_site = Some(expr.site);
            return self.emit_actor_call(operation, signature, vec![value]);
        }

        if let hew_types::RuntimeCallFamily::Service(
            operation @ (hew_types::runtime_call::ServiceOp::Export
            | hew_types::runtime_call::ServiceOp::Receive
            | hew_types::runtime_call::ServiceOp::Lookup),
        ) = family
        {
            if !evaluation_order.is_empty() {
                return Err("service acquisition takes positional arguments".into());
            }
            return self.lower_service_acquire(expr, operation, args);
        }
        if let hew_types::RuntimeCallFamily::Semaphore(operation) = family {
            if !evaluation_order.is_empty() {
                return Err("semaphore acquisition takes positional arguments only".into());
            }
            return self.lower_borrowed_native_suspend(
                expr,
                crate::SuspendKind::SemaphoreAcquire { operation },
                operation.contract(),
                args,
            );
        }
        if let hew_types::RuntimeCallFamily::AsyncIo(operation) = family {
            if !evaluation_order.is_empty() {
                return Err("native I/O takes positional arguments only".into());
            }
            return self.lower_native_io(expr, operation, args);
        }
        if matches!(
            family,
            hew_types::RuntimeCallFamily::StreamSendLayout
                | hew_types::RuntimeCallFamily::StreamTrySendLayout
        ) {
            let ([sink, value], []) = (args, evaluation_order) else {
                return Err("stream write takes one sink and one element, in order".into());
            };
            let park = family == hew_types::RuntimeCallFamily::StreamSendLayout;
            return self.lower_sink_write(expr, sink, value, park).map(Some);
        }
        if matches!(
            family,
            hew_types::RuntimeCallFamily::StreamNextLayout
                | hew_types::RuntimeCallFamily::StreamTryNextLayout
        ) {
            let [stream] = args else {
                return Err("stream receive takes exactly one stream".into());
            };
            let park = family == hew_types::RuntimeCallFamily::StreamNextLayout;
            return self.lower_stream_next(expr, stream, park).map(Some);
        }
        let contract = family.semantic_contract().ok_or_else(|| {
            SirLoweringError::from(format!(
                "runtime family `{family:?}` has no ownership-SIR semantic contract"
            ))
        })?;
        let argument_count = args.len().max(
            prelowered
                .iter()
                .map(|(index, _)| index + 1)
                .max()
                .unwrap_or(0),
        );
        let source_types = (0..argument_count)
            .map(|index| {
                if let Some((_, value)) = prelowered.iter().find(|(at, _)| *at == index) {
                    self.value_ty(*value).ok_or_else(|| {
                        SirLoweringError::from(
                            "runtime operand lacks its semantic value type".to_string(),
                        )
                    })
                } else {
                    args.get(index).map(|arg| self.ty(&arg.ty)).ok_or_else(|| {
                        SirLoweringError::from(
                            "runtime operand position has no source or semantic value".to_string(),
                        )
                    })
                }
            })
            .collect::<Result<Vec<_>, SirLoweringError>>()?;
        let instantiated = contract
            .resolve_types(&self.service.module.defs, &source_types, &self.ty(&expr.ty))
            .map_err(|error| {
                SirLoweringError::from(format!("runtime operation {family:?}: {error}"))
            })?;
        let parameter_types = &instantiated.arguments;
        // Runtime mutations release receiver-typed contents inside the call.
        // Dispatch their outcome after republishing the receiver and acquiring
        // any result owners on the normal edge.
        let receiver_release = family
            .releases_receiver_contents()
            .then_some(parameter_types)
            .and_then(|types| types.first())
            .cloned();
        for (index, (source, target)) in source_types.iter().zip(parameter_types).enumerate() {
            if prelowered.iter().any(|(at, _)| *at == index)
                && *source == crate::static_address_type()
                && source == target
            {
                // An adapter address is synthesized at this foreign boundary;
                // it is not a source-language raw-pointer value or aggregate.
                require_type_facts(&mut self.service.checked_facts, source)?;
            } else {
                self.service.require_type_facts(source)?;
                self.service.require_type_facts(target)?;
            }
            if source != target {
                if contract.arguments[index].effect != RuntimeArgumentEffect::Value {
                    return Err(format!(
                        "runtime argument {index} cannot coerce a non-value operand"
                    )
                    .into());
                }
                crate::verify_value_coercion(source, target, self.service.checked_facts.rows())?;
            }
        }
        if matches!(
            family,
            hew_types::RuntimeCallFamily::Map(hew_types::runtime_call::MapValueOp::New)
                | hew_types::RuntimeCallFamily::Set(hew_types::runtime_call::SetValueOp::New)
        ) {
            let result_ty = self.ty(&expr.ty);
            let collection_ty = parameter_types.first().unwrap_or(&result_ty);
            let (_, arguments) = collection_type_arguments(collection_ty).ok_or_else(|| {
                SirLoweringError::from(
                    "collection operation has no canonical receiver type".to_string(),
                )
            })?;
            self.service.require_key_capabilities(&arguments[0])?;
        }
        for capability in family.value_callback_capabilities() {
            let (_, [element, ..]) = parameter_types
                .first()
                .and_then(collection_type_arguments)
                .ok_or_else(|| {
                    SirLoweringError::from(
                        "collection callback has no canonical receiver type".to_string(),
                    )
                })?
            else {
                return Err("collection callback has no element type".into());
            };
            self.service
                .require_value_capability(element, *capability)?;
        }
        if family == hew_types::RuntimeCallFamily::StructuralFormat {
            self.service
                .require_structural_rendering(&crate::StructuralType::canonical(
                    &parameter_types[0],
                ))?;
        }
        if matches!(contract.result, RuntimeResultEffect::IndependentValue(_)) {
            self.service.require_type_facts(&instantiated.result_ty)?;
            if self.service.checked_facts.rows()[&TypeInstanceKey(instantiated.result_ty.clone())]
                .clone
                == hew_types::CloneKind::None
            {
                return Err(
                    "runtime read cannot copy an affine element; use an owning removal".into(),
                );
            }
        }
        let mut transformed_place = None;
        let mut indexed_path = None;
        let mut indexed_keys = Vec::new();
        let mut lowered_args = Vec::with_capacity(argument_count);
        let mut loans = Vec::new();
        let effects = contract
            .arguments
            .iter()
            .zip(parameter_types)
            .map(|(argument, ty)| {
                argument.effect.resolve_operand(
                    self.service.checked_facts.rows()[&TypeInstanceKey(ty.clone())].class,
                )
            })
            .collect::<Vec<_>>();
        let read_only = effects
            .iter()
            .all(|effect| *effect != RuntimeArgumentEffect::Move);
        let argument_loan_depth = self.argument_receiver_loans.len();
        // Source arguments run in their evaluation order; synthesized
        // operands beyond them follow.
        let sequence: Vec<usize> = order
            .iter()
            .copied()
            .chain(args.len()..argument_count)
            .collect();
        let mut placed: Vec<Option<crate::BoundaryOperand>> =
            (0..argument_count).map(|_| None).collect();
        for (position, &index) in sequence.iter().enumerate() {
            let effect = effects[index];
            let later = |builder: &Self, earlier: &HirExpr| {
                builder.later_arguments_leave(
                    earlier,
                    sequence[position + 1..].iter().filter_map(|&later| {
                        Some((
                            *args.get(later)?,
                            effects[later] == RuntimeArgumentEffect::Move,
                        ))
                    }),
                )
            };
            if let Some(&(_, value)) = prelowered.iter().find(|(at, _)| *at == index) {
                let decision = match effect {
                    RuntimeArgumentEffect::Move => crate::BoundaryDecision::Move,
                    RuntimeArgumentEffect::Borrow => crate::BoundaryDecision::Borrow,
                    RuntimeArgumentEffect::Copy | RuntimeArgumentEffect::Value => {
                        crate::BoundaryDecision::Copy
                    }
                };
                placed[index] = Some(crate::BoundaryOperand {
                    operand: Operand { value },
                    decision,
                });
                continue;
            }
            let arg = args[index];
            if contract.arguments[index].effect == RuntimeArgumentEffect::Value {
                self.require_projection_transfer(arg)?;
            }
            let loan_floor = loans.len();
            let (value, decision) = if source_types[index] == parameter_types[index] {
                match effect {
                    RuntimeArgumentEffect::Value => unreachable!("value ingress was resolved"),
                    RuntimeArgumentEffect::Borrow => {
                        let stable_tail = later(self, arg)?;
                        let operand =
                            self.lower_call_read(arg, &mut loans, stable_tail, read_only)?;
                        (operand.value, crate::BoundaryDecision::Borrow)
                    }
                    RuntimeArgumentEffect::Copy => {
                        let no_owner = OwnKind::of_ty(
                            &parameter_types[index],
                            self.service.checked_facts.rows(),
                        )? == OwnKind::None;
                        let stable_tail = later(self, arg)?;
                        let operand = self.lower_call_read(
                            arg,
                            &mut loans,
                            stable_tail,
                            read_only && no_owner,
                        )?;
                        (operand.value, crate::BoundaryDecision::Copy)
                    }
                    RuntimeArgumentEffect::Move
                        if index == 0
                            && matches!(
                                contract.result,
                                RuntimeResultEffect::UpdatedReceiver(_)
                                    | RuntimeResultEffect::UpdatedReceiverAndValue(_)
                            ) =>
                    {
                        let path = self.resolve_writable_path(arg)?;
                        let place = path.base.clone();
                        if Self::path_is_indexed(&path) {
                            indexed_keys = Self::path_indices(&path);
                            indexed_path = Some(path);
                        }
                        if OwnKind::of_ty(&self.ty(&arg.ty), self.service.checked_facts.rows())?
                            != OwnKind::Owned
                        {
                            return Err("runtime transform receiver must be an owned value".into());
                        }
                        transformed_place = Some(place);
                        // The receiver is retaken after later arguments finish;
                        // no operand or snapshot is emitted for it here.
                        continue;
                    }
                    RuntimeArgumentEffect::Move => (
                        self.lower_consuming_value(arg)?,
                        crate::BoundaryDecision::Move,
                    ),
                }
            } else {
                // Weakening a callable's capabilities must not consume a
                // copyable source binding. Convert an independent owner first.
                let source_clone = self.service.checked_facts.rows()
                    [&TypeInstanceKey(source_types[index].clone())]
                    .clone;
                let value = if source_clone == hew_types::CloneKind::None {
                    self.lower_consuming_value(arg)?
                } else {
                    lower_initial_value_transfer(
                        self,
                        arg,
                        "runtime value coercion",
                        OwnedBindingUse::Copy,
                    )?
                };
                let value =
                    self.coerce_value(value, &parameter_types[index], Provenance::Site(arg.site))?;
                let decision = match effect {
                    RuntimeArgumentEffect::Copy => crate::BoundaryDecision::Copy,
                    RuntimeArgumentEffect::Move => crate::BoundaryDecision::Move,
                    _ => unreachable!("value ingress resolves to copy or move"),
                };
                (value, decision)
            };
            placed[index] = Some(crate::BoundaryOperand {
                operand: Operand { value },
                decision,
            });
            self.argument_receiver_loans
                .extend_from_slice(&loans[loan_floor..]);
        }
        lowered_args.extend(placed.into_iter().flatten());
        self.argument_receiver_loans.truncate(argument_loan_depth);

        // Preserve arguments borrowing the receiver's owner before its take.
        // Alias identity comes from the same declared place paths as loans.
        let mut snapshots = Vec::new();
        if let Some(place) = &transformed_place {
            let selected = match self.owned_projection(place)? {
                Some(projected) => projected,
                None => match self.binding_target(place.binding)? {
                    BindingTarget::Place(root) => root,
                    BindingTarget::Value(_) => {
                        return Err("runtime receiver has no owning seat".into())
                    }
                },
            };
            let root = self.place_borrow_root(selected)?;
            snapshots = self.snapshot_arguments_rooted_at(
                root,
                &mut lowered_args,
                &mut loans,
                &Provenance::Site(expr.site),
            )?;
        }

        // The operation's own intermediates: prelowered renderings and
        // accumulators the caller hands over, and snapshot copies. Source
        // argument temporaries end with their evaluation (D634(2)).
        let intermediates: Vec<_> = intermediates
            .iter()
            .chain(&snapshots)
            .filter(|value| {
                self.owned_live.contains_key(value)
                    && !indexed_keys.contains(value)
                    && !lowered_args.iter().any(|arg| {
                        arg.decision == crate::BoundaryDecision::Move
                            && arg.operand.value == **value
                    })
            })
            .copied()
            .collect();
        let mut transformed_target = None;
        // Where a failing call that keeps its receiver returns it.
        let mut failure_return = None;
        let mut indexed_writeback = None;
        if let Some(place) = &transformed_place {
            let provenance = Provenance::Site(expr.site);
            let whole_owner = self.whole_owner_root(place)?;
            let projected = match whole_owner {
                Some(root) => root,
                None => self.owned_projection(place)?.ok_or(SirLoweringError::from(
                    "runtime receiver has no owning seat",
                ))?,
            };
            // A transform takes its receiver, which a live element loan of the
            // same owner forbids. Refusing here names the source construct
            // instead of leaving it to the ownership verifier.
            self.end_binding_loans_on(projected)?;
            let receiver_ty = self.ty(&args[0].ty);
            // A transform's failure edge keeps its receiver, so its place is
            // whole again wherever the call can fail.
            if !contract.failures.is_empty() && !contract.preserves_inputs_on_failure() {
                return Err(format!(
                    "runtime transform `{family:?}` must keep its receiver on its failure edge"
                )
                .into());
            }
            let source = if let Some(path) = indexed_path.take() {
                let (source, writeback) = self.acquire_indexed_path(path, &provenance)?;
                indexed_writeback = Some(writeback);
                source
            } else if let Some(root) = whole_owner {
                let (field, owner) = self.open_owner(root, place, &provenance)?;
                transformed_target = Some(WritableRoot::Opened(owner));
                field
            } else {
                // The receiver leaves its place by take, and the call
                // re-initializes the place on every edge the call owns: with
                // the updated receiver, or the input its failure edge keeps.
                // The place never needs a copy of its own value.
                transformed_target = Some(WritableRoot::Place(projected));
                self.emit_typed(
                    provenance.clone(),
                    &receiver_ty,
                    SemOpKind::LoadTake { place: projected },
                )?
            };
            self.owned_live.remove(&source);
            let moved = self.emit_typed(
                provenance,
                &receiver_ty,
                SemOpKind::Move {
                    source: Operand { value: source },
                },
            )?;
            self.owned_live.remove(&moved);
            failure_return = Some(moved);
            lowered_args.insert(
                0,
                crate::BoundaryOperand {
                    operand: Operand { value: moved },
                    decision: crate::BoundaryDecision::Move,
                },
            );
        }
        // Keep transferred values available to cleanup until pre-mutation close succeeds.
        for argument in &lowered_args {
            if argument.decision == crate::BoundaryDecision::Move {
                self.owned_live.remove(&argument.operand.value);
            }
        }
        let live_at_call = self.owned_live.clone();
        if let RuntimeResultEffect::FreshOwnedVariant(kind) = contract.result {
            self.service
                .require_runtime_variant_result_shapes(kind, &instantiated.result_ty)?;
        }
        let mut live_on_failure = live_at_call.clone();
        if contract.preserves_inputs_on_failure() {
            for argument in &lowered_args {
                if argument.decision == crate::BoundaryDecision::Move {
                    let value = argument.operand.value;
                    live_on_failure.insert(
                        value,
                        self.value_ty(value)
                            .ok_or(SirLoweringError::from("runtime input has no type"))?,
                    );
                }
            }
        }
        // An element read can produce a unit value. Only the call contract
        // determines whether the continuation receives a result.
        let semantic_result_ty = (!matches!(contract.result, RuntimeResultEffect::Unit))
            .then_some(instantiated.result_ty);
        match (contract.result, &semantic_result_ty) {
            (RuntimeResultEffect::Unit, None) if self.ty(&expr.ty) == ResolvedTy::Unit => {}
            (RuntimeResultEffect::UpdatedReceiver(_), Some(_))
                if self.ty(&expr.ty) == ResolvedTy::Unit && !value_required => {}
            (RuntimeResultEffect::UpdatedReceiverAndValue(_), Some(ResolvedTy::Tuple(fields)))
                if fields.len() == 2 && self.ty(&expr.ty) == fields[1] => {}
            (_, Some(result_ty)) if self.ty(&expr.ty) == *result_ty => {}
            _ => {
                return Err(format!(
                    "runtime family `{family:?}` result contract disagrees with expression type `{}`",
                    self.ty(&expr.ty).user_facing()
                ).into());
            }
        }

        self.current_site = Some(expr.site);
        if semantic_result_ty == Some(ResolvedTy::Never) {
            if !contract.failures.is_empty() {
                return Err(format!(
                    "runtime family `{family:?}` never returns but declares failure edges"
                )
                .into());
            }
            // The process ends here: no continuation, no scope cleanup. The
            // mandatory normal edge is a structural unreachable block.
            let unreachable = self.new_block(Vec::new());
            let id = OpId(self.ops);
            self.ops += 1;
            self.set_terminator(SemTerminator::RtCall {
                id,
                family,
                args: lowered_args,
                result: CallResult::Never,
                normal: Edge {
                    target: unreachable,
                    args: Vec::new(),
                },
                unwind: CallUnwind::NotApplicable,
            })?;
            self.current = unreachable;
            self.set_terminator(SemTerminator::Unreachable)?;
            return Ok(None);
        }
        let borrowed_result = matches!(contract.result, RuntimeResultEffect::Borrowed(_));
        // A borrowed contract result is only an actual loan when its concrete
        // type carries an ownership obligation; see `OwnKind::of_loan_result`.
        let mut result_is_loan = false;
        let (result, normal, continuation) = if let Some(result_ty) = semantic_result_ty {
            self.service.require_type_facts(&result_ty)?;
            let own = if borrowed_result {
                OwnKind::of_loan_result(&result_ty, self.service.checked_facts.rows())?
            } else {
                OwnKind::of_ty(&result_ty, self.service.checked_facts.rows())?
            };
            result_is_loan = own == OwnKind::Guaranteed;
            if matches!(contract.result, RuntimeResultEffect::FreshOwnedVariant(_))
                && own != OwnKind::Owned
            {
                return Err(format!(
                    "runtime family `{family:?}` variant result `{}` is not owned",
                    result_ty.user_facing()
                )
                .into());
            }
            let raw = self.fresh_value();
            let continuation = self.fresh_value();
            let normal = self.new_block(vec![BlockArg {
                value: continuation,
                ty: result_ty.clone(),
                own,
            }]);
            (
                CallResult::Value(ValueDef {
                    id: raw,
                    ty: result_ty,
                    own,
                }),
                Edge {
                    target: normal,
                    args: vec![Operand { value: raw }],
                },
                Some(continuation),
            )
        } else {
            (
                CallResult::Unit,
                Edge {
                    target: self.new_block(Vec::new()),
                    args: Vec::new(),
                },
                None,
            )
        };

        let failure = contract.failures.first().copied();
        if contract.failures.len() > 1 && !contract.propagates_fault() {
            return Err(format!(
                "runtime family `{family:?}` has more failure edges than RtCall currently represents"
            ).into());
        }
        let failure_block = failure.map(|_| self.new_block(Vec::new()));
        let unwind = failure_block.map_or(CallUnwind::NotApplicable, |target| {
            CallUnwind::Cleanup(Edge {
                target,
                args: Vec::new(),
            })
        });
        let id = OpId(self.ops);
        self.ops += 1;
        let normal_target = normal.target;
        let borrowed_owner = result_is_loan.then(|| lowered_args[0].operand.value);
        self.set_terminator(SemTerminator::RtCall {
            id,
            family,
            args: lowered_args,
            result,
            normal,
            unwind,
        })?;

        if let (Some(failure), Some(block)) = (failure, failure_block) {
            self.current = block;
            self.owned_live = live_on_failure;
            // Every receiver transform keeps its receiver on its failure
            // edge, so the place the call took is re-published here and a
            // failing mutation leaves its target whole: an actor's teardown
            // releases the field once, a closure called again reads its
            // capture, and a `var self` method hands its receiver back.
            if let Some(value) = failure_return {
                if let Some(writeback) = indexed_writeback.clone() {
                    self.publish_indexed_path(writeback, value, &Provenance::Site(expr.site))?;
                } else if let Some(target) = transformed_target.clone() {
                    self.publish_writable(target, value, &Provenance::Site(expr.site))?;
                }
            }
            self.end_call_loans(&loans)?;
            if contract.propagates_fault() {
                self.finish_fault_exit()?;
            } else {
                self.finish_checked_fault(crate::runtime_failure_trap_kind(failure).ok_or_else(
                    || {
                        SirLoweringError::from(
                            "static runtime failure has no trap kind".to_string(),
                        )
                    },
                )?)?;
            }
        }
        self.current = normal_target;
        self.owned_live = live_at_call;
        // The call result already owns its payload on this edge. Retire the
        // operation's intermediates only after recording that owner and
        // publishing the updated receiver: a release can fail, and cleanup
        // must then drain the result and find the receiver's owner whole.
        if let Some(continuation) = continuation {
            let result_ty = self
                .value_ty(continuation)
                .expect("runtime continuation block argument was just created");
            if self.value_own_kind(continuation) == Some(OwnKind::Owned) {
                self.owned_live.insert(continuation, result_ty);
            }
        }
        if result_is_loan {
            // The result is a loan of argument zero: its owner must stay
            // borrowed for as long as the result is readable, and the loan the
            // result itself names ends with the scope that reads it. The
            // enclosing scope ends both on every exit, including a loop
            // back-edge, innermost first.
            self.scope_loans.extend(loans.iter().copied());
            if let Some(continuation) = continuation {
                self.borrow_parents.insert(
                    continuation,
                    crate::PlaceBase::Value(borrowed_owner.expect("loan result has an owner")),
                );
                self.live_loans.insert(continuation);
                self.scope_loans.push(continuation);
            }
        } else {
            self.end_call_loans(&loans)?;
        }
        let mut result = continuation;
        if let Some(continuation) = continuation {
            if (indexed_writeback.is_some() || transformed_target.is_some())
                && matches!(
                    contract.result,
                    RuntimeResultEffect::UpdatedReceiverAndValue(_)
                )
            {
                let ty = self.value_ty(continuation).ok_or_else(|| {
                    SirLoweringError::from("runtime transform result disappeared".to_string())
                })?;
                let shape = self.service.require_aggregate_shape(&ty)?;
                let results = self.emit_destructure_value(
                    continuation,
                    &ty,
                    shape,
                    Provenance::Site(expr.site),
                )?;
                if let Some(writeback) = indexed_writeback {
                    self.publish_indexed_path(
                        writeback,
                        results[0].id,
                        &Provenance::Site(expr.site),
                    )?;
                } else {
                    self.publish_writable(
                        transformed_target.ok_or(SirLoweringError::from(
                            "runtime transform has no source place",
                        ))?,
                        results[0].id,
                        &Provenance::Site(expr.site),
                    )?;
                }
                result = Some(results[1].id);
            } else if matches!(contract.result, RuntimeResultEffect::UpdatedReceiver(_)) {
                if let Some(writeback) = indexed_writeback {
                    self.publish_indexed_path(
                        writeback,
                        continuation,
                        &Provenance::Site(expr.site),
                    )?;
                    result = None;
                } else if let Some(target) = transformed_target {
                    self.publish_writable(target, continuation, &Provenance::Site(expr.site))?;
                    result = None;
                }
                // Otherwise a prelowered receiver belongs to an enclosing
                // writable path, which publishes it.
            }
        } else if value_required {
            return Err(format!(
                "unit-valued runtime family `{family:?}` cannot produce an SSA value"
            )
            .into());
        }
        // A loan keeps its argument owners until the surrounding expression
        // ends it, including snapshots taken before effectful later arguments.
        if !result_is_loan {
            for value in intermediates.into_iter().rev() {
                self.emit_destroy(value)?;
            }
        }
        self.dispatch_runtime_release(receiver_release.as_ref())?;
        Ok(result)
    }

    /// Dispatch on the outcome of a release the call performed for this frame.
    ///
    /// `ty` is the receiver type when the operation can release its contents.
    pub(super) fn dispatch_runtime_release(
        &mut self,
        ty: Option<&hew_types::ResolvedTy>,
    ) -> Result<(), SirLoweringError> {
        let Some(ty) = ty else {
            return Ok(());
        };
        self.note_release_may_fault(ty);
        if self.cleanup_may_fail && self.drain == super::Drain::Idle {
            self.dispatch_value_cleanup()?;
        }
        Ok(())
    }

    /// The exact `extern` declaration behind one call target.
    ///
    /// Both an `extern` block and an `#[extern_symbol]` method reach HIR as a
    /// declaration item carrying the declared parameters, their `consume`
    /// dispositions and the return type, so one lookup serves both.
    pub(super) fn extern_signature(
        &self,
        declaration: hew_types::DefId,
        endpoint: &str,
    ) -> Result<crate::ExternSignature, SirLoweringError> {
        self.service
            .module
            .items
            .iter()
            .find_map(|item| {
                let hew_hir::HirItem::ExternFn(function) = item else {
                    return None;
                };
                (function.declaration == declaration && function.name == endpoint).then(|| {
                    crate::ExternSignature {
                        failure_domain: function.failure_domain,
                        declaration: function.declaration,
                        symbol: function.name.clone(),
                        params: function.params.clone(),
                        result: function.return_ty.clone(),
                        runtime_capability: function.runtime_capability,
                        offload: function.offload.clone(),
                        c_variadic: function.is_variadic.then_some(function.params.len()),
                    }
                })
            })
            .ok_or_else(|| {
                SirLoweringError::from(format!(
                    "extern `{endpoint}` names no declaration in this compilation unit"
                ))
            })
    }

    /// Refuse a call to a declaration that disagrees with the generated
    /// ownership row.
    ///
    /// The row is the audited truth for a classified runtime symbol; an
    /// unclassified foreign symbol has no row and the declaration stands
    /// alone. A classified runtime export that moves a Hew owner across the
    /// boundary must be audited: absence is an unanswered question, and
    /// guessing it either leaks or double-frees, so the call is refused.
    ///
    /// Only parameters that carry a Hew obligation are compared: a `#[opaque]`
    /// pointer-width handle is a bit-copied id whose lifecycle belongs to its
    /// `#[resource]` owner, so a row that frees the underlying C allocation
    /// says nothing about the handle's Hew boundary.
    ///
    /// The refusal is raised here, where a call is lowered, so a declaration
    /// that nothing calls stays accepted.
    fn check_extern_declaration_ownership(
        &self,
        signature: &crate::ExternSignature,
        obligations: &[bool],
        result_owned: bool,
    ) -> Result<(), SirLoweringError> {
        use hew_types::ffi_contracts::{
            extern_ownership_contract, ExternParamOwnership, ExternResultOwnership,
        };
        let symbol = &signature.symbol;
        let Some(contract) = extern_ownership_contract(symbol).contract() else {
            if (obligations.iter().any(|carries| *carries) || result_owned)
                && hew_types::jit_symbols::is_classified_hew_ffi_symbol(symbol)
            {
                return Err(self.extern_refusal(
                    signature,
                    obligations.iter().position(|carries| *carries),
                    format!(
                        "`{symbol}` is a Hew runtime export with no audited ownership contract, so \
                         an `extern` declaration cannot pass owned values to it or return them"
                    ),
                    Vec::new(),
                ));
            }
            return Ok(());
        };
        if contract.params.len() == signature.params.len() {
            for (index, (declared, audited)) in
                signature.params.iter().zip(contract.params).enumerate()
            {
                let consumes = declared.ownership == hew_types::ParameterOwnership::Consume;
                if !obligations[index] || consumes == (*audited == ExternParamOwnership::Consume) {
                    continue;
                }
                return Err(self.extern_param_refusal(signature, index, *audited)?);
            }
        }
        match contract.result {
            ExternResultOwnership::Borrowed => Err(self.extern_refusal(
                signature,
                None,
                format!(
                    "`{symbol}` returns a borrow of memory the runtime owns, which an `extern` \
                     declaration cannot express"
                ),
                Vec::new(),
            )),
            ExternResultOwnership::None if result_owned => Err(self.extern_refusal(
                signature,
                None,
                format!(
                    "`{symbol}` hands the caller nothing to own, so its `extern` declaration \
                     cannot return `{}`",
                    signature.result.user_facing()
                ),
                Vec::new(),
            )),
            ExternResultOwnership::None
            | ExternResultOwnership::Fresh
            | ExternResultOwnership::Retained
            | ExternResultOwnership::Owned => Ok(()),
        }
    }

    /// The refusal for one parameter declared against its audited mode, with
    /// the spelling that matches it.
    fn extern_param_refusal(
        &self,
        signature: &crate::ExternSignature,
        index: usize,
        audited: hew_types::ffi_contracts::ExternParamOwnership,
    ) -> Result<SirLoweringError, SirLoweringError> {
        use hew_types::ffi_contracts::ExternParamOwnership;
        let symbol = &signature.symbol;
        let ty = &signature.params[index].ty;
        let (name, shown) = self
            .extern_item(signature.declaration)
            .and_then(|item| item.param_sites.get(index))
            .map_or_else(
                || (format!("arg{index}"), ty.user_facing().to_string()),
                |site| (site.name.clone(), site.ty.clone()),
            );
        let (effect, help) = match audited {
            ExternParamOwnership::Consume => (
                "takes ownership of",
                format!("write `consume {name}: {shown}`"),
            ),
            ExternParamOwnership::Borrow | ExternParamOwnership::Retain => {
                let class = self
                    .service
                    .checked_facts
                    .rows()
                    .get(&hew_types::TypeInstanceKey(ty.clone()))
                    .ok_or_else(|| {
                        SirLoweringError::from(format!("`{shown}` has no concrete type facts"))
                    })?
                    .class;
                // A `#[resource]`/`#[linear]` value must say `consume` at an
                // extern boundary, so no spelling of it can declare a borrow.
                let help = if matches!(
                    class,
                    hew_types::ValueClass::AffineResource | hew_types::ValueClass::Linear
                ) {
                    format!(
                        "an `extern` cannot lend a `#[resource]`/`#[linear]` value to `{symbol}`; \
                         declare `{name}` with a plain `#[opaque]` type"
                    )
                } else {
                    format!("write `{name}: {shown}`")
                };
                let effect = if audited == ExternParamOwnership::Borrow {
                    "only borrows"
                } else {
                    "keeps its own reference to"
                };
                (effect, help)
            }
        };
        let declared =
            if signature.params[index].ownership == hew_types::ParameterOwnership::Consume {
                "is declared `consume`"
            } else {
                "is not declared `consume`"
            };
        Ok(self.extern_refusal(
            signature,
            Some(index),
            format!("`{symbol}` {effect} parameter `{name}`, but the parameter {declared}"),
            vec![help],
        ))
    }

    /// The `extern` declaration item behind `declaration`.
    fn extern_item(&self, declaration: hew_types::DefId) -> Option<&hew_hir::HirExternFn> {
        self.service
            .module
            .items
            .iter()
            .find_map(|item| match item {
                hew_hir::HirItem::ExternFn(function) if function.declaration == declaration => {
                    Some(function)
                }
                _ => None,
            })
    }

    /// A refusal located in the `extern` declaration: at parameter `index`,
    /// or at the return type.
    fn extern_refusal(
        &self,
        signature: &crate::ExternSignature,
        index: Option<usize>,
        message: String,
        help: Vec<String>,
    ) -> SirLoweringError {
        let item = self.extern_item(signature.declaration);
        let span = item.and_then(|item| match index {
            Some(index) => item.param_sites.get(index).map(|site| site.span.clone()),
            None => item.return_site.clone(),
        });
        let source = item.map(|item| match &item.provenance {
            hew_hir::ExternProvenance::Root => crate::FunctionSourceOrigin::RootUnit,
            hew_hir::ExternProvenance::Module(name) => {
                crate::FunctionSourceOrigin::Foreign(name.clone())
            }
        });
        SirLoweringError::Ownership {
            kind: crate::SirOwnershipError::ExternOwnership,
            message,
            span,
            detail: Some(Box::new(crate::SirRefusalDetail {
                step: None,
                help,
                source,
            })),
        }
    }

    /// Lower a call to a declared C-ABI symbol.
    ///
    /// The `extern` declaration is the ownership authority: `consume` pins a
    /// transfer, its absence a borrow, and the declared return type decides
    /// whether the caller receives an owner. A C call cannot raise a Hew
    /// fault, so the call has no unwind edge.
    #[expect(
        clippy::too_many_lines,
        reason = "one extern boundary: declaration admission, operand transfer and result"
    )]
    pub(super) fn lower_extern_call(
        &mut self,
        expr: &HirExpr,
        declaration: hew_types::DefId,
        endpoint: &str,
        (args, evaluation_order): (&[HirExpr], &[usize]),
        value_required: bool,
    ) -> Result<Option<ValueId>, SirLoweringError> {
        let mut signature = self.extern_signature(declaration, endpoint)?;
        if let Some(fixed) = signature.c_variadic {
            if args.len() < fixed {
                return Err(format!(
                    "variadic extern `{endpoint}` declares {fixed} parameters, called with {}",
                    args.len()
                )
                .into());
            }
            // Each argument passed through `...` is a C scalar or pointer the
            // checker already promoted; it is copied into the call.
            for arg in &args[fixed..] {
                signature
                    .params
                    .push(hew_types::CallableParameter::borrowed(self.ty(&arg.ty)));
            }
        }
        let timed =
            signature.offload.is_some() && self.service.module.io_timeouts.contains(&expr.site);
        if signature.params.len() + usize::from(timed) != args.len() {
            return Err(format!(
                "extern `{endpoint}` declares {} parameters, called with {}",
                signature.params.len(),
                args.len()
            )
            .into());
        }
        if signature.result == ResolvedTy::Never {
            return Err(format!("extern `{endpoint}` cannot be declared to never return").into());
        }
        let result_ty = if signature.offload.is_some() {
            crate::offload_result(&signature.result)
        } else {
            signature.result.clone()
        };
        if self.ty(&expr.ty) != result_ty {
            return Err(format!(
                "extern `{endpoint}` returns `{}`, used as `{}`",
                signature.result.user_facing(),
                self.ty(&expr.ty).user_facing()
            )
            .into());
        }
        for ty in signature
            .params
            .iter()
            .map(|parameter| &parameter.ty)
            .chain(std::iter::once(&signature.result))
        {
            if *ty != ResolvedTy::Unit {
                self.service.require_type_facts(ty)?;
            }
        }
        let mut decisions = Vec::with_capacity(args.len());
        for (index, parameter) in signature.params.iter().enumerate() {
            let own = OwnKind::of_ty(&parameter.ty, self.service.checked_facts.rows())?;
            decisions.push(signature.param_decision(index, own));
        }
        let obligations = decisions
            .iter()
            .map(|decision| *decision != crate::BoundaryDecision::Copy)
            .collect::<Vec<_>>();
        let result_owned = signature.result != ResolvedTy::Unit
            && OwnKind::of_ty(&signature.result, self.service.checked_facts.rows())?
                == OwnKind::Owned;
        self.check_extern_declaration_ownership(&signature, &obligations, result_owned)?;
        if signature.offload.is_some() {
            let order = evaluation_sequence(evaluation_order, args.len());
            return self.lower_offload_call(expr.site, &signature, args, &order, result_ty);
        }
        let read_only = decisions
            .iter()
            .all(|decision| *decision != crate::BoundaryDecision::Move);
        let mut placed: Vec<Option<crate::BoundaryOperand>> = args.iter().map(|_| None).collect();
        let mut loans = Vec::new();
        let argument_loan_depth = self.argument_receiver_loans.len();
        let order = evaluation_sequence(evaluation_order, args.len());
        for (position, &index) in order.iter().enumerate() {
            let (arg, decision) = (&args[index], &decisions[index]);
            if signature.params[index].ownership == hew_types::ParameterOwnership::Consume {
                // Even a standard library pass-through ID can belong to a
                // resource that is responsible for releasing it.
                self.require_projection_transfer(arg)?;
            }
            let loan_floor = loans.len();
            let value = if *decision == crate::BoundaryDecision::Move {
                self.lower_consuming_value(arg)?
            } else {
                let stable_tail = self.later_arguments_leave(
                    arg,
                    order[position + 1..].iter().map(|&later| {
                        (
                            &args[later],
                            decisions[later] == crate::BoundaryDecision::Move,
                        )
                    }),
                )?;
                self.lower_call_read(arg, &mut loans, stable_tail, read_only)?
                    .value
            };
            placed[index] = Some(crate::BoundaryOperand {
                operand: Operand { value },
                decision: *decision,
            });
            self.argument_receiver_loans
                .extend_from_slice(&loans[loan_floor..]);
        }
        self.argument_receiver_loans.truncate(argument_loan_depth);
        let lowered_args: Vec<_> = placed.into_iter().flatten().collect();
        for argument in &lowered_args {
            if argument.decision == crate::BoundaryDecision::Move {
                self.owned_live.remove(&argument.operand.value);
            }
        }
        let live_at_call = self.owned_live.clone();
        // A bounded actor charges storage C built at the call; a refused
        // charge releases the result and faults with `HeapExceeded`.
        let publishes = result_owned
            && self
                .service
                .foreign_result_charges_budget(&signature.result)?;
        let (result, normal, continuation) = if signature.result == ResolvedTy::Unit {
            (
                CallResult::Unit,
                Edge {
                    target: self.new_block(Vec::new()),
                    args: Vec::new(),
                },
                None,
            )
        } else {
            let own = OwnKind::of_ty(&signature.result, self.service.checked_facts.rows())?;
            let raw = self.fresh_value();
            let continuation = self.fresh_value();
            let normal = self.new_block(vec![BlockArg {
                value: continuation,
                ty: signature.result.clone(),
                own,
            }]);
            (
                CallResult::Value(ValueDef {
                    id: raw,
                    ty: signature.result.clone(),
                    own,
                }),
                Edge {
                    target: normal,
                    args: vec![Operand { value: raw }],
                },
                Some(continuation),
            )
        };
        let id = OpId(self.ops);
        self.ops += 1;
        let normal_target = normal.target;
        let failure_block = publishes.then(|| self.new_block(Vec::new()));
        self.set_terminator_with_provenance(
            SemTerminator::ExternCall {
                id,
                signature: Box::new(signature),
                args: lowered_args,
                result,
                normal,
                unwind: failure_block.map_or(CallUnwind::NotApplicable, |target| {
                    CallUnwind::Cleanup(Edge {
                        target,
                        args: Vec::new(),
                    })
                }),
            },
            Provenance::Site(expr.site),
        )?;
        if let Some(block) = failure_block {
            self.current = block;
            self.owned_live = live_at_call.clone();
            self.end_call_loans(&loans)?;
            self.finish_fault_exit()?;
        }
        self.current = normal_target;
        self.owned_live = live_at_call;
        self.end_call_loans(&loans)?;
        if let Some(continuation) = continuation {
            let ty = self.value_ty(continuation).ok_or_else(|| {
                SirLoweringError::from("extern continuation lost its type".to_string())
            })?;
            if self.value_own_kind(continuation) == Some(OwnKind::Owned) {
                self.owned_live.insert(continuation, ty);
            }
        } else if value_required {
            return Err(
                format!("unit-valued extern `{endpoint}` cannot produce an SSA value").into(),
            );
        }
        Ok(continuation)
    }

    /// An `#[offload]` extern call parks its task while the pool runs it.
    ///
    /// Only the designated resource is lent through suspension. Both fault
    /// edges drain the job before ending that loan, just like native I/O.
    fn lower_offload_call(
        &mut self,
        site: hew_hir::SiteId,
        signature: &crate::ExternSignature,
        args: &[HirExpr],
        order: &[usize],
        result_ty: ResolvedTy,
    ) -> Result<Option<ValueId>, SirLoweringError> {
        self.service.require_variant_shape(&result_ty)?;
        let function = self.service.request_offload(signature)?;
        let mut loans = Vec::new();
        let mut inputs = self.lower_offload_inputs(signature, args, order, &mut loans)?;
        let timeout = if inputs.len() > signature.params.len() {
            inputs.pop().map(|arg| arg.operand.value)
        } else {
            None
        };
        let previous = self.enter_io_deadline(timeout)?;
        let live = self.owned_live.clone();
        let own = OwnKind::of_ty(&result_ty, self.service.checked_facts.rows())?;
        let raw = self.fresh_value();
        let value = self.fresh_value();
        let result = CallResult::Value(ValueDef {
            id: raw,
            ty: result_ty.clone(),
            own,
        });
        let normal = Edge {
            target: self.new_block(vec![BlockArg {
                value,
                ty: result_ty.clone(),
                own,
            }]),
            args: vec![Operand { value: raw }],
        };
        let cancel = self.new_block(Vec::new());
        let unwind = self.new_block(Vec::new());
        let normal_target = normal.target;
        self.set_terminator_with_provenance(
            SemTerminator::Suspend {
                kind: crate::SuspendKind::Offload { function },
                inputs,
                result,
                resumes: vec![normal],
                cancel: Edge {
                    target: cancel,
                    args: Vec::new(),
                },
                unwind: Edge {
                    target: unwind,
                    args: Vec::new(),
                },
            },
            Provenance::Site(site),
        )?;
        for cleanup in [cancel, unwind] {
            self.current = cleanup;
            self.owned_live = live.clone();
            self.unwind_io_deadline(previous)?;
            self.end_call_loans(&loans)?;
            self.finish_fault_exit()?;
        }
        self.current = normal_target;
        self.owned_live = live;
        self.leave_io_deadline(previous)?;
        self.end_call_loans(&loans)?;
        if own == OwnKind::Owned {
            self.owned_live.insert(value, result_ty);
        }
        Ok(Some(value))
    }

    /// Move independent copies into the job and retain the resource owner.
    fn lower_offload_inputs(
        &mut self,
        signature: &crate::ExternSignature,
        args: &[HirExpr],
        order: &[usize],
        loans: &mut Vec<ValueId>,
    ) -> Result<Vec<crate::BoundaryOperand>, SirLoweringError> {
        let depth = self.argument_receiver_loans.len();
        let mut placed: Vec<Option<crate::BoundaryOperand>> = args.iter().map(|_| None).collect();
        for &index in order {
            let argument = &args[index];
            if signature
                .offload
                .as_ref()
                .is_some_and(|job| job.borrows(index))
            {
                placed[index] = Some(crate::BoundaryOperand {
                    operand: self.lower_call_read(argument, loans, false, true)?,
                    decision: crate::BoundaryDecision::BorrowMut,
                });
                self.argument_receiver_loans.extend_from_slice(loans);
                continue;
            }
            let own = OwnKind::of_ty(
                signature
                    .params
                    .get(index)
                    .map_or(&ResolvedTy::Duration, |param| &param.ty),
                self.service.checked_facts.rows(),
            )?;
            let (value, decision) = if own == OwnKind::Owned {
                (
                    self.lower_consuming_value(argument)?,
                    crate::BoundaryDecision::Move,
                )
            } else {
                (
                    lower_initial_value_transfer(
                        self,
                        argument,
                        "offloaded call argument",
                        OwnedBindingUse::Copy,
                    )?,
                    crate::BoundaryDecision::Copy,
                )
            };
            placed[index] = Some(crate::BoundaryOperand {
                operand: Operand { value },
                decision,
            });
        }
        self.argument_receiver_loans.truncate(depth);
        let inputs: Vec<_> = placed.into_iter().flatten().collect();
        // Moved inputs belong to the job from submission on.
        for input in &inputs {
            if input.decision == crate::BoundaryDecision::Move {
                self.owned_live.remove(&input.operand.value);
            }
        }
        Ok(inputs)
    }
}

fn borrowed_state_error() -> SirLoweringError {
    SirLoweringError::Ownership {
        kind: SirOwnershipError::ConsumeBorrowed,
        message: "a loop walking an actor field, or a live loan of one, is held across a call \
                  to one of the actor's own methods that names that field and may change it; call \
                  the method after the loop or read ends"
            .to_string(),
        span: None,
        detail: None,
    }
}

fn aliased_argument_error() -> SirLoweringError {
    SirLoweringError::Ownership {
        kind: SirOwnershipError::MutateBorrowed,
        message: "this argument borrows part of what the call changes, and its type has no \
                  copy to pass instead; move it out before the call, or pass a value the call \
                  does not change"
            .to_string(),
        span: None,
        detail: None,
    }
}

fn borrowed_collection_error() -> SirLoweringError {
    SirLoweringError::Ownership {
        kind: SirOwnershipError::ConsumeBorrowed,
        message: "this collection is held by a loop walking it or by a live element loan, \
                  so it cannot be mutated or drained until that loop or read ends"
            .to_string(),
        span: None,
        detail: None,
    }
}

/// The link a written `LinkPartition` variant selects: `Crash` (declared
/// first) is the default link, `Unlink` the link a partition only removes.
fn link_partition_kind(choice: &HirExpr) -> Result<crate::LocalObservationKind, String> {
    match &choice.kind {
        HirExprKind::MachineVariantCtor {
            state_idx: 0,
            payload: None,
            ..
        } => Ok(crate::LocalObservationKind::Link),
        HirExprKind::MachineVariantCtor {
            state_idx: 1,
            payload: None,
            ..
        } => Ok(crate::LocalObservationKind::LinkUnlinkOnPartition),
        _ => Err("`link` partition choice is not a written `LinkPartition` variant".into()),
    }
}
