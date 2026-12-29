//! Array, tuple and aggregate construction/projection lowering.

use hew_hir::HirStmt;

use crate::{SirLoweringError, SirOwnershipError};

use super::{
    is_initial_value_type, lower_initial_value_transfer, require_initial_value_transfer,
    AggregateFieldRecipe, AggregateShapeRef, BindingTarget, Builder, HirDestructureField,
    HirDestructureSelector, HirExpr, HirExprKind, HirStmtKind, IntentKind, OpId, Operand, OwnKind,
    OwnedBindingUse, PlaceId, PlaceOrigin, Provenance, ResolvedRef, ResolvedTy, SemOp, SemOpKind,
    TypeInstanceKey, ValueDef, ValueId,
};

impl Builder<'_, '_> {
    pub(super) fn lower_array_make(
        &mut self,
        expr: &HirExpr,
        elements: &[HirExpr],
    ) -> Result<ValueId, SirLoweringError> {
        let ResolvedTy::Array(element_ty, length) = self.ty(&expr.ty) else {
            return Err("fixed array literal has no exact array type".into());
        };
        if usize::try_from(length).ok() != Some(elements.len()) {
            return Err("fixed array literal length differs from its checked type".into());
        }
        let mut fields = Vec::with_capacity(elements.len());
        for element in elements {
            if self.ty(&element.ty) != *element_ty {
                return Err("fixed array literal element differs from its checked type".into());
            }
            self.service.require_type_facts(&element_ty)?;
            let binding_use =
                if self.service.checked_facts.rows()[&TypeInstanceKey((*element_ty).clone())].clone
                    == hew_types::CloneKind::None
                {
                    OwnedBindingUse::Move
                } else {
                    OwnedBindingUse::Copy
                };
            let value =
                lower_initial_value_transfer(self, element, "fixed array element", binding_use)?;
            fields.push(Operand { value });
        }
        let consumed = fields.iter().map(|field| field.value).collect::<Vec<_>>();
        let result = self.emit(expr, SemOpKind::ArrayMake { fields })?;
        for value in consumed {
            self.owned_live.remove(&value);
        }
        Ok(result)
    }

    pub(super) fn lower_array_repeat(
        &mut self,
        expr: &HirExpr,
        seed: &HirExpr,
    ) -> Result<ValueId, SirLoweringError> {
        let ResolvedTy::Array(element_ty, length) = self.ty(&expr.ty) else {
            return Err("fixed array repeat has no exact array type".into());
        };
        if self.ty(&seed.ty) != *element_ty {
            return Err("fixed array repeat seed differs from its checked element type".into());
        }
        self.service.require_type_facts(&element_ty)?;
        let copy = self.service.checked_facts.rows()[&TypeInstanceKey((*element_ty).clone())].clone;
        if length > 1 && copy == hew_types::CloneKind::None {
            return Err("fixed array repeat requires Clone when its length exceeds one".into());
        }
        let value = lower_initial_value_transfer(
            self,
            seed,
            "fixed array repeat seed",
            if copy == hew_types::CloneKind::None {
                OwnedBindingUse::Move
            } else {
                OwnedBindingUse::Copy
            },
        )?;
        if length == 0 {
            if self.owned_live.contains_key(&value) {
                self.emit_destroy(value)?;
            }
            return self.emit(expr, SemOpKind::ArrayMake { fields: Vec::new() });
        }
        let result = self.emit(
            expr,
            SemOpKind::ArrayRepeat {
                value: Operand { value },
            },
        )?;
        self.owned_live.remove(&value);
        Ok(result)
    }

    /// Construct a tuple from exact semantic fields, including receiver transfers.
    pub(super) fn lower_tuple_make(
        &mut self,
        expr: &HirExpr,
        elements: &[HirExpr],
    ) -> Result<ValueId, SirLoweringError> {
        let tuple_ty = self.ty(&expr.ty);
        if tuple_ty == ResolvedTy::Unit && elements.is_empty() {
            return self.emit(expr, SemOpKind::ConstUnit);
        }
        let ResolvedTy::Tuple(expected_elements) = &tuple_ty else {
            return Err(format!(
                "tuple literal has non-tuple resolved type `{}` in SIR lowering",
                tuple_ty.user_facing()
            )
            .into());
        };
        if expected_elements.len() != elements.len() {
            return Err(format!(
                "tuple literal has {} element(s), but its resolved type `{}` has {} element type(s)",
                elements.len(),
                tuple_ty.user_facing(),
                expected_elements.len()
            ).into());
        }
        // The marked receiver occupies the writeback field of the established
        // dual return. The method result may itself mention Self; it keeps the
        // ordinary source copy policy and must not take the writeback receiver.
        let receiver_return = tuple_ty == self.ty(&self.function.return_ty)
            && self.function.var_self_receiver.is_some_and(|binding| {
                elements.get(1).is_some_and(|element| {
                    element.intent == IntentKind::Consume
                        && matches!(element.kind, HirExprKind::BindingRef { resolved: ResolvedRef::Binding(id), .. }
                            if id == binding)
                })
            });
        let mut lowered_elements = Vec::with_capacity(elements.len());
        for (index, (element, expected_ty)) in elements.iter().zip(expected_elements).enumerate() {
            let actual_ty = self.ty(&element.ty);
            if &actual_ty != expected_ty {
                return Err(format!(
                    "tuple literal element {index} has resolved type `{}`, expected `{}`",
                    actual_ty.user_facing(),
                    expected_ty.user_facing()
                )
                .into());
            }
            let value = if is_initial_value_type(&tuple_ty) && !receiver_return {
                self.lower_read_operand(element, &format!("tuple literal element {index}"))?
            } else {
                Operand {
                    value: lower_initial_value_transfer(
                        self,
                        element,
                        &format!("owned tuple field {index}"),
                        if receiver_return && index == 1 {
                            OwnedBindingUse::Move
                        } else {
                            OwnedBindingUse::Copy
                        },
                    )?,
                }
            };
            lowered_elements.push(value);
        }
        if is_initial_value_type(&tuple_ty) {
            self.emit(
                expr,
                SemOpKind::TupleMake {
                    elements: lowered_elements,
                },
            )
        } else {
            let shape = self.service.require_aggregate_shape(&tuple_ty)?;
            let consumed = lowered_elements
                .iter()
                .map(|field| field.value)
                .collect::<Vec<_>>();
            let aggregate = self.emit(
                expr,
                SemOpKind::AggregateMake {
                    shape,
                    fields: lowered_elements,
                },
            )?;
            for field in consumed {
                self.owned_live.remove(&field);
            }
            Ok(aggregate)
        }
    }

    pub(super) fn tuple_projection_index(
        &mut self,
        expr: &HirExpr,
        tuple_expr: &HirExpr,
        index: usize,
    ) -> Result<u32, SirLoweringError> {
        let tuple_ty = self.ty(&tuple_expr.ty);
        let ResolvedTy::Tuple(elements) = &tuple_ty else {
            return Err(format!(
                "tuple projection has non-tuple operand type `{}` in SIR lowering",
                tuple_ty.user_facing()
            )
            .into());
        };
        let expected_ty = elements.get(index).ok_or_else(|| {
            SirLoweringError::from(format!(
                "tuple projection index {index} is out of bounds for `{}` with {} element(s)",
                tuple_ty.user_facing(),
                elements.len()
            ))
        })?;
        let result_ty = self.ty(&expr.ty);
        if &result_ty != expected_ty {
            return Err(format!(
                "tuple projection index {index} from `{}` has result type `{}`, expected `{}`",
                tuple_ty.user_facing(),
                result_ty.user_facing(),
                expected_ty.user_facing()
            )
            .into());
        }
        let index = u32::try_from(index).map_err(|_| {
            SirLoweringError::from(
                "tuple projection index exceeds SIR's target-independent u32 field range"
                    .to_string(),
            )
        })?;
        Ok(index)
    }

    /// Lower a semantic tuple projection without exposing aggregate layout.
    pub(super) fn lower_tuple_get(
        &mut self,
        expr: &HirExpr,
        tuple_expr: &HirExpr,
        index: usize,
    ) -> Result<ValueId, SirLoweringError> {
        if let Some(place) = self.expression_projection(expr)? {
            return self.emit(expr, SemOpKind::LoadCopy { place });
        }
        let index = self.tuple_projection_index(expr, tuple_expr, index)?;
        let tuple_ty = self.ty(&tuple_expr.ty);
        if is_initial_value_type(&tuple_ty) {
            let tuple = self.lower_read_operand(tuple_expr, "tuple projection operand")?;
            return self.emit(expr, SemOpKind::TupleGet { tuple, index });
        }
        // A tuple that owns resources is borrowed for the read; only the
        // selected element is copied.
        let shape = self.service.require_aggregate_shape(&tuple_ty)?;
        let mut loans = Vec::new();
        let aggregate = self.lower_borrowed_read(tuple_expr, &mut loans)?;
        let value = self.emit(
            expr,
            SemOpKind::AggregateProjectCopy {
                shape,
                aggregate,
                field: index,
            },
        )?;
        self.end_call_loans(&loans)?;
        Ok(value)
    }

    pub(super) fn lower_initial_tuple_destructure(
        &mut self,
        value: &HirExpr,
        fields: &[HirDestructureField],
    ) -> Result<(), SirLoweringError> {
        let aggregate_ty = self.ty(&value.ty);
        let ResolvedTy::Tuple(field_tys) = &aggregate_ty else {
            return Err(format!(
                "irrefutable destructure has non-aggregate type `{}`",
                aggregate_ty.user_facing()
            )
            .into());
        };
        if fields.len() != field_tys.len() {
            return Err(format!(
                "tuple destructure for `{}` binds {} field(s), expected {}",
                aggregate_ty.user_facing(),
                fields.len(),
                field_tys.len()
            )
            .into());
        }
        require_initial_value_transfer(value.intent, &aggregate_ty, "tuple destructure source")?;
        let tuple = self.lower_expr(value)?;
        for (index, (field, expected_ty)) in fields.iter().zip(field_tys).enumerate() {
            let index = u32::try_from(index).map_err(|_| {
                SirLoweringError::from("tuple destructure index exceeds u32".to_string())
            })?;
            let expected_selector = HirDestructureSelector::Tuple(index);
            let Some(binding) = &field.binding else {
                if field.selector != expected_selector {
                    return Err(format!(
                        "tuple destructure field {index} has selector {:?}, expected {expected_selector:?}",
                        field.selector,
                    ).into());
                }
                continue;
            };
            let binding_ty = self.ty(&binding.ty);
            if field.selector != expected_selector || binding_ty != *expected_ty {
                return Err(format!(
                    "tuple destructure field {index} has selector {:?} and type `{}`, expected {:?} and `{}`",
                    field.selector,
                    binding_ty.user_facing(),
                    expected_selector,
                    expected_ty.user_facing()
                ).into());
            }
            let result = self.emit_typed(
                Provenance::Site(value.site),
                expected_ty,
                SemOpKind::TupleGet {
                    tuple: Operand { value: tuple },
                    index,
                },
            )?;
            self.bind_source_value(binding, result)?;
        }
        Ok(())
    }

    /// Lower one checker-normalized irrefutable aggregate pattern.
    ///
    /// A destructure names fields, not the whole value. When the source is an
    /// aggregate this body owns in place, each named field is read from its
    /// own place, so a field the pattern leaves alone stays initialized and
    /// readable afterwards - the same partition `let t = booking.ticket`
    /// already produces. A source with no place of its own (a temporary, a
    /// capture, an actor state seat) is transferred whole and taken apart,
    /// with every ordered field becoming a distinct SSA result so cleanup
    /// stays explicit on every path.
    #[expect(
        clippy::too_many_lines,
        reason = "one aggregate destructure transfers all selected field owners"
    )]
    pub(super) fn lower_destructure(
        &mut self,
        value: &HirExpr,
        fields: &[HirDestructureField],
        following: &[HirStmt],
    ) -> Result<(), SirLoweringError> {
        let aggregate_ty = self.ty(&value.ty);
        if is_initial_value_type(&aggregate_ty) {
            return self.lower_initial_tuple_destructure(value, fields);
        }

        let shape = self.service.require_aggregate_shape(&aggregate_ty)?;
        let recipes = crate::aggregate_field_recipes(
            shape,
            &aggregate_ty,
            &self.service.aggregate_shapes,
            self.service.checked_facts.rows(),
        )?;
        let expected_selectors = match shape {
            AggregateShapeRef::Tuple => (0..recipes.len())
                .map(|index| {
                    u32::try_from(index)
                        .map(HirDestructureSelector::Tuple)
                        .map_err(|_| {
                            SirLoweringError::from(
                                "tuple destructure index exceeds u32".to_string(),
                            )
                        })
                })
                .collect::<Result<Vec<_>, SirLoweringError>>()?,
            AggregateShapeRef::Record(id) => self
                .service
                .aggregate_shapes
                .get(
                    usize::try_from(id.0)
                        .map_err(|_| SirLoweringError::from("aggregate shape id exceeds usize"))?,
                )
                .ok_or_else(|| {
                    SirLoweringError::from(format!(
                        "aggregate shape {} disappeared during lowering",
                        id.0
                    ))
                })?
                .fields
                .iter()
                .map(|field| HirDestructureSelector::Record(field.name.clone()))
                .collect(),
        };
        if fields.len() != recipes.len() {
            return Err(format!(
                "aggregate destructure for `{}` binds {} field(s), expected {}",
                aggregate_ty.user_facing(),
                fields.len(),
                recipes.len()
            )
            .into());
        }
        for (index, ((field, recipe), expected_selector)) in fields
            .iter()
            .zip(&recipes)
            .zip(&expected_selectors)
            .enumerate()
        {
            if &field.selector != expected_selector {
                return Err(format!(
                    "aggregate destructure field {index} has selector {:?}, expected {expected_selector:?}",
                    field.selector,
                ).into());
            }
            let Some(binding) = &field.binding else {
                continue;
            };
            let binding_ty = self.ty(&binding.ty);
            if binding_ty != recipe.ty {
                return Err(format!(
                    "aggregate destructure field {index} has type `{}`, expected `{}`",
                    binding_ty.user_facing(),
                    recipe.ty.user_facing()
                )
                .into());
            }
        }

        // A loop's hidden item that its pattern takes apart moves into the
        // pattern whole, so no field is copied. An authored binding keeps
        // its value: the pattern copies what it names.
        let takes_carrier = value.intent == IntentKind::Consume && self.owns_carrier(value)?;
        if !takes_carrier
            && (self.destructure_in_place(value, shape, &recipes, fields)?
                || self.destructure_kept_elsewhere(value, shape, &recipes, fields, following)?)
        {
            return Ok(());
        }

        let aggregate = lower_initial_value_transfer(
            self,
            value,
            "aggregate destructure source",
            if takes_carrier {
                OwnedBindingUse::Move
            } else {
                OwnedBindingUse::Copy
            },
        )?;
        if self.value_own_kind(aggregate).is_none() {
            return Err(format!(
                "aggregate destructure source `{}` has no exact ownership facts",
                aggregate_ty.user_facing()
            )
            .into());
        }
        let results = self.emit_destructure_value(
            aggregate,
            &aggregate_ty,
            shape,
            Provenance::Site(value.site),
        )?;
        for (field, result) in fields.iter().zip(results) {
            if let Some(binding) = &field.binding {
                self.bind_source_value(binding, result.id)?;
            }
        }
        Ok(())
    }

    /// Whether `value` names a hidden carrier, which nothing else can name,
    /// that owns what it holds rather than a loan of an element the loop only
    /// borrows.
    fn owns_carrier(&mut self, value: &HirExpr) -> Result<bool, SirLoweringError> {
        let HirExprKind::BindingRef {
            resolved: ResolvedRef::Binding(binding),
            ..
        } = &value.kind
        else {
            return Ok(false);
        };
        let hidden = self
            .binding_declarations
            .get(binding)
            .is_some_and(|&declaration| {
                self.source_bindings[declaration].origin != crate::BindingOrigin::Authored
            });
        Ok(hidden
            && match self.binding_target(*binding)? {
                BindingTarget::Value(root) => self.value_own_kind(root) == Some(OwnKind::Owned),
                BindingTarget::Place(root) => {
                    self.places[root.0 as usize].origin == PlaceOrigin::Local
                }
            })
    }

    /// Read each named field of a destructure straight out of the source's own
    /// place, leaving the fields the pattern does not name initialized.
    ///
    /// Returns `false` when the source has no field places of its own, which
    /// is when the whole-value transfer above is the correct lowering.
    pub(super) fn destructure_in_place(
        &mut self,
        value: &HirExpr,
        shape: AggregateShapeRef,
        recipes: &[AggregateFieldRecipe],
        fields: &[HirDestructureField],
    ) -> Result<bool, SirLoweringError> {
        let Some(places) = self.aggregate_field_places(value, shape, recipes)? else {
            return Ok(false);
        };
        for ((field, recipe), place) in fields.iter().zip(recipes).zip(places) {
            let Some(binding) = &field.binding else {
                continue;
            };
            if field.nested {
                self.bind_source_target(binding, BindingTarget::Place(place))?;
                continue;
            }
            let result = self.read_pattern_part(value.site, place, recipe)?;
            self.bind_source_value(binding, result)?;
        }
        Ok(true)
    }

    /// Read one part a pattern binds out of its place. A part with a copy is
    /// copied, and the copy becomes a move when nothing reads the part again.
    pub(super) fn read_pattern_part(
        &mut self,
        site: hew_hir::SiteId,
        place: PlaceId,
        recipe: &AggregateFieldRecipe,
    ) -> Result<ValueId, SirLoweringError> {
        let kind = if recipe.clone == hew_types::CloneKind::None {
            SemOpKind::LoadTake { place }
        } else {
            SemOpKind::LoadCopy { place }
        };
        self.emit_typed(Provenance::Pattern(site), &recipe.ty, kind)
    }

    /// Copy the named fields of an aggregate another owner keeps, such as a
    /// closure environment, when the pattern takes none that has no copy. A
    /// nested pattern reads its own part through a loan, and the loans end once
    /// its last part is read.
    ///
    /// Returns `false` when the pattern needs the value itself.
    fn destructure_kept_elsewhere(
        &mut self,
        source: &HirExpr,
        shape: AggregateShapeRef,
        recipes: &[AggregateFieldRecipe],
        fields: &[HirDestructureField],
        following: &[HirStmt],
    ) -> Result<bool, SirLoweringError> {
        let ty = self.ty(&source.ty);
        if self.destructure_takes_field(fields, following)?
            || !self.aggregate_kept_elsewhere(source, shape, &ty)?
        {
            return Ok(false);
        }
        if let HirExprKind::BindingRef {
            resolved: ResolvedRef::Binding(carrier),
            ..
        } = &source.kind
        {
            self.pattern_carriers.remove(carrier);
        }
        let mut loans = Vec::new();
        let aggregate = self.lower_borrowed_read(source, &mut loans)?;
        self.pattern_loans.append(&mut loans);
        let provenance = Provenance::Site(source.site);
        for (index, (field, recipe)) in fields.iter().zip(recipes).enumerate() {
            let Some(binding) = &field.binding else {
                continue;
            };
            let field = u32::try_from(index)
                .map_err(|_| SirLoweringError::from("aggregate field exceeds u32"))?;
            let aggregate = aggregate.clone();
            if recipe.own != OwnKind::Owned {
                let kind = SemOpKind::AggregateProjectCopy {
                    shape,
                    aggregate,
                    field,
                };
                let value = self.emit_typed(provenance.clone(), &recipe.ty, kind)?;
                self.bind_source_value(binding, value)?;
                continue;
            }
            let kind = SemOpKind::AggregateProjectBorrow {
                shape,
                aggregate,
                field,
            };
            let loan = self.emit_typed(provenance.clone(), &recipe.ty, kind)?;
            if recipe.clone == hew_types::CloneKind::None {
                self.pattern_loans.push(loan);
                self.pattern_carriers.insert(binding.id);
                self.bind_source_target(binding, BindingTarget::Value(loan))?;
                continue;
            }
            let kind = SemOpKind::CopyValue {
                source: Operand { value: loan },
            };
            let value = self.emit_typed(provenance.clone(), &recipe.ty, kind)?;
            self.end_call_loans(&[loan])?;
            self.bind_source_value(binding, value)?;
        }
        if self.pattern_carriers.is_empty() {
            let loans = std::mem::take(&mut self.pattern_loans);
            self.end_call_loans(&loans)?;
        }
        Ok(true)
    }

    /// Whether `source` names an aggregate with no copy whose fields are not
    /// places of this body: a capture, a borrowed parameter or actor state. A
    /// resource or linear value is never read apart; a pattern takes it.
    pub(super) fn aggregate_kept_elsewhere(
        &mut self,
        source: &HirExpr,
        shape: AggregateShapeRef,
        ty: &ResolvedTy,
    ) -> Result<bool, SirLoweringError> {
        if self.never_read_apart(shape) || !self.has_no_copy(ty) {
            return Ok(false);
        }
        let Some(place) = self.resolve_binding_place(source)? else {
            return Ok(false);
        };
        Ok(match self.binding_target(place.binding)? {
            BindingTarget::Value(root) => self.value_own_kind(root) == Some(OwnKind::Guaranteed),
            BindingTarget::Place(root) => matches!(
                self.places[root.0 as usize].origin,
                PlaceOrigin::Capture { .. } | PlaceOrigin::ActorState { .. }
            ),
        })
    }

    fn never_read_apart(&self, shape: AggregateShapeRef) -> bool {
        matches!(shape, AggregateShapeRef::Record(id) if crate::projection::keeps_whole_owner(
            self.service.aggregate_shapes[id.0 as usize].marker,
            false,
        ))
    }

    /// Whether a destructure names a field that has no copy. The statements
    /// after it hold the patterns nested in it.
    pub(super) fn destructure_takes_field(
        &mut self,
        fields: &[HirDestructureField],
        following: &[HirStmt],
    ) -> Result<bool, SirLoweringError> {
        for field in fields {
            let Some(binding) = &field.binding else {
                continue;
            };
            let takes = if field.nested {
                self.name_takes_field(binding.id, &binding.ty, following)?
            } else {
                self.has_no_copy(&self.ty(&binding.ty))
            };
            if takes {
                return Ok(true);
            }
        }
        Ok(false)
    }

    /// Whether a pattern's name takes a value with no copy. A name that only
    /// carries a nested pattern takes what that pattern's names take, or the
    /// whole of a resource or linear value the pattern opens.
    pub(super) fn name_takes_field(
        &mut self,
        name: hew_hir::BindingId,
        ty: &ResolvedTy,
        following: &[HirStmt],
    ) -> Result<bool, SirLoweringError> {
        let ty = self.ty(ty);
        if !self.has_no_copy(&ty) {
            return Ok(false);
        }
        let nested = following.iter().enumerate().find_map(|(index, statement)| {
            let HirStmtKind::Destructure { value, fields } = &statement.kind else {
                return None;
            };
            matches!(
                &value.kind,
                HirExprKind::BindingRef {
                    resolved: ResolvedRef::Binding(source),
                    ..
                } if *source == name
            )
            .then(|| (fields, &following[index + 1..]))
        });
        match nested {
            Some((fields, following)) => {
                let shape = self.service.require_aggregate_shape(&ty)?;
                Ok(self.never_read_apart(shape)
                    || self.destructure_takes_field(fields, following)?)
            }
            None => Ok(true),
        }
    }

    /// The ordered field places of an aggregate expression this body owns in
    /// place, or `None` when the expression names no such partition.
    pub(super) fn aggregate_field_places(
        &mut self,
        source: &HirExpr,
        shape: AggregateShapeRef,
        recipes: &[AggregateFieldRecipe],
    ) -> Result<Option<Vec<PlaceId>>, SirLoweringError> {
        let Some(root) = self.resolve_binding_place(source)? else {
            return Ok(None);
        };
        let aggregate_ty = self.ty(&source.ty);
        let mut places = Vec::with_capacity(recipes.len());
        for index in 0..recipes.len() {
            let mut leaf = root.clone();
            leaf.projections.push((aggregate_ty.clone(), shape, index));
            let Some(place) = self.owned_projection(&leaf)? else {
                return Ok(None);
            };
            places.push(place);
        }
        Ok(Some(places))
    }

    pub(super) fn emit_destructure_value(
        &mut self,
        aggregate: ValueId,
        ty: &ResolvedTy,
        shape: AggregateShapeRef,
        provenance: Provenance,
    ) -> Result<Vec<ValueDef>, SirLoweringError> {
        let recipes = crate::aggregate_field_recipes(
            shape,
            ty,
            &self.service.aggregate_shapes,
            self.service.checked_facts.rows(),
        )?;
        let mut results = Vec::with_capacity(recipes.len());
        for recipe in &recipes {
            self.service.require_type_facts(&recipe.ty)?;
            results.push(ValueDef {
                id: self.fresh_value(),
                ty: recipe.ty.clone(),
                own: recipe.own,
            });
        }
        let operation = SemOp {
            id: OpId(self.ops),
            results: results.clone(),
            kind: SemOpKind::Destructure {
                shape,
                aggregate: Operand { value: aggregate },
            },
            provenance,
        };
        self.append_op(operation)?;
        self.ops += 1;
        self.owned_live.remove(&aggregate);
        for result in &results {
            if result.own == OwnKind::Owned {
                self.owned_live.insert(result.id, result.ty.clone());
            }
        }
        Ok(results)
    }

    pub(super) fn coerce_tuple(
        &mut self,
        value: ValueId,
        source: &ResolvedTy,
        target: &ResolvedTy,
        target_fields: &[ResolvedTy],
        provenance: Provenance,
    ) -> Result<ValueId, SirLoweringError> {
        let fields = self.emit_destructure_value(
            value,
            source,
            AggregateShapeRef::Tuple,
            provenance.clone(),
        )?;
        let mut coerced = Vec::with_capacity(fields.len());
        for (field, ty) in fields.into_iter().zip(target_fields) {
            coerced.push(Operand {
                value: self.coerce_value(field.id, ty, provenance.clone())?,
            });
        }
        let kind = if is_initial_value_type(target) {
            SemOpKind::TupleMake { elements: coerced }
        } else {
            let shape = self.service.require_aggregate_shape(target)?;
            for field in &coerced {
                self.owned_live.remove(&field.value);
            }
            SemOpKind::AggregateMake {
                shape,
                fields: coerced,
            }
        };
        self.emit_typed(provenance, target, kind)
    }

    /// Lower one named aggregate construction in source evaluation order,
    /// then present its operands in the declaration's exact field order.
    ///
    /// A functional update evaluates its base first: in `R { x: v, ..base }`
    /// the base is read before `v`, and it fills every field the literal does
    /// not name. A base that is
    /// consumed - a temporary, or a value with a non-copyable carried field -
    /// is destructured so the carried fields transfer and the overridden ones
    /// are destroyed here. Any other base is only read: every carried field
    /// is an independent copy and the base stays live for its owner.
    pub(super) fn lower_aggregate_make(
        &mut self,
        expr: &HirExpr,
        fields: &[(String, HirExpr)],
        base: Option<&HirExpr>,
    ) -> Result<ValueId, SirLoweringError> {
        let aggregate_ty = self.ty(&expr.ty);
        let shape = self.service.require_aggregate_shape(&aggregate_ty)?;
        let AggregateShapeRef::Record(id) = shape else {
            return Err(
                "struct initializer resolved to a non-record aggregate shape"
                    .to_string()
                    .into(),
            );
        };
        let declared_fields = self
            .service
            .aggregate_shapes
            .get(
                usize::try_from(id.0)
                    .map_err(|_| SirLoweringError::from("aggregate shape id exceeds usize"))?,
            )
            .ok_or_else(|| {
                SirLoweringError::from(format!(
                    "aggregate shape {} disappeared during lowering",
                    id.0
                ))
            })?
            .fields
            .clone();
        let mut ordered = vec![None; declared_fields.len()];
        // The base is evaluated where it is written, among the fields, and
        // supplies the fields the literal does not name.
        let carried: Vec<bool> = declared_fields
            .iter()
            .map(|declared| !fields.iter().any(|(name, _)| *name == declared.name))
            .collect();
        // The base is evaluated first, wherever it is written, so the
        // literal reads the way `hew fmt` writes it. A base the literal moves
        // out of a variable moves last instead, as a consumed argument does,
        // so the fields may still read it. A field that may change the
        // variable leaves the base where it is written, so the literal keeps
        // the value the variable had.
        let mut base = base;
        if let Some(source) = base {
            let moves_last = Self::variable_root(source).is_some_and(|binding| {
                !fields
                    .iter()
                    .any(|(_, field)| Self::may_change_binding(field, binding))
            }) && self.update_base_transfers(&aggregate_ty, shape, &carried)?;
            if !moves_last {
                self.lower_aggregate_update_base(
                    source,
                    &aggregate_ty,
                    shape,
                    &carried,
                    &mut ordered,
                )?;
                base = None;
            }
        }
        for (name, field) in fields {
            let index = declared_fields
                .iter()
                .position(|declared| declared.name == *name)
                .ok_or_else(|| {
                    SirLoweringError::from(format!(
                        "record initializer field `{name}` is absent from exact shape `{}`",
                        aggregate_ty.user_facing()
                    ))
                })?;
            if ordered[index].is_some() {
                return Err(format!("record initializer repeats field `{name}`").into());
            }
            let value = lower_initial_value_transfer(
                self,
                field,
                &format!("owned record field `{name}`"),
                OwnedBindingUse::Copy,
            )?;
            ordered[index] = Some(Operand {
                value: self.coerce_value(
                    value,
                    &declared_fields[index].ty,
                    Provenance::Site(field.site),
                )?,
            });
        }
        if let Some(base) = base {
            self.lower_aggregate_update_base(base, &aggregate_ty, shape, &carried, &mut ordered)?;
        }
        let fields = ordered
            .into_iter()
            .zip(&declared_fields)
            .map(|(operand, declared)| {
                operand.ok_or_else(|| {
                    SirLoweringError::from(format!(
                        "record initializer omits field `{}` from exact shape `{}`",
                        declared.name,
                        aggregate_ty.user_facing()
                    ))
                })
            })
            .collect::<Result<Vec<_>, SirLoweringError>>()?;
        let consumed = fields.iter().map(|field| field.value).collect::<Vec<_>>();
        let aggregate = self.emit(expr, SemOpKind::AggregateMake { shape, fields })?;
        for field in consumed {
            self.owned_live.remove(&field);
        }
        Ok(aggregate)
    }

    /// Whether a functional update must move its base: a field it carries
    /// has no copy.
    fn update_base_transfers(
        &mut self,
        aggregate_ty: &ResolvedTy,
        shape: AggregateShapeRef,
        carried: &[bool],
    ) -> Result<bool, SirLoweringError> {
        let recipes = crate::aggregate_field_recipes(
            shape,
            aggregate_ty,
            &self.service.aggregate_shapes,
            self.service.checked_facts.rows(),
        )?;
        for (index, recipe) in recipes.iter().enumerate() {
            if !carried[index] || recipe.own != OwnKind::Owned {
                continue;
            }
            self.service.require_type_facts(&recipe.ty)?;
            if self.service.checked_facts.rows()[&TypeInstanceKey(recipe.ty.clone())].clone
                == hew_types::CloneKind::None
            {
                return Ok(true);
            }
        }
        Ok(false)
    }

    /// The binding `expr` names, directly or through fields of it.
    fn variable_root(expr: &HirExpr) -> Option<hew_hir::BindingId> {
        match &expr.kind {
            HirExprKind::FieldAccess { object, .. }
            | HirExprKind::TupleIndex { tuple: object, .. }
            | HirExprKind::SubsumedValue { source: object } => Self::variable_root(object),
            HirExprKind::BindingRef {
                resolved: hew_hir::ResolvedRef::Binding(binding),
                ..
            } => Some(*binding),
            _ => None,
        }
    }

    /// Fill every field the update leaves unnamed from its base.
    pub(super) fn lower_aggregate_update_base(
        &mut self,
        base: &HirExpr,
        aggregate_ty: &ResolvedTy,
        shape: AggregateShapeRef,
        carried: &[bool],
        ordered: &mut [Option<Operand>],
    ) -> Result<(), SirLoweringError> {
        if self.ty(&base.ty) != *aggregate_ty {
            return Err(format!(
                "functional update base `{}` differs from the constructed `{}`",
                self.ty(&base.ty).user_facing(),
                aggregate_ty.user_facing()
            )
            .into());
        }
        let recipes = crate::aggregate_field_recipes(
            shape,
            aggregate_ty,
            &self.service.aggregate_shapes,
            self.service.checked_facts.rows(),
        )?;
        let transfer_only = self.update_base_transfers(aggregate_ty, shape, carried)?;
        let provenance = Provenance::Site(base.site);
        let live_before: std::collections::HashSet<_> = self.owned_live.keys().copied().collect();
        let mut loans = Vec::new();
        let source = if transfer_only {
            let value = lower_initial_value_transfer(
                self,
                base,
                "functional update base",
                OwnedBindingUse::Move,
            )?;
            if self.value_own_kind(value) != Some(OwnKind::Owned) {
                return Err(SirLoweringError::Ownership { kind: SirOwnershipError::ConsumeBorrowed, message: "functional update of a borrowed base cannot transfer its non-copyable fields"
                        .into(), span: None, detail: None });
            }
            value
        } else {
            self.lower_borrowed_read(base, &mut loans)?.value
        };
        let consumed = self.owned_live.contains_key(&source) && !live_before.contains(&source);
        if consumed {
            let results = self.emit_destructure_value(source, aggregate_ty, shape, provenance)?;
            for (index, result) in results.into_iter().enumerate() {
                if carried[index] {
                    ordered[index] = Some(Operand { value: result.id });
                } else if result.own == OwnKind::Owned {
                    self.emit_destroy(result.id)?;
                }
            }
        } else {
            for (index, recipe) in recipes.iter().enumerate() {
                if !carried[index] {
                    continue;
                }
                let field = u32::try_from(index)
                    .map_err(|_| SirLoweringError::from("aggregate field exceeds u32"))?;
                let value = self.emit_typed(
                    provenance.clone(),
                    &recipe.ty,
                    SemOpKind::AggregateProjectCopy {
                        shape,
                        aggregate: Operand { value: source },
                        field,
                    },
                )?;
                ordered[index] = Some(Operand { value });
            }
        }
        self.end_call_loans(&loans)
    }

    /// Resolve a named projection once for both owned and borrowed reads.
    pub(super) fn aggregate_projection_shape(
        &mut self,
        expr: &HirExpr,
        object: &HirExpr,
        field: &str,
    ) -> Result<(AggregateShapeRef, u32), SirLoweringError> {
        let aggregate_ty = self.ty(&object.ty);
        let shape = self.service.require_aggregate_shape(&aggregate_ty)?;
        let AggregateShapeRef::Record(id) = shape else {
            return Err(
                "named field access resolved to a non-record aggregate shape"
                    .to_string()
                    .into(),
            );
        };
        let descriptor = self
            .service
            .aggregate_shapes
            .get(
                usize::try_from(id.0)
                    .map_err(|_| SirLoweringError::from("aggregate shape id exceeds usize"))?,
            )
            .ok_or_else(|| {
                SirLoweringError::from(format!(
                    "aggregate shape {} disappeared during lowering",
                    id.0
                ))
            })?;
        let index = descriptor
            .fields
            .iter()
            .position(|candidate| candidate.name == field)
            .ok_or_else(|| {
                SirLoweringError::from(format!(
                    "field `{field}` is absent from exact aggregate shape `{}`",
                    aggregate_ty.user_facing()
                ))
            })?;
        let expected_ty = descriptor.fields[index].ty.clone();
        let result_ty = self.ty(&expr.ty);
        if !crate::call_boundary_types_match(&result_ty, &expected_ty) {
            return Err(format!(
                "field `{field}` from `{}` has `{}`, expected `{}`",
                aggregate_ty.user_facing(),
                result_ty.user_facing(),
                expected_ty.user_facing()
            )
            .into());
        }
        Ok((
            shape,
            u32::try_from(index)
                .map_err(|_| SirLoweringError::from("aggregate field index exceeds u32"))?,
        ))
    }

    /// Lower an ordinary named-field read as an explicit independent copy.
    pub(super) fn lower_aggregate_project(
        &mut self,
        expr: &HirExpr,
        object: &HirExpr,
        field: &str,
    ) -> Result<ValueId, SirLoweringError> {
        if let Some(place) = self.expression_projection(expr)? {
            return self.emit(expr, SemOpKind::LoadCopy { place });
        }
        let (shape, field) = self.aggregate_projection_shape(expr, object, field)?;
        let mut loans = Vec::new();
        let aggregate = self.lower_borrowed_read(object, &mut loans)?;
        let value = self.emit(
            expr,
            SemOpKind::AggregateProjectCopy {
                shape,
                aggregate,
                field,
            },
        )?;
        self.end_call_loans(&loans)?;
        Ok(value)
    }
}
