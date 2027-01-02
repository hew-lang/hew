//! A writable path holds each detached container and its resolved slot until
//! its child comes back. No borrowed address survives a call or suspension.

use super::projection::{OpenFields, OpenOwner};
use super::{AggregateSelection, BindingPlace, Builder};
use crate::{Operand, PlaceId, Provenance, SemOpKind, SirLoweringError, ValueId};
use hew_hir::{BindingId, HirExpr, HirExprKind, ResolvedRef};
use hew_types::{ResolvedTy, RuntimeCallFamily, WritableIndex};

#[derive(Clone)]
struct IndexedStep {
    expression: HirExpr,
    index: ValueId,
    /// Loans of a key with no copy, which end once its slot is open.
    key_loans: Vec<ValueId>,
    storage: WritableIndex,
    leaf_ty: ResolvedTy,
    projections: Vec<AggregateSelection>,
}

#[derive(Clone)]
pub(super) struct WritablePath {
    pub base: BindingPlace,
    steps: Vec<IndexedStep>,
}

#[derive(Clone)]
struct OpenSlot {
    operation: std::rc::Rc<HirExpr>,
    refill: RuntimeCallFamily,
    container: ValueId,
    position: ValueId,
    key: Option<ValueId>,
    fields: OpenFields,
}

#[derive(Clone)]
pub(super) struct Writeback {
    root: WritableRoot,
    frames: Vec<OpenSlot>,
}

impl Writeback {
    pub(super) fn held(&self) -> impl Iterator<Item = ValueId> + '_ {
        let owner = match &self.root {
            WritableRoot::Opened(owner) => Some(owner),
            WritableRoot::Place(_) => None,
        };
        owner
            .into_iter()
            .flat_map(OpenOwner::siblings)
            .chain(self.frames.iter().flat_map(|frame| {
                [frame.container, frame.position]
                    .into_iter()
                    .chain(frame.key)
                    .chain(frame.fields.siblings())
            }))
    }
}

#[derive(Clone)]
pub(super) enum WritableRoot {
    Place(PlaceId),
    Opened(OpenOwner),
}

impl Builder<'_, '_> {
    pub(super) fn resolve_writable_path(
        &mut self,
        target: &HirExpr,
    ) -> Result<WritablePath, SirLoweringError> {
        hew_parser::stack::ensure_sufficient_stack(|| self.resolve_writable_path_inner(target))
    }

    fn resolve_writable_path_inner(
        &mut self,
        target: &HirExpr,
    ) -> Result<WritablePath, SirLoweringError> {
        let (root, projections) = self.projection_chain(target)?;
        let (HirExprKind::Index { container, index }
        | HirExprKind::BorrowedIndex {
            container, index, ..
        }) = &root.kind
        else {
            return Ok(WritablePath {
                base: self.resolve_mutable_place(target)?,
                steps: Vec::new(),
            });
        };
        let mut path = self.resolve_writable_path(container)?;
        let storage = *self
            .service
            .module
            .indexed_place_operations
            .get(&root.site)
            .ok_or(SirLoweringError::from(
                "indexed writable path lacks its checked storage protocol",
            ))?;
        // The slot lookup only borrows its key. A key with no copy, such as
        // a resource held in a variable, stays on loan until its slot is
        // open rather than being copied.
        let index_ty = self.ty(&index.ty);
        self.service.require_type_facts(&index_ty)?;
        let mut key_loans = Vec::new();
        let index = if self.service.checked_facts.rows()[&hew_types::TypeInstanceKey(index_ty)]
            .clone
            == hew_types::CloneKind::None
        {
            let key = self.lower_borrowed_read(index, &mut key_loans)?.value;
            self.scope_loans.extend(key_loans.iter().copied());
            key
        } else {
            self.lower_expr(index)?
        };
        path.steps.push(IndexedStep {
            expression: root.clone(),
            index,
            key_loans,
            storage,
            leaf_ty: self.ty(&target.ty),
            projections,
        });
        Ok(path)
    }

    pub(super) fn path_is_indexed(path: &WritablePath) -> bool {
        !path.steps.is_empty()
    }

    pub(super) fn path_indices(path: &WritablePath) -> Vec<ValueId> {
        path.steps.iter().map(|step| step.index).collect()
    }

    pub(super) fn publish_writable(
        &mut self,
        root: WritableRoot,
        replacement: ValueId,
        provenance: &Provenance,
    ) -> Result<(), SirLoweringError> {
        match root {
            WritableRoot::Place(leaf) => {
                self.restore_taken_place(leaf, replacement, provenance.clone())
            }
            WritableRoot::Opened(owner) => self.close_owner(owner, replacement, provenance.clone()),
        }
    }

    fn with_slot_recovery<T>(
        &mut self,
        leaf: ValueId,
        writeback: &Writeback,
        lower: impl FnOnce(&mut Self) -> Result<T, SirLoweringError>,
    ) -> Result<T, SirLoweringError> {
        self.slot_recovery.push((leaf, writeback.clone()));
        let result = lower(self);
        self.slot_recovery.pop();
        result
    }

    pub(super) fn acquire_indexed_path(
        &mut self,
        path: WritablePath,
        provenance: &Provenance,
    ) -> Result<(ValueId, Writeback), SirLoweringError> {
        let base = &path.base;
        let (mut container, root) = if let Some(root) = self.whole_owner_root(base)? {
            let (field, owner) = self.open_owner(root, base, provenance)?;
            (field, WritableRoot::Opened(owner))
        } else {
            let place = self.owned_projection(base)?.ok_or(SirLoweringError::from(
                "indexed writable root has no owning seat",
            ))?;
            let value = self.emit_typed(
                provenance.clone(),
                &base.leaf_ty,
                SemOpKind::LoadTake { place },
            )?;
            (value, WritableRoot::Place(place))
        };
        let mut writeback = Writeback {
            root,
            frames: Vec::with_capacity(path.steps.len()),
        };
        for step in path.steps {
            let key_loans = step.key_loans.clone();
            // A failing open has not extracted anything. Refill just its
            // ancestors with the input receiver that the failure preserves.
            let (leaf, frame) = self.with_slot_recovery(container, &writeback, |builder| {
                builder.open_index(step, container, provenance)
            })?;
            self.scope_loans.retain(|loan| !key_loans.contains(loan));
            self.end_call_loans(&key_loans)?;
            writeback.frames.push(frame);
            container = leaf;
        }
        Ok((container, writeback))
    }

    fn open_index(
        &mut self,
        step: IndexedStep,
        container: ValueId,
        provenance: &Provenance,
    ) -> Result<(ValueId, OpenSlot), SirLoweringError> {
        let operands = [(0, container), (1, step.index)];
        let mut operation = step.expression;
        let Some((open, refill)) = step.storage.slot() else {
            // A byte is a scalar with no owner to move out.
            let value = self
                .lower_runtime_operation_with(
                    &operation,
                    RuntimeCallFamily::BytesIndex,
                    (&[], &[]),
                    true,
                    &operands,
                )?
                .ok_or(SirLoweringError::from("byte read has no value"))?;
            operation.ty = ResolvedTy::Unit;
            let (leaf, fields) = self.open_fields(value, &step.projections, provenance)?;
            return Ok((
                leaf,
                OpenSlot {
                    operation: operation.into(),
                    container,
                    position: step.index,
                    key: None,
                    refill: RuntimeCallFamily::BytesSet,
                    fields,
                },
            ));
        };
        let mut payload = vec![ResolvedTy::I64];
        if step.storage == WritableIndex::Map {
            payload.push(
                self.value_ty(step.index)
                    .ok_or(SirLoweringError::from("map key lacks a type"))?,
            );
        }
        payload.push(self.ty(&operation.ty));
        operation.ty = ResolvedTy::Tuple(payload);
        let pair = self
            .lower_runtime_operation_with(&operation, open, (&[], &[]), true, &operands)?
            .ok_or(SirLoweringError::from(
                "slot open lacks its receiver and payload",
            ))?;
        let pair_ty = self
            .value_ty(pair)
            .ok_or(SirLoweringError::from("slot result lacks a type"))?;
        let shape = self.service.require_aggregate_shape(&pair_ty)?;
        let pair = self.emit_destructure_value(pair, &pair_ty, shape, provenance.clone())?;
        let shape = self.service.require_aggregate_shape(&operation.ty)?;
        let fields =
            self.emit_destructure_value(pair[1].id, &operation.ty, shape, provenance.clone())?;
        let (key, element) = match fields.as_slice() {
            [_, element] => (None, element.id),
            [_, key, element] => (Some(key.id), element.id),
            _ => return Err("slot payload lacks its position and element".into()),
        };
        let (leaf, fields_open) = self.open_fields(element, &step.projections, provenance)?;
        operation.ty = ResolvedTy::Unit;
        Ok((
            leaf,
            OpenSlot {
                operation: operation.into(),
                container: pair[0].id,
                position: fields[0].id,
                key,
                refill,
                fields: fields_open,
            },
        ))
    }

    pub(super) fn publish_indexed_path(
        &mut self,
        mut writeback: Writeback,
        mut replacement: ValueId,
        provenance: &Provenance,
    ) -> Result<(), SirLoweringError> {
        while let Some(frame) = writeback.frames.pop() {
            let updated = self.close_fields(frame.fields, replacement, provenance)?;
            let mut args = vec![(0, frame.container), (1, frame.position)];
            if let Some(key) = frame.key {
                args.push((2, key));
            }
            args.push((args.len(), updated));
            let refill = |builder: &mut Self| {
                builder
                    .lower_runtime_operation_with(
                        &frame.operation,
                        frame.refill,
                        (&[], &[]),
                        false,
                        &args,
                    )?
                    .ok_or(SirLoweringError::from(
                        "refill did not return the updated receiver",
                    ))
            };
            replacement = if frame.refill == RuntimeCallFamily::BytesSet {
                self.with_slot_recovery(frame.container, &writeback, refill)?
            } else {
                refill(self)?
            };
        }
        self.publish_writable(writeback.root, replacement, provenance)
    }

    // Before evaluating a right operand that can use or replace this
    // binding, or transfer control out of the assignment, make its seat
    // whole. Other operands can run with the checked left operand in hand.
    fn independent_operand(expr: &HirExpr, root: BindingId, seat: bool) -> bool {
        let independent = |arg: &HirExpr| Self::independent_operand(arg, root, seat);
        hew_parser::stack::ensure_sufficient_stack(|| match &expr.kind {
            HirExprKind::Literal(_) => true,
            HirExprKind::BindingRef { resolved, .. } => *resolved != ResolvedRef::Binding(root),
            HirExprKind::FieldAccess { object, .. }
            | HirExprKind::TupleIndex { tuple: object, .. }
            | HirExprKind::SubsumedValue { source: object }
            | HirExprKind::Unary {
                operand: object, ..
            }
            | HirExprKind::NumericCast { value: object, .. } => independent(object),
            HirExprKind::Index { container, index }
            | HirExprKind::BorrowedIndex { container, index } => {
                independent(container) && independent(index)
            }
            HirExprKind::Call { callee, args, .. } => {
                // Actor helpers receive state implicitly. A call can observe
                // an actor field or mutable receiver without naming the root.
                !seat && independent(callee) && args.iter().all(independent)
            }
            HirExprKind::StructInit { fields, base, .. } => {
                fields.iter().all(|(_, value)| independent(value))
                    && base.as_deref().is_none_or(independent)
            }
            HirExprKind::Binary { first, steps } => {
                HirExprKind::binary_operands(first, steps).all(independent)
            }
            _ => false,
        })
    }

    /// The byte access left the buffer intact. Recovery needs to close
    /// only the owning slots above it, without issuing a fallible byte store.
    pub(super) fn recover_indexed_path(
        &mut self,
        mut writeback: Writeback,
        mut leaf: ValueId,
    ) -> Result<(), SirLoweringError> {
        if let Some(frame) = writeback
            .frames
            .pop_if(|frame| frame.refill == RuntimeCallFamily::BytesSet)
        {
            leaf = frame.container;
        }
        self.publish_indexed_path(writeback, leaf, &Provenance::Synthesized)
    }

    /// When the RHS can see the receiver, a clone-free left operand must
    /// stay in its collection. Lend it through the operator call, then end
    /// the loans before opening the path for replacement. Both traversals
    /// use the same evaluated indices.
    fn borrow_indexed_path(
        &mut self,
        path: &WritablePath,
        provenance: &Provenance,
    ) -> Result<ValueId, SirLoweringError> {
        use hew_types::runtime_call::{ArrayValueOp, MapValueOp, VecValueOp};
        let (HirExprKind::Index { container, .. } | HirExprKind::BorrowedIndex { container, .. }) =
            &path.steps[0].expression.kind
        else {
            return Err("indexed path lacks an indexed root".into());
        };
        let mut loans = Vec::new();
        let mut parent = self.lower_borrowed_read(container, &mut loans)?.value;
        self.scope_loans.extend(loans);
        for step in &path.steps {
            let family = match step.storage {
                WritableIndex::Vector => RuntimeCallFamily::Vector(VecValueOp::IndexBorrow),
                WritableIndex::Array => RuntimeCallFamily::Array(ArrayValueOp::IndexBorrow),
                WritableIndex::Map => RuntimeCallFamily::Map(MapValueOp::IndexBorrow),
                WritableIndex::Bytes => return Err("a byte cannot hold an affine value".into()),
            };
            let element = self
                .lower_runtime_operation_with(
                    &step.expression,
                    family,
                    (&[], &[]),
                    true,
                    &[(0, parent), (1, step.index)],
                )?
                .ok_or(SirLoweringError::from("indexed loan has no result"))?;
            if step.projections.is_empty() {
                parent = element;
                continue;
            }
            let mut fields = vec![element];
            self.borrow_fields(&mut fields, &step.projections, &step.leaf_ty, provenance)?;
            parent = *fields.last().expect("the element roots the field loans");
            // The runtime boundary already registered the element loan.
            self.scope_loans.extend(fields.into_iter().skip(1));
        }
        Ok(parent)
    }

    /// Whether the path ends at a plain field of a vector element that owns
    /// something else. Reading the field and writing it back then each open
    /// the slot for moves alone, which costs less than holding the element
    /// outside its vector while the operator runs.
    fn reads_plain_leaf(&mut self, path: &WritablePath) -> Result<bool, SirLoweringError> {
        let [step] = path.steps.as_slice() else {
            return Ok(false);
        };
        if !matches!(step.storage, WritableIndex::Vector | WritableIndex::Array) {
            return Ok(false);
        }
        let element = self.ty(&step.expression.ty);
        let mut plain = [false; 2];
        for (plain, ty) in plain.iter_mut().zip([&step.leaf_ty, &element]) {
            self.service.require_type_facts(ty)?;
            *plain = self.service.checked_facts.rows()[&hew_types::TypeInstanceKey(ty.clone())]
                .class
                == hew_types::ValueClass::BitCopy;
        }
        Ok(plain == [true, false])
    }

    pub(super) fn lower_indexed_compound(
        &mut self,
        target: &HirExpr,
        operator: hew_hir::HirCompoundOp,
        value: &HirExpr,
    ) -> Result<(), SirLoweringError> {
        let path = self.resolve_writable_path(target)?;
        let root = path.base.binding;
        let seat = matches!(self.binding_target(root)?, super::BindingTarget::Place(place) if self.is_seat(place));
        let provenance = Provenance::Site(target.site);
        let ty = self.ty(&target.ty);
        let keeps_open =
            Self::independent_operand(value, root, seat) && !self.reads_plain_leaf(&path)?;
        let (displaced, writeback, replacement) = if keeps_open {
            let (old, writeback) = self.acquire_indexed_path(path, &provenance)?;
            let replacement = self.with_slot_recovery(old, &writeback, |builder| {
                builder.compound_result(target, operator, old, value)
            })?;
            (old, writeback, replacement)
        } else {
            self.service.require_type_facts(&ty)?;
            let loan_floor = self.scope_loans.len();
            let left = if self.service.checked_facts.rows()[&hew_types::TypeInstanceKey(ty.clone())]
                .clone
                == hew_types::CloneKind::None
            {
                self.borrow_indexed_path(&path, &provenance)?
            } else {
                // A copyable operand can be snapshotted even if the RHS
                // replaces its entire collection or removes the entry.
                let (old, writeback) = self.acquire_indexed_path(path.clone(), &provenance)?;
                let left = if self.owned_live.contains_key(&old) {
                    self.with_slot_recovery(old, &writeback, |builder| {
                        builder.emit_typed(
                            provenance.clone(),
                            &ty,
                            SemOpKind::CopyValue {
                                source: Operand { value: old },
                            },
                        )
                    })?
                } else {
                    old
                };
                self.recover_indexed_path(writeback, old)?;
                left
            };
            let replacement = self.compound_result(target, operator, left, value)?;
            let loans = self.scope_loans.split_off(loan_floor);
            self.end_call_loans(&loans)?;
            let (current, writeback) = self.acquire_indexed_path(path, &provenance)?;
            (current, writeback, replacement)
        };
        self.publish_indexed_path(writeback, replacement, &provenance)?;
        if self.owned_live.contains_key(&displaced) {
            self.emit_destroy(displaced)?;
        }
        Ok(())
    }

    fn compound_result(
        &mut self,
        target: &HirExpr,
        operator: hew_hir::HirCompoundOp,
        left: ValueId,
        value: &HirExpr,
    ) -> Result<ValueId, SirLoweringError> {
        let ty = self.ty(&target.ty);
        let replacement = if let Some(dispatch) = operator.dispatch {
            // The displaced owner stays available for fault recovery even
            // when inference gives the operator an owning parameter.
            self.lower_arithmetic_call(target, dispatch, target, Some(left), value, &[])?
        } else {
            let lhs = Operand { value: left };
            let rhs = self.lower_read_operand(value, "compound right operand")?;
            let op = operator.op;
            if matches!(ty, ResolvedTy::String | ResolvedTy::Bytes) {
                let family = if ty == ResolvedTy::String {
                    RuntimeCallFamily::StringAppend
                } else {
                    RuntimeCallFamily::BytesAppend
                };
                let mut operation = target.clone();
                operation.ty = ResolvedTy::Unit;
                self.lower_runtime_operation_with(
                    &operation,
                    family,
                    (&[], &[]),
                    false,
                    &[(0, left), (1, rhs.value)],
                )?
                .ok_or(SirLoweringError::from("append lacks its updated receiver"))?
            } else if crate::checked_binary_failure_kinds(op, &ty).is_some() {
                self.lower_checked_binary(target, op, lhs, rhs)?
            } else {
                self.emit(target, SemOpKind::Binary { op, lhs, rhs })?
            }
        };
        Ok(replacement)
    }
}
