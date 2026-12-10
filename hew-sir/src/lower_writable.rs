//! Indexed writable paths materialize semantic values and publish them from
//! the leaf outwards. Runtime calls retain ownership of COW and failure rules.
use crate::{SirLoweringError, SirOwnershipError};

use super::projection::OpenOwner;
use super::{AggregateSelection, BindingPlace, Builder};
use crate::{Operand, OwnKind, PlaceId, Provenance, SemOpKind, ValueId};
use hew_hir::{HirExpr, HirExprKind};
use hew_types::{ResolvedTy, RuntimeCallFamily};

#[derive(Clone)]
pub(super) struct IndexedStep {
    expression: HirExpr,
    index: ValueId,
    read: RuntimeCallFamily,
    update: RuntimeCallFamily,
    projections: Vec<AggregateSelection>,
}

pub(super) struct WritablePath {
    pub base: BindingPlace,
    steps: Vec<IndexedStep>,
}

#[derive(Clone)]
pub(super) struct Writeback {
    root: WritableRoot,
    frames: Vec<(IndexedStep, ValueId, ValueId)>,
}

impl Writeback {
    /// The collections and elements the path holds until it publishes.
    pub(super) fn held(&self) -> impl Iterator<Item = ValueId> + '_ {
        self.frames
            .iter()
            .flat_map(|(_, container, element)| [*container, *element])
    }

    /// The place the path took its collection from, which a fault before
    /// the path publishes puts the collection back into.
    pub(super) fn taken_root(&self) -> Option<PlaceId> {
        match self.root {
            WritableRoot::Place { leaf, taken: true } => Some(leaf),
            _ => None,
        }
    }
}

/// Where a writable path publishes its updated leaf.
#[derive(Clone)]
pub(super) enum WritableRoot {
    /// A place of this body. `taken` marks a place the mutation took, which
    /// is re-initialized rather than assigned.
    Place { leaf: PlaceId, taken: bool },
    /// A field beneath a whole owner. The mutation ran on a copy of the
    /// field, which is assigned back through the owner.
    WholeOwner { root: PlaceId, base: BindingPlace },
    /// A field beneath an owner the mutation opened: the owner is closed
    /// around the updated field.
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
        if matches!(root.kind, HirExprKind::BorrowedIndex { .. }) {
            return Err(SirLoweringError::Ownership { kind: SirOwnershipError::ConsumeBorrowed, message: "an affine collection element is borrowed; a writable path requires a semantic copy".into(), span: None, detail: None });
        }
        let HirExprKind::Index { container, index } = &root.kind else {
            return Ok(WritablePath {
                base: self.resolve_mutable_place(target)?,
                steps: Vec::new(),
            });
        };
        let mut path = self.resolve_writable_path(container)?;
        let (read, update) = self
            .service
            .module
            .indexed_place_operations
            .get(&root.site)
            .copied()
            .ok_or(SirLoweringError::from(
                "indexed writable path has no checker-selected replacement contract",
            ))?;
        let index = self.lower_expr(index)?;
        path.steps.push(IndexedStep {
            expression: root.clone(),
            index,
            read,
            update,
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

    /// The container an indexed path starts from, and where the updated
    /// container is published. Beneath a whole owner the path reads and
    /// updates a copy of its container, so a failing step leaves the owner as
    /// it was. Taking a container from its own seat avoids an extra owner,
    /// permitting an in-place update when uniquely owned. Existing snapshots
    /// still require copy-on-write isolation.
    pub(super) fn stage_indexed_base(
        &mut self,
        base: &BindingPlace,
        provenance: &Provenance,
    ) -> Result<(ValueId, WritableRoot), SirLoweringError> {
        if let Some(root) = self.whole_owner_root(base)? {
            let container =
                self.copy_through_whole_owner(root, base, provenance, "an indexed update")?;
            return Ok((
                container,
                WritableRoot::WholeOwner {
                    root,
                    base: base.clone(),
                },
            ));
        }
        let leaf = self.owned_projection(base)?.ok_or(SirLoweringError::from(
            "indexed writable root has no owning seat",
        ))?;
        let container = self.take_indexed_container(leaf, &base.leaf_ty, provenance)?;
        Ok((container, WritableRoot::Place { leaf, taken: true }))
    }

    /// Take the collection an indexed path updates out of its seat. Until the
    /// path publishes, a fault puts the collection back unchanged, so the seat
    /// is whole on every edge: a `var self` method hands its receiver back and
    /// an actor releases its state once.
    pub(super) fn take_indexed_container(
        &mut self,
        leaf: PlaceId,
        ty: &ResolvedTy,
        provenance: &Provenance,
    ) -> Result<ValueId, SirLoweringError> {
        let container =
            self.emit_typed(provenance.clone(), ty, SemOpKind::LoadTake { place: leaf })?;
        self.fault_restores.push((container, leaf));
        Ok(container)
    }

    /// Put every collection an unpublished indexed path took back into its
    /// seat on a fault edge.
    pub(super) fn restore_indexed_containers(&mut self) -> Result<(), SirLoweringError> {
        for (container, leaf) in self.fault_restores.clone() {
            if self.owned_live.contains_key(&container) {
                self.restore_taken_place(leaf, container, Provenance::Synthesized)?;
            }
        }
        Ok(())
    }

    pub(super) fn publish_writable(
        &mut self,
        root: WritableRoot,
        replacement: ValueId,
        provenance: &Provenance,
    ) -> Result<(), SirLoweringError> {
        match root {
            WritableRoot::Place { leaf, taken: true } => {
                self.fault_restores.retain(|(_, taken)| *taken != leaf);
                self.restore_taken_place(leaf, replacement, provenance.clone())
            }
            WritableRoot::Place { leaf, taken: false } => {
                self.store_projected(leaf, replacement, provenance.clone())
            }
            WritableRoot::WholeOwner { root, base } => {
                self.assign_through_whole_owner(root, &base, replacement, provenance.clone())
            }
            WritableRoot::Opened(owner) => self.close_owner(owner, replacement, provenance.clone()),
        }
    }

    pub(super) fn acquire_indexed_path(
        &mut self,
        path: WritablePath,
        mut container: ValueId,
        root: WritableRoot,
        take: bool,
        provenance: &Provenance,
    ) -> Result<(ValueId, Writeback), SirLoweringError> {
        let count = path.steps.len();
        let mut frames = Vec::with_capacity(count);
        for (at, step) in path.steps.into_iter().enumerate() {
            let HirExprKind::Index {
                container: source,
                index,
            } = &step.expression.kind
            else {
                unreachable!()
            };
            let element = self
                .lower_runtime_operation_with(
                    &step.expression,
                    step.read,
                    (&[source, index], &[]),
                    true,
                    &[(0, container), (1, step.index)],
                )?
                .ok_or(SirLoweringError::from(
                    "indexed writable path read has no value",
                ))?;
            let leaf =
                self.read_writable_element(element, &step, take && at + 1 == count, provenance)?;
            frames.push((step, container, element));
            container = leaf;
        }
        Ok((container, Writeback { root, frames }))
    }

    fn read_writable_element(
        &mut self,
        element: ValueId,
        step: &IndexedStep,
        take: bool,
        provenance: &Provenance,
    ) -> Result<ValueId, SirLoweringError> {
        if step.projections.is_empty() {
            return Ok(element);
        }
        let ty = self.ty(&step.expression.ty);
        if self.value_own_kind(element) == Some(OwnKind::None) {
            let mut value = element;
            for (ty, shape, index) in &step.projections {
                value =
                    self.emit_destructure_value(value, ty, *shape, provenance.clone())?[*index].id;
            }
            return Ok(value);
        }
        let place = self.value_projection_place(element, &ty, &step.projections)?;
        let leaf_ty = self.places[place.0 as usize].ty.clone();
        self.emit_typed(
            provenance.clone(),
            &leaf_ty,
            if take {
                SemOpKind::LoadTake { place }
            } else {
                SemOpKind::LoadCopy { place }
            },
        )
    }

    pub(super) fn publish_indexed_path(
        &mut self,
        writeback: Writeback,
        mut replacement: ValueId,
        provenance: &Provenance,
    ) -> Result<(), SirLoweringError> {
        for (step, container, element) in writeback.frames.into_iter().rev() {
            let ty = self.ty(&step.expression.ty);
            let updated = if step.projections.is_empty() {
                if element != replacement && self.owned_live.contains_key(&element) {
                    self.emit_destroy(element)?;
                }
                replacement
            } else if self.value_own_kind(element) == Some(OwnKind::Owned) {
                self.assign_through_owned_value(
                    element,
                    &ty,
                    &step.projections,
                    replacement,
                    provenance.clone(),
                )?;
                element
            } else {
                self.replace_scalar_value_leaf(element, &step.projections, replacement, provenance)?
            };
            let HirExprKind::Index {
                container: source,
                index,
            } = &step.expression.kind
            else {
                unreachable!()
            };
            let mut operation = step.expression.clone();
            operation.ty = ResolvedTy::Unit;
            replacement = self
                .lower_runtime_operation_with(
                    &operation,
                    step.update,
                    (&[source, index, &step.expression], &[]),
                    false,
                    &[(0, container), (1, step.index), (2, updated)],
                )?
                .ok_or(SirLoweringError::from(
                    "indexed replacement did not return its updated receiver",
                ))?;
        }
        self.publish_writable(writeback.root, replacement, provenance)
    }

    fn replace_scalar_value_leaf(
        &mut self,
        mut value: ValueId,
        projections: &[AggregateSelection],
        mut replacement: ValueId,
        provenance: &Provenance,
    ) -> Result<ValueId, SirLoweringError> {
        let mut parents = Vec::new();
        for (ty, shape, index) in projections {
            let fields = self.emit_destructure_value(value, ty, *shape, provenance.clone())?;
            value = fields[*index].id;
            parents.push((ty, shape, index, fields));
        }
        for (ty, shape, index, fields) in parents.into_iter().rev() {
            let fields = fields
                .into_iter()
                .enumerate()
                .map(|(at, field)| Operand {
                    value: if at == *index { replacement } else { field.id },
                })
                .collect();
            replacement = self.emit_typed(
                provenance.clone(),
                ty,
                SemOpKind::AggregateMake {
                    shape: *shape,
                    fields,
                },
            )?;
        }
        Ok(replacement)
    }
}
