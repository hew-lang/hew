//! Lexical binding acquisition and scope exits. The declaration stack records
//! source lifetime boundaries, never payload initialization or drop decisions.

use crate::SirLoweringError;

use super::{BindingId, BindingTarget, Builder, OwnKind, PlaceId, PlaceOrigin, Provenance};
use crate::{Operand, PlaceDecl, SemOp, SemOpKind, ValueId};
use hew_types::ResolvedTy;

impl Builder<'_, '_> {
    pub(super) fn binding_target(
        &self,
        binding: BindingId,
    ) -> Result<BindingTarget, SirLoweringError> {
        self.bindings.get(&binding).copied().ok_or_else(|| {
            SirLoweringError::from(format!(
                "binding `{binding}` is not available in the SIR environment"
            ))
        })
    }

    pub(super) fn target_ty(&self, target: BindingTarget) -> Result<ResolvedTy, SirLoweringError> {
        match target {
            BindingTarget::Value(value) => self.value_ty(value),
            BindingTarget::Place(place) => self
                .places
                .get(place.0 as usize)
                .map(|place| place.ty.clone()),
        }
        .ok_or_else(|| SirLoweringError::from("binding target has no concrete type".to_string()))
    }

    pub(super) fn scalar_binding(&self, binding: BindingId) -> Result<ValueId, SirLoweringError> {
        match self.binding_target(binding)? {
            BindingTarget::Value(value) if self.value_own_kind(value) != Some(OwnKind::Owned) => {
                Ok(value)
            }
            _ => Err(format!("binding `{binding}` is not a non-owning SSA value").into()),
        }
    }

    pub(super) fn emit_place_operation(
        &mut self,
        kind: SemOpKind,
        provenance: Provenance,
    ) -> Result<(), SirLoweringError> {
        let writeback = if let SemOpKind::EndBorrow { borrow } = &kind {
            self.live_loans.remove(&borrow.value);
            self.indexed_receiver_loans.get(&borrow.value).cloned()
        } else {
            None
        };
        let operation = SemOp {
            id: crate::OpId(self.ops),
            results: Vec::new(),
            kind,
            provenance,
        };
        self.append_op(operation)?;
        self.ops += 1;
        if let Some((owner, path)) = writeback {
            self.publish_indexed_path(path, owner, &Provenance::Synthesized)?;
        }
        Ok(())
    }

    pub(super) fn allocate_local(&mut self, ty: ResolvedTy) -> Result<PlaceId, SirLoweringError> {
        let place = PlaceId(
            u32::try_from(self.places.len())
                .map_err(|_| SirLoweringError::from("place count exceeds u32"))?,
        );
        self.places.push(PlaceDecl {
            id: place,
            ty,
            origin: PlaceOrigin::Local,
        });
        self.emit_place_operation(SemOpKind::AllocPlace { place }, Provenance::Synthesized)?;
        Ok(place)
    }

    pub(super) fn acquire_binding_target(
        &mut self,
        value: ValueId,
    ) -> Result<BindingTarget, SirLoweringError> {
        if self.value_own_kind(value) != Some(OwnKind::Owned) {
            return Ok(BindingTarget::Value(value));
        }
        self.acquire_local_target(value)
    }

    /// Mutable bindings have stable storage across calls, cleanup and suspension.
    pub(super) fn acquire_local_target(
        &mut self,
        value: ValueId,
    ) -> Result<BindingTarget, SirLoweringError> {
        let ty = self
            .value_ty(value)
            .ok_or_else(|| SirLoweringError::from("binding initializer has no type".to_string()))?;
        let place = self.allocate_local(ty)?;
        self.emit_place_operation(
            SemOpKind::StoreInit {
                place,
                value: Operand { value },
            },
            Provenance::Synthesized,
        )?;
        self.owned_live.remove(&value);
        Ok(BindingTarget::Place(place))
    }

    pub(super) fn declare_in_scope(&mut self, binding: BindingId) {
        let exit_site = self
            .scope_exit_sites
            .last()
            .copied()
            .flatten()
            .or(self.current_site);
        if let Some(&declaration) = self.binding_declarations.get(&binding) {
            if let BindingTarget::Place(place) = self.source_bindings[declaration].target {
                self.place_scope_sites.insert(place, exit_site);
            }
        }
        self.scopes
            .last_mut()
            .expect("function declaration scope")
            .push(binding);
    }

    pub(super) fn end_binding_scope_at(
        &mut self,
        binding: BindingId,
        exit_site: Option<hew_hir::SiteId>,
    ) -> Result<(), SirLoweringError> {
        let declaration = self.binding_declarations[&binding];
        if let BindingTarget::Place(place) = self.source_bindings[declaration].target {
            if self.places[place.0 as usize].origin == PlaceOrigin::Local {
                self.note_place_release_may_fault(place);
                let provenance = exit_site
                    .or_else(|| self.place_scope_sites.get(&place).copied().flatten())
                    .or(self.current_site)
                    .map_or(Provenance::Synthesized, Provenance::Site);
                self.emit_place_operation(SemOpKind::EndLifetime { place }, provenance)?;
            }
        }
        Ok(())
    }

    pub(super) fn note_place_release_may_fault(&mut self, place: PlaceId) {
        let ty = &self.places[place.0 as usize].ty;
        let closes_receiver =
            self.function.params.first().is_some_and(|receiver| {
                self.binding_target(receiver.id).ok() == Some(BindingTarget::Place(place))
            }) && crate::resource::record_resource_lifecycle(self.service.module, ty)
                .is_some_and(|lifecycle| lifecycle.close_declaration == self.function.declaration);
        // An authored record close discharges its receiver's remaining
        // members. Ending that place cannot call the same close again.
        let whole_may_fault = if closes_receiver {
            self.service.member_release_properties(ty).may_fault
        } else {
            self.release_may_fault(ty)
        };
        self.cleanup_may_fail |= self.occupied_release_may_fault(place, whole_may_fault);
    }

    fn occupied_release_may_fault(&self, place: PlaceId, whole_may_fault: bool) -> bool {
        if !whole_may_fault || self.seats.empty.contains(&place) {
            return false;
        }
        // Declaring a projection expands the parent into a complete sibling
        // partition. Cleanup of an expanded place releases its occupied leaves.
        let mut children = self
            .places
            .iter()
            .filter(|child| {
                matches!(child.origin, PlaceOrigin::Aggregate {
                base: crate::PlaceBase::Place(parent), ..
            } if parent == place)
            })
            .peekable();
        children.peek().is_none()
            || children.any(|child| {
                self.occupied_release_may_fault(child.id, self.release_may_fault(&child.ty))
            })
    }

    /// Record that the release just emitted can run an authored `close`.
    ///
    /// The enclosing cleanup then dispatches its outcome instead of resuming
    /// the source exit, so a failing close leaves the frame as a fault after
    /// every remaining owner has been released (D516).
    pub(super) fn note_release_may_fault(&mut self, ty: &hew_types::ResolvedTy) {
        if self.release_may_fault(ty) {
            self.cleanup_may_fail = true;
        }
    }

    pub(super) fn open_scope(&mut self) {
        self.open_scope_at(None);
    }

    pub(super) fn open_scope_at(&mut self, exit_site: Option<hew_hir::SiteId>) {
        self.scopes.push(Vec::new());
        self.scope_exit_sites.push(exit_site);
        self.scope_loan_floors.push(self.scope_loans.len());
        self.release_groups.push(super::cleanup::ReleaseGroup {
            start: self.scopes.len() - 1,
            loan_depth: self.argument_receiver_loans.len(),
        });
    }

    /// Open the scope of a block that continues the enclosing one, joining
    /// its release group.
    fn open_continued_scope_at(&mut self, exit_site: Option<hew_hir::SiteId>) {
        let group = *self.release_groups.last().expect("enclosing scope");
        self.open_scope_at(exit_site);
        *self.release_groups.last_mut().expect("continued scope") = group;
    }

    /// Open `block`'s scope.
    pub(super) fn open_block_scope(&mut self, block: &hew_hir::HirBlock) {
        let exit_site = block.exit.as_ref().map(|(site, _)| *site);
        if block.continues {
            self.open_continued_scope_at(exit_site);
        } else {
            self.open_scope_at(exit_site);
        }
    }

    pub(super) fn leave_scope(&mut self) {
        self.release_groups.pop();
        self.scope_loan_floors.pop();
        self.scope_exit_sites.pop();
        for binding in self.scopes.pop().expect("active declaration scope") {
            self.bindings.remove(&binding);
            self.binding_declarations.remove(&binding);
        }
    }

    pub(super) fn value_borrow_root(
        &self,
        mut value: ValueId,
    ) -> Result<crate::OwnerRoot, SirLoweringError> {
        loop {
            match self.borrow_parents.get(&value).copied() {
                Some(crate::PlaceBase::Value(parent)) => value = parent,
                Some(crate::PlaceBase::Place(place)) => {
                    return self.place_borrow_root(place);
                }
                None => return Ok(crate::OwnerRoot::Value(value)),
            }
        }
    }

    pub(super) fn place_borrow_root(
        &self,
        place: crate::PlaceId,
    ) -> Result<crate::OwnerRoot, SirLoweringError> {
        match self.places[place.0 as usize].origin {
            PlaceOrigin::Capture { environment, .. }
            | PlaceOrigin::ActorState {
                state: environment, ..
            } => Ok(crate::OwnerRoot::Value(environment)),
            _ => crate::projection::place_path(&self.places, place)
                .map(|(root, _)| root)
                .map_err(SirLoweringError::from),
        }
    }
}
