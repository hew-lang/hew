//! The checker-published layout of every trait object the program names.
//! One [`TraitObjectLayout`] per canonical `dyn` type is the only
//! slot list in the compiler: a dispatch names a slot by its 0-based
//! position here, and the slot carries the boundary signature and the
//! suspension effect its trait method declares.

use super::generics::DynLayoutSlot;
#[allow(
    clippy::wildcard_imports,
    reason = "submodules mirror the legacy check namespace during the split"
)]
use super::*;
use crate::DefId;

/// How a slot's receiver crosses the trait-object boundary, as the trait
/// method declares it.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum DynReceiver {
    /// `self`: the call borrows the boxed value.
    Borrow,
    /// `var self`: the call mutates the boxed value in place.
    BorrowMut,
    /// `consume self`: the call consumes the trait object.
    Consume,
}

/// Whether a dispatch through a slot may suspend its caller. A trait method
/// declaration is a written boundary: it suspends only when declared
/// `fn[suspends]`.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum SlotEffect {
    Plain,
    Suspends,
}

/// One method of a trait object's layout.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct DynSlot {
    pub declaring_trait: DefId,
    pub trait_args: Vec<Ty>,
    /// The trait method declaration this slot dispatches.
    pub method: DefId,
    pub receiver: DynReceiver,
    /// Caller-side signature with the trait object's type arguments and
    /// associated-type bindings substituted; the receiver is not a parameter.
    pub signature: FnSig,
    pub effect: SlotEffect,
}

impl DynSlot {
    /// A plain slot promises it never waits, even when its hidden body
    /// invokes a callback. Constrain the argument at this dispatch only.
    /// Direct calls to the same implementation remain transparent.
    pub(super) fn application_signature(&self) -> FnSig {
        let mut signature = self.signature.clone();
        if self.effect == SlotEffect::Plain {
            for param in &mut signature.params {
                let ty = match &mut param.ty {
                    Ty::GenericCallable { callable, .. } => callable.as_mut(),
                    other => other,
                };
                if let Ty::Function { capabilities, .. } = ty {
                    if capabilities.wait == crate::CallableWait::Parameter {
                        capabilities.wait = crate::CallableWait::Nowait;
                    }
                }
            }
        }
        signature
    }
}

/// The dispatch layout of one canonical trait object: its bounds and their
/// supertraits, supertraits first, and one slot per distinct trait method.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct TraitObjectLayout {
    /// Copies retain the box and writes detach it when shared.
    pub shared: bool,
    /// Every trait in the closure, in layout order.
    pub closure: Vec<DefId>,
    /// Slot `s` is `slots[s]`.
    pub slots: Vec<DynSlot>,
}

impl TraitObjectLayout {
    /// The 0-based slot that dispatches `method`.
    #[must_use]
    pub fn slot_of(&self, method: DefId) -> Option<u32> {
        let index = self.slots.iter().position(|slot| slot.method == method)?;
        u32::try_from(index).ok()
    }
}

impl Checker {
    /// Record the layout the walk in [`Checker::dyn_layout`] computed for
    /// `traits`, so it is published once per trait object.
    pub(super) fn record_trait_object_layout(
        &mut self,
        traits: &[crate::ty::TraitObjectBound],
        closure: Vec<DefId>,
        walk: &[DynLayoutSlot],
    ) -> Result<(), (TypeErrorKind, String)> {
        if self.trait_object_layouts.contains_key(traits) {
            return Ok(());
        }
        let mut slots = Vec::with_capacity(walk.len());
        for slot in walk {
            let Some(mut signature) = self.lookup_trait_method(slot.trait_id, &slot.method_name)
            else {
                return Err((
                    TypeErrorKind::CheckerInvariant,
                    format!(
                        "trait method `{}` has no signature. Report this compiler bug",
                        slot.method_name
                    ),
                ));
            };
            let applied: Vec<_> = traits
                .iter()
                .filter_map(|bound| {
                    Some(self.applied_trait_closure(
                        &TraitRef {
                            trait_id: bound.trait_id?,
                            args: bound.args.clone(),
                            assoc: Vec::new(),
                        },
                        None,
                    ))
                })
                .flatten()
                .collect();
            let mut arguments = applied
                .iter()
                .filter(|bound| bound.trait_id == slot.declaring_trait)
                .map(|bound| &bound.args);
            let trait_args = arguments.next().cloned().ok_or_else(|| {
                (
                    TypeErrorKind::CheckerInvariant,
                    format!(
                        "trait method `{}` has no applied declaring bound. Report this compiler bug",
                        slot.method_name
                    ),
                )
            })?;
            if arguments.any(|args| *args != trait_args) {
                return Err((
                    TypeErrorKind::DynBound,
                    format!(
                        "trait method `{}` is inherited with conflicting type arguments. \
                         Use the same arguments for the declaring trait in every bound",
                        slot.method_name
                    ),
                ));
            }
            self.apply_trait_object_bound_substitutions(&mut signature, &traits[slot.bound]);
            slots.push(DynSlot {
                declaring_trait: slot.declaring_trait,
                trait_args,
                method: slot.method,
                receiver: slot.receiver,
                signature,
                effect: slot.effect,
            });
        }
        let shared = crate::TraitObjectBound::shares_box(traits.iter().map(|bound| bound.trait_id));
        self.trait_object_layouts.insert(
            traits.to_vec(),
            TraitObjectLayout {
                shared,
                closure,
                slots,
            },
        );
        Ok(())
    }

    /// The first clause of the trait method `method` that the trait object
    /// `object` does not meet, with the type that lacks the bound. Every type
    /// behind the object meets what the object meets, so a method with no unmet
    /// clause has a body in every table, and one with an unmet clause cannot be
    /// called and has a body in none.
    pub(crate) fn unmet_dyn_clause(
        &mut self,
        object: &Ty,
        declaring: DefId,
        trait_args: &[Ty],
        method: DefId,
    ) -> Option<ReceiverObligation> {
        let implemented = TraitRef {
            trait_id: declaring,
            args: trait_args.to_vec(),
            assoc: Vec::new(),
        };
        let name = self.defs.name(method);
        self.written_method_trait_obligations(&implemented, object, name.as_str())
            .into_iter()
            .find_map(|mut obligation| {
                obligation.arg = self.normalize_for_use(&obligation.arg);
                let met = self.type_satisfies_bound(&obligation.arg, &obligation.bound)
                    && self.bound_associated_types_agree(&obligation.arg, &obligation.bound);
                (!met).then_some(obligation)
            })
    }

    /// Refuse a call of `method` on `object`, which does not meet a clause of
    /// the method. Whether it was refused.
    pub(super) fn refuse_unmet_dyn_clause(
        &mut self,
        object: &Ty,
        slot: &DynLayoutSlot,
        trait_args: &[Ty],
        span: &Span,
    ) -> bool {
        let Some(unmet) =
            self.unmet_dyn_clause(object, slot.declaring_trait, trait_args, slot.method)
        else {
            return false;
        };
        let bound = self.trait_ref_display(&unmet.bound);
        let help = match object {
            Ty::TraitObject { traits } if unmet.arg == *object => {
                let written: Vec<_> = traits
                    .iter()
                    .map(|bound| {
                        let shown = Ty::TraitObject {
                            traits: vec![bound.clone()],
                        }
                        .user_facing()
                        .to_string();
                        shown.trim_start_matches("dyn ").to_string()
                    })
                    .collect();
                vec![format!(
                    "use `dyn ({} + {bound})` to hold only values with this method",
                    written.join(" + ")
                )]
            }
            _ => Vec::new(),
        };
        self.report_error_with_suggestions(
            TypeErrorKind::BoundsNotSatisfied,
            span,
            format!(
                "`{}` cannot be called on `{}`: it requires `{}: {bound}`, which `{}` does not \
                 implement",
                slot.method_name,
                object.user_facing(),
                unmet.param.spelling,
                unmet.arg.user_facing(),
            ),
            help,
        );
        true
    }

    /// The canonical trait-object type an erasure targets. Its type
    /// arguments must be known at the erasure.
    pub(super) fn dyn_coercion_target(
        &mut self,
        traits: &[crate::ty::TraitObjectBound],
        span: &Span,
    ) -> Option<ResolvedTy> {
        let object = self.normalize_for_use(&Ty::TraitObject {
            traits: traits.to_vec(),
        });
        let target = self
            .intern_associated_schema_type(&object)
            .materialize_literal_defaults();
        if let Ok(resolved) = ResolvedTy::from_ty(&target) {
            return Some(resolved);
        }
        self.report_error(
            TypeErrorKind::InferenceFailed,
            span,
            format!(
                "cannot erase into `{}`: its type arguments are not known here; \
                 annotate the trait object's type",
                target.user_facing()
            ),
        );
        None
    }

    /// The effect of the slot that dispatches `method` on a trait object of
    /// `traits`. A layout is recorded before any dispatch through it is.
    pub(super) fn dyn_slot_effect(
        &self,
        traits: &[crate::ty::TraitObjectBound],
        method: DefId,
    ) -> Option<SlotEffect> {
        let layout = self.trait_object_layouts.get(traits)?;
        let slot = layout.slot_of(method)?;
        Some(layout.slots[slot as usize].effect)
    }

    /// A default's trait objects can name its trait's binders, as
    /// `dyn Source<Item = Self.Item>` does. Each impl that inherits the default
    /// has a body where they stand for its own types.
    fn settle_default_body_layouts(
        &self,
        layouts: &mut std::collections::HashMap<
            Vec<crate::ty::TraitObjectBound>,
            TraitObjectLayout,
        >,
    ) {
        let written: Vec<_> = layouts
            .iter()
            .map(|(traits, layout)| {
                let object = self.finalize_type_for_handoff(&Ty::TraitObject {
                    traits: traits.clone(),
                });
                (object, layout.clone())
            })
            .collect();
        for (_, bindings) in self.default_body_bindings() {
            for (object, layout) in &written {
                if !bindings
                    .keys()
                    .any(|binder| object.mentions_type_param(*binder))
                {
                    continue;
                }
                let settle = |ty: &Ty| self.instantiate_schema_type(ty, &bindings);
                let Ty::TraitObject { traits } = settle(object) else {
                    continue;
                };
                let mut layout = layout.clone();
                for slot in &mut layout.slots {
                    for argument in &mut slot.trait_args {
                        *argument = settle(argument);
                    }
                    for param in &mut slot.signature.params {
                        param.ty = settle(&param.ty);
                    }
                    slot.signature.return_type = settle(&slot.signature.return_type);
                }
                layouts.entry(traits).or_insert(layout);
            }
        }
    }

    /// Publish the recorded layouts keyed by their finalized trait-object
    /// type. A layout whose type does not resolve names no value that
    /// reaches lowering.
    pub(super) fn finalize_trait_object_layouts(
        &mut self,
    ) -> std::collections::BTreeMap<ResolvedTy, TraitObjectLayout> {
        let mut layouts = std::mem::take(&mut self.trait_object_layouts);
        self.settle_default_body_layouts(&mut layouts);
        let mut published = std::collections::BTreeMap::new();
        for (traits, mut layout) in layouts {
            let ty = self.finalize_type_for_handoff(&Ty::TraitObject { traits });
            let Ok(key) = ResolvedTy::from_ty(&ty) else {
                continue;
            };
            for slot in &mut layout.slots {
                for argument in &mut slot.trait_args {
                    *argument = self.finalize_type_for_handoff(argument);
                }
                for param in &mut slot.signature.params {
                    param.ty = self.finalize_type_for_handoff(&param.ty);
                }
                slot.signature.return_type =
                    self.finalize_type_for_handoff(&slot.signature.return_type);
            }
            published.insert(key, layout);
        }
        published
    }
}
