//! Nominal arithmetic. Built-in operators keep their own conversion rules.
//! The checker selects a trait slot once, including which operand is Self.

use super::{ArithmeticDispatch, BinaryOp, Checker, Span, SpanKey, TraitRef, Ty};
use crate::{LangItem, ResolvedTy};

impl Checker {
    pub(in crate::check) fn select_arithmetic(
        &mut self,
        op: BinaryOp,
        left: (&Ty, &Span),
        right: (&Ty, &Span),
        span: &Span,
    ) -> Option<Ty> {
        let (lhs, rhs) = (left.0, right.0);
        let (slot, receiver, scale, reversed) = match op {
            BinaryOp::Multiply if lhs.is_numeric() && !rhs.is_numeric() => {
                (LangItem::MulByMulBy, rhs, Some(left), true)
            }
            BinaryOp::Multiply if rhs.is_numeric() && !lhs.is_numeric() => {
                (LangItem::MulByMulBy, lhs, Some(right), false)
            }
            BinaryOp::Divide if rhs.is_numeric() && !lhs.is_numeric() => {
                (LangItem::DivByDivBy, lhs, Some(right), false)
            }
            _ if !self.same_type_joining_literals(lhs, rhs) => return None,
            BinaryOp::Add => (LangItem::AddAdd, lhs, None, false),
            BinaryOp::Subtract => (LangItem::SubSub, lhs, None, false),
            BinaryOp::Multiply => (LangItem::MulMul, lhs, None, false),
            BinaryOp::Divide => (LangItem::DivDiv, lhs, None, false),
            BinaryOp::Modulo => (LangItem::RemRem, lhs, None, false),
            _ => return None,
        };
        self.select_arithmetic_slot(slot, receiver, scale, reversed, span)
    }

    pub(super) fn select_arithmetic_slot(
        &mut self,
        slot: LangItem,
        receiver: &Ty,
        scale: Option<(&Ty, &Span)>,
        reversed: bool,
        span: &Span,
    ) -> Option<Ty> {
        let binding = self.lang_items.get(slot.key())?;
        let (declaring_trait, method) = (binding.trait_id?, binding.method_id?);
        let mut bound = TraitRef::bare(declaring_trait);
        if let Some((scalar, site)) = scale {
            let width = self.scale_width(receiver, declaring_trait, scalar)?;
            self.expect_type(&width, scalar, site);
            bound.args.push(width);
        }
        let implementation = if self.bounds_provide(&self.active_bounds_for_type(receiver), &bound)
        {
            None
        } else {
            let args = bound
                .args
                .iter()
                .map(ResolvedTy::from_ty)
                .collect::<Result<Vec<_>, _>>()
                .ok()?;
            let concrete = ResolvedTy::from_ty(&receiver.materialize_literal_defaults()).ok()?;
            let selection = self.select_trait_method(declaring_trait, method, &concrete, &args)?;
            let declaration = selection.declaration;
            // These arguments belong to the impl, not to the method. SIR
            // recovers them from the receiver when it instantiates the slot.
            if !selection.impl_arguments.is_empty() {
                let params = &self.fn_sigs.get(&declaration)?.type_params;
                let substitution = params
                    .iter()
                    .copied()
                    .zip(selection.impl_arguments.iter().map(ResolvedTy::to_ty))
                    .collect();
                self.record_generic_instantiation_site(
                    self.current_callable_declaration(),
                    declaration,
                    substitution,
                    span,
                );
            }
            Some(declaration)
        };
        self.arithmetic_dispatch.insert(
            SpanKey::in_module(span, self.current_module_idx),
            ArithmeticDispatch {
                declaring_trait,
                method,
                implementation,
                scaling: scale.is_some(),
                reversed,
            },
        );
        Some(receiver.clone())
    }

    /// Prefer the scalar's actual or default width. A lone applicable impl
    /// can also give an open literal its width, in either operand position.
    fn scale_width(&mut self, receiver: &Ty, trait_id: crate::DefId, scalar: &Ty) -> Option<Ty> {
        let mut bound = TraitRef::bare(trait_id);
        bound.args.push(scalar.materialize_literal_defaults());
        if self.type_satisfies_bound(receiver, &bound) {
            return bound.args.pop();
        }
        if !scalar.is_numeric_literal() {
            return None;
        }
        let mut widths = self
            .active_bounds_for_type(receiver)
            .into_iter()
            .filter(|candidate| candidate.trait_id == trait_id)
            .flat_map(|candidate| candidate.args)
            .collect::<Vec<_>>();
        if let Some(key) = Self::impl_self_key(receiver) {
            widths.extend(
                self.trait_impls
                    .get(&(key, trait_id))
                    .into_iter()
                    .flatten()
                    .flat_map(|row| row.args.iter().cloned()),
            );
        }
        let mut selected = None;
        for width in widths {
            if width.is_integer() != scalar.is_integer() || selected.as_ref() == Some(&width) {
                continue;
            }
            bound.args[0] = width.clone();
            if self.type_satisfies_bound(receiver, &bound) && selected.replace(width).is_some() {
                return None;
            }
        }
        selected
    }
}
