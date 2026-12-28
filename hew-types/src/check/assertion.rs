//! `assert(condition[, message])`, the one assertion builtin.
//!
//! The builtin is registered with its one-parameter signature and gains its
//! optional message parameter at the call. HIR desugars both forms, reporting
//! a compared operand as `{:?}` renders it; an operand whose type has no
//! structural rendering is published here so the report names its type.

use super::{BinaryOp, CallArg, Checker, FnSig, SpanKey, Ty};

/// The signature of `assert(condition, message)`.
pub(super) fn with_message(mut sig: FnSig) -> FnSig {
    sig.params
        .push(crate::CallableParameter::borrowed(Ty::String));
    if !sig.param_names.is_empty() {
        sig.param_names.push("message".to_string());
    }
    sig
}

impl Checker {
    /// Publish each operand of a compared `assert` condition whose type has no
    /// structural rendering.
    pub(super) fn record_unrendered_assertion_operands(&mut self, args: &[CallArg]) {
        let Some(condition) = args.first() else {
            return;
        };
        let Some((left, op, right)) = condition.expr().0.binary_last() else {
            return;
        };
        if !matches!(
            op,
            BinaryOp::Equal
                | BinaryOp::NotEqual
                | BinaryOp::Less
                | BinaryOp::LessEqual
                | BinaryOp::Greater
                | BinaryOp::GreaterEqual
        ) {
            return;
        }
        for operand in [left, &right.1] {
            let key = SpanKey::in_module(operand, self.current_module_idx);
            let ty = self.expr_types.get(&key).map(|ty| self.subst.resolve(ty));
            if let Some(ty) = ty {
                if self.renders_structurally(&ty) {
                    self.require_instance_render(&ty, operand);
                    self.record_rendering_effect(operand, &ty);
                } else {
                    self.unrendered_assertion_operands.insert(key);
                }
            }
        }
    }
}
