//! Checker registration/method/expression logic, split into submodules.
#![allow(
    unused_imports,
    redundant_imports,
    reason = "header retained verbatim from the pre-split file"
)]
use super::branch_join::BranchArmExit;
use super::coerce::{cast_is_valid, common_integer_type, common_numeric_type};
#[allow(
    clippy::wildcard_imports,
    reason = "submodules mirror the legacy check namespace during the split"
)]
use super::*;
use crate::check::types::{
    DeferredIsCheck, GenericCallEdge, GenericCallee, GenericFnInstantiationSite,
    GenericRequirement, PendingInstantiation,
};
use crate::env::{PlaceConflict, PlacePath};
use crate::BuiltinType;
use std::collections::VecDeque;

pub(super) use binary_chain::BinaryLeft;

mod arithmetic;
mod binary_chain;
mod compile_time;
mod generics_eq;
pub use generics_eq::specialization_bound_violation;
pub(super) use generics_eq::{
    ty_specialization_bound_violation, UnboundedInstantiations, MAX_TRAIT_PROOF_QUERIES,
};
mod places_moves;
mod stack_hints;
pub(in crate::check) mod synthesize;
mod synthesize_control;
mod synthesize_spawn_forms;
mod variants_forms;

/// The joined element type of a `Vec<Task<T>>` operand, or `None` for anything
/// else. `await` over a vector of task handles is the only vector form it joins.
fn vec_task_output(ty: &Ty) -> Option<Ty> {
    let Ty::Named {
        head: crate::TypeHead::Builtin(BuiltinType::Vec),
        args,
        ..
    } = ty
    else {
        return None;
    };
    match args.first() {
        Some(Ty::Task(output)) => Some((**output).clone()),
        _ => None,
    }
}

/// Build the `E_IS_VALUE_TYPE` diagnostic for a value-type operand of `is`.
///
/// One authority for the wording, shared by the in-place rejection and the
/// deferred re-check of an operand whose type only settled at a call site.
fn is_value_type_diagnostic(span: &Span, ty: &Ty) -> (TypeErrorKind, Span, String) {
    (
        TypeErrorKind::InvalidOperation,
        span.clone(),
        format!(
            "E_IS_VALUE_TYPE: `is` compares identity, and `{}` is a value type; use `==` \
             to compare it by value. `is` applies to handles such as actor references",
            ty.user_facing()
        ),
    )
}
