//! Type unification and constraint solving.
//!
//! This module implements the core unification algorithm for Hew's type inference.
//! It uses a standard substitution-based approach with occurs checking to prevent
//! infinite types.

use crate::ty::{Substitution, Ty, TypeVar};
use std::fmt;

/// Error that can occur during type unification.
#[derive(Debug, Clone)]
pub enum UnifyError {
    /// Two types are fundamentally incompatible.
    Mismatch {
        /// The expected type
        expected: Ty,
        /// The actual type found
        actual: Ty,
    },
    /// Occurs check failed (would create infinite type).
    OccursCheck {
        /// The type variable
        var: TypeVar,
        /// The type that contains the variable
        ty: Ty,
    },
    /// Wrong number of elements (tuples, function params, type args).
    ArityMismatch {
        /// Expected arity
        expected: usize,
        /// Actual arity
        actual: usize,
    },
}

impl fmt::Display for UnifyError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            UnifyError::Mismatch { expected, actual } => {
                write!(f, "type mismatch: expected `{expected}`, found `{actual}`")
            }
            UnifyError::OccursCheck { var, ty } => {
                write!(f, "infinite type: `{var}` occurs in `{ty}`")
            }
            UnifyError::ArityMismatch { expected, actual } => {
                write!(f, "arity mismatch: expected {expected}, found {actual}")
            }
        }
    }
}

impl std::error::Error for UnifyError {}

/// Bind a type variable to a type, performing occurs check.
///
/// # Errors
/// Returns `UnifyError::OccursCheck` if the type contains the variable.
#[allow(
    clippy::result_large_err,
    reason = "UnifyError intentionally carries concrete Ty values for diagnostics"
)]
pub fn bind(subst: &mut Substitution, var: TypeVar, ty: &Ty) -> Result<(), UnifyError> {
    // Don't bind a variable to itself
    if let Ty::Var(v) = ty {
        if *v == var {
            return Ok(());
        }
    }

    // Apply existing substitutions to the type before checking
    let ty = ty.apply_subst(subst);

    // Re-check after substitution (may have resolved to the same variable)
    if let Ty::Var(v) = &ty {
        if *v == var {
            return Ok(());
        }
    }

    // Occurs check: prevent T = Vec<T> infinite recursion
    // Must happen AFTER apply_subst so we catch indirect cycles
    if ty.contains_var(var) {
        return Err(UnifyError::OccursCheck { var, ty });
    }

    if let Ty::Var(other) = ty {
        let (newer, older) = newer_first(var, other);
        return subst.insert(newer, &Ty::Var(older));
    }
    subst.insert(var, &ty)
}

/// Joining two unbound variables binds the newer to the older. A variable
/// that many fresh ones join, such as an accumulator's open literal, stays
/// the representative, so no chain grows with the number of its uses.
fn newer_first(a: TypeVar, b: TypeVar) -> (TypeVar, TypeVar) {
    if a.0 > b.0 {
        (a, b)
    } else {
        (b, a)
    }
}

/// Give an open literal the type a use selects for it. `None` when `selected`
/// is no type that literal can take.
#[allow(
    clippy::result_large_err,
    reason = "UnifyError intentionally carries concrete Ty values for diagnostics"
)]
fn select_literal_type(
    subst: &mut Substitution,
    literal: &Ty,
    selected: &Ty,
    numeric_parameter: &dyn Fn(&Ty) -> bool,
    defer_width: &dyn Fn(&Ty, &Ty) -> bool,
) -> Option<Result<(), UnifyError>> {
    let (var, replacement) = match (literal, selected) {
        // Two open literals become one, which keeps the narrower choice.
        (Ty::IntLiteral { var, widens: true }, Ty::IntLiteral { .. })
        | (Ty::IntLiteral { var, widens: false }, Ty::IntLiteral { widens: false, .. })
        | (Ty::IntLiteral { var, widens: true } | Ty::FloatLiteral(var), Ty::FloatLiteral(_)) => {
            (*var, selected)
        }
        (
            Ty::IntLiteral { widens: false, .. } | Ty::FloatLiteral(_),
            Ty::IntLiteral { var, widens: true },
        ) => (*var, literal),
        (Ty::IntLiteral { var, widens }, concrete)
            if concrete.is_integer()
                || (*widens && (concrete.is_float() || numeric_parameter(concrete))) =>
        {
            (*var, selected)
        }
        (Ty::FloatLiteral(var), concrete) if concrete.is_float() => (*var, selected),
        _ => return None,
    };
    // Two literals of one class and flag are interchangeable: keep the older
    // variable as the representative, as `bind` does for plain variables.
    let same_class = match (literal, replacement) {
        (Ty::IntLiteral { widens: a, .. }, Ty::IntLiteral { widens: b, .. }) => a == b,
        (Ty::FloatLiteral(_), Ty::FloatLiteral(_)) => true,
        _ => false,
    };
    let (var, replacement) = match replacement.literal_var() {
        Some(other) if same_class && other.0 > var.0 => {
            let bound = if std::ptr::eq(replacement, selected) {
                literal
            } else {
                selected
            };
            (other, bound)
        }
        _ => (var, replacement),
    };
    if replacement.is_numeric()
        && !replacement.is_numeric_literal()
        && defer_width(literal, replacement)
    {
        return Some(Ok(()));
    }
    Some(subst.insert(var, replacement))
}

/// Make two types equal without granting or forgetting callable capabilities.
///
/// # Errors
/// Returns an error when the types cannot be made equal by substitution.
#[allow(
    clippy::result_large_err,
    reason = "unification errors carry both types for diagnostics"
)]
pub fn unify(subst: &mut Substitution, expected: &Ty, actual: &Ty) -> Result<(), UnifyError> {
    relate_types(subst, expected, actual, false, &|_| false, &|_, _| false)
}

/// Make two types exactly equal after applying any inferred substitutions.
///
/// Unlike ordinary unification, this does not retain the permissive
/// bare/qualified nominal alias rule. The substitution is transactional: any
/// unification or exact identity failure restores the state supplied by the
/// caller.
///
/// # Errors
/// Returns an error when unification fails or the resolved types are not
/// exactly equal.
#[allow(
    clippy::result_large_err,
    reason = "unification errors carry both types for diagnostics"
)]
pub(crate) fn unify_exact(
    subst: &mut Substitution,
    expected: &Ty,
    actual: &Ty,
) -> Result<(), UnifyError> {
    let snapshot = subst.snapshot();
    if let Err(error) = unify(subst, expected, actual) {
        subst.restore(snapshot);
        return Err(error);
    }

    let expected_resolved = subst.resolve(expected);
    let actual_resolved = subst.resolve(actual);
    if expected_resolved == actual_resolved {
        return Ok(());
    }

    subst.restore(snapshot);
    Err(UnifyError::Mismatch {
        expected: expected_resolved,
        actual: actual_resolved,
    })
}

/// Coerce an actual value to its expected type, preserving callable signature
/// invariance while allowing capability weakening through value aggregates.
///
/// # Errors
/// Returns an error for incompatible types or an invented callable capability.
#[allow(
    clippy::result_large_err,
    reason = "unification errors carry both types for diagnostics"
)]
pub fn coerce(subst: &mut Substitution, expected: &Ty, actual: &Ty) -> Result<(), UnifyError> {
    coerce_in_scope(subst, expected, actual, &|_| false, &|_, _| false)
}

/// Relate aggregate members under the numeric parameter bounds in scope.
#[allow(
    clippy::result_large_err,
    reason = "unification errors carry both types for diagnostics"
)]
pub(crate) fn coerce_in_scope(
    subst: &mut Substitution,
    expected: &Ty,
    actual: &Ty,
    numeric_parameter: &dyn Fn(&Ty) -> bool,
    defer_width: &dyn Fn(&Ty, &Ty) -> bool,
) -> Result<(), UnifyError> {
    relate_types(
        subst,
        expected,
        actual,
        true,
        numeric_parameter,
        defer_width,
    )
}

/// Unify two types, updating the substitution.
///
/// This is the core algorithm that makes two types equal by finding
/// a substitution for type variables.
///
/// # Errors
/// Returns a `UnifyError` if the types cannot be unified.
#[expect(
    clippy::too_many_lines,
    reason = "unification covers many Ty variant combinations"
)]
#[allow(
    clippy::result_large_err,
    reason = "UnifyError intentionally carries concrete Ty values for diagnostics"
)]
fn relate_types(
    subst: &mut Substitution,
    a: &Ty,
    b: &Ty,
    weaken: bool,
    numeric_parameter: &dyn Fn(&Ty) -> bool,
    defer_width: &dyn Fn(&Ty, &Ty) -> bool,
) -> Result<(), UnifyError> {
    let relate = |subst: &mut Substitution, a: &Ty, b: &Ty| {
        relate_types(subst, a, b, weaken, numeric_parameter, defer_width)
    };
    let invariant = |subst: &mut Substitution, a: &Ty, b: &Ty| {
        relate_types(subst, a, b, false, numeric_parameter, defer_width)
    };
    let a_resolved = subst.resolve(a);
    let b_resolved = subst.resolve(b);

    match (&a_resolved, &b_resolved) {
        // Same type — trivial
        _ if a_resolved == b_resolved => Ok(()),

        // Type variable on either side — bind
        (Ty::Var(v), _) => bind(subst, *v, &b_resolved),
        (_, Ty::Var(v)) => bind(subst, *v, &a_resolved),

        // Error/Never type unifies with anything (recovery/diverging)
        (Ty::Error | Ty::Never, _) | (_, Ty::Error | Ty::Never) => Ok(()),

        (
            Ty::Generator {
                yields: ay,
                returns: ar,
                producers: ap,
            },
            Ty::Generator {
                yields: by,
                returns: br,
                producers: bp,
            },
        ) => {
            if !weaken && ap.len() != bp.len() {
                return Err(UnifyError::Mismatch {
                    expected: a_resolved.clone(),
                    actual: b_resolved.clone(),
                });
            }
            for b in bp {
                let matched = ap.iter().find_map(|a| {
                    if a.body != b.body || a.arguments.len() != b.arguments.len() {
                        return None;
                    }
                    let mut candidate = subst.clone();
                    for ((pa, a), (pb, b)) in a.arguments.iter().zip(&b.arguments) {
                        if pa != pb || invariant(&mut candidate, a, b).is_err() {
                            return None;
                        }
                    }
                    Some(candidate)
                });
                let Some(matched) = matched else {
                    return Err(UnifyError::Mismatch {
                        expected: a_resolved.clone(),
                        actual: b_resolved.clone(),
                    });
                };
                *subst = matched;
            }
            invariant(subst, ay, by)?;
            invariant(subst, ar, br)
        }
        (
            Ty::Named {
                head: crate::TypeHead::Builtin(crate::BuiltinType::Generator),
                args,
            },
            Ty::Generator {
                yields, returns, ..
            },
        ) if weaken && args.len() == 2 => {
            relate(subst, &args[0], yields)?;
            relate(subst, &args[1], returns)
        }

        // An open literal takes the numeric type it meets.
        (literal @ (Ty::IntLiteral { .. } | Ty::FloatLiteral(_)), other) => {
            select_literal_type(subst, literal, other, numeric_parameter, defer_width)
                .unwrap_or_else(|| {
                    Err(UnifyError::Mismatch {
                        expected: a_resolved.clone(),
                        actual: b_resolved.clone(),
                    })
                })
        }
        (other, literal @ (Ty::IntLiteral { .. } | Ty::FloatLiteral(_))) => {
            select_literal_type(subst, literal, other, numeric_parameter, defer_width)
                .unwrap_or_else(|| {
                    Err(UnifyError::Mismatch {
                        expected: a_resolved.clone(),
                        actual: b_resolved.clone(),
                    })
                })
        }

        // Structural: tuples
        (Ty::Tuple(as_), Ty::Tuple(bs)) => {
            if as_.len() != bs.len() {
                return Err(UnifyError::ArityMismatch {
                    expected: as_.len(),
                    actual: bs.len(),
                });
            }
            for (a, b) in as_.iter().zip(bs.iter()) {
                relate(subst, a, b)?;
            }
            Ok(())
        }

        // Structural: arrays
        (Ty::Array(a_elem, a_size), Ty::Array(b_elem, b_size)) => {
            if a_size != b_size {
                return Err(UnifyError::Mismatch {
                    expected: a_resolved.clone(),
                    actual: b_resolved.clone(),
                });
            }
            relate(subst, a_elem, b_elem)
        }

        // Structural: slices
        (Ty::Slice(a_elem), Ty::Slice(b_elem)) => relate(subst, a_elem, b_elem),

        (
            Ty::GenericCallable {
                parameters: left,
                callable: left_callable,
            },
            Ty::GenericCallable {
                parameters: right,
                callable: right_callable,
            },
        ) => {
            if left.len() != right.len() {
                return Err(UnifyError::ArityMismatch {
                    expected: left.len(),
                    actual: right.len(),
                });
            }
            let rename = right
                .iter()
                .zip(left)
                .map(|(right, left)| (right.parameter, Ty::param(left.parameter)))
                .collect();
            for (left, right) in left.iter().zip(right) {
                let Ty::TraitObject { traits: actual } = (Ty::TraitObject {
                    traits: right.bounds.clone(),
                })
                .substitute_type_params_parallel(&rename) else {
                    unreachable!("substitution preserves the trait-bound container")
                };
                if !actual.iter().all(|bound| left.bounds.contains(bound))
                    || (!weaken && !left.bounds.iter().all(|bound| actual.contains(bound)))
                {
                    return Err(UnifyError::Mismatch {
                        expected: a_resolved.clone(),
                        actual: b_resolved.clone(),
                    });
                }
            }
            relate(
                subst,
                left_callable,
                &right_callable.substitute_type_params_parallel(&rename),
            )
        }

        // Callable signatures are invariant. A value coercion can weaken
        // receiver capability and forget independent duplication evidence.
        (
            Ty::Function {
                capabilities: ac,
                params: ap,
                ret: ar,
            }
            | Ty::Closure {
                capabilities: ac,
                params: ap,
                ret: ar,
                ..
            },
            Ty::Function {
                capabilities: bc,
                params: bp,
                ret: br,
            }
            | Ty::Closure {
                capabilities: bc,
                params: bp,
                ret: br,
                ..
            },
        ) => {
            let capabilities_match = if weaken {
                bc.call <= ac.call && (!ac.clone || bc.clone) && (!bc.suspends || ac.suspends)
            } else {
                ac == bc
            };
            let captures_match = match (&a_resolved, &b_resolved) {
                (
                    Ty::Closure {
                        captures: a,
                        identity: ai,
                        ..
                    },
                    Ty::Closure {
                        captures: b,
                        identity: bi,
                        ..
                    },
                ) => ai == bi && a.len() == b.len(),
                (Ty::Function { .. }, Ty::Closure { .. }) => weaken,
                (Ty::Closure { .. }, Ty::Function { .. }) => false,
                _ => true,
            };
            if !capabilities_match || !captures_match {
                return Err(UnifyError::Mismatch {
                    expected: a_resolved.clone(),
                    actual: b_resolved.clone(),
                });
            }
            if ap.len() != bp.len() {
                return Err(UnifyError::ArityMismatch {
                    expected: ap.len(),
                    actual: bp.len(),
                });
            }
            if let (Ty::Closure { captures: a, .. }, Ty::Closure { captures: b, .. }) =
                (&a_resolved, &b_resolved)
            {
                for (a, b) in a.iter().zip(b) {
                    invariant(subst, a, b)?;
                }
            }
            for (a, b) in ap.iter().zip(bp) {
                if a.ownership != b.ownership {
                    return Err(UnifyError::Mismatch {
                        expected: a_resolved.clone(),
                        actual: b_resolved.clone(),
                    });
                }
                invariant(subst, &a.ty, &b.ty)?;
            }
            invariant(subst, ar, br)
        }

        // Named types with one head identity — unify type args (rule R5: no
        // spelling is compared). Arity and all type arguments must match.
        (Ty::Named { head: ha, args: aa }, Ty::Named { head: hb, args: ba }) if ha == hb => {
            if aa.len() != ba.len() {
                return Err(UnifyError::ArityMismatch {
                    expected: aa.len(),
                    actual: ba.len(),
                });
            }
            for (a, b) in aa.iter().zip(ba.iter()) {
                relate(subst, a, b)?;
            }
            Ok(())
        }

        // Pointer (must match mutability)
        (
            Ty::Pointer {
                is_mutable: am,
                pointee: ap,
            },
            Ty::Pointer {
                is_mutable: bm,
                pointee: bp,
            },
        ) if am == bm => relate(subst, ap, bp),

        // TraitObject with same traits
        (Ty::TraitObject { traits: a_traits }, Ty::TraitObject { traits: b_traits }) => {
            if a_traits.len() != b_traits.len() {
                return Err(UnifyError::Mismatch {
                    expected: a.clone(),
                    actual: b.clone(),
                });
            }

            // Compare as sets: for each bound in a, find the bound in b naming
            // the same trait.
            let mut matched = vec![false; b_traits.len()];
            for a_bound in a_traits {
                let Some(idx) = b_traits
                    .iter()
                    .enumerate()
                    .position(|(i, b_bound)| !matched[i] && b_bound.trait_id == a_bound.trait_id)
                else {
                    return Err(UnifyError::Mismatch {
                        expected: a.clone(),
                        actual: b.clone(),
                    });
                };
                matched[idx] = true;
                let b_bound = &b_traits[idx];
                if a_bound.args.len() != b_bound.args.len() {
                    return Err(UnifyError::ArityMismatch {
                        expected: a_bound.args.len(),
                        actual: b_bound.args.len(),
                    });
                }
                for (a_arg, b_arg) in a_bound.args.iter().zip(b_bound.args.iter()) {
                    relate(subst, a_arg, b_arg)?;
                }
                if a_bound.assoc_bindings.len() != b_bound.assoc_bindings.len() {
                    return Err(UnifyError::ArityMismatch {
                        expected: a_bound.assoc_bindings.len(),
                        actual: b_bound.assoc_bindings.len(),
                    });
                }
                for (a_assoc_name, a_assoc_ty) in &a_bound.assoc_bindings {
                    let Some((_, b_assoc_ty)) = b_bound
                        .assoc_bindings
                        .iter()
                        .find(|(name, _)| name == a_assoc_name)
                    else {
                        return Err(UnifyError::Mismatch {
                            expected: a.clone(),
                            actual: b.clone(),
                        });
                    };
                    relate(subst, a_assoc_ty, b_assoc_ty)?;
                }
            }
            Ok(())
        }

        // Task<T> ~ Task<U>: unify inner types.
        // Task<T> ~ non-Task is deliberately rejected (falls to mismatch below)
        // per TI-5: task handles cannot be treated as their inner type without
        // an explicit `await`.
        (Ty::Task(a_inner), Ty::Task(b_inner)) => relate(subst, a_inner, b_inner),

        // Mismatch
        _ => Err(UnifyError::Mismatch {
            expected: a_resolved,
            actual: b_resolved,
        }),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_unify_same_type() {
        let mut subst = Substitution::new();
        assert!(unify(&mut subst, &Ty::I32, &Ty::I32).is_ok());
    }

    #[test]
    fn test_unify_type_var_left() {
        let mut subst = Substitution::new();
        let v = TypeVar::fresh();
        assert!(unify(&mut subst, &Ty::Var(v), &Ty::I32).is_ok());
        assert_eq!(subst.resolve(&Ty::Var(v)), Ty::I32);
    }

    #[test]
    fn test_unify_type_var_right() {
        let mut subst = Substitution::new();
        let v = TypeVar::fresh();
        assert!(unify(&mut subst, &Ty::Bool, &Ty::Var(v)).is_ok());
        assert_eq!(subst.resolve(&Ty::Var(v)), Ty::Bool);
    }

    #[test]
    fn test_unify_tuples() {
        let mut subst = Substitution::new();
        let a = Ty::Tuple(vec![Ty::I32, Ty::Bool]);
        let b = Ty::Tuple(vec![Ty::I32, Ty::Bool]);
        assert!(unify(&mut subst, &a, &b).is_ok());
    }

    #[test]
    fn test_unify_tuples_with_var() {
        let mut subst = Substitution::new();
        let v = TypeVar::fresh();
        let a = Ty::Tuple(vec![Ty::Var(v), Ty::Bool]);
        let b = Ty::Tuple(vec![Ty::I32, Ty::Bool]);
        assert!(unify(&mut subst, &a, &b).is_ok());
        assert_eq!(subst.resolve(&Ty::Var(v)), Ty::I32);
    }

    #[test]
    fn test_unify_mismatch() {
        let mut subst = Substitution::new();
        let result = unify(&mut subst, &Ty::I32, &Ty::Bool);
        assert!(matches!(result, Err(UnifyError::Mismatch { .. })));
    }

    #[test]
    fn test_unify_integer_width_mismatch() {
        let mut subst = Substitution::new();
        let result = unify(&mut subst, &Ty::I32, &Ty::I64);
        assert!(matches!(result, Err(UnifyError::Mismatch { .. })));
    }

    #[test]
    fn test_unify_arity_mismatch() {
        let mut subst = Substitution::new();
        let a = Ty::Tuple(vec![Ty::I32]);
        let b = Ty::Tuple(vec![Ty::I32, Ty::Bool]);
        let result = unify(&mut subst, &a, &b);
        assert!(matches!(result, Err(UnifyError::ArityMismatch { .. })));
    }

    #[test]
    fn test_occurs_check() {
        let mut subst = Substitution::new();
        let v = TypeVar::fresh();
        let ty = Ty::Tuple(vec![Ty::Var(v), Ty::I32]);
        let result = unify(&mut subst, &Ty::Var(v), &ty);
        assert!(matches!(result, Err(UnifyError::OccursCheck { .. })));
    }

    #[test]
    fn test_unify_functions() {
        let mut subst = Substitution::new();
        let v = TypeVar::fresh();
        let a = Ty::Function {
            capabilities: crate::CallableCapabilities::default(),
            params: vec![
                crate::CallableParameter::borrowed(Ty::I32),
                crate::CallableParameter::borrowed(Ty::Var(v)),
            ],
            ret: Box::new(Ty::Bool),
        };
        let b = Ty::Function {
            capabilities: crate::CallableCapabilities::default(),
            params: vec![
                crate::CallableParameter::borrowed(Ty::I32),
                crate::CallableParameter::borrowed(Ty::String),
            ],
            ret: Box::new(Ty::Bool),
        };
        assert!(unify(&mut subst, &a, &b).is_ok());
        assert_eq!(subst.resolve(&Ty::Var(v)), Ty::String);
    }

    #[test]
    fn test_unify_named_types() {
        let mut subst = Substitution::new();
        let v = TypeVar::fresh();
        let a = Ty::named_for_test("Vec", vec![Ty::Var(v)]);
        let b = Ty::named_for_test("Vec", vec![Ty::I32]);
        assert!(unify(&mut subst, &a, &b).is_ok());
        assert_eq!(subst.resolve(&Ty::Var(v)), Ty::I32);
    }

    #[test]
    fn exact_unification_commits_inferred_arguments() {
        let mut subst = Substitution::new();
        let element = TypeVar::fresh();
        let pattern = Ty::named_for_test("owner.Wrapper", vec![Ty::Var(element)]);
        let receiver = Ty::named_for_test("owner.Wrapper", vec![Ty::String]);

        unify_exact(&mut subst, &pattern, &receiver).unwrap();

        assert_eq!(subst.resolve(&Ty::Var(element)), Ty::String);
    }

    #[test]
    fn exact_unification_rejects_alias_match_and_rolls_back() {
        let mut subst = Substitution::new();
        let retained = TypeVar::fresh();
        let speculative = TypeVar::fresh();
        subst.insert(retained, &Ty::Bool).unwrap();
        let pattern = Ty::named_for_test("Wrapper", vec![Ty::Var(speculative)]);
        let foreign = Ty::named_for_test("foreign.Wrapper", vec![Ty::I64]);

        assert!(matches!(
            unify_exact(&mut subst, &pattern, &foreign),
            Err(UnifyError::Mismatch { .. })
        ));
        assert_eq!(subst.resolve(&Ty::Var(retained)), Ty::Bool);
        assert_eq!(
            subst.resolve(&Ty::Var(speculative)),
            Ty::Var(speculative),
            "an exact-identity refusal must discard speculative bindings"
        );
    }

    #[test]
    fn exact_unification_rolls_back_partial_structural_failure() {
        let mut subst = Substitution::new();
        let speculative = TypeVar::fresh();
        let pattern = Ty::Tuple(vec![Ty::Var(speculative), Ty::Bool]);
        let incompatible = Ty::Tuple(vec![Ty::I64, Ty::String]);

        assert!(matches!(
            unify_exact(&mut subst, &pattern, &incompatible),
            Err(UnifyError::Mismatch { .. })
        ));
        assert_eq!(
            subst.resolve(&Ty::Var(speculative)),
            Ty::Var(speculative),
            "a later structural mismatch must roll back earlier element inference"
        );
    }

    #[test]
    fn test_unify_never_coerces() {
        let mut subst = Substitution::new();
        assert!(unify(&mut subst, &Ty::Never, &Ty::I32).is_ok());
        assert!(unify(&mut subst, &Ty::Never, &Ty::String).is_ok());
    }

    #[test]
    fn test_unify_error_coerces() {
        let mut subst = Substitution::new();
        assert!(unify(&mut subst, &Ty::Error, &Ty::I32).is_ok());
        assert!(unify(&mut subst, &Ty::Bool, &Ty::Error).is_ok());
    }

    #[test]
    fn test_unify_int_literal_with_concrete_numeric() {
        for concrete in [Ty::I32, Ty::F32] {
            let mut subst = Substitution::new();
            let literal = Ty::int_literal();
            assert!(unify(&mut subst, &literal, &concrete).is_ok());
            assert_eq!(subst.resolve(&literal), concrete);
        }
    }

    #[test]
    fn test_unify_float_literal_with_integer_mismatch() {
        let mut subst = Substitution::new();
        let result = unify(&mut subst, &Ty::float_literal(), &Ty::I32);
        assert!(matches!(result, Err(UnifyError::Mismatch { .. })));
    }

    #[test]
    fn test_unify_promotes_var_bound_to_int_literal() {
        let mut subst = Substitution::new();
        let v = TypeVar::fresh();
        subst.insert(v, &Ty::int_literal()).unwrap();
        assert!(unify(&mut subst, &Ty::Var(v), &Ty::I32).is_ok());
        assert_eq!(subst.resolve(&Ty::Var(v)), Ty::I32);
    }

    #[test]
    fn test_unify_promotes_var_bound_to_float_literal() {
        let mut subst = Substitution::new();
        let v = TypeVar::fresh();
        subst.insert(v, &Ty::float_literal()).unwrap();
        assert!(unify(&mut subst, &Ty::Var(v), &Ty::F32).is_ok());
        assert_eq!(subst.resolve(&Ty::Var(v)), Ty::F32);
    }

    #[test]
    fn closure_erasure_is_directional_coercion_not_unification() {
        let mut subst = Substitution::new();
        let closure = Ty::Closure {
            identity: crate::ty::EffectBody::Closure(crate::check::SpanKey {
                start: 0,
                end: 0,
                module_idx: 0,
            }),
            capabilities: crate::CallableCapabilities::default(),
            params: vec![crate::CallableParameter::borrowed(Ty::I32)],
            ret: Box::new(Ty::Bool),
            captures: vec![Ty::String],
        };
        let function = Ty::Function {
            capabilities: crate::CallableCapabilities::default(),
            params: vec![crate::CallableParameter::borrowed(Ty::I32)],
            ret: Box::new(Ty::Bool),
        };
        assert!(unify(&mut subst, &closure, &function).is_err());
        assert!(unify(&mut subst, &function, &closure).is_err());
        assert!(coerce(&mut subst, &function, &closure).is_ok());
        assert!(coerce(&mut subst, &closure, &function).is_err());
    }

    #[test]
    fn test_unify_closure_with_closure() {
        let mut subst = Substitution::new();
        let v = TypeVar::fresh();
        let a = Ty::Closure {
            identity: crate::ty::EffectBody::Closure(crate::check::SpanKey {
                start: 0,
                end: 0,
                module_idx: 0,
            }),
            capabilities: crate::CallableCapabilities::default(),
            params: vec![crate::CallableParameter::borrowed(Ty::Var(v))],
            ret: Box::new(Ty::Bool),
            captures: vec![Ty::I32],
        };
        let b = Ty::Closure {
            identity: crate::ty::EffectBody::Closure(crate::check::SpanKey {
                start: 0,
                end: 0,
                module_idx: 0,
            }),
            capabilities: crate::CallableCapabilities::default(),
            params: vec![crate::CallableParameter::borrowed(Ty::String)],
            ret: Box::new(Ty::Bool),
            captures: vec![Ty::I32],
        };
        assert!(unify(&mut subst, &a, &b).is_ok());
        assert_eq!(subst.resolve(&Ty::Var(v)), Ty::String);
    }

    #[test]
    fn test_unify_closure_arity_mismatch() {
        let mut subst = Substitution::new();
        let closure = Ty::Closure {
            identity: crate::ty::EffectBody::Closure(crate::check::SpanKey {
                start: 0,
                end: 0,
                module_idx: 0,
            }),
            capabilities: crate::CallableCapabilities::default(),
            params: vec![
                crate::CallableParameter::borrowed(Ty::I32),
                crate::CallableParameter::borrowed(Ty::Bool),
            ],
            ret: Box::new(Ty::Unit),
            captures: vec![],
        };
        let function = Ty::Function {
            capabilities: crate::CallableCapabilities::default(),
            params: vec![crate::CallableParameter::borrowed(Ty::I32)],
            ret: Box::new(Ty::Unit),
        };
        assert!(matches!(
            coerce(&mut subst, &function, &closure),
            Err(UnifyError::ArityMismatch { .. })
        ));
    }

    #[test]
    fn test_unify_option_types() {
        let mut subst = Substitution::new();
        let a = Ty::option(Ty::I32);
        let b = Ty::option(Ty::I32);
        assert!(unify(&mut subst, &a, &b).is_ok());
    }

    #[test]
    fn test_unify_option_mismatch() {
        let mut subst = Substitution::new();
        let a = Ty::option(Ty::I32);
        let b = Ty::option(Ty::String);
        assert!(unify(&mut subst, &a, &b).is_err());
    }

    #[test]
    fn test_unify_result_types() {
        let mut subst = Substitution::new();
        let a = Ty::result(Ty::I32, Ty::String);
        let b = Ty::result(Ty::I32, Ty::String);
        assert!(unify(&mut subst, &a, &b).is_ok());
    }

    #[test]
    fn test_unify_result_mismatch() {
        let mut subst = Substitution::new();
        let a = Ty::result(Ty::I32, Ty::String);
        let b = Ty::result(Ty::Bool, Ty::String);
        assert!(unify(&mut subst, &a, &b).is_err());
    }

    #[test]
    fn test_unify_named_different_names() {
        let mut subst = Substitution::new();
        let a = Ty::named_for_test("Vec", vec![Ty::I32]);
        let b = Ty::named_for_test("HashMap", vec![Ty::I32]);
        assert!(unify(&mut subst, &a, &b).is_err());
    }

    #[test]
    fn test_unify_chained_vars() {
        let mut subst = Substitution::new();
        let v1 = TypeVar::fresh();
        let v2 = TypeVar::fresh();
        assert!(unify(&mut subst, &Ty::Var(v1), &Ty::Var(v2)).is_ok());
        assert!(unify(&mut subst, &Ty::Var(v2), &Ty::I32).is_ok());
        assert_eq!(subst.resolve(&Ty::Var(v1)), Ty::I32);
    }

    #[test]
    fn test_literal_promotion_preserves_alias_equivalence() {
        let mut subst = Substitution::new();
        let v1 = TypeVar::fresh();
        let v2 = TypeVar::fresh();

        subst.insert(v1, &Ty::Var(v2)).unwrap();
        subst.insert(v2, &Ty::int_literal()).unwrap();

        assert!(unify(&mut subst, &Ty::Var(v1), &Ty::I32).is_ok());
        assert_eq!(subst.resolve(&Ty::Var(v1)), Ty::I32);
        assert_eq!(subst.resolve(&Ty::Var(v2)), Ty::I32);
    }

    #[test]
    fn literal_identity_survives_resolution_inside_a_type() {
        let mut subst = Substitution::new();
        let element = TypeVar::fresh();
        subst.insert(element, &Ty::int_literal()).unwrap();
        let built = subst.resolve(&Ty::named_for_test("Box", vec![Ty::Var(element)]));

        let written = Ty::named_for_test("Box", vec![Ty::I32]);
        assert!(unify(&mut subst, &written, &built).is_ok());
        assert_eq!(subst.resolve(&Ty::Var(element)), Ty::I32);
        assert!(matches!(
            unify(
                &mut subst,
                &Ty::named_for_test("Box", vec![Ty::I64]),
                &built
            ),
            Err(UnifyError::Mismatch { .. })
        ));
    }

    #[test]
    fn open_literals_that_meet_take_one_type() {
        let mut subst = Substitution::new();
        let (a, b) = (Ty::int_literal(), Ty::int_literal());
        assert!(unify(&mut subst, &a, &b).is_ok());
        assert!(unify(&mut subst, &b, &Ty::U8).is_ok());
        assert_eq!(subst.resolve(&a), Ty::U8);

        let (integer, float) = (Ty::int_literal(), Ty::float_literal());
        assert!(unify(&mut subst, &integer, &float).is_ok());
        assert!(unify(&mut subst, &float, &Ty::F32).is_ok());
        assert_eq!(subst.resolve(&integer), Ty::F32);
    }

    #[test]
    fn integer_only_operators_cannot_adopt_a_float_width() {
        for (swapped, other) in [
            (false, Ty::F64),
            (true, Ty::F64),
            (false, Ty::float_literal()),
            (true, Ty::float_literal()),
        ] {
            let mut subst = Substitution::new();
            let sum = Ty::IntLiteral {
                var: TypeVar::fresh(),
                widens: false,
            };
            let literal = Ty::int_literal();
            assert!(unify(&mut subst, &literal, &sum).is_ok());
            let (left, right) = if swapped {
                (&other, &literal)
            } else {
                (&literal, &other)
            };
            assert!(unify(&mut subst, left, right).is_err());
            assert!(unify(&mut subst, &literal, &Ty::I32).is_ok());
            assert_eq!(subst.resolve(&sum), Ty::I32);
        }
    }

    #[test]
    fn same_name_handle_arity_mismatch_rejects_nonstandard_pairs() {
        let mut subst = Substitution::new();
        let typed = Ty::named_for_test("Container", vec![Ty::I32, Ty::Bool]);
        let untyped = Ty::named_for_test("Container", vec![]);

        assert!(matches!(
            unify(&mut subst, &typed, &untyped),
            Err(UnifyError::ArityMismatch { .. })
        ));
    }

    #[test]
    fn test_unify_array_types() {
        let mut subst = Substitution::new();
        let a = Ty::Array(Box::new(Ty::I32), 5);
        let b = Ty::Array(Box::new(Ty::I32), 5);
        assert!(unify(&mut subst, &a, &b).is_ok());
    }

    #[test]
    fn test_unify_array_size_mismatch() {
        let mut subst = Substitution::new();
        let a = Ty::Array(Box::new(Ty::I32), 5);
        let b = Ty::Array(Box::new(Ty::I32), 10);
        assert!(unify(&mut subst, &a, &b).is_err());
    }

    #[test]
    fn test_resolve_deeply_nested() {
        let mut subst = Substitution::new();
        let v = TypeVar::fresh();
        let ty = Ty::named_for_test("Vec", vec![Ty::Tuple(vec![Ty::Var(v), Ty::Bool])]);
        assert!(unify(
            &mut subst,
            &ty,
            &Ty::named_for_test("Vec", vec![Ty::Tuple(vec![Ty::String, Ty::Bool])])
        )
        .is_ok());
        assert_eq!(subst.resolve(&Ty::Var(v)), Ty::String);
    }

    // --- Task<T> unification tests ---

    #[test]
    fn task_unifies_with_same_inner_type() {
        let mut subst = Substitution::new();
        let a = Ty::Task(Box::new(Ty::I64));
        let b = Ty::Task(Box::new(Ty::I64));
        assert!(unify(&mut subst, &a, &b).is_ok());
    }

    #[test]
    fn task_unifies_inner_var() {
        let mut subst = Substitution::new();
        let v = TypeVar::fresh();
        let a = Ty::Task(Box::new(Ty::Var(v)));
        let b = Ty::Task(Box::new(Ty::I64));
        assert!(unify(&mut subst, &a, &b).is_ok());
        // The inner var should resolve to I64.
        assert_eq!(subst.resolve(&Ty::Var(v)), Ty::I64);
    }

    #[test]
    fn task_does_not_unify_with_non_task() {
        // TI-5: Task<T> cannot be used where T is expected — a mismatch error
        // surfaces rather than a silent coercion.
        let mut subst = Substitution::new();
        let task = Ty::Task(Box::new(Ty::I64));
        let result = unify(&mut subst, &task, &Ty::I64);
        assert!(
            result.is_err(),
            "Task<i64> must not unify with i64; got {result:?}"
        );
    }

    #[test]
    fn task_mismatch_display_uses_angle_bracket_spelling() {
        let mut subst = Substitution::new();
        let task = Ty::Task(Box::new(Ty::I64));
        let err = unify(&mut subst, &task, &Ty::I64).unwrap_err();
        let rendered = err.to_string();
        // The error should name the task type with the compiler-internal spelling.
        assert!(
            rendered.contains("<task<"),
            "expected <task< in mismatch message, got: {rendered}"
        );
    }
}
