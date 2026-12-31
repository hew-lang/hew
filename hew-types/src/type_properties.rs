//! Structural types for which the checker preserves the shape at the resolved boundary.

use crate::ty::{Substitution, Ty, TypeVar};
use crate::unify::{unify, unify_exact, UnifyError};
use crate::{CallableParameter, ParamHead, ParameterOwnership, ResolvedTy};
use proptest::prelude::*;
use rustc_hash::FxHashMap as HashMap;
use std::array;

fn primitive() -> impl Strategy<Value = Ty> {
    prop::sample::select(vec![
        Ty::I8,
        Ty::I16,
        Ty::I32,
        Ty::I64,
        Ty::U8,
        Ty::U16,
        Ty::U32,
        Ty::U64,
        Ty::Isize,
        Ty::Usize,
        Ty::F32,
        Ty::F64,
        Ty::Bool,
        Ty::Char,
        Ty::String,
        Ty::Bytes,
        Ty::CancellationToken,
        Ty::Duration,
        Ty::Unit,
    ])
}

// Each column has the same constructors. Choosing different leaves gives us a
// pattern and its expected instantiation without asking Ty to walk either one.
fn type_trees<const N: usize>(
    leaves: impl Strategy<Value = [Ty; N]> + 'static,
) -> impl Strategy<Value = [Ty; N]> {
    let fixed = primitive().prop_map(|ty| array::from_fn(|_| ty.clone()));
    prop_oneof![fixed, leaves].prop_recursive(4, 32, 3, |inner| {
        let args = prop::collection::vec(inner.clone(), 0..4);
        prop_oneof![
            args.clone()
                .prop_map(|args| array::from_fn(|i| Ty::Tuple(column(&args, i)))),
            (prop::sample::select(vec!["Pair", "pkg.Entry"]), args).prop_map(|(name, args)| {
                array::from_fn(|i| Ty::named_for_test(name, column(&args, i)))
            }),
            (inner.clone(), 0..9u64)
                .prop_map(|(elems, n)| elems.map(|t| Ty::Array(Box::new(t), n))),
            inner
                .clone()
                .prop_map(|elems| elems.map(|t| Ty::Slice(Box::new(t)))),
            (inner.clone(), any::<bool>()).prop_map(|(elems, is_mutable)| elems.map(|t| {
                Ty::Pointer {
                    is_mutable,
                    pointee: Box::new(t),
                }
            })),
            inner
                .clone()
                .prop_map(|elems| elems.map(|t| Ty::Task(Box::new(t)))),
            inner.clone().prop_map(|elems| elems.map(Ty::option)),
            inner
                .clone()
                .prop_map(|elems| elems.map(|t| Ty::named_for_test("Vec", vec![t]))),
            (inner.clone(), inner.clone()).prop_map(|(ok, err)| array::from_fn(|i| Ty::result(
                ok[i].clone(),
                err[i].clone()
            ))),
            (
                prop::collection::vec((inner.clone(), any::<bool>()), 0..4),
                inner,
                any::<bool>()
            )
                .prop_map(|(params, ret, suspends)| array::from_fn(|i| Ty::Function {
                    capabilities: crate::CallableCapabilities {
                        wait: if suspends {
                            crate::CallableWait::Suspends
                        } else {
                            crate::CallableWait::Omitted
                        },
                        ..Default::default()
                    },
                    params: params
                        .iter()
                        .map(|(types, consume)| CallableParameter {
                            ty: types[i].clone(),
                            ownership: ParameterOwnership::from_consume(*consume),
                        })
                        .collect(),
                    ret: Box::new(ret[i].clone()),
                })),
        ]
    })
}

fn column<const N: usize>(args: &[[Ty; N]], i: usize) -> Vec<Ty> {
    args.iter().map(|row| row[i].clone()).collect()
}

fn inference_leaf() -> impl Strategy<Value = Ty> {
    prop_oneof![
        (0..4u32).prop_map(|i| Ty::Var(TypeVar(i))),
        (4..6u32, any::<bool>()).prop_map(|(i, widens)| Ty::IntLiteral {
            var: TypeVar(2 * i + u32::from(widens)),
            widens,
        }),
        (12..14u32).prop_map(|i| Ty::FloatLiteral(TypeVar(i))),
    ]
}

fn ty() -> impl Strategy<Value = Ty> {
    let leaf = prop_oneof![
        inference_leaf(),
        Just(Ty::Error),
        Just(Ty::Never),
        Just(Ty::param(ParamHead::for_test("T"))),
    ];
    type_trees(leaf.prop_map(|ty| [ty])).prop_map(|[ty]| ty)
}

const VARIABLES: [TypeVar; 3] = [TypeVar(20), TypeVar(21), TypeVar(22)];

fn instances() -> impl Strategy<Value = [Ty; 2]> {
    let ground = type_trees(Just([Ty::param(ParamHead::for_test("T"))])).prop_map(|[t]| t);
    prop::array::uniform3(ground).prop_flat_map(|values| {
        type_trees((0..3usize).prop_map(move |i| [Ty::Var(VARIABLES[i]), values[i].clone()]))
    })
}

fn proper_occurrence() -> impl Strategy<Value = Ty> {
    let var = Ty::Var(VARIABLES[0]);
    type_trees(Just([var.clone(), Ty::Unit]))
        .prop_filter("a variable below the root", move |[pattern, witness]| {
            pattern != witness && pattern != &var
        })
        .prop_map(|[pattern, _]| pattern)
}

fn variable_substitutions() -> impl Strategy<Value = ([Ty; 2], Ty)> {
    ty().prop_flat_map(|value| {
        let other = Ty::Var(VARIABLES[1]);
        let leaves = prop::sample::select(vec![
            [Ty::Var(VARIABLES[0]), value.clone()],
            [other.clone(), other],
        ]);
        (type_trees(leaves), Just(value))
    })
}

fn boundary_cases() -> impl Strategy<Value = [Ty; 2]> {
    // The second column replaces exactly the forbidden leaves. It differs
    // from the input iff at least one such leaf was actually selected.
    let leaf = prop_oneof![
        prop_oneof![inference_leaf(), Just(Ty::Error)].prop_map(|open| [open, Ty::Unit]),
        Just([Ty::Never, Ty::Never]),
        Just(array::from_fn(|_| Ty::param(ParamHead::for_test("T")))),
    ];
    type_trees(leaf)
}

fn parameters() -> [ParamHead; 3] {
    ["A", "B", "Unmapped"].map(ParamHead::for_test)
}

fn substitutions() -> impl Strategy<Value = ([Ty; 2], [Ty; 2])> {
    prop::array::uniform2(ty()).prop_flat_map(|values| {
        let [a, b, other] = parameters().map(Ty::param);
        let leaves = prop::sample::select(vec![
            [a, values[0].clone()],
            [b, values[1].clone()],
            [other.clone(), other],
        ]);
        (type_trees(leaves), Just(values))
    })
}

proptest! {
    #![proptest_config(ProptestConfig::with_cases(128))]

    #[test]
    fn reflexivity_preserves_bindings(t in ty(), populated in any::<bool>()) {
        let mut subst = Substitution::new();
        if populated {
            subst.insert(TypeVar(0), &Ty::String).unwrap();
        }
        let before = subst.mappings().clone();
        unify(&mut subst, &t, &t).unwrap();
        prop_assert_eq!(subst.mappings(), &before);
    }

    #[test]
    fn unification_resolves_both_sides(
        [pattern, instance] in instances(),
        left in type_trees(inference_leaf().prop_map(|t| [t])),
        right in type_trees(inference_leaf().prop_map(|t| [t])),
        reverse in any::<bool>(),
    ) {
        let (a, b) = if reverse { (&instance, &pattern) } else { (&pattern, &instance) };
        let mut subst = Substitution::new();
        unify(&mut subst, a, b).unwrap();
        prop_assert_eq!(pattern.apply_subst(&subst), instance.clone());
        prop_assert_eq!(instance.apply_subst(&subst), instance.clone());
        let mut exact = Substitution::new();
        unify_exact(&mut exact, a, b).unwrap();
        prop_assert_eq!(exact.resolve(&pattern), instance);

        // Independent inputs can fail. Recovery wildcards are excluded here
        // because they can succeed without making the types equal.
        let ([a], [b]) = (left, right);
        let mut subst = Substitution::new();
        if unify(&mut subst, &a, &b).is_ok() {
            prop_assert_eq!(a.apply_subst(&subst), b.apply_subst(&subst));
        }
    }

    #[test]
    fn recovery_types_unify_on_either_side(t in ty()) {
        for wildcard in [Ty::Never, Ty::Error] {
            unify(&mut Substitution::new(), &wildcard, &t).unwrap();
            unify(&mut Substitution::new(), &t, &wildcard).unwrap();
        }
    }

    #[test]
    fn proper_occurrence_preserves_bindings(pattern in proper_occurrence(), indirect in any::<bool>()) {
        let mut subst = Substitution::new();
        subst.insert(VARIABLES[2], &Ty::Bool).unwrap();
        let var = if indirect {
            subst.insert(VARIABLES[0], &Ty::Var(VARIABLES[1])).unwrap();
            VARIABLES[1]
        } else {
            VARIABLES[0]
        };
        let before = subst.mappings().clone();
        let error = unify(&mut subst, &Ty::Var(var), &pattern).unwrap_err();
        prop_assert!(matches!(error, UnifyError::OccursCheck { var: refused, .. } if refused == var), "wrong refusal: {error:?}");
        prop_assert_eq!(subst.mappings(), &before);
    }

    #[test]
    fn exact_failure_restores_bindings(value in ty(), retained in ty()) {
        let mut subst = Substitution::new();
        subst.insert(VARIABLES[0], &retained).unwrap();
        let before = subst.mappings().clone();
        let actual = Ty::Tuple(vec![value, Ty::String]);
        // Both failures occur after a binding. Error reaches the exact
        // identity check, while Bool fails inside structural unification.
        for tail in [Ty::Bool, Ty::Error] {
            let pattern = Ty::Tuple(vec![Ty::Var(VARIABLES[1]), tail]);
            let error = unify_exact(&mut subst, &pattern, &actual).unwrap_err();
            prop_assert!(matches!(error, UnifyError::Mismatch { .. }), "wrong refusal: {error:?}");
            prop_assert_eq!(subst.mappings(), &before);
        }
    }

    #[test]
    fn resolved_boundary_round_trips_admitted_types([input, admitted] in boundary_cases()) {
        let result = ResolvedTy::from_ty(&input);
        prop_assert_eq!(result.is_ok(), input == admitted);
        let resolved = ResolvedTy::from_ty(&admitted).unwrap();
        prop_assert_eq!(resolved.to_ty(), admitted);
    }

    #[test]
    fn single_variable_substitution_replaces_its_occurrences(
        ([pattern, expected], value) in variable_substitutions(), borrow in any::<bool>(),
    ) {
        let wrap = |t| if borrow { Ty::Borrow { pointee: Box::new(t) } } else { t };
        let (pattern, expected) = (wrap(pattern), wrap(expected));
        prop_assert_eq!(pattern.contains_var(VARIABLES[0]), pattern != expected);
        prop_assert_eq!(pattern.substitute(VARIABLES[0], &value), expected);
    }

    #[test]
    fn disjoint_parallel_substitution_matches_sequential(
        ([pattern, expected], [first, second]) in substitutions(),
    ) {
        let [a, b, _] = parameters();
        let map = HashMap::from_iter([(a, first.clone()), (b, second.clone())]);
        let parallel = pattern.substitute_type_params_parallel(&map);
        let sequential = pattern.substitute_type_param(a, &first).substitute_type_param(b, &second);
        prop_assert_eq!(&parallel, &sequential);
        prop_assert_eq!(parallel, expected);
    }
}
