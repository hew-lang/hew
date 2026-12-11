//! Collection operations that release elements inside the runtime call.
//!
//! Assigning a vector or array element or inserting a map value releases the
//! value it replaces, clearing a vector or map releases every element, and a
//! map key or set element equal to one already present is released when it
//! is stored or removed. A linear element may be
//! released implicitly only on a fault or cancellation edge, so each such
//! operation on a linear element type is refused where it is called, after
//! specialization, with the way to take the elements out instead.

use std::collections::{BTreeMap, BTreeSet};

use hew_types::runtime_call::{ArrayValueOp, MapValueOp, SetValueOp, VecValueOp};
use hew_types::{BuiltinType, ResolvedTy, RuntimeCallFamily, TypeHead, ValueClass};

use crate::{CallableId, SemModule, SemTerminator, SirSourceRefusal};

/// The element types an operation releases implicitly, each with how to take
/// it out instead.
fn released(family: RuntimeCallFamily, receiver: &ResolvedTy) -> Vec<(&ResolvedTy, Help)> {
    let builtin_args = |builtin| match receiver {
        ResolvedTy::Named {
            head: TypeHead::Builtin(head),
            args,
            ..
        } if *head == builtin => Some(args),
        _ => None,
    };
    match family {
        RuntimeCallFamily::Vector(op @ (VecValueOp::Set | VecValueOp::Clear)) => {
            let help = if op == VecValueOp::Set {
                Help::VecAssign
            } else {
                Help::VecClear
            };
            builtin_args(BuiltinType::Vec)
                .map(|args| args.iter().map(|arg| (arg, help)).collect())
                .unwrap_or_default()
        }
        RuntimeCallFamily::Array(ArrayValueOp::Set) => match receiver {
            ResolvedTy::Array(element, _) => vec![(element.as_ref(), Help::ArrayAssign)],
            _ => Vec::new(),
        },
        // A key equal to a present one is released by every map operation
        // that stores, removes or clears keys.
        RuntimeCallFamily::Map(op) => {
            let Some(args) = builtin_args(BuiltinType::HashMap) else {
                return Vec::new();
            };
            let mut released = Vec::new();
            if matches!(
                op,
                MapValueOp::Insert
                    | MapValueOp::InsertVacant
                    | MapValueOp::Remove
                    | MapValueOp::Clear
            ) {
                released.extend(args.first().map(|key| (key, Help::Key)));
            }
            match op {
                MapValueOp::Insert => {
                    released.extend(args.get(1).map(|value| (value, Help::MapInsert)));
                }
                MapValueOp::Clear => {
                    released.extend(args.get(1).map(|value| (value, Help::MapClear)));
                }
                _ => {}
            }
            released
        }
        RuntimeCallFamily::Set(SetValueOp::Insert | SetValueOp::Remove | SetValueOp::Clear) => {
            builtin_args(BuiltinType::HashSet)
                .map(|args| args.iter().map(|arg| (arg, Help::Key)).collect())
                .unwrap_or_default()
        }
        _ => Vec::new(),
    }
}

#[derive(Clone, Copy)]
enum Help {
    VecAssign,
    VecClear,
    ArrayAssign,
    MapInsert,
    MapClear,
    Key,
}

impl Help {
    fn message(self, receiver: &str) -> String {
        match self {
            Self::VecAssign | Self::ArrayAssign => {
                format!(
                    "assigning an element of `{receiver}` releases the linear element it replaces"
                )
            }
            Self::MapInsert => {
                format!("inserting into `{receiver}` releases the linear value a present key holds")
            }
            Self::VecClear | Self::MapClear => {
                format!("clearing `{receiver}` releases its linear elements")
            }
            Self::Key => format!(
                "`{receiver}` keys by a linear type, and an equal key would be released implicitly"
            ),
        }
    }

    fn help(self) -> &'static str {
        match self {
            Self::VecAssign => {
                "take the old element out first: `v.push(new); v.swap(i, v.len() - 1); let old = v.pop();`"
            }
            Self::VecClear => {
                "take each element out with `v.pop()`, or consume the vector with `for item in v.into_iter()`"
            }
            Self::ArrayAssign => {
                "hold replaceable linear elements in a `Vec`, whose `swap` and `pop` hand them back"
            }
            Self::MapInsert => {
                "use `m.replace(key, value)`, which returns the value it displaces as an `Option`"
            }
            Self::MapClear => "take each value out with `m.remove(key)`, which returns it",
            Self::Key => {
                "key the collection by an identifier and keep the linear value in a `HashMap` value or a `Vec`"
            }
        }
    }
}

/// Refuse each element-releasing collection operation on a linear element
/// type in the demanded bodies.
pub(crate) fn refusals(
    module: &SemModule,
    debug: &crate::SemDebugFacts,
) -> Vec<(CallableId, SirSourceRefusal)> {
    let linear = |ty: &ResolvedTy| {
        module
            .type_facts
            .get(&hew_types::TypeInstanceKey(ty.clone()))
            .is_some_and(|facts| facts.class == ValueClass::Linear)
    };
    let mut refusals = Vec::new();
    for function in &module.functions {
        let mut types: Option<BTreeMap<_, _>> = None;
        for block in &function.blocks {
            let SemTerminator::RtCall { family, args, .. } = &block.terminator else {
                continue;
            };
            if !family.releases_receiver_contents() {
                continue;
            }
            let Some(receiver) = args.first() else {
                continue;
            };
            let types = types.get_or_insert_with(|| function.value_types());
            let Some(receiver) = types.get(&receiver.operand.value).copied() else {
                continue;
            };
            let Some(help) = released(*family, receiver)
                .into_iter()
                .find_map(|(element, help)| linear(element).then_some(help))
            else {
                continue;
            };
            let site = match &block.terminator_provenance {
                crate::Provenance::Site(site) => Some(*site),
                crate::Provenance::Derived(sites) => sites.first().copied(),
                crate::Provenance::Synthesized => None,
            };
            let span = site
                .and_then(|site| debug.coverage_sites.get(&site))
                .map_or_else(|| function.span.clone(), |source| source.span.clone());
            refusals.push((
                function.callable,
                SirSourceRefusal {
                    kind: crate::SirOwnershipError::LinearElementRelease,
                    message: help.message(&receiver.user_facing().to_string()),
                    span: Some(span),
                    step: None,
                    help: vec![help.help().to_string()],
                    generator: None,
                    source: function.source_origin.clone(),
                },
            ));
        }
    }
    refusals
}

/// Refuse each assignment over a linear actor state field that may still
/// hold its value. Assigning releases what the seat holds, which a linear
/// value may only be on a fault or cancellation edge, so the seat must have
/// been taken on every path into the assignment. An assignment to part of a
/// seat moves the seat out and back, and the verifier refuses the linear
/// part it would drop.
pub(crate) fn seat_overwrite_refusals(
    module: &SemModule,
    debug: &crate::SemDebugFacts,
    checked: &BTreeMap<CallableId, crate::CheckedFunction>,
) -> Vec<(CallableId, SirSourceRefusal)> {
    let linear = |ty: &ResolvedTy| {
        module
            .type_facts
            .get(&hew_types::TypeInstanceKey(ty.clone()))
            .is_some_and(|facts| facts.class == ValueClass::Linear)
    };
    let mut refusals = Vec::new();
    for function in &module.functions {
        let Some(analysis) = checked.get(&function.callable) else {
            continue;
        };
        let seats: BTreeSet<_> = function
            .places
            .iter()
            .filter(|place| {
                matches!(place.origin, crate::PlaceOrigin::ActorState { .. }) && linear(&place.ty)
            })
            .map(|place| place.id)
            .collect();
        if seats.is_empty() {
            continue;
        }
        for op in function.blocks.iter().flat_map(|block| &block.ops) {
            let crate::SemOpKind::StoreAssign { place, .. } = &op.kind else {
                continue;
            };
            if !seats.contains(place) || !analysis.place_lifetimes().may_hold(op.id, *place) {
                continue;
            }
            let site = match &op.provenance {
                crate::Provenance::Site(site) => Some(*site),
                crate::Provenance::Derived(sites) => sites.first().copied(),
                crate::Provenance::Synthesized => None,
            };
            let span = site
                .and_then(|site| debug.coverage_sites.get(&site))
                .map_or_else(|| function.span.clone(), |source| source.span.clone());
            let name = function.binding_rooting(*place).map_or_else(
                || "this state field".to_string(),
                |b| format!("`{}`", b.name),
            );
            refusals.push((
                function.callable,
                SirSourceRefusal {
                    kind: crate::SirOwnershipError::LinearSeatOverwrite,
                    message: format!(
                        "assigning {name} would release the linear value it may still hold"
                    ),
                    span: Some(span),
                    step: None,
                    help: vec![
                        "take the value out on every path first, for example with `if let` or `match`, and consume it".to_string(),
                    ],
                    generator: None,
                    source: function.source_origin.clone(),
                },
            ));
        }
    }
    refusals
}
