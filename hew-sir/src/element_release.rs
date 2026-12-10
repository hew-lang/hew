//! Collection operations that release elements inside the runtime call.
//!
//! Assigning a vector or array element releases the element it replaces, and
//! clearing a vector or map releases every element. A linear element may be
//! released implicitly only on a fault or cancellation edge, so each such
//! operation on a linear element type is refused where it is called, after
//! specialization, with the way to take the elements out instead.

use std::collections::BTreeMap;

use hew_types::runtime_call::{ArrayValueOp, MapValueOp, VecValueOp};
use hew_types::{BuiltinType, ResolvedTy, RuntimeCallFamily, TypeHead, ValueClass};

use crate::{CallableId, SemModule, SemTerminator, SirSourceRefusal};

/// The element types an operation releases, and how to take them out.
fn released(family: RuntimeCallFamily, receiver: &ResolvedTy) -> Option<(Vec<&ResolvedTy>, Help)> {
    match (family, receiver) {
        (
            RuntimeCallFamily::Vector(op @ (VecValueOp::Set | VecValueOp::Clear)),
            ResolvedTy::Named {
                head: TypeHead::Builtin(BuiltinType::Vec),
                args,
                ..
            },
        ) => Some((
            args.iter().collect(),
            if op == VecValueOp::Set {
                Help::VecAssign
            } else {
                Help::VecClear
            },
        )),
        (RuntimeCallFamily::Array(ArrayValueOp::Set), ResolvedTy::Array(element, _)) => {
            Some((vec![element.as_ref()], Help::ArrayAssign))
        }
        (
            RuntimeCallFamily::Map(MapValueOp::Clear),
            ResolvedTy::Named {
                head: TypeHead::Builtin(BuiltinType::HashMap),
                args,
                ..
            },
        ) => Some((args.iter().collect(), Help::MapClear)),
        _ => None,
    }
}

#[derive(Clone, Copy)]
enum Help {
    VecAssign,
    VecClear,
    ArrayAssign,
    MapClear,
}

impl Help {
    fn message(self, receiver: &str) -> String {
        match self {
            Self::VecAssign | Self::ArrayAssign => {
                format!(
                    "assigning an element of `{receiver}` releases the linear element it replaces"
                )
            }
            Self::VecClear | Self::MapClear => {
                format!("clearing `{receiver}` releases its linear elements")
            }
        }
    }

    fn help(self) -> &'static str {
        match self {
            Self::VecAssign => {
                "take the old element out first: `v.push(new); v.swap(i, v.len() - 1); let old = v.pop();`"
            }
            Self::VecClear => {
                "take each element out with `v.pop()`, or consume the vector with `for item in v`"
            }
            Self::ArrayAssign => {
                "hold replaceable linear elements in a `Vec`, whose `swap` and `pop` hand them back"
            }
            Self::MapClear => "take each value out with `m.remove(key)`, which returns it",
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
            let Some((elements, help)) = released(*family, receiver) else {
                continue;
            };
            if !elements.into_iter().any(linear) {
                continue;
            }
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
