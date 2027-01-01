//! What releasing a value does, per release glue identity.
//!
//! Faults and observable releases come from SIR. Physical continuation ABI
//! selection supplies suspension, including an authored close's callee.

use super::{DestroyAction, PhysicalError, PhysicalModule, PhysicalValueRecipe};
use hew_sir::{ReleaseProperties, TypeReleaseEffects};
use hew_types::ResolvedTy;
use std::collections::BTreeMap;

/// The physical order of indexed fields in aggregate and actor storage.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum FieldReleaseOrder {
    ReverseDeclaration,
}

pub const FIELD_RELEASE_ORDER: FieldReleaseOrder = FieldReleaseOrder::ReverseDeclaration;

/// Arrays and vectors use the runtime's forward cursor over initialized slots.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum SequenceReleaseOrder {
    Forward,
}

pub const SEQUENCE_RELEASE_ORDER: SequenceReleaseOrder = SequenceReleaseOrder::Forward;

/// Ordered field projections, retaining their original storage indices.
pub fn release_field_indices(count: usize) -> impl Iterator<Item = usize> {
    match FIELD_RELEASE_ORDER {
        FieldReleaseOrder::ReverseDeclaration => (0..count).rev(),
    }
}

/// Iterate the actual destroy actions in release order.
pub fn release_fields(
    fields: &[PhysicalValueRecipe],
) -> impl Iterator<Item = (usize, &PhysicalValueRecipe, DestroyAction)> {
    release_field_indices(fields.len()).filter_map(|index| {
        let field = &fields[index];
        field.destroy.map(|action| (index, field, action))
    })
}

#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
struct Effects {
    semantic: ReleaseProperties,
    held: Held,
}

/// What a value gets from any one of the owners it holds.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
struct Held {
    suspends: bool,
    chain: bool,
    observable: bool,
}

impl std::ops::BitOr for Held {
    type Output = Self;

    fn bitor(self, other: Self) -> Self {
        Self {
            suspends: self.suspends || other.suspends,
            chain: self.chain || other.chain,
            observable: self.observable || other.observable,
        }
    }
}

#[derive(Debug, Clone, Default, PartialEq, Eq)]
struct Tables {
    resource: Vec<Effects>,
    aggregate: Vec<Effects>,
    variant: Vec<Effects>,
    vector: Vec<Effects>,
    map: Vec<Effects>,
    set: Vec<Effects>,
    shared: Vec<Effects>,
}

/// What releasing a value does, resolved once per module.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct ReleaseEffects {
    table: Tables,
}

impl ReleaseEffects {
    /// Project SIR release facts onto physical glue and resolve suspension.
    pub(crate) fn project(
        module: &PhysicalModule,
        semantic: &BTreeMap<ResolvedTy, TypeReleaseEffects>,
    ) -> Result<Self, PhysicalError> {
        let required = |ty: &ResolvedTy| {
            semantic.get(ty).ok_or_else(|| {
                PhysicalError::new(format!(
                    "physical release of `{}` has no checked SIR release effects",
                    ty.user_facing()
                ))
            })
        };
        let resources = module
            .resources
            .iter()
            .map(|resource| {
                let suspends = resource.release.close_callable().map_or_else(
                    || resource.release.releases_continuation(),
                    |close| module.callables[close.0 as usize].is_resumable,
                );
                Ok(Effects {
                    semantic: required(&resource.ty)?.whole,
                    held: Held {
                        suspends,
                        chain: required(&resource.ty)?.chains,
                        observable: true,
                    },
                })
            })
            .collect::<Result<_, PhysicalError>>()?;
        let mut table = Tables::compute(module, resources, &|ty| {
            semantic.get(ty).is_some_and(|effects| effects.chains)
        });
        macro_rules! project {
            ($table:ident, $glue:ident, $disposition:ident, $required:expr) => {
                for (row, glue) in table.$table.iter_mut().zip(&module.$glue) {
                    if $required(glue) {
                        row.semantic = required(&glue.ty)?.$disposition;
                    }
                }
            };
        }
        project!(
            aggregate,
            aggregate_glue,
            members,
            |glue: &super::PhysicalAggregateGlue| glue.own != hew_sir::OwnKind::None
        );
        project!(
            variant,
            variant_glue,
            whole,
            |glue: &super::PhysicalVariantGlue| glue.own != hew_sir::OwnKind::None
        );
        project!(vector, vector_glue, whole, |_| true);
        project!(map, map_glue, whole, |_| true);
        project!(set, set_glue, whole, |_| true);
        project!(shared, shared_glue, whole, |_| true);
        Ok(Self { table })
    }

    /// Whether releasing a value through `action` runs any user-visible
    /// action, so the runtime must not defer it into a walk in progress.
    #[must_use]
    pub fn runs_user_code(&self, action: DestroyAction) -> bool {
        self.table.holds(action).semantic.runs_user_code
    }

    /// Whether releasing a value through `action` can raise a fault the
    /// enclosing frame must own.
    #[must_use]
    pub fn raises_fault(&self, action: DestroyAction) -> bool {
        self.table.holds(action).semantic.may_fault
    }

    /// Whether consuming this value requires a continuation, including erased
    /// owners whose stored descriptor supplies the concrete release effect.
    #[must_use]
    pub fn suspends(&self, action: DestroyAction) -> bool {
        self.table.holds(action).held.suspends
    }

    /// Whether a value released through `action` can hold a chain of values
    /// without a bound: one of a type that can hold its own kind, or an erased
    /// value, which can hold any.
    #[must_use]
    pub fn may_chain(&self, action: DestroyAction) -> bool {
        self.table.holds(action).held.chain
    }

    /// Whether releasing a value through `action` runs no user code, raises no
    /// fault and never waits, so it can finish in place.
    #[must_use]
    pub fn completes_in_place(&self, action: DestroyAction) -> bool {
        !(self.runs_user_code(action) || self.raises_fault(action) || self.suspends(action))
    }

    /// Whether a program can tell when a value is released through `action`:
    /// the release may run a `close`, or give up a counted reference that a
    /// `close` can count or upgrade.
    #[must_use]
    pub fn is_observable(&self, action: DestroyAction) -> bool {
        self.table.holds(action).held.observable
    }
}

impl Tables {
    /// A chain of unbounded length that runs user code takes a continuation,
    /// so that releasing it needs no native stack for each link.
    fn compute(
        module: &PhysicalModule,
        resource: Vec<Effects>,
        chains: &dyn Fn(&ResolvedTy) -> bool,
    ) -> Self {
        let seed = |ty: &ResolvedTy| Effects {
            semantic: ReleaseProperties::default(),
            held: Held {
                suspends: chains(ty),
                chain: chains(ty),
                observable: false,
            },
        };
        macro_rules! seeds {
            ($glue:ident) => {
                module.$glue.iter().map(|glue| seed(&glue.ty)).collect()
            };
        }
        let mut table = Self {
            resource,
            aggregate: seeds!(aggregate_glue),
            variant: seeds!(variant_glue),
            vector: seeds!(vector_glue),
            map: seeds!(map_glue),
            set: seeds!(set_glue),
            shared: seeds!(shared_glue),
        };
        let mut settled = false;
        while !settled {
            settled = true;
            for glue in &module.aggregate_glue {
                let holds = table.any_recipe(&glue.fields);
                settled &= !raise(&mut table.aggregate[glue.id.0 as usize], holds);
            }
            for glue in &module.variant_glue {
                let holds = glue
                    .variants
                    .iter()
                    .map(|case| table.any_recipe(&case.fields))
                    .fold(Held::default(), |held, case| held | case);
                settled &= !raise(&mut table.variant[glue.id.0 as usize], holds);
            }
            for glue in &module.vector_glue {
                let holds = if matches!(glue.ty, hew_types::ResolvedTy::Array(_, 0)) {
                    Held::default()
                } else {
                    table.recipe(&glue.element)
                };
                settled &= !raise(&mut table.vector[glue.id.0 as usize], holds);
            }
            for glue in &module.map_glue {
                let holds = table.recipe(&glue.key) | table.recipe(&glue.value);
                settled &= !raise(&mut table.map[glue.id.0 as usize], holds);
            }
            for glue in &module.set_glue {
                let holds = table.recipe(&glue.element);
                settled &= !raise(&mut table.set[glue.id.0 as usize], holds);
            }
            // Releasing the last strong reference runs the payload's own
            // release, so a shared handle suspends exactly as its payload does.
            for glue in &module.shared_glue {
                let holds = Held {
                    observable: true,
                    ..table.recipe(&glue.payload)
                };
                settled &= !raise(&mut table.shared[glue.id.0 as usize], holds);
            }
        }
        table
    }

    fn holds(&self, action: DestroyAction) -> Effects {
        match action {
            DestroyAction::Encoding
            | DestroyAction::StringRelease
            | DestroyAction::BytesRelease => Effects::default(),
            DestroyAction::EndHandle
            | DestroyAction::ActorRelease
            | DestroyAction::StartKeysRelease | DestroyAction::ChildrenRelease
            // A weak handle owns no payload; dropping one only decrements.
            | DestroyAction::WeakRelease => Effects {
                held: Held { suspends: false, chain: false, observable: true },
                ..Effects::default()
            },
            DestroyAction::Callable | DestroyAction::TraitObject | DestroyAction::SharedTraitObject => Effects {
                semantic: ReleaseProperties::ERASED,
                held: Held { suspends: true, chain: true, observable: true },
            },
            DestroyAction::Resource(id) => self.resource[id.0 as usize],
            DestroyAction::Aggregate(id) => self.aggregate[id.0 as usize],
            DestroyAction::Variant(id) => self.variant[id.0 as usize],
            DestroyAction::Vector(id) | DestroyAction::Array(id) => self.vector[id.0 as usize],
            DestroyAction::Map(id) => self.map[id.0 as usize],
            DestroyAction::Set(id) => self.set[id.0 as usize],
            DestroyAction::RcRelease(id) => self.shared[id.0 as usize],
        }
    }

    fn recipe(&self, recipe: &PhysicalValueRecipe) -> Held {
        recipe
            .destroy
            .map_or_else(Held::default, |action| self.holds(action).held)
    }

    fn any_recipe(&self, recipes: &[PhysicalValueRecipe]) -> Held {
        recipes
            .iter()
            .fold(Held::default(), |held, recipe| held | self.recipe(recipe))
    }
}

/// Add newly discovered effects and report whether the fixpoint moved.
fn raise(entry: &mut Effects, held: Held) -> bool {
    let raised = entry.held | held;
    std::mem::replace(&mut entry.held, raised) != raised
}
