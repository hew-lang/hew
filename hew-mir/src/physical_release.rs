//! What releasing a value does, per release glue identity.
//!
//! Faults and observable releases come from SIR. Physical continuation ABI
//! selection supplies suspension, including an authored close's callee.

use super::{DestroyAction, PhysicalModule, PhysicalValueRecipe};
use hew_sir::{ReleaseProperties, TypeReleaseEffects};
use std::collections::BTreeMap;

#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
struct Effects {
    semantic: ReleaseProperties,
    suspends: bool,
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
        semantic: &BTreeMap<hew_types::ResolvedTy, TypeReleaseEffects>,
    ) -> Self {
        let resources = module
            .resources
            .iter()
            .map(|resource| {
                let suspends = resource.release.close_callable().map_or_else(
                    || resource.release.releases_continuation(),
                    |close| module.callables[close.0 as usize].is_resumable,
                );
                Effects {
                    semantic: semantic
                        .get(&resource.ty)
                        .map_or_else(ReleaseProperties::default, |row| row.whole),
                    suspends,
                }
            })
            .collect();
        let mut table = Tables::compute(module, resources);
        macro_rules! project {
            ($table:ident, $glue:ident, $disposition:ident) => {
                for (row, glue) in table.$table.iter_mut().zip(&module.$glue) {
                    row.semantic = semantic
                        .get(&glue.ty)
                        .map_or_else(ReleaseProperties::default, |row| row.$disposition);
                }
            };
        }
        project!(aggregate, aggregate_glue, members);
        project!(variant, variant_glue, whole);
        project!(vector, vector_glue, whole);
        project!(map, map_glue, whole);
        project!(set, set_glue, whole);
        project!(shared, shared_glue, whole);
        Self { table }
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
        self.table.holds(action).suspends
    }
}

impl Tables {
    fn compute(module: &PhysicalModule, resource: Vec<Effects>) -> Self {
        let mut table = Self {
            resource,
            aggregate: vec![Effects::default(); module.aggregate_glue.len()],
            variant: vec![Effects::default(); module.variant_glue.len()],
            vector: vec![Effects::default(); module.vector_glue.len()],
            map: vec![Effects::default(); module.map_glue.len()],
            set: vec![Effects::default(); module.set_glue.len()],
            shared: vec![Effects::default(); module.shared_glue.len()],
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
                    .any(|case| table.any_recipe(&case.fields));
                settled &= !raise(&mut table.variant[glue.id.0 as usize], holds);
            }
            for glue in &module.vector_glue {
                let holds = if matches!(glue.ty, hew_types::ResolvedTy::Array(_, 0)) {
                    false
                } else {
                    table.recipe(&glue.element)
                };
                settled &= !raise(&mut table.vector[glue.id.0 as usize], holds);
            }
            for glue in &module.map_glue {
                let holds = table.recipe(&glue.key) || table.recipe(&glue.value);
                settled &= !raise(&mut table.map[glue.id.0 as usize], holds);
            }
            for glue in &module.set_glue {
                let holds = table.recipe(&glue.element);
                settled &= !raise(&mut table.set[glue.id.0 as usize], holds);
            }
            // Releasing the last strong reference runs the payload's own
            // release, so a shared handle answers exactly as its payload does.
            for glue in &module.shared_glue {
                let holds = table.recipe(&glue.payload);
                settled &= !raise(&mut table.shared[glue.id.0 as usize], holds);
            }
        }
        table
    }

    fn holds(&self, action: DestroyAction) -> Effects {
        match action {
            DestroyAction::Encoding(_)
            | DestroyAction::StringRelease
            | DestroyAction::BytesRelease
            | DestroyAction::ActorRelease
            | DestroyAction::PoolRelease
            // A weak handle owns no payload; dropping one only decrements.
            | DestroyAction::WeakRelease => Effects::default(),
            DestroyAction::Callable | DestroyAction::TraitObject => Effects {
                semantic: ReleaseProperties::ERASED, suspends: true,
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

    fn recipe(&self, recipe: &PhysicalValueRecipe) -> bool {
        recipe
            .destroy
            .is_some_and(|action| self.holds(action).suspends)
    }

    fn any_recipe(&self, recipes: &[PhysicalValueRecipe]) -> bool {
        recipes.iter().any(|recipe| self.recipe(recipe))
    }
}

/// Add newly discovered suspension and report whether the fixpoint moved.
fn raise(entry: &mut Effects, suspends: bool) -> bool {
    let changed = suspends && !entry.suspends;
    entry.suspends |= suspends;
    changed
}
