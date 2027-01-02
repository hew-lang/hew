//! Exact local storage and aggregate projections with complete content partitions.

use rustc_hash::FxHashMap as HashMap;
use std::collections::{hash_map::Entry, BTreeMap, BTreeSet};

use hew_types::{ResolvedTy, TypeInstanceKey};

use crate::ownership::TypeFactTable;
use crate::{
    aggregate_field_recipes, AggregateFieldRecipe, AggregateShapeRef, OwnKind, OwnerRoot,
    PlaceBase, PlaceDecl, PlaceId, PlaceOrigin, SemAggregateShape, SemFunction, SemOp, SemOpKind,
    ValueId,
};

/// One declaration-order selection in a typed aggregate path.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub struct AggregateProjectionStep {
    pub shape: AggregateShapeRef,
    pub field: u32,
}

/// One exact selection, including a local root with an empty path.
/// Content availability is the availability of all `leaves`.
/// Intermediate projections have no independent initialized bit.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct AggregateProjection {
    pub place: PlaceId,
    pub root: OwnerRoot,
    pub path: Vec<AggregateProjectionStep>,
    pub recipe: AggregateFieldRecipe,
    /// Complete, non-overlapping partition in declaration order. Cleanup
    /// visits it in reverse order and destroys only initialized contents.
    pub leaves: Vec<PlaceId>,
}

/// A checked snapshot of one function's semantic storage relationships.
///
/// SSA roots retain their owned obligation; local roots have storage activity.
/// Content availability lives in
/// SIR's lifetime flow, not in this structural query. Physical lowering uses
/// these same paths, recipes and edge mappings; it does not rediscover them
/// through source names or storage offsets. Rebuild after changing places or
/// CFG root versions.
#[derive(Debug, Clone, PartialEq, Eq, Default)]
pub struct PlacePlan {
    projections: BTreeMap<PlaceId, AggregateProjection>,
    bases: BTreeMap<PlaceId, PlaceBase>,
    roots: BTreeMap<OwnerRoot, Vec<PlaceId>>,
}

impl PlacePlan {
    /// Immediate declared dependency of a projection or capture place.
    #[must_use]
    pub fn base(&self, place: PlaceId) -> Option<PlaceBase> {
        self.bases.get(&place).copied()
    }

    #[must_use]
    pub fn projection(&self, place: PlaceId) -> Option<&AggregateProjection> {
        self.projections.get(&place)
    }

    /// Every local or projected SSA root and its complete content partition.
    pub fn roots(&self) -> impl Iterator<Item = (OwnerRoot, &[PlaceId])> {
        self.roots
            .iter()
            .map(|(&root, leaves)| (root, leaves.as_slice()))
    }

    #[must_use]
    pub fn leaves(&self, root: OwnerRoot) -> Option<&[PlaceId]> {
        self.roots.get(&root).map(Vec::as_slice)
    }

    /// Exact source/destination leaf identities for an internal CFG transfer.
    ///
    /// # Errors
    /// Refuses a transfer that loses or invents a projection partition.
    pub fn transfer(
        &self,
        source: ValueId,
        destination: ValueId,
    ) -> Result<Vec<(PlaceId, PlaceId)>, String> {
        match (
            self.leaves(OwnerRoot::Value(source)),
            self.leaves(OwnerRoot::Value(destination)),
        ) {
            (None, None) => Ok(Vec::new()),
            (Some(source), Some(destination)) if source.len() == destination.len() => source
                .iter()
                .zip(destination)
                .map(|(&source, &destination)| {
                    let before = &self.projections[&source];
                    let after = &self.projections[&destination];
                    if before.path != after.path || before.recipe != after.recipe {
                        return Err(
                            "aggregate edge changes its complete projection partition".into()
                        );
                    }
                    Ok((source, destination))
                })
                .collect(),
            _ => Err("aggregate edge loses or invents projected field state".into()),
        }
    }
}

/// The declaration of one place.
///
/// A place's identity is not its position: a verifier negative removes or adds
/// a declaration to build a malformed table, and those shapes must still reach
/// their own diagnostics rather than an unknown-parent refusal.
pub(crate) fn declaration(places: &[PlaceDecl], id: PlaceId) -> Option<&PlaceDecl> {
    places.iter().find(|place| place.id == id)
}

/// Resolve the structural owner without inventing an SSA lifetime for a place.
/// Type/descriptor admission remains in `place_plan`.
pub(crate) fn place_path(
    places: &[PlaceDecl],
    id: PlaceId,
) -> Result<(OwnerRoot, Vec<AggregateProjectionStep>), String> {
    walk_place_path(id, |id| declaration(places, id), |_, step| step)
}

fn walk_place_path<'a, Step>(
    id: PlaceId,
    lookup: impl Fn(PlaceId) -> Option<&'a PlaceDecl>,
    step: impl Fn(PlaceBase, AggregateProjectionStep) -> Step,
) -> Result<(OwnerRoot, Vec<Step>), String> {
    let mut next = PlaceBase::Place(id);
    let mut fields = Vec::new();
    let mut seen = BTreeSet::new();
    let root =
        loop {
            match next {
                PlaceBase::Value(value) => break OwnerRoot::Value(value),
                PlaceBase::Place(id) => {
                    if !seen.insert(id) {
                        return Err("aggregate place has a cyclic parent path".into());
                    }
                    let place = lookup(id)
                        .ok_or_else(|| "aggregate place has an unknown parent".to_string())?;
                    match place.origin {
                        PlaceOrigin::Local => break OwnerRoot::Local(id),
                        PlaceOrigin::Session { .. } => break OwnerRoot::Session(id),
                        PlaceOrigin::Aggregate { base, shape, field } => {
                            fields.push(step(base, AggregateProjectionStep { shape, field }));
                            next = base;
                        }
                        _ => return Err(
                            "aggregate place parent is not an owned local or aggregate projection"
                                .into(),
                        ),
                    }
                }
            }
        };
    fields.reverse();
    Ok((root, fields))
}

fn value_definitions(function: &SemFunction) -> BTreeMap<ValueId, (OwnKind, ResolvedTy)> {
    let mut values = BTreeMap::new();
    for param in &function.params {
        values.insert(param.value, (param.own, param.ty.clone()));
    }
    for block in &function.blocks {
        for arg in &block.args {
            values.insert(arg.value, (arg.own, arg.ty.clone()));
        }
        for result in block.ops.iter().flat_map(|op| &op.results) {
            values.insert(result.id, (result.own, result.ty.clone()));
        }
        block.terminator.visit_results(|result| {
            values.insert(result.id, (result.own, result.ty.clone()));
        });
    }
    values
}

/// Resolve every aggregate projection and verify complete field coverage.
///
/// Each expanded aggregate declares every immediate field exactly once;
/// nested expansion replaces a parent's availability bit with its complete
/// child partition. SSA root versions on CFG edges carry identical partitions.
///
/// # Errors
/// Refuses borrowed roots, invalid paths/descriptors/types, incomplete field
/// coverage and CFG transfers that change the availability partition.
pub fn place_plan(
    defs: &hew_types::DefTable,
    function: &SemFunction,
    shapes: &[SemAggregateShape],
    facts: &TypeFactTable,
) -> Result<PlacePlan, String> {
    place_plan_for_body(defs, function, shapes, facts, &BTreeMap::new())
}

pub(crate) fn place_plan_for_body(
    defs: &hew_types::DefTable,
    function: &SemFunction,
    shapes: &[SemAggregateShape],
    facts: &TypeFactTable,
    resources: &BTreeMap<ResolvedTy, crate::ResourceRelease>,
) -> Result<PlacePlan, String> {
    if function.places.is_empty() {
        return Ok(PlacePlan::default());
    }
    let values = value_definitions(function);
    let mut declarations =
        HashMap::with_capacity_and_hasher(function.places.len(), rustc_hash::FxBuildHasher);
    // Keep the same first declaration as the linear lookup until the planner
    // reaches and refuses a duplicate ID.
    for place in function.places.iter().rev() {
        declarations.insert(place.id, place);
    }
    let mut recipes = ProjectionRecipes {
        close_seat: crate::PlaceLifetimes::record_close_seat(function, resources),
        defs,
        shapes,
        facts,
        roots: HashMap::default(),
        fields: HashMap::default(),
    };
    let mut plan = PlacePlan::default();
    let mut ids = BTreeSet::new();
    let mut paths = BTreeSet::new();
    let mut session_slots = BTreeSet::new();
    for place in &function.places {
        if !ids.insert(place.id) {
            return Err("projected places have duplicate identities".into());
        }
        match place.origin {
            PlaceOrigin::Capture { environment, .. }
            | PlaceOrigin::ActorState {
                state: environment, ..
            } => {
                plan.bases.insert(place.id, PlaceBase::Value(environment));
                continue;
            }
            PlaceOrigin::Runtime => {
                return Err("runtime places have no admitted lifetime contract".into());
            }
            PlaceOrigin::Local => {}
            PlaceOrigin::Session { context, slot, .. } => {
                if !session_slots.insert((context, slot))
                    || !function.params.iter().any(|parameter| {
                        parameter.value == context
                            && parameter.own == OwnKind::None
                            && parameter.ty
                                == (ResolvedTy::Pointer {
                                    is_mutable: true,
                                    pointee: Box::new(ResolvedTy::Unit),
                                })
                    })
                {
                    return Err(
                        "session places require distinct slots of a live context parameter".into(),
                    );
                }
            }
            PlaceOrigin::Aggregate { base, .. } => {
                plan.bases.insert(place.id, base);
            }
        }
        let projection = recipes.resolve(place, &declarations, &values)?;
        if !paths.insert((projection.root, projection.path.clone())) {
            return Err("aggregate projection has duplicate places for one field".into());
        }
        plan.projections.insert(place.id, projection);
    }
    let expanded = verify_partition_coverage(function, &plan, &recipes.fields)?;
    install_partitions(&mut plan, &expanded);
    verify_session_contents(function, &plan)?;

    let targets = function
        .blocks
        .iter()
        .map(|block| (block.id, block))
        .collect::<BTreeMap<_, _>>();
    for block in &function.blocks {
        let mut failure = None;
        block.terminator.visit_successors(|edge| {
            let Some(target) = targets.get(&edge.target) else {
                return;
            };
            for (source, destination) in edge.args.iter().zip(&target.args) {
                if let Err(reason) = plan.transfer(source.value, destination.value) {
                    failure = Some(reason);
                }
            }
        });
        if let Some(failure) = failure {
            return Err(failure);
        }
    }
    Ok(plan)
}

fn verify_session_contents(function: &SemFunction, plan: &PlacePlan) -> Result<(), String> {
    for place in &function.places {
        let PlaceOrigin::Session {
            contents: hew_types::session::SessionContents::Partial(paths),
            ..
        } = &place.origin
        else {
            continue;
        };
        let leaves = plan
            .leaves(OwnerRoot::Session(place.id))
            .ok_or_else(|| "session contents lack a canonical partition".to_string())?;
        let canonical: BTreeSet<Vec<u32>> = leaves
            .iter()
            .map(|leaf| {
                plan.projections[leaf]
                    .path
                    .iter()
                    .map(|step| step.field)
                    .collect()
            })
            .collect();
        let held: BTreeSet<_> = paths.iter().cloned().collect();
        if paths.is_empty()
            || paths.len() != held.len()
            || held.len() >= canonical.len()
            || !held.is_subset(&canonical)
        {
            return Err(
                "partial session contents must select distinct proper canonical leaves".into(),
            );
        }
    }

    Ok(())
}

/// A resource close owns its fields separately. A linear receiver must
/// stay whole until the verifier checks which fields its action consumed.
pub(crate) fn keeps_whole_owner(
    marker: hew_types::DeclarationMarker,
    close_receiver: bool,
) -> bool {
    use hew_types::DeclarationMarker;
    match marker {
        DeclarationMarker::None => false,
        DeclarationMarker::Resource => !close_receiver,
        DeclarationMarker::Linear => true,
    }
}

fn plain_field_recipes(
    defs: &hew_types::DefTable,
    shape: AggregateShapeRef,
    ty: &ResolvedTy,
    shapes: &[SemAggregateShape],
    facts: &TypeFactTable,
    close_receiver: bool,
) -> Result<Vec<AggregateFieldRecipe>, String> {
    let recipes = aggregate_field_recipes(shape, ty, shapes, facts)?;
    if let AggregateShapeRef::Record(id) = shape {
        let descriptor = shapes
            .get(id.0 as usize)
            .ok_or_else(|| "aggregate ancestor has no exact descriptor".to_string())?;
        if matches!(
            ty,
            ResolvedTy::Named {
                is_opaque: true,
                ..
            }
        ) {
            return Err("aggregate projection cannot traverse an opaque ancestor".into());
        }
        if ty.nominal_instance(defs) != descriptor.instance
            || (descriptor.instance.is_none() && ty != &descriptor.aggregate_ty)
        {
            return Err("aggregate ancestor descriptor has a different nominal identity".into());
        }
        if keeps_whole_owner(descriptor.marker, close_receiver) {
            return Err(
                "an ownership-marked record keeps one whole owner; read its fields through aggregate borrows"
                    .into(),
            );
        }
    }
    Ok(recipes)
}

type FieldGroup = (PlaceBase, AggregateShapeRef);
type FieldRecipes = HashMap<FieldGroup, Vec<AggregateFieldRecipe>>;

/// Recipes are shared by all projections of the same exact parent in this
/// function. Each entry still comes from the checked parent type and shape.
struct ProjectionRecipes<'a> {
    close_seat: Option<PlaceId>,
    defs: &'a hew_types::DefTable,
    shapes: &'a [SemAggregateShape],
    facts: &'a TypeFactTable,
    roots: HashMap<OwnerRoot, AggregateFieldRecipe>,
    fields: FieldRecipes,
}

impl ProjectionRecipes<'_> {
    fn resolve(
        &mut self,
        place: &PlaceDecl,
        declarations: &HashMap<PlaceId, &PlaceDecl>,
        values: &BTreeMap<ValueId, (OwnKind, ResolvedTy)>,
    ) -> Result<AggregateProjection, String> {
        let (root, fields) = walk_place_path(
            place.id,
            |id| declarations.get(&id).copied(),
            |base, step| (base, step),
        )?;
        let root_recipe = match self.roots.entry(root) {
            Entry::Occupied(entry) => entry.into_mut(),
            Entry::Vacant(entry) => {
                entry.insert(root_recipe(root, declarations, values, self.facts)?)
            }
        };
        let mut selected: Option<(FieldGroup, usize)> = None;
        for &(base, step) in &fields {
            let group = (base, step.shape);
            let count = if let Some(siblings) = self.fields.get(&group) {
                siblings.len()
            } else {
                let parent_ty = selected.map_or(&root_recipe.ty, |(parent, field)| {
                    &self.fields[&parent][field].ty
                });
                let siblings = plain_field_recipes(
                    self.defs,
                    step.shape,
                    parent_ty,
                    self.shapes,
                    self.facts,
                    self.close_seat.map(PlaceBase::Place) == Some(base),
                )?;
                let count = siblings.len();
                self.fields.insert(group, siblings);
                count
            };
            let field = step.field as usize;
            if field >= count {
                return Err("aggregate projection field is out of bounds".into());
            }
            selected = Some((group, field));
        }
        let recipe = selected.map_or_else(
            || root_recipe.clone(),
            |(group, field)| self.fields[&group][field].clone(),
        );
        if recipe.ty != place.ty {
            return Err("aggregate projection differs from its exact field type".into());
        }
        Ok(AggregateProjection {
            place: place.id,
            root,
            path: fields.into_iter().map(|(_, step)| step).collect(),
            recipe,
            leaves: Vec::new(),
        })
    }
}

fn root_recipe(
    root: OwnerRoot,
    declarations: &HashMap<PlaceId, &PlaceDecl>,
    values: &BTreeMap<ValueId, (OwnKind, ResolvedTy)>,
    facts: &TypeFactTable,
) -> Result<AggregateFieldRecipe, String> {
    let root_ty = match root {
        OwnerRoot::Value(value) => {
            let Some((OwnKind::Owned, ty)) = values.get(&value) else {
                return Err("aggregate projection requires an owned root; a loan cannot supply field ownership".into());
            };
            if OwnKind::of_ty(ty, facts)? != OwnKind::Owned {
                return Err("aggregate projection root has no owned type contract".into());
            }
            ty
        }
        OwnerRoot::Local(id) | OwnerRoot::Session(id) => {
            &declarations
                .get(&id)
                .ok_or_else(|| "local root has no declaration".to_string())?
                .ty
        }
    };
    let row = facts
        .get(&TypeInstanceKey(root_ty.clone()))
        .ok_or_else(|| "local root has no exact type facts".to_string())?;
    Ok(AggregateFieldRecipe {
        ty: root_ty.clone(),
        own: OwnKind::of_class(row.class),
        clone: row.clone,
    })
}

fn verify_partition_coverage(
    function: &SemFunction,
    plan: &PlacePlan,
    recipes: &FieldRecipes,
) -> Result<BTreeSet<(OwnerRoot, PlaceId)>, String> {
    let mut groups = BTreeMap::<_, (AggregateShapeRef, usize, BTreeSet<u32>)>::new();
    for place in &function.places {
        let PlaceOrigin::Aggregate { base, shape, field } = place.origin else {
            continue;
        };
        let root = plan.projections[&place.id].root;
        let count = recipes[&(base, shape)].len();
        let (previous_shape, expected, fields) = groups
            .entry((root, base))
            .or_insert_with(|| (shape, count, BTreeSet::new()));
        if *previous_shape != shape || *expected != count || !fields.insert(field) {
            return Err("aggregate sibling projections disagree on their parent descriptor".into());
        }
    }
    let mut expanded = BTreeSet::new();
    for ((root, base), (_, expected, fields)) in groups {
        if fields.len() != expected
            || fields
                .into_iter()
                .ne(0..u32::try_from(expected).map_err(|_| "aggregate field count exceeds u32")?)
        {
            return Err("aggregate projection partition omits a sibling field".into());
        }
        if let PlaceBase::Place(parent) = base {
            expanded.insert((root, parent));
        }
    }
    Ok(expanded)
}

fn install_partitions(plan: &mut PlacePlan, expanded: &BTreeSet<(OwnerRoot, PlaceId)>) {
    let mut leaves: Vec<_> = plan
        .projections
        .values()
        .filter(|projection| !expanded.contains(&(projection.root, projection.place)))
        .map(|projection| (projection.root, projection.path.clone(), projection.place))
        .collect();
    leaves.sort_by(|a, b| (&a.0, &a.1).cmp(&(&b.0, &b.1)));
    for projection in plan.projections.values_mut() {
        // All descendants of a projection occupy one range in path order.
        let start = leaves.partition_point(|(root, path, _)| {
            (root, path.as_slice()) < (&projection.root, projection.path.as_slice())
        });
        projection.leaves = leaves[start..]
            .iter()
            .take_while(|(root, path, _)| {
                *root == projection.root && path.starts_with(&projection.path)
            })
            .map(|(_, _, id)| *id)
            .collect();
    }
    for (root, _, place) in leaves {
        plan.roots.entry(root).or_default().push(place);
    }
}

pub(crate) fn verify_operation(
    function: &SemFunction,
    operation: &SemOp,
    types: &HashMap<ValueId, ResolvedTy>,
    facts: &TypeFactTable,
) -> Option<Result<(), String>> {
    let (id, stored, borrowed) = match &operation.kind {
        SemOpKind::LoadCopy { place }
        | SemOpKind::LoadTake { place }
        | SemOpKind::AllocPlace { place }
        | SemOpKind::EndLifetime { place } => (*place, None, false),
        SemOpKind::LoadBorrow { place } => (*place, None, true),
        SemOpKind::StoreInit { place, value } | SemOpKind::StoreAssign { place, value } => {
            (*place, Some(value.value), false)
        }
        _ => return None,
    };
    let place = declaration(&function.places, id)?;
    let (PlaceOrigin::Aggregate { .. } | PlaceOrigin::Local | PlaceOrigin::Session { .. }) =
        place.origin
    else {
        return None;
    };
    Some((|| {
        if matches!(
            operation.kind,
            SemOpKind::AllocPlace { .. } | SemOpKind::EndLifetime { .. }
        ) {
            if place.origin != PlaceOrigin::Local || !operation.results.is_empty() {
                return Err(
                    "storage lifetime operations require a local root and no result".into(),
                );
            }
            return Ok(());
        }
        if let Some(value) = stored {
            if !operation.results.is_empty() || types.get(&value) != Some(&place.ty) {
                return Err(
                    "aggregate field assignment must transfer one exact value with no result"
                        .into(),
                );
            }
            return Ok(());
        }
        let [result] = operation.results.as_slice() else {
            return Err("aggregate place load requires exactly one result".into());
        };
        if !crate::call_boundary_types_match(&result.ty, &place.ty) {
            return Err("aggregate place load changes its field type".into());
        }
        if borrowed {
            if result.own != OwnKind::Guaranteed {
                return Err(
                    "aggregate field loan requires its exact root and guaranteed access".into(),
                );
            }
        } else if matches!(operation.kind, SemOpKind::LoadCopy { .. })
            && facts
                .get(&TypeInstanceKey(place.ty.clone()))
                .is_none_or(|facts| facts.clone == hew_types::CloneKind::None)
        {
            return Err("aggregate field has no copy operation".into());
        }
        Ok(())
    })())
}
