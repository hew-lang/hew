//! Module-level lowering from ownership SIR into physical MIR: glue construction and the type inventory.

use super::{
    actor_value_recipes, callable, capability, check_physical_module, collection_type_arguments,
    debug_field, debug_variant_field, physical_value_recipe, sequence_element_type,
    shared_handle_payload, structural, suspend, AggregateShapeRef, BTreeMap, BTreeSet, BlockId,
    BuiltinType, CallResult, CloneAction, CloneKind, DestroyAction, OwnKind, ParamCarrier,
    PhysicalAggregateDescriptor, PhysicalAggregateGlue, PhysicalAggregateId, PhysicalBlock,
    PhysicalCallSignature, PhysicalCallable, PhysicalClosure, PhysicalDebug, PhysicalDebugFunction,
    PhysicalDebugLocal, PhysicalDebugSite, PhysicalDebugVariant, PhysicalEnvironmentGlue,
    PhysicalError, PhysicalFunction, PhysicalLayout, PhysicalMapDescriptor, PhysicalMapGlue,
    PhysicalMapId, PhysicalModule, PhysicalOffload, PhysicalOffloadSlot, PhysicalRepr,
    PhysicalResourceDescriptor, PhysicalResourceId, PhysicalSetDescriptor, PhysicalSetGlue,
    PhysicalSetId, PhysicalSharedDescriptor, PhysicalSharedGlue, PhysicalSharedId, PhysicalStorage,
    PhysicalTarget, PhysicalTerminator, PhysicalTypeInventory, PhysicalVariantCase,
    PhysicalVariantDescriptor, PhysicalVariantGlue, PhysicalVariantId, PhysicalVectorDescriptor,
    PhysicalVectorGlue, PhysicalVectorId, PhysicalVtable, PhysicalVtableId, PhysicalVtableSlot,
    ReleaseEffects, ResolvedTy, SemFunction, SemModule, SemTerminator, StorageId, StorageOrigin,
    ValueId, VerifiedPhysicalModule,
};

/// An immutable semantic input and its exact demanded physical types.
/// Target layout resolution and MIR realization consume the same inventory.
#[derive(Debug)]
pub struct PhysicalPlan<'a> {
    checked: hew_sir::CheckedModule<'a>,
    inventory: PhysicalTypeInventory,
    sources: BTreeMap<u32, super::PhysicalSourceFile>,
}

impl<'a> PhysicalPlan<'a> {
    #[must_use]
    pub fn new(checked: hew_sir::CheckedModule<'a>) -> Self {
        let inventory = physical_type_inventory(checked.module());
        Self {
            checked,
            inventory,
            sources: BTreeMap::new(),
        }
    }

    /// Supply the source files bodies index, by file span index. A body whose
    /// file is absent still lowers; its file table entry carries no lines.
    #[must_use]
    pub fn with_sources(mut self, sources: BTreeMap<u32, super::PhysicalSourceFile>) -> Self {
        self.sources = sources;
        self
    }

    #[must_use]
    pub fn inventory(&self) -> &PhysicalTypeInventory {
        &self.inventory
    }

    /// The callables whose entry safepoint observes cancellation on a target
    /// whose ordinary functions poll on their own stack: resumable bodies,
    /// bodies that may recurse without bound, and bodies a loop re-enters at
    /// their entry. Every other entry is only its stack check.
    #[must_use]
    pub fn polled_entries(&self) -> BTreeSet<hew_sir::CallableId> {
        let semantic = suspend::semantic_callables(&self.checked, true);
        let mut polled = semantic.resumable;
        polled.extend(semantic.polled_entries);
        for function in &self.checked.module().functions {
            if self
                .checked
                .function(function.callable)
                .is_some_and(|certificate| {
                    !certificate.cfg().predecessors_of(function.entry).is_empty()
                })
            {
                polled.insert(function.callable);
            }
        }
        polled
    }

    /// Project verified waits, copies, closes and boundary ownership facts
    /// from optimized SIR and the target-independent physical recipe inventory.
    ///
    /// # Errors
    /// Returns a recipe-resolution error if a verified semantic type lacks its
    /// expected physical glue descriptor.
    pub fn cost_report(&self) -> Result<super::cost::PhysicalCostReport, PhysicalError> {
        super::cost::project_cost_report(&self.checked, &self.inventory)
    }

    /// Realize this plan with target layouts measured for its inventory.
    ///
    /// # Errors
    /// Returns a layout, ownership-realization or physical verification diagnostic.
    pub fn lower(self, target: PhysicalTarget) -> Result<VerifiedPhysicalModule, PhysicalError> {
        lower_physical_with_inventory(&self.checked, &self.inventory, target, self.sources)
    }

    /// Realize target representations from primitive target scalars and lower
    /// this plan to verified physical MIR.
    ///
    /// # Errors
    /// Returns a representation, case-count, layout, ownership-realization, or
    /// physical verification diagnostic.
    pub fn lower_for_target(
        self,
        scalars: &super::TargetScalars,
    ) -> Result<VerifiedPhysicalModule, PhysicalError> {
        let target = super::realize_target_for_inventory(scalars, &self.inventory)?;
        self.lower(target)
    }
}

/// Lower raw ownership SIR into the sole target-realized MIR.
///
/// This boundary verifies raw SIR, resolves every type layout and
/// explicit ownership action, then verifies the resulting storage/CFG model.
/// Code generation accepts only the returned immutable wrapper.
///
/// # Errors
///
/// Returns [`PhysicalError`] when SIR verification fails, a concrete target
/// layout is absent, an ownership action has no admitted physical realization,
/// or the resulting storage/CFG model violates the physical verifier.
pub fn lower_physical_module(
    module: &SemModule,
    target: PhysicalTarget,
) -> Result<VerifiedPhysicalModule, PhysicalError> {
    let checked = hew_sir::check_module(module).map_err(|diagnostics| {
        PhysicalError::new(format!(
            "SIR verification failed before physical lowering: {:?}",
            diagnostics[0].kind
        ))
    })?;
    PhysicalPlan::new(checked).lower(target)
}

#[expect(
    clippy::too_many_lines,
    reason = "materializes the complete checked module and its callable ABI"
)]
fn lower_physical_with_inventory(
    checked: &hew_sir::CheckedModule<'_>,
    inventory: &PhysicalTypeInventory,
    target: PhysicalTarget,
    sources: BTreeMap<u32, super::PhysicalSourceFile>,
) -> Result<VerifiedPhysicalModule, PhysicalError> {
    let module = checked.module();

    let PhysicalGlue {
        resources,
        environment_glue,
        aggregate_glue,
        variant_glue,
        vector_glue,
        map_glue,
        set_glue,
        shared_glue,
        ids,
    } = build_glue(module, inventory)?;

    let semantic = suspend::semantic_callables(checked, target.stackful_polls());
    let resumable = semantic.resumable;
    let resumable_methods: BTreeSet<_> = module
        .vtables
        .iter()
        .flat_map(|table| &table.slots)
        .filter(|slot| resumable.contains(&slot.callee))
        .map(|slot| slot.method)
        .collect();
    let callables = module
        .callables
        .iter()
        .map(|callable| {
            let params = callable::call_params_for_target(&target, &callable.signature)?;
            let generator = matches!(callable.instance, hew_sir::CallableInstance::Closure(id)
                if module.closure(id).is_some_and(|closure| closure.generator_yield().is_some()));
            let has_return_slot =
                PhysicalCallable::requires_return_slot(&callable.signature.return_ty, generator);
            if has_return_slot {
                target.row(&callable.signature.return_ty)?;
            }
            Ok(PhysicalCallable {
                failure_domain: callable.signature.failure_domain,
                id: callable.id,
                declaration: callable.declaration,
                instance: callable.instance.clone(),
                symbol: callable.symbol.clone(),
                params,
                return_ty: callable.signature.return_ty.clone(),
                return_recipe: has_return_slot
                    .then(|| physical_value_recipe(module, &ids, &callable.signature.return_ty))
                    .transpose()?,
                is_resumable: resumable.contains(&callable.id),
                is_authored_close: module
                    .resources
                    .values()
                    .any(|release| release.close_callable() == Some(callable.id)),
                receiver_handback: callable.signature.hands_back_receiver(),
            })
        })
        .collect::<Result<Vec<_>, PhysicalError>>()?;

    let raw_managed: Vec<_> = inventory
        .types()
        .enumerate()
        .map(|(index, ty)| {
            let slot = hew_sir::managed_slot(module, ty).map_err(|error| {
                PhysicalError::new(format!("managed payload width for {ty:?}: {error:?}"))
            })?;
            let shape = hew_sir::managed_storage_shape(module, ty).map_err(|error| {
                PhysicalError::new(format!("managed storage shape for {ty:?}: {error:?}"))
            })?;
            let id = super::PhysicalManagedId(
                u32::try_from(index)
                    .map_err(|_| PhysicalError::new("too many physical managed types"))?,
            );
            let recipe = physical_value_recipe(module, &ids, ty)?;
            Ok((ty.clone(), id, slot.bytes, shape, recipe))
        })
        .collect::<Result<_, PhysicalError>>()?;
    let shapes_by_ty: BTreeMap<_, _> = raw_managed
        .iter()
        .map(|(ty, _, _, shape, _)| (ty.clone(), shape.clone()))
        .collect();
    let inert_by_ty =
        compute_transfer_inert_unbudgeted(&shapes_by_ty, |ty| module.resources.contains_key(ty));
    let managed_types: BTreeMap<_, _> = raw_managed
        .into_iter()
        .map(|(ty, id, slot_bytes, shape, recipe)| {
            let has_managed_children = shape.has_managed_children(&|child| shapes_by_ty.get(child));
            let transfer_inert_unbudgeted = inert_by_ty.get(&ty).copied().unwrap_or(false);
            (
                ty,
                super::PhysicalManagedType {
                    id,
                    slot_bytes,
                    shape,
                    has_managed_children,
                    transfer_inert_unbudgeted,
                    recipe,
                },
            )
        })
        .collect();

    let mut debug = PhysicalDebug {
        files: BTreeMap::new(),
        fault_sites: Vec::new(),
        scopes: module.debug.scopes.clone(),
        functions: BTreeMap::new(),
        names: super::debug_names::display_names(module),
        records: module
            .aggregate_shapes
            .iter()
            .map(|shape| {
                (
                    shape.aggregate_ty.clone(),
                    shape.fields.iter().map(debug_field).collect(),
                )
            })
            .collect(),
        enums: module
            .variant_shapes
            .iter()
            .map(|shape| {
                (
                    shape.enum_ty.clone(),
                    shape
                        .variants
                        .iter()
                        .map(|variant| PhysicalDebugVariant {
                            name: variant.name.clone(),
                            kind: variant.kind,
                            fields: variant.fields.iter().map(debug_variant_field).collect(),
                        })
                        .collect(),
                )
            })
            .collect(),
    };
    // Rendering recipes are interned as the render sites are lowered, so the
    // table holds exactly the types this module renders.
    let structural = std::cell::RefCell::new(structural::StructuralGlue::default());
    let mut owner_sites = BTreeMap::new();
    let mut nonwaiting = BTreeMap::new();
    let functions = module
        .functions
        .iter()
        .map(|function| {
            let certificate = checked
                .function(function.callable)
                .ok_or_else(|| PhysicalError::new("physical function lacks its SIR certificate"))?;
            let (lowered, attribution, owners) = lower_function(
                module,
                &target,
                function,
                &ids,
                &managed_types,
                &structural,
                certificate,
                &resumable_methods,
                resumable.contains(&function.callable),
                semantic.polled_entries.contains(&function.callable),
                &mut nonwaiting,
            )?;
            if let Some(attribution) = attribution {
                debug.functions.insert(function.callable, attribution);
            }
            owner_sites.insert(function.callable, owners);
            Ok(lowered)
        })
        .collect::<Result<Vec<_>, PhysicalError>>()?;
    // The file table holds exactly the files attributed bodies index; the
    // site table, each attributed body's terminator sites and each handler's reply.
    let handlers: BTreeSet<_> = module
        .actors
        .iter()
        .flat_map(|actor| actor.handlers.iter().map(|handler| handler.callable))
        .collect();
    let mut fault_sites = BTreeSet::new();
    for function in &functions {
        let Some(attribution) = debug.functions.get(&function.callable) else {
            continue;
        };
        for block in &function.blocks {
            if let Some(site) = attribution.terminator_fault_site(block) {
                fault_sites.insert(site);
            }
        }
        if let Some(offset) = attribution
            .returned
            .filter(|_| handlers.contains(&function.callable))
        {
            fault_sites.insert(hew_sir::SemSourceSite {
                file: attribution.file,
                offset,
            });
        }
    }
    debug.fault_sites = fault_sites.into_iter().collect();
    let attributed_files: BTreeSet<u32> = debug
        .functions
        .values()
        .map(|attribution| attribution.file)
        .collect();
    debug.files = sources
        .into_iter()
        .filter(|(file, _)| attributed_files.contains(file))
        .collect();
    let mut structural_glue = structural.into_inner().finish()?;
    for index in 0..structural_glue.len() {
        let callees = structural::display_callees(&structural_glue, structural_glue[index].id)?;
        structural_glue[index].is_resumable =
            callees.iter().any(|callee| resumable.contains(callee));
    }
    for id in structural::recursive_recipes(&structural_glue) {
        structural_glue[id.0 as usize].is_recursive = true;
    }

    let vtables = module
        .vtables
        .iter()
        .map(|vtable| {
            let slots = vtable
                .slots
                .iter()
                .map(|slot| {
                    let params = callable::call_params_for_target(&target, &slot.signature)?;
                    let signature = PhysicalCallSignature {
                        failure_domain: slot.signature.failure_domain,
                        params,
                        return_ty: slot.signature.return_ty.clone(),
                    };
                    signature.return_layout(&target)?;
                    Ok(PhysicalVtableSlot {
                        receiver: slot.receiver,
                        slot: slot.slot,
                        is_resumable: resumable_methods.contains(&slot.method),
                        method: slot.method,
                        callee: slot.callee,
                        signature,
                    })
                })
                .collect::<Result<Vec<_>, PhysicalError>>()?;
            target.row(&vtable.concrete_ty)?;
            Ok(PhysicalVtable {
                id: PhysicalVtableId(vtable.id.0),
                shared: vtable.shared,
                dyn_ty: vtable.dyn_ty.clone(),
                concrete_ty: vtable.concrete_ty.clone(),
                concrete: physical_value_recipe(module, &ids, &vtable.concrete_ty)?,
                slots,
            })
        })
        .collect::<Result<Vec<_>, PhysicalError>>()?;

    let offloads = module
        .offloads
        .iter()
        .map(|signature| {
            let slot = |ty: &ResolvedTy| -> Result<PhysicalOffloadSlot, PhysicalError> {
                target.row(ty)?;
                Ok(PhysicalOffloadSlot {
                    carrier: extern_param_carrier(ty),
                    recipe: physical_value_recipe(module, &ids, ty)?,
                })
            };
            Ok(PhysicalOffload {
                kind: signature
                    .offload
                    .clone()
                    .ok_or_else(|| PhysicalError::new("missing offload contract"))?,
                observes_deadline: signature.observes_deadline(&module.defs),
                failure_domain: signature.failure_domain,
                symbol: signature.symbol.clone(),
                params: signature
                    .params
                    .iter()
                    .map(|parameter| slot(&parameter.ty))
                    .collect::<Result<Vec<_>, PhysicalError>>()?,
                result: (signature.result != ResolvedTy::Unit)
                    .then(|| slot(&signature.result))
                    .transpose()?,
                result_abi: target.extern_result_abi(&signature.result)?,
            })
        })
        .collect::<Result<Vec<_>, PhysicalError>>()?;

    let mut physical = PhysicalModule {
        nonwaiting,
        c_abi: module.c_abi.clone(),
        coverage: module.coverage.clone(),
        releases: ReleaseEffects::default(),
        actor_recipes: actor_value_recipes(module, &ids)?,
        managed_types,
        actors: module.actors.clone(),
        supervisors: module.supervisors.clone(),
        resources,
        value_capabilities: capability::build(module, &ids)?,
        callable_specializations: module.callable_specializations.clone(),
        closures: module
            .closures
            .iter()
            .map(|closure| PhysicalClosure {
                generator_yield: closure.generator_yield().cloned(),
                id: closure.id,
                entries: closure.entries.clone(),
                ty: closure.ty.clone(),
            })
            .collect(),
        vtables,
        offloads,
        environment_glue,
        target,
        aggregate_glue,
        variant_glue,
        vector_glue,
        map_glue,
        set_glue,
        shared_glue,
        structural_glue,
        type_facts: module.type_facts.clone(),
        callables,
        functions,
        entry_callable: module.entry_callable,
        entry_exit_plan: module.entry_exit_plan.clone(),
        test_entries: module.test_entries.clone(),
        string_literals: module.string_literals.clone(),
        bytes_literals: module.bytes_literals.clone(),
        regex_patterns: module.regex_patterns.clone(),
        defs: std::sync::Arc::clone(&module.defs),
        debug,
    };
    let callback_resumption = physical
        .value_capabilities
        .keys()
        .map(|key| {
            Ok((
                key.clone(),
                capability::callees(&physical, &key.0, key.1)?
                    .iter()
                    .any(|callee| resumable.contains(callee)),
            ))
        })
        .collect::<Result<Vec<_>, PhysicalError>>()?;
    for (key, is_resumable) in callback_resumption {
        physical
            .value_capabilities
            .get_mut(&key)
            .ok_or_else(|| PhysicalError::new("selected callback disappeared during lowering"))?
            .is_resumable = is_resumable;
    }
    physical.releases = ReleaseEffects::project(&physical, &module.release_effects)?;
    let frame_roots = physical
        .functions
        .iter()
        .map(|function| project_frame_roots(&physical, function, &owner_sites[&function.callable]))
        .collect::<Result<Vec<_>, _>>()?;
    for (function, roots) in physical.functions.iter_mut().zip(frame_roots) {
        function.frame_roots = roots;
    }
    check_physical_module(physical)
}

type SuspensionOwners = BTreeMap<(BlockId, usize), Vec<StorageId>>;

fn project_frame_roots(
    module: &PhysicalModule,
    function: &PhysicalFunction,
    owners: &SuspensionOwners,
) -> Result<super::PhysicalFrameRootPlan, PhysicalError> {
    let mut roots = super::PhysicalFrameRootPlan::default();
    for slot in &function.storage {
        if matches!(slot.origin, StorageOrigin::Session { .. }) {
            roots.slots.insert(slot.id);
            if let Some(projection) = function.place_storage.get(&slot.id) {
                roots
                    .slots
                    .extend(projection.leaves.iter().map(|leaf| leaf.storage));
            }
        }
    }
    for block in &function.blocks {
        let mut retain = |index| -> Result<(), PhysicalError> {
            let live = owners.get(&(block.id, index)).ok_or_else(|| {
                PhysicalError::new(format!(
                    "physical suspension in bb{} lacks its SIR owner facts",
                    block.id.0
                ))
            })?;
            roots.slots.extend(live);
            Ok(())
        };
        let suspends = |op| suspend::operation_suspends(module, function, op);
        for (index, operation) in block.ops.iter().enumerate() {
            if suspends(operation) {
                retain(index)?;
            }
        }
        let materialization_suspends = matches!(&block.terminator,
            PhysicalTerminator::Materialize { operations, .. } if operations.iter().any(suspends));
        if materialization_suspends
            || suspend::terminator_suspends(module, function, &block.terminator)?
        {
            retain(block.ops.len())?;
        }
    }
    Ok(roots)
}

/// One index for resolving type-directed actions to their concrete recipes.
pub(crate) struct PhysicalGlueIds {
    clone_impls: BTreeMap<ResolvedTy, hew_sir::CallableId>,
    pub(crate) resources: BTreeMap<ResolvedTy, PhysicalResourceId>,
    pub(crate) aggregates: BTreeMap<ResolvedTy, PhysicalAggregateId>,
    pub(crate) variants: BTreeMap<ResolvedTy, PhysicalVariantId>,
    pub(crate) vectors: BTreeMap<ResolvedTy, PhysicalVectorId>,
    pub(crate) maps: BTreeMap<ResolvedTy, PhysicalMapId>,
    pub(crate) sets: BTreeMap<ResolvedTy, PhysicalSetId>,
    pub(crate) shared: BTreeMap<ResolvedTy, PhysicalSharedId>,
}

pub(crate) struct PhysicalGlue {
    pub(crate) resources: Vec<PhysicalResourceDescriptor>,
    pub(crate) environment_glue: Vec<PhysicalEnvironmentGlue>,
    pub(crate) aggregate_glue: Vec<PhysicalAggregateGlue>,
    pub(crate) variant_glue: Vec<PhysicalVariantGlue>,
    pub(crate) vector_glue: Vec<PhysicalVectorGlue>,
    pub(crate) map_glue: Vec<PhysicalMapGlue>,
    pub(crate) set_glue: Vec<PhysicalSetGlue>,
    pub(crate) shared_glue: Vec<PhysicalSharedGlue>,
    pub(crate) ids: PhysicalGlueIds,
}

#[allow(
    clippy::too_many_lines,
    reason = "value recipes are resolved together so recursive actions share one identity index"
)]
pub(crate) fn build_glue(
    module: &SemModule,
    inventory: &PhysicalTypeInventory,
) -> Result<PhysicalGlue, PhysicalError> {
    let aggregates = inventory
        .aggregates()
        .map(|aggregate| {
            OwnKind::of_ty(&aggregate.ty, &module.type_facts)
                .map(|own| (aggregate, own))
                .map_err(PhysicalError::new)
        })
        .collect::<Result<Vec<_>, _>>()?;
    let variants = inventory
        .variants()
        .map(|variant| {
            OwnKind::of_ty(&variant.ty, &module.type_facts)
                .map(|own| (variant, own))
                .map_err(PhysicalError::new)
        })
        .collect::<Result<Vec<_>, _>>()?;
    let aggregate_ids = aggregates
        .iter()
        .enumerate()
        .map(|(index, (aggregate, _))| {
            let index = u32::try_from(index)
                .map_err(|_| PhysicalError::limit("physical aggregate count exceeds u32"))?;
            Ok((aggregate.ty.clone(), PhysicalAggregateId(index)))
        })
        .collect::<Result<BTreeMap<_, _>, PhysicalError>>()?;
    let variant_ids = variants
        .iter()
        .enumerate()
        .map(|(index, (variant, _))| {
            let index = u32::try_from(index)
                .map_err(|_| PhysicalError::limit("physical variant count exceeds u32"))?;
            Ok((variant.ty.clone(), PhysicalVariantId(index)))
        })
        .collect::<Result<BTreeMap<_, _>, PhysicalError>>()?;
    let vector_ids = inventory
        .vectors()
        .enumerate()
        .map(|(index, vector)| {
            let index = u32::try_from(index)
                .map_err(|_| PhysicalError::limit("physical vector count exceeds u32"))?;
            Ok((vector.ty.clone(), PhysicalVectorId(index)))
        })
        .collect::<Result<BTreeMap<_, _>, PhysicalError>>()?;
    let map_ids = inventory
        .maps()
        .enumerate()
        .map(|(index, map)| {
            let index = u32::try_from(index)
                .map_err(|_| PhysicalError::limit("physical map count exceeds u32"))?;
            Ok((map.ty.clone(), PhysicalMapId(index)))
        })
        .collect::<Result<BTreeMap<_, _>, PhysicalError>>()?;
    let set_ids = inventory
        .sets()
        .enumerate()
        .map(|(index, set)| {
            let index = u32::try_from(index)
                .map_err(|_| PhysicalError::limit("physical set count exceeds u32"))?;
            Ok((set.ty.clone(), PhysicalSetId(index)))
        })
        .collect::<Result<BTreeMap<_, _>, PhysicalError>>()?;
    let shared_ids = inventory
        .shared()
        .enumerate()
        .map(|(index, shared)| {
            let index = u32::try_from(index)
                .map_err(|_| PhysicalError::limit("physical shared handle count exceeds u32"))?;
            Ok((shared.ty.clone(), PhysicalSharedId(index)))
        })
        .collect::<Result<BTreeMap<_, _>, PhysicalError>>()?;
    let resources = inventory
        .resources()
        .enumerate()
        .map(|(index, resource)| {
            let index = u32::try_from(index)
                .map_err(|_| PhysicalError::limit("physical resource count exceeds u32"))?;
            Ok((resource.ty.clone(), PhysicalResourceId(index)))
        })
        .collect::<Result<BTreeMap<_, _>, PhysicalError>>()?;
    let ids = PhysicalGlueIds {
        clone_impls: module.clone_impls.clone(),
        resources,
        aggregates: aggregate_ids,
        variants: variant_ids,
        vectors: vector_ids,
        maps: map_ids,
        sets: set_ids,
        shared: shared_ids,
    };
    let value_recipe = |ty: &ResolvedTy| physical_value_recipe(module, &ids, ty);
    let aggregate_glue = aggregates
        .into_iter()
        .map(|(aggregate, own)| {
            let id = ids.aggregates[&aggregate.ty];
            let shape = aggregate_shape_ref(module, &aggregate.ty)?;
            let recipes = hew_sir::aggregate_field_recipes(
                shape,
                &aggregate.ty,
                &module.aggregate_shapes,
                &module.type_facts,
            )
            .map_err(PhysicalError::new)?;
            let fields = recipes
                .iter()
                .map(|recipe| value_recipe(&recipe.ty))
                .collect::<Result<Vec<_>, PhysicalError>>()?;
            Ok(PhysicalAggregateGlue {
                id,
                ty: aggregate.ty.clone(),
                own,
                fields,
            })
        })
        .collect::<Result<Vec<_>, PhysicalError>>()?;
    let variant_glue = variants
        .into_iter()
        .map(|(descriptor, own)| {
            let shape = module
                .variant_shape_for_type(&descriptor.ty)
                .ok_or_else(|| {
                    PhysicalError::new(format!(
                        "variant `{}` has no exact SIR descriptor",
                        descriptor.ty.user_facing()
                    ))
                })?;
            let variants = shape
                .variants
                .iter()
                .enumerate()
                .map(|(index, _)| {
                    let index = u32::try_from(index)
                        .map_err(|_| PhysicalError::limit("variant index exceeds u32"))?;
                    let recipes = hew_sir::variant_field_recipes(
                        shape.id,
                        index,
                        &descriptor.ty,
                        &module.variant_shapes,
                        &module.type_facts,
                    )
                    .map_err(PhysicalError::new)?;
                    let fields = recipes
                        .iter()
                        .map(|recipe| value_recipe(&recipe.ty))
                        .collect::<Result<Vec<_>, PhysicalError>>()?;
                    Ok(PhysicalVariantCase { fields })
                })
                .collect::<Result<Vec<_>, PhysicalError>>()?;
            Ok(PhysicalVariantGlue {
                id: ids.variants[&descriptor.ty],
                ty: descriptor.ty.clone(),
                own,
                is_indirect: descriptor.is_indirect,
                variants,
                runtime_tags: shape.runtime_tags.clone(),
            })
        })
        .collect::<Result<Vec<_>, PhysicalError>>()?;
    let vector_glue = inventory
        .vectors()
        .map(|descriptor| {
            let element = value_recipe(&descriptor.element)?;
            if element.own == OwnKind::Owned && element.destroy.is_none() {
                return Err(PhysicalError::new(format!(
                    "vector element `{}` lacks a complete value recipe",
                    descriptor.element.user_facing()
                )));
            }
            Ok(PhysicalVectorGlue {
                id: ids.vectors[&descriptor.ty],
                ty: descriptor.ty.clone(),
                element,
            })
        })
        .collect::<Result<Vec<_>, PhysicalError>>()?;
    let map_glue = inventory
        .maps()
        .map(|descriptor| {
            Ok(PhysicalMapGlue {
                id: ids.maps[&descriptor.ty],
                ty: descriptor.ty.clone(),
                key: value_recipe(&descriptor.key)?,
                value: value_recipe(&descriptor.value)?,
            })
        })
        .collect::<Result<Vec<_>, PhysicalError>>()?;
    let set_glue = inventory
        .sets()
        .map(|descriptor| {
            Ok(PhysicalSetGlue {
                id: ids.sets[&descriptor.ty],
                ty: descriptor.ty.clone(),
                element: value_recipe(&descriptor.element)?,
            })
        })
        .collect::<Result<Vec<_>, PhysicalError>>()?;
    let shared_glue = inventory
        .shared()
        .map(|descriptor| {
            let payload = value_recipe(&descriptor.payload)?;
            if payload.own == OwnKind::Owned && payload.destroy.is_none() {
                return Err(PhysicalError::new(format!(
                    "shared payload `{}` lacks a complete value recipe",
                    descriptor.payload.user_facing()
                )));
            }
            Ok(PhysicalSharedGlue {
                id: ids.shared[&descriptor.ty],
                ty: descriptor.ty.clone(),
                payload,
            })
        })
        .collect::<Result<Vec<_>, PhysicalError>>()?;
    let environment_glue = inventory
        .types()
        .filter_map(|ty| {
            let captures = match ty.callable_body() {
                ResolvedTy::Closure { captures, .. } => captures.as_slice(),
                ResolvedTy::Function { .. } => &[],
                _ => return None,
            };
            Some((|| {
                let facts = module.type_facts.get(ty).ok_or_else(|| {
                    PhysicalError::new("callable environment lacks concrete type facts")
                })?;
                if !matches!(
                    facts.clone,
                    CloneKind::None | CloneKind::DeepCopy | CloneKind::FieldWise
                ) {
                    return Err(PhysicalError::new(
                        "callable environment requires independent-copy type facts",
                    ));
                }
                Ok(PhysicalEnvironmentGlue {
                    ty: ty.clone(),
                    fields: captures
                        .iter()
                        .map(value_recipe)
                        .collect::<Result<Vec<_>, PhysicalError>>()?,
                    cloneable: facts.clone != CloneKind::None,
                })
            })())
        })
        .collect::<Result<Vec<_>, PhysicalError>>()?;
    Ok(PhysicalGlue {
        resources: inventory.resources().cloned().collect(),
        environment_glue,
        aggregate_glue,
        variant_glue,
        vector_glue,
        map_glue,
        set_glue,
        shared_glue,
        ids,
    })
}

pub(crate) fn aggregate_shape_ref(
    module: &SemModule,
    ty: &ResolvedTy,
) -> Result<AggregateShapeRef, PhysicalError> {
    match ty {
        ResolvedTy::Tuple(_) => Ok(AggregateShapeRef::Tuple),
        _ => module
            .aggregate_shape_for_type(ty)
            .map(|shape| AggregateShapeRef::Record(shape.id))
            .ok_or_else(|| {
                PhysicalError::new(format!(
                    "aggregate `{}` has no exact SIR shape descriptor",
                    ty.user_facing()
                ))
            }),
    }
}

pub(crate) fn clone_action_for_type(
    ty: &ResolvedTy,
    clone: CloneKind,
    ids: &PhysicalGlueIds,
) -> Result<Option<CloneAction>, PhysicalError> {
    let action = match clone {
        CloneKind::None => return Ok(None),
        CloneKind::DeepCopy if ids.clone_impls.contains_key(ty) => {
            CloneAction::User(ids.clone_impls[ty])
        }
        CloneKind::Bits => CloneAction::Bitwise,
        CloneKind::Retain if ty == &ResolvedTy::String => CloneAction::StringRetain,
        CloneKind::Retain if ty == &ResolvedTy::Bytes => CloneAction::BytesRetain,
        CloneKind::Retain
            if matches!(
                ty,
                ResolvedTy::Named {
                    head: hew_types::TypeHead::Actor(_),
                    ..
                }
            ) || ty.is_builtin(BuiltinType::ActorFn) =>
        {
            CloneAction::ActorRetain
        }
        CloneKind::Retain if ty.is_builtin(BuiltinType::Children) => CloneAction::ChildrenRetain,
        CloneKind::Retain if ty.is_shared_trait_object() => CloneAction::TraitObjectRetain,
        CloneKind::Retain if ty.is_builtin(BuiltinType::Rc) => CloneAction::RcRetain,
        CloneKind::Retain if ty.is_builtin(BuiltinType::Weak) => CloneAction::WeakRetain,
        CloneKind::DeepCopy if is_encoding_value(ty) => CloneAction::Encoding,
        CloneKind::DeepCopy | CloneKind::FieldWise
            if matches!(
                ty.callable_body(),
                ResolvedTy::Function { .. } | ResolvedTy::Closure { .. }
            ) =>
        {
            CloneAction::Callable
        }
        CloneKind::DeepCopy | CloneKind::FieldWise
            if matches!(ty, ResolvedTy::Array(_, _)) && ids.vectors.contains_key(ty) =>
        {
            CloneAction::Array(ids.vectors[ty])
        }
        CloneKind::Retain if ids.vectors.contains_key(ty) => CloneAction::Vector(ids.vectors[ty]),
        CloneKind::Retain if ids.maps.contains_key(ty) => CloneAction::Map(ids.maps[ty]),
        CloneKind::Retain if ids.sets.contains_key(ty) => CloneAction::Set(ids.sets[ty]),
        CloneKind::FieldWise if ids.aggregates.contains_key(ty) => {
            CloneAction::Aggregate(ids.aggregates[ty])
        }
        CloneKind::FieldWise if ids.variants.contains_key(ty) => {
            CloneAction::Variant(ids.variants[ty])
        }
        CloneKind::FieldWise => {
            return Err(PhysicalError::new(format!(
                "field-wise value `{}` has no demanded physical descriptor",
                ty.user_facing()
            )));
        }
        unsupported => {
            return Err(PhysicalError::new(format!(
                "physical clone action for `{}` and {unsupported:?} is not implemented",
                ty.user_facing()
            )));
        }
    };
    Ok(Some(action))
}

pub(crate) fn destroy_action_for_type(
    ty: &ResolvedTy,
    ids: &PhysicalGlueIds,
) -> Option<DestroyAction> {
    match ty {
        _ if ids.resources.contains_key(ty) => Some(DestroyAction::Resource(ids.resources[ty])),
        ResolvedTy::Named {
            head: hew_types::TypeHead::Nominal(_),
            is_opaque: true,
            ..
        } => Some(DestroyAction::EndHandle),
        _ if is_encoding_value(ty) => Some(DestroyAction::Encoding),
        ResolvedTy::GenericCallable { .. }
        | ResolvedTy::Function { .. }
        | ResolvedTy::Closure { .. } => Some(DestroyAction::Callable),
        _ if ty.is_shared_trait_object() => Some(DestroyAction::SharedTraitObject),
        ResolvedTy::TraitObject { .. } => Some(DestroyAction::TraitObject),
        ResolvedTy::String => Some(DestroyAction::StringRelease),
        ResolvedTy::Bytes => Some(DestroyAction::BytesRelease),
        ResolvedTy::Named {
            head: hew_types::TypeHead::Actor(_),
            ..
        } => Some(DestroyAction::ActorRelease),
        _ if ty.is_builtin(BuiltinType::ActorFn) => Some(DestroyAction::ActorRelease),
        _ if ty.is_builtin(BuiltinType::StartKeys) => Some(DestroyAction::StartKeysRelease),
        _ if ty.is_builtin(BuiltinType::Children) => Some(DestroyAction::ChildrenRelease),
        _ if ty.is_builtin(BuiltinType::Rc) => {
            ids.shared.get(ty).copied().map(DestroyAction::RcRelease)
        }
        _ if ty.is_builtin(BuiltinType::Weak) => Some(DestroyAction::WeakRelease),
        ResolvedTy::Array(_, _) if ids.vectors.contains_key(ty) => {
            Some(DestroyAction::Array(ids.vectors[ty]))
        }
        _ if ids.vectors.contains_key(ty) => Some(DestroyAction::Vector(ids.vectors[ty])),
        _ if ids.maps.contains_key(ty) => Some(DestroyAction::Map(ids.maps[ty])),
        _ if ids.sets.contains_key(ty) => Some(DestroyAction::Set(ids.sets[ty])),
        _ if ids.aggregates.contains_key(ty) => Some(DestroyAction::Aggregate(ids.aggregates[ty])),
        _ => ids.variants.get(ty).copied().map(DestroyAction::Variant),
    }
}

/// Whether a type is the owning `std.encoding.value` carrier.
#[must_use]
pub fn is_encoding_value(ty: &ResolvedTy) -> bool {
    ty.is_builtin(BuiltinType::DataValue)
}

/// Collect the concrete semantic types that the physical module must realize.
///
/// Generic templates and unrelated checker fact rows are deliberately absent:
/// the inventory follows only callable headers and storage-producing types in
/// the verified concrete SIR module.
#[must_use]
pub fn physical_type_inventory(module: &SemModule) -> PhysicalTypeInventory {
    let mut inventory = PhysicalTypeInventory::default();
    let mut collect = |ty: &ResolvedTy| collect_inventory_type(module, &mut inventory, ty);
    for actor in &module.actors {
        collect(&actor.handle_ty);
        collect(&actor.state_ty);
    }
    for callable in &module.callables {
        for param in &callable.signature.params {
            collect(&param.ty);
        }
        collect(&callable.signature.return_ty);
    }
    for function in &module.functions {
        collect(&function.return_ty);
        for param in &function.params {
            collect(&param.ty);
        }
        for place in &function.places {
            collect(&place.ty);
        }
        for block in &function.blocks {
            for arg in &block.args {
                collect(&arg.ty);
            }
            for operation in block.operations() {
                for result in &operation.results {
                    collect(&result.ty);
                }
            }
            if let Some(result) = terminator_result(&block.terminator) {
                collect(&result.ty);
            }
            if let SemTerminator::WireCodec { plan, .. } = &block.terminator {
                plan.visit_types(&mut collect);
            }
        }
    }
    for vtable in &module.vtables {
        collect(&vtable.dyn_ty);
        collect(&vtable.concrete_ty);
    }
    inventory
}

fn collect_resource_type(
    module: &SemModule,
    inventory: &mut PhysicalTypeInventory,
    ty: &ResolvedTy,
) -> bool {
    let Some(release) = module.resources.get(ty) else {
        return false;
    };
    inventory.resources.insert(
        ty.clone(),
        PhysicalResourceDescriptor {
            ty: ty.clone(),
            release: release.clone(),
        },
    );
    true
}

#[allow(
    clippy::too_many_lines,
    reason = "one recursive inventory walk keeps concrete type descriptors at the same boundary"
)]
fn collect_inventory_type(
    module: &SemModule,
    inventory: &mut PhysicalTypeInventory,
    ty: &ResolvedTy,
) {
    use hew_sir::ManagedStorageShape as Shape;

    if inventory.types.contains(ty) {
        return;
    }
    inventory.types.insert(ty.clone());
    if collect_resource_type(module, inventory, ty)
        && !matches!(
            module.resources.get(ty),
            Some(hew_sir::ResourceRelease::RecordClose { .. })
        )
    {
        // A handle needs no aggregate glue, but its provider can retain a
        // payload even when no instruction reads it. Follow the same shape
        // that managed lowering uses for that payload.
        match hew_sir::managed_storage_shape(module, ty) {
            Ok(Shape::Provider { children, .. }) => {
                for child in children {
                    collect_inventory_type(module, inventory, &child);
                }
            }
            Ok(Shape::Generator {
                yielded, returned, ..
            }) => {
                collect_inventory_type(module, inventory, &yielded);
                collect_inventory_type(module, inventory, &returned);
            }
            Ok(Shape::ActorCall {
                completion, reply, ..
            }) => {
                collect_inventory_type(module, inventory, &completion);
                collect_inventory_type(module, inventory, &reply);
            }
            // Plain handles have no children. Managed lowering reports
            // invalid shapes against the inventoried handle itself.
            _ => {}
        }
        return;
    }
    // A record's close body drops its members directly, so it still needs
    // the same aggregate glue as a record without a release.
    if let ResolvedTy::Slice(element) = ty {
        collect_inventory_type(module, inventory, element);
        return;
    }
    if let ResolvedTy::Closure { captures, .. } = ty.callable_body() {
        for capture in captures {
            collect_inventory_type(module, inventory, capture);
        }
        return;
    }
    if let Some(element) = sequence_element_type(ty) {
        inventory.vectors.insert(
            ty.clone(),
            PhysicalVectorDescriptor {
                ty: ty.clone(),
                element: element.clone(),
            },
        );
        collect_inventory_type(module, inventory, element);
        return;
    }
    if let Some(payload) = shared_handle_payload(ty) {
        inventory.shared.insert(
            ty.clone(),
            PhysicalSharedDescriptor {
                ty: ty.clone(),
                payload: payload.clone(),
            },
        );
        collect_inventory_type(module, inventory, payload);
        return;
    }
    match collection_type_arguments(ty) {
        Some((BuiltinType::HashMap, args)) => {
            inventory.maps.insert(
                ty.clone(),
                PhysicalMapDescriptor {
                    ty: ty.clone(),
                    key: args[0].clone(),
                    value: args[1].clone(),
                },
            );
            for argument in args {
                collect_inventory_type(module, inventory, argument);
            }
            return;
        }
        Some((BuiltinType::HashSet, args)) => {
            inventory.sets.insert(
                ty.clone(),
                PhysicalSetDescriptor {
                    ty: ty.clone(),
                    element: args[0].clone(),
                },
            );
            collect_inventory_type(module, inventory, &args[0]);
            return;
        }
        _ => {}
    }
    if let Some(shape) = module.variant_shape_for_type(ty) {
        let variants = shape
            .variants
            .iter()
            .map(|variant| {
                variant
                    .fields
                    .iter()
                    .map(|field| field.ty.clone())
                    .collect::<Vec<_>>()
            })
            .collect::<Vec<_>>();
        inventory.variants.insert(
            ty.clone(),
            PhysicalVariantDescriptor {
                ty: ty.clone(),
                is_indirect: shape.is_indirect,
                variants: variants.clone(),
            },
        );
        for fields in variants {
            for field in fields {
                collect_inventory_type(module, inventory, &field);
            }
        }
        return;
    }
    let fields = match ty {
        ResolvedTy::Tuple(fields) => Some(fields.clone()),
        _ => module
            .aggregate_shape_for_type(ty)
            .map(|shape| shape.fields.iter().map(|field| field.ty.clone()).collect()),
    };
    let Some(fields) = fields else {
        return;
    };
    inventory.aggregates.insert(
        ty.clone(),
        PhysicalAggregateDescriptor {
            ty: ty.clone(),
            fields: fields.clone(),
        },
    );
    for field in fields {
        collect_inventory_type(module, inventory, &field);
    }
}

/// The one rule that decides whether a parameter rides its own value or a
/// pointer to it. Direct calls, indirect invocations and vtable slots all
/// derive their ABI from this, so a dispatch and its implementation cannot
/// disagree about a carrier.
pub(crate) fn param_carrier(
    passing: hew_sir::SemParamPassing,
    layout: &PhysicalLayout,
) -> ParamCarrier {
    if passing == hew_sir::SemParamPassing::BorrowMut
        || matches!(layout.repr, PhysicalRepr::Struct(_))
    {
        ParamCarrier::Indirect
    } else {
        ParamCarrier::Direct
    }
}

/// C declarations use pointer adapters only for the managed bytes triple.
pub(crate) fn extern_param_carrier(ty: &ResolvedTy) -> ParamCarrier {
    if *ty == ResolvedTy::Bytes {
        ParamCarrier::Indirect
    } else {
        ParamCarrier::Direct
    }
}

/// Runtime adapters take their published aggregate handles by pointer.
pub(crate) fn runtime_param_carrier(ty: &ResolvedTy) -> ParamCarrier {
    if *ty == ResolvedTy::Bytes
        || ty.is_builtin(BuiltinType::NodeId)
        || ty.is_builtin(BuiltinType::Location)
    {
        ParamCarrier::Indirect
    } else {
        ParamCarrier::Direct
    }
}

pub(crate) struct FunctionLowerer<'a> {
    pub(crate) module: &'a SemModule,
    pub(crate) resumable_methods: &'a BTreeSet<hew_types::DefId>,
    pub(crate) is_resumable: bool,
    /// An ordinary function whose entry polls, because it may recurse
    /// without bound and polls park the turn's stack.
    pub(crate) polls_entry: bool,
    pub(crate) target: &'a PhysicalTarget,
    pub(crate) function: &'a SemFunction,
    pub(crate) glue_ids: &'a PhysicalGlueIds,
    /// Rendering recipes interned across the whole module, so two functions
    /// rendering the same type share one thunk.
    pub(crate) structural: &'a std::cell::RefCell<structural::StructuralGlue>,
    pub(crate) values: BTreeMap<ValueId, StorageId>,
    pub(crate) places: BTreeMap<hew_sir::PlaceId, StorageId>,
    pub(crate) storage: Vec<PhysicalStorage>,
    pub(crate) projections: &'a hew_sir::PlacePlan,
    pub(crate) managed_types: &'a BTreeMap<ResolvedTy, super::PhysicalManagedType>,
    pub(crate) lifetimes: &'a hew_sir::PlaceLifetimes,
}

#[allow(
    clippy::too_many_lines,
    clippy::too_many_arguments,
    reason = "one lowering pass allocates every verified SIR value, place, and variant-arm payload before lowering CFG bodies"
)]
fn lower_function(
    module: &SemModule,
    target: &PhysicalTarget,
    function: &SemFunction,
    glue_ids: &PhysicalGlueIds,
    managed_types: &BTreeMap<ResolvedTy, super::PhysicalManagedType>,
    structural: &std::cell::RefCell<structural::StructuralGlue>,
    certificate: &hew_sir::CheckedFunction,
    resumable_methods: &BTreeSet<hew_types::DefId>,
    is_resumable: bool,
    polls_entry: bool,
    nonwaiting: &mut super::NonwaitingApplications,
) -> Result<
    (
        PhysicalFunction,
        Option<PhysicalDebugFunction>,
        SuspensionOwners,
    ),
    PhysicalError,
> {
    // An entry that a loop re-enters is that loop's poll as well.
    let polls_entry = polls_entry || !certificate.cfg().predecessors_of(function.entry).is_empty();
    let mut lowerer = FunctionLowerer {
        module,
        resumable_methods,
        is_resumable,
        polls_entry,
        target,
        function,
        glue_ids,
        managed_types,
        structural,
        values: BTreeMap::new(),
        places: BTreeMap::new(),
        storage: Vec::new(),
        projections: certificate.place_plan(),
        lifetimes: certificate.place_lifetimes(),
    };
    let mut parameters = Vec::with_capacity(function.params.len());
    for parameter in &function.params {
        parameters.push(lowerer.insert_value(
            parameter.value,
            &parameter.ty,
            parameter.own,
            StorageOrigin::Parameter(parameter.value),
        )?);
    }
    for block in &function.blocks {
        for argument in &block.args {
            lowerer.insert_value(
                argument.value,
                &argument.ty,
                argument.own,
                StorageOrigin::BlockArgument(argument.value),
            )?;
        }
        for operation in &block.ops {
            for result in &operation.results {
                lowerer.insert_value(
                    result.id,
                    &result.ty,
                    result.own,
                    StorageOrigin::Value(result.id),
                )?;
            }
        }
        if let Some(result) = terminator_result(&block.terminator) {
            lowerer.insert_value(
                result.id,
                &result.ty,
                result.own,
                StorageOrigin::Value(result.id),
            )?;
        }
        if let SemTerminator::Call {
            handback: Some(handback),
            ..
        } = &block.terminator
        {
            lowerer.insert_value(
                handback.id,
                &handback.ty,
                handback.own,
                StorageOrigin::Value(handback.id),
            )?;
        }
        if let SemTerminator::SwitchVariant { arms, .. } = &block.terminator {
            for arm in arms {
                for field in &arm.fields {
                    lowerer.insert_value(
                        field.id,
                        &field.ty,
                        field.own,
                        StorageOrigin::Value(field.id),
                    )?;
                }
            }
        }
    }
    for place in &function.places {
        let id = lowerer.next_storage_id()?;
        let previous = lowerer.places.insert(place.id, id);
        if previous.is_some() {
            return Err(PhysicalError::new(format!(
                "function `{}` declares physical place {} more than once",
                function.name, place.id.0
            )));
        }
        target.row(&place.ty)?;
        lowerer.storage.push(PhysicalStorage {
            id,
            ty: place.ty.clone(),
            own: if let Some(projection) = lowerer.projections.projection(place.id) {
                projection.recipe.own
            } else {
                OwnKind::of_ty(&place.ty, &module.type_facts).map_err(PhysicalError::new)?
            },
            origin: match place.origin {
                hew_sir::PlaceOrigin::Session {
                    context,
                    slot,
                    ref contents,
                } => StorageOrigin::Session {
                    context: lowerer.value(context)?,
                    slot,
                    contents: contents.clone(),
                    recipe: Box::new(physical_value_recipe(module, glue_ids, &place.ty)?),
                },
                hew_sir::PlaceOrigin::ActorState {
                    state,
                    field,
                    initialized,
                    ..
                } => StorageOrigin::ActorState {
                    state: lowerer.value(state)?,
                    field,
                    initialized,
                },
                hew_sir::PlaceOrigin::Capture { environment, field } => StorageOrigin::Capture {
                    environment: lowerer.value(environment)?,
                    field,
                },
                hew_sir::PlaceOrigin::Aggregate { .. } => StorageOrigin::Aggregate(place.id),
                hew_sir::PlaceOrigin::Local => StorageOrigin::Local(place.id),
                hew_sir::PlaceOrigin::Runtime => {
                    return Err(PhysicalError::new(
                        "runtime place lacks a physical storage contract",
                    ));
                }
            },
            borrow_parent: None,
        });
    }

    for operation in function.blocks.iter().flat_map(|block| &block.ops) {
        if let Some(parent) = operation.kind.borrow_parent() {
            let dest = lowerer.one_result(operation)?;
            let source = match parent {
                hew_sir::PlaceBase::Place(place) => lowerer.place(place)?,
                hew_sir::PlaceBase::Value(value) => lowerer.value(value)?,
            };
            lowerer.storage[dest.0 as usize].borrow_parent = Some(source);
        }
    }

    // A runtime family whose contract result is a loan names argument zero as
    // the owner the result depends on. The dependency travels to the normal
    // successor's parameter, which is the loan the body reads.
    let mut blocks_by_id = rustc_hash::FxHashMap::with_capacity_and_hasher(
        function.blocks.len(),
        rustc_hash::FxBuildHasher,
    );
    for block in &function.blocks {
        blocks_by_id.entry(block.id).or_insert(block);
    }
    for block in &function.blocks {
        let hew_sir::SemTerminator::RtCall {
            family,
            args,
            result: hew_sir::CallResult::Value(value),
            normal,
            ..
        } = &block.terminator
        else {
            continue;
        };
        if !matches!(
            family.semantic_contract().map(|contract| contract.result),
            Some(hew_types::RuntimeResultEffect::Borrowed(_))
        ) {
            continue;
        }
        let owner = args
            .first()
            .ok_or_else(|| PhysicalError::new("borrowed runtime read has no receiver"))?;
        let source = lowerer.value(owner.operand.value)?;
        let dest = lowerer.value(value.id)?;
        // SIR decided whether this borrowed read is an actual loan: a result
        // with no ownership obligation was bit-copied out of the slot and
        // depends on no owner.
        if lowerer.storage[dest.0 as usize].own == OwnKind::Guaranteed {
            lowerer.storage[dest.0 as usize].borrow_parent = Some(source);
        }
        if let Some(target) = blocks_by_id.get(&normal.target) {
            for arg in &target.args {
                let parameter = lowerer.value(arg.value)?;
                if lowerer.storage[parameter.0 as usize].own == OwnKind::Guaranteed {
                    lowerer.storage[parameter.0 as usize].borrow_parent = Some(source);
                }
            }
        }
    }

    // A switch over a loaned scrutinee names it as the owner its payloads
    // depend on: the arm's parameters are loans of the same region.
    for block in &function.blocks {
        let hew_sir::SemTerminator::SwitchVariant {
            scrutinee, arms, ..
        } = &block.terminator
        else {
            continue;
        };
        let source = lowerer.value(scrutinee.value)?;
        if lowerer.storage[source.0 as usize].own != OwnKind::Guaranteed {
            continue;
        }
        for arm in arms {
            for field in &arm.fields {
                let dest = lowerer.value(field.id)?;
                if lowerer.storage[dest.0 as usize].own == OwnKind::Guaranteed {
                    lowerer.storage[dest.0 as usize].borrow_parent = Some(source);
                }
            }
            if let Some(target) = blocks_by_id.get(&arm.target.target) {
                for arg in &target.args {
                    let parameter = lowerer.value(arg.value)?;
                    if lowerer.storage[parameter.0 as usize].own == OwnKind::Guaranteed {
                        lowerer.storage[parameter.0 as usize].borrow_parent = Some(source);
                    }
                }
            }
        }
    }

    let cfg = certificate.cfg();
    // A body's sites index the file it was lowered from. A site in another
    // file has no line in this body's coordinate space.
    let file = module.debug.item_file(function.id);
    let debug_site = |provenance: &hew_sir::Provenance| {
        module
            .debug
            .scoped_site(provenance)
            .filter(|(site, _)| Some(site.file) == file)
            .map(|(site, scope)| PhysicalDebugSite {
                offset: site.offset,
                scope,
            })
    };
    let mut owner_sites = SuspensionOwners::new();
    let mut available = super::PhysicalDebugAvailability::new();
    let mut changes = BTreeMap::new();
    let storage_for = |base| match base {
        hew_sir::PlaceBase::Place(place) => lowerer.place(place),
        hew_sir::PlaceBase::Value(value) => lowerer.value(value),
    };
    let mut record_owners = |block, semantic_index, physical_index| -> Result<(), PhysicalError> {
        if let Some(owners) = lowerer.lifetimes.suspension_owners(block, semantic_index) {
            let mut slots = Vec::new();
            for &base in owners {
                let id = storage_for(base)?;
                let slot = &lowerer.storage[id.0 as usize];
                if slot.own == OwnKind::Owned
                    && !matches!(
                        slot.origin,
                        StorageOrigin::ActorState { .. } | StorageOrigin::Capture { .. }
                    )
                {
                    slots.push(id);
                }
            }
            owner_sites.insert((block, physical_index), slots);
        }
        Ok(())
    };
    let mut sites = BTreeMap::new();
    let blocks = function
        .blocks
        .iter()
        .filter(|block| cfg.reachable().contains(&block.id))
        .map(|block| {
            if !lowerer.lifetimes.is_reachable(block.id) {
                // Fault dispatch can prove one structurally present edge
                // impossible. Preserve its target identity without inventing
                // ownership certificates for code that cannot execute.
                return Ok(PhysicalBlock {
                    id: block.id,
                    arguments: block
                        .args
                        .iter()
                        .map(|arg| lowerer.value(arg.value))
                        .collect::<Result<_, _>>()?,
                    ops: vec![],
                    terminator: PhysicalTerminator::Unreachable,
                });
            }
            let arguments = block
                .args
                .iter()
                .map(|argument| lowerer.value(argument.value))
                .collect::<Result<Vec<_>, _>>()?;
            let mut ops = Vec::new();
            let debug = lowerer
                .lifetimes
                .debug_block(block.id)
                .expect("reachable checked SIR block has debug availability");
            let mut entry = debug
                .entry
                .iter()
                .copied()
                .map(storage_for)
                .collect::<Result<Vec<_>, _>>()?;
            entry.sort_unstable();
            entry.dedup();
            available.insert(block.id, entry);
            let (mut bound, mut ended) = (BTreeSet::new(), BTreeSet::new());
            for (index, (operation, change)) in block.ops.iter().zip(&debug.changes).enumerate() {
                // Fold changes from elided semantic operations into the next
                // emitted physical operation, cancelling opposing changes.
                for slot in change.added.iter().copied().map(storage_for) {
                    let slot = slot?;
                    if !ended.remove(&slot) {
                        bound.insert(slot);
                    }
                }
                for slot in change.removed.iter().copied().map(storage_for) {
                    let slot = slot?;
                    if !bound.remove(&slot) {
                        ended.insert(slot);
                    }
                }
                let first = ops.len();
                ops.extend(lowerer.lower_op(operation, (block.id, first))?);
                if ops.len() != first {
                    record_owners(block.id, index, first)?;
                    if let Some(site) = debug_site(&operation.provenance) {
                        for index in first..ops.len() {
                            sites.insert((block.id, index_key(index)), site);
                        }
                    }
                    if !bound.is_empty() || !ended.is_empty() {
                        changes.insert(
                            (block.id, index_key(ops.len() - 1)),
                            super::PhysicalDebugChange {
                                bound: std::mem::take(&mut bound).into_iter().collect(),
                                ended: std::mem::take(&mut ended).into_iter().collect(),
                            },
                        );
                    }
                }
            }
            record_owners(block.id, block.ops.len(), ops.len())?;
            let terminator_site = match &block.terminator {
                hew_sir::SemTerminator::Materialize { operation, .. } => {
                    debug_site(&operation.provenance)
                        .or_else(|| debug_site(&block.terminator_provenance))
                }
                // A jump belongs to the statement before it, not to the one whose
                // evaluation opened the block.
                hew_sir::SemTerminator::Goto(_) if !block.ops.is_empty() => None,
                _ => debug_site(&block.terminator_provenance),
            };
            if let Some(site) = terminator_site {
                // The terminator's attribution takes the index one past the
                // last op, the position codegen reaches it at.
                sites.insert((block.id, index_key(ops.len())), site);
            }
            let proof = lowerer.nonwaiting_application(&block.terminator)?;
            let terminator = lowerer.lower_terminator(block, proof.is_some())?;
            if let Some(proof) = proof {
                nonwaiting.insert((function.callable, block.id), proof);
            }
            Ok(PhysicalBlock {
                id: block.id,
                arguments,
                ops,
                terminator,
            })
        })
        .collect::<Result<Vec<_>, PhysicalError>>()?;

    let place_storage = lowerer.lower_place_storage()?;
    let attribution = file.map(|file| {
        let mut attribution = function_attribution(
            function,
            &module.debug,
            file,
            &lowerer.storage,
            &parameters,
            sites,
        );
        for slots in available.values_mut() {
            slots.retain(|slot| attribution.locals.contains_key(slot));
        }
        changes.retain(|_, change| {
            change
                .bound
                .retain(|slot| attribution.locals.contains_key(slot));
            change
                .ended
                .retain(|slot| attribution.locals.contains_key(slot));
            !change.bound.is_empty() || !change.ended.is_empty()
        });
        attribution.available = available;
        attribution.changes = changes;
        attribution
    });
    Ok((
        PhysicalFunction {
            callable: function.callable,
            entry: function.entry,
            parameters,
            place_storage,
            frame_roots: super::PhysicalFrameRootPlan::default(),
            storage: lowerer.storage,
            blocks,
        },
        attribution,
        owner_sites,
    ))
}

/// An operation's position within its block, as debug attribution keys it.
/// A block with more than `u32::MAX` operations cannot exist.
pub(crate) fn index_key(index: usize) -> u32 {
    u32::try_from(index).unwrap_or(u32::MAX)
}

/// Join SIR's ordered binding table onto the storage that realizes each source
/// name. Every body whose file is known is attributed in that file's
/// coordinates.
fn function_attribution(
    function: &SemFunction,
    debug: &hew_sir::SemDebugFacts,
    file: u32,
    storage: &[PhysicalStorage],
    parameters: &[StorageId],
    sites: BTreeMap<(BlockId, u32), PhysicalDebugSite>,
) -> PhysicalDebugFunction {
    use hew_sir::BindingTarget;
    let mut names = BTreeMap::new();
    for binding in &function.bindings {
        if !binding.name.starts_with("__hew_") {
            names
                .entry(binding.target)
                .or_insert_with(Vec::new)
                .push(binding);
        }
    }
    // A handler has one state receiver and a closure one environment, so the
    // field number alone names the place.
    let field_place = |is_field: &dyn Fn(&hew_sir::PlaceOrigin) -> bool| {
        function
            .places
            .iter()
            .find(|place| is_field(&place.origin))
            .map(|place| BindingTarget::Place(place.id))
    };
    let mut locals = BTreeMap::new();
    for entry in storage {
        let target = match entry.origin {
            StorageOrigin::Session { slot, .. } => function.places.iter()
                .find(|place| matches!(place.origin, hew_sir::PlaceOrigin::Session { slot: candidate, .. } if candidate == slot))
                .map(|place| BindingTarget::Place(place.id)),
            StorageOrigin::Local(place) | StorageOrigin::Aggregate(place) => Some(BindingTarget::Place(place)),
            StorageOrigin::Parameter(value)
            | StorageOrigin::Value(value)
            | StorageOrigin::BlockArgument(value) => Some(BindingTarget::Value(value)),
            StorageOrigin::ActorState { field, .. } => {
                field_place(&|origin| matches!(origin, hew_sir::PlaceOrigin::ActorState { field: candidate, .. } if *candidate == field))
            }
            StorageOrigin::Capture { field, .. } => {
                field_place(&|origin| matches!(origin, hew_sir::PlaceOrigin::Capture { field: candidate, .. } if *candidate == field))
            }
        };
        let Some(bindings) = target.and_then(|target| names.get(&target)) else {
            continue;
        };
        // An owned parameter is stored in a place of its own on entry, and
        // the source name belongs to that place.
        let parameter = match entry.origin {
            StorageOrigin::Local(place) | StorageOrigin::Aggregate(place) => {
                parameter_stored_in(function, place)
            }
            _ => parameters
                .iter()
                .position(|parameter| *parameter == entry.id),
        };
        let declarations = bindings
            .iter()
            .map(|binding| {
                let scope = binding
                    .hir_id
                    .and_then(|id| debug.binding_scopes.get(&id).copied());
                PhysicalDebugLocal {
                    name: binding.name.clone(),
                    scope,
                    decl: u32::try_from(binding.span.start).unwrap_or(u32::MAX),
                    parameter: parameter
                        .filter(|_| scope.is_none())
                        .and_then(|index| u32::try_from(index + 1).ok()),
                }
            })
            .collect();
        locals.insert(entry.id, declarations);
    }
    PhysicalDebugFunction {
        name: function.name.clone(),
        file,
        decl: u32::try_from(function.span.start).unwrap_or(u32::MAX),
        locals,
        available: BTreeMap::new(),
        changes: BTreeMap::new(),
        sites,
        returned: function
            .blocks
            .iter()
            .filter(|block| matches!(block.terminator, SemTerminator::Return { .. }))
            .filter_map(|block| debug.returned_site(&block.terminator_provenance))
            .filter(|site| site.file == file)
            .map(|site| site.offset)
            .max(),
    }
}

/// The index of the parameter that the entry block stores in `place`.
fn parameter_stored_in(function: &SemFunction, place: hew_sir::PlaceId) -> Option<usize> {
    let entry = function
        .blocks
        .iter()
        .find(|block| block.id == function.entry)?;
    entry.ops.iter().find_map(|op| match &op.kind {
        hew_sir::SemOpKind::StoreInit {
            place: stored,
            value,
        } if *stored == place => function
            .params
            .iter()
            .position(|parameter| parameter.value == value.value),
        _ => None,
    })
}

pub(crate) fn terminator_result(terminator: &SemTerminator) -> Option<&hew_sir::ValueDef> {
    match terminator {
        SemTerminator::Materialize { operation, .. } => operation.results.first(),
        SemTerminator::Call {
            result: CallResult::Value(result),
            ..
        }
        | SemTerminator::WireCodec {
            result: CallResult::Value(result),
            ..
        }
        | SemTerminator::RtCall {
            result: CallResult::Value(result),
            ..
        }
        | SemTerminator::ExternCall {
            result: CallResult::Value(result),
            ..
        }
        | SemTerminator::ActorCall {
            result: CallResult::Value(result),
            ..
        }
        | SemTerminator::IndirectCall {
            result: CallResult::Value(result),
            ..
        }
        | SemTerminator::DynCall {
            result: CallResult::Value(result),
            ..
        }
        | SemTerminator::ValueCall {
            result: CallResult::Value(result),
            ..
        }
        | SemTerminator::Suspend {
            result: CallResult::Value(result),
            ..
        }
        | SemTerminator::CheckedBinary { result, .. }
        | SemTerminator::RecoverFault { result, .. } => Some(result),
        _ => None,
    }
}

/// Greatest-fixed-point allowlist over the complete managed type graph:
/// returns `true` only for types whose recursive storage graph contains
/// strictly pure-data shapes (`Scalar`, `String`, `Bytes`, `Vector`, `Array`,
/// `Slice`, `Map`, `Set`, non-resource `Aggregate`, non-resource `Variant`),
/// and `false` for every type that is or can transitively reach a `#[resource]`,
/// `Rc`/`Weak`, closure/function, `dyn` trait object, `Stream`, `Sink`,
/// `Generator`, `Task`, `ActorCall`, actor handle, `AsyncIo`, or opaque handle.
///
/// Recursive cycles containing only allowlisted shapes (such as
/// `type Node { kids: HashMap<string, Node> }`) terminate with `true`; any
/// cycle that can reach a forbidden shape flips monotonically to `false`.
fn compute_transfer_inert_unbudgeted(
    shapes: &BTreeMap<ResolvedTy, hew_sir::ManagedStorageShape>,
    is_resource: impl Fn(&ResolvedTy) -> bool,
) -> BTreeMap<ResolvedTy, bool> {
    use hew_sir::ManagedStorageShape as S;

    let mut inert: BTreeMap<ResolvedTy, bool> = shapes
        .iter()
        .map(|(ty, shape)| {
            let allowlisted = !is_resource(ty)
                && matches!(
                    shape,
                    S::Scalar
                        | S::String
                        | S::Bytes
                        | S::Vector { .. }
                        | S::Array { .. }
                        | S::Slice { .. }
                        | S::Map { .. }
                        | S::Set { .. }
                        | S::Aggregate { .. }
                        | S::Variant { .. }
                );
            (ty.clone(), allowlisted)
        })
        .collect();

    loop {
        let mut changed = false;
        for (ty, shape) in shapes {
            if !inert.get(ty).copied().unwrap_or(false) {
                continue;
            }
            let children_inert = match shape {
                S::Scalar | S::String | S::Bytes => true,
                S::Vector { element }
                | S::Array { element, .. }
                | S::Slice { element }
                | S::Set { element } => inert.get(element).copied().unwrap_or(false),
                S::Map { key, value } => {
                    inert.get(key).copied().unwrap_or(false)
                        && inert.get(value).copied().unwrap_or(false)
                }
                S::Aggregate { fields } => fields
                    .iter()
                    .all(|field| inert.get(field).copied().unwrap_or(false)),
                S::Variant { cases, .. } => cases
                    .iter()
                    .flatten()
                    .all(|field| inert.get(field).copied().unwrap_or(false)),
                S::Handle(_)
                | S::Callable { .. }
                | S::Shared { .. }
                | S::Dynamic
                | S::Generator { .. }
                | S::ActorCall { .. }
                | S::Provider { .. } => false,
            };
            if !children_inert {
                inert.insert(ty.clone(), false);
                changed = true;
            }
        }
        if !changed {
            break;
        }
    }
    inert
}

#[cfg(test)]
mod transfer_inert_tests {
    use super::compute_transfer_inert_unbudgeted;
    use hew_sir::{ManagedHandleKind, ManagedProviderKind, ManagedStorageShape as S};
    use hew_types::{BuiltinType, ResolvedTy, TypeHead};
    use std::collections::BTreeMap;

    fn named(id: u64) -> ResolvedTy {
        ResolvedTy::Array(Box::new(ResolvedTy::Unit), id)
    }

    fn map_ty(key: ResolvedTy, val: ResolvedTy) -> ResolvedTy {
        ResolvedTy::Named {
            head: TypeHead::Builtin(BuiltinType::HashMap),
            args: vec![key, val],
            is_opaque: false,
        }
    }

    #[test]
    fn recursive_pure_data_node_is_inert() {
        let node = named(1);
        let kids = map_ty(ResolvedTy::String, node.clone());
        let mut shapes = BTreeMap::new();
        shapes.insert(ResolvedTy::String, S::String);
        shapes.insert(ResolvedTy::I64, S::Scalar);
        shapes.insert(
            kids.clone(),
            S::Map {
                key: ResolvedTy::String,
                value: node.clone(),
            },
        );
        shapes.insert(
            node.clone(),
            S::Aggregate {
                fields: vec![ResolvedTy::String, kids.clone()],
            },
        );
        let inert = compute_transfer_inert_unbudgeted(&shapes, |_| false);
        assert_eq!(inert.get(&node), Some(&true));
        assert_eq!(inert.get(&kids), Some(&true));
    }

    #[test]
    fn recursive_node_with_any_provider_or_resource_is_not_inert() {
        let forbidden_shapes: Vec<(&str, S)> = vec![
            (
                "rc",
                S::Shared {
                    payload: ResolvedTy::I64,
                    weak: false,
                },
            ),
            ("closure", S::Callable { captures: None }),
            ("dyn_obj", S::Dynamic),
            (
                "stream",
                S::Provider {
                    kind: ManagedProviderKind::Stream,
                    children: vec![ResolvedTy::I64],
                },
            ),
            (
                "sink",
                S::Provider {
                    kind: ManagedProviderKind::Sink,
                    children: vec![ResolvedTy::I64],
                },
            ),
            (
                "task",
                S::Provider {
                    kind: ManagedProviderKind::Task,
                    children: vec![ResolvedTy::I64],
                },
            ),
            (
                "generator",
                S::Generator {
                    yielded: ResolvedTy::I64,
                    returned: ResolvedTy::Unit,
                    payload_bytes: 8,
                },
            ),
            ("actor_ref", S::Handle(ManagedHandleKind::Actor)),
            ("opaque_handle", S::Handle(ManagedHandleKind::Pointer)),
        ];

        for (idx, (label, bad_shape)) in forbidden_shapes.into_iter().enumerate() {
            let base = (idx as u64 + 1) * 10;
            let bad = named(base);
            let node = named(base + 1);
            let kids = map_ty(ResolvedTy::String, node.clone());
            let mut shapes = BTreeMap::new();
            shapes.insert(ResolvedTy::String, S::String);
            shapes.insert(bad.clone(), bad_shape);
            shapes.insert(
                kids.clone(),
                S::Map {
                    key: ResolvedTy::String,
                    value: node.clone(),
                },
            );
            shapes.insert(
                node.clone(),
                S::Aggregate {
                    fields: vec![bad.clone(), kids.clone()],
                },
            );
            let inert = compute_transfer_inert_unbudgeted(&shapes, |_| false);
            assert_eq!(inert.get(&bad), Some(&false), "{label} leaf");
            assert_eq!(inert.get(&node), Some(&false), "{label} recursive node");
            assert_eq!(inert.get(&kids), Some(&false), "{label} enclosing map");
        }

        // Resource struct inside a recursive node must also fail closed.
        let res = named(900);
        let node = named(901);
        let kids = map_ty(ResolvedTy::String, node.clone());
        let mut shapes = BTreeMap::new();
        shapes.insert(ResolvedTy::String, S::String);
        shapes.insert(
            res.clone(),
            S::Aggregate {
                fields: vec![ResolvedTy::I64],
            },
        );
        shapes.insert(ResolvedTy::I64, S::Scalar);
        shapes.insert(
            kids.clone(),
            S::Map {
                key: ResolvedTy::String,
                value: node.clone(),
            },
        );
        shapes.insert(
            node.clone(),
            S::Aggregate {
                fields: vec![res.clone(), kids.clone()],
            },
        );
        let inert = compute_transfer_inert_unbudgeted(&shapes, |ty| *ty == res);
        assert_eq!(inert.get(&res), Some(&false));
        assert_eq!(inert.get(&node), Some(&false));
        assert_eq!(inert.get(&kids), Some(&false));
    }
}
