//! Native projection of the owning stage's canonical managed-storage recipes.

use super::*;
use hew_cabi::value::HewTypeOwnershipKind;
use hew_mir::physical::StorageOrigin;
use hew_mir::physical::{ManagedProviderKind as Provider, ManagedStorageShape as Shape};

pub(super) fn bind_frame_roots<'ctx>(
    module: &ModuleEmitter<'ctx, '_>,
    function: &PhysicalFunction,
    builder: &Builder<'ctx>,
    frame: &coro::Frame<'ctx>,
    slots: &[PointerValue<'ctx>],
    flags: &BTreeMap<StorageId, PointerValue<'ctx>>,
    scopes: &BTreeMap<hew_mir::physical::TaskScopeId, PointerValue<'ctx>>,
) -> CodegenResult<()> {
    let mut roots = flags
        .iter()
        .filter(|(id, _)| {
            let storage = &function.storage[id.0 as usize];
            storage.own == OwnKind::Owned
                && function.frame_roots.slots.contains(id)
                && !matches!(
                    storage.origin,
                    StorageOrigin::ActorState { .. } | StorageOrigin::Capture { .. }
                )
        })
        .map(|(id, flag)| {
            let layout = ensure_value_layout(
                module.ctx,
                module.target_data,
                &module.llvm,
                module.module,
                &function.storage[id.0 as usize].ty,
            )?;
            Ok((layout, slots[id.0 as usize], *flag))
        })
        .collect::<CodegenResult<Vec<_>>>()?;
    if !scopes.is_empty() {
        let scope_layout = module
            .llvm
            .get_global("__hew_budget_task_scope")
            .ok_or_else(|| {
                CodegenError::FailClosed("lexical scope root lacks its descriptor".into())
            })?
            .as_pointer_value();
        let present = module
            .llvm
            .get_global("__hew_budget_root_present")
            .ok_or_else(|| {
                CodegenError::FailClosed("scope root presence constant is absent".into())
            })?
            .as_pointer_value();
        roots.extend(scopes.values().map(|slot| (scope_layout, *slot, present)));
    }
    frame.bind_root_entries(module.ctx, builder, &roots)?;
    Ok(())
}

fn managed_value_descriptor_type<'ctx>(
    ctx: &'ctx Context,
    target_data: &TargetData,
) -> inkwell::types::StructType<'ctx> {
    runtime_abi::managed_value_descriptor::RECORD.llvm_type(ctx, target_data)
}

/// A protocol handle exposes only its existing typed provider descendants.
pub(super) fn operation_layout<'ctx>(
    ctx: &'ctx Context,
    target_data: &TargetData,
    llvm: &Module<'ctx>,
    visit: &str,
) -> CodegenResult<PointerValue<'ctx>> {
    let name = format!("__hew_budget_operation_{visit}");
    if let Some(layout) = llvm.get_global(&name) {
        return Ok(layout.as_pointer_value());
    }
    let pointer = ctx.ptr_type(AddressSpace::default());
    let callback = get_or_declare_external(
        llvm,
        visit,
        ctx.i32_type().fn_type(&[pointer.into(); 2], false),
    )?;
    let managed_ty = managed_value_descriptor_type(ctx, target_data);
    let managed = llvm.add_global(managed_ty, None, &format!("{name}_managed"));
    managed.set_linkage(Linkage::Internal);
    managed.set_constant(true);
    managed.set_initializer(&runtime_abi::managed_value_descriptor::RECORD.constant(
        managed_ty,
        &[
            (
                runtime_abi::managed_value_descriptor::SLOT_BYTES,
                ctx.i64_type().const_zero().into(),
            ),
            (
                runtime_abi::managed_value_descriptor::VISIT,
                callback.as_global_value().as_pointer_value().into(),
            ),
        ],
    ));
    let size = ctx.ptr_sized_int_type(target_data, None);
    let layout_ty = value_descriptor_type(ctx, target_data);
    let layout = llvm.add_global(layout_ty, None, &name);
    layout.set_linkage(Linkage::Internal);
    layout.set_constant(true);
    layout.set_initializer(
        &runtime_abi::value_layout::RECORD.constant(
            layout_ty,
            &[
                (
                    runtime_abi::value_layout::SIZE,
                    size.const_int(u64::from(target_data.get_pointer_byte_size(None)), false)
                        .into(),
                ),
                (
                    runtime_abi::value_layout::ALIGN,
                    size.const_int(u64::from(target_data.get_abi_alignment(&pointer)), false)
                        .into(),
                ),
                (
                    runtime_abi::value_layout::OWNERSHIP_KIND,
                    ctx.i8_type()
                        .const_int(HewTypeOwnershipKind::Plain as u64, false)
                        .into(),
                ),
                (
                    runtime_abi::value_layout::RELEASE_FLAGS,
                    ctx.i8_type().const_zero().into(),
                ),
                (
                    runtime_abi::value_layout::CLONE_FN,
                    pointer.const_null().into(),
                ),
                (
                    runtime_abi::value_layout::DROP_FN,
                    pointer.const_null().into(),
                ),
                (
                    runtime_abi::value_layout::RELEASE_START,
                    pointer.const_null().into(),
                ),
                (
                    runtime_abi::value_layout::CODE_OWNER,
                    pointer.const_null().into(),
                ),
                (
                    runtime_abi::value_layout::MANAGED,
                    managed.as_pointer_value().into(),
                ),
            ],
        ),
    );
    Ok(layout.as_pointer_value())
}

/// A cleanup cursor retains an allocation after its children begin disposal.
pub(super) fn flat_backing_layout<'ctx>(
    ctx: &'ctx Context,
    target_data: &TargetData,
    llvm: &Module<'ctx>,
    bytes: u64,
) -> CodegenResult<PointerValue<'ctx>> {
    let name = format!("__hew_budget_flat_{bytes}");
    if llvm.get_function(&name).is_none() {
        let pointer = ctx.ptr_type(AddressSpace::default());
        let function = llvm.add_function(
            &name,
            ctx.i32_type().fn_type(&[pointer.into(); 2], false),
            Some(Linkage::Internal),
        );
        let builder = ctx.create_builder();
        builder.position_at_end(ctx.append_basic_block(function, "entry"));
        let identity = builder
            .build_load(
                pointer,
                function.get_nth_param(0).unwrap().into_pointer_value(),
                "backing.identity",
            )
            .llvm_ctx("read retained cleanup allocation")?;
        let visit = get_or_declare_external_widened(
            llvm,
            "hew_managed_visit_backing",
            ctx.i32_type().fn_type(
                &[
                    pointer.into(),
                    pointer.into(),
                    ctx.i64_type().into(),
                    ctx.i8_type().into(),
                ],
                false,
            ),
            &[(3, Widen::Zero)],
        )?;
        let status = suspend::call_value(
            &builder,
            visit,
            &[
                function.get_nth_param(1).unwrap().into(),
                identity.into(),
                ctx.i64_type().const_int(bytes, false).into(),
                ctx.i8_type().const_zero().into(),
            ],
            "backing.status",
        )?
        .into_int_value();
        let skip = builder
            .build_int_compare(
                IntPredicate::EQ,
                status,
                ctx.i32_type().const_int(1, false),
                "backing.skip",
            )
            .llvm_ctx("inspect retained backing")?;
        let result = builder
            .build_select(skip, ctx.i32_type().const_zero(), status, "backing.result")
            .llvm_ctx("normalize already retained backing")?;
        builder
            .build_return(Some(&result))
            .llvm_ctx("finish flat backing visit")?;
    }
    operation_layout(ctx, target_data, llvm, &name)
}

pub(super) fn managed_descriptor_for<'ctx>(
    module: &PhysicalModule,
    llvm: &Module<'ctx>,
    ty: &ResolvedTy,
) -> CodegenResult<PointerValue<'ctx>> {
    let row = module.managed_types.get(ty).ok_or_else(|| {
        CodegenError::FailClosed(format!("managed type has no owning descriptor: {ty:?}"))
    })?;
    let name = format!("__hew_managed_type_{}", row.id.0);
    llvm.get_global(&name)
        .map(inkwell::values::GlobalValue::as_pointer_value)
        .ok_or_else(|| CodegenError::FailClosed("managed descriptor declaration is missing".into()))
}

fn runtime_managed_visit(ty: &ResolvedTy, shape: &Shape) -> Option<&'static str> {
    match shape {
        Shape::String => Some("hew_managed_visit_string"),
        Shape::Bytes => Some("hew_managed_visit_bytes"),
        Shape::Vector { .. } | Shape::Array { .. } | Shape::Slice { .. } => {
            Some("hew_managed_visit_vector")
        }
        Shape::Map { .. } => Some("hew_managed_visit_map"),
        Shape::Set { .. } => Some("hew_managed_visit_set"),
        Shape::Callable { .. } => Some("hew_managed_visit_callable"),
        Shape::Shared { weak: false, .. } => Some("hew_managed_visit_shared"),
        Shape::Dynamic if ty.is_shared_trait_object() => Some("hew_managed_visit_shared_dynamic"),
        Shape::Dynamic => Some("hew_managed_visit_dynamic"),
        Shape::Generator { .. } => Some("hew_managed_visit_generator"),
        Shape::Provider {
            kind: Provider::Task,
            ..
        } => Some("hew_managed_visit_task"),
        Shape::ActorCall { .. } => Some("hew_managed_visit_actor_call"),
        Shape::Provider {
            kind: Provider::Stream,
            ..
        } => Some("hew_managed_visit_stream"),
        Shape::Provider {
            kind: Provider::Sink,
            ..
        } => Some("hew_managed_visit_sink"),
        Shape::Provider {
            kind: Provider::Encoding,
            ..
        } => Some("hew_managed_visit_data"),
        _ => None,
    }
}

/// Emit `__hew_budget_value_{index}` lazily on first reference.
pub(super) fn ensure_value_layout<'ctx>(
    ctx: &'ctx Context,
    target_data: &TargetData,
    llvm: &Module<'ctx>,
    module: &PhysicalModule,
    ty: &ResolvedTy,
) -> CodegenResult<PointerValue<'ctx>> {
    let row = module.managed_types.get(ty).ok_or_else(|| {
        CodegenError::FailClosed(format!("managed value has no owning type row: {ty:?}"))
    })?;
    let name = format!("__hew_budget_value_{}", row.id.0);
    ensure_recipe_layout(ctx, target_data, llvm, module, &name, &row.recipe)
}

/// The descriptor of a value of `ty` that `action` releases. An authored close
/// releases its receiver through the members' action, where the type's own
/// descriptor would run the close.
pub(super) fn ensure_release_layout<'ctx>(
    ctx: &'ctx Context,
    target_data: &TargetData,
    llvm: &Module<'ctx>,
    module: &PhysicalModule,
    ty: &ResolvedTy,
    action: DestroyAction,
) -> CodegenResult<PointerValue<'ctx>> {
    let row = module.managed_types.get(ty).ok_or_else(|| {
        CodegenError::FailClosed(format!("managed value has no owning type row: {ty:?}"))
    })?;
    if row.recipe.destroy == Some(action) {
        return ensure_value_layout(ctx, target_data, llvm, module, ty);
    }
    let name = format!("__hew_budget_value_{}.{action:?}", row.id.0);
    let recipe = PhysicalValueRecipe {
        clone: None,
        destroy: Some(action),
        ..row.recipe.clone()
    };
    ensure_recipe_layout(ctx, target_data, llvm, module, &name, &recipe)
}

fn ensure_recipe_layout<'ctx>(
    ctx: &'ctx Context,
    target_data: &TargetData,
    llvm: &Module<'ctx>,
    module: &PhysicalModule,
    name: &str,
    recipe: &PhysicalValueRecipe,
) -> CodegenResult<PointerValue<'ctx>> {
    if let Some(global) = llvm.get_global(name) {
        return Ok(global.as_pointer_value());
    }
    // Pre-declare before building the descriptor value so recursive suspending
    // release callbacks can refer back to this layout without recursing or
    // leaving an undefined symbol.
    let descriptor_ty = value_descriptor_type(ctx, target_data);
    let global = llvm.add_global(descriptor_ty, None, name);
    global.set_linkage(Linkage::Internal);
    global.set_constant(true);
    let value = value_descriptor_value(ctx, target_data, llvm, module, recipe)?;
    global.set_initializer(&value);
    Ok(global.as_pointer_value())
}

impl<'ctx> FunctionEmitter<'_, 'ctx> {
    pub(super) fn managed_value_layout(
        &self,
        ty: &ResolvedTy,
    ) -> CodegenResult<PointerValue<'ctx>> {
        ensure_value_layout(self.ctx, self.target_data, self.llvm, self.module, ty)
    }
}

impl<'ctx> ModuleEmitter<'ctx, '_> {
    /// Describe a value whose slot belongs to another frame: only what the
    /// value holds counts.
    pub(super) fn managed_contents(
        &self,
        name: &str,
        ty: &ResolvedTy,
    ) -> CodegenResult<PointerValue<'ctx>> {
        let row = self.module.managed_types.get(ty).ok_or_else(|| {
            CodegenError::FailClosed(format!("managed type has no owning descriptor: {ty:?}"))
        })?;
        let runtime = runtime_managed_visit(ty, &row.shape).ok_or_else(|| {
            CodegenError::FailClosed("a trait object has no managed visitor".into())
        })?;
        let pointer = self.ctx.ptr_type(AddressSpace::default());
        let callback = self.ctx.i32_type().fn_type(&[pointer.into(); 2], false);
        let visit = get_or_declare_external(&self.llvm, runtime, callback)?;
        let descriptor =
            runtime_abi::managed_value_descriptor::RECORD.llvm_type(self.ctx, self.target_data);
        let global = self.llvm.add_global(descriptor, None, name);
        global.set_linkage(Linkage::Internal);
        global.set_constant(true);
        global.set_initializer(&runtime_abi::managed_value_descriptor::RECORD.constant(
            descriptor,
            &[
                (
                    runtime_abi::managed_value_descriptor::SLOT_BYTES,
                    self.ctx.i64_type().const_zero().into(),
                ),
                (
                    runtime_abi::managed_value_descriptor::VISIT,
                    visit.as_global_value().as_pointer_value().into(),
                ),
            ],
        ));
        Ok(global.as_pointer_value())
    }

    pub(super) fn emit_actor_message_managed(
        &self,
        actor: &hew_mir::physical::SemActor,
        handler: &hew_mir::physical::SemActorHandler,
        structure: inkwell::types::StructType<'ctx>,
    ) -> CodegenResult<PointerValue<'ctx>> {
        let pointer = self.ctx.ptr_type(AddressSpace::default());
        let name = format!(
            "hew.actor.{}.message.{}.managed",
            actor.id.0, handler.message_id
        );
        let mut bytes = 0_u64;
        let mut fields = Vec::new();
        for (index, ty) in handler.params.iter().enumerate() {
            let row = self.module.managed_types.get(ty).ok_or_else(|| {
                CodegenError::FailClosed("request field lacks canonical managed row".into())
            })?;
            bytes = bytes.checked_add(row.slot_bytes).ok_or_else(|| {
                CodegenError::FailClosed("request payload width overflows".into())
            })?;
            if let Some(callback) = self.managed_visit(ty)? {
                fields.push((index, callback));
            }
        }
        // Scalar slots still count against an actor's owner budget, but a
        // request without managed children needs no traversal callback.
        let visit = if fields.is_empty() {
            pointer.const_null()
        } else {
            self.emit_actor_message_visit(&name, handler, structure, fields)?
        };
        let descriptor_ty = managed_value_descriptor_type(self.ctx, self.target_data);
        let descriptor = self.llvm.add_global(descriptor_ty, None, &name);
        descriptor.set_linkage(Linkage::Internal);
        descriptor.set_constant(true);
        descriptor.set_initializer(&runtime_abi::managed_value_descriptor::RECORD.constant(
            descriptor_ty,
            &[
                (
                    runtime_abi::managed_value_descriptor::SLOT_BYTES,
                    self.ctx.i64_type().const_int(bytes, false).into(),
                ),
                (runtime_abi::managed_value_descriptor::VISIT, visit.into()),
            ],
        ));
        Ok(descriptor.as_pointer_value())
    }

    fn emit_actor_message_visit(
        &self,
        name: &str,
        handler: &hew_mir::physical::SemActorHandler,
        structure: inkwell::types::StructType<'ctx>,
        fields: Vec<(usize, FunctionValue<'ctx>)>,
    ) -> CodegenResult<PointerValue<'ctx>> {
        let pointer = self.ctx.ptr_type(AddressSpace::default());
        let function = self.llvm.add_function(
            &format!("{name}.visit"),
            self.ctx.i32_type().fn_type(&[pointer.into(); 2], false),
            Some(Linkage::Internal),
        );
        let builder = self.ctx.create_builder();
        builder.position_at_end(self.ctx.append_basic_block(function, "entry"));
        let source = function.get_nth_param(0).unwrap().into_pointer_value();
        let visitor = function.get_nth_param(1).unwrap().into_pointer_value();
        let visit = self.ctx.append_basic_block(function, "message.fields");
        let done = self.ctx.append_basic_block(function, "message.done");
        if self.module.actor_message_tracks_occupancy(handler) {
            let active = builder
                .build_load(self.ctx.i8_type(), source, "message.active")
                .llvm_ctx("read canonical request ownership")?
                .into_int_value();
            let live = builder
                .build_int_compare(
                    IntPredicate::NE,
                    active,
                    self.ctx.i8_type().const_zero(),
                    "message.live",
                )
                .llvm_ctx("test retained request fields")?;
            builder
                .build_conditional_branch(live, visit, done)
                .llvm_ctx("visit initialized request payload")?;
        } else {
            builder
                .build_unconditional_branch(visit)
                .llvm_ctx("visit untracked request payload")?;
        }
        builder.position_at_end(visit);
        let values = ValueEmitter {
            module: self.module,
            target_data: self.target_data,
            ctx: self.ctx,
            llvm: &self.llvm,
            builder: &builder,
            value: function,
            fault_sink: None,
            node_walk: None,
        };
        for (index, callback) in fields {
            let slot = builder
                .build_struct_gep(structure, source, (index + 1) as u32, "message.field")
                .llvm_ctx("address initialized request field")?;
            self.managed_child(&values, callback, slot, visitor)?;
        }
        builder
            .build_unconditional_branch(done)
            .llvm_ctx("finish retained request fields")?;
        builder.position_at_end(done);
        builder
            .build_return(Some(&self.ctx.i32_type().const_zero()))
            .llvm_ctx("complete typed request visit")?;
        Ok(function.as_global_value().as_pointer_value())
    }

    pub(super) fn emit_actor_state_managed(
        &self,
        actor: &hew_mir::physical::SemActor,
        layout: &PhysicalLayout,
    ) -> CodegenResult<PointerValue<'ctx>> {
        let pointer = self.ctx.ptr_type(AddressSpace::default());
        let function = self.llvm.add_function(
            &format!("hew.actor.{}.state_managed_visit", actor.id.0),
            self.ctx.i32_type().fn_type(&[pointer.into(); 2], false),
            Some(Linkage::Internal),
        );
        let builder = self.ctx.create_builder();
        builder.position_at_end(self.ctx.append_basic_block(function, "entry"));
        let state = function.get_nth_param(0).unwrap().into_pointer_value();
        let visitor = function.get_nth_param(1).unwrap().into_pointer_value();
        let structure = llvm_type(self.ctx, &layout.repr)?.into_struct_type();
        let values = ValueEmitter {
            module: self.module,
            target_data: self.target_data,
            ctx: self.ctx,
            llvm: &self.llvm,
            builder: &builder,
            value: function,
            fault_sink: None,
            node_walk: None,
        };
        let mut bytes = 0_u64;
        for (index, field) in actor.fields.iter().enumerate() {
            let row = self.module.managed_types.get(&field.ty).ok_or_else(|| {
                CodegenError::FailClosed("actor field lacks canonical managed width".into())
            })?;
            bytes = bytes
                .checked_add(row.slot_bytes)
                .ok_or_else(|| CodegenError::FailClosed("actor state payload overflows".into()))?;
            let Some(callback) = self.managed_visit(&field.ty)? else {
                continue;
            };
            let index = u32::try_from(index)
                .map_err(|_| CodegenError::FailClosed("too many actor fields".into()))?;
            let flag = actor::state_field_initialized(self.ctx, &builder, state, layout, index)?;
            let initialized = builder
                .build_load(self.ctx.bool_type(), flag, "state.managed.initialized")
                .llvm_ctx("read canonical state occupancy")?
                .into_int_value();
            let visit = self.ctx.append_basic_block(function, "state.managed.live");
            let next = self.ctx.append_basic_block(function, "state.managed.next");
            builder
                .build_conditional_branch(initialized, visit, next)
                .llvm_ctx("visit only initialized state fields")?;
            builder.position_at_end(visit);
            let slot = builder
                .build_struct_gep(structure, state, index, "state.managed.field")
                .llvm_ctx("address live actor field")?;
            self.managed_child(&values, callback, slot, visitor)?;
            builder
                .build_unconditional_branch(next)
                .llvm_ctx("finish actor managed field")?;
            builder.position_at_end(next);
        }
        builder
            .build_return(Some(&self.ctx.i32_type().const_zero()))
            .llvm_ctx("finish actor managed state")?;
        let descriptor_ty = managed_value_descriptor_type(self.ctx, self.target_data);
        let descriptor = self.llvm.add_global(
            descriptor_ty,
            None,
            &format!("hew.actor.{}.state_managed", actor.id.0),
        );
        descriptor.set_linkage(Linkage::Internal);
        descriptor.set_constant(true);
        descriptor.set_initializer(&runtime_abi::managed_value_descriptor::RECORD.constant(
            descriptor_ty,
            &[
                (
                    runtime_abi::managed_value_descriptor::SLOT_BYTES,
                    self.ctx.i64_type().const_int(bytes, false).into(),
                ),
                (
                    runtime_abi::managed_value_descriptor::VISIT,
                    function.as_global_value().as_pointer_value().into(),
                ),
            ],
        ));
        Ok(descriptor.as_pointer_value())
    }

    fn managed_visit(&self, ty: &ResolvedTy) -> CodegenResult<Option<FunctionValue<'ctx>>> {
        let row = self.module.managed_types.get(ty).ok_or_else(|| {
            CodegenError::FailClosed(format!("managed type has no owning descriptor: {ty:?}"))
        })?;
        if !row.has_managed_children {
            return Ok(None);
        }
        if let Some(runtime) = runtime_managed_visit(ty, &row.shape) {
            let function = self.llvm.get_function(runtime).ok_or_else(|| {
                CodegenError::FailClosed(format!(
                    "managed runtime visit declaration `{runtime}` is missing"
                ))
            })?;
            return Ok(Some(function));
        }
        let function = self
            .llvm
            .get_function(&format!("__hew_managed_visit_{}", row.id.0))
            .ok_or_else(|| {
                CodegenError::FailClosed("managed visit declaration is missing".into())
            })?;
        Ok(Some(function))
    }

    /// Whether the generated visit of `ty` reaches an indirect enum node
    /// without passing through a runtime visitor.
    fn queues_nodes<'t>(&'t self, ty: &'t ResolvedTy, seen: &mut HashSet<&'t ResolvedTy>) -> bool {
        let Some(row) = self.module.managed_types.get(ty) else {
            return false;
        };
        if !row.has_managed_children
            || runtime_managed_visit(ty, &row.shape).is_some()
            || !seen.insert(ty)
        {
            return false;
        }
        match &row.shape {
            Shape::Variant { indirect: true, .. } => true,
            Shape::Variant { cases, .. } => cases
                .iter()
                .flatten()
                .any(|field| self.queues_nodes(field, seen)),
            Shape::Aggregate { fields } => {
                fields.iter().any(|field| self.queues_nodes(field, seen))
            }
            _ => false,
        }
    }

    pub(super) fn emit_managed_descriptors(&self) -> CodegenResult<()> {
        let pointer = self.ctx.ptr_type(AddressSpace::default());
        let descriptor = managed_value_descriptor_type(self.ctx, self.target_data);
        let callback = self.ctx.i32_type().fn_type(&[pointer.into(); 2], false);
        let scope_visit =
            get_or_declare_external(&self.llvm, "hew_managed_visit_task_scope", callback)?;
        let scope_managed = self
            .llvm
            .add_global(descriptor, None, "__hew_budget_scope_managed");
        scope_managed.set_linkage(Linkage::Internal);
        scope_managed.set_constant(true);
        scope_managed.set_initializer(&runtime_abi::managed_value_descriptor::RECORD.constant(
            descriptor,
            &[
                (
                    runtime_abi::managed_value_descriptor::SLOT_BYTES,
                    self.ctx.i64_type().const_zero().into(),
                ),
                (
                    runtime_abi::managed_value_descriptor::VISIT,
                    scope_visit.as_global_value().as_pointer_value().into(),
                ),
            ],
        ));
        let target = self.target_data;
        let size_ty = self.ctx.ptr_sized_int_type(target, None);
        let layout_ty = value_descriptor_type(self.ctx, target);
        let scope_layout = self
            .llvm
            .add_global(layout_ty, None, "__hew_budget_task_scope");
        scope_layout.set_linkage(Linkage::Internal);
        scope_layout.set_constant(true);
        scope_layout.set_initializer(
            &runtime_abi::value_layout::RECORD.constant(
                layout_ty,
                &[
                    (
                        runtime_abi::value_layout::SIZE,
                        size_ty
                            .const_int(u64::from(target.get_pointer_byte_size(None)), false)
                            .into(),
                    ),
                    (
                        runtime_abi::value_layout::ALIGN,
                        size_ty
                            .const_int(u64::from(target.get_abi_alignment(&pointer)), false)
                            .into(),
                    ),
                    (
                        runtime_abi::value_layout::OWNERSHIP_KIND,
                        self.ctx
                            .i8_type()
                            .const_int(HewTypeOwnershipKind::Plain as u64, false)
                            .into(),
                    ),
                    (
                        runtime_abi::value_layout::RELEASE_FLAGS,
                        self.ctx.i8_type().const_zero().into(),
                    ),
                    (
                        runtime_abi::value_layout::CLONE_FN,
                        pointer.const_null().into(),
                    ),
                    (
                        runtime_abi::value_layout::DROP_FN,
                        pointer.const_null().into(),
                    ),
                    (
                        runtime_abi::value_layout::RELEASE_START,
                        pointer.const_null().into(),
                    ),
                    (
                        runtime_abi::value_layout::CODE_OWNER,
                        pointer.const_null().into(),
                    ),
                    (
                        runtime_abi::value_layout::MANAGED,
                        scope_managed.as_pointer_value().into(),
                    ),
                ],
            ),
        );
        let present = self
            .llvm
            .add_global(self.ctx.i8_type(), None, "__hew_budget_root_present");
        present.set_linkage(Linkage::Internal);
        present.set_constant(true);
        present.set_initializer(&self.ctx.i8_type().const_int(1, false));
        // A walk carries the queue its caller drains, so a chain of indirect
        // enum nodes is visited in constant native stack. Only generated glue
        // passes one on: a runtime visitor may hold a lock or measure its own
        // children, so what it visits completes before it returns.
        let walk = self.ctx.i32_type().fn_type(&[pointer.into(); 3], false);
        // All declarations precede bodies: recursive values reference the same
        // typed rows rather than reconstructing their descendants in codegen.
        // Runtime-visited shapes place their `hew_managed_visit_*` symbol
        // directly in `.visit` (identical `i32 (ptr, ptr)` C ABI on native and
        // wasm32) instead of emitting a forwarding trampoline.
        for (ty, row) in &self.module.managed_types {
            let index = row.id.0;
            let visit = if !row.has_managed_children {
                pointer.const_null()
            } else if let Some(runtime) = runtime_managed_visit(ty, &row.shape) {
                get_or_declare_external(&self.llvm, runtime, callback)?
                    .as_global_value()
                    .as_pointer_value()
            } else {
                if self.queues_nodes(ty, &mut HashSet::default()) {
                    self.llvm.add_function(
                        &format!("__hew_managed_walk_{index}"),
                        walk,
                        Some(Linkage::Internal),
                    );
                }
                self.llvm
                    .add_function(
                        &format!("__hew_managed_visit_{index}"),
                        callback,
                        Some(Linkage::Internal),
                    )
                    .as_global_value()
                    .as_pointer_value()
            };
            let global =
                self.llvm
                    .add_global(descriptor, None, &format!("__hew_managed_type_{index}"));
            global.set_linkage(Linkage::Internal);
            global.set_constant(true);
            global.set_initializer(&runtime_abi::managed_value_descriptor::RECORD.constant(
                descriptor,
                &[
                    (
                        runtime_abi::managed_value_descriptor::SLOT_BYTES,
                        self.ctx.i64_type().const_int(row.slot_bytes, false).into(),
                    ),
                    (runtime_abi::managed_value_descriptor::VISIT, visit.into()),
                ],
            ));
        }
        for (ty, row) in &self.module.managed_types {
            if !row.has_managed_children || runtime_managed_visit(ty, &row.shape).is_some() {
                continue;
            }
            let visit = self
                .llvm
                .get_function(&format!("__hew_managed_visit_{}", row.id.0))
                .ok_or_else(|| {
                    CodegenError::FailClosed(
                        "managed compound type lacks its visit declaration".into(),
                    )
                })?;
            let walk = self
                .llvm
                .get_function(&format!("__hew_managed_walk_{}", row.id.0));
            let builder = self.ctx.create_builder();
            if let Some(walk) = walk {
                builder.position_at_end(self.ctx.append_basic_block(visit, "entry"));
                let status = suspend::call_value(
                    &builder,
                    walk,
                    &[
                        visit.get_nth_param(0).unwrap().into(),
                        visit.get_nth_param(1).unwrap().into(),
                        pointer.const_null().into(),
                    ],
                    "managed.visit.status",
                )?;
                builder
                    .build_return(Some(&status))
                    .llvm_ctx("finish managed value visit")?;
            }
            let function = walk.unwrap_or(visit);
            builder.position_at_end(self.ctx.append_basic_block(function, "entry"));
            let slot = function.get_nth_param(0).unwrap().into_pointer_value();
            let visitor = function.get_nth_param(1).unwrap().into_pointer_value();
            let values = ValueEmitter {
                module: self.module,
                target_data: self.target_data,
                ctx: self.ctx,
                llvm: &self.llvm,
                builder: &builder,
                value: function,
                fault_sink: None,
                node_walk: function
                    .get_nth_param(2)
                    .map(BasicValueEnum::into_pointer_value),
            };
            match &row.shape {
                Shape::Aggregate { fields } => {
                    let layout = self.module.target.layout(ty).ok_or_else(|| {
                        CodegenError::FailClosed("managed aggregate lacks target layout".into())
                    })?;
                    self.managed_fields(&values, slot, layout, fields, visitor)?;
                }
                Shape::Variant {
                    indirect,
                    payload_bytes,
                    cases,
                } => {
                    let layout = self.module.target.variant_layout(ty).ok_or_else(|| {
                        CodegenError::FailClosed("managed variant lacks target layout".into())
                    })?;
                    let object = values.variant_object_ptr(slot, layout)?;
                    if *indirect {
                        // A shared node is the copy's node too.
                        let shared = self
                            .module
                            .variant_glue
                            .iter()
                            .any(|glue| glue.ty == *ty && glue.shares_node);
                        self.managed_backing(&values, object, *payload_bytes, !shared, visitor)?;
                    }
                    let tag = values.load_variant_tag(object, layout)?;
                    let invalid = self.ctx.append_basic_block(function, "invalid");
                    let mut arms: Vec<_> = cases
                        .iter()
                        .enumerate()
                        .map(|(index, _)| {
                            (
                                tag.get_type().const_int(index as u64, false),
                                self.ctx.append_basic_block(function, "case"),
                            )
                        })
                        .collect();
                    let unfilled = values.unfilled_case(layout, tag, "unfilled");
                    arms.extend(unfilled);
                    builder
                        .build_switch(tag, invalid, &arms)
                        .llvm_ctx("select managed variant payload")?;
                    if let Some((_, unfilled)) = unfilled {
                        builder.position_at_end(unfilled);
                        builder
                            .build_return(Some(&self.ctx.i32_type().const_zero()))
                            .llvm_ctx("finish unfilled node")?;
                    }
                    for (index, (_, arm)) in arms.iter().take(cases.len()).enumerate() {
                        builder.position_at_end(*arm);
                        let payload = values.variant_payload_ptr(object, layout)?;
                        self.managed_fields(
                            &values,
                            payload,
                            &layout.variants[index],
                            &cases[index],
                            visitor,
                        )?;
                        builder
                            .build_return(Some(&self.ctx.i32_type().const_zero()))
                            .llvm_ctx("finish managed variant")?;
                    }
                    builder.position_at_end(invalid);
                    builder
                        .build_return(Some(&self.ctx.i32_type().const_int(2, false)))
                        .llvm_ctx("refuse invalid managed tag")?;
                    continue;
                }
                // A provider without a typed payload description is explicitly
                // unavailable at a limited acquisition, never an empty value.
                Shape::Provider { .. } => {
                    builder
                        .build_return(Some(&self.ctx.i32_type().const_int(2, false)))
                        .llvm_ctx("refuse undescribed provider")?;
                    continue;
                }
                _ => {
                    return Err(CodegenError::FailClosed(
                        "managed leaf unexpectedly needs a body".into(),
                    ))
                }
            }
            builder
                .build_return(Some(&self.ctx.i32_type().const_zero()))
                .llvm_ctx("finish managed visit")?;
        }
        Ok(())
    }

    fn managed_fields(
        &self,
        values: &ValueEmitter<'_, 'ctx>,
        slot: PointerValue<'ctx>,
        layout: &PhysicalLayout,
        fields: &[ResolvedTy],
        visitor: PointerValue<'ctx>,
    ) -> CodegenResult<()> {
        if fields.is_empty() {
            return Ok(());
        }
        let structure = llvm_type(self.ctx, &layout.repr)?.into_struct_type();
        for (index, ty) in fields.iter().enumerate() {
            let Some(callback) = self.managed_visit(ty)? else {
                continue;
            };
            let member = values
                .builder
                .build_struct_gep(structure, slot, index as u32, "managed.field")
                .llvm_ctx("address managed field")?;
            let row = &self.module.managed_types[ty];
            let step = self
                .llvm
                .get_function(&format!("__hew_managed_walk_{}", row.id.0));
            let (Some(step), Some(walk)) = (step, values.node_walk) else {
                self.managed_child(values, callback, member, visitor)?;
                continue;
            };
            let status = if matches!(row.shape, Shape::Variant { indirect: true, .. }) {
                values.walk_node(step, member, visitor, walk)?
            } else {
                suspend::call_value(
                    values.builder,
                    step,
                    &[member.into(), visitor.into(), walk.into()],
                    "managed.child.status",
                )?
                .into_int_value()
            };
            self.managed_continue(values, status, false)?;
        }
        Ok(())
    }

    fn managed_child(
        &self,
        values: &ValueEmitter<'_, 'ctx>,
        callback: FunctionValue<'ctx>,
        slot: PointerValue<'ctx>,
        visitor: PointerValue<'ctx>,
    ) -> CodegenResult<()> {
        let status = suspend::call_value(
            values.builder,
            callback,
            &[slot.into(), visitor.into()],
            "managed.child.status",
        )?
        .into_int_value();
        self.managed_continue(values, status, false)
    }

    fn managed_continue(
        &self,
        values: &ValueEmitter<'_, 'ctx>,
        status: IntValue<'ctx>,
        backing: bool,
    ) -> CodegenResult<()> {
        let next = self.ctx.append_basic_block(values.value, "managed.next");
        let stop = self.ctx.append_basic_block(values.value, "managed.stop");
        let descend = values
            .builder
            .build_int_compare(
                IntPredicate::EQ,
                status,
                status.get_type().const_zero(),
                "managed.descend",
            )
            .llvm_ctx("test managed visit status")?;
        values
            .builder
            .build_conditional_branch(descend, next, stop)
            .llvm_ctx("continue managed visit")?;
        values.builder.position_at_end(stop);
        let result = if backing {
            let skip = values
                .builder
                .build_int_compare(
                    IntPredicate::EQ,
                    status,
                    status.get_type().const_int(1, false),
                    "managed.skip",
                )
                .llvm_ctx("test already retained backing")?;
            values
                .builder
                .build_select(
                    skip,
                    status.get_type().const_zero(),
                    status,
                    "managed.result",
                )
                .llvm_ctx("finish retained backing")?
                .into_int_value()
        } else {
            status
        };
        values
            .builder
            .build_return(Some(&result))
            .llvm_ctx("propagate managed visit status")?;
        values.builder.position_at_end(next);
        Ok(())
    }

    fn managed_backing(
        &self,
        values: &ValueEmitter<'_, 'ctx>,
        identity: PointerValue<'ctx>,
        bytes: u64,
        fresh_on_clone: bool,
        visitor: PointerValue<'ctx>,
    ) -> CodegenResult<()> {
        let pointer = self.ctx.ptr_type(AddressSpace::default());
        let callback = get_or_declare_external_widened(
            &self.llvm,
            "hew_managed_visit_backing",
            self.ctx.i32_type().fn_type(
                &[
                    pointer.into(),
                    pointer.into(),
                    self.ctx.i64_type().into(),
                    self.ctx.i8_type().into(),
                ],
                false,
            ),
            &[(3, Widen::Zero)],
        )?;
        let status = suspend::call_value(
            values.builder,
            callback,
            &[
                visitor.into(),
                identity.into(),
                self.ctx.i64_type().const_int(bytes, false).into(),
                self.ctx
                    .i8_type()
                    .const_int(u64::from(fresh_on_clone), false)
                    .into(),
            ],
            "managed.backing.status",
        )?
        .into_int_value();
        self.managed_continue(values, status, true)
    }

    pub(super) fn emit_environment_managed(
        &self,
        name: &str,
        glue: &hew_mir::physical::PhysicalEnvironmentGlue,
        layout: &PhysicalLayout,
    ) -> CodegenResult<PointerValue<'ctx>> {
        let pointer = self.ctx.ptr_type(AddressSpace::default());
        let callback = self.llvm.add_function(
            &format!("{name}_managed_visit"),
            self.ctx.i32_type().fn_type(&[pointer.into(); 2], false),
            Some(Linkage::Internal),
        );
        let builder = self.ctx.create_builder();
        builder.position_at_end(self.ctx.append_basic_block(callback, "entry"));
        let slot = callback.get_nth_param(0).unwrap().into_pointer_value();
        let visitor = callback.get_nth_param(1).unwrap().into_pointer_value();
        let values = ValueEmitter {
            module: self.module,
            target_data: self.target_data,
            ctx: self.ctx,
            llvm: &self.llvm,
            builder: &builder,
            value: callback,
            fault_sink: None,
            node_walk: None,
        };
        for (index, field) in glue.fields.iter().enumerate() {
            let Some(child) = self.managed_visit(&field.ty)? else {
                continue;
            };
            let live = callable::environment_mask_bit(self.ctx, &builder, slot, index as u32)?;
            let visit = self.ctx.append_basic_block(callback, "capture.visit");
            let next = self.ctx.append_basic_block(callback, "capture.next");
            builder
                .build_conditional_branch(live, visit, next)
                .llvm_ctx("test initialized managed capture")?;
            builder.position_at_end(visit);
            let member =
                callable::environment_field(self.ctx, &builder, layout, slot, index as u32)?;
            self.managed_child(&values, child, member, visitor)?;
            builder
                .build_unconditional_branch(next)
                .llvm_ctx("finish managed capture")?;
            builder.position_at_end(next);
        }
        builder
            .build_return(Some(&self.ctx.i32_type().const_zero()))
            .llvm_ctx("finish managed environment")?;
        let bytes = glue
            .fields
            .iter()
            .try_fold(0_u64, |bytes, field| {
                bytes.checked_add(self.module.managed_types.get(&field.ty)?.slot_bytes)
            })
            .ok_or_else(|| CodegenError::FailClosed("managed environment width overflow".into()))?;
        let descriptor = managed_value_descriptor_type(self.ctx, self.target_data);
        let global = self
            .llvm
            .add_global(descriptor, None, &format!("{name}_managed"));
        global.set_linkage(Linkage::Internal);
        global.set_constant(true);
        global.set_initializer(&runtime_abi::managed_value_descriptor::RECORD.constant(
            descriptor,
            &[
                (
                    runtime_abi::managed_value_descriptor::SLOT_BYTES,
                    self.ctx.i64_type().const_int(bytes, false).into(),
                ),
                (
                    runtime_abi::managed_value_descriptor::VISIT,
                    callback.as_global_value().as_pointer_value().into(),
                ),
            ],
        ));
        Ok(global.as_pointer_value())
    }
}

#[cfg(test)]
mod abi_tests {
    use super::super::{c_mirror_mismatch, field_size};
    use super::*;
    use hew_cabi::managed::HewManagedValueDescriptor;
    use inkwell::values::AnyValue;
    use std::mem::{align_of, offset_of, size_of};

    #[test]
    fn managed_value_descriptor_matches_the_cabi_layout() {
        let ctx = Context::create();
        let mirror = managed_value_descriptor_type(&ctx, &host_target_data());
        let fields = [
            (
                offset_of!(HewManagedValueDescriptor, slot_bytes),
                field_size(|descriptor: &HewManagedValueDescriptor| &descriptor.slot_bytes),
            ),
            (
                offset_of!(HewManagedValueDescriptor, visit),
                field_size(|descriptor: &HewManagedValueDescriptor| &descriptor.visit),
            ),
        ];
        assert_eq!(
            c_mirror_mismatch(
                mirror,
                &fields,
                size_of::<HewManagedValueDescriptor>(),
                align_of::<HewManagedValueDescriptor>(),
            ),
            None
        );
        let narrowed = ctx.struct_type(
            &[
                ctx.i32_type().into(),
                ctx.ptr_type(AddressSpace::default()).into(),
            ],
            false,
        );
        assert!(c_mirror_mismatch(
            narrowed,
            &fields,
            size_of::<HewManagedValueDescriptor>(),
            align_of::<HewManagedValueDescriptor>(),
        )
        .is_some());
    }

    fn lower_source(source: &str) -> hew_sir::SemModule {
        let mut parsed = hew_parser::parse(source);
        assert!(
            parsed.errors.is_empty(),
            "parse errors: {:#?}",
            parsed.errors
        );
        hew_compile::attach_prelude_std_modules(&mut parsed.program);
        let mut checker =
            hew_types::Checker::new(hew_types::module_registry::ModuleRegistry::new(Vec::new()));
        let facts = checker.check_program(&parsed.program);
        assert!(facts.errors.is_empty(), "type errors: {:#?}", facts.errors);
        let hir =
            hew_hir::lower_program_host_target(&parsed.program, &facts, &hew_hir::ResolutionCtx);
        assert!(
            hir.diagnostics.is_empty(),
            "HIR errors: {:#?}",
            hir.diagnostics
        );
        let lowered = hew_sir::lower_module(&hir.module, &facts);
        assert!(
            hew_sir::verify_module(&lowered.module).is_empty(),
            "source must produce verified SIR: {:#?}",
            hew_sir::verify_module(&lowered.module)
        );
        lowered.module
    }

    fn emit_ir_for_triple(source: &str, triple: &str, opt_level: OptLevel) -> String {
        let semantic = lower_source(source);
        let inventory = hew_mir::physical::physical_type_inventory(&semantic);
        let target = physical_target_for_inventory(triple, &inventory)
            .expect("target layout")
            .with_stackless_polls();
        let verified =
            hew_mir::lower_physical_module(&semantic, target).expect("physical lowering");
        let dir = tempfile::tempdir().expect("IR output directory");
        let artefacts = emit_physical_object(
            &verified,
            &PhysicalEmitOptions {
                module_name: "managed_dedup_test",
                out_dir: dir.path(),
                target_triple: Some(triple),
                opt_level,
                emit_llvm: true,
                sanitizer: None,
                debug_source: None,
                link_freestanding_wasm: false,
                build_info: None,
                debug_script_dir: None,
            },
        )
        .expect("emit module");
        std::fs::read_to_string(artefacts.ll_path.expect("retained LLVM IR"))
            .expect("read LLVM IR")
            .replace("\r\n", "\n")
    }

    #[test]
    fn unused_managed_types_do_not_emit_eager_budget_value_descriptors() {
        let source = r#"
type Pair {
    first: string;
    second: string;
}

fn make_pair() -> Pair {
    Pair { first: "a", second: "b" }
}

fn main() -> i64 {
    let p = make_pair();
    p.first.len() + p.second.len()
}
"#;
        let triple = native_emission_triple();
        let semantic = lower_source(source);
        let inventory = hew_mir::physical::physical_type_inventory(&semantic);
        let target = physical_target_for_inventory(&triple, &inventory).expect("target layout");
        let verified =
            hew_mir::lower_physical_module(&semantic, target).expect("physical lowering");
        assert!(
            verified.module().managed_types.len() >= 3,
            "expected several managed type rows in inventory"
        );
        let ctx = Context::create();
        let machine =
            crate::llvm::target_machine_for_triple_with_opt_level(&triple, OptLevel::O0).unwrap();
        let llvm = build_module(&ctx, verified.module(), "lazy_budget", &machine).unwrap();
        llvm.verify().unwrap();
        let budget_globals: Vec<String> = llvm
            .get_globals()
            .filter_map(|global| {
                let name = global.get_name().to_string_lossy().into_owned();
                name.starts_with("__hew_budget_value_").then_some(name)
            })
            .collect();
        assert!(
            budget_globals.is_empty(),
            "non-suspending program without budget-layout references should not emit eager __hew_budget_value_* globals: {budget_globals:?}"
        );
    }

    #[test]
    fn identical_types_across_descriptors_reuse_single_clone_and_drop_callbacks() {
        let source = r#"
type Pair {
    left: string;
    right: string;
}

actor Echo {
    receive fn echo(s: string) -> string {
        s
    }
}

fn main() -> i64 {
    var xs: Vec<string> = Vec.new();
    xs.push("hello");
    var ys: HashMap<i64, string> = HashMap.new();
    ys.insert(1, "world");
    var ps: Vec<Pair> = Vec.new();
    ps.push(Pair { left: "a", right: "b" });
    var pm: HashMap<i64, Pair> = HashMap.new();
    pm.insert(2, Pair { left: "c", right: "d" });
    let e = spawn Echo;
    let reply = match e.echo("ping") {
        .Ok(s) => s.len(),
        .Err(_) => 0,
    };
    xs.len() + ys.len() + ps.len() + pm.len() + reply
}
"#;
        let triple = native_emission_triple();
        let semantic = lower_source(source);
        let inventory = hew_mir::physical::physical_type_inventory(&semantic);
        let target = physical_target_for_inventory(&triple, &inventory).expect("target layout");
        let verified =
            hew_mir::lower_physical_module(&semantic, target).expect("physical lowering");
        let ctx = Context::create();
        let machine =
            crate::llvm::target_machine_for_triple_with_opt_level(&triple, OptLevel::O0).unwrap();
        let llvm = build_module(&ctx, verified.module(), "dedup_callbacks", &machine).unwrap();
        llvm.verify().unwrap();

        let ir = llvm.print_to_string().to_string();
        let string_layout = verified
            .module()
            .target
            .layout(&ResolvedTy::String)
            .expect("string layout");
        let string_clone_sym = format!(
            "@hew.val.clone.string.{}.{}.p",
            string_layout.size, string_layout.align
        );
        let string_drop_sym = format!(
            "@hew.val.drop.string.{}.{}.p",
            string_layout.size, string_layout.align
        );
        let string_clone_defs = ir
            .matches(&format!("define internal i32 {string_clone_sym}("))
            .count();
        let string_drop_defs = ir
            .matches(&format!("define internal void {string_drop_sym}("))
            .count();
        assert_eq!(
            string_clone_defs, 1,
            "all string descriptors must share one clone callback"
        );
        assert_eq!(
            string_drop_defs, 1,
            "all string descriptors must share one drop callback"
        );

        // No per-descriptor `_layout_clone` / `_layout_drop` duplicate bodies remain.
        assert!(
            !ir.contains("_layout_clone("),
            "unexpected per-descriptor clone callback in IR"
        );
        assert!(
            !ir.contains("_layout_drop("),
            "unexpected per-descriptor drop callback in IR"
        );

        // Pair is referenced from both Vec<Pair> and HashMap<i64, Pair> and shares one clone + drop.
        let pair_agg_id = verified
            .module()
            .aggregate_glue
            .iter()
            .find(|glue| glue.ty.user_facing().to_string().contains("Pair"))
            .expect("Pair aggregate glue")
            .id
            .0;
        let pair_clone_sym = format!("@hew.val.clone.agg.{pair_agg_id}");
        let pair_drop_sym = format!("@hew.val.drop.agg.{pair_agg_id}");
        assert_eq!(
            ir.matches(&format!("define internal i32 {pair_clone_sym}("))
                .count(),
            1,
            "Pair across Vec and HashMap must share one aggregate clone callback"
        );
        assert_eq!(
            ir.matches(&format!("define internal void {pair_drop_sym}("))
                .count(),
            1,
            "Pair across Vec and HashMap must share one aggregate drop callback"
        );
        assert!(
            ir.matches(&pair_clone_sym).count() >= 3,
            "expected Vec<Pair> and HashMap<i64, Pair> descriptors to reference {pair_clone_sym}"
        );
        assert!(
            ir.matches(&pair_drop_sym).count() >= 3,
            "expected Vec<Pair> and HashMap<i64, Pair> descriptors to reference {pair_drop_sym}"
        );

        // Verify multiple descriptor globals reference the shared string callbacks.
        let string_clone_refs = ir.matches(&string_clone_sym).count();
        let string_drop_refs = ir.matches(&string_drop_sym).count();
        assert!(
            string_clone_refs >= 4,
            "expected Vec, HashMap, and actor reply descriptors to reference {string_clone_sym} (got {string_clone_refs})"
        );
        assert!(
            string_drop_refs >= 4,
            "expected Vec, HashMap, and actor reply descriptors to reference {string_drop_sym} (got {string_drop_refs})"
        );
    }

    #[test]
    fn value_callback_dedup_isolates_distinct_layouts_and_rejects_bad_glue_ids() {
        let source = "fn main() -> i64 { 0 }\n";
        let triple = native_emission_triple();
        let semantic = lower_source(source);
        let inventory = hew_mir::physical::physical_type_inventory(&semantic);
        let target = physical_target_for_inventory(&triple, &inventory).expect("target layout");
        let verified =
            hew_mir::lower_physical_module(&semantic, target).expect("physical lowering");
        let ctx = Context::create();
        let target_data = host_target_data();
        let llvm = ctx.create_module("dedup_guards");

        // Distinct PhysicalLayouts with the same DestroyAction must never alias.
        let layout_a = PhysicalLayout {
            size: 16,
            align: 8,
            repr: PhysicalRepr::Struct(vec![
                PhysicalLayout {
                    size: 8,
                    align: 8,
                    repr: PhysicalRepr::Pointer,
                },
                PhysicalLayout {
                    size: 8,
                    align: 8,
                    repr: PhysicalRepr::Pointer,
                },
            ]),
        };
        let layout_b = PhysicalLayout {
            size: 4,
            align: 4,
            repr: PhysicalRepr::Integer { bits: 32 },
        };
        let fn_a = ensure_value_drop_callback(
            &ctx,
            &target_data,
            &llvm,
            verified.module(),
            &layout_a,
            DestroyAction::Callable,
        )
        .expect("emit callable drop for layout A");
        let fn_b = ensure_value_drop_callback(
            &ctx,
            &target_data,
            &llvm,
            verified.module(),
            &layout_b,
            DestroyAction::Callable,
        )
        .expect("emit callable drop for layout B");
        assert_ne!(
            fn_a.get_name(),
            fn_b.get_name(),
            "distinct layouts must not share a callback symbol"
        );

        // Out-of-bounds glue IDs must fail closed rather than panicking.
        let bad_vec = ensure_value_drop_callback(
            &ctx,
            &target_data,
            &llvm,
            verified.module(),
            &PhysicalLayout {
                size: 8,
                align: 8,
                repr: PhysicalRepr::Pointer,
            },
            DestroyAction::Vector(PhysicalVectorId(999)),
        );
        assert!(bad_vec.is_err(), "unknown vector glue ID must fail closed");

        // A pre-existing non-internal function colliding on the dotted name must fail closed.
        let pointer = ctx.ptr_type(AddressSpace::default());
        let collision = "hew.val.drop.string.8.8.p";
        llvm.add_function(
            collision,
            ctx.void_type().fn_type(&[pointer.into()], false),
            None,
        );
        let err = ensure_value_drop_callback(
            &ctx,
            &target_data,
            &llvm,
            verified.module(),
            &PhysicalLayout {
                size: 8,
                align: 8,
                repr: PhysicalRepr::Pointer,
            },
            DestroyAction::StringRelease,
        );
        assert!(
            err.is_err(),
            "colliding external declaration must fail closed"
        );
    }

    #[test]
    fn runtime_managed_visit_uses_direct_function_pointers_on_native_and_wasm32() {
        let source = r#"
type Holder {
    name: string;
    items: Vec<string>;
}

fn main() -> i64 {
    var xs: Vec<string> = Vec.new();
    xs.push("alpha");
    var m: HashMap<i64, string> = HashMap.new();
    m.insert(1, "beta");
    let h = Holder { name: "gamma", items: xs };
    h.name.len() + h.items.len() + m.len()
}
"#;
        let native = native_emission_triple();
        for triple in [native.as_str(), "wasm32-wasip1"] {
            let semantic = lower_source(source);
            let inventory = hew_mir::physical::physical_type_inventory(&semantic);
            let target = physical_target_for_inventory(triple, &inventory).expect("target layout");
            let verified =
                hew_mir::lower_physical_module(&semantic, target).expect("physical lowering");
            let ctx = Context::create();
            let machine =
                crate::llvm::target_machine_for_triple_with_opt_level(triple, OptLevel::O0)
                    .unwrap();
            let llvm = build_module(&ctx, verified.module(), "direct_visit", &machine).unwrap();
            llvm.verify().unwrap();

            for (ty, row) in &verified.module().managed_types {
                let global_name = format!("__hew_managed_type_{}", row.id.0);
                let global = llvm
                    .get_global(&global_name)
                    .unwrap_or_else(|| panic!("missing {global_name} on {triple}"));
                let global_ir = global.print_to_string().to_string();
                if let Some(runtime) = runtime_managed_visit(ty, &row.shape) {
                    assert!(
                        llvm.get_function(&format!("__hew_managed_visit_{}", row.id.0))
                            .is_none(),
                        "runtime-visited type {ty:?} on {triple} must not emit a forwarding trampoline"
                    );
                    assert!(
                        global_ir.contains(&format!("@{runtime}")),
                        "{global_name} on {triple} must reference @{runtime} directly: {global_ir}"
                    );
                }
            }

            // Holder's compound visit callback should call hew_managed_visit_string and
            // hew_managed_visit_vector directly (not through a trampoline).
            let holder_visit_ir: String = llvm
                .get_functions()
                .filter(|function| {
                    function
                        .get_name()
                        .to_string_lossy()
                        .starts_with("__hew_managed_visit_")
                })
                .map(|function| function.print_to_string().to_string())
                .collect();
            assert!(
                holder_visit_ir.contains("@hew_managed_visit_string("),
                "compound visit on {triple} must call @hew_managed_visit_string directly:\n{holder_visit_ir}"
            );
            assert!(
                holder_visit_ir.contains("@hew_managed_visit_vector("),
                "compound visit on {triple} must call @hew_managed_visit_vector directly:\n{holder_visit_ir}"
            );

            // Verify full emission pipeline succeeds cleanly at both O0 and O2.
            for opt_level in [OptLevel::O0, OptLevel::O2] {
                let ir = emit_ir_for_triple(source, triple, opt_level);
                assert!(
                    !ir.contains("declare external global") && !ir.contains("= external global"),
                    "lazy budget descriptors must not leave undefined external globals on {triple} at {opt_level:?}"
                );
            }
        }
    }
}
