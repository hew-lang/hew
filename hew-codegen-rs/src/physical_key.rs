//! Selected value callbacks execute the exact physical capability selections. They borrow
//! value slots and publish a result only after every selected operation succeeds.

use hew_cabi::hash_policy::{FNV_OFFSET, FNV_PRIME};
use hew_mir::physical::{PhysicalRuntimeCarrier, PhysicalValueCapability, PhysicalValueMethod};
use hew_types::ValueCapability;
use inkwell::types::IntType;

use super::collection_callbacks::{CollectionCallbacks, CollectionProbe};
use super::*;

#[path = "physical_key_walk.rs"]
mod walk;

use walk::{Kept, Nested, Walk};

pub(super) type CallbackTable<'ctx> = BTreeMap<(ResolvedTy, ValueCapability), FunctionValue<'ctx>>;

impl<'ctx> ModuleEmitter<'ctx, '_> {
    pub(super) fn emit_selected_value_callbacks(&self) -> CodegenResult<CallbackTable<'ctx>> {
        let pointer = self.ctx.ptr_type(AddressSpace::default());
        let mut callbacks = BTreeMap::new();
        // Declare the complete selected graph before emitting any body. Symbols
        // encode table order, never a type's display name or a reconstructed plan.
        for (index, (key, selected)) in self.module.value_capabilities.iter().enumerate() {
            let arity = match key.1 {
                ValueCapability::Hash => 3,
                _ => 4,
            };
            let function = self.llvm.add_function(
                &format!("__hew_value_callback_{index}"),
                if selected.is_resumable {
                    pointer.fn_type(&vec![pointer.into(); arity + 1], false)
                } else {
                    self.ctx
                        .i32_type()
                        .fn_type(&vec![pointer.into(); arity], false)
                },
                Some(Linkage::Internal),
            );
            callbacks.insert(key.clone(), function);
        }
        let recursive = self.declare_recursive_operations()?;
        for ((ty, capability), selection) in &self.module.value_capabilities {
            let function = callbacks[&(ty.clone(), *capability)];
            if let Some(forms) = recursive.get(&(ty.clone(), *capability)) {
                self.emit_recursive_entry(function, forms.nested)?;
                SelectedValueEmitter::for_nested(
                    self,
                    &callbacks,
                    &recursive,
                    *forms,
                    *capability,
                )?
                .emit(ty, selection)?;
                SelectedValueEmitter::for_step(
                    self,
                    &callbacks,
                    &recursive,
                    forms.step,
                    *capability,
                )?
                .emit(ty, selection)?;
                continue;
            }
            SelectedValueEmitter::new(
                self,
                &callbacks,
                function,
                *capability,
                selection.is_resumable,
            )?
            .emit(ty, selection)?;
        }
        for function in &self.module.functions {
            for block in &function.blocks {
                let PhysicalTerminator::RuntimeCall { action, .. } = &block.terminator else {
                    continue;
                };
                let (name, recipe) = match &action.carrier {
                    PhysicalRuntimeCarrier::Map {
                        operation: PhysicalMapOp::New,
                        glue,
                    } => {
                        let recipe = self
                            .module
                            .map_glue
                            .get(glue.0 as usize)
                            .filter(|recipe| recipe.id == *glue)
                            .ok_or_else(|| {
                                CodegenError::FailClosed("key descriptor has no map recipe".into())
                            })?;
                        (map_key_descriptor_symbol(*glue), &recipe.key)
                    }
                    PhysicalRuntimeCarrier::Set {
                        operation: PhysicalSetOp::New,
                        glue,
                    } => {
                        let recipe = self
                            .module
                            .set_glue
                            .get(glue.0 as usize)
                            .filter(|recipe| recipe.id == *glue)
                            .ok_or_else(|| {
                                CodegenError::FailClosed("key descriptor has no set recipe".into())
                            })?;
                        (set_key_descriptor_symbol(*glue), &recipe.element)
                    }
                    _ => continue,
                };
                if self.llvm.get_global(&name).is_none() {
                    self.emit_key_descriptor(&name, recipe, &callbacks)?;
                }
            }
        }
        // Actor adapters decode collections even if no source expression
        // constructs one and the program contains no WireCodec terminator.
        let actor_types = self
            .module
            .actors
            .iter()
            .flat_map(|a| &a.handlers)
            .filter_map(|h| h.codec.as_ref())
            .flat_map(|c| c.params.iter().chain(&c.reply))
            .flat_map(|plan| plan.plans.keys());
        let codec_types = self
            .module
            .functions
            .iter()
            .flat_map(|f| &f.blocks)
            .filter_map(|b| match &b.terminator {
                PhysicalTerminator::WireCodec { recipes, .. } => Some(recipes.keys()),
                _ => None,
            })
            .flatten();
        for ty in actor_types.chain(codec_types).collect::<BTreeSet<_>>() {
            let entry = if let Some(glue) = self.module.map_glue.iter().find(|glue| &glue.ty == ty)
            {
                Some((map_key_descriptor_symbol(glue.id), &glue.key))
            } else {
                self.module
                    .set_glue
                    .iter()
                    .find(|glue| &glue.ty == ty)
                    .map(|glue| (set_key_descriptor_symbol(glue.id), &glue.element))
            };
            if let Some((name, recipe)) = entry {
                if self.llvm.get_global(&name).is_none() {
                    self.emit_key_descriptor(&name, recipe, &callbacks)?;
                }
            }
        }
        Ok(callbacks)
    }

    fn emit_key_descriptor(
        &self,
        name: &str,
        recipe: &PhysicalValueRecipe,
        callbacks: &CallbackTable<'ctx>,
    ) -> CodegenResult<()> {
        let hash = callbacks
            .get(&(recipe.ty.clone(), ValueCapability::Hash))
            .ok_or_else(|| {
                CodegenError::FailClosed("demanded collection key lacks selected Hash".into())
            })?;
        let eq = callbacks
            .get(&(recipe.ty.clone(), ValueCapability::Eq))
            .ok_or_else(|| {
                CodegenError::FailClosed("demanded collection key lacks selected Eq".into())
            })?;
        let value = self.value_descriptor(name, recipe)?;
        let pointer = self.ctx.ptr_type(AddressSpace::default());
        let descriptor_ty =
            runtime_abi::map_key_layout::RECORD.llvm_type(self.ctx, self.target_data);
        let descriptor = runtime_abi::map_key_layout::RECORD.constant(
            descriptor_ty,
            &[
                (runtime_abi::map_key_layout::VALUE, value.into()),
                (
                    runtime_abi::map_key_layout::HASH_FN,
                    if self.module.value_capabilities[&(recipe.ty.clone(), ValueCapability::Hash)]
                        .is_resumable
                    {
                        pointer.const_null().into()
                    } else {
                        hash.as_global_value().as_pointer_value().into()
                    },
                ),
                (
                    runtime_abi::map_key_layout::EQ_FN,
                    if self.module.value_capabilities[&(recipe.ty.clone(), ValueCapability::Eq)]
                        .is_resumable
                    {
                        pointer.const_null().into()
                    } else {
                        eq.as_global_value().as_pointer_value().into()
                    },
                ),
            ],
        );
        let global = self.llvm.add_global(descriptor_ty, None, name);
        global.set_linkage(Linkage::Internal);
        global.set_constant(true);
        global.set_initializer(&descriptor);
        Ok(())
    }
}

struct SelectedValueEmitter<'a, 'ctx, 'm> {
    parent: &'a ModuleEmitter<'ctx, 'm>,
    callbacks: &'a CallbackTable<'ctx>,
    builder: Builder<'ctx>,
    function: FunctionValue<'ctx>,
    capability: ValueCapability,
    out: PointerValue<'ctx>,
    fault: PointerValue<'ctx>,
    frame: Option<coro::Frame<'ctx>>,
    allocations: BasicBlock<'ctx>,
    /// A map or set traversal's heap cursor slot and its release symbol. Every
    /// return frees it, so an early verdict or a component fault never leaks it.
    cursor: Option<(PointerValue<'ctx>, &'static str)>,
    nested: Option<Nested<'a, 'ctx>>,
    /// Set while emitting one step of a walk over a recursive type.
    walk: Option<Walk<'a, 'ctx>>,
}

impl<'a, 'ctx, 'm> SelectedValueEmitter<'a, 'ctx, 'm> {
    fn new(
        parent: &'a ModuleEmitter<'ctx, 'm>,
        callbacks: &'a CallbackTable<'ctx>,
        function: FunctionValue<'ctx>,
        capability: ValueCapability,
        resumable: bool,
    ) -> CodegenResult<Self> {
        let output_index = match capability {
            ValueCapability::Hash => 1,
            _ => 2,
        };
        let parameter = |index| {
            function
                .get_nth_param(index)
                .map(BasicValueEnum::into_pointer_value)
                .ok_or_else(|| CodegenError::FailClosed("key callback lacks ABI parameter".into()))
        };
        let entry = parent.ctx.append_basic_block(function, "entry");
        let body = parent.ctx.append_basic_block(function, "body");
        let builder = parent.ctx.create_builder();
        builder.position_at_end(entry);
        builder
            .build_unconditional_branch(body)
            .llvm_ctx("enter key callback")?;
        builder.position_at_end(body);
        let frame = if resumable {
            Some(coro::begin(
                parent.ctx,
                parent.target_data,
                &parent.llvm,
                &builder,
                function,
                parameter(output_index + 2)?,
            )?)
        } else {
            None
        };
        let allocations = builder.get_insert_block().expect("callback body exists");
        Ok(Self {
            parent,
            callbacks,
            builder,
            function,
            capability,
            out: parameter(output_index)?,
            fault: parameter(output_index + 1)?,
            frame,
            allocations,
            cursor: None,
            nested: None,
            walk: None,
        })
    }

    fn emit(mut self, ty: &ResolvedTy, selection: &PhysicalValueCapability) -> CodegenResult<()> {
        self.emit_body(ty, selection)?;
        self.seal_step()
    }

    fn emit_body(
        &mut self,
        ty: &ResolvedTy,
        selection: &PhysicalValueCapability,
    ) -> CodegenResult<()> {
        let lhs = self.parameter(0)?;
        let rhs = if self.capability == ValueCapability::Hash {
            None
        } else {
            Some(self.parameter(1)?)
        };
        match selection.method {
            PhysicalValueMethod::User(id) => self.user(id, lhs, rhs),
            PhysicalValueMethod::Scalar => {
                if self.capability.is_ordering() {
                    return self.scalar_ordering(
                        ty,
                        lhs,
                        rhs.ok_or_else(|| {
                            CodegenError::FailClosed(
                                "ordering callback lacks its right operand".into(),
                            )
                        })?,
                    );
                }
                let left = self.scalar_bits(ty, lhs)?;
                let result = if let Some(rhs) = rhs {
                    self.equal(left, self.scalar_bits(ty, rhs)?)?
                } else {
                    left
                };
                self.finish(result)
            }
            PhysicalValueMethod::Identity => self.identity(ty, lhs, rhs),
            PhysicalValueMethod::ActorIdentity => self.actor_identity(ty, lhs, rhs),
            PhysicalValueMethod::String => self.string(lhs, rhs),
            PhysicalValueMethod::Bytes => self.bytes(lhs, rhs),
            PhysicalValueMethod::Aggregate(id) => {
                let glue = self.values().aggregate_glue(id)?;
                let layout = self.layout(&glue.ty)?;
                self.fields(&layout.repr, &glue.fields, lhs, rhs)
            }
            PhysicalValueMethod::Variant(id) => self.variant(id, lhs, rhs),
            PhysicalValueMethod::Vector(id) => {
                let glue = self.values().vector_glue(id)?;
                self.vector(&glue.element.ty, lhs, rhs)
            }
            PhysicalValueMethod::Map(_) | PhysicalValueMethod::Set(_)
                if self.capability != ValueCapability::Eq =>
            {
                Err(CodegenError::FailClosed(
                    "a map or set has structural equality only".into(),
                ))
            }
            PhysicalValueMethod::Map(id) => {
                let glue = self
                    .parent
                    .module
                    .map_glue
                    .get(id.0 as usize)
                    .filter(|glue| glue.id == id && &glue.ty == ty)
                    .ok_or_else(|| {
                        CodegenError::FailClosed("map equality uses another type's recipe".into())
                    })?;
                let rhs = rhs.ok_or_else(|| {
                    CodegenError::FailClosed("map equality lacks its right operand".into())
                })?;
                self.keyed(&glue.key.ty, Some(&glue.value.ty), lhs, rhs)
            }
            PhysicalValueMethod::Set(id) => {
                let glue = self
                    .parent
                    .module
                    .set_glue
                    .get(id.0 as usize)
                    .filter(|glue| glue.id == id && &glue.ty == ty)
                    .ok_or_else(|| {
                        CodegenError::FailClosed("set equality uses another type's recipe".into())
                    })?;
                let rhs = rhs.ok_or_else(|| {
                    CodegenError::FailClosed("set equality lacks its right operand".into())
                })?;
                self.keyed(&glue.element.ty, None, lhs, rhs)
            }
        }
    }

    fn values(&self) -> ValueEmitter<'_, 'ctx> {
        ValueEmitter {
            module: self.parent.module,
            target_data: self.parent.target_data,
            ctx: self.parent.ctx,
            llvm: &self.parent.llvm,
            builder: &self.builder,
            value: self.function,
            fault_sink: None,
            node_walk: None,
        }
    }

    fn parameter(&self, index: u32) -> CodegenResult<PointerValue<'ctx>> {
        if let Some(walk) = &self.walk {
            return Ok(walk.operands[index as usize]);
        }
        self.function
            .get_nth_param(index)
            .map(BasicValueEnum::into_pointer_value)
            .ok_or_else(|| CodegenError::FailClosed("key callback lacks input parameter".into()))
    }

    fn layout(&self, ty: &ResolvedTy) -> CodegenResult<&'m PhysicalLayout> {
        self.parent.module.target.layout(ty).ok_or_else(|| {
            CodegenError::FailClosed(format!(
                "selected key type `{}` lacks a physical layout",
                ty.user_facing()
            ))
        })
    }

    fn load(
        &self,
        ty: BasicTypeEnum<'ctx>,
        source: PointerValue<'ctx>,
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        self.builder
            .build_load(ty, source, "key.load")
            .llvm_ctx("load borrowed key slot")
    }

    fn handle(&self, source: PointerValue<'ctx>) -> CodegenResult<PointerValue<'ctx>> {
        Ok(self
            .load(
                self.parent.ctx.ptr_type(AddressSpace::default()).into(),
                source,
            )?
            .into_pointer_value())
    }

    fn block(&self, name: &str) -> BasicBlock<'ctx> {
        self.parent.ctx.append_basic_block(self.function, name)
    }

    fn jump(&self, dest: BasicBlock<'ctx>) -> CodegenResult<()> {
        self.builder
            .build_unconditional_branch(dest)
            .llvm_ctx("advance key callback")?;
        Ok(())
    }

    fn branch(
        &self,
        test: IntValue<'ctx>,
        yes: BasicBlock<'ctx>,
        no: BasicBlock<'ctx>,
    ) -> CodegenResult<()> {
        self.builder
            .build_conditional_branch(test, yes, no)
            .llvm_ctx("branch in key callback")?;
        Ok(())
    }

    fn equal(&self, lhs: IntValue<'ctx>, rhs: IntValue<'ctx>) -> CodegenResult<IntValue<'ctx>> {
        self.builder
            .build_int_compare(IntPredicate::EQ, lhs, rhs, "key.equal")
            .llvm_ctx("compare key values")
    }

    fn truth(&self, value: IntValue<'ctx>) -> CodegenResult<IntValue<'ctx>> {
        self.builder
            .build_int_compare(
                IntPredicate::NE,
                value,
                value.get_type().const_zero(),
                "key.truth",
            )
            .llvm_ctx("normalize key equality")
    }

    fn call(
        &self,
        function: FunctionValue<'ctx>,
        args: &[BasicMetadataValueEnum<'ctx>],
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        self.builder
            .build_call(function, args, "key.call")
            .llvm_ctx("call key operation")?
            .try_as_basic_value()
            .basic()
            .ok_or_else(|| CodegenError::FailClosed("key operation returned void".into()))
    }

    fn runtime(
        &self,
        symbol: &str,
        ty: FunctionType<'ctx>,
        args: &[BasicMetadataValueEnum<'ctx>],
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        self.call(
            get_or_declare_external(&self.parent.llvm, symbol, ty)?,
            args,
        )
    }

    fn scratch(&self, ty: BasicTypeEnum<'ctx>, name: &str) -> CodegenResult<PointerValue<'ctx>> {
        let builder = self.parent.ctx.create_builder();
        if let Some(end) = self.allocations.get_terminator() {
            builder.position_before(&end);
        } else {
            builder.position_at_end(self.allocations);
        }
        builder
            .build_alloca(ty, name)
            .llvm_ctx("allocate callback scratch in its frame")
    }

    fn return_status(&self, status: IntValue<'ctx>) -> CodegenResult<()> {
        if let Some((slot, release)) = self.cursor {
            let pointer = self.parent.ctx.ptr_type(AddressSpace::default());
            let cursor = self.load(pointer.into(), slot)?;
            let release = get_or_declare_external(
                &self.parent.llvm,
                release,
                self.parent
                    .ctx
                    .void_type()
                    .fn_type(&[pointer.into()], false),
            )?;
            self.builder
                .build_call(release, &[cursor.into()], "")
                .llvm_ctx("release keyed equality cursor")?;
        }
        if let Some(frame) = &self.frame {
            let pointer = self.parent.ctx.ptr_type(AddressSpace::default());
            let finish = get_or_declare_external(
                &self.parent.llvm,
                "hew_coro_state_finish",
                self.parent
                    .ctx
                    .i32_type()
                    .fn_type(&[pointer.into(), self.parent.ctx.i32_type().into()], false),
            )?;
            self.builder
                .build_call(finish, &[frame.state.into(), status.into()], "")
                .llvm_ctx("publish selected callback outcome")?;
            self.jump(frame.finish)
        } else {
            self.builder
                .build_return(Some(&status))
                .llvm_ctx("return selected callback status")?;
            Ok(())
        }
    }

    fn invoke_selected(
        &self,
        function: FunctionValue<'ctx>,
        resumable: bool,
        args: &[BasicMetadataValueEnum<'ctx>],
    ) -> CodegenResult<IntValue<'ctx>> {
        if resumable {
            let frame = self.frame.as_ref().ok_or_else(|| {
                CodegenError::FailClosed("suspending value callback lacks its parent frame".into())
            })?;
            suspend::invoke_child(
                self.parent.ctx,
                &self.parent.llvm,
                &self.builder,
                self.function,
                frame,
                function,
                args,
            )
        } else {
            Ok(self.call(function, args)?.into_int_value())
        }
    }

    fn finish(&self, value: IntValue<'ctx>) -> CodegenResult<()> {
        let value = if self.capability != ValueCapability::Hash {
            let result = if self.walk.is_some() {
                self.parent.ctx.i64_type()
            } else {
                self.parent.ctx.i8_type()
            };
            self.builder
                .build_int_z_extend(self.truth(value)?, result, "key.bool")
                .llvm_ctx("store C boolean key result")?
        } else {
            value
        };
        self.builder
            .build_store(self.out, value)
            .llvm_ctx("publish successful key result")?;
        self.builder
            .build_store(
                self.fault,
                self.parent
                    .ctx
                    .ptr_type(AddressSpace::default())
                    .const_null(),
            )
            .llvm_ctx("clear successful key fault")?;
        self.return_status(self.parent.ctx.i32_type().const_zero())
    }

    fn status(&self, status: IntValue<'ctx>) -> CodegenResult<()> {
        let success = self.block("key.success");
        let failed = self.block("key.failed");
        self.branch(
            self.equal(status, status.get_type().const_zero())?,
            success,
            failed,
        )?;
        self.builder.position_at_end(failed);
        // The callee wrote the opaque fault directly. Preserve its exact status,
        // do not read its result storage, and leave our caller's output untouched.
        self.return_status(status)?;
        self.builder.position_at_end(success);
        Ok(())
    }

    fn continue_equal(&self, equal: IntValue<'ctx>) -> CodegenResult<()> {
        let next = self.block("key.equal.next");
        let unequal = self.block("key.unequal");
        self.branch(self.truth(equal)?, next, unequal)?;
        self.builder.position_at_end(unequal);
        self.finish(self.parent.ctx.bool_type().const_zero())?;
        self.builder.position_at_end(next);
        Ok(())
    }

    fn component(
        &self,
        ty: &ResolvedTy,
        lhs: PointerValue<'ctx>,
        rhs: Option<PointerValue<'ctx>>,
    ) -> CodegenResult<IntValue<'ctx>> {
        self.component_as(self.capability, ty, lhs, rhs)
    }

    fn component_as(
        &self,
        capability: ValueCapability,
        ty: &ResolvedTy,
        lhs: PointerValue<'ctx>,
        rhs: Option<PointerValue<'ctx>>,
    ) -> CodegenResult<IntValue<'ctx>> {
        if let Some(answer) = self.enter_component(capability, ty, lhs, rhs)? {
            return Ok(answer);
        }
        let selected = self
            .callbacks
            .get(&(ty.clone(), capability))
            .copied()
            .ok_or_else(|| {
                CodegenError::FailClosed(format!(
                    "selected {:?} component `{}` has no callback",
                    capability,
                    ty.user_facing()
                ))
            })?;
        let result_ty = self.result_type_for(capability);
        let output = self.scratch(result_ty.into(), "key.component.result")?;
        let mut args = vec![lhs.into()];
        if let Some(rhs) = rhs {
            args.push(rhs.into());
        }
        args.push(output.into());
        args.push(self.fault.into());
        let status = if let Some(status) = self.nest_component(capability, ty, &args)? {
            status
        } else {
            let resumable =
                self.parent.module.value_capabilities[&(ty.clone(), capability)].is_resumable;
            self.invoke_selected(selected, resumable, &args)?
        };
        self.status(status)?;
        Ok(self.load(result_ty.into(), output)?.into_int_value())
    }

    fn result_type_for(&self, capability: ValueCapability) -> IntType<'ctx> {
        match capability {
            ValueCapability::Hash => self.parent.ctx.i64_type(),
            _ => self.parent.ctx.i8_type(),
        }
    }

    fn user(
        &self,
        id: CallableId,
        lhs: PointerValue<'ctx>,
        rhs: Option<PointerValue<'ctx>>,
    ) -> CodegenResult<()> {
        let callable = callable(self.parent.module, id)?;
        let functions = if callable.is_resumable {
            &self.parent.ramps
        } else {
            &self.parent.functions
        };
        let selected = functions.get(&id).copied().ok_or_else(|| {
            CodegenError::FailClosed("selected user key method has no LLVM declaration".into())
        })?;
        let inputs = if let Some(rhs) = rhs {
            vec![lhs, rhs]
        } else {
            vec![lhs]
        };
        if inputs.len() != callable.params.len() {
            return Err(CodegenError::FailClosed(
                "selected user key method has incorrect arity".into(),
            ));
        }
        let mut args = inputs
            .into_iter()
            .zip(&callable.params)
            .map(|(slot, param)| match param.carrier {
                ParamCarrier::Indirect => Ok(slot.into()),
                ParamCarrier::Direct => self
                    .load(
                        llvm_type(self.parent.ctx, &self.parent.layout(&param.ty)?.repr)?,
                        slot,
                    )
                    .map(Into::into),
            })
            .collect::<CodegenResult<Vec<BasicMetadataValueEnum<'ctx>>>>()?;
        let result = self
            .parent
            .callable_return_layout(callable)?
            .ok_or_else(|| {
                CodegenError::FailClosed("selected user key method has no result layout".into())
            })?;
        let result_ty = llvm_type(self.parent.ctx, &result.repr)?;
        let output = self.scratch(result_ty, "key.user.result")?;
        args.push(output.into());
        args.push(self.fault.into());
        self.status(self.invoke_selected(selected, callable.is_resumable, &args)?)?;
        self.finish(self.load(result_ty, output)?.into_int_value())
    }

    fn scalar_bits(
        &self,
        ty: &ResolvedTy,
        slot: PointerValue<'ctx>,
    ) -> CodegenResult<IntValue<'ctx>> {
        let ctx = self.parent.ctx;
        if *ty == ResolvedTy::Unit {
            return Ok(ctx.i64_type().const_zero());
        }
        let layout = self.layout(ty)?;
        let loaded = self.load(llvm_type(ctx, &layout.repr)?, slot)?;
        let bits = match loaded {
            BasicValueEnum::IntValue(value) if *ty == ResolvedTy::Bool => self.truth(value)?,
            BasicValueEnum::IntValue(value) => value,
            BasicValueEnum::FloatValue(value) => {
                // Key equality is total and bitwise, including signed zero and
                // NaN payloads. Hash consumes those same bits at every depth.
                let int_ty = match layout.repr {
                    PhysicalRepr::Float { bits: 32 } => ctx.i32_type(),
                    PhysicalRepr::Float { bits: 64 } => ctx.i64_type(),
                    _ => {
                        return Err(CodegenError::FailClosed(
                            "key scalar has unsupported float layout".into(),
                        ))
                    }
                };
                self.builder
                    .build_bit_cast(value, int_ty, "key.float.bits")
                    .llvm_ctx("read exact floating key bits")?
                    .into_int_value()
            }
            _ => {
                return Err(CodegenError::FailClosed(
                    "selected scalar key has a non-scalar layout".into(),
                ))
            }
        };
        self.builder
            .build_int_z_extend_or_bit_cast(bits, ctx.i64_type(), "key.bits")
            .llvm_ctx("widen key scalar bits")
    }

    fn scalar_ordering(
        &self,
        ty: &ResolvedTy,
        lhs: PointerValue<'ctx>,
        rhs: PointerValue<'ctx>,
    ) -> CodegenResult<()> {
        let ctx = self.parent.ctx;
        if *ty == ResolvedTy::Unit {
            return self.finish(ctx.bool_type().const_int(
                u64::from(matches!(
                    self.capability,
                    ValueCapability::LessEqual | ValueCapability::GreaterEqual
                )),
                false,
            ));
        }
        let repr = llvm_type(ctx, &self.layout(ty)?.repr)?;
        let left = self.load(repr, lhs)?;
        let right = self.load(repr, rhs)?;
        let result = match (left, right) {
            (BasicValueEnum::FloatValue(left), BasicValueEnum::FloatValue(right)) => {
                let predicate = match self.capability {
                    ValueCapability::Less => FloatPredicate::OLT,
                    ValueCapability::LessEqual => FloatPredicate::OLE,
                    ValueCapability::Greater => FloatPredicate::OGT,
                    ValueCapability::GreaterEqual => FloatPredicate::OGE,
                    _ => unreachable!(),
                };
                self.builder
                    .build_float_compare(predicate, left, right, "value.order")
                    .llvm_ctx("compare ordered floating values")?
            }
            (BasicValueEnum::IntValue(left), BasicValueEnum::IntValue(right)) => {
                let signed = matches!(
                    ty,
                    ResolvedTy::I8
                        | ResolvedTy::I16
                        | ResolvedTy::I32
                        | ResolvedTy::I64
                        | ResolvedTy::Isize
                        | ResolvedTy::Duration
                );
                let predicate = match (self.capability, signed) {
                    (ValueCapability::Less, true) => IntPredicate::SLT,
                    (ValueCapability::LessEqual, true) => IntPredicate::SLE,
                    (ValueCapability::Greater, true) => IntPredicate::SGT,
                    (ValueCapability::GreaterEqual, true) => IntPredicate::SGE,
                    (ValueCapability::Less, false) => IntPredicate::ULT,
                    (ValueCapability::LessEqual, false) => IntPredicate::ULE,
                    (ValueCapability::Greater, false) => IntPredicate::UGT,
                    (ValueCapability::GreaterEqual, false) => IntPredicate::UGE,
                    _ => unreachable!(),
                };
                self.builder
                    .build_int_compare(predicate, left, right, "value.order")
                    .llvm_ctx("compare ordered integer values")?
            }
            _ => {
                return Err(CodegenError::FailClosed(
                    "ordered scalar has incompatible physical operands".into(),
                ))
            }
        };
        self.finish(result)
    }

    /// Equal carriers have equal words; the hash mixes each 64-bit word.
    fn identity(
        &self,
        ty: &ResolvedTy,
        lhs: PointerValue<'ctx>,
        rhs: Option<PointerValue<'ctx>>,
    ) -> CodegenResult<()> {
        let ctx = self.parent.ctx;
        let size = self.layout(ty)?.size;
        if size == 0 || size % 8 != 0 {
            return Err(CodegenError::FailClosed(
                "identity carrier is not whole 64-bit words".into(),
            ));
        }
        let words = u32::try_from(size / 8)
            .map_err(|_| CodegenError::FailClosed("identity carrier exceeds u32 words".into()))?;
        let word_ty = ctx.i64_type().array_type(words);
        let word = |source: PointerValue<'ctx>, index: u32| -> CodegenResult<IntValue<'ctx>> {
            let value = self.load(word_ty.into(), source)?.into_array_value();
            Ok(self
                .builder
                .build_extract_value(value, index, "key.identity.word")
                .llvm_ctx("read identity word")?
                .into_int_value())
        };
        if let Some(rhs) = rhs {
            let mut equal = ctx.bool_type().const_int(1, false);
            for index in 0..words {
                let same = self.equal(word(lhs, index)?, word(rhs, index)?)?;
                equal = self
                    .builder
                    .build_and(equal, same, "key.identity.equal")
                    .llvm_ctx("join identity words")?;
            }
            return self.finish(equal);
        }
        let mut state = ctx.i64_type().const_int(FNV_OFFSET, false);
        for index in 0..words {
            state = self.mix(state, word(lhs, index)?)?;
        }
        self.finish(state)
    }

    /// Compare two actor references the way `is` does: by handle identity,
    /// through the runtime that knows roles, occupants and imported actors.
    fn actor_identity(
        &self,
        ty: &ResolvedTy,
        lhs: PointerValue<'ctx>,
        rhs: Option<PointerValue<'ctx>>,
    ) -> CodegenResult<()> {
        let rhs = rhs.ok_or_else(|| {
            CodegenError::FailClosed("actor references are compared, never hashed".into())
        })?;
        let ctx = self.parent.ctx;
        let word = match self.layout(ty)?.size {
            8 => ctx.i64_type(),
            4 => ctx.i32_type(),
            _ => {
                return Err(CodegenError::FailClosed(
                    "an actor reference is one handle word".into(),
                ))
            }
        };
        let left = self.load(word.into(), lhs)?;
        let right = self.load(word.into(), rhs)?;
        let status = self
            .runtime(
                "hew_actor_handle_identical",
                ctx.i32_type().fn_type(&[word.into(), word.into()], false),
                &[left.into(), right.into()],
            )?
            .into_int_value();
        self.finish(status)
    }

    fn string(
        &self,
        lhs: PointerValue<'ctx>,
        rhs: Option<PointerValue<'ctx>>,
    ) -> CodegenResult<()> {
        let ctx = self.parent.ctx;
        let ptr = ctx.ptr_type(AddressSpace::default());
        let lhs = self.handle(lhs)?;
        if self.capability.is_ordering() {
            let rhs = self.handle(rhs.ok_or_else(|| {
                CodegenError::FailClosed("string ordering lacks its right operand".into())
            })?)?;
            let ordering = self
                .runtime(
                    "hew_string_compare",
                    ctx.i32_type().fn_type(&[ptr.into(), ptr.into()], false),
                    &[lhs.into(), rhs.into()],
                )?
                .into_int_value();
            let predicate = match self.capability {
                ValueCapability::Less => IntPredicate::SLT,
                ValueCapability::LessEqual => IntPredicate::SLE,
                ValueCapability::Greater => IntPredicate::SGT,
                ValueCapability::GreaterEqual => IntPredicate::SGE,
                _ => unreachable!(),
            };
            let result = self
                .builder
                .build_int_compare(
                    predicate,
                    ordering,
                    ctx.i32_type().const_zero(),
                    "value.order",
                )
                .llvm_ctx("compare string ordering result")?;
            return self.finish(result);
        }
        let value = if let Some(rhs) = rhs {
            self.runtime(
                "hew_string_equals",
                ctx.i32_type().fn_type(&[ptr.into(), ptr.into()], false),
                &[lhs.into(), self.handle(rhs)?.into()],
            )?
        } else {
            self.runtime(
                "hew_string_hash_fnv1a",
                ctx.i64_type().fn_type(&[ptr.into()], false),
                &[lhs.into()],
            )?
        };
        self.finish(value.into_int_value())
    }

    fn bytes(&self, lhs: PointerValue<'ctx>, rhs: Option<PointerValue<'ctx>>) -> CodegenResult<()> {
        let ctx = self.parent.ctx;
        let bytes_ty = llvm_type(ctx, &self.layout(&ResolvedTy::Bytes)?.repr)?.into_struct_type();
        let left = self.load(bytes_ty.into(), lhs)?.into_struct_value();
        let extract = |value, index| {
            self.builder
                .build_extract_value(value, index, "key.bytes.part")
                .llvm_ctx("read active byte region")
        };
        let data = extract(left, runtime_abi::bytes_triple::PTR)?.into_pointer_value();
        let offset = extract(left, runtime_abi::bytes_triple::OFFSET)?.into_int_value();
        let length = extract(left, runtime_abi::bytes_triple::LEN)?.into_int_value();
        if let Some(rhs) = rhs {
            let right = self.load(bytes_ty.into(), rhs)?.into_struct_value();
            let ptr = ctx.ptr_type(AddressSpace::default());
            let word = ctx.i32_type();
            let value = self.runtime(
                "hew_bytes_eq",
                ctx.bool_type().fn_type(
                    &[
                        ptr.into(),
                        word.into(),
                        word.into(),
                        ptr.into(),
                        word.into(),
                        word.into(),
                    ],
                    false,
                ),
                &[
                    data.into(),
                    offset.into(),
                    length.into(),
                    extract(right, runtime_abi::bytes_triple::PTR)?.into(),
                    extract(right, runtime_abi::bytes_triple::OFFSET)?.into(),
                    extract(right, runtime_abi::bytes_triple::LEN)?.into(),
                ],
            )?;
            return self.finish(value.into_int_value());
        }
        // Widen before adding: offset+index is an address, not wrapping u32
        // owner metadata. Empty regions never form or dereference a data pointer.
        let target = self.parent.target_data;
        let size = ctx.ptr_sized_int_type(target, None);
        let offset = self
            .builder
            .build_int_z_extend_or_bit_cast(offset, size, "key.bytes.offset")
            .llvm_ctx("widen bytes offset")?;
        let length = self
            .builder
            .build_int_z_extend_or_bit_cast(length, size, "key.bytes.length")
            .llvm_ctx("widen bytes length")?;
        let index = self
            .values()
            .entry_scratch(size.into(), "key.bytes.index")?;
        let hash = self
            .values()
            .entry_scratch(ctx.i64_type().into(), "key.bytes.hash")?;
        self.builder
            .build_store(index, size.const_zero())
            .llvm_ctx("initialize byte cursor")?;
        self.builder
            .build_store(hash, ctx.i64_type().const_int(FNV_OFFSET, false))
            .llvm_ctx("initialize byte hash")?;
        let check = self.block("key.bytes.check");
        let body = self.block("key.bytes.byte");
        let done = self.block("key.bytes.done");
        self.jump(check)?;
        self.builder.position_at_end(check);
        let i = self.load(size.into(), index)?.into_int_value();
        let more = self
            .builder
            .build_int_compare(IntPredicate::ULT, i, length, "key.bytes.more")
            .llvm_ctx("check byte cursor")?;
        self.branch(more, body, done)?;
        self.builder.position_at_end(body);
        let address_index = self
            .builder
            .build_int_add(offset, i, "key.bytes.address.index")
            .llvm_ctx("address active byte")?;
        // SAFETY: the loop bounds stay inside the checked live Bytes region.
        let address = unsafe {
            self.builder.build_in_bounds_gep(
                ctx.i8_type(),
                data,
                &[address_index],
                "key.bytes.address",
            )
        }
        .llvm_ctx("address byte")?;
        let byte = self.load(ctx.i8_type().into(), address)?.into_int_value();
        let byte = self
            .builder
            .build_int_z_extend(byte, ctx.i64_type(), "key.byte.bits")
            .llvm_ctx("widen byte")?;
        let mixed = self.mix(
            self.load(ctx.i64_type().into(), hash)?.into_int_value(),
            byte,
        )?;
        self.builder
            .build_store(hash, mixed)
            .llvm_ctx("accumulate byte hash")?;
        let next = self
            .builder
            .build_int_add(i, size.const_int(1, false), "key.bytes.next")
            .llvm_ctx("advance byte cursor")?;
        self.builder
            .build_store(index, next)
            .llvm_ctx("store byte cursor")?;
        self.jump(check)?;
        self.builder.position_at_end(done);
        self.finish(self.load(ctx.i64_type().into(), hash)?.into_int_value())
    }

    fn mix(
        &self,
        state: IntValue<'ctx>,
        component: IntValue<'ctx>,
    ) -> CodegenResult<IntValue<'ctx>> {
        let bits = self
            .builder
            .build_xor(state, component, "key.hash.xor")
            .llvm_ctx("combine selected component hash")?;
        self.builder
            .build_int_mul(
                bits,
                self.parent.ctx.i64_type().const_int(FNV_PRIME, false),
                "key.hash.mix",
            )
            .llvm_ctx("mix selected component hash")
    }

    fn fields(
        &self,
        repr: &PhysicalRepr,
        fields: &[PhysicalValueRecipe],
        lhs: PointerValue<'ctx>,
        rhs: Option<PointerValue<'ctx>>,
    ) -> CodegenResult<()> {
        let offset = self.parent.ctx.i64_type().const_int(FNV_OFFSET, false);
        self.fields_from(repr, fields, lhs, rhs, offset)
    }

    /// Compare or hash `fields` in order. A hash starts from `seed`, so a
    /// variant payload continues the state its tag began.
    fn fields_from(
        &self,
        repr: &PhysicalRepr,
        fields: &[PhysicalValueRecipe],
        lhs: PointerValue<'ctx>,
        rhs: Option<PointerValue<'ctx>>,
        seed: IntValue<'ctx>,
    ) -> CodegenResult<()> {
        if self.capability.is_ordering() {
            return self.ordering_fields(
                repr,
                fields,
                lhs,
                rhs.ok_or_else(|| {
                    CodegenError::FailClosed("aggregate ordering lacks its right operand".into())
                })?,
            );
        }
        if fields.is_empty() {
            return self.finish(if rhs.is_some() {
                self.parent.ctx.bool_type().const_int(1, false)
            } else {
                seed
            });
        }
        let structure = llvm_type(self.parent.ctx, repr)?.into_struct_type();
        let mut state = seed;
        let resumes = self.frame.is_some() || self.walk.is_some();
        let hash = if resumes && self.capability == ValueCapability::Hash {
            let slot = self.kept_word(Kept::Hash, "key.fields.hash")?;
            self.builder
                .build_store(slot, state)
                .llvm_ctx("initialize field hash")?;
            Some(slot)
        } else {
            None
        };
        for (index, field) in fields.iter().enumerate() {
            let index = u32::try_from(index).map_err(|_| {
                CodegenError::FailClosed("key field index exceeds LLVM range".into())
            })?;
            let left = self
                .builder
                .build_struct_gep(structure, lhs, index, "key.field.left")
                .llvm_ctx("address semantic key field")?;
            let right = rhs
                .map(|rhs| {
                    self.builder
                        .build_struct_gep(structure, rhs, index, "key.field.right")
                        .llvm_ctx("address semantic key field")
                })
                .transpose()?;
            let value = self.component(&field.ty, left, right)?;
            if self.capability == ValueCapability::Hash {
                if let Some(hash) = hash {
                    state = self.load(state.get_type().into(), hash)?.into_int_value();
                }
                state = self.mix(state, value)?;
                if let Some(hash) = hash {
                    self.builder
                        .build_store(hash, state)
                        .llvm_ctx("retain field hash")?;
                }
            } else {
                self.continue_equal(value)?;
            }
        }
        self.finish(if rhs.is_some() {
            self.parent.ctx.bool_type().const_int(1, false)
        } else {
            state
        })
    }

    fn ordering_fields(
        &self,
        repr: &PhysicalRepr,
        fields: &[PhysicalValueRecipe],
        lhs: PointerValue<'ctx>,
        rhs: PointerValue<'ctx>,
    ) -> CodegenResult<()> {
        let ctx = self.parent.ctx;
        let structure = llvm_type(ctx, repr)?.into_struct_type();
        for (index, field) in fields.iter().enumerate() {
            let index = u32::try_from(index).map_err(|_| {
                CodegenError::FailClosed("ordered field index exceeds LLVM range".into())
            })?;
            let left = self
                .builder
                .build_struct_gep(structure, lhs, index, "order.field.left")
                .llvm_ctx("address ordered left field")?;
            let right = self
                .builder
                .build_struct_gep(structure, rhs, index, "order.field.right")
                .llvm_ctx("address ordered right field")?;

            let less = self.component_as(ValueCapability::Less, &field.ty, left, Some(right))?;
            let check_greater = self.block("order.field.check.greater");
            let left_decides = self.block("order.field.left.decides");
            self.branch(self.truth(less)?, left_decides, check_greater)?;
            self.builder.position_at_end(left_decides);
            self.finish(ctx.bool_type().const_int(
                u64::from(matches!(
                    self.capability,
                    ValueCapability::Less | ValueCapability::LessEqual
                )),
                false,
            ))?;

            self.builder.position_at_end(check_greater);
            let greater =
                self.component_as(ValueCapability::Greater, &field.ty, left, Some(right))?;
            let check_equal = self.block("order.field.check.equal");
            let right_decides = self.block("order.field.right.decides");
            self.branch(self.truth(greater)?, right_decides, check_equal)?;
            self.builder.position_at_end(right_decides);
            self.finish(ctx.bool_type().const_int(
                u64::from(matches!(
                    self.capability,
                    ValueCapability::Greater | ValueCapability::GreaterEqual
                )),
                false,
            ))?;

            self.builder.position_at_end(check_equal);
            let comparable =
                self.component_as(ValueCapability::LessEqual, &field.ty, left, Some(right))?;
            let next = self.block("order.field.next");
            let unordered = self.block("order.field.unordered");
            self.branch(self.truth(comparable)?, next, unordered)?;
            self.builder.position_at_end(unordered);
            self.finish(ctx.bool_type().const_zero())?;
            self.builder.position_at_end(next);
        }
        self.finish(ctx.bool_type().const_int(
            u64::from(matches!(
                self.capability,
                ValueCapability::LessEqual | ValueCapability::GreaterEqual
            )),
            false,
        ))
    }

    /// Equality, ordering and hashing of a variant start from its tag. A hash
    /// mixes the tag widened to 64 bits into the FNV offset, then the active
    /// variant's payload fields in order. For a fieldless enum that is one
    /// xor and one multiply: the odd FNV prime makes it a bijection on every
    /// power-of-two width, so distinct tags take distinct home slots in any
    /// table with at least as many slots as the enum has variants.
    fn variant(
        &self,
        id: PhysicalVariantId,
        lhs: PointerValue<'ctx>,
        rhs: Option<PointerValue<'ctx>>,
    ) -> CodegenResult<()> {
        let values = self.values();
        let glue = values.variant_glue(id)?;
        let layout = values.variant_layout(&glue.ty)?;
        if layout.is_indirect {
            return Err(CodegenError::FailClosed(
                "indirect variant key operations are outside checker admission".into(),
            ));
        }
        if layout.variants.len() != glue.variants.len() {
            return Err(CodegenError::FailClosed(
                "variant recipe and layout disagree on the variant count".into(),
            ));
        }
        let object_ty = llvm_type(self.parent.ctx, &layout.object.repr)?.into_struct_type();
        let tag_ty = object_ty
            .get_field_type_at_index(0)
            .ok_or_else(|| CodegenError::FailClosed("variant key has no tag".into()))?;
        let left_tag = self
            .builder
            .build_struct_gep(object_ty, lhs, 0, "key.variant.left.tag")
            .llvm_ctx("address variant tag")?;
        let tag = self.load(tag_ty, left_tag)?.into_int_value();
        // A fieldless enum is decided by its tag alone: no payload dispatch.
        let fieldless = !glue.variants.is_empty()
            && glue
                .variants
                .iter()
                .all(|variant| variant.fields.is_empty());
        let seed = if let Some(rhs) = rhs {
            let right_tag = self
                .builder
                .build_struct_gep(object_ty, rhs, 0, "key.variant.right.tag")
                .llvm_ctx("address variant tag")?;
            let right_tag = self.load(tag_ty, right_tag)?.into_int_value();
            if self.capability.is_ordering() {
                self.variant_tag_order(tag, right_tag)?;
            } else if fieldless {
                return self.finish(self.equal(tag, right_tag)?);
            } else {
                self.continue_equal(self.equal(tag, right_tag)?)?;
            }
            self.parent.ctx.i64_type().const_zero()
        } else {
            let wide = self
                .builder
                .build_int_z_extend_or_bit_cast(tag, self.parent.ctx.i64_type(), "key.variant.tag")
                .llvm_ctx("widen variant tag")?;
            self.mix(
                self.parent.ctx.i64_type().const_int(FNV_OFFSET, false),
                wide,
            )?
        };
        if fieldless {
            // Equal tags, or a hash already complete.
            return self.fields_from(&layout.variants[0].repr, &[], lhs, rhs, seed);
        }
        let invalid = self.block("key.variant.invalid");
        let cases = glue
            .variants
            .iter()
            .enumerate()
            .map(|(index, _)| {
                (
                    tag.get_type().const_int(index as u64, false),
                    self.block("key.variant.case"),
                )
            })
            .collect::<Vec<_>>();
        self.builder
            .build_switch(tag, invalid, &cases)
            .llvm_ctx("dispatch selected variant operation")?;
        for (index, (_, block)) in cases.iter().enumerate() {
            self.builder.position_at_end(*block);
            self.fields_from(
                &layout.variants[index].repr,
                &glue.variants[index].fields,
                self.in_prelude(|| values.variant_payload_ptr(lhs, layout))?,
                rhs.map(|rhs| self.in_prelude(|| values.variant_payload_ptr(rhs, layout)))
                    .transpose()?,
                seed,
            )?;
        }
        self.builder.position_at_end(invalid);
        values.emit_invalid_variant_tag()
    }

    /// Decide an ordering by unequal tags; fall through when they are equal.
    fn variant_tag_order(
        &self,
        tag: IntValue<'ctx>,
        right_tag: IntValue<'ctx>,
    ) -> CodegenResult<()> {
        let less = self
            .builder
            .build_int_compare(IntPredicate::ULT, tag, right_tag, "order.variant.less")
            .llvm_ctx("compare variant tags")?;
        let check_greater = self.block("order.variant.check.greater");
        let left_decides = self.block("order.variant.left.decides");
        self.branch(less, left_decides, check_greater)?;
        self.builder.position_at_end(left_decides);
        self.finish(self.parent.ctx.bool_type().const_int(
            u64::from(matches!(
                self.capability,
                ValueCapability::Less | ValueCapability::LessEqual
            )),
            false,
        ))?;
        self.builder.position_at_end(check_greater);
        let greater = self
            .builder
            .build_int_compare(IntPredicate::UGT, tag, right_tag, "order.variant.greater")
            .llvm_ctx("compare variant tags")?;
        let equal = self.block("order.variant.equal");
        let right_decides = self.block("order.variant.right.decides");
        self.branch(greater, right_decides, equal)?;
        self.builder.position_at_end(right_decides);
        self.finish(self.parent.ctx.bool_type().const_int(
            u64::from(matches!(
                self.capability,
                ValueCapability::Greater | ValueCapability::GreaterEqual
            )),
            false,
        ))?;
        self.builder.position_at_end(equal);
        Ok(())
    }

    fn length(&self, symbol: &str, handle: PointerValue<'ctx>) -> CodegenResult<IntValue<'ctx>> {
        let ptr = self.parent.ctx.ptr_type(AddressSpace::default());
        Ok(self
            .runtime(
                symbol,
                self.parent.ctx.i64_type().fn_type(&[ptr.into()], false),
                &[handle.into()],
            )?
            .into_int_value())
    }

    fn vector(
        &self,
        element: &ResolvedTy,
        lhs: PointerValue<'ctx>,
        rhs: Option<PointerValue<'ctx>>,
    ) -> CodegenResult<()> {
        let ctx = self.parent.ctx;
        let ptr = ctx.ptr_type(AddressSpace::default());
        let left = self.in_prelude(|| self.handle(lhs))?;
        let right = rhs
            .map(|rhs| self.in_prelude(|| self.handle(rhs)))
            .transpose()?;
        let len = self.in_prelude(|| self.length("hew_vec_len", left))?;
        if let Some(right) = right {
            self.continue_equal(self.equal(len, self.length("hew_vec_len", right)?)?)?;
        }
        let index = self.kept_word(Kept::Index, "key.vector.index")?;
        self.builder
            .build_store(index, ctx.i64_type().const_zero())
            .llvm_ctx("initialize vector cursor")?;
        let hash = if right.is_none() {
            let hash = self.kept_word(Kept::Hash, "key.vector.hash")?;
            self.builder
                .build_store(
                    hash,
                    self.mix(ctx.i64_type().const_int(FNV_OFFSET, false), len)?,
                )
                .llvm_ctx("initialize vector hash")?;
            Some(hash)
        } else {
            None
        };
        let check = self.block("key.vector.check");
        let body = self.block("key.vector.element");
        let done = self.block("key.vector.done");
        self.jump(check)?;
        self.builder.position_at_end(check);
        let i = self.load(ctx.i64_type().into(), index)?.into_int_value();
        let more = self
            .builder
            .build_int_compare(IntPredicate::ULT, i, len, "key.vector.more")
            .llvm_ctx("check vector cursor")?;
        self.branch(more, body, done)?;
        self.builder.position_at_end(body);
        let get_ty = ptr.fn_type(&[ptr.into(), ctx.i64_type().into()], false);
        let left_slot = self
            .runtime("hew_vec_get_owned", get_ty, &[left.into(), i.into()])?
            .into_pointer_value();
        if let Some(right) = right {
            let right_slot = self
                .runtime("hew_vec_get_owned", get_ty, &[right.into(), i.into()])?
                .into_pointer_value();
            self.continue_equal(self.component(element, left_slot, Some(right_slot))?)?;
        } else {
            let hash = hash.expect("vector hash slot exists");
            let component = self.component(element, left_slot, None)?;
            let state = self.load(ctx.i64_type().into(), hash)?.into_int_value();
            let mixed = self.mix(state, component)?;
            self.builder
                .build_store(hash, mixed)
                .llvm_ctx("accumulate vector hash")?;
        }
        let i = self.load(ctx.i64_type().into(), index)?.into_int_value();
        let next = self
            .builder
            .build_int_add(i, ctx.i64_type().const_int(1, false), "key.vector.next")
            .llvm_ctx("advance vector cursor")?;
        self.builder
            .build_store(index, next)
            .llvm_ctx("store vector cursor")?;
        self.jump(check)?;
        self.builder.position_at_end(done);
        if let Some(hash) = hash {
            self.finish(self.load(ctx.i64_type().into(), hash)?.into_int_value())
        } else {
            self.finish(ctx.bool_type().const_int(1, false))
        }
    }
}

impl<'ctx> SelectedValueEmitter<'_, 'ctx, '_> {
    /// Map and set equality: equal lengths, then every key of the left operand
    /// is found in the right one through the right map's own probe, with an
    /// equal value for a map. Iteration order never matters.
    fn keyed(
        &mut self,
        key: &ResolvedTy,
        value: Option<&ResolvedTy>,
        lhs: PointerValue<'ctx>,
        rhs: PointerValue<'ctx>,
    ) -> CodegenResult<()> {
        if self.walk.is_some() {
            return self.keyed_step(key, value, lhs, rhs);
        }
        if self.walks_keys(key)? {
            return Ok(());
        }
        let ctx = self.parent.ctx;
        let ptr = ctx.ptr_type(AddressSpace::default());
        let (len, begin_iter, next_iter, release, probe_begin) = if value.is_some() {
            (
                "hew_hashmap_len_layout",
                "hew_hashmap_iter_new_layout",
                "hew_hashmap_iter_next_layout",
                "hew_hashmap_iter_free_layout",
                "hew_hashmap_probe_begin",
            )
        } else {
            (
                "hew_hashset_len_layout",
                "hew_hashset_iter_new_layout",
                "hew_hashset_iter_next_layout",
                "hew_hashset_iter_free_layout",
                "hew_hashset_probe_begin",
            )
        };
        let cursor_slot = self.scratch(ptr.into(), "keyed.cursor")?;
        self.builder
            .build_store(cursor_slot, ptr.const_null())
            .llvm_ctx("initialize keyed equality cursor")?;
        self.cursor = Some((cursor_slot, release));
        let left = self.handle(lhs)?;
        let right = self.handle(rhs)?;
        self.continue_equal(self.equal(self.length(len, left)?, self.length(len, right)?)?)?;
        let cursor = self
            .runtime(
                begin_iter,
                ptr.fn_type(&[ptr.into()], false),
                &[left.into()],
            )?
            .into_pointer_value();
        self.builder
            .build_store(cursor_slot, cursor)
            .llvm_ctx("retain keyed equality cursor")?;
        let key_out = self.scratch(ptr.into(), "keyed.key")?;
        let value_out = self.scratch(ptr.into(), "keyed.value")?;
        let found_value = value
            .map(|value| {
                self.scratch(
                    llvm_type(ctx, &self.layout(value)?.repr)?,
                    "keyed.found.value",
                )
            })
            .transpose()?;
        let status = self.scratch(ctx.i32_type().into(), "keyed.status")?;
        let check = self.block("keyed.next");
        let item = self.block("keyed.item");
        let done = self.block("keyed.done");
        let failed = self.block("keyed.failed");
        self.jump(check)?;
        self.builder.position_at_end(check);
        let mut next_args = vec![cursor.into(), key_out.into()];
        let mut next_params = vec![ptr.into(), ptr.into()];
        if value.is_some() {
            next_args.push(value_out.into());
            next_params.push(ptr.into());
        }
        let more = self
            .runtime(
                next_iter,
                ctx.bool_type().fn_type(&next_params, false),
                &next_args,
            )?
            .into_int_value();
        self.branch(more, item, done)?;
        self.builder.position_at_end(item);
        let left_key = self.load(ptr.into(), key_out)?.into_pointer_value();
        let values = self.values();
        let callbacks = CollectionCallbacks {
            values: &values,
            frame: self.frame.as_ref(),
            callbacks: self.callbacks,
            fault: self.fault,
            status,
            failure: failed,
            allocations: Some(self.allocations),
        };
        let commit_args = found_value.map(Into::into).into_iter().collect::<Vec<_>>();
        let (found, _) = callbacks.probe(CollectionProbe {
            key,
            begin: probe_begin,
            receiver: right.into(),
            input: left_key,
            inserting: false,
            commit: if value.is_some() {
                "hew_hashmap_probe_get_borrow"
            } else {
                "hew_hashmap_probe_contains"
            },
            commit_args: &commit_args,
            releases: false,
            budget_checked: false,
            copies: false,
        })?;
        self.continue_equal(found)?;
        if let (Some(value), Some(found_value)) = (value, found_value) {
            let left_value = self.load(ptr.into(), value_out)?.into_pointer_value();
            self.continue_equal(self.component(value, left_value, Some(found_value))?)?;
        }
        self.jump(check)?;
        self.builder.position_at_end(failed);
        // The probe freed itself; its callback left the fault in our output.
        let code = self.load(ctx.i32_type().into(), status)?.into_int_value();
        self.return_status(code)?;
        self.builder.position_at_end(done);
        self.finish(ctx.bool_type().const_int(1, false))
    }
}

#[cfg(test)]
#[path = "physical_key_tests.rs"]
mod tests;
