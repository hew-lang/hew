//! Comparison and hashing of recursive types.
//!
//! The first levels of a value are nested calls, which is all that most values
//! need. Below them the operation continues as a walk, so that no value is too
//! deep for the stack.
//!
//! A step of a walk is an ordinary comparison or hash whose recursive components are
//! entered on the runtime's walk instead of called. It then returns, and runs
//! again from its resume point with the component's answer. Only the frame
//! survives in between, so every value used after a resume is computed in the
//! prelude, which runs on each entry.

use std::cell::RefCell;

use inkwell::types::StructType;

use hew_cabi::map::HewMapProbeStatus;

use super::*;
use runtime_abi::value_frame;

/// Levels compared by nested calls before a walk takes over.
const NESTED_LEVELS: u64 = 32;

/// The two forms of one recursive operation.
#[derive(Clone, Copy)]
pub(super) struct Recursive<'ctx> {
    /// The callback's own parameters, then the levels that may still nest.
    pub nested: FunctionValue<'ctx>,
    pub step: FunctionValue<'ctx>,
}

pub(super) type RecursiveTable<'ctx> = BTreeMap<(ResolvedTy, ValueCapability), Recursive<'ctx>>;

/// Set while emitting the nested form of a recursive operation.
pub(super) struct Nested<'a, 'ctx> {
    table: &'a RecursiveTable<'ctx>,
    levels: IntValue<'ctx>,
    step: FunctionValue<'ctx>,
}

pub(super) struct Walk<'a, 'ctx> {
    table: &'a RecursiveTable<'ctx>,
    walk: PointerValue<'ctx>,
    frame: PointerValue<'ctx>,
    record: StructType<'ctx>,
    answer: IntValue<'ctx>,
    prelude: BasicBlock<'ctx>,
    start: BasicBlock<'ctx>,
    /// Blocks that continue after a component; block `n` has resume point `n + 1`.
    resumes: RefCell<Vec<BasicBlock<'ctx>>>,
    pub operands: [PointerValue<'ctx>; 2],
}

/// A word an operation keeps across its components.
#[derive(Clone, Copy)]
pub(super) enum Kept {
    Index,
    Hash,
}

impl<'ctx> ModuleEmitter<'ctx, '_> {
    pub(super) fn declare_recursive_operations(&self) -> CodegenResult<RecursiveTable<'ctx>> {
        let pointer = self.ctx.ptr_type(AddressSpace::default());
        let step_ty = self.ctx.i32_type().fn_type(
            &[
                pointer.into(),
                pointer.into(),
                self.ctx.i64_type().into(),
                pointer.into(),
                pointer.into(),
            ],
            false,
        );
        let recursive = self
            .module
            .recursive_value_operations()
            .map_err(|error| CodegenError::FailClosed(error.to_string()))?;
        Ok(recursive
            .into_iter()
            .enumerate()
            .map(|(index, key)| {
                let mut parameters =
                    vec![pointer.into(); if key.1 == ValueCapability::Hash { 3 } else { 4 }];
                parameters.push(self.ctx.i32_type().into());
                let recursive = Recursive {
                    nested: self.llvm.add_function(
                        &format!("__hew_value_nested_{index}"),
                        self.ctx.i32_type().fn_type(&parameters, false),
                        Some(Linkage::Internal),
                    ),
                    step: self.llvm.add_function(
                        &format!("__hew_value_step_{index}"),
                        step_ty,
                        Some(Linkage::Internal),
                    ),
                };
                (key, recursive)
            })
            .collect())
    }

    /// The plain callback of a recursive operation starts its nested form.
    pub(super) fn emit_recursive_entry(
        &self,
        function: FunctionValue<'ctx>,
        nested: FunctionValue<'ctx>,
    ) -> CodegenResult<()> {
        let builder = self.ctx.create_builder();
        builder.position_at_end(self.ctx.append_basic_block(function, "entry"));
        let mut args: Vec<BasicMetadataValueEnum<'ctx>> =
            function.get_param_iter().map(Into::into).collect();
        args.push(self.ctx.i32_type().const_int(NESTED_LEVELS, false).into());
        let status = builder
            .build_call(nested, &args, "nested.status")
            .llvm_ctx("start a recursive operation")?
            .try_as_basic_value()
            .basic()
            .ok_or_else(|| CodegenError::FailClosed("nested operation returned void".into()))?;
        builder
            .build_return(Some(&status))
            .llvm_ctx("return recursive status")?;
        Ok(())
    }
}

impl<'a, 'ctx, 'm> SelectedValueEmitter<'a, 'ctx, 'm> {
    pub(super) fn for_nested(
        parent: &'a ModuleEmitter<'ctx, 'm>,
        callbacks: &'a CallbackTable<'ctx>,
        table: &'a RecursiveTable<'ctx>,
        recursive: Recursive<'ctx>,
        capability: ValueCapability,
    ) -> CodegenResult<Self> {
        let function = recursive.nested;
        let mut emitter = Self::new(parent, callbacks, function, capability, false)?;
        let levels = function
            .get_last_param()
            .ok_or_else(|| CodegenError::FailClosed("nested operation lacks its level".into()))?
            .into_int_value();
        let walk = emitter.block("nested.walk");
        let compare = emitter.block("nested.compare");
        let exhausted = emitter.equal(levels, levels.get_type().const_zero())?;
        emitter.branch(exhausted, walk, compare)?;
        emitter.builder.position_at_end(walk);
        emitter.start_walk(recursive.step)?;
        emitter.builder.position_at_end(compare);
        emitter.nested = Some(Nested {
            table,
            levels,
            step: recursive.step,
        });
        Ok(emitter)
    }

    /// Finish the operation as a walk from its own operands.
    fn start_walk(&self, step: FunctionValue<'ctx>) -> CodegenResult<()> {
        let ctx = self.parent.ctx;
        let left = self.parameter(0)?;
        let right = if self.capability == ValueCapability::Hash {
            ctx.ptr_type(AddressSpace::default()).const_null()
        } else {
            self.parameter(1)?
        };
        let result = self.scratch(ctx.i64_type().into(), "walk.result")?;
        let start = self
            .hash_start()?
            .unwrap_or_else(|| ctx.i64_type().const_zero());
        self.builder
            .build_store(result, start)
            .llvm_ctx("start a recursive operation")?;
        let status = self
            .call(
                runtime_abi::declare(ctx, &self.parent.llvm, "hew_value_walk")?,
                &[
                    step.as_global_value().as_pointer_value().into(),
                    left.into(),
                    right.into(),
                    result.into(),
                    self.fault.into(),
                ],
            )?
            .into_int_value();
        self.status(status)?;
        self.finish(self.load(ctx.i64_type().into(), result)?.into_int_value())
    }

    /// A lookup calls a key's own callbacks, which start counting levels again,
    /// so a collection whose keys are recursive always walks.
    pub(super) fn walks_keys(&self, key: &ResolvedTy) -> CodegenResult<bool> {
        let Some(nested) = &self.nested else {
            return Ok(false);
        };
        let recursive = [ValueCapability::Hash, ValueCapability::Eq]
            .into_iter()
            .any(|capability| nested.table.contains_key(&(key.clone(), capability)));
        if recursive {
            self.start_walk(nested.step)?;
        }
        Ok(recursive)
    }

    /// Call a recursive component one level further down. `None` leaves an
    /// ordinary component to its callback.
    pub(super) fn nest_component(
        &self,
        capability: ValueCapability,
        ty: &ResolvedTy,
        args: &[BasicMetadataValueEnum<'ctx>],
    ) -> CodegenResult<Option<IntValue<'ctx>>> {
        let Some(nested) = &self.nested else {
            return Ok(None);
        };
        let Some(component) = nested.table.get(&(ty.clone(), capability)) else {
            return Ok(None);
        };
        let levels = self
            .builder
            .build_int_sub(
                nested.levels,
                nested.levels.get_type().const_int(1, false),
                "nested.levels",
            )
            .llvm_ctx("count a nested level")?;
        let mut args = args.to_vec();
        args.push(levels.into());
        Ok(Some(self.call(component.nested, &args)?.into_int_value()))
    }

    pub(super) fn for_step(
        parent: &'a ModuleEmitter<'ctx, 'm>,
        callbacks: &'a CallbackTable<'ctx>,
        table: &'a RecursiveTable<'ctx>,
        function: FunctionValue<'ctx>,
        capability: ValueCapability,
    ) -> CodegenResult<Self> {
        let parameters = function.get_params();
        let [walk, frame, answer, out, fault] = parameters.as_slice() else {
            return Err(CodegenError::FailClosed(
                "value step lacks ABI parameter".into(),
            ));
        };
        let frame = frame.into_pointer_value();
        let record = value_frame::RECORD.llvm_type(parent.ctx, parent.target_data);
        let prelude = parent.ctx.append_basic_block(function, "prelude");
        let start = parent.ctx.append_basic_block(function, "start");
        let builder = parent.ctx.create_builder();
        builder.position_at_end(prelude);
        let pointer = parent.ctx.ptr_type(AddressSpace::default());
        let operand = |index| -> CodegenResult<PointerValue<'ctx>> {
            let slot = builder
                .build_struct_gep(record, frame, index, "step.operand.slot")
                .llvm_ctx("address step operand")?;
            Ok(builder
                .build_load(pointer, slot, "step.operand")
                .llvm_ctx("read step operand")?
                .into_pointer_value())
        };
        let operands = [operand(value_frame::LEFT)?, operand(value_frame::RIGHT)?];
        builder.position_at_end(start);
        Ok(Self {
            parent,
            callbacks,
            builder,
            function,
            capability,
            out: out.into_pointer_value(),
            fault: fault.into_pointer_value(),
            frame: None,
            allocations: prelude,
            cursor: None,
            nested: None,
            walk: Some(Walk {
                table,
                walk: walk.into_pointer_value(),
                frame,
                record,
                answer: answer.into_int_value(),
                prelude,
                start,
                resumes: RefCell::default(),
                operands,
            }),
        })
    }

    /// Emit where the result dominates every resume point of a step. Outside a
    /// walk this emits in place.
    pub(super) fn in_prelude<T>(
        &self,
        emit: impl FnOnce() -> CodegenResult<T>,
    ) -> CodegenResult<T> {
        let Some(walk) = &self.walk else {
            return emit();
        };
        let resume = self
            .builder
            .get_insert_block()
            .ok_or_else(|| CodegenError::FailClosed("value step has no insertion block".into()))?;
        self.builder.position_at_end(walk.prelude);
        let result = emit();
        self.builder.position_at_end(resume);
        result
    }

    pub(super) fn kept_word(&self, word: Kept, name: &str) -> CodegenResult<PointerValue<'ctx>> {
        match &self.walk {
            Some(walk) => self.frame_slot(
                walk,
                match word {
                    Kept::Index => value_frame::INDEX,
                    Kept::Hash => value_frame::HASH,
                },
            ),
            None => self.scratch(self.parent.ctx.i64_type().into(), name),
        }
    }

    fn frame_slot(&self, walk: &Walk<'_, 'ctx>, index: u32) -> CodegenResult<PointerValue<'ctx>> {
        self.in_prelude(|| {
            self.builder
                .build_struct_gep(walk.record, walk.frame, index, "step.slot")
                .llvm_ctx("address step frame")
        })
    }

    /// Enter a recursive component on the walk and continue at its answer.
    /// `None` leaves an ordinary component to its callback.
    pub(super) fn enter_component(
        &self,
        capability: ValueCapability,
        ty: &ResolvedTy,
        lhs: PointerValue<'ctx>,
        rhs: Option<PointerValue<'ctx>>,
        start: Option<IntValue<'ctx>>,
    ) -> CodegenResult<Option<IntValue<'ctx>>> {
        let Some(walk) = &self.walk else {
            return Ok(None);
        };
        let Some(step) = walk
            .table
            .get(&(ty.clone(), capability))
            .map(|component| component.step)
        else {
            return Ok(None);
        };
        let ctx = self.parent.ctx;
        let resume = self.block("step.resume");
        walk.resumes.borrow_mut().push(resume);
        let point = ctx
            .i32_type()
            .const_int(walk.resumes.borrow().len() as u64, false);
        self.builder
            .build_store(self.frame_slot(walk, value_frame::RESUME)?, point)
            .llvm_ctx("save step resume point")?;
        // Entering may move the frames, so nothing touches ours after this.
        let enter = runtime_abi::declare(ctx, &self.parent.llvm, "hew_value_walk_enter")?;
        let null = ctx.ptr_type(AddressSpace::default()).const_null();
        self.builder
            .build_call(
                enter,
                &[
                    walk.walk.into(),
                    step.as_global_value().as_pointer_value().into(),
                    lhs.into(),
                    rhs.unwrap_or(null).into(),
                    start.unwrap_or_else(|| ctx.i64_type().const_zero()).into(),
                ],
                "",
            )
            .llvm_ctx("enter recursive component")?;
        self.builder
            .build_return(Some(&ctx.i32_type().const_zero()))
            .llvm_ctx("wait for recursive component")?;
        self.builder.position_at_end(resume);
        let answer = if capability == ValueCapability::Hash {
            walk.answer
        } else {
            self.builder
                .build_int_truncate(walk.answer, self.result_type_for(capability), "step.answer")
                .llvm_ctx("narrow component verdict")?
        };
        Ok(Some(answer))
    }

    /// Close the prelude over the resume points the body created.
    pub(super) fn seal_step(&self) -> CodegenResult<()> {
        let Some(walk) = &self.walk else {
            return Ok(());
        };
        let point_ty = self.parent.ctx.i32_type();
        let slot = self.frame_slot(walk, value_frame::RESUME)?;
        self.builder.position_at_end(walk.prelude);
        let point = self.load(point_ty.into(), slot)?.into_int_value();
        let cases = walk
            .resumes
            .borrow()
            .iter()
            .zip(1_u64..)
            .map(|(block, point)| (point_ty.const_int(point, false), *block))
            .collect::<Vec<_>>();
        self.builder
            .build_switch(point, walk.start, &cases)
            .llvm_ctx("continue value step")?;
        Ok(())
    }

    /// Map and set equality as a step. The frame owns the left cursor and the
    /// running lookup, and the runtime frees both when the frame ends.
    pub(super) fn keyed_step(
        &self,
        key: &ResolvedTy,
        value: Option<&ResolvedTy>,
        lhs: PointerValue<'ctx>,
        rhs: PointerValue<'ctx>,
    ) -> CodegenResult<()> {
        let walk = self
            .walk
            .as_ref()
            .ok_or_else(|| CodegenError::FailClosed("keyed step has no walk".into()))?;
        let ctx = self.parent.ctx;
        let ptr = ctx.ptr_type(AddressSpace::default());
        let int = ctx.i32_type();
        let store = |slot, value: BasicValueEnum<'ctx>| {
            self.builder
                .build_store(slot, value)
                .llvm_ctx("update keyed step")
        };
        let request = |symbol: &str, args: &[BasicMetadataValueEnum<'ctx>]| {
            self.call(runtime_abi::declare(ctx, &self.parent.llvm, symbol)?, args)
        };
        let tell = |symbol: &str, args: &[BasicMetadataValueEnum<'ctx>]| {
            let function = runtime_abi::declare(ctx, &self.parent.llvm, symbol)?;
            c_abi::emit_call(&self.builder, function, args, "").map(drop)
        };
        let left = self.in_prelude(|| self.handle(lhs))?;
        let right = self.in_prelude(|| self.handle(rhs))?;
        let cursor_slot = self.frame_slot(walk, value_frame::CURSOR)?;
        let probe_slot = self.frame_slot(walk, value_frame::PROBE)?;
        let entry_slot = self.frame_slot(walk, value_frame::ENTRY)?;
        let len = "hew_hashmap_len_layout";
        self.continue_equal(self.equal(self.length(len, left)?, self.length(len, right)?)?)?;
        store(
            cursor_slot,
            request("hew_hashmap_iter_new_layout", &[left.into()])?,
        )?;
        let next = self.block("keyed.next");
        let item = self.block("keyed.item");
        let done = self.block("keyed.done");
        let advance = self.block("keyed.probe.step");
        let hash = self.block("keyed.probe.hash");
        let eq = self.block("keyed.probe.eq");
        let ready = self.block("keyed.probe.ready");
        self.jump(next)?;

        self.builder.position_at_end(next);
        let key_out = self.scratch(ptr.into(), "keyed.key")?;
        let cursor = self.handle(cursor_slot)?;
        let more = request(
            "hew_hashmap_iter_next_layout",
            &[cursor.into(), key_out.into(), entry_slot.into()],
        )?
        .into_int_value();
        self.branch(more, item, done)?;

        self.builder.position_at_end(item);
        let left_key = self.handle(key_out)?;
        store(
            probe_slot,
            request(
                "hew_hashmap_probe_begin",
                &[right.into(), left_key.into(), int.const_zero().into()],
            )?,
        )?;
        self.jump(advance)?;

        self.builder.position_at_end(advance);
        let probe = self.handle(probe_slot)?;
        let status = request("hew_hashmap_probe_step", &[probe.into()])?.into_int_value();
        self.builder
            .build_switch(
                status,
                ready,
                &[
                    (
                        int.const_int(HewMapProbeStatus::NeedHash as u64, false),
                        hash,
                    ),
                    (int.const_int(HewMapProbeStatus::NeedEq as u64, false), eq),
                ],
            )
            .llvm_ctx("select requested key capability")?;

        self.builder.position_at_end(hash);
        let queried = request("hew_hashmap_probe_left", &[probe.into()])?.into_pointer_value();
        let start = request("hew_hashmap_probe_hash_state", &[probe.into()])?.into_int_value();
        let hashed = self.component_as(ValueCapability::Hash, key, queried, None, Some(start))?;
        let probe = self.handle(probe_slot)?;
        tell(
            "hew_hashmap_probe_submit_hash",
            &[probe.into(), hashed.into()],
        )?;
        self.jump(advance)?;

        self.builder.position_at_end(eq);
        let probe = self.handle(probe_slot)?;
        let stored = request("hew_hashmap_probe_left", &[probe.into()])?.into_pointer_value();
        let queried = request("hew_hashmap_probe_right", &[probe.into()])?.into_pointer_value();
        let same = self.component_as(ValueCapability::Eq, key, stored, Some(queried), None)?;
        let probe = self.handle(probe_slot)?;
        tell(
            "hew_hashmap_probe_submit_eq",
            &[probe.into(), self.truth(same)?.into()],
        )?;
        self.jump(advance)?;

        self.builder.position_at_end(ready);
        let probe = self.handle(probe_slot)?;
        let found = request("hew_hashmap_probe_value", &[probe.into()])?.into_pointer_value();
        tell("hew_hashmap_probe_free", &[probe.into()])?;
        store(probe_slot, ptr.const_null().into())?;
        let present = self
            .builder
            .build_is_not_null(found, "keyed.present")
            .llvm_ctx("test keyed lookup")?;
        self.continue_equal(present)?;
        if let Some(value) = value {
            let entry = self.handle(entry_slot)?;
            self.continue_equal(self.component(value, entry, Some(found))?)?;
        }
        self.jump(next)?;

        self.builder.position_at_end(done);
        self.finish(ctx.bool_type().const_int(1, false))
    }
}
