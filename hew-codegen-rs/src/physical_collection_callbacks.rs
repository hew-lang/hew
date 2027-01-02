//! Collection traversal that invokes selected user capabilities without parking
//! an actor worker. Borrowed operands stay in the caller's verified storage.

use super::*;
use hew_cabi::map::{HewMapDirectKeyKind, HewMapProbeStatus};
use hew_mir::physical::PhysicalValueMethod;

pub(super) struct CollectionProbe<'a, 'ctx> {
    pub key: &'a ResolvedTy,
    pub begin: &'static str,
    pub receiver: BasicValueEnum<'ctx>,
    pub input: PointerValue<'ctx>,
    pub inserting: bool,
    /// Exact C ABI endpoint, including any checked or layout suffix.
    pub commit: &'static str,
    pub commit_args: &'a [BasicMetadataValueEnum<'ctx>],
    pub releases: bool,
    /// Append a status output and preserve the probe on quota refusal.
    pub budget_checked: bool,
    /// The commit may run an authored `clone` on a key or value.
    pub copies: bool,
}

pub(super) struct CollectionCallbacks<'a, 'ctx> {
    pub values: &'a ValueEmitter<'a, 'ctx>,
    pub frame: Option<&'a coro::Frame<'ctx>>,
    pub callbacks: &'a key::CallbackTable<'ctx>,
    pub fault: PointerValue<'ctx>,
    pub status: PointerValue<'ctx>,
    pub failure: BasicBlock<'ctx>,
    pub allocations: Option<BasicBlock<'ctx>>,
    /// The probe record every operation of an ordinary body shares; one probe
    /// ends before the next begins.
    pub shared_probe: Option<&'a std::cell::Cell<Option<PointerValue<'ctx>>>>,
}

impl<'ctx> ValueEmitter<'_, 'ctx> {
    /// Built-in synchronous key kind eligible for a single-call ready probe.
    ///
    /// Returns `None` for user-authored `Hash`/`Eq`, composite keys, floats,
    /// and any resumable key capability so they remain on the callback loop.
    fn direct_key_kind(&self, key: &ResolvedTy) -> Option<HewMapDirectKeyKind> {
        let caps = &self.module.value_capabilities;
        let hash = caps.get(&(key.clone(), ValueCapability::Hash))?;
        let eq = caps.get(&(key.clone(), ValueCapability::Eq))?;
        if hash.is_resumable || eq.is_resumable {
            return None;
        }
        match (hash.method, eq.method) {
            (PhysicalValueMethod::String, PhysicalValueMethod::String) => {
                Some(HewMapDirectKeyKind::String)
            }
            (PhysicalValueMethod::Bytes, PhysicalValueMethod::Bytes) => {
                Some(HewMapDirectKeyKind::Bytes)
            }
            (PhysicalValueMethod::Scalar, PhysicalValueMethod::Scalar) => match key {
                ResolvedTy::Bool => Some(HewMapDirectKeyKind::Bool),
                ResolvedTy::I8 | ResolvedTy::U8 => Some(HewMapDirectKeyKind::Scalar1),
                ResolvedTy::I16 | ResolvedTy::U16 => Some(HewMapDirectKeyKind::Scalar2),
                ResolvedTy::I32 | ResolvedTy::U32 | ResolvedTy::Char => {
                    Some(HewMapDirectKeyKind::Scalar4)
                }
                ResolvedTy::I64 | ResolvedTy::U64 | ResolvedTy::Duration | ResolvedTy::Instant => {
                    Some(HewMapDirectKeyKind::Scalar8)
                }
                _ => None,
            },
            _ => None,
        }
    }

    /// The address of the value stored for `input`, or null, for a key whose
    /// equality runs no user code. Any other key needs a probe.
    pub(super) fn find_entry(
        &self,
        key: &ResolvedTy,
        receiver: BasicValueEnum<'ctx>,
        input: PointerValue<'ctx>,
    ) -> CodegenResult<Option<PointerValue<'ctx>>> {
        let Some(kind) = self.direct_key_kind(key) else {
            return Ok(None);
        };
        let find = runtime_abi::declare(self.ctx, self.llvm, "hew_hashmap_find")?;
        let kind = self.ctx.i32_type().const_int(kind as u64, false);
        self.builder
            .build_call(
                find,
                &[receiver.into(), input.into(), kind.into()],
                "collection.find",
            )
            .llvm_ctx("find a collection entry")?
            .try_as_basic_value()
            .basic()
            .map(BasicValueEnum::into_pointer_value)
            .map(Some)
            .ok_or_else(|| CodegenError::FailClosed("collection lookup returned no value".into()))
    }
}

impl<'ctx> CollectionCallbacks<'_, 'ctx> {
    fn scratch(&self, ty: BasicTypeEnum<'ctx>, name: &str) -> CodegenResult<PointerValue<'ctx>> {
        let Some(block) = self.allocations else {
            return self.values.entry_scratch(ty, name);
        };
        let builder = self.values.ctx.create_builder();
        if let Some(end) = block.get_terminator() {
            builder.position_before(&end);
        } else {
            builder.position_at_end(block);
        }
        builder
            .build_alloca(ty, name)
            .llvm_ctx("allocate collection callback scratch")
    }
    fn call_value(
        &self,
        function: FunctionValue<'ctx>,
        args: &[BasicMetadataValueEnum<'ctx>],
        name: &str,
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        self.values
            .builder
            .build_call(function, args, name)
            .llvm_ctx("call collection runtime")?
            .try_as_basic_value()
            .basic()
            .ok_or_else(|| CodegenError::FailClosed("collection runtime returned no value".into()))
    }
    fn call_void(
        &self,
        function: FunctionValue<'ctx>,
        args: &[BasicMetadataValueEnum<'ctx>],
        _name: &str,
    ) -> CodegenResult<()> {
        c_abi::emit_call(self.values.builder, function, args, "")?;
        Ok(())
    }

    /// Keep a borrowed key in the caller's frame while a child can suspend.
    /// The probe pins the original owners. The scratch bytes confer no new
    /// ownership and contain no address into the table.
    fn frame_key(
        &self,
        key: &ResolvedTy,
        source: PointerValue<'ctx>,
    ) -> CodegenResult<PointerValue<'ctx>> {
        let layout = self.values.module.target.layout(key).ok_or_else(|| {
            CodegenError::FailClosed("collection key lacks its target layout".into())
        })?;
        let slot = self.scratch(llvm_type(self.values.ctx, &layout.repr)?, "probe.key")?;
        let value = self.values.load_value(source, layout, "probe.key.bits")?;
        self.values.store_value(slot, layout, value)?;
        Ok(slot)
    }

    /// Drive the general callback-based probe loop for keys that can run user
    /// code or suspend, positioning the builder at the ready commit block.
    #[expect(
        clippy::too_many_lines,
        reason = "callback probe trampoline emits step, hash, eq and submit blocks together"
    )]
    fn drive_callback_probe(
        &self,
        probe: PointerValue<'ctx>,
        operation: &CollectionProbe<'_, 'ctx>,
    ) -> CodegenResult<BasicBlock<'ctx>> {
        let pointer = self.values.ctx.ptr_type(AddressSpace::default());
        let i32_ty = self.values.ctx.i32_type();
        let begin = runtime_abi::declare(self.values.ctx, self.values.llvm, operation.begin)?;
        let resumable = |capability| {
            self.values
                .module
                .value_capabilities
                .get(&(operation.key.clone(), capability))
                .is_some_and(|selection| selection.is_resumable)
        };
        let query = if resumable(ValueCapability::Hash) || resumable(ValueCapability::Eq) {
            self.frame_key(operation.key, operation.input)?
        } else {
            operation.input
        };
        let _ = self.call_value(
            begin,
            &[
                probe.into(),
                operation.receiver.into(),
                query.into(),
                i32_ty
                    .const_int(u64::from(operation.inserting), false)
                    .into(),
            ],
            "collection.probe.begin",
        )?;
        let step = self
            .values
            .ctx
            .append_basic_block(self.values.value, "collection.probe.step");
        let hash = self
            .values
            .ctx
            .append_basic_block(self.values.value, "collection.probe.hash");
        let eq = self
            .values
            .ctx
            .append_basic_block(self.values.value, "collection.probe.eq");
        let ready = self
            .values
            .ctx
            .append_basic_block(self.values.value, "collection.probe.ready");
        let failed = self
            .values
            .ctx
            .append_basic_block(self.values.value, "collection.probe.failed");
        self.values
            .builder
            .build_unconditional_branch(step)
            .llvm_ctx("start collection probe")?;
        self.values.builder.position_at_end(step);
        let step_fn = get_or_declare_external(
            self.values.llvm,
            "hew_hashmap_probe_step",
            i32_ty.fn_type(&[pointer.into()], false),
        )?;
        let status = self
            .call_value(step_fn, &[probe.into()], "collection.probe.request")?
            .into_int_value();
        self.values
            .builder
            .build_switch(
                status,
                ready,
                &[
                    (
                        i32_ty.const_int(HewMapProbeStatus::NeedHash as u64, false),
                        hash,
                    ),
                    (
                        i32_ty.const_int(HewMapProbeStatus::NeedEq as u64, false),
                        eq,
                    ),
                ],
            )
            .llvm_ctx("select requested collection capability")?;
        // The equality verdict is the runtime's `bool`.
        for (block, capability, output_ty, submit) in [
            (
                hash,
                ValueCapability::Hash,
                self.values.ctx.i64_type(),
                "hew_hashmap_probe_submit_hash",
            ),
            (
                eq,
                ValueCapability::Eq,
                self.values.ctx.i8_type(),
                "hew_hashmap_probe_submit_eq",
            ),
        ] {
            self.values.builder.position_at_end(block);
            let left_fn =
                external_unary_ptr(self.values.ctx, self.values.llvm, "hew_hashmap_probe_left")?;
            let left = self
                .call_value(left_fn, &[probe.into()], "collection.probe.left")?
                .into_pointer_value();
            let left = if resumable(capability) {
                self.frame_key(operation.key, left)?
            } else {
                left
            };
            let mut arguments = vec![left.into()];
            if capability == ValueCapability::Eq {
                let right_fn = external_unary_ptr(
                    self.values.ctx,
                    self.values.llvm,
                    "hew_hashmap_probe_right",
                )?;
                arguments.push(
                    self.call_value(right_fn, &[probe.into()], "collection.probe.right")?
                        .into(),
                );
            }
            let output = self.scratch(output_ty.into(), "collection.probe.output")?;
            if capability == ValueCapability::Hash {
                let state_fn = runtime_abi::declare(
                    self.values.ctx,
                    self.values.llvm,
                    "hew_hashmap_probe_hash_state",
                )?;
                let state =
                    self.call_value(state_fn, &[probe.into()], "collection.probe.hash.state")?;
                self.values
                    .builder
                    .build_store(output, state)
                    .llvm_ctx("start a requested key hash")?;
            }
            arguments.push(output.into());
            arguments.push(self.fault.into());
            self.values
                .builder
                .build_store(self.fault, pointer.const_null())
                .llvm_ctx("clear collection callback fault")?;
            let callback = *self
                .callbacks
                .get(&(operation.key.clone(), capability))
                .ok_or_else(|| {
                    CodegenError::FailClosed(
                        "collection probe lacks selected key capability".into(),
                    )
                })?;
            let status = self.values.invoke_value_callback(
                self.frame,
                operation.key,
                capability,
                callback,
                &arguments,
            )?;
            self.values
                .builder
                .build_store(self.status, status)
                .llvm_ctx("retain collection callback status")?;
            let succeeded = self
                .values
                .builder
                .build_int_compare(
                    IntPredicate::EQ,
                    status,
                    i32_ty.const_zero(),
                    "collection.probe.succeeded",
                )
                .llvm_ctx("test collection callback outcome")?;
            let complete = self
                .values
                .ctx
                .append_basic_block(self.values.value, "collection.probe.submit");
            self.values
                .builder
                .build_conditional_branch(succeeded, complete, failed)
                .llvm_ctx("select collection callback outcome")?;
            self.values.builder.position_at_end(complete);
            let value = self
                .values
                .builder
                .build_load(output_ty, output, "collection.probe.value")
                .llvm_ctx("read successful collection callback output")?;
            let submit_fn = runtime_abi::declare(self.values.ctx, self.values.llvm, submit)?;
            self.call_void(
                submit_fn,
                &[probe.into(), value.into()],
                "collection.probe.submit",
            )?;
            self.values
                .builder
                .build_unconditional_branch(step)
                .llvm_ctx("continue collection probe")?;
        }
        self.values.builder.position_at_end(failed);
        let free = external_drop(self.values.ctx, self.values.llvm, "hew_hashmap_probe_free")?;
        self.call_void(free, &[probe.into()], "collection.probe.free")?;
        self.values
            .builder
            .build_unconditional_branch(self.failure)
            .llvm_ctx("enter collection callback cleanup")?;
        self.values.builder.position_at_end(ready);
        Ok(failed)
    }

    /// Probe borrows the caller's owners until every callback has succeeded.
    /// Cancellation frees only the staged resize buffer before the ordinary
    /// move cleanup; the probe itself lives in the caller's frame.
    pub(super) fn probe(
        &self,
        operation: CollectionProbe<'_, 'ctx>,
    ) -> CodegenResult<(IntValue<'ctx>, Option<PointerValue<'ctx>>)> {
        let pointer = self.values.ctx.ptr_type(AddressSpace::default());
        let i32_ty = self.values.ctx.i32_type();
        let probe_ty =
            runtime_abi::map_probe::RECORD.llvm_type(self.values.ctx, self.values.target_data);
        let probe = match self.shared_probe.and_then(std::cell::Cell::get) {
            Some(probe) => probe,
            None => self.scratch(probe_ty.into(), "collection.probe")?,
        };
        if let Some(shared) = self.shared_probe {
            shared.set(Some(probe));
        }
        let failed = if let Some(kind) = self.values.direct_key_kind(operation.key) {
            let ready_fn =
                runtime_abi::declare(self.values.ctx, self.values.llvm, "hew_hashmap_probe_ready")?;
            let _ = self.call_value(
                ready_fn,
                &[
                    probe.into(),
                    operation.receiver.into(),
                    operation.input.into(),
                    i32_ty.const_int(kind as u64, false).into(),
                    i32_ty
                        .const_int(u64::from(operation.inserting), false)
                        .into(),
                ],
                "collection.probe.ready",
            )?;
            if operation.budget_checked {
                let current = self
                    .values
                    .builder
                    .get_insert_block()
                    .expect("direct probe has a block");
                let failed = self
                    .values
                    .ctx
                    .append_basic_block(self.values.value, "collection.probe.failed");
                self.values.builder.position_at_end(failed);
                let free =
                    external_drop(self.values.ctx, self.values.llvm, "hew_hashmap_probe_free")?;
                self.call_void(free, &[probe.into()], "collection.probe.free")?;
                self.values
                    .builder
                    .build_unconditional_branch(self.failure)
                    .llvm_ctx("enter collection callback cleanup")?;
                self.values.builder.position_at_end(current);
                Some(failed)
            } else {
                None
            }
        } else {
            Some(self.drive_callback_probe(probe, &operation)?)
        };
        let mut arguments = vec![probe.into()];
        arguments.extend_from_slice(operation.commit_args);
        let release_out = if operation.releases {
            let slot = self.scratch(pointer.into(), "collection.displaced")?;
            self.values
                .builder
                .build_store(slot, pointer.const_null())
                .llvm_ctx("initialize displaced collection owners")?;
            arguments.push(slot.into());
            Some(slot)
        } else {
            None
        };
        let budget_status = if operation.budget_checked {
            let status = self.scratch(i32_ty.into(), "collection.budget.status")?;
            self.values
                .builder
                .build_store(status, i32_ty.const_zero())
                .llvm_ctx("initialize collection quota status")?;
            arguments.push(status.into());
            Some(status)
        } else {
            None
        };
        let commit = runtime_abi::declare(self.values.ctx, self.values.llvm, operation.commit)?;
        let call = || self.call_value(commit, &arguments, "collection.probe.commit");
        let result = if operation.copies {
            self.values.emit_release_in_sink(call)?
        } else {
            call()?
        }
        .into_int_value();
        let result = self
            .values
            .builder
            .build_int_z_extend(result, self.values.ctx.i8_type(), "collection.probe.result")
            .llvm_ctx("store the C Boolean in a Hew value")?;
        if let Some(status) = budget_status {
            let failed = failed.expect("budget-checked probe emits a failure cleanup block");
            let status = self
                .values
                .builder
                .build_load(i32_ty, status, "collection.budget.status")
                .llvm_ctx("read collection quota status")?
                .into_int_value();
            let accepted = self
                .values
                .ctx
                .append_basic_block(self.values.value, "collection.budget.accepted");
            let refused = self
                .values
                .ctx
                .append_basic_block(self.values.value, "collection.budget.refused");
            let ok = self
                .values
                .builder
                .build_int_compare(
                    IntPredicate::EQ,
                    status,
                    i32_ty.const_zero(),
                    "collection.budget.ok",
                )
                .llvm_ctx("inspect collection quota result")?;
            self.values
                .builder
                .build_conditional_branch(ok, accepted, refused)
                .llvm_ctx("preserve probe inputs on quota refusal")?;
            self.values.builder.position_at_end(refused);
            if operation.copies {
                // An authored `clone` that refused already left its fault here.
                let fault = self
                    .values
                    .builder
                    .build_load(pointer, self.fault, "collection.copy.fault")
                    .llvm_ctx("read a refused copy's fault")?
                    .into_pointer_value();
                let absent = self
                    .values
                    .builder
                    .build_is_null(fault, "collection.copy.quota")
                    .llvm_ctx("test a refused copy's fault")?;
                let quota = self
                    .values
                    .ctx
                    .append_basic_block(self.values.value, "collection.budget.quota");
                self.values
                    .builder
                    .build_conditional_branch(absent, quota, failed)
                    .llvm_ctx("preserve a refused copy's fault")?;
                self.values.builder.position_at_end(quota);
            }
            // This owner frame authors the common fault while the callback
            // emitter retains and frees the still-borrowing probe.
            let code = i32_ty.const_int(
                hew_runtime::internal::types::HEW_TRAP_HEAP_EXCEEDED as u64,
                false,
            );
            let fault = external_fault_new(self.values.ctx, self.values.llvm)?;
            let fault = self.call_value(fault, &[code.into()], "collection.budget.fault")?;
            self.values
                .builder
                .build_store(self.fault, fault)
                .llvm_ctx("retain collection quota fault")?;
            self.values
                .builder
                .build_store(self.status, code)
                .llvm_ctx("retain collection quota fault code")?;
            self.values
                .builder
                .build_unconditional_branch(failed)
                .llvm_ctx("dispose refused probe before operand cleanup")?;
            self.values.builder.position_at_end(accepted);
        }
        let cursor = release_out
            .map(|slot| {
                self.values
                    .builder
                    .build_load(pointer, slot, "collection.release.cursor")
                    .llvm_ctx("read detached collection owners")
                    .map(BasicValueEnum::into_pointer_value)
            })
            .transpose()?;
        Ok((result, cursor))
    }
}

impl<'ctx> FunctionEmitter<'_, 'ctx> {
    /// Whether a map or set holds the key in `input`, as a Hew `bool`.
    pub(super) fn emit_contains(
        &self,
        key: &ResolvedTy,
        begin: &'static str,
        receiver: BasicValueEnum<'ctx>,
        input: PointerValue<'ctx>,
        failure: Option<&PhysicalEdge>,
    ) -> CodegenResult<IntValue<'ctx>> {
        if let Some(entry) = self.value_emitter().find_entry(key, receiver, input)? {
            let found = self
                .builder
                .build_is_not_null(entry, "collection.contains")
                .llvm_ctx("test a collection entry")?;
            return self
                .builder
                .build_int_z_extend(found, self.ctx.i8_type(), "collection.contains.result")
                .llvm_ctx("store membership in a Hew value");
        }
        let (found, _) = self.emit_collection_probe(
            CollectionProbe {
                key,
                begin,
                receiver,
                input,
                inserting: false,
                commit: "hew_hashmap_probe_contains",
                commit_args: &[],
                releases: false,
                budget_checked: false,
                copies: false,
            },
            failure,
        )?;
        Ok(found)
    }

    pub(super) fn emit_collection_probe(
        &self,
        operation: CollectionProbe<'_, 'ctx>,
        failure: Option<&PhysicalEdge>,
    ) -> CodegenResult<(IntValue<'ctx>, Option<PointerValue<'ctx>>)> {
        let failure = failure.ok_or_else(|| {
            CodegenError::FailClosed("collection probe lacks callback cleanup".into())
        })?;
        let failed = self
            .ctx
            .append_basic_block(self.value, "collection.callback.cleanup");
        let values = self.value_emitter();
        let emitter = CollectionCallbacks {
            values: &values,
            frame: self.frame.as_ref(),
            callbacks: self.value_callbacks,
            fault: self.active_fault,
            status: self.active_status,
            failure: failed,
            allocations: None,
            shared_probe: Some(&self.probe_slot),
        };
        let result = emitter.probe(operation)?;
        let ready = self
            .builder
            .get_insert_block()
            .expect("probe commit has a block");
        // A callback fault happens before the commit takes anything: the
        // receiver and every input stay with the caller, whose failure edge
        // keeps them (`preserves_inputs_on_failure`).
        self.builder.position_at_end(failed);
        self.emit_edge(failure)?;
        self.builder.position_at_end(ready);
        Ok(result)
    }

    pub(super) fn emit_vector_contains(
        &self,
        element: &ResolvedTy,
        vector: PointerValue<'ctx>,
        needle: PointerValue<'ctx>,
        result: StorageId,
        normal: &PhysicalEdge,
        failure: &PhysicalEdge,
    ) -> CodegenResult<()> {
        let pointer = self.ctx.ptr_type(AddressSpace::default());
        let i64_ty = self.ctx.i64_type();
        let callback = *self
            .value_callbacks
            .get(&(element.clone(), ValueCapability::Eq))
            .ok_or_else(|| {
                CodegenError::FailClosed("vector membership lacks selected equality".into())
            })?;
        let len_fn = get_or_declare_external(
            self.llvm,
            "hew_vec_len",
            i64_ty.fn_type(&[pointer.into()], false),
        )?;
        let len = self
            .runtime_call_value(len_fn, &[vector.into()], "contains.len")?
            .into_int_value();
        let index_slot = self
            .value_emitter()
            .entry_scratch(i64_ty.into(), "contains.index")?;
        self.builder
            .build_store(index_slot, i64_ty.const_zero())
            .llvm_ctx("initialize membership cursor")?;
        let check = self.ctx.append_basic_block(self.value, "contains.check");
        let item = self.ctx.append_basic_block(self.value, "contains.item");
        let compare = self.ctx.append_basic_block(self.value, "contains.compare");
        let failed = self.ctx.append_basic_block(self.value, "contains.failed");
        let next = self.ctx.append_basic_block(self.value, "contains.next");
        let found = self.ctx.append_basic_block(self.value, "contains.found");
        let absent = self.ctx.append_basic_block(self.value, "contains.absent");
        self.builder
            .build_unconditional_branch(check)
            .llvm_ctx("start membership traversal")?;
        self.builder.position_at_end(check);
        let index = self
            .builder
            .build_load(i64_ty, index_slot, "contains.index")
            .llvm_ctx("load membership cursor")?
            .into_int_value();
        let more = self
            .builder
            .build_int_compare(IntPredicate::ULT, index, len, "contains.more")
            .llvm_ctx("test membership cursor")?;
        self.builder
            .build_conditional_branch(more, item, absent)
            .llvm_ctx("select membership element")?;
        self.builder.position_at_end(item);
        let get = get_or_declare_external(
            self.llvm,
            "hew_vec_get_owned",
            pointer.fn_type(&[pointer.into(), i64_ty.into()], false),
        )?;
        let slot =
            self.runtime_call_value(get, &[vector.into(), index.into()], "contains.element")?;
        self.builder
            .build_store(self.active_fault, pointer.const_null())
            .llvm_ctx("clear equality fault")?;
        let status = self.value_emitter().invoke_value_callback(
            self.frame.as_ref(),
            element,
            ValueCapability::Eq,
            callback,
            &[
                slot.into(),
                needle.into(),
                self.slots[result.0 as usize].into(),
                self.active_fault.into(),
            ],
        )?;
        self.builder
            .build_store(self.active_status, status)
            .llvm_ctx("retain equality status")?;
        let success = self
            .builder
            .build_int_compare(
                IntPredicate::EQ,
                status,
                self.ctx.i32_type().const_zero(),
                "contains.success",
            )
            .llvm_ctx("test equality outcome")?;
        self.builder
            .build_conditional_branch(success, compare, failed)
            .llvm_ctx("select equality outcome")?;
        self.builder.position_at_end(failed);
        self.emit_edge(failure)?;
        self.builder.position_at_end(compare);
        let equal = self.load(result, "contains.equal")?.into_int_value();
        let equal = self
            .builder
            .build_int_compare(
                IntPredicate::NE,
                equal,
                equal.get_type().const_zero(),
                "contains.equal.test",
            )
            .llvm_ctx("test selected equality")?;
        self.builder
            .build_conditional_branch(equal, found, next)
            .llvm_ctx("select membership result")?;
        self.builder.position_at_end(next);
        let index = self
            .builder
            .build_load(i64_ty, index_slot, "contains.current.index")
            .llvm_ctx("restore membership cursor after equality")?
            .into_int_value();
        let next_index = self
            .builder
            .build_int_add(index, i64_ty.const_int(1, false), "contains.next.index")
            .llvm_ctx("advance membership cursor")?;
        self.builder
            .build_store(index_slot, next_index)
            .llvm_ctx("retain membership cursor")?;
        self.builder
            .build_unconditional_branch(check)
            .llvm_ctx("continue membership traversal")?;
        self.builder.position_at_end(found);
        self.store(result, self.ctx.i8_type().const_int(1, false).into())?;
        self.emit_result_edge(Some(result), normal)?;
        self.builder.position_at_end(absent);
        self.store(result, self.ctx.i8_type().const_zero().into())?;
        self.emit_result_edge(Some(result), normal)
    }
}
