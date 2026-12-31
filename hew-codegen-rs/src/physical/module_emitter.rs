//! Module assembly: declarations, glue, callables and process entry.

use super::*;
use hew_mir::physical::debug_names::C_ENTRY_DEBUG_NAME;
use inkwell::attributes::{Attribute, AttributeLoc};

/// Unit tests call individual bodies through a JIT by symbol, the way a
/// host image does, so their modules keep every body external.
#[cfg(test)]
pub(super) fn build_module<'ctx>(
    ctx: &'ctx Context,
    physical: &PhysicalModule,
    name: &str,
    machine: &TargetMachine,
) -> CodegenResult<Module<'ctx>> {
    assemble_module(ctx, physical, name, machine, None, None, None, false)
}

pub(super) fn build_module_with_host<'ctx>(
    ctx: &'ctx Context,
    physical: &PhysicalModule,
    name: &str,
    machine: &TargetMachine,
    host: Option<&HostExport<'_>>,
    debug_source: Option<DebugSource<'_>>,
    reload: Option<&ReloadPlan>,
) -> CodegenResult<Module<'ctx>> {
    assemble_module(
        ctx,
        physical,
        name,
        machine,
        host,
        debug_source,
        reload,
        true,
    )
}

#[allow(
    clippy::too_many_arguments,
    reason = "each argument selects one independent property of the image"
)]
fn assemble_module<'ctx>(
    ctx: &'ctx Context,
    physical: &PhysicalModule,
    name: &str,
    machine: &TargetMachine,
    host: Option<&HostExport<'_>>,
    debug_source: Option<DebugSource<'_>>,
    reload: Option<&ReloadPlan>,
    closed: bool,
) -> CodegenResult<Module<'ctx>> {
    #[cfg(feature = "llvm")]
    let named = host.map(|export| export.with_names_from_source(physical));
    #[cfg(feature = "llvm")]
    let physical = named.as_deref().unwrap_or(physical);
    let triple = machine.get_triple();
    let triple_text = triple.as_str().to_string_lossy();
    if triple_text != physical.target.triple {
        return Err(CodegenError::FailClosed(format!(
            "LLVM machine `{triple_text}` disagrees with physical target `{}`",
            physical.target.triple
        )));
    }
    let target_data = machine.get_target_data();
    let data_layout = target_data.get_data_layout();
    let layout_text = data_layout.as_str().to_string_lossy();
    if layout_text != physical.target.data_layout {
        return Err(CodegenError::FailClosed(
            "LLVM data layout disagrees with verified physical MIR".into(),
        ));
    }
    let llvm = ctx.create_module(name);
    llvm.set_triple(&triple);
    llvm.set_data_layout(&data_layout);
    #[cfg(feature = "llvm")]
    let debug = debug_source.map(|source| {
        let optimized = debug::optimizes(machine);
        debug::DebugEmitter::new(ctx, &llvm, &triple_text, source, &physical.debug, optimized)
    });
    let mut emitter = ModuleEmitter {
        ctx,
        module: physical,
        target_data: &target_data,
        llvm,
        functions: BTreeMap::new(),
        ramps: BTreeMap::new(),
        value_callbacks: BTreeMap::new(),
        #[cfg(feature = "llvm")]
        debug,
        replaceable: reload.is_some(),
    };
    #[cfg(feature = "llvm")]
    if host.is_some_and(|export| export.live_code_ownership) {
        let pointer = ctx.ptr_type(AddressSpace::default());
        let owner = emitter
            .llvm
            .add_global(pointer, None, hew_cabi::live::SYMBOL_CODE_OWNER);
        owner.set_initializer(&pointer.const_null());
    }
    // Fault sites must refer to this module's tables, including for embedded
    // modules whose tables are private to their image.
    symtab::emit_source_tables(&emitter.llvm, physical, debug_source.is_some());
    // An executable or test image is the whole program: nothing outside
    // this module calls its Hew bodies by symbol, so they are internal and
    // LLVM may drop, specialize and rewrite them freely. A host or live
    // image is linked against later generations that refer to its bodies.
    let whole_program = closed
        && host.is_none()
        && (physical.entry_callable.is_some() || !physical.test_entries.is_empty());
    emitter.declare_functions(whole_program)?;
    emitter.emit_managed_descriptors()?;
    let command_cleanup = emitter.emit_regex_lifecycle()?;
    emitter.emit_collection_value_descriptors()?;
    emitter.emit_task_descriptors()?;
    emitter.emit_generator_descriptors()?;
    emitter.emit_stream_descriptors()?;
    emitter.emit_environment_descriptors()?;
    emitter.emit_vtables()?;
    emitter.emit_callable_descriptors()?;
    emitter.value_callbacks = emitter.emit_selected_value_callbacks()?;
    emitter.emit_actor_descriptors()?;
    emitter.emit_actor_codec_registration()?;
    emitter.emit_actor_ingress_adapters()?;
    // A caller cannot reserve the frame of a body that may be replaced.
    #[cfg(not(feature = "llvm"))]
    emitter.emit_functions(false)?;
    #[cfg(feature = "llvm")]
    emitter.emit_functions(debug::optimizes(machine) && reload.is_none())?;
    c_export::emit(&emitter)?;
    #[cfg(not(feature = "llvm"))]
    emitter.emit_entry(command_cleanup, false)?;
    #[cfg(feature = "llvm")]
    if reload.is_none_or(|plan| plan.generation == 0) {
        emitter.emit_entry(command_cleanup, reload.is_some())?;
    }
    #[cfg(feature = "llvm")]
    for callable in &physical.callables {
        let body = if callable.is_resumable {
            emitter.ramps.get(&callable.id)
        } else {
            emitter.functions.get(&callable.id)
        };
        if let Some(body) = body {
            symtab::tag_callable(*body, callable.id);
        }
    }
    #[cfg(feature = "llvm")]
    if let Some(plan) = reload {
        reload::emit(&emitter, plan)?;
    }
    #[cfg(feature = "llvm")]
    if let Some(export) = host {
        host::emit(&emitter, export)?;
    }
    // Forward references must resolve before the verifier walks the module.
    #[cfg(feature = "llvm")]
    if let Some(debug) = &emitter.debug {
        // LLVM drops the debug information of a body it inlines into a
        // function that has none, and a PDB doesn't name an internal function
        // that has none, so a stack trace calls it by its neighbour's name.
        if debug.optimized() || debug.codeview() {
            for function in emitter.llvm.get_functions() {
                if function.count_basic_blocks() > 0 && function.get_subprogram().is_none() {
                    debug.shim(ctx, function, &function.get_name().to_string_lossy());
                }
            }
        }
        debug.finalize();
    }
    c_abi::seal_c_scalar_widening(&emitter.llvm)?;
    runtime_abi::verify_imports_with_target(ctx, &emitter.llvm, &target_data, &triple_text)?;
    #[cfg(feature = "llvm")]
    keep_frames_walkable(&emitter.llvm);
    #[cfg(feature = "llvm")]
    verify_bounded(&emitter.llvm)?;
    Ok(emitter.llvm)
}

/// Keep a frame-pointer chain and asynchronous unwind tables through every
/// function the module defines, at every optimization level, so sampling
/// profilers, crash backtraces and debuggers can walk Hew frames either way.
/// Unwind tables do not depend on `-g`: LLVM would otherwise emit them only
/// for the functions debug information describes, and a `-g` image would lay
/// out its code at other addresses. Bodies LLVM later splits out of these
/// (coroutine resume and destroy parts) inherit both.
#[cfg(feature = "llvm")]
fn keep_frames_walkable(module: &Module<'_>) {
    let ctx = module.get_context();
    let frame_pointer = ctx.create_string_attribute("frame-pointer", "all");
    let unwind_table = ctx.create_enum_attribute(
        inkwell::attributes::Attribute::get_named_enum_kind_id("uwtable"),
        debug::uwtable_kind_async(),
    );
    for function in module.get_functions() {
        if function.count_basic_blocks() > 0 {
            function.add_attribute(inkwell::attributes::AttributeLoc::Function, frame_pointer);
            function.add_attribute(inkwell::attributes::AttributeLoc::Function, unwind_table);
        }
    }
}

/// Longest verifier report a diagnostic carries. LLVM prints every offending
/// instruction and metadata node in full; one bad debug type can repeat across
/// thousands of locals.
#[cfg(feature = "llvm")]
const VERIFY_REPORT_LIMIT: usize = 4096;

/// Verify `module`, reporting a failure as a bounded diagnostic that names the
/// failing functions. LLVM's own report is truncated to
/// [`VERIFY_REPORT_LIMIT`] bytes so a malformed module never floods stderr.
#[cfg(feature = "llvm")]
pub(crate) fn verify_bounded(module: &Module<'_>) -> CodegenResult<()> {
    let Err(report) = module.verify() else {
        return Ok(());
    };
    let report = report.to_string_lossy();
    let failing: Vec<String> = module
        .get_functions()
        .filter(|function| function.count_basic_blocks() > 0 && !function.verify(false))
        .take(4)
        .map(|function| function.get_name().to_string_lossy().into_owned())
        .collect();
    let mut message = String::new();
    if !failing.is_empty() {
        message.push_str("in function ");
        for (index, name) in failing.iter().enumerate() {
            if index > 0 {
                message.push_str(", ");
            }
            message.push('`');
            message.push_str(name);
            message.push('`');
        }
        message.push_str(": ");
    }
    if report.len() <= VERIFY_REPORT_LIMIT {
        message.push_str(report.trim_end());
    } else {
        let mut cut = VERIFY_REPORT_LIMIT;
        while !report.is_char_boundary(cut) {
            cut -= 1;
        }
        message.push_str(&report[..cut]);
        message.push_str(&format!(
            "\n... ({} more bytes of verifier output omitted)",
            report.len() - cut
        ));
    }
    Err(CodegenError::LlvmVerify(message))
}

/// The module-private array of compiled `*HewRegex` handles. Native module
/// constructors and destructors own these slots for both executables and
/// libraries; no source process entry is required.
const REGEX_HANDLES: &str = "hew_regex_handles";

/// The single tagged-variant carrier a runtime operation's result needs.
pub(super) fn variant_carrier(action: PhysicalRuntimeAction) -> CodegenResult<PhysicalVariantId> {
    match action.carrier {
        PhysicalRuntimeCarrier::Variant(id) => Ok(id),
        _ => Err(CodegenError::FailClosed(format!(
            "runtime operation `{:?}` has no optional result carrier",
            action.family
        ))),
    }
}

pub(super) fn regex_slot_count(module: &PhysicalModule) -> CodegenResult<Option<u32>> {
    if module.regex_patterns.is_empty() {
        return Ok(None);
    }
    u32::try_from(module.regex_patterns.len())
        .map(Some)
        .map_err(|_| CodegenError::FailClosed("regex literal count exceeds the ABI".into()))
}

pub(super) fn regex_handles<'ctx>(
    llvm: &Module<'ctx>,
) -> CodegenResult<inkwell::values::GlobalValue<'ctx>> {
    llvm.get_global(REGEX_HANDLES).ok_or_else(|| {
        CodegenError::FailClosed("physical module has regex literals but no handle array".into())
    })
}

impl<'ctx> ModuleEmitter<'ctx, '_> {
    pub(crate) fn layout(&self, ty: &ResolvedTy) -> CodegenResult<&PhysicalLayout> {
        target_layout(&self.module.target, ty)
    }

    pub(crate) fn callable_return_layout(
        &self,
        callable: &PhysicalCallable,
    ) -> CodegenResult<Option<&PhysicalLayout>> {
        callable_return_layout(&self.module.target, callable)
    }

    pub(crate) fn signature_return_layout(
        &self,
        signature: &hew_mir::physical::PhysicalCallSignature,
    ) -> CodegenResult<Option<&PhysicalLayout>> {
        signature_return_layout(&self.module.target, signature)
    }

    pub(super) fn emit_collection_value_descriptors(&self) -> CodegenResult<()> {
        for glue in &self.module.vector_glue {
            self.emit_value_descriptor(&vector_descriptor_symbol(glue.id), &glue.element)?;
        }
        for glue in &self.module.map_glue {
            self.emit_value_descriptor(&map_value_descriptor_symbol(glue.id), &glue.value)?;
        }
        for glue in &self.module.shared_glue {
            self.emit_value_descriptor(
                &format!("__hew_shared_payload_{}_layout", glue.id.0),
                &glue.payload,
            )?;
        }
        Ok(())
    }

    /// Give each checked literal one handle for the module's lifetime.
    /// Return the cleanup function when the command owns shutdown.
    fn emit_regex_lifecycle(&self) -> CodegenResult<Option<FunctionValue<'ctx>>> {
        let Some(count) = regex_slot_count(self.module)? else {
            return Ok(None);
        };
        let pointer = self.ctx.ptr_type(AddressSpace::default());
        let global = self
            .llvm
            .add_global(pointer.array_type(count), None, REGEX_HANDLES);
        global.set_linkage(Linkage::Private);
        global.set_initializer(&pointer.const_array(&vec![pointer.const_null(); count as usize]));
        let init = self.llvm.add_function(
            "__hew_regex_init",
            self.ctx.void_type().fn_type(&[], false),
            Some(Linkage::Internal),
        );
        let fini = self.llvm.add_function(
            "__hew_regex_fini",
            self.ctx.void_type().fn_type(&[], false),
            Some(Linkage::Internal),
        );
        let builder = self.ctx.create_builder();
        builder.position_at_end(self.ctx.append_basic_block(init, "entry"));
        self.emit_regex_compilation(&builder)?;
        if self.module.target.triple.contains("windows") {
            let register = get_or_declare_external(
                &self.llvm,
                "atexit",
                self.ctx.i32_type().fn_type(&[pointer.into()], false),
            )?;
            let status = builder
                .build_call(
                    register,
                    &[fini.as_global_value().as_pointer_value().into()],
                    "regex.cleanup.registration",
                )
                .llvm_ctx("register regex module cleanup")?
                .try_as_basic_value()
                .basic()
                .ok_or_else(|| CodegenError::FailClosed("atexit returned no status".into()))?
                .into_int_value();
            let failed = builder
                .build_int_compare(
                    IntPredicate::NE,
                    status,
                    self.ctx.i32_type().const_zero(),
                    "regex.cleanup.registration.failed",
                )
                .llvm_ctx("check regex cleanup registration")?;
            let registered = self.ctx.append_basic_block(init, "registered");
            let rejected = self.ctx.append_basic_block(init, "registration.failed");
            builder
                .build_conditional_branch(failed, rejected, registered)
                .llvm_ctx("admit regex cleanup registration")?;
            builder.position_at_end(rejected);
            let trap = Intrinsic::find("llvm.trap")
                .ok_or_else(|| {
                    CodegenError::FailClosed("LLVM trap intrinsic is unavailable".into())
                })?
                .get_declaration(&self.llvm, &[])
                .ok_or_else(|| CodegenError::FailClosed("LLVM trap declaration failed".into()))?;
            builder
                .build_call(trap, &[], "regex.cleanup.trap")
                .llvm_ctx("trap failed regex cleanup registration")?;
            builder
                .build_unreachable()
                .llvm_ctx("terminate failed regex cleanup registration")?;
            builder.position_at_end(registered);
        }
        builder
            .build_return(None)
            .llvm_ctx("finish regex literal initialization")?;
        builder.position_at_end(self.ctx.append_basic_block(fini, "entry"));
        let free = get_or_declare_external(
            &self.llvm,
            "hew_regex_free",
            self.ctx.void_type().fn_type(&[pointer.into()], false),
        )?;
        let array = pointer.array_type(count);
        for index in 0..count {
            let slot = unsafe {
                builder
                    .build_gep(
                        array,
                        global.as_pointer_value(),
                        &[
                            self.ctx.i64_type().const_zero(),
                            self.ctx.i64_type().const_int(u64::from(index), false),
                        ],
                        "regex.release.slot",
                    )
                    .llvm_ctx("address regex literal release slot")?
            };
            let handle = builder
                .build_load(pointer, slot, "regex.release.handle")
                .llvm_ctx("load regex literal release handle")?;
            builder
                .build_call(free, &[handle.into()], "")
                .llvm_ctx("release regex literal")?;
        }
        builder
            .build_return(None)
            .llvm_ctx("finish regex literal cleanup")?;

        if self.module.target.triple.contains("apple") {
            let init = self.emit_regex_lifecycle_section(
                init,
                "__hew_regex_ctor",
                "__DATA,__mod_init_func,mod_init_funcs",
            )?;
            let fini = self.emit_regex_lifecycle_section(
                fini,
                "__hew_regex_dtor",
                "__DATA,__mod_term_func,mod_term_funcs",
            )?;
            self.retain_regex_lifecycle_sections(&[init, fini]);
        } else if self.module.target.triple.contains("windows") {
            let init = self.emit_regex_lifecycle_section(init, "__hew_regex_ctor", ".CRT$XCU")?;
            self.retain_regex_lifecycle_sections(&[init]);
        } else if self.module.target.triple.starts_with("wasm") {
            // The loader runs constructors for both commands and libraries.
            // LLVM lowers global destructors to __cxa_atexit, which WASI side
            // modules cannot import. Commands release their slots in _start.
            let entry = self.ctx.struct_type(
                &[self.ctx.i32_type().into(), pointer.into(), pointer.into()],
                false,
            );
            let register = |name, function: FunctionValue<'ctx>| {
                let record = entry.const_named_struct(&[
                    self.ctx.i32_type().const_int(65535, false).into(),
                    function.as_global_value().as_pointer_value().into(),
                    pointer.const_null().into(),
                ]);
                let entries = entry.const_array(&[record]);
                let hook = self.llvm.add_global(entries.get_type(), None, name);
                hook.set_initializer(&entries);
                hook.set_linkage(Linkage::Appending);
            };
            register("llvm.global_ctors", init);
            if self.module.entry_callable.is_some() && self.module.target.triple.contains("wasi") {
                return Ok(Some(fini));
            }
            register("llvm.global_dtors", fini);
        } else {
            // This target machine emits LLVM global ctor/dtor tables as
            // legacy `.ctors`/`.dtors`, which the executable linker does not
            // execute. Use the native loader's ELF arrays explicitly.
            let init =
                self.emit_regex_lifecycle_section(init, "__hew_regex_ctor", ".init_array")?;
            let fini =
                self.emit_regex_lifecycle_section(fini, "__hew_regex_dtor", ".fini_array")?;
            self.retain_regex_lifecycle_sections(&[init, fini]);
        }
        Ok(None)
    }

    fn retain_regex_lifecycle_sections(&self, hooks: &[inkwell::values::GlobalValue<'ctx>]) {
        #[cfg(feature = "llvm")]
        use inkwell::values::AsValueRef;

        let pointer = self.ctx.ptr_type(AddressSpace::default());
        let entries = pointer.const_array(
            &hooks
                .iter()
                .map(|hook| hook.as_pointer_value())
                .collect::<Vec<_>>(),
        );
        let retained = self
            .llvm
            .add_global(entries.get_type(), None, "llvm.compiler.used");
        retained.set_initializer(&entries);
        retained.set_linkage(Linkage::Appending);
        #[cfg(feature = "llvm")]
        let metadata = c"llvm.metadata";
        // SAFETY: the global and section string are live for this call.
        #[cfg(feature = "llvm")]
        unsafe {
            inkwell::llvm_sys::core::LLVMSetSection(retained.as_value_ref(), metadata.as_ptr());
        }
    }

    #[cfg(not(feature = "llvm"))]
    fn emit_regex_lifecycle_section(
        &self,
        _: FunctionValue<'ctx>,
        name: &str,
        section: &str,
    ) -> CodegenResult<inkwell::values::GlobalValue<'ctx>> {
        Err(CodegenError::FailClosed(format!(
            "unsupported lifecycle section {section} for {name}"
        )))
    }

    #[cfg(feature = "llvm")]
    fn emit_regex_lifecycle_section(
        &self,
        function: FunctionValue<'ctx>,
        name: &str,
        section: &str,
    ) -> CodegenResult<inkwell::values::GlobalValue<'ctx>> {
        use inkwell::values::AsValueRef;

        let pointer = self.ctx.ptr_type(AddressSpace::default());
        let hook = self.llvm.add_global(pointer, None, name);
        hook.set_linkage(Linkage::Private);
        hook.set_initializer(&function.as_global_value().as_pointer_value());
        let section = std::ffi::CString::new(section)
            .map_err(|_| CodegenError::FailClosed("invalid regex lifecycle section".into()))?;
        // Inkwell rewrites Mach-O section names for the host. Set the exact
        // target section on the LLVM global, as actor codec registration does.
        // SAFETY: the global and section string are live for this call.
        unsafe {
            inkwell::llvm_sys::core::LLVMSetSection(hook.as_value_ref(), section.as_ptr());
        }
        Ok(hook)
    }

    /// Compile every regex literal into its slot. The checker already proved
    /// each pattern parses, so a null handle is an allocation failure: trap
    /// rather than let `hew_regex_match` read it as "no match".
    fn emit_regex_compilation(&self, builder: &Builder<'ctx>) -> CodegenResult<()> {
        let Some(count) = regex_slot_count(self.module)? else {
            return Ok(());
        };
        let handles = regex_handles(&self.llvm)?;
        let pointer = self.ctx.ptr_type(AddressSpace::default());
        let array_ty = pointer.array_type(count);
        let i32_ty = self.ctx.i32_type();
        let i64_ty = self.ctx.i64_type();
        let literal_new = get_or_declare_external(
            &self.llvm,
            "hew_string_literal_new",
            self.ctx
                .void_type()
                .fn_type(&[pointer.into(), i32_ty.into(), pointer.into()], false),
        )?;
        let compile = get_or_declare_external(
            &self.llvm,
            "hew_regex_compile",
            pointer.fn_type(&[pointer.into()], false),
        )?;
        let release = get_or_declare_external(
            &self.llvm,
            "hew_string_drop",
            self.ctx.void_type().fn_type(&[pointer.into()], false),
        )?;
        let text = builder
            .build_alloca(pointer, "regex.pattern")
            .llvm_ctx("allocate the regex pattern slot")?;
        for (index, pattern) in self.module.regex_patterns.iter().enumerate() {
            let len = u32::try_from(pattern.len()).map_err(|_| {
                CodegenError::FailClosed("regex pattern exceeds the u32 literal ABI".into())
            })?;
            let data = self.ctx.const_string(pattern.as_bytes(), false);
            let bytes = self
                .llvm
                .add_global(data.get_type(), None, "regex.pattern.bytes");
            bytes.set_linkage(Linkage::Private);
            bytes.set_constant(true);
            bytes.set_initializer(&data);
            builder
                .build_call(
                    literal_new,
                    &[
                        bytes.as_pointer_value().into(),
                        i32_ty.const_int(u64::from(len), false).into(),
                        text.into(),
                    ],
                    "",
                )
                .llvm_ctx("materialize a regex pattern string")?;
            let pattern_value = builder
                .build_load(pointer, text, "regex.pattern.value")
                .llvm_ctx("load the regex pattern string")?;
            let handle = builder
                .build_call(compile, &[pattern_value.into()], "regex.handle")
                .llvm_ctx("compile a regex literal")?
                .try_as_basic_value()
                .basic()
                .ok_or_else(|| {
                    CodegenError::FailClosed("hew_regex_compile returned no handle".into())
                })?
                .into_pointer_value();
            let valid = self.ctx.append_basic_block(
                builder
                    .get_insert_block()
                    .expect("regex init block")
                    .get_parent()
                    .expect("regex init function"),
                "regex.valid",
            );
            let failed = self.ctx.append_basic_block(
                builder
                    .get_insert_block()
                    .expect("regex init block")
                    .get_parent()
                    .expect("regex init function"),
                "regex.failed",
            );
            let missing = builder
                .build_is_null(handle, "regex.no_memory")
                .llvm_ctx("check compiled regex literal")?;
            builder
                .build_conditional_branch(missing, failed, valid)
                .llvm_ctx("admit compiled regex literal")?;
            builder.position_at_end(failed);
            let trap = Intrinsic::find("llvm.trap")
                .ok_or_else(|| {
                    CodegenError::FailClosed("LLVM trap intrinsic is unavailable".into())
                })?
                .get_declaration(&self.llvm, &[])
                .ok_or_else(|| CodegenError::FailClosed("LLVM trap declaration failed".into()))?;
            builder
                .build_call(trap, &[], "regex.literal.trap")
                .llvm_ctx("trap failed regex literal compilation")?;
            builder
                .build_unreachable()
                .llvm_ctx("terminate failed regex literal compilation")?;
            builder.position_at_end(valid);
            builder
                .build_call(release, &[pattern_value.into()], "")
                .llvm_ctx("release the regex pattern string")?;
            let slot = unsafe {
                builder
                    .build_gep(
                        array_ty,
                        handles.as_pointer_value(),
                        &[i64_ty.const_zero(), i64_ty.const_int(index as u64, false)],
                        "regex.slot",
                    )
                    .llvm_ctx("address a regex handle slot")?
            };
            builder
                .build_store(slot, handle)
                .llvm_ctx("store a compiled regex handle")?;
        }
        Ok(())
    }

    pub(super) fn code_owner(&self) -> PointerValue<'ctx> {
        code_owner_slot(self.ctx, &self.llvm)
    }

    pub(super) fn emit_value_descriptor(
        &self,
        name: &str,
        recipe: &PhysicalValueRecipe,
    ) -> CodegenResult<()> {
        let value =
            value_descriptor_value(self.ctx, self.target_data, &self.llvm, self.module, recipe)?;
        let global = self
            .llvm
            .get_global(name)
            .unwrap_or_else(|| self.llvm.add_global(value.get_type(), None, name));
        global.set_linkage(Linkage::Internal);
        global.set_constant(true);
        global.set_initializer(&value);
        Ok(())
    }

    /// All container slots use the same copy/drop ABI and value emitter.
    pub(super) fn value_descriptor(
        &self,
        _name: &str,
        recipe: &PhysicalValueRecipe,
    ) -> CodegenResult<inkwell::values::StructValue<'ctx>> {
        value_descriptor_value(self.ctx, self.target_data, &self.llvm, self.module, recipe)
    }

    pub(super) fn emit_value_drop_callback(
        &self,
        name: &str,
        layout: &PhysicalLayout,
        action: DestroyAction,
    ) -> CodegenResult<PointerValue<'ctx>> {
        Ok(emit_value_drop_function(
            self.ctx,
            self.target_data,
            &self.llvm,
            self.module,
            name,
            layout,
            action,
        )?
        .as_global_value()
        .as_pointer_value())
    }
}

/// Build the constant `HewValueLayout` struct for `recipe`, deduplicating its
/// `_clone` and `_drop` callback bodies across all descriptor sites.
pub(super) fn value_descriptor_value<'ctx>(
    ctx: &'ctx Context,
    target_data: &TargetData,
    llvm: &Module<'ctx>,
    module: &PhysicalModule,
    recipe: &PhysicalValueRecipe,
) -> CodegenResult<inkwell::values::StructValue<'ctx>> {
    let size_ty = ctx.ptr_sized_int_type(target_data, None);
    let pointer = ctx.ptr_type(AddressSpace::default());
    let descriptor_ty = value_descriptor_type(ctx, target_data);
    let layout = module
        .target
        .layout(&recipe.ty)
        .ok_or_else(|| CodegenError::FailClosed("value recipe has no target layout".into()))?;
    let clone = match recipe.clone {
        Some(CloneAction::Bitwise) | None => pointer.const_null(),
        Some(action) => {
            ensure_value_clone_callback(ctx, target_data, llvm, module, layout, action)?
                .as_global_value()
                .as_pointer_value()
        }
    };
    let drop = match recipe.destroy {
        None => pointer.const_null(),
        Some(action) => ensure_value_drop_callback(ctx, target_data, llvm, module, layout, action)?
            .as_global_value()
            .as_pointer_value(),
    };
    let ownership = if recipe.own == OwnKind::None {
        HewTypeOwnershipKind::Plain
    } else if recipe.ty == ResolvedTy::String {
        HewTypeOwnershipKind::String
    } else if recipe.ty == ResolvedTy::Bytes {
        HewTypeOwnershipKind::Bytes
    } else {
        HewTypeOwnershipKind::LayoutManaged
    };
    let release_flags = match recipe.destroy {
        Some(action) if module.releases.completes_in_place(action) => {
            hew_cabi::value::HewValueLayout::DIRECT_DROP
        }
        _ => 0,
    };
    Ok(runtime_abi::value_layout::RECORD.constant(
        descriptor_ty,
        &[
            (
                runtime_abi::value_layout::SIZE,
                size_ty.const_int(layout.size, false).into(),
            ),
            (
                runtime_abi::value_layout::ALIGN,
                size_ty.const_int(u64::from(layout.align), false).into(),
            ),
            (
                runtime_abi::value_layout::OWNERSHIP_KIND,
                ctx.i8_type().const_int(ownership as u64, false).into(),
            ),
            (
                runtime_abi::value_layout::RELEASE_FLAGS,
                ctx.i8_type()
                    .const_int(u64::from(release_flags), false)
                    .into(),
            ),
            (runtime_abi::value_layout::CLONE_FN, clone.into()),
            (runtime_abi::value_layout::DROP_FN, drop.into()),
            (
                runtime_abi::value_layout::RELEASE_START,
                match recipe.destroy {
                    Some(action) if module.releases.suspends(action) => {
                        release::callback(ctx, target_data, llvm, module, layout, action)?
                            .as_global_value()
                            .as_pointer_value()
                    }
                    _ => pointer.const_null(),
                }
                .into(),
            ),
            (
                runtime_abi::value_layout::CODE_OWNER,
                code_owner_slot(ctx, llvm).into(),
            ),
            (
                runtime_abi::value_layout::MANAGED,
                managed::managed_descriptor_for(module, llvm, &recipe.ty)?.into(),
            ),
        ],
    ))
}

fn append_layout_key(out: &mut String, layout: &PhysicalLayout) {
    use std::fmt::Write as _;

    let _ = write!(out, ".{}.{}", layout.size, layout.align);
    match &layout.repr {
        PhysicalRepr::Unit => out.push_str(".u"),
        PhysicalRepr::Integer { bits } => {
            let _ = write!(out, ".i{bits}");
        }
        PhysicalRepr::Float { bits } => {
            let _ = write!(out, ".f{bits}");
        }
        PhysicalRepr::Pointer => out.push_str(".p"),
        PhysicalRepr::Array { element, len } => {
            let _ = write!(out, ".a{len}");
            append_layout_key(out, element);
        }
        PhysicalRepr::Vector { element, len } => {
            let _ = write!(out, ".v{len}");
            append_layout_key(out, element);
        }
        PhysicalRepr::Struct(fields) => {
            let _ = write!(out, ".s{}", fields.len());
            for field in fields {
                append_layout_key(out, field);
            }
        }
    }
}

fn require_matching_glue_layout(
    module: &PhysicalModule,
    ty: &ResolvedTy,
    layout: &PhysicalLayout,
    kind: &str,
) -> CodegenResult<()> {
    let expected = module
        .target
        .layout(ty)
        .ok_or_else(|| CodegenError::FailClosed(format!("{kind} glue lacks target layout")))?;
    if expected != layout {
        return Err(CodegenError::FailClosed(format!(
            "{kind} callback layout disagrees with target layout"
        )));
    }
    Ok(())
}

fn value_clone_symbol(
    module: &PhysicalModule,
    layout: &PhysicalLayout,
    action: CloneAction,
) -> CodegenResult<String> {
    let mut symbol = match action {
        CloneAction::Encoding(hew_mir::physical::EncodingFormat::Json) => {
            "hew.val.clone.json".to_string()
        }
        CloneAction::Encoding(hew_mir::physical::EncodingFormat::Yaml) => {
            "hew.val.clone.yaml".to_string()
        }
        CloneAction::Encoding(hew_mir::physical::EncodingFormat::Toml) => {
            "hew.val.clone.toml".to_string()
        }
        CloneAction::Callable => "hew.val.clone.callable".to_string(),
        CloneAction::TraitObjectRetain => "hew.val.clone.dyn.shared".to_string(),
        CloneAction::User(id) => format!("hew.val.clone.user.{}", id.0),
        CloneAction::Bitwise => {
            return Err(CodegenError::FailClosed(
                "bitwise clone has no value clone callback".into(),
            ));
        }
        CloneAction::TraitObjectDetach => {
            return Err(CodegenError::FailClosed(
                "only an explicit clone detaches a trait object".into(),
            ));
        }
        CloneAction::StringRetain => "hew.val.clone.string".to_string(),
        CloneAction::BytesRetain => "hew.val.clone.bytes".to_string(),
        CloneAction::ActorRetain => "hew.val.clone.actor".to_string(),
        CloneAction::ChildrenRetain => "hew.val.clone.children".to_string(),
        CloneAction::RcRetain => "hew.val.clone.rc".to_string(),
        CloneAction::WeakRetain => "hew.val.clone.weak".to_string(),
        CloneAction::Aggregate(id) => {
            let glue = module
                .aggregate_glue
                .get(id.0 as usize)
                .filter(|glue| glue.id == id)
                .ok_or_else(|| {
                    CodegenError::FailClosed("unknown physical aggregate glue".into())
                })?;
            require_matching_glue_layout(module, &glue.ty, layout, "aggregate")?;
            return Ok(format!("hew.val.clone.agg.{}", id.0));
        }
        CloneAction::Variant(id) => {
            let glue = module
                .variant_glue
                .get(id.0 as usize)
                .filter(|glue| glue.id == id)
                .ok_or_else(|| CodegenError::FailClosed("unknown physical variant glue".into()))?;
            require_matching_glue_layout(module, &glue.ty, layout, "variant")?;
            return Ok(format!("hew.val.clone.var.{}", id.0));
        }
        CloneAction::Vector(id) => {
            module
                .vector_glue
                .get(id.0 as usize)
                .filter(|glue| glue.id == id)
                .ok_or_else(|| CodegenError::FailClosed("unknown physical vector glue".into()))?;
            "hew.val.clone.vec".to_string()
        }
        CloneAction::Array(id) => {
            module
                .vector_glue
                .get(id.0 as usize)
                .filter(|glue| glue.id == id)
                .ok_or_else(|| CodegenError::FailClosed("unknown physical vector glue".into()))?;
            "hew.val.clone.arr".to_string()
        }
        CloneAction::Map(id) => {
            module
                .map_glue
                .get(id.0 as usize)
                .filter(|glue| glue.id == id)
                .ok_or_else(|| CodegenError::FailClosed("unknown physical map glue".into()))?;
            "hew.val.clone.map".to_string()
        }
        CloneAction::Set(id) => {
            module
                .set_glue
                .get(id.0 as usize)
                .filter(|glue| glue.id == id)
                .ok_or_else(|| CodegenError::FailClosed("unknown physical set glue".into()))?;
            "hew.val.clone.set".to_string()
        }
    };
    append_layout_key(&mut symbol, layout);
    Ok(symbol)
}

fn value_drop_symbol(
    module: &PhysicalModule,
    layout: &PhysicalLayout,
    action: DestroyAction,
) -> CodegenResult<String> {
    let mut symbol = match action {
        DestroyAction::Resource(id) => {
            let resource = module.resources.get(id.0 as usize).ok_or_else(|| {
                CodegenError::FailClosed("resource drop lacks its verified contract".into())
            })?;
            require_matching_glue_layout(module, &resource.ty, layout, "resource")?;
            return Ok(format!("hew.val.drop.res.{}", id.0));
        }
        DestroyAction::EndHandle => "hew.val.drop.handle".to_string(),
        DestroyAction::TraitObject => "hew.val.drop.dyn".to_string(),
        DestroyAction::SharedTraitObject => "hew.val.drop.dyn.shared".to_string(),
        DestroyAction::Encoding(hew_mir::physical::EncodingFormat::Json) => {
            "hew.val.drop.json".to_string()
        }
        DestroyAction::Encoding(hew_mir::physical::EncodingFormat::Yaml) => {
            "hew.val.drop.yaml".to_string()
        }
        DestroyAction::Encoding(hew_mir::physical::EncodingFormat::Toml) => {
            "hew.val.drop.toml".to_string()
        }
        DestroyAction::Callable => "hew.val.drop.callable".to_string(),
        DestroyAction::StringRelease => "hew.val.drop.string".to_string(),
        DestroyAction::BytesRelease => "hew.val.drop.bytes".to_string(),
        DestroyAction::ActorRelease => "hew.val.drop.actor".to_string(),
        DestroyAction::ChildrenRelease => "hew.val.drop.children".to_string(),
        DestroyAction::StartKeysRelease => "hew.val.drop.start_keys".to_string(),
        DestroyAction::RcRelease(id) => {
            module
                .shared_glue
                .get(id.0 as usize)
                .filter(|glue| glue.id == id)
                .ok_or_else(|| CodegenError::FailClosed("unknown physical shared glue".into()))?;
            "hew.val.drop.rc".to_string()
        }
        DestroyAction::WeakRelease => "hew.val.drop.weak".to_string(),
        DestroyAction::Aggregate(id) => {
            let glue = module
                .aggregate_glue
                .get(id.0 as usize)
                .filter(|glue| glue.id == id)
                .ok_or_else(|| {
                    CodegenError::FailClosed("unknown physical aggregate glue".into())
                })?;
            require_matching_glue_layout(module, &glue.ty, layout, "aggregate")?;
            return Ok(format!("hew.val.drop.agg.{}", id.0));
        }
        DestroyAction::Variant(id) => {
            let glue = module
                .variant_glue
                .get(id.0 as usize)
                .filter(|glue| glue.id == id)
                .ok_or_else(|| CodegenError::FailClosed("unknown physical variant glue".into()))?;
            require_matching_glue_layout(module, &glue.ty, layout, "variant")?;
            return Ok(format!("hew.val.drop.var.{}", id.0));
        }
        DestroyAction::Vector(id) => {
            module
                .vector_glue
                .get(id.0 as usize)
                .filter(|glue| glue.id == id)
                .ok_or_else(|| CodegenError::FailClosed("unknown physical vector glue".into()))?;
            if module.releases.runs_user_code(action) {
                "hew.val.drop.vec".to_string()
            } else {
                "hew.val.drop.vec.walk".to_string()
            }
        }
        DestroyAction::Array(id) => {
            module
                .vector_glue
                .get(id.0 as usize)
                .filter(|glue| glue.id == id)
                .ok_or_else(|| CodegenError::FailClosed("unknown physical vector glue".into()))?;
            if module.releases.runs_user_code(action) {
                "hew.val.drop.arr".to_string()
            } else {
                "hew.val.drop.arr.walk".to_string()
            }
        }
        DestroyAction::Map(id) => {
            module
                .map_glue
                .get(id.0 as usize)
                .filter(|glue| glue.id == id)
                .ok_or_else(|| CodegenError::FailClosed("unknown physical map glue".into()))?;
            if module.releases.runs_user_code(action) {
                "hew.val.drop.map".to_string()
            } else {
                "hew.val.drop.map.walk".to_string()
            }
        }
        DestroyAction::Set(id) => {
            module
                .set_glue
                .get(id.0 as usize)
                .filter(|glue| glue.id == id)
                .ok_or_else(|| CodegenError::FailClosed("unknown physical set glue".into()))?;
            if module.releases.runs_user_code(action) {
                "hew.val.drop.set".to_string()
            } else {
                "hew.val.drop.set.walk".to_string()
            }
        }
    };
    append_layout_key(&mut symbol, layout);
    Ok(symbol)
}

fn require_internal_callback<'ctx>(
    function: FunctionValue<'ctx>,
    symbol: &str,
) -> CodegenResult<FunctionValue<'ctx>> {
    if function.get_linkage() != Linkage::Internal || function.count_basic_blocks() == 0 {
        return Err(CodegenError::FailClosed(format!(
            "internal value callback `{symbol}` collides with a non-internal declaration"
        )));
    }
    Ok(function)
}

pub(super) fn ensure_value_clone_callback<'ctx>(
    ctx: &'ctx Context,
    target_data: &TargetData,
    llvm: &Module<'ctx>,
    module: &PhysicalModule,
    layout: &PhysicalLayout,
    action: CloneAction,
) -> CodegenResult<FunctionValue<'ctx>> {
    let symbol = value_clone_symbol(module, layout, action)?;
    if let Some(function) = llvm.get_function(&symbol) {
        return require_internal_callback(function, &symbol);
    }
    emit_value_clone_function(ctx, target_data, llvm, module, &symbol, layout, action)
}

pub(super) fn ensure_value_drop_callback<'ctx>(
    ctx: &'ctx Context,
    target_data: &TargetData,
    llvm: &Module<'ctx>,
    module: &PhysicalModule,
    layout: &PhysicalLayout,
    action: DestroyAction,
) -> CodegenResult<FunctionValue<'ctx>> {
    let symbol = value_drop_symbol(module, layout, action)?;
    if let Some(function) = llvm.get_function(&symbol) {
        return require_internal_callback(function, &symbol);
    }
    emit_value_drop_function(ctx, target_data, llvm, module, &symbol, layout, action)
}

fn emit_value_clone_function<'ctx>(
    ctx: &'ctx Context,
    target_data: &TargetData,
    llvm: &Module<'ctx>,
    module: &PhysicalModule,
    name: &str,
    layout: &PhysicalLayout,
    action: CloneAction,
) -> CodegenResult<FunctionValue<'ctx>> {
    let pointer = ctx.ptr_type(AddressSpace::default());
    let function = llvm.add_function(
        name,
        ctx.i32_type()
            .fn_type(&[pointer.into(), pointer.into()], false),
        Some(Linkage::Internal),
    );
    let builder = ctx.create_builder();
    let entry = ctx.append_basic_block(function, "entry");
    let body = ctx.append_basic_block(function, "body");
    builder.position_at_end(entry);
    builder
        .build_unconditional_branch(body)
        .llvm_ctx("enter element clone")?;
    builder.position_at_end(body);
    let emitter = ValueEmitter {
        module,
        target_data,
        ctx,
        llvm,
        builder: &builder,
        value: function,
        fault_sink: None,
        node_walk: None,
    };
    let source = function
        .get_nth_param(0)
        .ok_or_else(|| CodegenError::FailClosed("element clone lacks source parameter".into()))?
        .into_pointer_value();
    let destination = function
        .get_nth_param(1)
        .ok_or_else(|| {
            CodegenError::FailClosed("element clone lacks destination parameter".into())
        })?
        .into_pointer_value();
    if action == CloneAction::Callable {
        let clone = callable::callable_clone_function(ctx, llvm)?;
        let status = builder
            .build_call(
                clone,
                &[source.into(), destination.into()],
                "callable.clone.status",
            )
            .llvm_ctx("copy nested callable environment")?
            .try_as_basic_value()
            .basic()
            .ok_or_else(|| CodegenError::FailClosed("callable clone returned no status".into()))?;
        builder
            .build_return(Some(&status))
            .llvm_ctx("forward callable value clone status")?;
        return Ok(function);
    }
    let original = builder
        .build_load(llvm_type(ctx, &layout.repr)?, source, "element.source")
        .llvm_ctx("load borrowed value")?;
    let failure = emitter
        .calls_clone(action)
        .then(|| emitter.glue_clone_failure())
        .transpose()?;
    let cloned = emitter.clone_with_failure(original, layout, action, failure)?;
    builder
        .build_store(destination, cloned)
        .llvm_ctx("initialize copied value")?;
    builder
        .build_return(Some(&ctx.i32_type().const_zero()))
        .llvm_ctx("finish element clone")?;
    Ok(function)
}

fn emit_value_drop_function<'ctx>(
    ctx: &'ctx Context,
    target_data: &TargetData,
    llvm: &Module<'ctx>,
    module: &PhysicalModule,
    name: &str,
    layout: &PhysicalLayout,
    action: DestroyAction,
) -> CodegenResult<FunctionValue<'ctx>> {
    let pointer = ctx.ptr_type(AddressSpace::default());
    let function = llvm.add_function(
        name,
        ctx.void_type().fn_type(&[pointer.into()], false),
        Some(Linkage::Internal),
    );
    let builder = ctx.create_builder();
    let entry = ctx.append_basic_block(function, "entry");
    let body = ctx.append_basic_block(function, "body");
    builder.position_at_end(entry);
    builder
        .build_unconditional_branch(body)
        .llvm_ctx("enter element destruction")?;
    builder.position_at_end(body);
    let emitter = ValueEmitter {
        module,
        target_data,
        ctx,
        llvm,
        builder: &builder,
        value: function,
        fault_sink: None,
        node_walk: None,
    };
    let source = function
        .get_nth_param(0)
        .ok_or_else(|| CodegenError::FailClosed("element drop lacks source parameter".into()))?
        .into_pointer_value();
    let value = builder
        .build_load(llvm_type(ctx, &layout.repr)?, source, "element.owner")
        .llvm_ctx("load owned value")?;
    emitter.destroy_loaded_value(value, layout, action)?;
    // Destruction releases the value's children. The caller owns the slot.
    builder
        .build_return(None)
        .llvm_ctx("finish element destruction")?;
    Ok(function)
}

impl<'ctx> ModuleEmitter<'ctx, '_> {
    pub(super) fn declare_functions(&mut self, whole_program: bool) -> CodegenResult<()> {
        let ptr = self.ctx.ptr_type(AddressSpace::default());
        for callable in &self.module.callables {
            if callable.failure_domain != hew_types::CallableFailureDomain::HewFault {
                return Err(CodegenError::FailClosed(
                    "Hew bodies require the explicit recoverable fault ABI".into(),
                ));
            }
            let mut params = callable
                .params
                .iter()
                .map(|param| match param.carrier {
                    ParamCarrier::Direct => {
                        llvm_type(self.ctx, &self.layout(&param.ty)?.repr).map(Into::into)
                    }
                    ParamCarrier::Indirect => Ok(ptr.into()),
                })
                .collect::<CodegenResult<Vec<BasicMetadataTypeEnum<'ctx>>>>()?;
            if callable.has_return_slot() {
                params.push(ptr.into());
            }
            params.push(ptr.into());
            let function_type = self.ctx.i32_type().fn_type(&params, false);
            let symbol = emitted_symbol(self.module, callable);
            // The entry body is called from the C entry by its own symbol.
            let internal = whole_program && self.module.entry_callable != Some(callable.id);
            let function = self.llvm.add_function(
                &symbol,
                function_type,
                internal.then_some(Linkage::Internal),
            );
            if internal && !callable.is_resumable {
                self.mark_internal_params(callable, function, params.len())?;
            }
            self.functions.insert(callable.id, function);
            if callable.is_resumable {
                params.push(ptr.into());
                let ramp = self.llvm.add_function(
                    &format!("{symbol}$resume"),
                    ptr.fn_type(&params, false),
                    Some(Linkage::Internal),
                );
                self.ramps.insert(callable.id, ramp);
            }
        }
        Ok(())
    }

    /// Tells LLVM what the private ABI guarantees about an internal body's
    /// pointer parameters and out-params.
    ///
    /// - `result_out` and `fault_out` always name distinct, live, aligned
    ///   storage that nothing else the body can reach refers to, and the body
    ///   only stores to them without reading or escaping their addresses.
    /// - Indirect input parameters with non-zero layout size always point to
    ///   live, aligned, dereferenceable caller storage (zero-sized actor
    ///   states may be null, so size-0 parameters omit pointer-validity attrs).
    /// - Non-`BorrowMut` indirect parameters (`ReadOnly`, `Borrow`, `Consume`)
    ///   are loaded once in the entry prologue into local slots and never
    ///   written through or escaped, so `readonly` and `captures(none)` hold.
    /// - `noalias` is omitted on input parameters because a `Borrow` argument
    ///   may alias another `Borrow` argument or a field of a `BorrowMut`
    ///   receiver (e.g. an actor method borrowing its own state field), and
    ///   `captures(none)` is omitted on `BorrowMut` because its slot pointer
    ///   is passed directly to runtime helpers.
    /// - `captures(none)` is omitted on `wasm*` targets (matching `llvm.rs`'s
    ///   pre-split policy) so `coro-split` keeps non-escaping aggregate
    ///   temporaries (such as a base-case ask's `Result<_, ActorError>`) in the
    ///   heap coroutine frame rather than sinking them onto `.resume`'s linear-
    ///   memory shadow stack (1 MiB on WASI, HEW-SPEC-2026 §2.2). At O2,
    ///   `default<O2>` can still infer `captures(none)` after `coro-split`.
    ///
    /// Only internal non-resumable bodies of a whole-program image get these
    /// facts, because there every caller is generated in this module.
    fn mark_internal_params(
        &self,
        callable: &PhysicalCallable,
        function: FunctionValue<'ctx>,
        param_count: usize,
    ) -> CodegenResult<()> {
        let emit_captures = !self.module.target.triple.starts_with("wasm");
        let add_attr = |index: u32, name: &str, value: u64| {
            function.add_attribute(
                AttributeLoc::Param(index),
                self.ctx
                    .create_enum_attribute(Attribute::get_named_enum_kind_id(name), value),
            );
        };
        for (index, param) in callable.params.iter().enumerate() {
            if param.carrier != ParamCarrier::Indirect {
                continue;
            }
            let index = u32::try_from(index)
                .map_err(|_| CodegenError::FailClosed("body has too many parameters".into()))?;
            let layout = self.layout(&param.ty)?;
            if layout.size > 0 {
                for (name, value) in [
                    ("nonnull", 0),
                    ("noundef", 0),
                    ("align", u64::from(layout.align)),
                    ("dereferenceable", layout.size),
                ] {
                    add_attr(index, name, value);
                }
            }
            if param.passing != hew_mir::physical::SemParamPassing::BorrowMut {
                add_attr(index, "readonly", 0);
                if emit_captures {
                    add_attr(index, "captures", 0);
                }
            }
        }
        let pointer_bytes = u64::from(self.target_data.get_pointer_byte_size(None));
        let fault = (param_count - 1, pointer_bytes, pointer_bytes);
        let result = callable
            .has_return_slot()
            .then(|| self.callable_return_layout(callable))
            .transpose()?
            .flatten()
            .filter(|layout| layout.size > 0)
            .map(|layout| (param_count - 2, layout.size, u64::from(layout.align)));
        for (index, size, align) in result.into_iter().chain([fault]) {
            let index = u32::try_from(index)
                .map_err(|_| CodegenError::FailClosed("body has too many parameters".into()))?;
            for (name, value) in [
                ("noalias", 0),
                ("nonnull", 0),
                ("noundef", 0),
                ("writeonly", 0),
                ("align", align),
                ("dereferenceable", size),
            ] {
                add_attr(index, name, value);
            }
            if emit_captures {
                add_attr(index, "captures", 0);
            }
        }
        Ok(())
    }

    fn emit_functions(&self, place_frames: bool) -> CodegenResult<()> {
        let mut plans = BTreeMap::new();
        // Only authored physical bodies have a named first segment. Generated
        // native adapters retain their existing entry and allocation protocol.
        let bodies: std::collections::BTreeSet<_> = self
            .module
            .functions
            .iter()
            .map(|function| function.callable)
            .collect();
        for function in &self.module.functions {
            if self.ramps.contains_key(&function.callable) && self.module.coverage.is_empty() {
                let mut plan = function.loop_plan(self.module);
                if place_frames {
                    plan.calls.retain(|_, callee| bodies.contains(callee));
                } else {
                    plan.calls.clear();
                }
                if !plan.chunks.is_empty() || !plan.calls.is_empty() {
                    plans.insert(function.callable, plan);
                }
            }
        }
        for function in &self.module.functions {
            let callable = callable(self.module, function.callable)?;
            let values = if callable.is_resumable {
                &self.ramps
            } else {
                &self.functions
            };
            let value = *values.get(&function.callable).ok_or_else(|| {
                CodegenError::FailClosed(format!(
                    "physical callable {} has no LLVM declaration",
                    function.callable.0
                ))
            })?;
            let plan = plans.remove(&function.callable).unwrap_or_default();
            // A ramp that ran the body up to its first suspension would hold
            // a third copy of it beside the resume and destroy clones. Every
            // authored body instead suspends at entry and its ramp resumes it
            // once, so the body is emitted only in its resume part.
            FunctionEmitter::new(
                self,
                function,
                callable,
                value,
                callable.is_resumable && self.module.coverage.is_empty(),
            )?
            .emit(&plan)?;
            if callable.is_resumable {
                self.emit_sync_wrapper(callable)?;
            } else if callable.is_authored_close {
                self.scope_ordinary_close(value)?;
            }
        }
        Ok(())
    }

    /// Run an authored `close` that is an ordinary function in a cleanup
    /// invocation of its own, entered at its first instruction and left at
    /// each return, so its polls and waits see the cleanup's cancellation
    /// rather than its cancelled owner's.
    fn scope_ordinary_close(&self, value: FunctionValue<'ctx>) -> CodegenResult<()> {
        let pointer = self.ctx.ptr_type(AddressSpace::default());
        let enter = get_or_declare_external(
            &self.llvm,
            "hew_stackful_close_enter",
            pointer.fn_type(&[], false),
        )?;
        let leave = get_or_declare_external(
            &self.llvm,
            "hew_stackful_close_leave",
            self.ctx.void_type().fn_type(&[pointer.into()], false),
        )?;
        let entry = value
            .get_first_basic_block()
            .ok_or_else(|| CodegenError::FailClosed("close body has no entry".into()))?;
        let builder = self.ctx.create_builder();
        match entry.get_first_instruction() {
            Some(first) => builder.position_before(&first),
            None => builder.position_at_end(entry),
        }
        let outer = suspend::call_value(&builder, enter, &[], "close.outer")?;
        for block in value.get_basic_blocks() {
            let Some(terminator) = block.get_terminator() else {
                continue;
            };
            if terminator.get_opcode() == inkwell::values::InstructionOpcode::Return {
                builder.position_before(&terminator);
                c_abi::emit_call(&builder, leave, &[outer.into()], "")?;
            }
        }
        Ok(())
    }

    fn emit_entry(
        &self,
        command_cleanup: Option<FunctionValue<'ctx>>,
        replaceable: bool,
    ) -> CodegenResult<()> {
        if !self.module.test_entries.is_empty() {
            return self.emit_test_dispatcher();
        }
        #[cfg(not(feature = "llvm"))]
        debug_assert!(!replaceable);
        let Some(entry_id) = self.module.entry_callable else {
            return Ok(());
        };
        let plan = self.module.entry_exit_plan.as_ref().ok_or_else(|| {
            CodegenError::FailClosed("physical executable entry has no typed exit plan".into())
        })?;
        // A WASI module exports `main` itself; a native image names its C
        // entry apart from the Hew `main`, and the link aliases `main` to it.
        let wasm = self.module.target.triple.starts_with("wasm32");
        let wrapper = self.llvm.add_function(
            if wasm { "main" } else { C_ENTRY_DEBUG_NAME },
            self.ctx.i32_type().fn_type(&[], false),
            Some(Linkage::External),
        );
        let entry = self.ctx.append_basic_block(wrapper, "entry");
        let builder = self.ctx.create_builder();
        builder.position_at_end(entry);
        // Process settings apply before the first user instruction, even
        // in a WASI command without a scheduler.
        self.emit_image_registration(&builder)?;
        self.emit_process_runtime_start(&builder, wrapper)?;
        self.emit_actor_observe_registration(&builder, str::to_owned)?;
        #[cfg(feature = "llvm")]
        if replaceable {
            reload::start(self, &builder)?;
        }
        self.emit_selected_entry_body(&builder, wrapper, entry_id, plan.action.clone())?;
        if self.module.target.triple.contains("wasi") {
            self.emit_wasi_command_start(wrapper, command_cleanup)?;
        }
        #[cfg(feature = "llvm")]
        if let Some(debug) = &self.debug {
            debug.shim(self.ctx, wrapper, C_ENTRY_DEBUG_NAME);
        }
        Ok(())
    }

    /// Hand the image's debug tables to the runtime and check that the runtime
    /// is from the Hew release that compiled this image, before anything else
    /// runs. A program linked against the shared runtime cannot override the
    /// library's own table symbols, so registration is how its tables reach
    /// the runtime; a statically linked program registers the same tables its
    /// link already bound. A runtime from another release exits the process
    /// inside the call, so the entry block stays unsplit and keeps its
    /// allocas.
    fn emit_image_registration(&self, builder: &Builder<'ctx>) -> CodegenResult<()> {
        let ptr = self.ctx.ptr_type(AddressSpace::default());
        let register = get_or_declare_external(
            &self.llvm,
            "hew_image_register",
            self.ctx.void_type().fn_type(
                &[ptr.into(), ptr.into(), ptr.into(), ptr.into(), ptr.into()],
                false,
            ),
        )?;
        let version = builder
            .build_global_string_ptr(env!("CARGO_PKG_VERSION"), "hew.compiler.version")
            .llvm_ctx("emit compiler release")?
            .as_pointer_value();
        let table = |name: &str| {
            self.llvm
                .get_global(name)
                .map_or_else(|| ptr.const_null(), |global| global.as_pointer_value())
                .into()
        };
        builder
            .build_call(
                register,
                &[
                    version.into(),
                    table(hew_debug_abi::FILE_TABLE_SYMBOL),
                    table(hew_debug_abi::SITE_TABLE_SYMBOL),
                    table(hew_debug_abi::SYMTAB_SYMBOL),
                    table(hew_debug_abi::HAS_DEBUG_INFO_SYMBOL),
                ],
                "",
            )
            .llvm_ctx("register image with the runtime")?;
        Ok(())
    }

    fn emit_selected_entry_body(
        &self,
        builder: &Builder<'ctx>,
        wrapper: FunctionValue<'ctx>,
        entry_id: CallableId,
        action: EntryExitAction,
    ) -> CodegenResult<()> {
        let callable = callable(self.module, entry_id)?;
        if !callable.params.is_empty() {
            return Err(CodegenError::FailClosed(
                "physical process entry must be parameterless".into(),
            ));
        }
        let body = *self.functions.get(&entry_id).ok_or_else(|| {
            CodegenError::FailClosed("physical process entry has no LLVM body".into())
        })?;
        let success = self.ctx.append_basic_block(wrapper, "success");
        let failure = self.ctx.append_basic_block(wrapper, "failure");
        let result = if let Some(layout) = self.callable_return_layout(callable)? {
            Some(
                builder
                    .build_alloca(llvm_type(self.ctx, &layout.repr)?, "entry.result")
                    .llvm_ctx("allocate physical entry result")?,
            )
        } else {
            None
        };
        let fault = builder
            .build_alloca(self.ctx.ptr_type(AddressSpace::default()), "entry.fault")
            .llvm_ctx("allocate physical entry fault")?;
        builder
            .build_store(
                fault,
                self.ctx.ptr_type(AddressSpace::default()).const_null(),
            )
            .llvm_ctx("initialize physical entry fault")?;
        let status = if callable.is_resumable || !self.module.target.stackful_polls() {
            let mut args = Vec::<BasicMetadataValueEnum<'ctx>>::new();
            if let Some(result) = result {
                args.push(result.into());
            }
            args.push(fault.into());
            builder
                .build_call(body, &args, "entry.status")
                .llvm_ctx("call physical process entry")?
                .try_as_basic_value()
                .basic()
                .ok_or_else(|| CodegenError::FailClosed("physical body returned no status".into()))?
                .into_int_value()
        } else {
            // An ordinary `main` still runs as the process root, so a shutdown
            // deadline cancels it at its polls and its turn has a pooled stack.
            let pointer = self.ctx.ptr_type(AddressSpace::default());
            self.emit_root_invocation(
                builder,
                callable,
                pointer.const_null(),
                result.unwrap_or_else(|| pointer.const_null()),
                fault,
            )?
        };
        let ok = builder
            .build_int_compare(
                IntPredicate::EQ,
                status,
                self.ctx.i32_type().const_zero(),
                "entry.ok",
            )
            .llvm_ctx("compare physical entry status")?;
        builder
            .build_conditional_branch(ok, success, failure)
            .llvm_ctx("branch on physical entry status")?;

        builder.position_at_end(failure);
        let fault_value = builder
            .build_load(
                self.ctx.ptr_type(AddressSpace::default()),
                fault,
                "entry.fault.value",
            )
            .llvm_ctx("load physical entry fault")?
            .into_pointer_value();
        let report = external_fault_report_entry(self.ctx, &self.llvm)?;
        let failed = builder
            .build_call(report, &[fault_value.into()], "entry.fault.report")
            .llvm_ctx("report physical entry fault")?
            .try_as_basic_value()
            .basic()
            .ok_or_else(|| CodegenError::FailClosed("entry report returned no exit code".into()))?
            .into_int_value();
        let drop = external_fault_drop(self.ctx, &self.llvm)?;
        builder
            .build_call(drop, &[fault_value.into()], "entry.fault.drop")
            .llvm_ctx("drop physical entry fault")?;
        // The runtime classifies requested shutdown cancellation and real faults.
        // Finalization still incorporates outstanding actor failures.
        let failed = self.emit_process_runtime_finish(builder, failed)?;
        builder
            .build_return(Some(&failed))
            .llvm_ctx("return physical failure status")?;

        builder.position_at_end(success);
        let exit = emit_entry_success(
            self.ctx,
            builder,
            &self.module.target,
            result,
            action,
            callable,
        )?;
        let exit = self.emit_process_runtime_finish(builder, exit)?;
        builder
            .build_return(Some(&exit))
            .llvm_ctx("return physical process status")?;
        Ok(())
    }

    /// One native executable contains every selected test body, but enters
    /// exactly one of them per child process. An invalid ordinal never calls a
    /// source function.
    fn emit_test_dispatcher(&self) -> CodegenResult<()> {
        if self.module.entry_callable.is_some() || self.module.entry_exit_plan.is_some() {
            return Err(CodegenError::FailClosed(
                "test dispatcher conflicts with a process entry".into(),
            ));
        }
        if self.module.target.triple.starts_with("wasm32") {
            return Err(CodegenError::FailClosed(
                "native test dispatcher cannot target WASI".into(),
            ));
        }
        let wrapper = self.llvm.add_function(
            C_ENTRY_DEBUG_NAME,
            self.ctx.i32_type().fn_type(&[], false),
            Some(Linkage::External),
        );
        let entry = self.ctx.append_basic_block(wrapper, "entry");
        let invalid = self
            .ctx
            .append_basic_block(wrapper, "invalid.test.selection");
        let cases = self
            .module
            .test_entries
            .iter()
            .enumerate()
            .map(|(ordinal, _)| {
                (
                    self.ctx.i64_type().const_int(ordinal as u64, false),
                    self.ctx
                        .append_basic_block(wrapper, &format!("test.{ordinal}")),
                )
            })
            .collect::<Vec<_>>();
        let builder = self.ctx.create_builder();
        builder.position_at_end(entry);
        self.emit_image_registration(&builder)?;
        self.emit_process_runtime_start(&builder, wrapper)?;
        self.emit_actor_observe_registration(&builder, str::to_owned)?;
        let selected = self.llvm.add_function(
            "hew_test_selected",
            self.ctx.i64_type().fn_type(&[], false),
            Some(Linkage::External),
        );
        let ordinal = builder
            .build_call(selected, &[], "test.ordinal")
            .llvm_ctx("read selected test ordinal")?
            .try_as_basic_value()
            .basic()
            .ok_or_else(|| CodegenError::FailClosed("test selector returned no ordinal".into()))?
            .into_int_value();
        builder
            .build_switch(ordinal, invalid, &cases)
            .llvm_ctx("dispatch selected test")?;

        for ((_, block), test) in cases.iter().zip(&self.module.test_entries) {
            builder.position_at_end(*block);
            self.emit_selected_entry_body(&builder, wrapper, test.callable, test.action.clone())?;
        }
        builder.position_at_end(invalid);
        let failure =
            self.emit_process_runtime_finish(&builder, self.ctx.i32_type().const_int(1, false))?;
        builder
            .build_return(Some(&failure))
            .llvm_ctx("return invalid test selection")?;
        #[cfg(feature = "llvm")]
        if let Some(debug) = &self.debug {
            debug.shim(self.ctx, wrapper, C_ENTRY_DEBUG_NAME);
        }
        Ok(())
    }

    /// A WASI command owns its process entry. A library leaves startup to its host.
    fn emit_wasi_command_start(
        &self,
        process_main: FunctionValue<'ctx>,
        command_cleanup: Option<FunctionValue<'ctx>>,
    ) -> CodegenResult<()> {
        let start = self.llvm.add_function(
            "_start",
            self.ctx.void_type().fn_type(&[], false),
            Some(Linkage::External),
        );
        let builder = self.ctx.create_builder();
        builder.position_at_end(self.ctx.append_basic_block(start, "entry"));
        let status = builder
            .build_call(process_main, &[], "wasi.status")
            .llvm_ctx("run the WASI command")?
            .try_as_basic_value()
            .basic()
            .ok_or_else(|| CodegenError::FailClosed("WASI command returned no status".into()))?
            .into_int_value();
        if let Some(cleanup) = command_cleanup {
            builder
                .build_call(cleanup, &[], "")
                .llvm_ctx("release WASI regex literals")?;
        }
        let returned = self.ctx.append_basic_block(start, "returned");
        let exit = self.ctx.append_basic_block(start, "exit");
        let ok = builder
            .build_int_compare(
                IntPredicate::EQ,
                status,
                self.ctx.i32_type().const_zero(),
                "wasi.ok",
            )
            .llvm_ctx("check WASI exit status")?;
        builder
            .build_conditional_branch(ok, returned, exit)
            .llvm_ctx("dispatch WASI exit status")?;
        builder.position_at_end(exit);
        let terminate = get_or_declare_external(
            &self.llvm,
            "hew_exit",
            self.ctx
                .void_type()
                .fn_type(&[self.ctx.i64_type().into()], false),
        )?;
        let code = builder
            .build_int_s_extend(status, self.ctx.i64_type(), "wasi.code")
            .llvm_ctx("widen process status")?;
        builder
            .build_call(terminate, &[code.into()], "")
            .llvm_ctx("exit WASI command")?;
        builder.build_unreachable().llvm_ctx("finish WASI exit")?;
        builder.position_at_end(returned);
        builder
            .build_return(None)
            .llvm_ctx("complete WASI command")?;
        Ok(())
    }
}

#[cfg(test)]
mod verify_tests {
    use inkwell::debug_info::{
        AsDIScope, DIFlags, DIFlagsConstants, DWARFEmissionKind, DWARFSourceLanguage,
    };

    use super::*;

    /// One function whose local is described by an enumerator in place of a
    /// type: the shape of the bad `DILocalVariable` a broken type lowering
    /// produces.
    fn add_malformed_function<'ctx>(
        ctx: &'ctx Context,
        module: &Module<'ctx>,
        builder: &inkwell::debug_info::DebugInfoBuilder<'ctx>,
        file: inkwell::debug_info::DIFile<'ctx>,
        index: usize,
    ) {
        let function = module.add_function(
            &format!("malformed_{index}"),
            ctx.void_type().fn_type(&[], false),
            None,
        );
        let routine = builder.create_subroutine_type(file, None, &[], DIFlags::ZERO);
        let subprogram = builder.create_function(
            file.as_debug_info_scope(),
            &format!("malformed_{index}"),
            None,
            file,
            1,
            routine,
            false,
            true,
            1,
            DIFlags::ZERO,
            false,
        );
        function.set_subprogram(subprogram);
        let entry = ctx.append_basic_block(function, "entry");
        let ir = ctx.create_builder();
        ir.position_at_end(entry);
        let slot = ir.build_alloca(ctx.i64_type(), "slot").unwrap();
        let location =
            builder.create_debug_location(ctx, 1, 1, subprogram.as_debug_info_scope(), None);
        let not_a_type = builder.create_enumerator("NotAType", 0, false).as_type();
        let variable = builder.create_auto_variable(
            subprogram.as_debug_info_scope(),
            "bad",
            file,
            1,
            not_a_type,
            true,
            DIFlags::ZERO,
            0,
        );
        super::super::debug::insert_declare(builder, slot, variable, location, entry);
        ir.set_current_debug_location(location);
        ir.build_return(None).unwrap();
    }

    #[test]
    fn verify_bounded_reports_a_malformed_debug_module_within_the_limit() {
        let ctx = Context::create();
        let module = ctx.create_module("malformed");
        module.add_basic_value_flag(
            "Debug Info Version",
            inkwell::module::FlagBehavior::Warning,
            ctx.i32_type()
                .const_int(u64::from(debug::debug_metadata_version()), false),
        );
        let (builder, unit) = module.create_debug_info_builder(
            true,
            DWARFSourceLanguage::Rust,
            "malformed.hew",
            ".",
            "hew",
            false,
            "",
            0,
            "",
            DWARFEmissionKind::Full,
            0,
            false,
            false,
            "",
            "",
        );
        let file = unit.get_file();
        // Enough bad locals that LLVM's full report would run far past the
        // limit.
        for index in 0..200 {
            add_malformed_function(&ctx, &module, &builder, file, index);
        }
        builder.finalize();
        let error = verify_bounded(&module).expect_err("a malformed debug type fails verification");
        let CodegenError::LlvmVerify(message) = error else {
            panic!("expected a verifier diagnostic, got {error:?}");
        };
        assert!(
            message.len() <= VERIFY_REPORT_LIMIT + 256,
            "diagnostic is {} bytes",
            message.len()
        );
        assert!(message.contains("omitted"), "{message}");
        assert!(message.contains("malformed_0"), "{message}");
    }

    #[test]
    fn verify_bounded_accepts_a_valid_module() {
        let ctx = Context::create();
        let module = ctx.create_module("valid");
        let function = module.add_function("ok", ctx.void_type().fn_type(&[], false), None);
        let builder = ctx.create_builder();
        builder.position_at_end(ctx.append_basic_block(function, "entry"));
        builder.build_return(None).unwrap();
        verify_bounded(&module).expect("a valid module verifies");
    }
}
