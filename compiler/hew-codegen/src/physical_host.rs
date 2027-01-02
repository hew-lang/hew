//! Same-build C wrappers over verified native call and value contracts.

use super::*;

#[path = "physical_host_async.rs"]
mod asynchronous;

#[derive(Debug)]
struct ExportedFunction {
    callable: CallableId,
    symbol: String,
    asynchronous: bool,
}

impl ExportedFunction {
    // Keep the result name independent of the module defining the owner.
    fn result_names(&self) -> [String; 2] {
        [
            format!("hew_result_{}", self.symbol),
            format!("hew_release_result_{}", self.symbol),
        ]
    }
}

/// Explicit checked exports and their opaque C presentation types.
#[derive(Debug)]
pub struct HostExport<'a> {
    pub(super) verified: &'a VerifiedPhysicalModule,
    pub(super) live_code_ownership: bool,
    source_names: Option<fn(&str) -> String>,
    functions: Vec<ExportedFunction>,
    types: Vec<(ResolvedTy, String)>,
}

impl<'a> HostExport<'a> {
    /// Check selected functions against their concrete physical signatures.
    /// # Errors
    /// Refuses process entries, missing bodies and reserved or colliding names.
    pub fn new(
        verified: &'a VerifiedPhysicalModule,
        selected: &[(CallableId, &str)],
    ) -> CodegenResult<Self> {
        Self::with_async(verified, selected, &[])
    }

    /// Select explicit synchronous and asynchronous C presentations of checked calls.
    /// # Errors
    /// Refuses unsupported declarations and colliding generated symbols.
    pub fn with_async(
        verified: &'a VerifiedPhysicalModule,
        selected: &[(CallableId, &str)],
        asynchronous: &[(CallableId, &str)],
    ) -> CodegenResult<Self> {
        let module = verified.module();
        let fail = |message: &str| CodegenError::FailClosed(message.into());
        if (selected.is_empty() && asynchronous.is_empty())
            || module.entry_callable.is_some()
            || !module.test_entries.is_empty()
        {
            return Err(fail(
                "C host exports require a library without a process entry",
            ));
        }
        let mut functions = Vec::<ExportedFunction>::new();
        let mut types = Vec::<(ResolvedTy, String)>::new();
        for (id, symbol, asynchronous) in selected
            .iter()
            .map(|&(id, name)| (id, name, false))
            .chain(asynchronous.iter().map(|&(id, name)| (id, name, true)))
        {
            if !hew_types::c_abi::is_c_export_identifier(symbol) || symbol.starts_with("hew_") {
                return Err(fail("C export requires a non-reserved ASCII C identifier"));
            }
            if functions.iter().any(|export| export.symbol == symbol)
                || module
                    .callables
                    .iter()
                    .any(|callee| callee.symbol == symbol)
            {
                return Err(fail("C export symbol collides with another callable"));
            }
            let body = callable(module, id)?;
            if !module
                .functions
                .iter()
                .any(|function| function.callable == id)
                || body.return_ty == ResolvedTy::Never
            {
                return Err(fail("C export requires a returning concrete function body"));
            }
            for ty in body
                .params
                .iter()
                .map(|param| &param.ty)
                .chain([&body.return_ty])
            {
                if opaque(ty) && !types.iter().any(|(known, _)| known == ty) {
                    let spelling: String = hew_types::mangle::mangle_resolved_ty(ty)
                        .bytes()
                        .map(|byte| {
                            if byte.is_ascii_alphanumeric() {
                                char::from(byte).to_string()
                            } else {
                                format!("_{byte:02x}")
                            }
                        })
                        .collect();
                    let name = format!("HewOwned_{spelling}");
                    if types.iter().any(|(_, known)| known == &name) {
                        return Err(fail("C opaque type spellings collide"));
                    }
                    types.push((ty.clone(), name));
                }
            }
            functions.push(ExportedFunction {
                callable: id,
                symbol: symbol.into(),
                asynchronous,
            });
        }
        for (_, name) in &types {
            if functions
                .iter()
                .any(|export| export.symbol == *name || export.symbol == format!("{name}_release"))
            {
                return Err(fail(
                    "C export collides with an opaque type or release function",
                ));
            }
        }
        let export = Self {
            verified,
            live_code_ownership: false,
            source_names: None,
            functions,
            types,
        };
        export.validate_public_symbols()?;
        Ok(export)
    }

    /// Emit a loader-published defining-code lease for persistent native values.
    #[must_use]
    pub fn with_live_code_ownership(mut self) -> Self {
        self.live_code_ownership = true;
        self
    }

    /// Name types, in rendered values and in reports about actors, the way
    /// `source_name` does. For a host that runs each export once and keeps
    /// declarations in modules of its own.
    #[must_use]
    pub fn with_source_names(mut self, source_name: fn(&str) -> String) -> Self {
        self.source_names = Some(source_name);
        self
    }

    pub(super) fn with_names_from_source<'m>(
        &self,
        module: &'m PhysicalModule,
    ) -> std::borrow::Cow<'m, PhysicalModule> {
        let Some(source_name) = self.source_names else {
            return std::borrow::Cow::Borrowed(module);
        };
        let mut module = module.clone();
        for glue in &mut module.structural_glue {
            if let hew_mir::physical::PhysicalStructuralShape::Identity { name }
            | hew_mir::physical::PhysicalStructuralShape::Record { name, .. } = &mut glue.shape
            {
                *name = source_name(name);
            }
        }
        std::borrow::Cow::Owned(module)
    }

    fn validate_public_symbols(&self) -> CodegenResult<()> {
        let mut names: std::collections::BTreeSet<_> = self
            .verified
            .module()
            .c_abi
            .exports
            .values()
            .cloned()
            .collect();
        for (_, name) in &self.types {
            if !names.insert(name.clone()) || !names.insert(format!("{name}_release")) {
                return Err(CodegenError::FailClosed(
                    "generated C owner collides with a source export".into(),
                ));
            }
        }
        for export in &self.functions {
            let mut symbols = if export.asynchronous {
                vec![
                    format!("HewCall_{}", export.symbol),
                    format!("{}_start", export.symbol),
                    format!("{}_poll", export.symbol),
                    format!("{}_cancel", export.symbol),
                    format!("{}_result", export.symbol),
                    format!("{}_release", export.symbol),
                ]
            } else {
                vec![export.symbol.clone()]
            };
            if opaque(&callable(self.verified.module(), export.callable)?.return_ty) {
                symbols.extend(export.result_names());
            }
            for symbol in symbols {
                if !names.insert(symbol.clone())
                    || self
                        .verified
                        .module()
                        .callables
                        .iter()
                        .any(|callee| callee.symbol == symbol)
                {
                    return Err(CodegenError::FailClosed(
                        "generated C export symbols collide".into(),
                    ));
                }
            }
        }
        Ok(())
    }

    fn type_name(&self, ty: &ResolvedTy) -> &str {
        if let Some(name) = scalar(ty) {
            return name;
        }
        if *ty == ResolvedTy::String {
            return "HewText";
        }
        &self
            .types
            .iter()
            .find(|(known, _)| known == ty)
            .expect("checked host type")
            .1
    }

    /// C11/C++17 declarations with explicit consuming slots and borrowed owners.
    #[must_use]
    pub fn header(&self) -> String {
        use hew_mir::physical::SemParamPassing;

        let mut header = String::from("/* Experimental same-build Hew exports. */\n#include \"hew_host.h\"\n#ifdef __cplusplus\nextern \"C\" {\n#endif\n");
        for (_, name) in &self.types {
            header.push_str(&format!("typedef struct {name} {name};\nint32_t {name}_release({name} **owner, HewError **error);\n"));
        }
        for export in &self.functions {
            let body =
                callable(self.verified.module(), export.callable).expect("checked host callable");
            if opaque(&body.return_ty) {
                let [result, release] = export.result_names();
                let owner = self.type_name(&body.return_ty);
                header.push_str(&format!(
                    "typedef {owner} {result};\n#define {release} {owner}_release\n"
                ));
            }
            let mut params = body
                .params
                .iter()
                .enumerate()
                .filter(|(_, param)| param.ty != ResolvedTy::Unit)
                .map(|(index, param)| {
                    let name = self.type_name(&param.ty);
                    if opaque(&param.ty) {
                        match param.passing {
                            SemParamPassing::Consume => format!("{name} **arg{index}"),
                            SemParamPassing::BorrowMut => format!("{name} *arg{index}"),
                            // C spells both inputs the same way. Adapters
                            // must distinguish a trivial read from borrowing
                            // an owner whose final cleanup can suspend.
                            SemParamPassing::ReadOnly | SemParamPassing::Borrow => {
                                let borrows = u8::from(param.passing == SemParamPassing::Borrow);
                                header.push_str(&format!(
                                    "#define hew_borrows_arg{index}_{} {borrows}\n",
                                    export.symbol
                                ));
                                format!("const {name} *arg{index}")
                            }
                        }
                    } else if param.ty == ResolvedTy::String
                        && param.carrier == ParamCarrier::Indirect
                    {
                        format!("HewText **arg{index}")
                    } else if param.ty == ResolvedTy::String {
                        format!("const HewText *arg{index}")
                    } else if param.carrier == ParamCarrier::Indirect {
                        format!("{name} *arg{index}")
                    } else {
                        format!("{name} arg{index}")
                    }
                })
                .collect::<Vec<_>>();
            let symbol = if export.asynchronous {
                let call = format!("HewCall_{}", export.symbol);
                header.push_str(&format!("typedef struct {call} {call};\n"));
                let mut start = if self.verified.module().target.triple.starts_with("wasm") {
                    Vec::new()
                } else {
                    vec!["HewRuntime *runtime".to_string()]
                };
                start.append(&mut params);
                start.extend([
                    "const HewWaker *waker".into(),
                    format!("{call} **out"),
                    "HewError **error".into(),
                ]);
                header.push_str(&format!(
                    "int32_t {}_start({});\n",
                    export.symbol,
                    start.join(", ")
                ));
                header.push_str(&format!("int32_t {}_poll({call} *call);\nvoid {}_cancel({call} *call);\nint32_t {}_release({call} **owner, HewError **error);\n", export.symbol, export.symbol, export.symbol));
                params.push(format!("{call} *call"));
                format!("{}_result", export.symbol)
            } else {
                export.symbol.clone()
            };
            if body.return_ty != ResolvedTy::Unit {
                params.push(format!(
                    "{} {}out",
                    self.type_name(&body.return_ty),
                    if scalar(&body.return_ty).is_some() {
                        "*"
                    } else {
                        "**"
                    }
                ));
            }
            params.push("HewError **error".into());
            header.push_str(&format!("int32_t {}({});\n", symbol, params.join(", ")));
        }
        header.push_str("#ifdef __cplusplus\n}\n#endif\n");
        header
    }
}

fn scalar(ty: &ResolvedTy) -> Option<&'static str> {
    Some(match ty {
        ResolvedTy::Bool | ResolvedTy::U8 => "uint8_t",
        ResolvedTy::I8 => "int8_t",
        ResolvedTy::I16 => "int16_t",
        ResolvedTy::U16 => "uint16_t",
        ResolvedTy::I32 => "int32_t",
        ResolvedTy::Char | ResolvedTy::U32 => "uint32_t",
        ResolvedTy::I64 => "int64_t",
        ResolvedTy::U64 => "uint64_t",
        ResolvedTy::Isize => "intptr_t",
        ResolvedTy::Usize => "uintptr_t",
        ResolvedTy::F32 => "float",
        ResolvedTy::F64 => "double",
        ResolvedTy::Pointer { .. } => "void *",
        _ => return None,
    })
}

fn opaque(ty: &ResolvedTy) -> bool {
    scalar(ty).is_none()
        && !matches!(
            ty,
            ResolvedTy::Unit | ResolvedTy::String | ResolvedTy::Never
        )
}

pub(super) fn emit<'ctx>(
    emitter: &ModuleEmitter<'ctx, '_>,
    export: &HostExport<'_>,
) -> CodegenResult<()> {
    for body in &emitter.module.functions {
        emitter
            .functions
            .get(&body.callable)
            .ok_or_else(|| CodegenError::FailClosed("host body has no LLVM declaration".into()))?
            .set_linkage(Linkage::Internal);
    }
    for (_, name) in &export.types {
        emit_release(emitter, name)?;
    }
    for function in &export.functions {
        if function.asynchronous {
            asynchronous::emit(emitter, function)?;
        } else {
            emit_function(emitter, function, export.source_names)?;
        }
    }
    Ok(())
}

fn emit_release<'ctx>(emitter: &ModuleEmitter<'ctx, '_>, name: &str) -> CodegenResult<()> {
    let ctx = emitter.ctx;
    let ptr = ctx.ptr_type(AddressSpace::default());
    let function = emitter.llvm.add_function(
        &format!("{name}_release"),
        ctx.i32_type().fn_type(&[ptr.into(); 2], false),
        Some(Linkage::External),
    );
    let builder = ctx.create_builder();
    builder.position_at_end(ctx.append_basic_block(function, "release"));
    let slot = function.get_nth_param(0).unwrap().into_pointer_value();
    let owner = builder
        .build_load(ptr, slot, "owner")
        .llvm_ctx("load host release owner")?;
    builder
        .build_store(slot, ptr.const_null())
        .llvm_ctx("consume host release owner")?;
    let release = get_or_declare_external(
        &emitter.llvm,
        "hew_host_value_release",
        ctx.i32_type().fn_type(&[ptr.into(); 2], false),
    )?;
    let status = suspend::call_value(
        &builder,
        release,
        &[owner.into(), function.get_nth_param(1).unwrap().into()],
        "release.status",
    )?;
    builder
        .build_return(Some(&status))
        .llvm_ctx("return host release status")?;
    Ok(())
}

fn input_arguments<'ctx>(
    emitter: &ModuleEmitter<'ctx, '_>,
    builder: &Builder<'ctx>,
    inputs: &[BasicValueEnum<'ctx>],
    body: &PhysicalCallable,
    unit_storage: Option<PointerValue<'ctx>>,
) -> CodegenResult<(Vec<BasicValueEnum<'ctx>>, Vec<PointerValue<'ctx>>)> {
    let ctx = emitter.ctx;
    let ptr = ctx.ptr_type(AddressSpace::default());
    let mut arguments = Vec::new();
    let mut consumed = Vec::new();
    let mut index = 0;
    for param in &body.params {
        if param.ty == ResolvedTy::Unit {
            let ty = llvm_type(ctx, &emitter.layout(&param.ty)?.repr)?;
            arguments.push(if param.carrier == ParamCarrier::Indirect {
                match unit_storage {
                    Some(slot) => slot,
                    None => builder
                        .build_alloca(ty, "unit.argument")
                        .llvm_ctx("realize host unit argument")?,
                }
                .into()
            } else {
                ty.const_zero()
            });
            continue;
        }
        let input = inputs[index];
        index += 1;
        let value = if opaque(&param.ty) {
            let mut owner = input.into_pointer_value();
            if param.passing == hew_mir::physical::SemParamPassing::Consume {
                let slot = owner;
                owner = builder
                    .build_load(ptr, slot, "consumed.owner")
                    .llvm_ctx("load consumed host owner")?
                    .into_pointer_value();
                builder
                    .build_store(slot, ptr.const_null())
                    .llvm_ctx("handoff consumed host owner")?;
                consumed.push(owner);
            }
            let storage = call_pointer(emitter, builder, "hew_host_value_storage", owner)?;
            if param.carrier == ParamCarrier::Indirect {
                storage.into()
            } else {
                builder
                    .build_load(
                        llvm_type(ctx, &emitter.layout(&param.ty)?.repr)?,
                        storage,
                        "argument",
                    )
                    .llvm_ctx("load direct host value")?
            }
        } else if param.ty == ResolvedTy::String
            && param.passing == hew_mir::physical::SemParamPassing::Consume
        {
            call_pointer(
                emitter,
                builder,
                "hew_string_clone",
                input.into_pointer_value(),
            )?
            .into()
        } else {
            input
        };
        arguments.push(value);
    }
    Ok((arguments, consumed))
}

fn finish_arguments<'ctx>(
    emitter: &ModuleEmitter<'ctx, '_>,
    builder: &Builder<'ctx>,
    inputs: &[BasicValueEnum<'ctx>],
    body: &PhysicalCallable,
    consumed: &[PointerValue<'ctx>],
) -> CodegenResult<()> {
    let ptr = emitter.ctx.ptr_type(AddressSpace::default());
    for (index, param) in body
        .params
        .iter()
        .filter(|param| param.ty != ResolvedTy::Unit)
        .enumerate()
    {
        if param.ty == ResolvedTy::String && param.carrier == ParamCarrier::Indirect {
            let slot = inputs[index].into_pointer_value();
            let text = builder
                .build_load(ptr, slot, "updated.text")
                .llvm_ctx("load updated host text")?
                .into_pointer_value();
            let text = call_pointer(emitter, builder, "hew_host_text_from_owned", text)?;
            builder
                .build_store(slot, text)
                .llvm_ctx("normalize updated host text")?;
        }
    }
    for &owner in consumed {
        call_forget(emitter, builder, owner)?;
    }
    Ok(())
}

fn emit_function<'ctx>(
    emitter: &ModuleEmitter<'ctx, '_>,
    export: &ExportedFunction,
    source_names: Option<fn(&str) -> String>,
) -> CodegenResult<()> {
    let body = callable(emitter.module, export.callable)?;
    let ctx = emitter.ctx;
    let ptr = ctx.ptr_type(AddressSpace::default());
    let mut params = public_input_types(emitter, body)?
        .into_iter()
        .map(Into::into)
        .collect::<Vec<_>>();
    if body.return_ty != ResolvedTy::Unit {
        params.push(ptr.into());
    }
    params.push(ptr.into());
    let wrapper = emitter.llvm.add_function(
        &export.symbol,
        ctx.i32_type().fn_type(&params, false),
        Some(Linkage::External),
    );
    let builder = ctx.create_builder();
    builder.position_at_end(ctx.append_basic_block(wrapper, "entry"));
    let success = ctx.append_basic_block(wrapper, "success");
    let failure = ctx.append_basic_block(wrapper, "failure");
    if let Some(source_name) = source_names {
        emitter.emit_actor_observe_registration(&builder, source_name)?;
    }
    let inputs = wrapper.get_params();
    let (mut arguments, consumed) = input_arguments(emitter, &builder, &inputs, body, None)?;
    let public_param_count = body
        .params
        .iter()
        .filter(|param| param.ty != ResolvedTy::Unit)
        .count();
    let out = (body.return_ty != ResolvedTy::Unit).then(|| {
        wrapper
            .get_nth_param(public_param_count as u32)
            .unwrap()
            .into_pointer_value()
    });
    let error = wrapper.get_last_param().unwrap().into_pointer_value();
    builder
        .build_store(error, ptr.const_null())
        .llvm_ctx("initialize host error")?;
    let (result, result_owner) = result_storage(emitter, &builder, body, &export.symbol, None)?;
    if let Some(out) = out {
        if scalar(&body.return_ty).is_none() {
            builder
                .build_store(out, ptr.const_null())
                .llvm_ctx("initialize host output")?;
        }
        arguments.push(result.into());
    }
    let fault = builder
        .build_alloca(ptr, "fault")
        .llvm_ctx("allocate host fault")?;
    builder
        .build_store(fault, ptr.const_null())
        .llvm_ctx("initialize host fault")?;
    arguments.push(fault.into());
    let arguments = arguments.into_iter().map(Into::into).collect::<Vec<_>>();
    let status = suspend::call_value(&builder, emitter.functions[&body.id], &arguments, "status")?
        .into_int_value();
    finish_arguments(emitter, &builder, &inputs, body, &consumed)?;
    let ok = builder
        .build_int_compare(IntPredicate::EQ, status, ctx.i32_type().const_zero(), "ok")
        .llvm_ctx("check host status")?;
    builder
        .build_conditional_branch(ok, success, failure)
        .llvm_ctx("branch host status")?;
    builder.position_at_end(success);
    if let Some(out) = out {
        publish_result(emitter, &builder, body, out, result, result_owner)?;
    }
    builder
        .build_return(Some(&ctx.i32_type().const_zero()))
        .llvm_ctx("return host success")?;
    builder.position_at_end(failure);
    if let Some(owner) = result_owner {
        call_forget(emitter, &builder, owner)?;
    }
    let code = publish_failure(emitter, &builder, error, fault)?;
    builder
        .build_return(Some(&code))
        .llvm_ctx("return host failure")?;
    Ok(())
}

fn public_input_types<'ctx>(
    emitter: &ModuleEmitter<'ctx, '_>,
    body: &PhysicalCallable,
) -> CodegenResult<Vec<BasicTypeEnum<'ctx>>> {
    let pointer = emitter.ctx.ptr_type(AddressSpace::default());
    body.params
        .iter()
        .filter(|param| param.ty != ResolvedTy::Unit)
        .map(|param| {
            if opaque(&param.ty)
                || param.ty == ResolvedTy::String
                || param.carrier == ParamCarrier::Indirect
            {
                Ok(pointer.into())
            } else {
                llvm_type(emitter.ctx, &emitter.layout(&param.ty)?.repr)
            }
        })
        .collect()
}

fn publish_failure<'ctx>(
    emitter: &ModuleEmitter<'ctx, '_>,
    builder: &Builder<'ctx>,
    error: PointerValue<'ctx>,
    fault: PointerValue<'ctx>,
) -> CodegenResult<IntValue<'ctx>> {
    let ctx = emitter.ctx;
    let ptr = ctx.ptr_type(AddressSpace::default());
    let fault = builder
        .build_load(ptr, fault, "failure.fault")
        .llvm_ctx("load host failure")?
        .into_pointer_value();
    let failure = call_pointer(emitter, builder, "hew_fault_into_host_error", fault)?;
    builder
        .build_store(error, failure)
        .llvm_ctx("publish host failure")?;
    let code = get_or_declare_external(
        &emitter.llvm,
        "hew_host_error_code",
        ctx.i32_type().fn_type(&[ptr.into()], false),
    )?;
    let code = suspend::call_value(builder, code, &[failure.into()], "error.code")?;
    Ok(code.into_int_value())
}

fn result_storage<'ctx>(
    emitter: &ModuleEmitter<'ctx, '_>,
    builder: &Builder<'ctx>,
    body: &PhysicalCallable,
    symbol: &str,
    persistent: Option<PointerValue<'ctx>>,
) -> CodegenResult<(PointerValue<'ctx>, Option<PointerValue<'ctx>>)> {
    if opaque(&body.return_ty) {
        let recipe = body.return_recipe.as_ref().ok_or_else(|| {
            CodegenError::FailClosed("host result has no canonical value recipe".into())
        })?;
        let descriptor = format!("{symbol}$host_result");
        emitter.emit_value_descriptor(&descriptor, recipe)?;
        let owner = call_pointer(
            emitter,
            builder,
            "hew_host_value_new",
            emitter
                .llvm
                .get_global(&descriptor)
                .unwrap()
                .as_pointer_value(),
        )?;
        Ok((
            call_pointer(emitter, builder, "hew_host_value_storage", owner)?,
            Some(owner),
        ))
    } else if let Some(layout) = emitter.callable_return_layout(body)? {
        Ok((
            match persistent {
                Some(slot) => slot,
                None => builder
                    .build_alloca(llvm_type(emitter.ctx, &layout.repr)?, "result")
                    .llvm_ctx("allocate host result")?,
            },
            None,
        ))
    } else {
        Ok((
            emitter.ctx.ptr_type(AddressSpace::default()).const_null(),
            None,
        ))
    }
}

fn publish_result<'ctx>(
    emitter: &ModuleEmitter<'ctx, '_>,
    builder: &Builder<'ctx>,
    body: &PhysicalCallable,
    out: PointerValue<'ctx>,
    result: PointerValue<'ctx>,
    owner: Option<PointerValue<'ctx>>,
) -> CodegenResult<()> {
    let value: BasicValueEnum<'ctx> = if let Some(owner) = owner {
        owner.into()
    } else {
        let return_layout = emitter
            .callable_return_layout(body)?
            .ok_or_else(|| CodegenError::FailClosed("host result lacks a return layout".into()))?;
        let value = builder
            .build_load(
                llvm_type(emitter.ctx, &return_layout.repr)?,
                result,
                "value",
            )
            .llvm_ctx("load host result")?;
        if body.return_ty == ResolvedTy::String {
            call_pointer(
                emitter,
                builder,
                "hew_host_text_from_owned",
                value.into_pointer_value(),
            )?
            .into()
        } else {
            value
        }
    };
    builder
        .build_store(out, value)
        .llvm_ctx("publish host result")?;
    Ok(())
}

fn call_pointer<'ctx>(
    emitter: &ModuleEmitter<'ctx, '_>,
    builder: &Builder<'ctx>,
    symbol: &str,
    value: PointerValue<'ctx>,
) -> CodegenResult<PointerValue<'ctx>> {
    let function = external_unary_ptr(emitter.ctx, &emitter.llvm, symbol)?;
    Ok(suspend::call_value(builder, function, &[value.into()], "host.owner")?.into_pointer_value())
}

fn call_forget<'ctx>(
    emitter: &ModuleEmitter<'ctx, '_>,
    builder: &Builder<'ctx>,
    owner: PointerValue<'ctx>,
) -> CodegenResult<()> {
    let ptr = emitter.ctx.ptr_type(AddressSpace::default());
    let function = get_or_declare_external(
        &emitter.llvm,
        "hew_host_value_forget",
        emitter.ctx.void_type().fn_type(&[ptr.into()], false),
    )?;
    builder
        .build_call(function, &[owner.into()], "")
        .llvm_ctx("free consumed host storage")?;
    Ok(())
}
