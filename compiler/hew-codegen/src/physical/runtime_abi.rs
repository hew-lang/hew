//! Runtime imports and records generated from the shipped Rust C ABI.

use hew_mir::physical::{CRecordLayout, PhysicalExternResultAbi};
use inkwell::attributes::{Attribute, AttributeLoc};
use inkwell::{types::StructType, values::StructValue};

use super::*;

#[path = "generated_c_abi.rs"]
mod generated;

use generated::FUNCTIONS;
pub(super) use hew_mir::physical::c_records::*;
use hew_mir::physical::CRecord;

// Parameter and return attributes that affect how LLVM passes values across
// a call boundary. Other attributes can describe properties of those values.
const ABI_ATTRIBUTES: &[&str] = &[
    "sret",
    "byval",
    "byref",
    "inalloca",
    "preallocated",
    "inreg",
    "nest",
    "swiftself",
    "swifterror",
    "swiftasync",
    "signext",
    "zeroext",
    "noext",
    "align",
    "alignstack",
    "noundef",
];

// LLVM 23 `MemoryEffects::readOnly().toIntValue()`: `ModRefInfo::Ref` (1)
// across all 6 `IRMemLocation` 2-bit slots (ArgMem..=TargetMem1).
const MEMORY_READ_ONLY: u64 = 0x555;

#[derive(Clone, Copy)]
enum Abi {
    // Parameter carriers followed by the return carrier. Lower-case c/s
    // are signed, upper-case C/S unsigned, and w is a target-sized word.
    // The flags string marks an `extern "C-unwind"` export (u), one that
    // never returns (n), one the runtime declares `#[cold]` (c), an allocator
    // returning a fresh non-aliasing pointer or null (a), and a pure read-only
    // always-terminating query (r).
    Scalar(&'static str, &'static str),
    RecordResult(&'static str, &'static str, &'static CRecord),
}

struct Signature<'ctx> {
    ty: FunctionType<'ctx>,
    widen: Vec<Option<Widen>>,
    nounwind: bool,
    noreturn: bool,
    cold: bool,
    noalias_return: bool,
    readonly_willreturn: bool,
    sret: Option<(BasicTypeEnum<'ctx>, u32)>,
}

fn signature<'ctx>(
    ctx: &'ctx Context,
    target: &TargetData,
    triple: &str,
    record_abi: &mut Option<(TargetScalars, PhysicalTarget)>,
    symbol: &str,
) -> CodegenResult<Option<Signature<'ctx>>> {
    let Ok(index) = FUNCTIONS.binary_search_by_key(&symbol, |row| row.0) else {
        return Ok(None);
    };
    let (_, native, wasi) = FUNCTIONS[index];
    // Freestanding Wasm imports are supplied by its embedding host rather than
    // the shipped Rust runtime archives, so optimizer contracts audited on the
    // Rust runtime only apply to native and WASI targets.
    let freestanding_wasm = triple.starts_with("wasm32-") && !triple.contains("wasi");
    let abi = if freestanding_wasm {
        wasi.or(native)
    } else if triple.starts_with("wasm32-") {
        wasi
    } else {
        native
    };
    let Some(abi) = abi else {
        return Err(CodegenError::FailClosed(format!(
            "runtime does not export `{symbol}` for {triple}"
        )));
    };
    let pointer = ctx.ptr_type(AddressSpace::default());
    let scalar = |carrier| -> BasicTypeEnum<'ctx> {
        match carrier {
            b'b' => ctx.bool_type().into(),
            b'c' | b'C' => ctx.i8_type().into(),
            b's' | b'S' => ctx.i16_type().into(),
            b'i' => ctx.i32_type().into(),
            b'l' => ctx.i64_type().into(),
            b'w' => ctx.ptr_sized_int_type(target, None).into(),
            b'f' => ctx.f32_type().into(),
            b'd' => ctx.f64_type().into(),
            b'p' => pointer.into(),
            _ => unreachable!("generated C ABI carrier {carrier}"),
        }
    };
    let mut sret = None;
    let (args, flags, ret) = match abi {
        Abi::Scalar(shape, flags) => {
            let (&ret, args) = shape
                .as_bytes()
                .split_last()
                .expect("generated return carrier");
            (args, flags, (ret != b'v').then(|| scalar(ret)))
        }
        Abi::RecordResult(args, flags, record) => {
            if record_abi.is_none() {
                let scalars = target_scalars_from_data(ctx, target, triple)?;
                let physical = hew_mir::physical::realize_target_for_triple(&scalars)
                    .map_err(physical_error)?;
                *record_abi = Some((scalars, physical));
            }
            let (scalars, physical) = record_abi.as_ref().expect("initialized above");
            let layout = record.layout(scalars).map_err(physical_error)?.layout;
            let carrier = match physical
                .c_result_layout_abi(&layout)
                .map_err(physical_error)?
            {
                PhysicalExternResultAbi::Direct => Some(llvm_type(ctx, &layout.repr)?),
                PhysicalExternResultAbi::Coerce(repr) => Some(llvm_type(ctx, &repr)?),
                PhysicalExternResultAbi::Indirect => {
                    sret = Some((llvm_type(ctx, &layout.repr)?, layout.align));
                    None
                }
            };
            (args.as_bytes(), flags, carrier)
        }
    };
    let mut params: Vec<_> = args.iter().map(|&arg| scalar(arg).into()).collect();
    let mut widen: Vec<_> = args
        .iter()
        .map(|arg| match arg {
            b'b' | b'C' | b'S' => Some(Widen::Zero),
            b'c' | b's' => Some(Widen::Sign),
            _ => None,
        })
        .collect();
    if sret.is_some() {
        params.insert(0, pointer.into());
        widen.insert(0, None);
    }
    let ty = ret.map_or_else(
        || ctx.void_type().fn_type(&params, false),
        |ret| ret.fn_type(&params, false),
    );
    let shipped_runtime = !freestanding_wasm;
    Ok(Some(Signature {
        ty,
        widen,
        nounwind: !flags.contains('u'),
        noreturn: flags.contains('n'),
        cold: flags.contains('c'),
        noalias_return: shipped_runtime && flags.contains('a'),
        readonly_willreturn: shipped_runtime && flags.contains('r'),
        sret,
    }))
}

fn physical_error(error: hew_mir::physical::PhysicalError) -> CodegenError {
    CodegenError::FailClosed(error.to_string())
}

impl Signature<'_> {
    fn check(&self, function: FunctionValue<'_>) -> CodegenResult<()> {
        if function.get_type() != self.ty || function.get_call_conventions() != 0 {
            let name = function.get_name().to_string_lossy();
            return Err(CodegenError::FailClosed(format!(
                "runtime import `{name}` has LLVM type {} and calling convention {}; target C ABI requires {} with the C calling convention",
                function.get_type(), function.get_call_conventions(), self.ty,
            )));
        }
        Ok(())
    }
}

pub(super) fn is_runtime_export(symbol: &str) -> bool {
    FUNCTIONS.binary_search_by_key(&symbol, |row| row.0).is_ok()
}

pub(super) fn declare<'ctx>(
    ctx: &'ctx Context,
    module: &Module<'ctx>,
    symbol: &str,
) -> CodegenResult<FunctionValue<'ctx>> {
    let target = module_target_data(module);
    let triple = module.get_triple();
    let triple = triple.as_str().to_string_lossy();
    let mut record_abi = None;
    let signature =
        signature(ctx, &target, &triple, &mut record_abi, symbol)?.ok_or_else(|| {
            CodegenError::FailClosed(format!(
                "compiler runtime call `{symbol}` has no C ABI declaration"
            ))
        })?;
    let widen: Vec<_> = (0_u32..)
        .zip(signature.widen)
        .filter_map(|(index, kind)| kind.map(|kind| (index, kind)))
        .collect();
    let function = c_abi::declare_c_import(module, symbol, signature.ty, &widen)?;
    if let Some((ty, align)) = signature.sret {
        for (index, attr) in c_export::memory_attributes(0, ctx, ty, "sret", align) {
            function.add_attribute(AttributeLoc::Param(index), attr);
        }
    }
    Ok(function)
}

/// Check the emitted LLVM imports even if a declaration bypassed the builder.
#[cfg(test)]
pub(super) fn verify_imports<'ctx>(ctx: &'ctx Context, module: &Module<'ctx>) -> CodegenResult<()> {
    let target = module_target_data(module);
    let triple = module.get_triple();
    let triple = triple.as_str().to_string_lossy();
    verify_imports_with_target(ctx, module, &target, &triple)
}

/// Check the emitted LLVM imports using the module emitter's existing target
/// data and triple, avoiding repeated `TargetData` parsing per symbol.
pub(super) fn verify_imports_with_target<'ctx>(
    ctx: &'ctx Context,
    module: &Module<'ctx>,
    target: &TargetData,
    triple: &str,
) -> CodegenResult<()> {
    let abi_attributes: Vec<_> = ABI_ATTRIBUTES
        .iter()
        .map(|&name| (name, Attribute::get_named_enum_kind_id(name)))
        .collect();
    let nounwind_kind = Attribute::get_named_enum_kind_id("nounwind");
    let noreturn_kind = Attribute::get_named_enum_kind_id("noreturn");
    let cold_kind = Attribute::get_named_enum_kind_id("cold");
    let willreturn_kind = Attribute::get_named_enum_kind_id("willreturn");
    let memory_kind = Attribute::get_named_enum_kind_id("memory");
    let noalias_kind = Attribute::get_named_enum_kind_id("noalias");
    let mut record_abi = None;
    for function in module.get_functions() {
        let name = function.get_name().to_string_lossy();
        let Some(signature) = signature(ctx, target, triple, &mut record_abi, &name)? else {
            continue;
        };
        signature.check(function)?;
        for (attribute, kind, expected) in [
            ("nounwind", nounwind_kind, signature.nounwind.then_some(0)),
            ("noreturn", noreturn_kind, signature.noreturn.then_some(0)),
            ("cold", cold_kind, signature.cold.then_some(0)),
            (
                "willreturn",
                willreturn_kind,
                signature.readonly_willreturn.then_some(0),
            ),
            (
                "memory",
                memory_kind,
                signature.readonly_willreturn.then_some(MEMORY_READ_ONLY),
            ),
        ] {
            match (
                expected,
                function.get_enum_attribute(AttributeLoc::Function, kind),
            ) {
                (Some(value), None) => function.add_attribute(
                    AttributeLoc::Function,
                    ctx.create_enum_attribute(kind, value),
                ),
                (Some(value), Some(existing)) if existing.get_enum_value() != value => {
                    return Err(CodegenError::FailClosed(format!(
                        "runtime import `{name}` disagrees with target C ABI attribute {attribute}"
                    )));
                }
                (None, Some(_)) => {
                    return Err(CodegenError::FailClosed(format!(
                        "runtime import `{name}` disagrees with target C ABI attribute {attribute}"
                    )));
                }
                _ => {}
            }
        }
        match (
            signature.noalias_return,
            function.get_enum_attribute(AttributeLoc::Return, noalias_kind),
        ) {
            (true, None) => function.add_attribute(
                AttributeLoc::Return,
                ctx.create_enum_attribute(noalias_kind, 0),
            ),
            (false, Some(_)) => {
                return Err(CodegenError::FailClosed(format!(
                    "runtime import `{name}` disagrees with target C ABI attribute noalias"
                )));
            }
            _ => {}
        }
        let boolean = signature
            .ty
            .get_return_type()
            .is_some_and(|ret| ret.is_int_type() && ret.into_int_type().get_bit_width() == 1);
        let sret = signature.sret.map(|(ty, align)| {
            c_export::memory_attributes(0, ctx, ty, "sret", align).map(|(_, attribute)| attribute)
        });
        let locations = (0..function.count_params())
            .zip(signature.widen)
            .map(|(index, widen)| (AttributeLoc::Param(index), widen))
            .chain([(AttributeLoc::Return, boolean.then_some(Widen::Zero))]);
        for (location, widen) in locations {
            let indirect_result = sret
                .as_slice()
                .iter()
                .flatten()
                .copied()
                .filter(|_| location == AttributeLoc::Param(0));
            let expected = indirect_result.chain(widen.map(|kind| kind.attribute(function)));
            for &(attribute, kind) in &abi_attributes {
                if function.get_enum_attribute(location, kind)
                    != expected
                        .clone()
                        .find(|attr| attr.get_enum_kind_id() == kind)
                {
                    return Err(CodegenError::FailClosed(format!(
                        "runtime import `{name}` disagrees with target C ABI attribute `{attribute}` at {location:?}"
                    )));
                }
            }
        }
    }
    Ok(())
}

pub(super) fn module_target_data(module: &Module<'_>) -> TargetData {
    TargetData::create(&module.get_data_layout().as_str().to_string_lossy())
}

pub(super) trait RecordLlvm {
    fn target_layout(self, ctx: &Context, data: &TargetData) -> CodegenResult<CRecordLayout>;
    fn llvm_type<'ctx>(self, ctx: &'ctx Context, data: &TargetData) -> StructType<'ctx>;
    fn constant<'ctx>(
        self,
        ty: StructType<'ctx>,
        fields: &[(u32, BasicValueEnum<'ctx>)],
    ) -> StructValue<'ctx>;
    fn field_ptr<'ctx>(
        self,
        ty: StructType<'ctx>,
        builder: &Builder<'ctx>,
        record: PointerValue<'ctx>,
        field: u32,
    ) -> CodegenResult<PointerValue<'ctx>>;
    fn load_integer<'ctx>(
        self,
        ty: StructType<'ctx>,
        builder: &Builder<'ctx>,
        record: PointerValue<'ctx>,
        field: u32,
    ) -> CodegenResult<IntValue<'ctx>>;
}

impl RecordLlvm for CRecord {
    fn target_layout(self, ctx: &Context, data: &TargetData) -> CodegenResult<CRecordLayout> {
        self.layout(&target_scalars_from_data(ctx, data, "<runtime C ABI>")?)
            .map_err(|error| CodegenError::FailClosed(error.to_string()))
    }

    fn llvm_type<'ctx>(self, ctx: &'ctx Context, data: &TargetData) -> StructType<'ctx> {
        self.target_layout(ctx, data)
            .and_then(|record| llvm_type(ctx, &record.layout.repr))
            .unwrap_or_else(|error| {
                panic!("LLVM layout of runtime C record {}: {error}", self.name())
            })
            .into_struct_type()
    }

    fn constant<'ctx>(
        self,
        ty: StructType<'ctx>,
        fields: &[(u32, BasicValueEnum<'ctx>)],
    ) -> StructValue<'ctx> {
        let mut ordered = vec![None; self.field_count() as usize];
        for &(index, value) in fields {
            assert_eq!(
                ty.get_field_type_at_index(index),
                Some(value.get_type()),
                "{}.{} has the wrong initializer type",
                self.name(),
                self.field_name(index),
            );
            assert!(ordered[index as usize].replace(value).is_none());
        }
        let values: Vec<_> = ordered
            .into_iter()
            .map(|value| value.expect("every runtime C field needs an initializer"))
            .collect();
        ty.const_named_struct(&values)
    }

    fn field_ptr<'ctx>(
        self,
        ty: StructType<'ctx>,
        builder: &Builder<'ctx>,
        record: PointerValue<'ctx>,
        field: u32,
    ) -> CodegenResult<PointerValue<'ctx>> {
        builder
            .build_struct_gep(ty, record, field, self.field_name(field))
            .llvm_ctx("address runtime C record field")
    }

    fn load_integer<'ctx>(
        self,
        ty: StructType<'ctx>,
        builder: &Builder<'ctx>,
        record: PointerValue<'ctx>,
        field: u32,
    ) -> CodegenResult<IntValue<'ctx>> {
        let ptr = self.field_ptr(ty, builder, record, field)?;
        let field_ty = ty
            .get_field_type_at_index(field)
            .filter(|ty| ty.is_int_type())
            .ok_or_else(|| {
                CodegenError::FailClosed(format!("{} field {field} is not an integer", self.name()))
            })?;
        Ok(builder
            .build_load(field_ty, ptr, self.field_name(field))
            .llvm_ctx("read runtime C record field")?
            .into_int_value())
    }
}

#[cfg(test)]
mod tests {
    use std::mem::{align_of, offset_of, size_of};

    use super::*;
    use hew_cabi::callable::HewCallableDescriptor;
    use hew_runtime::actor_caller::HewCallerStamp;
    use hew_runtime::actor_native::HewNativeCrashContext;
    use hew_runtime::link::ExitMessage;
    use hew_runtime::monitor::{HewDownMessage, HewNotificationTarget};

    #[test]
    fn runtime_records_match_rust_layout_on_the_host() {
        let scalars = target_scalars_for_triple(&native_emission_triple()).unwrap();
        macro_rules! record {
            ($schema:ident, $rust:ty, $($field:ident),+ $(,)?) => {{
                let realized = $schema::RECORD.layout(&scalars).unwrap();
                assert_eq!(realized.layout.size, size_of::<$rust>() as u64);
                assert_eq!(realized.layout.align as usize, align_of::<$rust>());
                assert_eq!(realized.field_offsets, [$(offset_of!($rust, $field) as u64),+]);
            }};
        }
        record!(caller_stamp, HewCallerStamp, kind, identity);
        record!(
            callable_descriptor,
            HewCallableDescriptor,
            environment,
            invoke_borrow,
            invoke_once,
            invoke_borrow_sync,
            invoke_once_sync,
            specializations
        );
        record!(
            native_crash_context,
            HewNativeCrashContext,
            state,
            kind,
            stop_ns,
            action,
            failure
        );
        record!(
            notification_target,
            HewNotificationTarget,
            kind,
            session_incarnation,
            node_hi,
            node_lo,
            slot
        );
        record!(
            down_message,
            HewDownMessage,
            monitor_id,
            target,
            reason_kind,
            crash_kind
        );
        record!(
            exit_message,
            ExitMessage,
            target,
            reason,
            end_reason,
            crash_kind
        );
    }

    #[test]
    fn runtime_records_match_native_and_wasi_target_layouts() {
        let ctx = Context::create();
        for (triple, word, crash_offsets, crash_size) in [
            ("wasm32-wasip1", 4, [0, 4, 8, 16, 20], 24),
            ("x86_64-unknown-linux-gnu", 8, [0, 8, 16, 24, 32], 40),
            ("x86_64-pc-windows-msvc", 8, [0, 8, 16, 24, 32], 40),
            ("aarch64-unknown-linux-gnu", 8, [0, 8, 16, 24, 32], 40),
            ("aarch64-apple-darwin", 8, [0, 8, 16, 24, 32], 40),
        ] {
            let scalars = target_scalars_for_triple(triple).unwrap();
            assert_eq!(scalars.pointer.size, word);
            assert_eq!(scalars.i64.align, 8);
            let crash = native_crash_context::RECORD.layout(&scalars).unwrap();
            assert_eq!(crash.field_offsets, crash_offsets, "{triple}");
            assert_eq!(crash.layout.size, crash_size, "{triple}");
            assert_eq!(crash.layout.align, 8);
            let callable = callable_descriptor::RECORD.layout(&scalars).unwrap();
            assert_eq!(
                callable.field_offsets,
                [0, word, 2 * word, 3 * word, 4 * word, 5 * word]
            );
            assert_eq!(callable.layout.size, 6 * word);
            let notification = notification_target::RECORD.layout(&scalars).unwrap();
            assert_eq!(notification.field_offsets, [0, 4, 8, 16, 24]);
            assert_eq!(notification.layout.size, 32);

            let data = TargetData::create(&scalars.data_layout);
            for &record in RECORDS {
                let layout = record.layout(&scalars).unwrap();
                let ty = record.llvm_type(&ctx, &data);
                assert_eq!(
                    data.get_abi_size(&ty),
                    layout.layout.size,
                    "{triple} {}",
                    record.name()
                );
                assert_eq!(
                    data.get_abi_alignment(&ty),
                    layout.layout.align,
                    "{triple} {}",
                    record.name()
                );
                for index in 0..record.field_count() {
                    assert_eq!(
                        data.offset_of_element(&ty, index),
                        Some(layout.field_offsets[index as usize]),
                        "{triple} {}.{}",
                        record.name(),
                        record.field_name(index)
                    );
                }
            }
        }
    }

    fn target_module<'ctx>(ctx: &'ctx Context, triple: &str) -> Module<'ctx> {
        let machine =
            crate::llvm::target_machine_for_triple_with_opt_level(triple, OptLevel::O0).unwrap();
        let module = ctx.create_module("abi");
        module.set_triple(&machine.get_triple());
        module.set_data_layout(&machine.get_target_data().get_data_layout());
        module
    }

    #[test]
    fn imports_are_checked_against_the_runtime_source_on_each_target() {
        let ctx = Context::create();
        let ptr = ctx.ptr_type(AddressSpace::default());
        for (triple, word) in [
            ("x86_64-unknown-linux-gnu", ctx.i64_type()),
            ("wasm32-wasip1", ctx.i32_type()),
        ] {
            let module = target_module(&ctx, triple);
            let target = module_target_data(&module);
            let mut record_abi = None;
            let sig = signature(
                &ctx,
                &target,
                triple,
                &mut record_abi,
                "hew_actor_send_wait_new",
            )
            .unwrap()
            .unwrap();
            assert_eq!(sig.ty.get_param_types()[0], word.into());
            assert_eq!(sig.ty.get_param_types()[3], word.into());
            assert_eq!(sig.ty.get_return_type(), Some(ptr.into()));
            assert!(sig.nounwind);
            let timestamp = signature(&ctx, &target, triple, &mut record_abi, "hew_timestamp_now")
                .unwrap()
                .unwrap();
            assert_eq!(timestamp.sret.is_some(), triple == "wasm32-wasip1");
            let vector_get = signature(&ctx, &target, triple, &mut record_abi, "hew_vec_get_i64")
                .unwrap()
                .unwrap();
            assert_eq!(
                vector_get.ty,
                ctx.i64_type()
                    .fn_type(&[ptr.into(), ctx.i64_type().into()], false)
            );
            assert!(!vector_get.nounwind);

            module.add_function("hew_actor_send_wait_new", ptr.fn_type(&[], false), None);
            assert!(verify_imports(&ctx, &module)
                .unwrap_err()
                .to_string()
                .contains("requires"));
        }

        let wasi = target_module(&ctx, "wasm32-wasip1");
        let wasi_target = module_target_data(&wasi);
        assert!(
            signature(&ctx, &wasi_target, "wasm32-wasip1", &mut None, "hew_pid")
                .err()
                .unwrap()
                .to_string()
                .contains("does not export")
        );
    }

    #[test]
    fn every_runtime_export_can_be_declared_and_verified() {
        let ctx = Context::create();
        for (triple, available) in [
            ("x86_64-unknown-linux-gnu", [true, false]),
            ("aarch64-unknown-linux-gnu", [true, false]),
            ("aarch64-apple-darwin", [true, false]),
            ("x86_64-pc-windows-msvc", [true, false]),
            ("x86_64-unknown-freebsd", [true, false]),
            ("wasm32-wasip1", [false, true]),
            ("wasm32-unknown-unknown", [true, true]),
        ] {
            let module = target_module(&ctx, triple);
            for &(symbol, native, wasi) in FUNCTIONS {
                let exists = (available[0] && native.is_some()) || (available[1] && wasi.is_some());
                let declaration = declare(&ctx, &module, symbol);
                if exists {
                    declaration.unwrap_or_else(|error| panic!("{triple}: {symbol}: {error}"));
                } else {
                    assert!(declaration
                        .unwrap_err()
                        .to_string()
                        .contains("does not export"));
                }
            }
            verify_imports(&ctx, &module).unwrap_or_else(|error| panic!("{triple}: {error}"));
            module
                .verify()
                .unwrap_or_else(|error| panic!("{triple}: {error}"));
        }
    }

    #[test]
    fn cold_runtime_exports_are_declared_cold() {
        let ctx = Context::create();
        let module = target_module(&ctx, "x86_64-unknown-linux-gnu");
        let cold = Attribute::get_named_enum_kind_id("cold");
        let fault = declare(&ctx, &module, "hew_fault_new").unwrap();
        let site = declare(&ctx, &module, "hew_fault_set_site_in_image").unwrap();
        let print = declare(&ctx, &module, "hew_print_value").unwrap();
        verify_imports(&ctx, &module).unwrap();
        assert!(fault
            .get_enum_attribute(AttributeLoc::Function, cold)
            .is_some());
        assert!(site
            .get_enum_attribute(AttributeLoc::Function, cold)
            .is_some());
        assert!(print
            .get_enum_attribute(AttributeLoc::Function, cold)
            .is_none());

        print.add_attribute(AttributeLoc::Function, ctx.create_enum_attribute(cold, 0));
        let error = verify_imports(&ctx, &module).unwrap_err().to_string();
        assert!(
            error.contains("hew_print_value") && error.contains("cold"),
            "{error}"
        );
    }

    #[test]
    fn runtime_predicates_require_their_rust_return_carriers() {
        let ctx = Context::create();
        let module = target_module(&ctx, "x86_64-unknown-linux-gnu");
        let truth = declare(&ctx, &module, "hew_stream_has_error").unwrap();
        let predicate = declare(&ctx, &module, "hew_file_exists").unwrap();
        assert_eq!(
            truth.get_type().get_return_type(),
            Some(ctx.bool_type().into())
        );
        assert_eq!(c_abi::return_widening(truth), Some(Widen::Zero));
        assert_eq!(
            predicate.get_type().get_return_type(),
            Some(ctx.i32_type().into())
        );
        assert_eq!(c_abi::return_widening(predicate), None);
        verify_imports(&ctx, &module).unwrap();

        truth.remove_enum_attribute(
            AttributeLoc::Return,
            Attribute::get_named_enum_kind_id("zeroext"),
        );
        let error = verify_imports(&ctx, &module).unwrap_err().to_string();
        assert!(
            error.contains("hew_stream_has_error") && error.contains("`zeroext`"),
            "{error}"
        );

        let module = target_module(&ctx, "x86_64-unknown-linux-gnu");
        c_abi::declare_c_import(
            &module,
            "hew_file_exists",
            ctx.bool_type()
                .fn_type(&[ctx.ptr_type(AddressSpace::default()).into()], false),
            &[],
        )
        .unwrap();
        let error = verify_imports(&ctx, &module).unwrap_err().to_string();
        assert!(
            error.contains("hew_file_exists") && error.contains("i32 (ptr)"),
            "{error}"
        );
    }

    #[test]
    fn aarch64_rejects_an_indirect_caller_stamp_result() {
        let ctx = Context::create();
        let module = target_module(&ctx, "aarch64-unknown-linux-gnu");
        let ptr = ctx.ptr_type(AddressSpace::default());
        let function = module.add_function(
            "hew_call_caller",
            ctx.void_type().fn_type(&[ptr.into()], false),
            None,
        );
        let record = ctx.struct_type(&[ctx.i64_type().into(); 3], false);
        for (index, attribute) in c_export::memory_attributes(0, &ctx, record.into(), "sret", 8) {
            function.add_attribute(AttributeLoc::Param(index), attribute);
        }
        module.verify().unwrap();
        let error = verify_imports(&ctx, &module).unwrap_err().to_string();
        assert!(
            error.contains("hew_call_caller") && error.contains("`sret`"),
            "{error}"
        );
    }

    #[test]
    fn runtime_imports_reject_missing_and_unexpected_abi_attributes() {
        let ctx = Context::create();
        let wasi = target_module(&ctx, "wasm32-wasip1");
        let timestamp = declare(&ctx, &wasi, "hew_timestamp_now").unwrap();
        verify_imports(&ctx, &wasi).unwrap();
        timestamp.remove_enum_attribute(
            AttributeLoc::Param(0),
            Attribute::get_named_enum_kind_id("sret"),
        );
        assert!(verify_imports(&ctx, &wasi)
            .unwrap_err()
            .to_string()
            .contains("`sret`"));

        let native = target_module(&ctx, "x86_64-unknown-linux-gnu");
        let take = declare(&ctx, &native, "hew_semaphore_acquire_take").unwrap();
        let kind = Attribute::get_named_enum_kind_id("inreg");
        take.add_attribute(AttributeLoc::Return, ctx.create_enum_attribute(kind, 0));
        assert!(verify_imports(&ctx, &native)
            .unwrap_err()
            .to_string()
            .contains("`inreg`"));
    }

    #[test]
    fn allocator_and_readonly_runtime_exports_carry_verified_optimizer_attributes() {
        use inkwell::values::AnyValue;

        const ALL_NOALIAS_RETURNS: &[&str] = &[
            "hew_actor_payload_alloc",
            "hew_actor_payload_try_alloc",
            "hew_alloc",
            "hew_fault_from_cancellation",
            "hew_fault_new",
            "hew_fault_new_assertion",
            "hew_fault_new_bounds",
            "hew_fault_new_linked_exit",
            "hew_fault_new_panic",
            "hew_fault_new_unhandled_failure",
            "hew_hashmap_new_with_layout",
            "hew_hashmap_new_with_layout_checked",
            "hew_string_builder_new",
            "hew_vec_new",
            "hew_vec_new_f64",
            "hew_vec_new_i64",
            "hew_vec_new_str",
            "hew_vec_new_with_elem_layout",
            "hew_vec_new_with_elem_layout_capacity",
            "hew_vec_new_with_elem_size",
            "hew_vec_new_with_layout",
            "hew_vec_try_new_with_elem_layout_capacity",
        ];
        const ALL_READONLY_WILLRETURN: &[&str] = &[
            "hew_bytes_hash",
            "hew_bytes_len",
            "hew_hashmap_find",
            "hew_string_byte_length",
            "hew_string_compare",
            "hew_string_contains",
            "hew_string_ends_with",
            "hew_string_equals",
            "hew_string_find_from",
            "hew_string_hash",
            "hew_string_is_empty",
            "hew_string_length",
            "hew_string_starts_with",
        ];

        let ctx = Context::create();
        let noalias = Attribute::get_named_enum_kind_id("noalias");
        let memory = Attribute::get_named_enum_kind_id("memory");
        let willreturn = Attribute::get_named_enum_kind_id("willreturn");

        // Native and WASI link the shipped Rust runtime archives and receive
        // every audited optimizer attribute.
        for triple in ["x86_64-unknown-linux-gnu", "wasm32-wasip1"] {
            let module = target_module(&ctx, triple);
            let allocators: Vec<_> = ALL_NOALIAS_RETURNS
                .iter()
                .map(|&symbol| (symbol, declare(&ctx, &module, symbol).unwrap()))
                .collect();
            let queries: Vec<_> = ALL_READONLY_WILLRETURN
                .iter()
                .map(|&symbol| (symbol, declare(&ctx, &module, symbol).unwrap()))
                .collect();
            let shared_concat = declare(&ctx, &module, "hew_string_concat").unwrap();
            let actor_identical = declare(&ctx, &module, "hew_actor_handle_identical").unwrap();
            let vec_len = declare(&ctx, &module, "hew_vec_len").unwrap();

            verify_imports(&ctx, &module).unwrap();
            module.verify().unwrap();

            for (symbol, function) in allocators {
                assert!(
                    function
                        .get_enum_attribute(AttributeLoc::Return, noalias)
                        .is_some(),
                    "{triple}: {symbol} must carry noalias return"
                );
                let ir = function.print_to_string().to_string();
                assert!(ir.contains("noalias ptr"), "{triple}: {symbol} IR: {ir}");
            }
            assert!(
                shared_concat
                    .get_enum_attribute(AttributeLoc::Return, noalias)
                    .is_none(),
                "{triple}: hew_string_concat must not carry noalias"
            );

            let full_ir = module.print_to_string().to_string();
            for (symbol, function) in queries {
                let mem = function
                    .get_enum_attribute(AttributeLoc::Function, memory)
                    .unwrap_or_else(|| panic!("{triple}: {symbol} must carry memory(read)"));
                assert_eq!(mem.get_enum_value(), MEMORY_READ_ONLY, "{triple}: {symbol}");
                assert!(
                    function
                        .get_enum_attribute(AttributeLoc::Function, willreturn)
                        .is_some(),
                    "{triple}: {symbol} must carry willreturn"
                );
            }
            assert!(
                full_ir.contains("memory(read)") && full_ir.contains("willreturn"),
                "{triple}: LLVM IR must print memory(read) and willreturn:\n{full_ir}"
            );
            for (symbol, function) in [
                ("hew_actor_handle_identical", actor_identical),
                ("hew_vec_len", vec_len),
            ] {
                assert!(
                    function
                        .get_enum_attribute(AttributeLoc::Function, memory)
                        .is_none(),
                    "{triple}: {symbol} must not carry memory(read)"
                );
                assert!(
                    function
                        .get_enum_attribute(AttributeLoc::Function, willreturn)
                        .is_none(),
                    "{triple}: {symbol} must not carry willreturn"
                );
            }

            // Counterfactual: unauthorized noalias or memory(read) fails closed.
            shared_concat
                .add_attribute(AttributeLoc::Return, ctx.create_enum_attribute(noalias, 0));
            let err = verify_imports(&ctx, &module).unwrap_err().to_string();
            assert!(
                err.contains("hew_string_concat") && err.contains("noalias"),
                "{triple}: {err}"
            );
            shared_concat.remove_enum_attribute(AttributeLoc::Return, noalias);

            vec_len.add_attribute(
                AttributeLoc::Function,
                ctx.create_enum_attribute(memory, MEMORY_READ_ONLY),
            );
            let err = verify_imports(&ctx, &module).unwrap_err().to_string();
            assert!(
                err.contains("hew_vec_len") && err.contains("memory"),
                "{triple}: {err}"
            );
        }

        // Freestanding Wasm resolves imports from an embedding host rather than
        // the shipped Rust runtime, so none of these optimizer contracts apply.
        let freestanding = target_module(&ctx, "wasm32-unknown-unknown");
        let alloc = declare(&ctx, &freestanding, "hew_alloc").unwrap();
        let strlen = declare(&ctx, &freestanding, "hew_string_length").unwrap();
        for &symbol in ALL_NOALIAS_RETURNS
            .iter()
            .chain(ALL_READONLY_WILLRETURN.iter())
        {
            declare(&ctx, &freestanding, symbol).unwrap();
        }
        verify_imports(&ctx, &freestanding).unwrap();
        freestanding.verify().unwrap();
        for function in freestanding.get_functions() {
            let name = function.get_name().to_string_lossy();
            assert!(
                function
                    .get_enum_attribute(AttributeLoc::Return, noalias)
                    .is_none(),
                "freestanding wasm32 must not mark {name} noalias"
            );
            assert!(
                function
                    .get_enum_attribute(AttributeLoc::Function, memory)
                    .is_none(),
                "freestanding wasm32 must not mark {name} memory(read)"
            );
            assert!(
                function
                    .get_enum_attribute(AttributeLoc::Function, willreturn)
                    .is_none(),
                "freestanding wasm32 must not mark {name} willreturn"
            );
        }
        alloc.add_attribute(AttributeLoc::Return, ctx.create_enum_attribute(noalias, 0));
        assert!(verify_imports(&ctx, &freestanding)
            .unwrap_err()
            .to_string()
            .contains("noalias"));
        alloc.remove_enum_attribute(AttributeLoc::Return, noalias);
        strlen.add_attribute(
            AttributeLoc::Function,
            ctx.create_enum_attribute(memory, MEMORY_READ_ONLY),
        );
        assert!(verify_imports(&ctx, &freestanding)
            .unwrap_err()
            .to_string()
            .contains("memory"));
    }
}
