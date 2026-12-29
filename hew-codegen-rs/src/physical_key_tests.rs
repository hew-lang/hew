use std::ffi::c_void;

use hew_hir::{lower_program_host_target, ResolutionCtx};
use hew_types::{module_registry::ModuleRegistry, Checker};
use inkwell::execution_engine::{ExecutionEngine, JitFunction};

use super::*;

#[path = "physical_callable_tests.rs"]
mod callables;

#[path = "physical_encoding_tests.rs"]
mod encoding;
#[path = "physical_local_tests.rs"]
mod locals;
#[path = "physical_partial_tests.rs"]
mod partial;

#[path = "physical_defer_tests.rs"]
mod defer;
#[path = "physical_panic_tests.rs"]
mod panic;
#[path = "physical_select_tests.rs"]
mod select;
#[path = "physical_suspend_shape_tests.rs"]
mod suspend_shape;

type HashCallback = unsafe extern "C" fn(*const c_void, *mut u64, *mut *mut c_void) -> i32;
type EqCallback =
    unsafe extern "C" fn(*const c_void, *const c_void, *mut bool, *mut *mut c_void) -> i32;

fn physical(source: &str) -> PhysicalModule {
    physical_for_triple(source, &native_emission_triple())
}

/// Lower with extra export roots beside the entry. A root's signature is
/// admitted with no caller, which is how a program carries glue for a type no
/// body of its own constructs.
fn physical_with_roots(source: &str, roots: &[&str]) -> PhysicalModule {
    let mut parsed = hew_parser::parse(source);
    assert!(parsed.errors.is_empty(), "{:?}", parsed.errors);
    hew_compile::attach_prelude_std_modules(&mut parsed.program);
    let checked = Checker::new(ModuleRegistry::new(vec![])).check_program(&parsed.program);
    assert!(checked.errors.is_empty(), "{:?}", checked.errors);
    let hir = lower_program_host_target(&parsed.program, &checked, &ResolutionCtx);
    assert!(hir.diagnostics.is_empty(), "{:?}", hir.diagnostics);
    let selected: Vec<hew_types::DefId> = roots
        .iter()
        .map(|name| {
            hir.module
                .items
                .iter()
                .find_map(|item| match item {
                    hew_hir::HirItem::Function(function) if function.name == *name => {
                        Some(function.declaration)
                    }
                    _ => None,
                })
                .unwrap_or_else(|| panic!("source must define `{name}`"))
        })
        .collect();
    let lowered = hew_sir::lower_module_with_roots(&hir.module, &checked, &selected).unwrap();
    assert!(hew_sir::verify_module(&lowered.module).is_empty());
    let target = physical_target_for_inventory(
        &native_emission_triple(),
        &hew_mir::physical::physical_type_inventory(&lowered.module),
    )
    .unwrap();
    hew_mir::lower_physical_module(&lowered.module, target)
        .unwrap()
        .module()
        .clone()
}

fn physical_for_triple(source: &str, triple: &str) -> PhysicalModule {
    let mut parsed = hew_parser::parse(source);
    assert!(parsed.errors.is_empty(), "{:?}", parsed.errors);
    hew_compile::attach_prelude_std_modules(&mut parsed.program);
    let checked = Checker::new(ModuleRegistry::new(vec![])).check_program(&parsed.program);
    assert!(checked.errors.is_empty(), "{:?}", checked.errors);
    let hir = lower_program_host_target(&parsed.program, &checked, &ResolutionCtx);
    assert!(hir.diagnostics.is_empty(), "{:?}", hir.diagnostics);
    let lowered = hew_sir::lower_module(&hir.module, &checked);
    assert!(
        lowered.statuses.iter().any(|status| status.name == "main"
            && matches!(status.status, hew_sir::SirLoweringStatus::Lowered)),
        "{:?}",
        lowered.statuses
    );
    assert!(hew_sir::verify_module(&lowered.module).is_empty());
    let target = physical_target_for_inventory(
        triple,
        &hew_mir::physical::physical_type_inventory(&lowered.module),
    )
    .unwrap();
    hew_mir::lower_physical_module(&lowered.module, target)
        .unwrap()
        .module()
        .clone()
}

fn selected_symbol(
    module: &PhysicalModule,
    ty: &ResolvedTy,
    capability: ValueCapability,
) -> String {
    let index = module
        .value_capabilities
        .keys()
        .position(|key| key == &(ty.clone(), capability))
        .unwrap();
    format!("__hew_value_callback_{index}")
}

fn llvm<'ctx>(ctx: &'ctx Context, physical: &PhysicalModule) -> Module<'ctx> {
    let machine = crate::llvm::target_machine_for_triple_with_opt_level(
        &physical.target.triple,
        OptLevel::O0,
    )
    .unwrap();
    build_module(ctx, physical, "key_callbacks", &machine).unwrap()
}

// Exercise a physical recipe below source admission while retaining the exact
// component callback table that came from the checked source fixture.
fn add_recipe_callback<'ctx>(
    ctx: &'ctx Context,
    llvm: Module<'ctx>,
    physical: &PhysicalModule,
    name: &str,
    capability: ValueCapability,
    emit: impl FnOnce(
        &mut SelectedValueEmitter<'_, 'ctx, '_>,
        PointerValue<'ctx>,
        Option<PointerValue<'ctx>>,
    ) -> CodegenResult<()>,
) -> Module<'ctx> {
    let callbacks = physical
        .value_capabilities
        .keys()
        .map(|(ty, cap)| {
            (
                (ty.clone(), *cap),
                llvm.get_function(&selected_symbol(physical, ty, *cap))
                    .unwrap(),
            )
        })
        .collect();
    let ptr = ctx.ptr_type(AddressSpace::default());
    let count = if capability == ValueCapability::Hash {
        3
    } else {
        4
    };
    let function = llvm.add_function(
        name,
        ctx.i32_type().fn_type(&vec![ptr.into(); count], false),
        None,
    );
    let parent = ModuleEmitter {
        debug: None,
        ctx,
        module: physical,
        target_data: &TargetData::create(&physical.target.data_layout),
        llvm,
        functions: BTreeMap::new(),
        ramps: BTreeMap::new(),
        value_callbacks: BTreeMap::new(),
        replaceable: false,
    };
    let mut emitter =
        SelectedValueEmitter::new(&parent, &callbacks, function, capability, false).unwrap();
    let lhs = emitter.parameter(0).unwrap();
    let rhs = if capability == ValueCapability::Eq {
        Some(emitter.parameter(1).unwrap())
    } else {
        None
    };
    emit(&mut emitter, lhs, rhs).unwrap();
    parent.llvm
}

fn engine<'ctx>(llvm: &Module<'ctx>, optimized: bool) -> ExecutionEngine<'ctx> {
    // The test calls these otherwise-private callbacks by address, so retain
    // their entry points while applying the production optimization pipeline.
    for function in llvm.get_functions() {
        if function
            .get_name()
            .to_bytes()
            .starts_with(b"__hew_value_callback_")
        {
            function.set_linkage(Linkage::External);
        }
    }
    let level = if optimized {
        OptLevel::O2
    } else {
        OptLevel::O0
    };
    let triple = native_emission_triple();
    let machine = crate::llvm::target_machine_for_triple_with_opt_level(&triple, level).unwrap();
    llvm.set_triple(&machine.get_triple());
    crate::llvm::run_module_pipeline(llvm, &machine, level).unwrap();
    crate::physical::test_runtime::disable_stack_check_for_jit(llvm);
    let engine = llvm
        .create_jit_execution_engine(inkwell::OptimizationLevel::None)
        .unwrap();
    crate::physical::test_runtime::bind_runtime(llvm, &engine);
    engine
}

fn callbacks<'ctx>(
    engine: &ExecutionEngine<'ctx>,
    module: &PhysicalModule,
    ty: &ResolvedTy,
) -> (
    JitFunction<'ctx, HashCallback>,
    JitFunction<'ctx, EqCallback>,
) {
    // SAFETY: the emitter declares precisely these slot/result/fault ABIs.
    unsafe {
        (
            engine
                .get_function(&selected_symbol(module, ty, ValueCapability::Hash))
                .unwrap(),
            engine
                .get_function(&selected_symbol(module, ty, ValueCapability::Eq))
                .unwrap(),
        )
    }
}

fn hash<T>(callback: &JitFunction<'_, HashCallback>, value: &T) -> u64 {
    let mut output = 0xfeedface;
    let mut fault = std::ptr::dangling_mut::<c_void>();
    // SAFETY: callers select a callback matching T's physical representation.
    let status = unsafe {
        callback.call(
            std::ptr::from_ref(value).cast(),
            &raw mut output,
            &raw mut fault,
        )
    };
    assert_eq!(status, 0);
    assert!(fault.is_null());
    output
}

fn equal<T>(callback: &JitFunction<'_, EqCallback>, lhs: &T, rhs: &T) -> bool {
    let mut output = false;
    let mut fault = std::ptr::dangling_mut::<c_void>();
    // SAFETY: callers provide two live slots matching the selected callback type.
    let status = unsafe {
        callback.call(
            std::ptr::from_ref(lhs).cast(),
            std::ptr::from_ref(rhs).cast(),
            &raw mut output,
            &raw mut fault,
        )
    };
    assert_eq!(status, 0);
    assert!(fault.is_null());
    output
}

#[test]
fn scalar_float_keys_separate_signed_zeros_and_share_one_nan() {
    for optimized in [false, true] {
        let physical = physical("fn main() { let values: HashMap<f64, i64> = HashMap.new(); }");
        let ctx = Context::create();
        let llvm = llvm(&ctx, &physical);
        let engine = engine(&llvm, optimized);
        let (hash_fn, eq_fn) = callbacks(&engine, &physical, &ResolvedTy::F64);
        let nan = f64::from_bits(0x7ff8_0000_0000_0042);
        let other_nan = f64::from_bits(0xfff8_0000_0000_0000);
        for value in [0.0, -0.0, 1.5, f64::INFINITY] {
            assert!(equal(&eq_fn, &value, &value));
            assert_eq!(hash(&hash_fn, &value), value.to_bits());
        }
        assert!(!equal(&eq_fn, &0.0, &-0.0));
        assert!(equal(&eq_fn, &nan, &other_nan));
        for value in [nan, other_nan] {
            assert_eq!(hash(&hash_fn, &value), 0x7ff8_0000_0000_0000);
        }
    }
}

#[test]
fn aggregate_hash_ignores_padding_and_composes_exact_user_field_methods() {
    for optimized in [false, true] {
        let physical = physical(
            r"
        type Inner { id: i64; }
        impl Hash for Inner { fn hash(self) -> i64 { self.id % 10 } }
        impl Eq for Inner { fn eq(self, other: Inner) -> bool { self.id % 10 == other.id % 10 } }
        type Outer { tag: u8; inner: Inner; }
        fn main() { let values: HashMap<Outer, i64> = HashMap.new(); }
    ",
        );
        let outer = ResolvedTy::named_head(
            hew_types::TypeHead::of_declaration(
                &physical.defs,
                physical
                    .defs
                    .lookup_path("Outer")
                    .map(hew_types::NominalId::of_declaration)
                    .unwrap(),
            ),
            vec![],
        );
        let ctx = Context::create();
        let llvm = llvm(&ctx, &physical);
        let engine = engine(&llvm, optimized);
        let (hash_fn, eq_fn) = callbacks(&engine, &physical, &outer);
        // Aligned storage with intentionally distinct padding bytes. The real field
        // offsets are read from the target, not assumed from a Rust field layout.
        let structure = llvm_type(&ctx, &physical.target.layout(&outer).unwrap().repr)
            .unwrap()
            .into_struct_type();
        let target = TargetData::create(&physical.target.data_layout);
        let tag_offset = usize::try_from(target.offset_of_element(&structure, 0).unwrap()).unwrap();
        let inner_offset =
            usize::try_from(target.offset_of_element(&structure, 1).unwrap()).unwrap();
        let mut left = [0xaaaa_aaaa_aaaa_aaaau64; 2];
        let mut right = [0x5555_5555_5555_5555u64; 2];
        // SAFETY: both arrays cover the verified 16-byte record and are i64 aligned.
        unsafe {
            let a = left.as_mut_ptr().cast::<u8>();
            let b = right.as_mut_ptr().cast::<u8>();
            a.add(tag_offset).write(7);
            b.add(tag_offset).write(7);
            a.add(inner_offset).cast::<i64>().write(1);
            b.add(inner_offset).cast::<i64>().write(11);
        }
        assert!(equal(&eq_fn, &left, &right));
        assert_eq!(hash(&hash_fn, &left), hash(&hash_fn, &right));
    }
}

#[test]
fn counted_strings_and_byte_regions_ignore_owner_identity() {
    for optimized in [false, true] {
        let physical = physical(
            r"
        fn main() { let strings: HashMap<string, i64> = HashMap.new(); }
    ",
        );
        let ctx = Context::create();
        let llvm = llvm(&ctx, &physical);
        // The base's legacy collection gate refuses bytes keys. Exercise the byte
        // recipe directly without weakening that gate or fabricating a selection.
        let llvm = add_recipe_callback(
            &ctx,
            llvm,
            &physical,
            "bytes_hash",
            ValueCapability::Hash,
            |emitter, lhs, rhs| emitter.bytes(lhs, rhs),
        );
        let llvm = add_recipe_callback(
            &ctx,
            llvm,
            &physical,
            "bytes_eq",
            ValueCapability::Eq,
            |emitter, lhs, rhs| emitter.bytes(lhs, rhs),
        );
        llvm.verify().unwrap();
        let engine = engine(&llvm, optimized);
        let (string_hash, string_eq) = callbacks(&engine, &physical, &ResolvedTy::String);
        // SAFETY: these wrappers use the same declared callback ABI as key descriptors.
        let bytes_hash = unsafe { engine.get_function::<HashCallback>("bytes_hash").unwrap() };
        // SAFETY: the equality wrapper takes two byte slots and result/fault outputs.
        let bytes_eq = unsafe { engine.get_function::<EqCallback>("bytes_eq").unwrap() };
        // SAFETY: literal constructors receive readable counted data and unique
        // outputs; all handles stay live until the last JIT callback returns.
        unsafe {
            let mut a = std::ptr::null_mut();
            let mut b = std::ptr::null_mut();
            let mut c = std::ptr::null_mut();
            hew_runtime::string::hew_string_literal_new(b"a\0b".as_ptr(), 3, &raw mut a);
            hew_runtime::string::hew_string_literal_new(b"a\0b".as_ptr(), 3, &raw mut b);
            hew_runtime::string::hew_string_literal_new(b"a\0c".as_ptr(), 3, &raw mut c);
            assert!(equal(&string_eq, &a, &b));
            assert!(!equal(&string_eq, &a, &c));
            assert_eq!(hash(&string_hash, &a), hash(&string_hash, &b));
            hew_runtime::string::hew_string_drop(a);
            hew_runtime::string::hew_string_drop(b);
            hew_runtime::string::hew_string_drop(c);
        }
        let left_data = b"xxa\0byy";
        let right_data = b"a\0b";
        let left = hew_runtime::bytes::BytesTriple {
            ptr: left_data.as_ptr().cast_mut(),
            offset: 2,
            len: 3,
        };
        let right = hew_runtime::bytes::BytesTriple {
            ptr: right_data.as_ptr().cast_mut(),
            offset: 0,
            len: 3,
        };
        assert!(equal(&bytes_eq, &left, &right));
        assert_eq!(hash(&bytes_hash, &left), hash(&bytes_hash, &right));
        let empty = hew_runtime::bytes::BytesTriple {
            ptr: std::ptr::null_mut(),
            offset: 0,
            len: 0,
        };
        assert!(equal(&bytes_eq, &empty, &empty));
        assert_eq!(hash(&bytes_hash, &empty), FNV_OFFSET);
    }
}

#[test]
fn user_fault_preserves_status_pointer_and_unwritten_callback_result() {
    for optimized in [false, true] {
        let physical = physical(
            r"type Inner {
    id: i64;
}

impl Hash for Inner {
    fn hash(self) -> i64 {
        1
    }
}

impl Eq for Inner {
    fn eq(self, other: Inner) -> bool {
        true
    }
}

type Outer {
    inner: Inner;
}

fn main() {
    let values: HashMap<Outer, i64> = HashMap.new();
}
",
        );
        let ctx = Context::create();
        let llvm = ctx.create_module("key_fault");
        llvm.set_data_layout(&TargetData::create(&physical.target.data_layout).get_data_layout());
        let mut emitter = ModuleEmitter {
            debug: None,
            ctx: &ctx,
            module: &physical,
            target_data: &TargetData::create(&physical.target.data_layout),
            llvm,
            functions: BTreeMap::new(),
            ramps: BTreeMap::new(),
            value_callbacks: BTreeMap::new(),
            replaceable: false,
        };
        emitter.declare_functions(false).unwrap();
        emitter.emit_managed_descriptors().unwrap();
        emitter.emit_selected_value_callbacks().unwrap();
        // Model the private callable's failure ABI with a distinct nonzero status
        // and an opaque pointer. It deliberately dirties its own scratch result.
        // Unused coroutine bodies are declarations in this isolated ABI fixture.
        for ramp in emitter.ramps.values() {
            ramp.set_linkage(Linkage::External);
        }
        for plan in physical.value_capabilities.values() {
            if let PhysicalValueMethod::User(id) = plan.method {
                let function = emitter.functions[&id];
                let builder = ctx.create_builder();
                builder.position_at_end(ctx.append_basic_block(function, "fault"));
                let count = function.count_params();
                let output = function
                    .get_nth_param(count - 2)
                    .unwrap()
                    .into_pointer_value();
                let fault = function
                    .get_nth_param(count - 1)
                    .unwrap()
                    .into_pointer_value();
                let layout = physical.callables[id.0 as usize]
                    .return_layout(&physical.target)
                    .unwrap()
                    .unwrap();
                builder
                    .build_store(output, llvm_type(&ctx, &layout.repr).unwrap().const_zero())
                    .unwrap();
                builder
                    .build_store(
                        fault,
                        ctx.i64_type()
                            .const_int(0x1234, false)
                            .const_to_pointer(ctx.ptr_type(AddressSpace::default())),
                    )
                    .unwrap();
                builder
                    .build_return(Some(&ctx.i32_type().const_int(77, false)))
                    .unwrap();
            }
        }
        emitter.llvm.verify().unwrap();
        let engine = engine(&emitter.llvm, optimized);
        let outer = ResolvedTy::named_head(
            hew_types::TypeHead::of_declaration(
                &physical.defs,
                physical
                    .defs
                    .lookup_path("Outer")
                    .map(hew_types::NominalId::of_declaration)
                    .unwrap(),
            ),
            vec![],
        );
        let (hash_fn, eq_fn) = callbacks(&engine, &physical, &outer);
        let input = 1i64;
        let mut hash_out = 0xfeed_face_cafe_beefu64;
        let mut eq_out = true;
        let mut fault = std::ptr::null_mut();
        // SAFETY: Outer contains one i64 field. Both callback signatures and the
        // writable result/fault slots match the generated ABI; fault is never read.
        unsafe {
            assert_eq!(
                hash_fn.call(
                    std::ptr::from_ref(&input).cast(),
                    &raw mut hash_out,
                    &raw mut fault
                ),
                77
            );
            assert_eq!(hash_out, 0xfeed_face_cafe_beef);
            assert_eq!(fault as usize, 0x1234);
            fault = std::ptr::null_mut();
            assert_eq!(
                eq_fn.call(
                    std::ptr::from_ref(&input).cast(),
                    std::ptr::from_ref(&input).cast(),
                    &raw mut eq_out,
                    &raw mut fault
                ),
                77
            );
            assert!(eq_out);
            assert_eq!(fault as usize, 0x1234);
        }
    }
}

#[test]
fn owned_user_key_methods_receive_borrowed_slots_and_override_structure() {
    for optimized in [false, true] {
        let physical = physical(
            r"type Key {
    name: string;
}

impl Hash for Key {
    fn hash(self) -> i64 {
        55
    }
}

impl Eq for Key {
    fn eq(self, other: Key) -> bool {
        true
    }
}

fn main() {
    let values: HashMap<Key, i64> = HashMap.new();
}
",
        );
        for plan in physical.value_capabilities.values() {
            if let PhysicalValueMethod::User(id) = plan.method {
                assert!(physical.callables[id.0 as usize]
                    .params
                    .iter()
                    .all(|param| param.carrier == ParamCarrier::Indirect));
            }
        }
        let ctx = Context::create();
        let llvm = llvm(&ctx, &physical);
        let engine = engine(&llvm, optimized);
        let (hash_fn, eq_fn) = callbacks(
            &engine,
            &physical,
            &ResolvedTy::named_head(
                hew_types::TypeHead::of_declaration(
                    &physical.defs,
                    physical
                        .defs
                        .lookup_path("Key")
                        .map(hew_types::NominalId::of_declaration)
                        .unwrap(),
                ),
                vec![],
            ),
        );
        // SAFETY: Key has exactly one managed-string pointer field; both strings
        // outlive the borrowed key callbacks and are released once afterwards.
        unsafe {
            let mut left = std::ptr::null_mut();
            let mut right = std::ptr::null_mut();
            hew_runtime::string::hew_string_literal_new(b"left".as_ptr(), 4, &raw mut left);
            hew_runtime::string::hew_string_literal_new(b"right".as_ptr(), 5, &raw mut right);
            assert_eq!(hash(&hash_fn, &left), 55);
            assert!(equal(&eq_fn, &left, &right));
            hew_runtime::string::hew_string_drop(left);
            hew_runtime::string::hew_string_drop(right);
        }
    }
}

#[test]
fn key_descriptors_require_construction_and_complete_selected_plans() {
    // `inspect` is an export root rather than a callee of `main`: its
    // signature admits the `HashMap<i64, bool>` glue while no body in the
    // program constructs one. That is the case the descriptor rule has to
    // discriminate from the map `main` actually creates.
    let mut physical = physical_with_roots(
        r"
        fn inspect(values: HashMap<i64, bool>) -> i64 { values.len() }
        fn main() { let values: HashMap<i64, i64> = HashMap.new(); }
    ",
        &["inspect"],
    );
    let ctx = Context::create();
    let module = llvm(&ctx, &physical);
    let borrowed = physical
        .map_glue
        .iter()
        .find(|glue| glue.value.ty == ResolvedTy::Bool)
        .unwrap();
    let constructed = physical
        .map_glue
        .iter()
        .find(|glue| glue.value.ty == ResolvedTy::I64)
        .unwrap();
    assert!(module
        .get_global(&map_key_descriptor_symbol(borrowed.id))
        .is_none());
    assert!(module
        .get_global(&map_key_descriptor_symbol(constructed.id))
        .is_some());
    physical
        .value_capabilities
        .remove(&(ResolvedTy::I64, ValueCapability::Hash));
    let emitter = ModuleEmitter {
        debug: None,
        ctx: &ctx,
        module: &physical,
        target_data: &TargetData::create(&physical.target.data_layout),
        llvm: ctx.create_module("missing_key"),
        functions: BTreeMap::new(),
        ramps: BTreeMap::new(),
        value_callbacks: BTreeMap::new(),
        replaceable: false,
    };
    assert!(emitter
        .emit_selected_value_callbacks()
        .unwrap_err()
        .to_string()
        .contains("lacks selected Hash"));
}

#[test]
fn selected_vector_hash_and_equality_walk_live_elements_and_active_fields() {
    for optimized in [false, true] {
        let physical = physical(
            r"
        fn main() {
            let values: HashMap<i64, i64> = HashMap.new();
            let vector = [1];
            let optional = vector.get(0);
        }
    ",
        );
        let ctx = Context::create();
        let llvm = llvm(&ctx, &physical);
        let variant = physical.variant_glue.first().unwrap().id;
        let llvm = add_recipe_callback(
            &ctx,
            llvm,
            &physical,
            "vector_eq",
            ValueCapability::Eq,
            |emitter, lhs, rhs| emitter.vector(&ResolvedTy::I64, lhs, rhs),
        );
        let llvm = add_recipe_callback(
            &ctx,
            llvm,
            &physical,
            "vector_hash",
            ValueCapability::Hash,
            |emitter, lhs, rhs| emitter.vector(&ResolvedTy::I64, lhs, rhs),
        );
        let llvm = add_recipe_callback(
            &ctx,
            llvm,
            &physical,
            "variant_eq",
            ValueCapability::Eq,
            |emitter, lhs, rhs| emitter.variant(variant, lhs, rhs),
        );
        let llvm = add_recipe_callback(
            &ctx,
            llvm,
            &physical,
            "variant_hash",
            ValueCapability::Hash,
            |emitter, lhs, rhs| emitter.variant(variant, lhs, rhs),
        );
        llvm.verify().unwrap();
        let engine = engine(&llvm, optimized);
        // SAFETY: both wrappers have the slot/slot/bool-out/fault-out ABI.
        let vec_eq = unsafe { engine.get_function::<EqCallback>("vector_eq").unwrap() };
        // SAFETY: the wrapper has the slot/hash-out/fault-out ABI.
        let vec_hash = unsafe { engine.get_function::<HashCallback>("vector_hash").unwrap() };
        // SAFETY: the wrapper consumes the exact Option slot representation.
        let variant_eq = unsafe { engine.get_function::<EqCallback>("variant_eq").unwrap() };
        // SAFETY: the wrapper consumes the exact Option slot representation.
        let variant_hash = unsafe { engine.get_function::<HashCallback>("variant_hash").unwrap() };
        let layout = hew_runtime::vec::HewValueLayout {
            code_owner: core::ptr::null(),
            managed: core::ptr::null(),
            release_start: None,
            size: std::mem::size_of::<i64>(),
            align: std::mem::align_of::<i64>(),
            ownership_kind: HewTypeOwnershipKind::Plain,
            clone_fn: None,
            drop_fn: None,
        };
        // SAFETY: each vector owns copied i64 slots described by layout and remains
        // live and unmodified during equality. Every vector is freed once.
        unsafe {
            let mut a = hew_runtime::vec::hew_vec_new_with_elem_layout(&raw const layout);
            let mut b = hew_runtime::vec::hew_vec_new_with_elem_layout(&raw const layout);
            let mut c = hew_runtime::vec::hew_vec_new_with_elem_layout(&raw const layout);
            assert!(equal(&vec_eq, &a, &b));
            assert_eq!(hash(&vec_hash, &a), hash(&vec_hash, &b));
            for value in [1i64, 2, 3] {
                hew_runtime::vec::hew_vec_push_owned(&raw mut a, std::ptr::from_ref(&value).cast());
                hew_runtime::vec::hew_vec_push_owned(&raw mut b, std::ptr::from_ref(&value).cast());
            }
            for value in [1i64, 2, 4] {
                hew_runtime::vec::hew_vec_push_owned(&raw mut c, std::ptr::from_ref(&value).cast());
            }
            assert!(equal(&vec_eq, &a, &b));
            assert_eq!(hash(&vec_hash, &a), hash(&vec_hash, &b));
            assert!(!equal(&vec_eq, &a, &c));
            assert_ne!(hash(&vec_hash, &a), hash(&vec_hash, &c));
            let last = 4i64;
            hew_runtime::vec::hew_vec_push_owned(&raw mut b, std::ptr::from_ref(&last).cast());
            assert!(!equal(&vec_eq, &a, &b));
            hew_runtime::vec::hew_vec_free_owned(a);
            hew_runtime::vec::hew_vec_free_owned(b);
            hew_runtime::vec::hew_vec_free_owned(c);
        }
        // Option<i64>'s active arm is target-laid out as tag plus aligned i64.
        let option = physical.variant_glue.first().unwrap();
        let layout = physical.target.variant_layout(&option.ty).unwrap();
        let object = llvm_type(&ctx, &layout.object.repr)
            .unwrap()
            .into_struct_type();
        let target = TargetData::create(&physical.target.data_layout);
        assert_eq!(target.get_abi_size(&object), 16);
        assert_eq!(target.offset_of_element(&object, 1), Some(8));
        assert!(equal(&variant_eq, &[0u64, 3], &[0u64, 3]));
        assert!(!equal(&variant_eq, &[0u64, 3], &[0u64, 4]));
        assert!(!equal(&variant_eq, &[0u64, 3], &[1u64, 3]));
        assert!(equal(&variant_eq, &[1u64, 3], &[1u64, 99]));
        // The tag is mixed first, then the active arm's payload. Bytes past the
        // one-byte tag and an inactive payload never reach the hash.
        let mix = |state: u64, value: u64| (state ^ value).wrapping_mul(FNV_PRIME);
        assert_eq!(hash(&variant_hash, &[0u64, 3]), mix(mix(FNV_OFFSET, 0), 3));
        assert_eq!(
            hash(&variant_hash, &[0xaaaa_aaaa_aaaa_aa00u64, 3]),
            hash(&variant_hash, &[0u64, 3])
        );
        assert_ne!(
            hash(&variant_hash, &[0u64, 3]),
            hash(&variant_hash, &[0u64, 4])
        );
        assert_eq!(hash(&variant_hash, &[1u64, 3]), mix(FNV_OFFSET, 1));
        assert_eq!(
            hash(&variant_hash, &[1u64, 3]),
            hash(&variant_hash, &[1u64, 99])
        );
    }
}

#[test]
fn fieldless_enum_keys_hash_and_compare_by_tag_alone() {
    for optimized in [false, true] {
        let physical = physical(
            r"
        enum Color { Red; Green; Blue; }
        fn main() { let values: HashSet<Color> = HashSet.new(); }
    ",
        );
        let color = ResolvedTy::named_head(
            hew_types::TypeHead::of_declaration(
                &physical.defs,
                physical
                    .defs
                    .lookup_path("Color")
                    .map(hew_types::NominalId::of_declaration)
                    .unwrap(),
            ),
            vec![],
        );
        let ctx = Context::create();
        let llvm = llvm(&ctx, &physical);
        // No payload dispatch: neither callback branches on the tag.
        for capability in [ValueCapability::Hash, ValueCapability::Eq] {
            let function = llvm
                .get_function(&selected_symbol(&physical, &color, capability))
                .unwrap();
            assert_eq!(function.count_basic_blocks(), 2, "{capability:?}");
        }
        let engine = engine(&llvm, optimized);
        let (hash_fn, eq_fn) = callbacks(&engine, &physical, &color);
        let mix = |state: u64, value: u64| (state ^ value).wrapping_mul(FNV_PRIME);
        for tag in 0u8..3 {
            assert_eq!(hash(&hash_fn, &tag), mix(FNV_OFFSET, u64::from(tag)));
            for other in 0u8..3 {
                assert_eq!(equal(&eq_fn, &tag, &other), tag == other);
            }
        }
    }
}

/// A fieldless enum's hash, `(FNV_OFFSET ^ tag) * FNV_PRIME`, is a bijection
/// on the low `k` bits of the tag for every `k`: xor with a constant is, and
/// so is multiplication by an odd number modulo `2^k`. Distinct tags below a
/// power-of-two capacity therefore take distinct home slots, so lookups in a
/// table at least as large as the enum never collide.
#[test]
fn fieldless_enum_tags_take_distinct_home_slots() {
    use hew_cabi::hash_policy::home_slot;
    assert_eq!(FNV_PRIME % 2, 1);
    let mut cap = hew_cabi::hash_policy::INITIAL_CAPACITY;
    while cap <= 1 << 12 {
        let mut seen = vec![false; cap];
        for tag in 0..cap as u64 {
            let slot = home_slot((FNV_OFFSET ^ tag).wrapping_mul(FNV_PRIME), cap);
            assert!(!seen[slot], "tag {tag} collides at capacity {cap}");
            seen[slot] = true;
        }
        cap *= 2;
    }
}

#[test]
fn absent_components_and_unadmitted_collection_recipes_fail_closed() {
    let mut physical = physical(
        r"
        type Key { id: i64; }
        fn main() { let values: HashMap<Key, i64> = HashMap.new(); }
    ",
    );
    let ctx = Context::create();
    physical
        .value_capabilities
        .remove(&(ResolvedTy::I64, ValueCapability::Hash));
    let emitter = ModuleEmitter {
        debug: None,
        ctx: &ctx,
        module: &physical,
        target_data: &TargetData::create(&physical.target.data_layout),
        llvm: ctx.create_module("missing_component"),
        functions: BTreeMap::new(),
        ramps: BTreeMap::new(),
        value_callbacks: BTreeMap::new(),
        replaceable: false,
    };
    assert!(emitter
        .emit_selected_value_callbacks()
        .unwrap_err()
        .to_string()
        .contains("has no callback"));
    // Malformed physical recipes must refuse even if a table entry exists.
    let key = (
        ResolvedTy::named_head(
            hew_types::TypeHead::of_declaration(
                &physical.defs,
                physical
                    .defs
                    .lookup_path("Key")
                    .map(hew_types::NominalId::of_declaration)
                    .unwrap(),
            ),
            vec![],
        ),
        ValueCapability::Eq,
    );
    for (method, reason) in [
        (
            PhysicalValueMethod::Map(PhysicalMapId(0)),
            "uses another type's recipe",
        ),
        (
            PhysicalValueMethod::Set(PhysicalSetId(0)),
            "unknown physical set glue",
        ),
    ] {
        let mut malformed = physical.clone();
        malformed
            .value_capabilities
            .retain(|candidate, _| candidate == &key);
        malformed.value_capabilities.get_mut(&key).unwrap().method = method;
        let emitter = ModuleEmitter {
            debug: None,
            ctx: &ctx,
            module: &malformed,
            target_data: &TargetData::create(&malformed.target.data_layout),
            llvm: ctx.create_module("unadmitted_recipe"),
            functions: BTreeMap::new(),
            ramps: BTreeMap::new(),
            value_callbacks: BTreeMap::new(),
            replaceable: false,
        };
        let refusal = emitter
            .emit_selected_value_callbacks()
            .unwrap_err()
            .to_string();
        assert!(refusal.contains(reason), "{refusal}");
    }
}

#[test]
fn key_callback_layouts_and_private_calls_verify_on_windows_and_macos() {
    let source = r"
        type Key { name: string; }
        impl Hash for Key { fn hash(self) -> i64 { 55 } }
        impl Eq for Key { fn eq(self, other: Key) -> bool { true } }
        fn main() {
            let values: HashMap<Key, i64> = HashMap.new();
            let floats: HashMap<f64, i64> = HashMap.new();
            let set: HashSet<i64> = HashSet.new();
        }
    ";
    for triple in ["x86_64-pc-windows-msvc", "aarch64-apple-darwin"] {
        let physical = physical_for_triple(source, triple);
        let ctx = Context::create();
        let llvm = llvm(&ctx, &physical);
        let llvm = add_recipe_callback(
            &ctx,
            llvm,
            &physical,
            "bytes_hash",
            ValueCapability::Hash,
            |emitter, lhs, rhs| emitter.bytes(lhs, rhs),
        );
        llvm.verify().unwrap();
        for glue in &physical.map_glue {
            assert!(llvm
                .get_global(&map_key_descriptor_symbol(glue.id))
                .is_some());
        }
        for glue in &physical.set_glue {
            assert!(llvm
                .get_global(&set_key_descriptor_symbol(glue.id))
                .is_some());
        }
    }
}

#[path = "physical_value_call_tests.rs"]
mod value_calls;
