mod borrow_fixture {
    include!(concat!(
        env!("CARGO_MANIFEST_DIR"),
        "/../hew-sir/tests/support/borrowed_aggregate.rs"
    ));
}

mod utf8_fixture {
    include!(concat!(
        env!("CARGO_MANIFEST_DIR"),
        "/../hew-sir/tests/support/runtime_utf8.rs"
    ));
}

use std::collections::BTreeMap;

use hew_hir::{lower_program_host_target, ItemId, ResolutionCtx};
use hew_sir::{
    BlockArg, BoundaryDecision, BoundaryOperand, CallableInstance, CheckedFailure, Edge,
    FunctionSourceOrigin, Operand, Provenance, SemBlock, SemCallConv, SemCallable, SemCallableKind,
    SemFunction, SemModule, SemOp, SemOpKind, SemSignature, SemTerminator, ValueDef, ValueId,
};
use hew_types::{
    module_registry::ModuleRegistry, Checker, CloneKind, DefId, EntryExitPlan, SendFact, TypeFacts,
    TypeInstanceKey, ValueClass,
};

use super::*;

#[test]
fn borrowed_field_chain_emits_no_vector_clone_for_its_reads() {
    use inkwell::values::AnyValue;

    fn vector_clone_calls(semantic: &SemModule) -> usize {
        let triple = native_emission_triple();
        let inventory = hew_mir::physical::physical_type_inventory(semantic);
        let target = physical_target_for_inventory(&triple, &inventory).unwrap();
        let physical = hew_mir::lower_physical_module(semantic, target).unwrap();
        let ctx = Context::create();
        let machine =
            crate::llvm::target_machine_for_triple_with_opt_level(&triple, OptLevel::O0).unwrap();
        let llvm = build_module(&ctx, physical.module(), "field_loans", &machine).unwrap();
        llvm.verify().unwrap();
        let symbol = emitted_symbol(physical.module(), &physical.module().callables[0]);
        llvm.get_functions()
            .filter(|function| {
                let name = function.get_name().to_string_lossy();
                name == symbol || name.starts_with(&format!("{symbol}$resume"))
            })
            .map(|function| {
                function
                    .print_to_string()
                    .to_string()
                    .matches("call ptr @hew_vec_clone_owned(")
                    .count()
            })
            .sum()
    }

    let borrowed = borrow_fixture::nested_borrow_module();
    let mut copied = borrowed.clone();
    for operation in copied
        .functions
        .iter_mut()
        .flat_map(|f| &mut f.blocks)
        .flat_map(|b| &mut b.ops)
    {
        match &operation.kind {
            SemOpKind::AggregateProjectBorrow {
                shape,
                aggregate,
                field,
            } => {
                operation.kind = SemOpKind::AggregateProjectCopy {
                    shape: *shape,
                    aggregate: aggregate.clone(),
                    field: *field,
                };
                operation.results[0].own = OwnKind::Owned;
            }
            SemOpKind::EndBorrow { borrow } => {
                operation.kind = SemOpKind::DestroyValue {
                    value: borrow.clone(),
                };
            }
            _ => {}
        }
    }
    assert_eq!(
        vector_clone_calls(&copied) - vector_clone_calls(&borrowed),
        2,
        "both the nested record and vector projection must avoid cloning their vector"
    );
}

#[test]
fn vector_descriptor_matches_the_runtime_c_abi() {
    use hew_runtime::vec::{HewValueLayout, HewVec};
    use std::mem::{align_of, offset_of, size_of};

    let triple = native_emission_triple();
    let physical = physical_target_for_triple(&triple).unwrap();
    let target = TargetData::create(&physical.data_layout);
    let ctx = Context::create();
    let header = collections::vector_header_type(&ctx, &target);
    for (index, expected) in [
        offset_of!(HewVec, data),
        offset_of!(HewVec, len),
        offset_of!(HewVec, front),
        offset_of!(HewVec, cap),
        offset_of!(HewVec, elem_size),
    ]
    .into_iter()
    .enumerate()
    {
        assert_eq!(
            target.offset_of_element(&header, u32::try_from(index).unwrap()),
            Some(expected as u64)
        );
    }
    let descriptor = value_descriptor_type(&ctx, &target);
    assert_eq!(
        target.get_abi_size(&descriptor),
        size_of::<HewValueLayout>() as u64
    );
    assert_eq!(
        target.get_abi_alignment(&descriptor) as usize,
        align_of::<HewValueLayout>()
    );
    for (index, expected) in [
        offset_of!(HewValueLayout, size),
        offset_of!(HewValueLayout, align),
        offset_of!(HewValueLayout, ownership_kind),
        offset_of!(HewValueLayout, release_flags),
        offset_of!(HewValueLayout, clone_fn),
        offset_of!(HewValueLayout, drop_fn),
        offset_of!(HewValueLayout, release_start),
        offset_of!(HewValueLayout, code_owner),
        offset_of!(HewValueLayout, managed),
    ]
    .into_iter()
    .enumerate()
    {
        assert_eq!(
            target.offset_of_element(&descriptor, u32::try_from(index).unwrap()),
            Some(expected as u64)
        );
    }
}

#[test]
fn utf8_decode_emits_typed_outcomes_with_reusable_scratch() {
    let semantic = utf8_fixture::decode_module();
    assert!(hew_sir::verify_module(&semantic).is_empty());
    let triple = native_emission_triple();
    let inventory = hew_mir::physical::physical_type_inventory(&semantic);
    let target = physical_target_for_inventory(&triple, &inventory).unwrap();
    let physical = hew_mir::lower_physical_module(&semantic, target).unwrap();
    let ctx = Context::create();
    let machine =
        crate::llvm::target_machine_for_triple_with_opt_level(&triple, OptLevel::O0).unwrap();
    let module = build_module(&ctx, physical.module(), "utf8_decode", &machine).unwrap();
    module.verify().unwrap();
    let decoder = module
        .get_function("hew_bytes_decode_utf8")
        .expect("decoder ABI call");
    assert_eq!(
        decoder.get_type().get_return_type(),
        Some(ctx.i8_type().into())
    );
    assert_eq!(
        decoder.get_type().get_param_types(),
        vec![ctx.ptr_type(AddressSpace::default()).into(); 4]
    );
    for function in module.get_functions() {
        // Typed destruction adds helper callbacks with bounded invocation-local
        // scratch. Only the source body's loop can accumulate decoder scratch.
        if !function
            .get_basic_blocks()
            .iter()
            .any(|block| block.get_name().to_bytes() == b"physical.prologue")
        {
            continue;
        }
        for block in function.get_basic_blocks() {
            if block.get_name().to_bytes() == b"physical.prologue" {
                continue;
            }
            for instruction in block.get_instructions() {
                assert_ne!(
                    instruction.get_opcode(),
                    inkwell::values::InstructionOpcode::Alloca,
                    "decoder scratch must not grow per loop iteration"
                );
            }
        }
    }
}

/// Exercise the physical runtime boundary with a collection supplied by a
/// caller. Construction's key-capability demand is tested at its producer.
fn collection_operation_module(family: hew_types::RuntimeCallFamily) -> SemModule {
    use hew_types::{BuiltinType, RuntimeArgumentEffect, TypeFactContext, TypeFactService};
    let kind = match family {
        hew_types::RuntimeCallFamily::Map(_) => BuiltinType::HashMap,
        hew_types::RuntimeCallFamily::Set(_) => BuiltinType::HashSet,
        _ => panic!("fixture requires a map or set operation"),
    };
    let mut arguments = vec![ResolvedTy::String];
    if kind == BuiltinType::HashMap {
        arguments.push(ResolvedTy::named_builtin(
            BuiltinType::Vec,
            vec![ResolvedTy::String],
        ));
    }
    let receiver = ResolvedTy::named_builtin(kind, arguments);
    let contract = family.semantic_contract().unwrap();
    let params = contract
        .arguments
        .iter()
        .map(|argument| {
            argument
                .ty
                .resolve(&hew_types::DefTable::new(), Some(&receiver))
                .unwrap()
        })
        .collect::<Vec<_>>();
    let result_ty = contract
        .instantiate(&hew_types::DefTable::new(), &params, &ResolvedTy::Unit)
        .unwrap()
        .result_ty;
    let mut module = scalar_entry_module();
    module.value_capabilities = lower_source(
        r#"fn main() {
            let keys: HashMap<string, string> = HashMap.new();
        }"#,
    )
    .value_capabilities;

    module.entry_callable = None;
    module.entry_exit_plan = None;
    if matches!(
        family,
        hew_types::RuntimeCallFamily::Map(
            hew_types::runtime_call::MapValueOp::Get
                | hew_types::runtime_call::MapValueOp::GetBorrow
                | hew_types::runtime_call::MapValueOp::Remove
        )
    ) {
        let seed = lower_source(
            r#"fn main() -> i64 {
                let nested = [["value"]];
                let optional = nested.get(0);
                return 0;
            }"#,
        );
        module.variant_shapes = seed.variant_shapes;
    }
    let mut facts = TypeFactService::new(TypeFactContext::default(), module.type_facts);
    facts.require(&ResolvedTy::Unit).unwrap();
    facts.require(&result_ty).unwrap();
    let mut copies = Vec::new();
    let mut operands = Vec::new();
    let count = u32::try_from(params.len()).unwrap();
    // A borrowed result is a loan: the fixture ends it rather than
    // handing an owner back to a caller.
    let borrowed_result = matches!(contract.result, hew_types::RuntimeResultEffect::Borrowed(_));
    let return_ty = if borrowed_result {
        ResolvedTy::Unit
    } else {
        result_ty.clone()
    };
    let signature = &mut module.callables[0].signature;
    signature.params.clear();
    signature.return_ty = return_ty.clone();
    let function = &mut module.functions[0];
    function.params.clear();
    function.return_ty = return_ty;
    for (index, (ty, contract)) in params.iter().zip(contract.arguments).enumerate() {
        let index = u32::try_from(index).unwrap();
        let own = OwnKind::of_class(facts.require(ty).unwrap().class);
        let borrowed = own == OwnKind::Owned;
        signature.params.push(hew_sir::SemAbiParam {
            ty: ty.clone(),
            passing: if borrowed {
                hew_sir::SemParamPassing::Borrow
            } else {
                hew_sir::SemParamPassing::ReadOnly
            },
            caller_visible_projection: false,
        });
        function.params.push(BlockArg {
            value: ValueId(index),
            ty: ty.clone(),
            own: if borrowed { OwnKind::Guaranteed } else { own },
        });
        let (value, decision) = match contract
            .effect
            .resolve_operand(facts.require(ty).unwrap().class)
        {
            RuntimeArgumentEffect::Value => unreachable!("value ingress was resolved"),
            RuntimeArgumentEffect::Borrow => (ValueId(index), BoundaryDecision::Borrow),
            RuntimeArgumentEffect::Copy => (ValueId(index), BoundaryDecision::Copy),
            RuntimeArgumentEffect::Move => {
                let value = ValueId(count + index);
                copies.push(SemOp {
                    id: hew_sir::OpId(index),
                    results: vec![ValueDef {
                        id: value,
                        ty: ty.clone(),
                        own,
                    }],
                    kind: SemOpKind::CopyValue {
                        source: Operand {
                            value: ValueId(index),
                        },
                    },
                    provenance: Provenance::Synthesized,
                });
                (value, BoundaryDecision::Move)
            }
        };
        operands.push(BoundaryOperand {
            operand: Operand { value },
            decision,
        });
    }
    // A borrowed result is a loan of argument zero: it carries no release
    // obligation regardless of its type's class.
    let own = if matches!(contract.result, hew_types::RuntimeResultEffect::Borrowed(_)) {
        OwnKind::Guaranteed
    } else {
        OwnKind::of_class(facts.require(&result_ty).unwrap().class)
    };
    let raw = ValueId(2 * count);
    let value = ValueId(2 * count + 1);
    let failed_inputs = operands
        .iter()
        .filter(|argument| {
            contract.preserves_inputs_on_failure() && argument.decision == BoundaryDecision::Move
        })
        .enumerate()
        .map(|(index, argument)| SemOp {
            id: hew_sir::OpId(count + 1 + u32::try_from(index).unwrap()),
            results: vec![],
            kind: SemOpKind::DestroyValue {
                value: argument.operand.clone(),
            },
            provenance: Provenance::Synthesized,
        })
        .collect();
    let unwind = if contract.failures.is_empty() {
        hew_sir::CallUnwind::NotApplicable
    } else {
        hew_sir::CallUnwind::Cleanup(Edge {
            target: BlockId(2),
            args: vec![],
        })
    };
    function.blocks = vec![
        SemBlock {
            terminator_provenance: hew_sir::Provenance::Synthesized,
            id: BlockId(0),
            args: vec![],
            ops: copies,
            terminator: SemTerminator::RtCall {
                id: hew_sir::OpId(count),
                family,
                args: operands,
                result: hew_sir::CallResult::Value(ValueDef {
                    id: raw,
                    ty: result_ty.clone(),
                    own,
                }),
                normal: Edge {
                    target: BlockId(1),
                    args: vec![Operand { value: raw }],
                },
                unwind,
            },
        },
        SemBlock {
            terminator_provenance: hew_sir::Provenance::Synthesized,
            id: BlockId(1),
            args: vec![BlockArg {
                value,
                ty: result_ty,
                own,
            }],
            ops: if borrowed_result {
                vec![SemOp {
                    id: hew_sir::OpId(2 * count + 2),
                    results: vec![],
                    kind: SemOpKind::EndBorrow {
                        borrow: Operand { value },
                    },
                    provenance: Provenance::Synthesized,
                }]
            } else {
                vec![]
            },
            terminator: if borrowed_result {
                SemTerminator::Return { value: None }
            } else {
                SemTerminator::Return {
                    value: Some(BoundaryOperand {
                        operand: Operand { value },
                        decision: BoundaryDecision::Move,
                    }),
                }
            },
        },
    ];
    if let Some(failure) = contract.failures.first() {
        function.blocks.push(SemBlock {
            terminator_provenance: hew_sir::Provenance::Synthesized,
            id: BlockId(2),
            args: vec![],
            ops: failed_inputs,
            terminator: if contract.propagates_fault() {
                SemTerminator::ResumeUnwind { handback: None }
            } else {
                SemTerminator::Trap {
                    kind: hew_sir::runtime_failure_trap_kind(*failure).unwrap(),
                }
            },
        });
    }
    module.type_facts = facts.into_rows();
    module.release_effects = module.derive_release_effects();
    module
}

#[test]
fn collection_operations_emit_verified_runtime_abi_and_owner_transfers() {
    use hew_types::runtime_call::{MapValueOp as Map, SetValueOp as Set};
    use hew_types::RuntimeCallFamily;
    let families = [
        Map::Len,
        Map::Index,
        Map::Get,
        Map::GetBorrow,
        Map::Remove,
        Map::ContainsKey,
        Map::Insert,
        Map::Clear,
        Map::Keys,
        Map::Values,
        Map::Entries,
    ]
    .into_iter()
    .map(RuntimeCallFamily::Map)
    .chain(
        [
            Set::Len,
            Set::Contains,
            Set::Insert,
            Set::Remove,
            Set::Clear,
            Set::Elements,
        ]
        .into_iter()
        .map(RuntimeCallFamily::Set),
    );
    for family in families {
        let semantic = collection_operation_module(family);
        for triple in [
            native_emission_triple(),
            "x86_64-pc-windows-msvc".to_string(),
            "aarch64-apple-darwin".to_string(),
        ] {
            let target = physical_target_for_inventory(
                &triple,
                &hew_mir::physical::physical_type_inventory(&semantic),
            )
            .unwrap();
            let physical = hew_mir::lower_physical_module(&semantic, target)
                .unwrap_or_else(|error| panic!("{family:?}: {error}"));
            let context = Context::create();
            let machine =
                crate::llvm::target_machine_for_triple_with_opt_level(&triple, OptLevel::O0)
                    .unwrap();
            let module = build_module(&context, physical.module(), "collection_boundary", &machine)
                .unwrap_or_else(|error| panic!("{family:?}: {error}"));
            module.verify().unwrap();
        }
    }
}

#[test]
fn fixed_arrays_check_target_allocation_geometry_without_stack_limits() {
    for (triple, pointer_bytes) in [
        ("x86_64-unknown-linux-gnu", 8),
        ("x86_64-pc-windows-msvc", 8),
        ("aarch64-apple-darwin", 8),
        ("wasm32-wasip1", 4),
    ] {
        let large = ResolvedTy::Array(Box::new(ResolvedTy::I64), 4_000_000);
        let target = physical_target_for_types(triple, [&large]).unwrap();
        let layout = target.layout(&large).unwrap();
        assert_eq!(layout.size, pointer_bytes, "{triple}");
        assert_eq!(layout.repr, PhysicalRepr::Pointer);
        let limit = if pointer_bytes == 8 {
            i64::MAX as u64
        } else {
            i32::MAX as u64
        };
        let length_limit = if pointer_bytes == 8 {
            i64::MAX as u64
        } else {
            u64::from(u32::MAX)
        };
        for invalid in [
            ResolvedTy::Array(Box::new(ResolvedTy::I64), limit / 8 + 1),
            ResolvedTy::Array(Box::new(ResolvedTy::Unit), length_limit + 1),
        ] {
            let error = physical_target_for_types(triple, [&invalid]).unwrap_err();
            assert!(
                error
                    .to_string()
                    .contains("target allocation or runtime length range"),
                "{triple}: {error}"
            );
        }
    }
}

#[test]
fn fixed_array_repeat_emits_constant_size_glue_and_no_array_stack_temporary() {
    let triple = native_emission_triple();
    let machine =
        crate::llvm::target_machine_for_triple_with_opt_level(&triple, OptLevel::O0).unwrap();
    let mut instruction_counts = Vec::new();
    for length in [3, 4_000_000] {
        let semantic = lower_source(&format!(
            "fn main() -> i64 {{ let values: [i64; {length}] = [7; {length}]; values[0] }}"
        ));
        let inventory = hew_mir::physical::physical_type_inventory(&semantic);
        let target = physical_target_for_inventory(&triple, &inventory).unwrap();
        let verified = hew_mir::lower_physical_module(&semantic, target).unwrap();
        let physical = verified.module();
        // Select the fixed-array element rather than counting every row:
        // the pin is about this source's own vector, not the module's
        // total glue count.
        assert_eq!(
            physical
                .vector_glue
                .iter()
                .filter(|glue| glue.element.ty == ResolvedTy::I64)
                .count(),
            1
        );
        for function in &physical.functions {
            for storage in &function.storage {
                if matches!(storage.ty, ResolvedTy::Array(_, _)) {
                    assert_eq!(
                        physical.layout(&storage.ty).unwrap().repr,
                        PhysicalRepr::Pointer
                    );
                }
            }
        }
        let ctx = Context::create();
        let llvm = build_module(&ctx, physical, "fixed_array_repeat", &machine).unwrap();
        llvm.verify().unwrap();
        instruction_counts.push(
            llvm.get_functions()
                .flat_map(|function| function.get_basic_blocks())
                .map(|block| block.get_instructions().count())
                .sum::<usize>(),
        );
    }
    assert_eq!(instruction_counts[0], instruction_counts[1]);
}

#[test]
fn canonical_maps_and_sets_use_the_target_pointer_carrier() {
    let map = ResolvedTy::named_builtin(
        hew_types::BuiltinType::HashMap,
        vec![ResolvedTy::String, ResolvedTy::I64],
    );
    let set = ResolvedTy::named_builtin(hew_types::BuiltinType::HashSet, vec![ResolvedTy::String]);
    for triple in [
        "x86_64-unknown-linux-gnu",
        "x86_64-pc-windows-msvc",
        "aarch64-apple-darwin",
    ] {
        let target = physical_target_for_types(triple, [&map, &set]).unwrap();
        let pointer = target.layout(&ResolvedTy::String).unwrap();
        assert_eq!(target.layout(&map), Some(pointer), "{triple}");
        assert_eq!(target.layout(&set), Some(pointer), "{triple}");
    }
    let lookalike = ResolvedTy::user_for_test("HashMap", vec![ResolvedTy::String, ResolvedTy::I64]);
    assert!(physical_target_for_types("x86_64-unknown-linux-gnu", [&lookalike]).is_err());
    let wrong_arity = ResolvedTy::named_builtin(hew_types::BuiltinType::HashSet, vec![]);
    assert!(physical_target_for_types("x86_64-unknown-linux-gnu", [&wrong_arity]).is_err());
}

fn lower_source(source: &str) -> SemModule {
    lower_source_with_registry(source, ModuleRegistry::new(Vec::new()))
}

fn lower_source_with_registry(source: &str, registry: ModuleRegistry) -> SemModule {
    let mut parsed = hew_parser::parse(source);
    assert!(
        parsed.errors.is_empty(),
        "parse errors: {:#?}",
        parsed.errors
    );
    hew_compile::attach_prelude_std_modules(&mut parsed.program);
    let mut checker = Checker::new(registry);
    let facts = checker.check_program(&parsed.program);
    assert!(facts.errors.is_empty(), "type errors: {:#?}", facts.errors);
    let hir = lower_program_host_target(&parsed.program, &facts, &ResolutionCtx);
    assert!(
        hir.diagnostics.is_empty(),
        "HIR errors: {:#?}",
        hir.diagnostics
    );
    let lowered = hew_sir::lower_module(&hir.module, &facts);
    assert!(
        lowered.statuses.iter().any(|status| {
            status.name == "main" && matches!(status.status, hew_sir::SirLoweringStatus::Lowered)
        }),
        "source main did not lower: {:#?}",
        lowered.statuses
    );
    assert!(
        hew_sir::verify_module(&lowered.module).is_empty(),
        "source must produce verified SIR: {:#?}",
        hew_sir::verify_module(&lowered.module)
    );
    lowered.module
}

fn scalar_entry_module() -> SemModule {
    let declaration = DefId::for_test("main");
    let callable = SemCallable {
        id: CallableId(0),
        function: ItemId(0),
        declaration,
        instance: CallableInstance::Monomorphic,
        symbol: "main".to_string(),
        source_origin: FunctionSourceOrigin::RootUnit,
        signature: SemSignature {
            failure_domain: hew_types::CallableFailureDomain::HewFault,
            params: vec![],
            return_ty: ResolvedTy::I64,
        },
        call_conv: SemCallConv::Default,
        kind: SemCallableKind::HewDirect,
    };
    let function = SemFunction {
        id: ItemId(0),
        callable: CallableId(0),
        declaration,
        name: "main".to_string(),
        span: 0..0,
        source_origin: FunctionSourceOrigin::RootUnit,
        terminal_receiver: None,
        params: vec![],
        return_ty: ResolvedTy::I64,
        entry: BlockId(0),
        blocks: vec![SemBlock {
            terminator_provenance: hew_sir::Provenance::Synthesized,
            id: BlockId(0),
            args: vec![],
            ops: vec![SemOp {
                id: hew_sir::OpId(0),
                results: vec![ValueDef {
                    id: ValueId(0),
                    ty: ResolvedTy::I64,
                    own: OwnKind::None,
                }],
                kind: SemOpKind::ConstInteger(7),
                provenance: Provenance::Synthesized,
            }],
            terminator: SemTerminator::Return {
                value: Some(BoundaryOperand {
                    operand: Operand { value: ValueId(0) },
                    decision: BoundaryDecision::Move,
                }),
            },
        }],
        places: vec![],
        bindings: vec![],
    };
    SemModule {
        nonwaiting_applications: std::collections::BTreeSet::new(),
        nonwaiting_generators: std::collections::BTreeSet::new(),
        c_abi: hew_types::c_abi::SourceCAbi::default(),
        coverage: hew_sir::CoveragePlan::default(),
        offloads: Vec::new(),
        defs: hew_types::DefTable::fixture(),
        structural_display: BTreeMap::new(),
        debug: hew_sir::SemDebugFacts::default(),
        regex_patterns: Vec::new(),
        actors: Vec::new(),
        supervisors: Vec::new(),
        resources: BTreeMap::new(),
        release_effects: BTreeMap::new(),
        closures: Vec::new(),
        callable_specializations: Vec::new(),
        vtables: Vec::new(),
        clone_impls: BTreeMap::new(),
        value_capabilities: BTreeMap::new(),
        callables: vec![callable],
        generic_templates: vec![],
        root_unit_callables: vec![CallableId(0)],
        entry_exit_plan: Some(EntryExitPlan {
            entry: declaration,
            action: EntryExitAction::Integer(EntryIntegerType::I64),
        }),
        entry_callable: Some(CallableId(0)),
        test_entries: Vec::new(),
        functions: vec![function],
        aggregate_shapes: hew_sir::ShapeTable::default(),
        variant_shapes: hew_sir::ShapeTable::default(),
        type_facts: BTreeMap::from([(
            TypeInstanceKey(ResolvedTy::I64),
            TypeFacts {
                class: ValueClass::BitCopy,
                clone: CloneKind::Bits,
                send: SendFact::Known(true),
                hash: true,
                eq: true,
                partial_ord: true,
            },
        )]),
        string_literals: BTreeMap::new(),
        bytes_literals: BTreeMap::new(),
    }
}

fn verified_scalar_for(triple: &str) -> VerifiedPhysicalModule {
    let target = physical_target_for_triple(triple).expect("target layout");
    hew_mir::lower_physical_module(&scalar_entry_module(), target).expect("physical lowering")
}

fn checked_add_entry_module() -> SemModule {
    let mut module = scalar_entry_module();
    module.functions[0].blocks = vec![
        SemBlock {
            terminator_provenance: hew_sir::Provenance::Synthesized,
            id: BlockId(0),
            args: vec![],
            ops: vec![
                SemOp {
                    id: hew_sir::OpId(0),
                    results: vec![ValueDef {
                        id: ValueId(0),
                        ty: ResolvedTy::I64,
                        own: OwnKind::None,
                    }],
                    kind: SemOpKind::ConstInteger(i128::from(i64::MAX)),
                    provenance: Provenance::Synthesized,
                },
                SemOp {
                    id: hew_sir::OpId(1),
                    results: vec![ValueDef {
                        id: ValueId(1),
                        ty: ResolvedTy::I64,
                        own: OwnKind::None,
                    }],
                    kind: SemOpKind::ConstInteger(1),
                    provenance: Provenance::Synthesized,
                },
            ],
            terminator: SemTerminator::CheckedBinary {
                id: hew_sir::OpId(2),
                op: BinaryOp::Add,
                lhs: Operand { value: ValueId(0) },
                rhs: Operand { value: ValueId(1) },
                result: ValueDef {
                    id: ValueId(2),
                    ty: ResolvedTy::I64,
                    own: OwnKind::None,
                },
                normal: Edge {
                    target: BlockId(1),
                    args: vec![Operand { value: ValueId(2) }],
                },
                failures: vec![CheckedFailure {
                    kind: TrapKind::IntegerOverflow,
                    edge: Edge {
                        target: BlockId(2),
                        args: vec![],
                    },
                }],
            },
        },
        SemBlock {
            terminator_provenance: hew_sir::Provenance::Synthesized,
            id: BlockId(1),
            args: vec![BlockArg {
                value: ValueId(3),
                ty: ResolvedTy::I64,
                own: OwnKind::None,
            }],
            ops: vec![],
            terminator: SemTerminator::Return {
                value: Some(BoundaryOperand {
                    operand: Operand { value: ValueId(3) },
                    decision: BoundaryDecision::Move,
                }),
            },
        },
        SemBlock {
            terminator_provenance: hew_sir::Provenance::Synthesized,
            id: BlockId(2),
            args: vec![],
            ops: vec![],
            terminator: SemTerminator::Trap {
                kind: TrapKind::IntegerOverflow,
            },
        },
    ];
    module
}

#[test]
fn windows_uses_the_same_status_result_fault_abi() {
    let triple = "x86_64-pc-windows-msvc";
    let verified = verified_scalar_for(triple);
    let ctx = Context::create();
    let machine = crate::llvm::target_machine_for_triple_with_opt_level(triple, OptLevel::O0)
        .expect("Windows target machine");
    let module = build_module(&ctx, verified.module(), "windows_status_abi", &machine)
        .expect("Windows physical module");
    let body = module
        .get_function(entry_body_symbol_for_triple(triple))
        .expect("selected entry body");
    assert_eq!(
        body.get_type().get_return_type(),
        Some(ctx.i32_type().into())
    );
    let params = body.get_type().get_param_types();
    assert_eq!(params.len(), 2, "result-out and fault-out");
    assert!(params.iter().all(|parameter| parameter.is_pointer_type()));
    assert!(
        module
            .get_function(hew_mir::physical::debug_names::C_ENTRY_DEBUG_NAME)
            .is_some(),
        "process adapter"
    );
}

#[test]
fn scalar_entry_builds_and_llvm_verifies() {
    let triple = native_emission_triple();
    let verified = verified_scalar_for(&triple);
    validate_physical_codegen(&verified, "scalar_entry").expect("verified LLVM module");
}

#[test]
fn tuple_layout_is_measured_by_the_active_target_data() {
    let triple = native_emission_triple();
    let tuple = ResolvedTy::Tuple(vec![ResolvedTy::I8, ResolvedTy::I64]);
    let target = physical_target_for_types(&triple, [&tuple]).expect("tuple target layout");
    let layout = target.layout(&tuple).expect("measured tuple layout");

    let ctx = Context::create();
    let machine = crate::llvm::target_machine_for_triple_with_opt_level(&triple, OptLevel::O0)
        .expect("target machine");
    let llvm_tuple = ctx.struct_type(&[ctx.i8_type().into(), ctx.i64_type().into()], false);
    assert_eq!(
        layout.size,
        machine.get_target_data().get_abi_size(&llvm_tuple)
    );
    assert_eq!(
        layout.align,
        machine.get_target_data().get_abi_alignment(&llvm_tuple)
    );
    assert!(matches!(
        layout.repr,
        PhysicalRepr::Struct(ref fields)
            if matches!(fields.as_slice(), [
                PhysicalLayout { repr: PhysicalRepr::Integer { bits: 8 }, .. },
                PhysicalLayout { repr: PhysicalRepr::Integer { bits: 64 }, .. },
            ])
    ));
}

#[test]
fn owned_record_layout_and_recursive_glue_emit_verified_llvm() {
    let semantic = lower_source(
        r#"
            type Packet { label: string; payload: bytes; }

            fn duplicate(packet: Packet) -> Packet { packet }

            fn main() {
                let packet = Packet { payload: b"P", label: "record" };
                let packet_copy = duplicate(packet);
                let first = packet_copy.label;
                let second = packet.label;
            }
            "#,
    );
    let triple = native_emission_triple();
    let inventory = hew_mir::physical::physical_type_inventory(&semantic);
    let target =
        physical_target_for_inventory(&triple, &inventory).expect("exact aggregate target layout");
    // Name the shape this source demands rather than indexing the table.
    let shape = semantic
        .aggregate_shapes
        .iter()
        .find(|shape| {
            shape.instance.as_ref().is_some_and(|instance| {
                semantic.defs.display(instance.nominal.declaration()) == "Packet"
            })
        })
        .expect("source must demand one exact record shape");
    assert!(matches!(
        target.layout(&shape.aggregate_ty),
        Some(PhysicalLayout {
            repr: PhysicalRepr::Struct(fields),
            ..
        }) if fields.len() == 2
    ));
    let verified =
        hew_mir::lower_physical_module(&semantic, target).expect("owned record physical lowering");
    assert!(verified.module().callables.iter().any(|callable| {
        callable.return_ty == shape.aggregate_ty
            && matches!(
                callable.params.as_slice(),
                [hew_mir::PhysicalParam {
                    carrier: ParamCarrier::Indirect,
                    ..
                }]
            )
    }));
    let ctx = Context::create();
    let machine = crate::llvm::target_machine_for_triple_with_opt_level(&triple, OptLevel::O0)
        .expect("target machine");
    let module = build_module(&ctx, verified.module(), "owned_record", &machine)
        .expect("owned record LLVM module");
    module.verify().expect("owned record LLVM verification");
    let ir = module.print_to_string().to_string();
    assert!(
        ir.contains("aggregate.clone.field"),
        "whole aggregate copy must execute the resolved recursive glue"
    );
    assert!(module.get_function("hew_string_clone").is_some());
    assert!(module.get_function("hew_bytes_clone_ref").is_some());
    assert!(module.get_function("hew_string_drop_managed").is_some());
    assert!(module.get_function("hew_bytes_drop_managed").is_some());
}

#[test]
fn owned_variant_layout_and_active_case_glue_emit_verified_llvm() {
    use inkwell::values::InstructionOpcode;

    let semantic = lower_source(
        r#"enum Choice {
    Text(string);
    Empty;
}

fn inspect(value: Choice) -> i64 {
    match value {
        .Text(text) => {
            let copy = text;
            1
        }
        .Empty => 0,
    }
}

fn main() -> i64 {
    let original = Choice.Text("hello");
    let copied = original;
    let first = inspect(original);
    let second = inspect(copied);
    if first == 1 && second == 1 {
        0
    } else {
        1
    }
}
"#,
    );
    let triple = native_emission_triple();
    let inventory = hew_mir::physical::physical_type_inventory(&semantic);
    let target =
        physical_target_for_inventory(&triple, &inventory).expect("exact variant target layout");
    let [shape] = semantic.variant_shapes.as_slice() else {
        panic!("source must demand one exact variant shape")
    };
    let layout = target
        .variant_layout(&shape.enum_ty)
        .expect("target must realize the demanded variant");
    assert!(!layout.is_indirect);
    assert_eq!(layout.variants.len(), 2);

    let verified =
        hew_mir::lower_physical_module(&semantic, target).expect("owned variant physical lowering");
    assert!(verified.module().functions.iter().any(|function| {
        function.blocks.iter().any(|block| {
            matches!(
                block.terminator,
                PhysicalTerminator::SwitchVariant { ref arms, .. }
                    if arms.len() == 2
                        && arms[0].fields.len() == 1
                        && arms[1].fields.is_empty()
            )
        })
    }));

    for level in [OptLevel::O0, OptLevel::O2] {
        let ctx = Context::create();
        let machine = crate::llvm::target_machine_for_triple_with_opt_level(&triple, level)
            .expect("target machine");
        let module = build_module(&ctx, verified.module(), "owned_variant", &machine)
            .expect("owned variant LLVM module");
        module.verify().expect("owned variant LLVM verification");
        let ir = module.print_to_string().to_string();
        assert!(ir.contains("variant.clone.case.0"));
        assert!(ir.contains("variant.destroy.case.0"));
        assert!(ir.contains("call void @llvm.trap"));
        assert!(module.get_function("llvm.trap").is_some());
        assert!(module.get_function("hew_string_clone").is_some());
        assert!(module.get_function("hew_string_drop_managed").is_some());
        for callable in &verified.module().callables {
            let function = module
                .get_function(&emitted_symbol(verified.module(), callable))
                .expect("physical callable definition");
            for block in function.get_basic_blocks() {
                if block.get_name().to_bytes() == b"physical.prologue" {
                    continue;
                }
                let mut instruction = block.get_first_instruction();
                while let Some(current) = instruction {
                    assert_ne!(
                        current.get_opcode(),
                        InstructionOpcode::Alloca,
                        "dynamic CFG blocks must not grow scratch storage at runtime"
                    );
                    instruction = current.get_next_instruction();
                }
            }
        }
    }
}

#[test]
fn owned_values_without_managed_backing_need_no_heap_acquisition() {
    let semantic = lower_source(
        r#"
        fn text() -> string { "" }
        fn buffer() -> bytes { b"" }
        fn main() {
            let t = text();
            let b = buffer();
            let root = Rc.new(1);
            let weak = root.downgrade();
            let alias = weak;
        }
        "#,
    );
    let triple = native_emission_triple();
    let inventory = hew_mir::physical::physical_type_inventory(&semantic);
    let target = physical_target_for_inventory(&triple, &inventory).unwrap();
    let physical = hew_mir::lower_physical_module(&semantic, target).unwrap();
    let ctx = Context::create();
    let machine =
        crate::llvm::target_machine_for_triple_with_opt_level(&triple, OptLevel::O0).unwrap();
    let module = build_module(&ctx, physical.module(), "empty_literals", &machine).unwrap();
    module.verify().unwrap();
    assert!(module.get_function("hew_weak_clone_rc").is_some());
    for symbol in [
        "hew_budget_string_literal",
        "hew_budget_materialize_begin",
        "hew_string_literal_new",
        "hew_bytes_literal_new",
    ] {
        assert!(module.get_function(symbol).is_none(), "{symbol}");
    }
}

#[test]
fn timed_semaphore_acquisition_emits_a_resumable_wait() {
    let root = std::path::Path::new(env!("CARGO_MANIFEST_DIR"))
        .ancestors()
        .nth(2)
        .unwrap();
    let input = root.join("tests/vertical-slice/accept/semaphore_owned_waits.hew");
    let frontend = hew_compile::run_file_frontend_to_typecheck(
        input.to_str().unwrap(),
        &hew_compile::FrontendOptions {
            module_search_paths: Some(vec![root.to_path_buf()]),
            ..Default::default()
        },
    )
    .unwrap();
    let checked = frontend.typecheck_result.tco.unwrap();
    let hir = lower_program_host_target(&frontend.program, &checked, &ResolutionCtx);
    assert!(hir.diagnostics.is_empty(), "{:?}", hir.diagnostics);
    let semantic = hew_sir::lower_module(&hir.module, &checked).module;
    let triple = native_emission_triple();
    let inventory = hew_mir::physical::physical_type_inventory(&semantic);
    let target = physical_target_for_inventory(&triple, &inventory).unwrap();
    let physical = hew_mir::lower_physical_module(&semantic, target).unwrap();
    let ctx = Context::create();
    let machine =
        crate::llvm::target_machine_for_triple_with_opt_level(&triple, OptLevel::O0).unwrap();
    let module = build_module(&ctx, physical.module(), "semaphore_timeout", &machine).unwrap();
    module.verify().unwrap();
    let ir = module
        .get_function("__hew_fn_std.semaphore.Semaphore::acquire_timeout$resume")
        .expect("timed semaphore acquisition has a resumable body")
        .to_string();
    assert!(ir.contains("call ptr @hew_semaphore_acquire_new("));
    assert!(ir.contains("call i32 @hew_semaphore_acquire_status("));
    assert!(module
        .get_function("hew_semaphore_acquire_timeout")
        .is_none());
}

#[test]
fn string_length_uses_the_widened_runtime_abi() {
    let repo_root = std::path::PathBuf::from(env!("CARGO_MANIFEST_DIR"))
        .ancestors()
        .nth(2)
        .expect("hew-codegen must live under the repository root")
        .to_path_buf();
    let semantic = lower_source_with_registry(
        r#"
            import std.string;
            fn main() -> i64 { "length".len() + "Aé中🙂".byte_len() }
            "#,
        ModuleRegistry::new(vec![repo_root]),
    );
    let triple = native_emission_triple();
    let inventory = hew_mir::physical::physical_type_inventory(&semantic);
    let target =
        physical_target_for_inventory(&triple, &inventory).expect("string length target layout");
    let verified =
        hew_mir::lower_physical_module(&semantic, target).expect("string length physical lowering");
    let ctx = Context::create();
    let machine = crate::llvm::target_machine_for_triple_with_opt_level(&triple, OptLevel::O0)
        .expect("target machine");
    let module = build_module(&ctx, verified.module(), "string_length", &machine)
        .expect("string length LLVM module");
    module.verify().expect("string length LLVM verification");
    let length = module
        .get_function("hew_string_length")
        .expect("exact runtime length declaration");
    assert_eq!(
        length.get_type().get_return_type(),
        Some(ctx.i64_type().into())
    );
    assert_eq!(length.get_type().count_param_types(), 1);
    let byte_length = module
        .get_function("hew_string_byte_length")
        .expect("explicit byte length must call its distinct runtime operation");
    assert_eq!(
        byte_length.get_type().get_return_type(),
        Some(ctx.i64_type().into())
    );
    assert_eq!(byte_length.get_type().count_param_types(), 1);
}

#[test]
fn string_prefix_uses_the_runtime_boolean_abi_across_native_targets() {
    let root = std::path::PathBuf::from(env!("CARGO_MANIFEST_DIR"))
        .ancestors()
        .nth(2)
        .unwrap()
        .to_path_buf();
    let semantic = lower_source_with_registry(
        r#"
            import std.string;
            fn main() -> i64 {
                if "éclair".starts_with("é") { 0 } else { 1 }
            }
            "#,
        ModuleRegistry::new(vec![root]),
    );
    let inventory = hew_mir::physical::physical_type_inventory(&semantic);
    for triple in [
        "x86_64-unknown-linux-gnu",
        "x86_64-pc-windows-msvc",
        "aarch64-apple-darwin",
    ] {
        let target = physical_target_for_inventory(triple, &inventory).unwrap();
        let verified = hew_mir::lower_physical_module(&semantic, target).unwrap();
        let ctx = Context::create();
        let machine =
            crate::llvm::target_machine_for_triple_with_opt_level(triple, OptLevel::O0).unwrap();
        let module = build_module(&ctx, verified.module(), "string_prefix", &machine).unwrap();
        module.verify().unwrap();
        let prefix = module.get_function("hew_string_starts_with").unwrap();
        assert_eq!(
            prefix.get_type().get_return_type(),
            Some(ctx.bool_type().into())
        );
        assert_eq!(
            prefix.get_type().get_param_types(),
            vec![ctx.ptr_type(AddressSpace::default()).into(); 2]
        );
    }
}

#[test]
fn physical_emit_option_instruments_generated_code_with_asan() {
    let triple = native_emission_triple();
    let verified = verified_scalar_for(&triple);
    let dir = tempfile::tempdir().expect("physical ASan output directory");
    let artefacts = emit_physical_object(
        &verified,
        &PhysicalEmitOptions {
            module_name: "physical_asan",
            out_dir: dir.path(),
            target_triple: Some(&triple),
            opt_level: OptLevel::O0,
            emit_llvm: true,
            sanitizer: Some(crate::Sanitizer::Address),
            debug_source: None,
            link_freestanding_wasm: false,
            build_info: None,
            debug_script_dir: None,
        },
    )
    .expect("emit ASan-instrumented physical module");
    let ir = std::fs::read_to_string(artefacts.ll_path.expect("diagnostic LLVM IR"))
        .expect("read physical ASan LLVM IR");
    assert!(
        ir.contains("__asan_init"),
        "physical emitter must write LLVM IR after ASan instrumentation"
    );
}

#[test]
fn checked_add_emits_a_real_overflow_branch() {
    let triple = native_emission_triple();
    let target = physical_target_for_triple(&triple).expect("target layout");
    let verified = hew_mir::lower_physical_module(&checked_add_entry_module(), target)
        .expect("physical lowering");
    let ctx = Context::create();
    let machine = crate::llvm::target_machine_for_triple_with_opt_level(&triple, OptLevel::O0)
        .expect("target machine");
    let module = build_module(&ctx, verified.module(), "checked_add", &machine)
        .expect("checked add LLVM module");
    module.verify().expect("checked add LLVM verification");
    assert!(
        module.get_function("llvm.sadd.with.overflow.i64").is_some(),
        "signed overflow must be detected before choosing the failure edge"
    );
    assert!(
        module.get_function("hew_fault_new").is_some(),
        "the declared overflow edge must reach typed fault creation"
    );
}

#[test]
fn bytes_retain_is_void_and_preserves_the_aggregate() {
    let triple = native_emission_triple();
    // Keep the caller's bytes live so the call must retain an alias.
    let semantic = lower_source(
        r#"
        fn snapshot(input: bytes) -> bytes { input }
        fn main() {
            let original = b"";
            let copy = snapshot(original);
            let _before = original.len();
            let _after = copy.len();
        }
    "#,
    );
    let inventory = hew_mir::physical::physical_type_inventory(&semantic);
    let target = physical_target_for_inventory(&triple, &inventory).expect("target layout");
    let verified = hew_mir::lower_physical_module(&semantic, target).expect("physical bytes copy");
    let ctx = Context::create();
    let machine = crate::llvm::target_machine_for_triple_with_opt_level(&triple, OptLevel::O0)
        .expect("target machine");
    let module = build_module(&ctx, verified.module(), "bytes_copy", &machine)
        .expect("bytes copy LLVM module");
    assert!(module.get_function("hew_budget_acquire_alias").is_some());
    assert!(module
        .get_function("hew_budget_materialize_begin")
        .is_none());
    assert!(module
        .get_function("hew_budget_materialize_commit")
        .is_none());
    let retain = module
        .get_function("hew_bytes_clone_ref")
        .expect("bytes retain declaration");
    assert_eq!(
        retain.get_type().get_return_type(),
        None,
        "bytes retain mutates only the refcount and returns no pointer"
    );
}

#[test]
fn conflicting_runtime_declaration_fails_closed() {
    let ctx = Context::create();
    let module = ctx.create_module("conflicting_runtime");
    module.add_function("hew_fault_drop", ctx.i32_type().fn_type(&[], false), None);
    let error = external_fault_drop(&ctx, &module).expect_err("ABI mismatch must refuse");
    assert!(error.to_string().contains("hew_fault_drop"));
}

#[test]
fn extern_byte_calls_reuse_entry_storage() {
    use inkwell::values::InstructionOpcode;

    let semantic = lower_source(
        r#"
            extern "C" {
                fn make_bytes(seed: i32) -> bytes;
                fn relay_bytes(consume value: bytes) -> bytes;
            }
            fn main() {
                for i in 0..10 {
                    let value = unsafe { relay_bytes(make_bytes(i)) };
                    println(value.len());
                }
            }
            "#,
    );
    let triple = native_emission_triple();
    let inventory = hew_mir::physical::physical_type_inventory(&semantic);
    let target = physical_target_for_inventory(&triple, &inventory).unwrap();
    let verified = hew_mir::lower_physical_module(&semantic, target).unwrap();
    let ctx = Context::create();
    let machine =
        crate::llvm::target_machine_for_triple_with_opt_level(&triple, OptLevel::O0).unwrap();
    let module = build_module(&ctx, verified.module(), "extern_bytes", &machine).unwrap();
    for function in module.get_functions() {
        for block in function.get_basic_blocks() {
            let mut instruction = block.get_first_instruction();
            while let Some(current) = instruction {
                if current.get_opcode() == InstructionOpcode::Alloca {
                    assert_eq!(
                        Some(block),
                        function.get_first_basic_block(),
                        "extern calls in loops must not grow scratch storage"
                    );
                }
                instruction = current.get_next_instruction();
            }
        }
    }
}

#[test]
fn build_info_record_survives_optimization_only_when_requested() {
    let triple = native_emission_triple();
    let verified = verified_scalar_for(&triple);
    let expected = build_info::build_info_text("9.9.9-test", &triple);
    for opt_level in [OptLevel::O0, OptLevel::O2] {
        for build_info in [Some("9.9.9-test"), None] {
            let dir = tempfile::tempdir().expect("build info output directory");
            let artefacts = emit_physical_object(
                &verified,
                &PhysicalEmitOptions {
                    module_name: "build_info",
                    out_dir: dir.path(),
                    target_triple: Some(&triple),
                    opt_level,
                    emit_llvm: false,
                    sanitizer: None,
                    debug_source: None,
                    link_freestanding_wasm: false,
                    build_info,
                    debug_script_dir: None,
                },
            )
            .expect("emit build info object");
            let object = std::fs::read(artefacts.native_obj_path.expect("native object"))
                .expect("read build info object");
            let record = format!("{expected}\0");
            let found = object
                .windows(record.len())
                .any(|window| window == record.as_bytes());
            assert_eq!(found, build_info.is_some(), "{opt_level:?} {build_info:?}");
        }
    }
}

/// The IR of `source` with its polling functions compiled as coroutines, as
/// on a target whose runtime does not switch stacks.
fn emitted_ir(source: &str, opt_level: OptLevel) -> String {
    let triple = native_emission_triple();
    let semantic = lower_source(source);
    let inventory = hew_mir::physical::physical_type_inventory(&semantic);
    let target = physical_target_for_inventory(&triple, &inventory)
        .expect("target layout")
        .with_stackless_polls();
    let verified = hew_mir::lower_physical_module(&semantic, target).expect("physical lowering");
    let dir = tempfile::tempdir().expect("IR output directory");
    let artefacts = emit_physical_object(
        &verified,
        &PhysicalEmitOptions {
            module_name: "emitted_ir",
            out_dir: dir.path(),
            target_triple: Some(&triple),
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
    // LLVM writes textual IR with CRLF line endings on Windows.
    std::fs::read_to_string(artefacts.ll_path.expect("retained LLVM IR"))
        .expect("read LLVM IR")
        .replace("\r\n", "\n")
}

#[test]
fn resumable_bodies_are_not_copied_into_their_ramps() {
    let source = "fn total(n: i64) -> i64 {\n    var sum = 0;\n    var i = 0;\n    while i < n { sum = sum + i; i = i + 1; }\n    sum\n}\nfn main() -> i64 { total(10) }\n";
    for opt_level in [OptLevel::O0, OptLevel::O2] {
        let ir = emitted_ir(source, opt_level);
        let mut polling = Vec::new();
        for definition in ir.split("\ndefine ").skip(1) {
            let body = &definition[..definition.find("\n}\n").expect("definition end")];
            if body.contains("@hew_coro_safepoint(") {
                polling.push(body.lines().next().expect("signature"));
            }
        }
        assert!(
            !polling.is_empty(),
            "{opt_level:?}: the loop lost its safepoint:\n{ir}"
        );
        for signature in polling {
            assert!(
                signature.contains("$resume."),
                "{opt_level:?}: the loop body was emitted outside the resume part: {signature}"
            );
        }
    }
}

#[test]
fn functions_that_always_fail_stay_inside_the_symbol_table_range() {
    // The optimizer infers `cold` for a body whose every path calls a cold
    // fault constructor, and codegen would then move it to `.text.unlikely`,
    // outside the consecutive ranges `__hew_symtab` records.
    let triple = native_emission_triple();
    let semantic = lower_source(
        "fn fail(n: i64) -> i64 { panic(\"always\"); }\nfn main() -> i64 { fail(1) }\n",
    );
    let target = physical_target_for_triple(&triple).expect("target layout");
    let verified = hew_mir::lower_physical_module(&semantic, target).expect("physical lowering");
    let dir = tempfile::tempdir().expect("cold layout output directory");
    let artefacts = emit_physical_object(
        &verified,
        &PhysicalEmitOptions {
            module_name: "cold_layout",
            out_dir: dir.path(),
            target_triple: Some(&triple),
            opt_level: OptLevel::O2,
            emit_llvm: true,
            sanitizer: None,
            debug_source: None,
            link_freestanding_wasm: false,
            build_info: None,
            debug_script_dir: None,
        },
    )
    .expect("emit always-failing function");
    let ir = std::fs::read_to_string(artefacts.ll_path.expect("retained LLVM IR"))
        .expect("read LLVM IR");
    assert!(
        ir.contains("declare noalias ptr @hew_fault_new_panic"),
        "the fixture must panic through the runtime:\n{ir}"
    );
    for line in ir.lines().filter(|line| line.starts_with("define ")) {
        let Some(group) = line.split_whitespace().find_map(|token| {
            token
                .strip_prefix('#')
                .filter(|id| id.bytes().all(|byte| byte.is_ascii_digit()))
        }) else {
            continue;
        };
        let attributes = ir
            .lines()
            .find(|candidate| candidate.starts_with(&format!("attributes #{group} = ")))
            .expect("attribute group");
        assert!(
            !attributes.contains(" cold "),
            "definition kept an inferred cold attribute:\n{line}\n{attributes}"
        );
    }
}

#[test]
fn scalar_push_appends_inline_and_reaches_runtime_only_to_grow_or_detach() {
    use std::cell::Cell;
    thread_local! {
        static RUNTIME_PUSHES: Cell<u32> = const { Cell::new(0) };
        static BUDGET: Cell<u32> = const { Cell::new(0) };
        static POLLS: Cell<u32> = const { Cell::new(0) };
        static CANCELLING: Cell<bool> = const { Cell::new(false) };
        static VECTOR_RELEASES: Cell<u32> = const { Cell::new(0) };
    }
    unsafe extern "C" fn counted_push(
        vector: *mut *mut hew_runtime::vec::HewVec,
        data: *const std::ffi::c_void,
        moved: u32,
        state: *const hew_runtime::coro_state::HewCoroState,
    ) -> i32 {
        RUNTIME_PUSHES.set(RUNTIME_PUSHES.get() + 1);
        // SAFETY: forwards the generated call's live operands unchanged.
        unsafe { hew_runtime::vec::hew_vec_push_managed(vector, data, moved, state) }
    }
    unsafe extern "C" fn countdown(_: *mut std::ffi::c_void, _: u32) -> *mut u32 {
        BUDGET.with(Cell::as_ptr)
    }
    unsafe extern "C" fn poll(state: *mut std::ffi::c_void, budget: u32) -> i32 {
        BUDGET.set(budget);
        POLLS.set(POLLS.get() + 1);
        if !CANCELLING.get() {
            return 0;
        }
        // SAFETY: generated polling borrows the live invocation state; its
        // execution owner retains the token throughout this call.
        unsafe {
            let token = hew_runtime::coro_state::hew_coro_state_token(state.cast());
            hew_runtime::cancel_token::hew_cancel_token_cancel(
                token,
                hew_runtime::fault::HEW_FAULT_CANCELLED,
            );
        }
        2
    }
    unsafe extern "C-unwind" fn release_vector(vector: *mut std::ffi::c_void) {
        VECTOR_RELEASES.set(VECTOR_RELEASES.get() + 1);
        // SAFETY: vector cleanup transfers one live owner to the walk.
        unsafe { hew_runtime::vec::hew_vec_free_owned_walk(vector.cast()) };
    }
    // The append loop runs as a physical chunk; the copy appends outside it.
    let semantic = lower_source(
        r"
        fn main() -> i64 {
            var values: Vec<i64> = Vec.new();
            for i in 0..10 { values.push(i); }
            var copy = clone values;
            copy.push(100);
            var sum: i64 = 0;
            for i in 0..values.len() { sum += values[i]; }
            values.len() * 1000 + copy.len() * 100 + copy[10] + sum
        }
        ",
    );
    let triple = native_emission_triple();
    let target = physical_target_for_inventory(
        &triple,
        &hew_mir::physical::physical_type_inventory(&semantic),
    )
    .unwrap();
    let verified =
        hew_mir::lower_physical_module(&semantic, target.with_stackless_polls()).unwrap();
    for opt in [OptLevel::O0, OptLevel::O2] {
        let ctx = Context::create();
        let machine = crate::llvm::target_machine_for_triple_with_opt_level(&triple, opt).unwrap();
        let llvm = build_module(&ctx, verified.module(), "inline_scalar_push", &machine).unwrap();
        crate::llvm::run_module_pipeline(&llvm, &machine, opt).unwrap();
        super::test_runtime::disable_stack_check_for_jit(&llvm);
        let engine = llvm
            .create_jit_execution_engine(inkwell::OptimizationLevel::None)
            .unwrap();
        super::test_runtime::bind_runtime(&llvm, &engine);
        for (name, address) in [
            ("hew_vec_push_managed", counted_push as *const () as usize),
            ("hew_coro_safepoint_budget", countdown as *const () as usize),
            ("hew_coro_safepoint", poll as *const () as usize),
            (
                "hew_vec_free_owned_walk",
                release_vector as *const () as usize,
            ),
        ] {
            engine.add_global_mapping(
                &llvm
                    .get_function(name)
                    .unwrap_or_else(|| panic!("missing runtime boundary {name}")),
                address,
            );
        }
        type Main = unsafe extern "C" fn(*mut i64, *mut *mut hew_runtime::fault::HewFault) -> i32;
        // SAFETY: the generated main wrapper has the physical result/fault ABI.
        let main = unsafe { engine.get_function::<Main>("__hew_main_body").unwrap() };
        // A spent budget inside the append loop returns to the coroutine to
        // poll, then resumes the same vector.
        for initial in [4000, 5] {
            BUDGET.set(initial);
            POLLS.set(0);
            RUNTIME_PUSHES.set(0);
            VECTOR_RELEASES.set(0);
            let mut result = 0;
            let mut fault = std::ptr::null_mut();
            // SAFETY: output carriers remain live through the synchronous root.
            assert_eq!(unsafe { main.call(&raw mut result, &raw mut fault) }, 0);
            assert!(fault.is_null());
            // The shared copy detaches; the original keeps its ten elements.
            assert_eq!(result, 10_000 + 1_100 + 100 + 45, "{opt:?} {initial}");
            // Growth at lengths 0, 4 and 8, then the shared buffer's detachment.
            assert_eq!(RUNTIME_PUSHES.get(), 4, "{opt:?} {initial}");
            assert_eq!(POLLS.get(), u32::from(initial == 5), "{opt:?} {initial}");
            assert_eq!(VECTOR_RELEASES.get(), 2, "{opt:?} {initial}");
        }
        // Cancellation at a poll inside the append loop releases the partly
        // built vector exactly once.
        BUDGET.set(5);
        VECTOR_RELEASES.set(0);
        CANCELLING.set(true);
        let mut result = -77;
        let mut fault = std::ptr::null_mut();
        // SAFETY: output carriers remain live through the synchronous root.
        assert_eq!(
            unsafe { main.call(&raw mut result, &raw mut fault) },
            hew_runtime::fault::HEW_FAULT_CANCELLED
        );
        assert_eq!(result, -77);
        assert_eq!(VECTOR_RELEASES.get(), 1, "{opt:?}");
        // SAFETY: the cancelled call published one owned fault.
        unsafe { hew_runtime::fault::hew_fault_drop(fault) };
        CANCELLING.set(false);
    }
}

#[test]
fn scalar_and_vector_loop_chunks_preserve_the_shared_budget_across_serial_calls() {
    use std::cell::Cell;
    thread_local! {
        static BUDGET: Cell<u32> = const { Cell::new(0) };
        static POLLS: Cell<u32> = const { Cell::new(0) };
        static SUPPRESSED: Cell<bool> = const { Cell::new(false) };
        static CANCELLING: Cell<bool> = const { Cell::new(false) };
        static FRAME_ALLOCS: Cell<u32> = const { Cell::new(0) };
        static VECTOR_RELEASES: Cell<u32> = const { Cell::new(0) };
    }
    unsafe extern "C" fn allocate(size: u64) -> *mut std::ffi::c_void {
        FRAME_ALLOCS.set(FRAME_ALLOCS.get() + 1);
        // SAFETY: the running coroutine requests its complete frame size.
        unsafe { hew_runtime::cont::hew_cont_frame_alloc(size) }
    }
    unsafe extern "C" fn countdown(_: *mut std::ffi::c_void, _: u32) -> *mut u32 {
        if SUPPRESSED.get() {
            std::ptr::null_mut()
        } else {
            BUDGET.with(Cell::as_ptr)
        }
    }
    unsafe extern "C" fn poll(state: *mut std::ffi::c_void, budget: u32) -> i32 {
        assert_eq!(
            BUDGET.get(),
            0,
            "poll only after the shared budget is consumed"
        );
        BUDGET.set(budget);
        POLLS.set(POLLS.get() + 1);
        if CANCELLING.get() {
            // SAFETY: generated polling borrows the live invocation state;
            // its execution owner retains the token throughout this call.
            unsafe {
                let token = hew_runtime::coro_state::hew_coro_state_token(state.cast());
                hew_runtime::cancel_token::hew_cancel_token_cancel(
                    token,
                    hew_runtime::fault::HEW_FAULT_CANCELLED,
                );
            }
            2
        } else {
            0
        }
    }
    unsafe extern "C-unwind" fn release_vector(vector: *mut std::ffi::c_void) {
        VECTOR_RELEASES.set(VECTOR_RELEASES.get() + 1);
        // SAFETY: scalar-vector cleanup is synchronous and transfers one live
        // owner to the consuming walk, including cancellation cleanup.
        unsafe { hew_runtime::vec::hew_vec_free_owned_walk(vector.cast()) };
    }
    let semantic = lower_source(
        r"
        fn short(limit: i64) -> i64 {
            var values: Vec<i64> = Vec.new();
            values.push(0);
            values.push(1);
            values.push(2);
            var sum: i64 = 0;
            for index in 0..limit { sum += values[index]; }
            sum
        }
        fn main() -> i64 {
            var sum: i64 = 0;
            for _ in 0..7 { sum += short(3); }
            sum
        }
        ",
    );
    let triple = native_emission_triple();
    let target = physical_target_for_inventory(
        &triple,
        &hew_mir::physical::physical_type_inventory(&semantic),
    )
    .unwrap();
    let verified =
        hew_mir::lower_physical_module(&semantic, target.with_stackless_polls()).unwrap();
    // One main entry, eight outer headers, and seven calls each taking one
    // entry plus four inner headers: 44 ticks, even when a chunk ends early.
    let ticks = 44;
    for opt in [OptLevel::O0, OptLevel::O2] {
        let ctx = Context::create();
        let machine = crate::llvm::target_machine_for_triple_with_opt_level(&triple, opt).unwrap();
        let llvm = build_module(&ctx, verified.module(), "shared_loop_budget", &machine).unwrap();
        crate::llvm::run_pipeline(&llvm, &machine, opt, false).unwrap();
        crate::physical::test_runtime::disable_stack_check_for_jit(&llvm);
        let engine = llvm
            .create_jit_execution_engine(inkwell::OptimizationLevel::None)
            .unwrap();
        super::test_runtime::bind_runtime(&llvm, &engine);
        for (name, address) in [
            ("hew_cont_frame_alloc", allocate as *const () as usize),
            ("hew_coro_safepoint_budget", countdown as *const () as usize),
            ("hew_coro_safepoint", poll as *const () as usize),
            (
                "hew_vec_free_owned_walk",
                release_vector as *const () as usize,
            ),
        ] {
            engine.add_global_mapping(
                &llvm
                    .get_function(name)
                    .unwrap_or_else(|| panic!("missing runtime boundary {name}")),
                address,
            );
        }
        type Main = unsafe extern "C" fn(*mut i64, *mut *mut hew_runtime::fault::HewFault) -> i32;
        // SAFETY: the generated main wrapper has the physical result/fault ABI.
        let main = unsafe { engine.get_function::<Main>("__hew_main_body").unwrap() };
        for initial in [0, 1, 2, 17, 4000] {
            BUDGET.set(initial);
            POLLS.set(0);
            let mut result = 0;
            let mut fault = std::ptr::null_mut();
            FRAME_ALLOCS.set(0);
            // SAFETY: output carriers remain live through the synchronous root.
            assert_eq!(unsafe { main.call(&raw mut result, &raw mut fault) }, 0);
            assert_eq!(result, 21);
            if opt == OptLevel::O2 {
                assert_eq!(
                    FRAME_ALLOCS.get(),
                    1,
                    "the seven calls reuse their parent frame"
                );
            }
            assert!(fault.is_null());
            let polls = u32::from(initial != 0 && initial <= ticks);
            assert_eq!(POLLS.get(), polls, "{opt:?}, initial={initial}");
            assert_eq!(
                BUDGET.get(),
                (initial + polls * hew_mir::SAFEPOINT_BUDGET).wrapping_sub(ticks),
                "{opt:?}, initial={initial}"
            );
        }
        SUPPRESSED.set(true);
        BUDGET.set(17);
        POLLS.set(0);
        let mut result = 0;
        let mut fault = std::ptr::null_mut();
        // SAFETY: output carriers remain live through the synchronous root.
        assert_eq!(unsafe { main.call(&raw mut result, &raw mut fault) }, 0);
        assert_eq!(result, 21);
        assert!(fault.is_null());
        assert_eq!(BUDGET.get(), 17, "suppression leaves the budget untouched");
        assert_eq!(POLLS.get(), 0);
        SUPPRESSED.set(false);

        // Main entry, outer header and callee entry consume three ticks.
        // Cancel on the next scan header after one element, with its vector
        // owner and private recurrence live across the chunk's budget exit.
        BUDGET.set(5);
        POLLS.set(0);
        VECTOR_RELEASES.set(0);
        CANCELLING.set(true);
        let mut result = -77;
        let mut fault = std::ptr::null_mut();
        // SAFETY: output carriers remain live through the synchronous root.
        assert_eq!(
            unsafe { main.call(&raw mut result, &raw mut fault) },
            hew_runtime::fault::HEW_FAULT_CANCELLED
        );
        assert_eq!(result, -77, "cancelled scans must not publish a result");
        assert!(!fault.is_null());
        assert_eq!(POLLS.get(), 1);
        assert_eq!(
            VECTOR_RELEASES.get(),
            1,
            "cancellation releases the live vector once"
        );
        // SAFETY: the cancelled call published one owned fault.
        unsafe {
            hew_runtime::fault::hew_fault_drop(fault);
        }
        CANCELLING.set(false);
    }
}

#[test]
fn loop_chunk_bodies_keep_a_local_symbol_in_the_object() {
    use object::{Object, ObjectSymbol};
    // Profilers and debuggers attribute samples by symbol; a chunk emitted
    // under an assembler-private label has machine code but no name.
    let semantic = lower_source(
        r"
        fn probe(limit: i64) -> i64 {
            var sum: i64 = 0;
            for index in 0..limit { sum += index; }
            sum
        }
        fn main() -> i64 { probe(4) }
        ",
    );
    let triple = native_emission_triple();
    let target = physical_target_for_inventory(
        &triple,
        &hew_mir::physical::physical_type_inventory(&semantic),
    )
    .unwrap();
    let verified =
        hew_mir::lower_physical_module(&semantic, target.with_stackless_polls()).unwrap();
    for opt_level in [OptLevel::O0, OptLevel::O2] {
        let dir = tempfile::tempdir().expect("loop chunk output directory");
        let artefacts = emit_physical_object(
            &verified,
            &PhysicalEmitOptions {
                module_name: "loop_chunk_symbols",
                debug_script_dir: None,
                out_dir: dir.path(),
                target_triple: Some(&triple),
                opt_level,
                emit_llvm: false,
                sanitizer: None,
                debug_source: None,
                link_freestanding_wasm: false,
                build_info: None,
            },
        )
        .expect("emit loop chunk object");
        let object = std::fs::read(artefacts.native_obj_path.expect("native object"))
            .expect("read loop chunk object");
        let object = object::File::parse(&*object).expect("parse loop chunk object");
        // A private label still reaches Mach-O and COFF symbol tables under an
        // assembler-temporary prefix (`l`, `.L`), which tools do not name.
        let named = object.symbols().any(|symbol| {
            let name = symbol.name().unwrap_or_default();
            symbol.kind() == object::SymbolKind::Text
                && name.contains(".loop.")
                && !name.starts_with(".L")
                && !name.starts_with('l')
        });
        assert!(named, "{opt_level:?}: loop chunk body has no symbol");
    }
}

#[test]
fn vector_loop_chunks_preserve_empty_scans_bounds_and_overflow_at_o0_o2() {
    let semantic = lower_source(
        r"
        fn probe(first: i64, limit: i64) -> i64 {
            var values: Vec<i64> = Vec.new();
            values.push(first);
            values.push(1);
            var sum: i64 = 0;
            for index in 0..limit { sum += values[index]; }
            sum
        }
        fn main() -> i64 { probe(2, 2) }
        ",
    );
    let triple = native_emission_triple();
    let target = physical_target_for_inventory(
        &triple,
        &hew_mir::physical::physical_type_inventory(&semantic),
    )
    .unwrap();
    let verified = hew_mir::lower_physical_module(&semantic, target).unwrap();
    for opt in [OptLevel::O0, OptLevel::O2] {
        let ctx = Context::create();
        let machine = crate::llvm::target_machine_for_triple_with_opt_level(&triple, opt).unwrap();
        let llvm = build_module(&ctx, verified.module(), "vector_loop_bounds", &machine).unwrap();
        crate::llvm::run_module_pipeline(&llvm, &machine, opt).unwrap();
        crate::physical::test_runtime::disable_stack_check_for_jit(&llvm);
        let engine = llvm
            .create_jit_execution_engine(inkwell::OptimizationLevel::None)
            .unwrap();
        super::test_runtime::bind_runtime(&llvm, &engine);
        type Probe =
            unsafe extern "C" fn(i64, i64, *mut i64, *mut *mut hew_runtime::fault::HewFault) -> i32;
        // SAFETY: the source function has two i64 arguments and the verified
        // private result/fault ABI. All output slots live through each call.
        let probe = unsafe { engine.get_function::<Probe>("__hew_fn_probe").unwrap() };
        for (first, limit, expected, status) in [
            (2, 0, 0, 0),
            (2, 2, 3, 0),
            (2, 3, 0, HEW_TRAP_INDEX_OUT_OF_BOUNDS),
            (i64::MAX, 2, 0, HEW_TRAP_INTEGER_OVERFLOW),
        ] {
            let mut result = -77;
            let mut fault = std::ptr::null_mut();
            // SAFETY: the output carriers remain live through the synchronous root.
            assert_eq!(
                unsafe { probe.call(first, limit, &raw mut result, &raw mut fault) },
                status,
                "{opt:?}, first={first}, limit={limit}"
            );
            if status == 0 {
                assert_eq!(result, expected);
                assert!(fault.is_null());
            } else {
                assert_eq!(result, -77, "failed scans must not publish a result");
                assert!(!fault.is_null());
                // SAFETY: a failed call publishes one owned runtime fault.
                unsafe {
                    hew_runtime::fault::hew_fault_drop(fault);
                }
            }
        }
    }
}

#[test]
fn float_loop_chunks_vec_len_and_inline_scalar_set_work_at_o0_o2() {
    let semantic = lower_source(
        r"
        fn sum_f64_by_len(count: i64) -> i64 {
            var values: Vec<f64> = Vec.new();
            for index in 0..count {
                values.push(1.5);
            }
            var sum: f64 = 0.0;
            var index: i64 = 0;
            while index < values.len() {
                sum += values[index];
                index += 1;
            }
            sum as i64
        }
        fn scalar_set_unique_and_cow(n: i64) -> i64 {
            var base: Vec<i64> = Vec.new();
            for index in 0..n {
                base.push(index);
            }
            // Unique buffer: exercises inline scalar set fast path.
            for index in 0..n {
                base.set(index, index * 2);
            }
            // Cloned buffer: exercises CoW slow path without mutating `base`.
            var copy = base.clone();
            copy.set(0, 999);
            base[0] + copy[0] + base[n - 1]
        }
        fn main() -> i64 {
            sum_f64_by_len(4) + scalar_set_unique_and_cow(4)
        }
        ",
    );
    let triple = native_emission_triple();
    let target = physical_target_for_inventory(
        &triple,
        &hew_mir::physical::physical_type_inventory(&semantic),
    )
    .unwrap();
    let verified = hew_mir::lower_physical_module(&semantic, target).unwrap();
    for opt in [OptLevel::O0, OptLevel::O2] {
        let ctx = Context::create();
        let machine = crate::llvm::target_machine_for_triple_with_opt_level(&triple, opt).unwrap();
        let llvm = build_module(&ctx, verified.module(), "float_and_scalar_set", &machine).unwrap();
        if opt == OptLevel::O0 {
            let ir = llvm.print_to_string().to_string();
            assert!(
                ir.contains("branch_weights"),
                "safepoint and inline scalar branches must carry branch_weights metadata"
            );
            assert!(
                ir.contains("vector.set.inline"),
                "scalar Vec::set must emit inline fast path"
            );
        }
        crate::llvm::run_module_pipeline(&llvm, &machine, opt).unwrap();
        crate::physical::test_runtime::disable_stack_check_for_jit(&llvm);
        let engine = llvm
            .create_jit_execution_engine(inkwell::OptimizationLevel::None)
            .unwrap();
        super::test_runtime::bind_runtime(&llvm, &engine);
        type Entry =
            unsafe extern "C" fn(i64, *mut i64, *mut *mut hew_runtime::fault::HewFault) -> i32;
        // SAFETY: both functions take one i64 and return i64 via the private ABI.
        let sum_f64 = unsafe {
            engine
                .get_function::<Entry>("__hew_fn_sum_f64_by_len")
                .unwrap()
        };
        let scalar_set = unsafe {
            engine
                .get_function::<Entry>("__hew_fn_scalar_set_unique_and_cow")
                .unwrap()
        };

        let mut result = -1;
        let mut fault = std::ptr::null_mut();
        // SAFETY: output pointers remain live for the duration of the call.
        assert_eq!(
            unsafe { sum_f64.call(4, &raw mut result, &raw mut fault) },
            0,
            "{opt:?}"
        );
        assert!(fault.is_null());
        assert_eq!(result, 6, "{opt:?}: 4 * 1.5 == 6");

        result = -1;
        // SAFETY: output pointers remain live for the duration of the call.
        assert_eq!(
            unsafe { scalar_set.call(4, &raw mut result, &raw mut fault) },
            0,
            "{opt:?}"
        );
        assert!(fault.is_null());
        // base[0] == 0 (untouched by copy.set), copy[0] == 999, base[3] == 6
        assert_eq!(result, 1005, "{opt:?}");
    }
}

#[test]
fn active_operation_root_uses_the_split_coroutine_owner_slot() {
    use std::cell::Cell;
    use std::ffi::c_void;

    thread_local! {
        static FRAME_BYTES: Cell<usize> = const { Cell::new(0) };
    }
    unsafe extern "C" fn allocate(size: u64) -> *mut c_void {
        FRAME_BYTES.set(usize::try_from(size).unwrap());
        // SAFETY: the coroutine requests its complete frame allocation.
        unsafe { hew_runtime::cont::hew_cont_frame_alloc(size) }
    }

    for opt in [OptLevel::O0, OptLevel::O2] {
        let ctx = Context::create();
        let llvm = ctx.create_module("operation_root");
        let triple = native_emission_triple();
        let machine = crate::llvm::target_machine_for_triple_with_opt_level(&triple, opt).unwrap();
        llvm.set_data_layout(&machine.get_target_data().get_data_layout());
        let pointer = ctx.ptr_type(AddressSpace::default());
        let function =
            llvm.add_function("probe", pointer.fn_type(&[pointer.into(); 2], false), None);
        let builder = ctx.create_builder();
        builder.position_at_end(ctx.append_basic_block(function, "entry"));
        let state = function.get_nth_param(0).unwrap().into_pointer_value();
        let owner = function.get_nth_param(1).unwrap().into_pointer_value();
        let frame = coro::begin(
            &ctx,
            &machine.get_target_data(),
            &llvm,
            &builder,
            function,
            state,
        )
        .unwrap();
        let descriptor = llvm.add_global(ctx.i8_type(), None, "descriptor");
        descriptor.set_initializer(&ctx.i8_type().const_zero());
        frame
            .bind_operation(&ctx, &builder, descriptor.as_pointer_value(), owner)
            .unwrap();
        let done = ctx.append_basic_block(function, "done");
        frame
            .suspend(&ctx, &builder, coro::TurnWait::Unchanged, done)
            .unwrap();
        builder.position_at_end(done);
        frame.clear_operation(&ctx, &builder).unwrap();
        builder.build_unconditional_branch(frame.finish).unwrap();
        llvm.verify().unwrap();
        crate::llvm::run_module_pipeline(&llvm, &machine, opt).unwrap();
        crate::physical::test_runtime::disable_stack_check_for_jit(&llvm);
        let engine = llvm
            .create_jit_execution_engine(inkwell::OptimizationLevel::None)
            .unwrap();
        super::test_runtime::bind_runtime(&llvm, &engine);
        engine.add_global_mapping(
            &llvm.get_function("hew_cont_frame_alloc").unwrap(),
            allocate as *const () as usize,
        );
        let (_ready, wake) = hew_runtime::wake::blocking::Readiness::new();
        // SAFETY: the state, dummy operation and generated module outlive the
        // suspended frame. Inspect the registered slot before dereferencing it.
        unsafe {
            let state = hew_runtime::coro_state::hew_coro_state_new(
                wake.descriptor(),
                std::ptr::null_mut(),
            );
            let mut operation = 17_u64;
            let expected = (&raw mut operation).cast::<c_void>();
            let probe = engine
                .get_function::<unsafe extern "C" fn(
                    *mut hew_runtime::coro_state::HewCoroState,
                    *mut c_void,
                ) -> *mut c_void>("probe")
                .unwrap();
            let handle = probe.call(state, expected);
            let view = (*state.cast::<hew_cabi::coro::HewCoroInvocation>())
                .managed_frame
                .as_ref()
                .unwrap();
            assert!(view.child.is_null());
            assert_eq!(view.count, 0);
            let root = view.operation.as_ref().unwrap();
            let address = root.slot as usize;
            assert!(
                (handle as usize..handle as usize + FRAME_BYTES.get()).contains(&address),
                "{opt:?}: active operation slot must belong to the retained coroutine frame"
            );
            assert_eq!(root.slot.cast::<*mut c_void>().read(), expected);
            hew_runtime::cont::hew_cont_resume(handle);
            assert!((*state.cast::<hew_cabi::coro::HewCoroInvocation>())
                .managed_frame
                .is_null());
            hew_runtime::cont::hew_cont_destroy(handle);
            hew_runtime::coro_state::hew_coro_state_free(state);
        }
    }
}

/// A borrowed callable's carrier retains its defining code for the whole call,
/// so calling it takes no code-root lease; a consuming call hands the carrier
/// to the callee and leases the code for the call's duration.
#[test]
fn only_consuming_callable_calls_lease_their_code() {
    use inkwell::values::AnyValue;

    let semantic = lower_source(
        r#"
        fn apply_all(f: fn(i64) -> i64, count: i64) -> i64 {
            var total = 0;
            for r in 0..count {
                total += f(r);
            }
            total
        }
        fn apply_once(consume f: fn[once](i64) -> i64) -> i64 {
            f(1)
        }
        fn main() -> i64 {
            let offset = 3;
            let shift = |value: i64| -> i64 { value + offset };
            apply_all(shift, 4) + apply_once(|value: i64| -> i64 { value * offset })
        }
        "#,
    );
    let triple = native_emission_triple();
    let inventory = hew_mir::physical::physical_type_inventory(&semantic);
    let target = physical_target_for_inventory(&triple, &inventory).unwrap();
    let physical = hew_mir::lower_physical_module(&semantic, target).unwrap();
    let ctx = Context::create();
    let machine =
        crate::llvm::target_machine_for_triple_with_opt_level(&triple, OptLevel::O0).unwrap();
    let llvm = build_module(&ctx, physical.module(), "callable_code", &machine).unwrap();
    llvm.verify().unwrap();
    let leases = |name: &str| {
        let symbol = physical
            .module()
            .callables
            .iter()
            .map(|callable| emitted_symbol(physical.module(), callable))
            .find(|symbol| symbol.ends_with(name))
            .expect("emitted callable");
        llvm.get_functions()
            .filter(|function| function.get_name().to_string_lossy().starts_with(&symbol))
            .map(|function| {
                function
                    .print_to_string()
                    .to_string()
                    .matches("call ptr @hew_code_root_acquire(")
                    .count()
            })
            .sum::<usize>()
    };
    assert_eq!(leases("_apply_all"), 0);
    assert_eq!(leases("_apply_once"), 1);
}

/// A fallible leaf builds its `Ok` result as a direct variant with no budget
/// materialization; its error literal stays a checked acquisition made in one
/// runtime step. The SIR contract covers the `?` frames above it.
#[test]
fn fallible_chain_builds_results_without_budget_materialization() {
    use inkwell::values::AnyValue;

    let semantic = lower_source(
        r#"
        fn leaf(value: i64) -> i64 fails string {
            if value < 0 {
                return error "negative input";
            }
            value % 251
        }
        fn middle(value: i64) -> i64 fails string {
            let inner = leaf(value)?;
            inner + 1
        }
        fn outer(value: i64) -> i64 fails string {
            let inner = middle(value)?;
            inner + 1
        }
        fn main() -> i64 {
            match outer(3) {
                .Ok(value) => value,
                .Err(_) => -1,
            }
        }
        "#,
    );
    let triple = native_emission_triple();
    let inventory = hew_mir::physical::physical_type_inventory(&semantic);
    let target = physical_target_for_inventory(&triple, &inventory).unwrap();
    let physical = hew_mir::lower_physical_module(&semantic, target).unwrap();
    let ctx = Context::create();
    let machine =
        crate::llvm::target_machine_for_triple_with_opt_level(&triple, OptLevel::O0).unwrap();
    let llvm = build_module(&ctx, physical.module(), "fallible_chain", &machine).unwrap();
    llvm.verify().unwrap();
    assert!(llvm.get_function("hew_budget_bind_frame").is_none());
    assert!(llvm.get_function("hew_coro_state_init_child").is_none());
    let body = |name: &str| {
        let callable = physical
            .module()
            .callables
            .iter()
            .find(|callable| emitted_symbol(physical.module(), callable).ends_with(name))
            .expect("emitted callable");
        llvm.get_function(&emitted_symbol(physical.module(), callable))
            .expect("callable definition")
            .print_to_string()
            .to_string()
    };
    let leaf = body("_leaf");
    assert!(!leaf.contains("@hew_budget_materialize_begin("), "{leaf}");
    assert!(!leaf.contains("@hew_budget_materialize_commit("), "{leaf}");
    // The failure message is an immortal literal: no reservation or call.
    assert!(!leaf.contains("@hew_budget_string_literal("), "{leaf}");
    assert!(leaf.contains("@physical.string"), "{leaf}");
}

/// The operands a constant shutdown call passes to the runtime request, once
/// the optimizer has folded the program to them. It may inline `main`, so
/// every copy of the call must pass the same ones.
fn shutdown_request_operands(call: &str) -> (i64, i64, u64) {
    use inkwell::values::CallSiteValue;

    let semantic = lower_source(&format!("fn main() {{ {call}; }}"));
    let triple = native_emission_triple();
    let inventory = hew_mir::physical::physical_type_inventory(&semantic);
    let target = physical_target_for_inventory(&triple, &inventory).unwrap();
    let verified = hew_mir::lower_physical_module(&semantic, target).unwrap();
    let ctx = Context::create();
    let machine =
        crate::llvm::target_machine_for_triple_with_opt_level(&triple, OptLevel::O2).unwrap();
    let module = build_module(&ctx, verified.module(), "shutdown", &machine).unwrap();
    crate::llvm::run_module_pipeline(&module, &machine, OptLevel::O2).unwrap();
    let request = module
        .get_function("hew_shutdown_request")
        .expect("the request declares its runtime entry");
    assert_eq!(request.get_type().get_return_type(), None);
    assert_eq!(
        request.get_type().get_param_types(),
        vec![
            ctx.i64_type().into(),
            ctx.i64_type().into(),
            ctx.bool_type().into()
        ]
    );
    let mut operands: Vec<_> = module
        .get_functions()
        .flat_map(|function| function.get_basic_blocks())
        .flat_map(|block| block.get_instructions())
        .filter(|instruction| {
            CallSiteValue::try_from(*instruction)
                .is_ok_and(|site| site.get_called_fn_value() == Some(request))
        })
        .map(|site| {
            let operand = |index| {
                site.get_operand(index)
                    .and_then(|operand| operand.value())
                    .expect("a request operand")
                    .into_int_value()
            };
            (
                operand(0)
                    .get_sign_extended_constant()
                    .expect("a constant deadline"),
                operand(1)
                    .get_sign_extended_constant()
                    .expect("a constant code"),
                operand(2)
                    .get_zero_extended_constant()
                    .expect("a constant flag"),
            )
        })
        .collect();
    operands.dedup();
    let [operands] = operands[..] else {
        panic!("{call} makes one request, found {operands:?}");
    };
    operands
}

#[test]
fn a_shutdown_request_encodes_its_written_and_omitted_labels() {
    // A negative `within_ns` is the runtime's "no deadline", which only an
    // omitted label may produce: a deadline written in the past is now.
    for (call, operands) in [
        ("shutdown()", (-1, 0, 0)),
        ("shutdown(code: 4294967296)", (-1, 4_294_967_296, 1)),
        ("shutdown(code: 0)", (-1, 0, 1)),
        ("shutdown(code: -2)", (-1, -2, 1)),
        ("shutdown(within: 2s)", (2_000_000_000, 0, 0)),
        ("shutdown(code: 4, within: 0s)", (0, 4, 1)),
        ("shutdown(within: 0s - 5s)", (0, 0, 0)),
        ("shutdown(within: 0s - 1ns, code: 5)", (0, 5, 1)),
    ] {
        assert_eq!(shutdown_request_operands(call), operands, "{call}");
    }
}

#[test]
fn mir_target_realization_matches_llvm_target_data_across_triples() {
    let semantic = lower_source(
        r#"
            type Packet { flag: bool; count: i64; label: string; raw: bytes; }
            enum Choice { Empty; Flag(bool); Pair(i8, i64); Text(string); }
            fn main() -> i64 {
                let p = Packet { flag: true, count: 7, label: "ok", raw: b"xy" };
                let c = Choice.Pair(1, p.count);
                match c {
                    .Pair(_, n) => n,
                    _ => 0,
                }
            }
        "#,
    );
    let inventory = hew_mir::physical::physical_type_inventory(&semantic);
    let closure_ty = ResolvedTy::Closure {
        capabilities: hew_types::CallableCapabilities::default(),
        params: vec![],
        ret: Box::new(ResolvedTy::Unit),
        captures: vec![
            ResolvedTy::Bool,
            ResolvedTy::I8,
            ResolvedTy::I16,
            ResolvedTy::I32,
            ResolvedTy::I64,
            ResolvedTy::U8,
            ResolvedTy::U16,
            ResolvedTy::U32,
            ResolvedTy::Isize,
            ResolvedTy::String,
        ],
    };
    let tuple_ty = ResolvedTy::Tuple(vec![ResolvedTy::I8, ResolvedTy::U16, ResolvedTy::I64]);

    for triple in [
        "x86_64-unknown-linux-gnu",
        "x86_64-pc-windows-msvc",
        "aarch64-apple-darwin",
        "wasm32-wasip1",
        "wasm32-unknown-unknown",
    ] {
        let scalars = target_scalars_for_triple(triple).expect("target scalars");
        let inv_target = hew_mir::physical::realize_target_for_inventory(&scalars, &inventory)
            .expect("inventory target");
        let extra_target =
            hew_mir::physical::realize_target_for_types(&scalars, [&closure_ty, &tuple_ty])
                .expect("extra types target");
        let ctx = Context::create();
        let data = TargetData::create(&scalars.data_layout);

        for ty in hew_mir::physical::primitive_types()
            .iter()
            .chain(inventory.types())
        {
            let layout = inv_target.layout(ty).expect("realized layout");
            let llvm_ty = llvm_type(&ctx, &layout.repr).expect("llvm type");
            assert_eq!(
                (layout.size, layout.align),
                measure_layout(&data, llvm_ty),
                "{triple}: {}",
                ty.user_facing()
            );
        }
        for variant in inventory.variants() {
            let vlayout = inv_target.variant_layout(&variant.ty).expect("variant");
            let obj_llvm = llvm_type(&ctx, &vlayout.object.repr).expect("variant obj");
            assert_eq!(
                (vlayout.object.size, vlayout.object.align),
                measure_layout(&data, obj_llvm),
                "{triple}: variant {}",
                variant.ty.user_facing()
            );
            for case in &vlayout.variants {
                let case_llvm = llvm_type(&ctx, &case.repr).expect("variant case");
                assert_eq!(
                    (case.size, case.align),
                    measure_layout(&data, case_llvm),
                    "{triple}: variant case"
                );
            }
        }
        for ty in [&closure_ty, &tuple_ty] {
            let layout = extra_target.layout(ty).expect("extra layout");
            let llvm_ty = llvm_type(&ctx, &layout.repr).expect("llvm type");
            assert_eq!(
                (layout.size, layout.align),
                measure_layout(&data, llvm_ty),
                "{triple}: {}",
                ty.user_facing()
            );
        }
        let env = extra_target
            .environment_layout(&closure_ty)
            .expect("closure env");
        let env_llvm = llvm_type(&ctx, &env.repr).expect("env llvm type");
        assert_eq!((env.size, env.align), measure_layout(&data, env_llvm));
    }
}

#[test]
fn node_transport_inference_tracks_listeners_seeds_and_explicit_dials() {
    use hew_cabi::node::{ALL, QUIC, TCP, UNIX};
    for (program, want) in [
        (r#"fn main() { println("quic://not-an-endpoint"); }"#, 0),
        (
            r#"fn main() {
            let _ = Node.start(NodeConfig.at("unix:///run/service.sock"));
        }"#,
            UNIX,
        ),
        (
            r#"fn base(endpoint: string) -> NodeConfig { NodeConfig.at(endpoint) }
        fn main() {
            var config = base("tcp://127.0.0.1:0");
            config.cluster = "quic://unrelated";
            config.seeds = ["tcp://127.0.0.1:1234"];
            if timestamp.now().unix_secs_floor() > 0 {
                config.seeds.push("unix:///run/one.sock");
            }
            let _ = Node.start(config);
        }"#,
            TCP | UNIX,
        ),
        (
            r#"fn main() {
            var config = NodeConfig.at("unix:///run/overwritten.sock");
            config.listen = ["tcp://127.0.0.1:0", "quic://127.0.0.1:0"];
            let _ = Node.start(config);
        }"#,
            TCP | QUIC,
        ),
        (
            r#"fn main() {
            let _ = Node.start(NodeConfig.at("unix:///run/app.sock"));
            let _ = Node.connect("quic://example.org:9876");
        }"#,
            UNIX | QUIC,
        ),
        (
            r#"fn main() {
            let _ = Node.start(NodeConfig.at("tcp://127.0.0.1:0"));
            let _ = Node.connect("hew://group/service");
        }"#,
            ALL,
        ),
        (
            r#"fn main() {
            let port = timestamp.now().unix_secs_floor();
            let address = "tcp://example.org:" + to_string(port);
            let _ = Node.start(NodeConfig.at(address));
            let _ = Node.connect(f"unix:///run/{port}.sock");
        }"#,
            TCP | UNIX,
        ),
        (
            r#"fn main() {
            let scheme = to_string(timestamp.now().unix_secs_floor());
            let _ = Node.start(NodeConfig.at(f"{scheme}://example.org:9876"));
        }"#,
            ALL,
        ),
    ] {
        for level in [OptLevel::O0, OptLevel::O2] {
            let ir = emitted_ir(program, level);
            for (carrier, name) in [(UNIX, "unix"), (TCP, "tcp"), (QUIC, "quic")] {
                assert_eq!(
                    ir.contains(&format!("call void @hew_node_enable_{name}(")),
                    want & carrier != 0,
                    "{program} {level:?} {name}"
                );
            }
        }
    }
}

#[test]
fn only_waiting_submissions_register_a_parking_edge() {
    use inkwell::values::BasicValue;

    let triple = native_emission_triple();
    let machine =
        crate::llvm::target_machine_for_triple_with_opt_level(&triple, OptLevel::O0).unwrap();
    for (policy, waits) in [
        (", on_full: .Reject", true),
        ("", true),
        (", on_full: .Reject", false),
        ("", false),
    ] {
        let send = format!("let _ = mailbox(audit{policy}).record(1);");
        let body = if waits {
            format!("fn main() {{ let audit = spawn Audit; {send} }}")
        } else {
            format!(
                "actor Worker {{
                let audit: Audit;
                #[intercept] fn guard(call: Call<Self>) -> Outcome<Self> {{ {send} call.proceed() }}
                receive fn run() {{}}
            }}
            fn main() {{ let _ = spawn Worker {{ audit: spawn Audit }}; }}"
            )
        };
        let semantic = lower_source(&format!(
            "actor Audit {{ mailbox {{ capacity: 1; overflow: drop_new; }} #[wire] receive fn record(n: i64) {{}} }} {body}"
        ));
        let inventory = hew_mir::physical::physical_type_inventory(&semantic);
        let target = physical_target_for_inventory(&triple, &inventory).unwrap();
        let physical = hew_mir::lower_physical_module(&semantic, target).unwrap();
        let ctx = Context::create();
        let llvm = build_module(&ctx, physical.module(), "admission", &machine).unwrap();
        llvm.verify().unwrap();
        let used = |name| {
            llvm.get_function(name).is_some_and(|f| {
                f.as_global_value()
                    .as_pointer_value()
                    .get_first_use()
                    .is_some()
            })
        };
        assert!(used("hew_actor_submit_direct"), "{policy}");
        assert_eq!(used("hew_actor_submit_take"), waits, "{policy}");
        assert_eq!(used("hew_actor_wait_edge_new_for_call"), waits, "{policy}");
        assert_eq!(used("hew_actor_call_poll"), waits, "{policy}");
    }
}

#[test]
fn compile_time_split_selects_direct_or_waiting_one_way_send() {
    use inkwell::values::BasicValue;

    let triple = native_emission_triple();
    let machine =
        crate::llvm::target_machine_for_triple_with_opt_level(&triple, OptLevel::O0).unwrap();
    let cases = [
        // Unbounded local non-wire provider-free -> direct-only (no wait path)
        (
            "actor Sink { mailbox unbounded; receive fn put(n: i64) {} }
             fn main() { let s = spawn Sink; let _ = mailbox(s).put(1); }",
            true,
            "unbounded local scalar",
        ),
        // Drop-new local non-wire with String -> direct-only
        (
            "actor Sink { mailbox { capacity: 1; overflow: drop_new; } receive fn put(s: string) {} }
             fn main() { let a = spawn Sink; let _ = mailbox(a).put(\"hi\"); }",
            true,
            "drop_new local string",
        ),
        // Bounded blocking mailbox with on_full: .Reject -> direct-only
        (
            "actor Sink { mailbox { capacity: 1; overflow: block; } receive fn put(n: i64) {} }
             fn main() { let a = spawn Sink; let _ = mailbox(a, on_full: .Reject).put(1); }",
            true,
            "blocking mailbox with reject policy",
        ),
        // Default bounded blocking mailbox with declared policy -> keeps cold waiting fallback
        (
            "actor Sink { receive fn put(n: i64) {} }
             fn main() { let a = spawn Sink; let _ = mailbox(a).put(1); }",
            false,
            "default blocking mailbox with declared policy",
        ),
        // Unbounded local mailbox with provider-bearing payload (callable) -> keeps cold waiting fallback
        (
            "fn inc(x: i64) -> i64 { x + 1 }
             actor Sink { mailbox unbounded; receive fn put(f: fn[send](i64) -> i64) {} }
             fn main() {
                 let a = spawn Sink;
                 let _ = mailbox(a).put(inc);
             }",
            false,
            "provider-bearing payload keeps waiting path",
        ),
    ];
    for (source, direct_only, label) in cases {
        let semantic = lower_source(source);
        let inventory = hew_mir::physical::physical_type_inventory(&semantic);
        let target = physical_target_for_inventory(&triple, &inventory).unwrap();
        let physical = hew_mir::lower_physical_module(&semantic, target).unwrap();
        let ctx = Context::create();
        let llvm = build_module(&ctx, physical.module(), "direct_split", &machine).unwrap();
        llvm.verify().unwrap();
        let used = |name| {
            llvm.get_function(name).is_some_and(|f| {
                f.as_global_value()
                    .as_pointer_value()
                    .get_first_use()
                    .is_some()
            })
        };
        assert!(used("hew_actor_submit_direct"), "{label}");
        assert_eq!(used("hew_actor_submit_take"), !direct_only, "{label}");
        assert_eq!(
            used("hew_actor_wait_edge_new_for_call"),
            !direct_only,
            "{label}"
        );
    }
}

#[test]
fn actor_construction_drains_rc_survivors_before_loading_fault_and_status() {
    use inkwell::values::AnyValue;

    let program = r#"
actor Failing {
    let x: i64;
    init() {
        if x < 0 {
            panic("ctor failed");
        }
    }
}

fn main() {
    let _a = spawn Failing { x: -1 };
}
"#;
    let triple = native_emission_triple();
    let semantic = lower_source(program);
    let inventory = hew_mir::physical::physical_type_inventory(&semantic);
    let target = physical_target_for_inventory(&triple, &inventory)
        .expect("target layout")
        .with_stackless_polls();
    let physical = hew_mir::lower_physical_module(&semantic, target).expect("physical lowering");
    let ctx = Context::create();
    let machine =
        crate::llvm::target_machine_for_triple_with_opt_level(&triple, OptLevel::O0).unwrap();
    let llvm = build_module(&ctx, physical.module(), "ctor_rc_order", &machine).unwrap();
    llvm.verify().unwrap();

    let ctor_callable = physical
        .module()
        .callables
        .iter()
        .find(|callable| {
            matches!(
                callable.instance,
                hew_mir::physical::CallableInstance::ActorConstruction { .. }
            )
        })
        .expect("ActorConstruction callable emitted");
    let symbol = emitted_symbol(physical.module(), ctor_callable);
    let ir = llvm
        .get_functions()
        .filter(|function| {
            let name = function.get_name().to_string_lossy();
            name == symbol || name.starts_with(&format!("{symbol}$"))
        })
        .map(|function| function.print_to_string().to_string())
        .find(|body| body.contains("call ptr @hew_coro_state_rc_sweep("))
        .expect("ActorConstruction coroutine body with hew_coro_state_rc_sweep");

    // Every `propagate.fault` / `propagate.status` load must occur inside a
    // `construction.rc.done` block AFTER the `hew_coro_state_rc_sweep` loop,
    // never before the sweep.
    let sweep_marker = "call ptr @hew_coro_state_rc_sweep(";
    let propagate_fault = "%propagate.fault = load ptr,";
    let propagate_status = "%propagate.status = load i32,";

    let mut checked = 0usize;
    for block in ir.split("\n\n") {
        if !block.contains(propagate_fault) {
            continue;
        }
        assert!(
            block.contains("construction.rc.done"),
            "propagate.fault must be emitted after construction.rc.done:\n{block}"
        );
        assert!(
            block.contains(propagate_status),
            "propagate.status must accompany propagate.fault:\n{block}"
        );
        checked += 1;
    }
    assert!(
        checked > 0,
        "expected propagate.fault in ActorConstruction IR:\n{ir}"
    );
    let first_sweep = ir
        .find(sweep_marker)
        .expect("hew_coro_state_rc_sweep present in ActorConstruction");
    let first_propagate = ir
        .find(propagate_fault)
        .expect("propagate.fault present in ActorConstruction");
    assert!(
        first_sweep < first_propagate,
        "hew_coro_state_rc_sweep must precede propagate.fault:\n{ir}"
    );
}

#[test]
fn static_non_ascii_string_uses_generated_string_header_and_shared_stride() {
    let program = format!(
        r#"fn main() {{
    let s = "{}";
    println(s.len());
}}"#,
        "é".repeat(hew_cabi::string::INDEX_STRIDE + 5)
    );
    let ir = emitted_ir(&program, OptLevel::O0);
    assert!(
        ir.lines().any(|line| line.starts_with("@physical.string.")
            && line.contains(" = private unnamed_addr constant")),
        "expected immortal static string global in IR"
    );
}

fn prof_weights_map(ir: &str) -> BTreeMap<String, (u32, u32)> {
    let mut map = BTreeMap::new();
    for line in ir.lines() {
        let Some((lhs, rhs)) = line.split_once(" = !{!\"branch_weights\", i32 ") else {
            continue;
        };
        let rest = rhs.trim_end_matches('}');
        let Some((t, f)) = rest.split_once(", i32 ") else {
            continue;
        };
        if let (Ok(tw), Ok(fw)) = (t.trim().parse::<u32>(), f.trim().parse::<u32>()) {
            map.insert(lhs.trim().to_owned(), (tw, fw));
        }
    }
    map
}

fn assert_branch_weight(
    ir: &str,
    weights: &BTreeMap<String, (u32, u32)>,
    true_label_prefix: &str,
    false_label_prefix: &str,
    expected: (u32, u32),
) {
    let mut matched = 0usize;
    for line in ir.lines() {
        let Some(after_br) = line.trim().strip_prefix("br i1 ") else {
            continue;
        };
        let Some((_, labels_and_meta)) = after_br.split_once(", label %") else {
            continue;
        };
        let Some((true_label, rest)) = labels_and_meta.split_once(", label %") else {
            continue;
        };
        let (false_label, meta) = match rest.split_once(", !prof ") {
            Some((f, m)) => (f.trim(), Some(m)),
            None => (rest.split(',').next().unwrap().trim(), None),
        };
        if !(true_label.starts_with(true_label_prefix)
            && false_label.starts_with(false_label_prefix))
        {
            continue;
        }
        matched += 1;
        let prof = meta.unwrap_or_else(|| panic!("branch lacks !prof metadata: {line}"));
        let id = prof.split(',').next().unwrap().trim();
        let actual = weights
            .get(id)
            .copied()
            .unwrap_or_else(|| panic!("missing branch_weights node {id} for: {line}"));
        assert_eq!(
            actual, expected,
            "wrong branch_weights polarity on `{line}` (true={true_label}, false={false_label})"
        );
    }
    assert!(
        matched > 0,
        "expected conditional branch `label %{true_label_prefix}*, label %{false_label_prefix}*` in IR"
    );
}

#[test]
fn checked_arithmetic_calls_and_vector_guards_emit_prof_branch_weights() {
    let program = r#"
fn helper(a: i64, b: i64) -> i64 {
    let sum = a + b;
    let diff = sum - 1;
    let prod = diff * 3;
    let shifted = (prod << 1) >> 1;
    let quot = shifted / b;
    let rem = shifted % b;
    quot + rem
}

fn exercise(a: i64, b: i64) -> i64 {
    var xs: Vec<i64> = Vec.new();
    xs.push(a);
    xs.push(b);
    xs.set(0, helper(a, b));
    xs.swap(0, 1);
    xs[0] + xs[1]
}

fn main() -> i64 {
    exercise(10, 3)
}
"#;
    let semantic = lower_source(program);
    let triple = native_emission_triple();
    let target = physical_target_for_inventory(
        &triple,
        &hew_mir::physical::physical_type_inventory(&semantic),
    )
    .unwrap();
    let verified = hew_mir::lower_physical_module(&semantic, target).unwrap();
    for opt in [OptLevel::O0, OptLevel::O2] {
        let ctx = Context::create();
        let machine = crate::llvm::target_machine_for_triple_with_opt_level(&triple, opt).unwrap();
        let llvm = build_module(&ctx, verified.module(), "branch_weights_exec", &machine).unwrap();
        if opt == OptLevel::O0 {
            let ir = llvm.print_to_string().to_string();
            let weights = prof_weights_map(&ir);
            // Exact successor order + weight polarity verification:
            // 1. Checked +, -, * overflow: true = fail (1), false = normal (2000).
            assert_branch_weight(
                &ir,
                &weights,
                "checked.overflow.fail",
                "checked.overflow.normal",
                (1, 2000),
            );
            // 2. Checked << / >> shift guard: true = fail (1), false = safe (2000).
            assert_branch_weight(
                &ir,
                &weights,
                "checked.shift.fail",
                "checked.shift.safe",
                (1, 2000),
            );
            // 3. Checked / and % guards: true = fail (1), false = nonzero/safe (2000).
            assert_branch_weight(
                &ir,
                &weights,
                "checked.div.zero.fail",
                "checked.div.nonzero",
                (1, 2000),
            );
            assert_branch_weight(
                &ir,
                &weights,
                "checked.div.min.fail",
                "checked.div.safe",
                (1, 2000),
            );
            // 4. Normal call outcome: true = call.success (2000), false = call.failure (1).
            assert_branch_weight(&ir, &weights, "call.success", "call.failure", (2000, 1));
            // 5. Vector index guard (set / swap) & indexing: true = safe/present (2000), false = failed/absent (1).
            assert_branch_weight(
                &ir,
                &weights,
                "vector.index.safe",
                "vector.index.failed",
                (2000, 1),
            );
            assert_branch_weight(
                &ir,
                &weights,
                "vector.element.present",
                "vector.element.absent",
                (2000, 1),
            );
        }
        crate::llvm::run_module_pipeline(&llvm, &machine, opt).unwrap();
        crate::physical::test_runtime::disable_stack_check_for_jit(&llvm);
        let engine = llvm
            .create_jit_execution_engine(inkwell::OptimizationLevel::None)
            .unwrap();
        super::test_runtime::bind_runtime(&llvm, &engine);
        type Entry =
            unsafe extern "C" fn(i64, i64, *mut i64, *mut *mut hew_runtime::fault::HewFault) -> i32;
        // SAFETY: `exercise` takes `(i64, i64)` and writes `i64` via the private ABI.
        let func = unsafe { engine.get_function::<Entry>("__hew_fn_exercise").unwrap() };
        let mut out = 0i64;
        let mut fault = std::ptr::null_mut();
        // SAFETY: valid aligned out-slots.
        let status = unsafe { func.call(10, 3, &raw mut out, &raw mut fault) };
        assert_eq!(status, 0, "unexpected fault at {opt:?}");
        assert!(fault.is_null());
        // helper(10, 3): sum=13, diff=12, prod=36, shifted=36, quot=12, rem=0 -> 12.
        // xs=[10,3] -> set(0,12) -> swap(0,1) -> xs=[3,12] -> 3 + 12 = 15.
        assert_eq!(out, 15, "wrong execution result at {opt:?}");
    }
}

#[test]
fn never_returning_call_marks_abort_success_branch_unlikely() {
    let program = r#"
fn main() -> i64 {
    let diverge = || panic("always fails");
    diverge()
}
"#;
    let semantic = lower_source(program);
    let triple = native_emission_triple();
    let target = physical_target_for_inventory(
        &triple,
        &hew_mir::physical::physical_type_inventory(&semantic),
    )
    .unwrap();
    let verified = hew_mir::lower_physical_module(&semantic, target).unwrap();
    let ctx = Context::create();
    let machine =
        crate::llvm::target_machine_for_triple_with_opt_level(&triple, OptLevel::O0).unwrap();
    let llvm = build_module(&ctx, verified.module(), "never_call_weights", &machine).unwrap();
    let ir = llvm.print_to_string().to_string();
    let weights = prof_weights_map(&ir);
    // `call.success` calls `abort()` on a `Never` callee and must be weighted
    // unlikely (1), while `call.failure` is the expected fault edge (2000).
    assert_branch_weight(&ir, &weights, "call.success", "call.failure", (1, 2000));
}

#[test]
fn whole_program_internal_param_attributes_execute_across_normal_indirect_zst_and_fault_paths() {
    use inkwell::attributes::{Attribute, AttributeLoc};

    let program_ok = r#"
type Empty {}

type Pair {
    a: i64;
    b: i64;
}

type Boxed {
    label: string;
    count: i64;
}

impl Boxed {
    fn bump(var self, delta: i64) -> i64 {
        self.count = self.count + delta;
        if delta < 0 {
            panic("negative delta");
        }
        self.count
    }
}

fn accept_empty(e: Empty, x: i64) -> i64 {
    let _ = e;
    x + 1
}

fn sum_pair(p: Pair) -> i64 {
    p.a + p.b
}

fn invoke_indirect(f: fn(Pair) -> i64, p: Pair) -> i64 {
    f(p)
}

fn main() -> i64 {
    let e = Empty {};
    let p = Pair { a: 3, b: 4 };
    var b = Boxed { label: "ok", count: 10 };
    let bumped = b.bump(5);
    let via_fn = invoke_indirect(sum_pair, p);
    accept_empty(e, bumped) + via_fn + b.label.len()
}
"#;
    let program_fault = r#"
type Boxed {
    label: string;
    count: i64;
}

impl Boxed {
    fn bump(var self, delta: i64) -> i64 {
        self.count = self.count + delta;
        if delta < 0 {
            panic("negative delta");
        }
        self.count
    }
}

fn run_fault() -> i64 {
    var b = Boxed { label: "handback", count: 10 };
    defer {
        let _ = b.count + b.label.len();
    }
    b.bump(-1)
}

fn main() -> i64 {
    run_fault()
}
"#;
    let triple = native_emission_triple();
    let nonnull = Attribute::get_named_enum_kind_id("nonnull");
    let deref = Attribute::get_named_enum_kind_id("dereferenceable");
    let readonly = Attribute::get_named_enum_kind_id("readonly");
    let captures = Attribute::get_named_enum_kind_id("captures");

    // 1. Normal execution: indirect ReadOnly, var self, indirect dispatch, ZST.
    let semantic_ok = lower_source(program_ok);
    let target_ok = physical_target_for_inventory(
        &triple,
        &hew_mir::physical::physical_type_inventory(&semantic_ok),
    )
    .unwrap();
    let verified_ok = hew_mir::lower_physical_module(&semantic_ok, target_ok).unwrap();
    for opt in [OptLevel::O0, OptLevel::O2] {
        let ctx = Context::create();
        let machine = crate::llvm::target_machine_for_triple_with_opt_level(&triple, opt).unwrap();
        let llvm = build_module_with_host(
            &ctx,
            verified_ok.module(),
            "whole_program_ok",
            &machine,
            None,
            None,
            None,
        )
        .unwrap();
        if opt == OptLevel::O0 {
            // Zero-sized indirect parameter omits nonnull/dereferenceable while
            // keeping readonly and captures(none).
            let zst = llvm
                .get_function("__hew_fn_accept_empty")
                .expect("internal accept_empty");
            assert_eq!(zst.get_linkage(), Linkage::Internal);
            assert!(zst
                .get_enum_attribute(AttributeLoc::Param(0), nonnull)
                .is_none());
            assert!(zst
                .get_enum_attribute(AttributeLoc::Param(0), deref)
                .is_none());
            assert!(zst
                .get_enum_attribute(AttributeLoc::Param(0), readonly)
                .is_some());
            assert_eq!(
                zst.get_enum_attribute(AttributeLoc::Param(0), captures)
                    .map(Attribute::get_enum_value),
                Some(0)
            );
        }
        crate::llvm::run_module_pipeline(&llvm, &machine, opt).unwrap();
        llvm.verify().unwrap();
        crate::physical::test_runtime::disable_stack_check_for_jit(&llvm);
        let engine = llvm
            .create_jit_execution_engine(inkwell::OptimizationLevel::None)
            .unwrap();
        super::test_runtime::bind_runtime(&llvm, &engine);
        type MainBody =
            unsafe extern "C" fn(*mut i64, *mut *mut hew_runtime::fault::HewFault) -> i32;
        // SAFETY: `__hew_main_body` stays external in whole-program images while
        // all internal callees keep their internal parameter/out attributes.
        let main_fn = unsafe { engine.get_function::<MainBody>("__hew_main_body").unwrap() };
        let mut out = 0i64;
        let mut fault = std::ptr::null_mut();
        let status = unsafe { main_fn.call(&raw mut out, &raw mut fault) };
        assert_eq!(status, 0, "unexpected fault at {opt:?}");
        assert!(fault.is_null());
        // bumped=15, accept_empty(e,15)=16, via_fn=7, "ok".len()=2 -> 25.
        assert_eq!(out, 25, "wrong whole-program result at {opt:?}");
    }

    // 2. Fault handback & failure propagation under whole-program internal attrs.
    let semantic_fault = lower_source(program_fault);
    let target_fault = physical_target_for_inventory(
        &triple,
        &hew_mir::physical::physical_type_inventory(&semantic_fault),
    )
    .unwrap();
    let verified_fault = hew_mir::lower_physical_module(&semantic_fault, target_fault).unwrap();
    for opt in [OptLevel::O0, OptLevel::O2] {
        let ctx = Context::create();
        let machine = crate::llvm::target_machine_for_triple_with_opt_level(&triple, opt).unwrap();
        let llvm = build_module_with_host(
            &ctx,
            verified_fault.module(),
            "whole_program_fault",
            &machine,
            None,
            None,
            None,
        )
        .unwrap();
        crate::llvm::run_module_pipeline(&llvm, &machine, opt).unwrap();
        llvm.verify().unwrap();
        crate::physical::test_runtime::disable_stack_check_for_jit(&llvm);
        let engine = llvm
            .create_jit_execution_engine(inkwell::OptimizationLevel::None)
            .unwrap();
        super::test_runtime::bind_runtime(&llvm, &engine);
        type MainBody =
            unsafe extern "C" fn(*mut i64, *mut *mut hew_runtime::fault::HewFault) -> i32;
        let main_fn = unsafe { engine.get_function::<MainBody>("__hew_main_body").unwrap() };
        let mut out = -1i64;
        let mut fault = std::ptr::null_mut();
        let status = unsafe { main_fn.call(&raw mut out, &raw mut fault) };
        assert_ne!(status, 0, "expected panic fault at {opt:?}");
        assert!(!fault.is_null(), "expected owned fault at {opt:?}");
        assert_eq!(
            out, -1,
            "faulted main must leave result slot untouched at {opt:?}"
        );
        // SAFETY: `fault` is one owned runtime fault transferred via `fault_out`.
        unsafe { hew_runtime::fault::hew_fault_drop(fault) };
    }
}

#[test]
fn internal_non_resumable_bodies_carry_sound_param_and_out_attributes() {
    use inkwell::attributes::{Attribute, AttributeLoc};

    let program = r#"
type Pair {
    a: i64;
    b: i64;
}

type Named {
    label: string;
    count: i64;
}

fn sum_pair(p: Pair) -> i64 {
    p.a + p.b
}

fn named_score(n: Named) -> i64 {
    n.label.len() + n.count
}

actor Counter {
    var total: i64;

    fn add_sync(delta: i64) -> i64 {
        total = total + delta;
        total
    }

    receive fn inc(delta: i64) -> i64 {
        add_sync(delta)
    }
}

fn main() -> i64 {
    let p = Pair { a: 3, b: 4 };
    let n = Named { label: "hi", count: 5 };
    let c = spawn Counter { total: 10 };
    let _ = c.inc(1);
    sum_pair(p) + named_score(n)
}
"#;
    let triple = native_emission_triple();
    let semantic = lower_source(program);
    let inventory = hew_mir::physical::physical_type_inventory(&semantic);
    let target = physical_target_for_inventory(&triple, &inventory).expect("target layout");
    let verified = hew_mir::lower_physical_module(&semantic, target).expect("physical lowering");
    let ctx = Context::create();
    let machine =
        crate::llvm::target_machine_for_triple_with_opt_level(&triple, OptLevel::O2).unwrap();
    let llvm = build_module_with_host(
        &ctx,
        verified.module(),
        "internal_attrs",
        &machine,
        None,
        None,
        None,
    )
    .unwrap();
    llvm.verify().unwrap();

    let noalias = Attribute::get_named_enum_kind_id("noalias");
    let nonnull = Attribute::get_named_enum_kind_id("nonnull");
    let noundef = Attribute::get_named_enum_kind_id("noundef");
    let writeonly = Attribute::get_named_enum_kind_id("writeonly");
    let readonly = Attribute::get_named_enum_kind_id("readonly");
    let captures = Attribute::get_named_enum_kind_id("captures");
    let align = Attribute::get_named_enum_kind_id("align");
    let deref = Attribute::get_named_enum_kind_id("dereferenceable");

    for name in ["__hew_fn_sum_pair", "__hew_fn_named_score"] {
        let func = llvm
            .get_function(name)
            .unwrap_or_else(|| panic!("missing internal function {name}"));
        assert_eq!(func.get_linkage(), Linkage::Internal);
        // Param 0: indirect non-BorrowMut struct -> nonnull, noundef, align, deref, readonly, captures(none), NO noalias.
        for kind in [nonnull, noundef, align, deref, readonly] {
            assert!(
                func.get_enum_attribute(AttributeLoc::Param(0), kind)
                    .is_some(),
                "{name} param 0 missing expected attribute"
            );
        }
        assert_eq!(
            func.get_enum_attribute(AttributeLoc::Param(0), captures)
                .map(Attribute::get_enum_value),
            Some(0),
            "{name} param 0 must carry captures(none)"
        );
        assert!(
            func.get_enum_attribute(AttributeLoc::Param(0), noalias)
                .is_none(),
            "{name} param 0 must not carry noalias"
        );
        // Params 1 (result_out) and 2 (fault_out): noalias, nonnull, noundef, writeonly, captures(none), align, deref.
        for out_index in [1u32, 2u32] {
            for kind in [noalias, nonnull, noundef, writeonly, align, deref] {
                assert!(
                    func.get_enum_attribute(AttributeLoc::Param(out_index), kind)
                        .is_some(),
                    "{name} out param {out_index} missing expected attribute"
                );
            }
            assert_eq!(
                func.get_enum_attribute(AttributeLoc::Param(out_index), captures)
                    .map(Attribute::get_enum_value),
                Some(0),
                "{name} out param {out_index} must carry captures(none)"
            );
        }
    }

    // Actor method `add_sync`: param 0 is BorrowMut actor state (non-zero size).
    let add_sync = llvm
        .get_functions()
        .find(|f| f.get_name().to_string_lossy().contains("add_sync"))
        .expect("missing actor method add_sync");
    assert_eq!(add_sync.get_linkage(), Linkage::Internal);
    for kind in [nonnull, noundef, align, deref] {
        assert!(
            add_sync
                .get_enum_attribute(AttributeLoc::Param(0), kind)
                .is_some(),
            "BorrowMut param 0 must carry pointer-validity attributes"
        );
    }
    assert!(
        add_sync
            .get_enum_attribute(AttributeLoc::Param(0), readonly)
            .is_none(),
        "BorrowMut param 0 must not carry readonly"
    );
    assert!(
        add_sync
            .get_enum_attribute(AttributeLoc::Param(0), noalias)
            .is_none(),
        "BorrowMut param 0 must not carry noalias"
    );
    assert!(
        add_sync
            .get_enum_attribute(AttributeLoc::Param(0), captures)
            .is_none(),
        "BorrowMut param 0 must not carry captures(none)"
    );

    // Run full O2 optimization pipeline to verify LLVM accepts and optimizes all attributes cleanly.
    crate::llvm::run_module_pipeline(&llvm, &machine, OptLevel::O2).unwrap();
    llvm.verify().unwrap();
}

#[test]
fn wasm32_internal_params_omit_captures_to_keep_coro_temporaries_off_stack() {
    use inkwell::attributes::{Attribute, AttributeLoc};
    use inkwell::values::{AnyValue, InstructionOpcode};

    let program = r#"
actor Leaf {
    receive fn add(n: i64) -> i64 {
        n + 1
    }
}

fn descend(leaf: Leaf, depth: i64) -> i64 {
    if depth == 0 {
        let reply = policy(leaf, on_full: .Reject).add(41);
        assert(reply.is_ok());
        return reply.expect("leaf answers");
    }
    descend(leaf, depth - 1)
}

fn main() -> i64 {
    let leaf = spawn Leaf;
    descend(leaf, 10)
}
"#;
    let triple = "wasm32-wasip1";
    let semantic = lower_source(program);
    let inventory = hew_mir::physical::physical_type_inventory(&semantic);
    let target = physical_target_for_inventory(triple, &inventory).expect("wasm target layout");
    let verified = hew_mir::lower_physical_module(&semantic, target).expect("physical lowering");

    let readonly = Attribute::get_named_enum_kind_id("readonly");
    let writeonly = Attribute::get_named_enum_kind_id("writeonly");
    let captures = Attribute::get_named_enum_kind_id("captures");

    for opt in [OptLevel::O0, OptLevel::O2] {
        let ctx = Context::create();
        let machine = crate::llvm::target_machine_for_triple_with_opt_level(triple, opt).unwrap();
        let llvm = build_module_with_host(
            &ctx,
            verified.module(),
            "wasm_coro_stack",
            &machine,
            None,
            None,
            None,
        )
        .unwrap();
        llvm.verify().unwrap();

        // Borrow the same aggregate through a synchronous callee. Consuming
        // it in expect can suspend while the sealed request is released.
        let is_ok = llvm
            .get_functions()
            .find(|f| f.get_name().to_string_lossy().contains("Result::is_ok"))
            .expect("internal Result::is_ok");
        assert_eq!(is_ok.get_linkage(), Linkage::Internal);
        assert!(
            is_ok
                .get_enum_attribute(AttributeLoc::Param(0), readonly)
                .is_some(),
            "wasm32 indirect input param should keep readonly"
        );
        assert!(
            is_ok
                .get_enum_attribute(AttributeLoc::Param(1), writeonly)
                .is_some(),
            "wasm32 result_out should keep writeonly"
        );
        for index in 0..is_ok.count_params() {
            assert!(
                is_ok
                    .get_enum_attribute(AttributeLoc::Param(index), captures)
                    .is_none(),
                "wasm32 pre-split internal callee param {index} must omit captures(none)"
            );
        }

        crate::llvm::run_module_pipeline(&llvm, &machine, opt).unwrap();
        llvm.verify().unwrap();

        let resume_fn = llvm
            .get_function("__hew_fn_descend$resume.resume")
            .expect("split wasm32 coroutine resume function");
        let target_data = machine.get_target_data();
        let allocas: Vec<(u64, String)> = resume_fn
            .get_basic_blocks()
            .into_iter()
            .flat_map(inkwell::basic_block::BasicBlock::get_instructions)
            .filter(|inst| inst.get_opcode() == InstructionOpcode::Alloca)
            .map(|inst| {
                let ty = inst.get_allocated_type().expect("alloca allocated type");
                (
                    target_data.get_store_size(&ty),
                    inst.print_to_string().to_string(),
                )
            })
            .collect();
        let total_alloca_bytes: u64 = allocas.iter().map(|(bytes, _)| *bytes).sum();
        assert!(
            total_alloca_bytes <= 80 && allocas.iter().all(|(bytes, _)| *bytes < 64),
            "wasm32 {opt:?} descend$resume.resume must keep ask Result aggregate in the heap coroutine frame, not on the linear stack ({total_alloca_bytes} B): {allocas:?}"
        );
    }
}
