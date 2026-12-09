//! Builder unit tests.

use super::{
    is_initial_value_type, require_initial_scalar_read, require_initial_value_transfer,
    PendingBlock,
};
use crate::ownership::{OwnKind, TypeFactTable};
use crate::{BlockId, OpId, Provenance, SemOp, SemOpKind, SemParamPassing, SemTerminator};
use hew_hir::IntentKind;
use hew_types::{ResolvedTy, TypeFactContext, TypeFactService};

#[test]
fn signature_rollback_preserves_nested_shape_admission_on_retry() {
    let parsed = hew_parser::parse(
        r"type Payload { text: string; }
          enum Envelope { Item(Payload); Empty; }
          fn selected(value: Vec<Envelope>) {}
          fn main() {}",
    );
    assert!(parsed.errors.is_empty(), "{:?}", parsed.errors);
    let mut checker =
        hew_types::Checker::new(hew_types::module_registry::ModuleRegistry::new(Vec::new()));
    let facts = checker.check_program(&parsed.program);
    assert!(facts.errors.is_empty(), "{:?}", facts.errors);
    let hir = hew_hir::lower_program_host_target(&parsed.program, &facts, &hew_hir::ResolutionCtx);
    assert!(hir.diagnostics.is_empty(), "{:?}", hir.diagnostics);
    let function = hir
        .module
        .items
        .iter()
        .find_map(|item| match item {
            hew_hir::HirItem::Function(function) if function.name == "selected" => Some(function),
            _ => None,
        })
        .unwrap();
    let nested = function.params[0].ty.clone();
    let signature = crate::SemSignature {
        failure_domain: function.failure_domain,
        params: vec![crate::SemAbiParam {
            ty: nested.clone(),
            passing: SemParamPassing::Borrow,
            caller_visible_projection: false,
        }],
        return_ty: ResolvedTy::param(hew_types::ParamHead::for_test("UnboundReturn")),
    };
    let mut service = super::InstanceService::new(&hir.module, &facts);
    assert!(service.require_signature_shapes(&signature).is_err());
    assert!(service.aggregate_shapes.is_empty());
    assert!(service.variant_shapes.is_empty());

    service.require_type_facts(&nested).unwrap();
    assert_eq!(service.aggregate_shapes.len(), 1);
    assert_eq!(service.variant_shapes.len(), 1);
    let payload = &service.aggregate_shapes[0];
    assert_eq!(payload.fields[0].ty, ResolvedTy::String);
    assert!(service.variant_shapes[0]
        .variants
        .iter()
        .flat_map(|variant| &variant.fields)
        .any(|field| field.ty == payload.aggregate_ty));
}

#[test]
fn runtime_variant_roles_follow_exact_enum_identity_and_declaration_order() {
    use crate::{RuntimeVariantRole as Role, SemVariant, SemVariantKind};

    let variants = ["None", "Some"]
        .into_iter()
        .map(|name| SemVariant {
            name: name.to_string(),
            kind: SemVariantKind::Unit,
            fields: Vec::new(),
        })
        .collect::<Vec<_>>();
    let builtin = ResolvedTy::named_for_test("Option", vec![ResolvedTy::I64]);
    let tags = super::runtime_variant_tags(&builtin, &variants).expect("builtin roles");
    assert_eq!(tags, vec![(Role::OptionSome, 1), (Role::OptionNone, 0)]);

    let user = ResolvedTy::user_for_test("user.Option", vec![ResolvedTy::I64]);
    assert!(super::runtime_variant_tags(&user, &variants)
        .expect("user enum has no runtime roles")
        .is_empty());

    let missing = super::runtime_variant_tags(&builtin, &variants[..1]);
    assert!(missing.is_err_and(|reason| reason.message().contains("required `Some` variant")));
}

#[test]
fn only_a_read_intent_reaches_an_initial_scalar_operand() {
    assert_eq!(Ok(()), require_initial_scalar_read(IntentKind::Read));

    for intent in [
        IntentKind::Modify,
        IntentKind::Consume,
        IntentKind::Discharge,
        IntentKind::Capture,
        IntentKind::Yield,
        IntentKind::Unknown,
    ] {
        let reason = require_initial_scalar_read(intent)
            .expect_err("a non-read HIR intent must not become a scalar SIR operand");
        assert!(
                reason.message().contains("ownership operation")
                    || reason.message().contains("requires")
                    || reason.message().contains("not a legal"),
                "the failure must explain why {intent:?} is outside the current SIR ownership domain: {reason}"
            );
    }
}

#[test]
fn scalar_and_tuple_binding_transfers_admit_only_bitcopy_values() {
    assert!(require_initial_value_transfer(IntentKind::Consume, &ResolvedTy::I64, "test").is_ok());
    assert!(require_initial_value_transfer(IntentKind::Read, &ResolvedTy::Bool, "test").is_ok());
    let tuple = ResolvedTy::Tuple(vec![
        ResolvedTy::I64,
        ResolvedTy::Tuple(vec![ResolvedTy::Bool]),
    ]);
    assert!(is_initial_value_type(&tuple));
    assert!(require_initial_value_transfer(IntentKind::Consume, &tuple, "test").is_ok());
    for intent in [IntentKind::Read, IntentKind::Consume] {
        let error = require_initial_value_transfer(intent, &ResolvedTy::String, "test").expect_err(
            "an ownership-bearing transfer must stay outside the SIR value-only subset",
        );
        assert!(
            error.message().contains("ownership-bearing")
                && error
                    .message()
                    .contains("only aliases BitCopy scalar/tuple"),
            "the transfer diagnostic must explain that this would erase ownership: {error}",
        );
    }
}

/// The ownership kind of every value this lowering mints comes from a
/// published row. A missing row is never reclassified locally.
#[test]
fn missing_rows_are_never_reclassified_by_lowering() {
    let none = TypeFactTable::new();
    for ty in [
        ResolvedTy::I64,
        ResolvedTy::Tuple(vec![ResolvedTy::I64, ResolvedTy::Bool]),
        ResolvedTy::String,
        conn_ty(),
    ] {
        let refused =
            OwnKind::of_ty(&ty, &none).expect_err("every missing concrete row must be refused");
        assert!(
            refused.contains("concrete type facts are missing"),
            "{refused}"
        );
    }

    let mut service = TypeFactService::new(TypeFactContext::default(), none);
    service.require(&ResolvedTy::I64).unwrap();
    service.require(&ResolvedTy::Bool).unwrap();
    let tuple = ResolvedTy::Tuple(vec![ResolvedTy::I64, ResolvedTy::Bool]);
    service.require(&tuple).unwrap();
    service.require(&ResolvedTy::String).unwrap();
    assert_eq!(Ok(OwnKind::None), OwnKind::of_ty(&tuple, service.rows()));
    assert_eq!(
        Ok(OwnKind::Owned),
        OwnKind::of_ty(&ResolvedTy::String, service.rows())
    );
}

/// The checker's row is the authority the lowering reads: a user
/// declaration the class rule cannot reach on its own is decided by its
/// published row, so the same type is refused without one and owning with
/// it.
#[test]
fn a_published_row_decides_a_kind_the_empty_context_refuses() {
    let mut facts = TypeFactTable::new();
    facts.insert(
        hew_types::TypeInstanceKey(conn_ty()),
        hew_types::TypeFacts {
            class: hew_types::ValueClass::AffineResource,
            clone: hew_types::CloneKind::None,
            send: hew_types::SendFact::Known(true),
            hash: false,
            eq: false,
            partial_ord: false,
        },
    );
    assert!(OwnKind::of_ty(&conn_ty(), &TypeFactTable::new()).is_err());
    assert_eq!(Ok(OwnKind::Owned), OwnKind::of_ty(&conn_ty(), &facts));
}

/// §1.2 rule 3: a parameter whose header slot is `Borrow` is `Guaranteed`
/// for the whole body whatever its type's class says, and the same type in
/// a `ReadOnly` slot keeps the class table's kind. Without the slot read,
/// a borrowed parameter presents as an `Owned` value the callee owes a
/// consuming use it must never make.
#[test]
fn a_borrow_slot_parameter_is_guaranteed_whatever_its_class_says() {
    let none = TypeFactTable::new();
    assert_eq!(
        Ok(OwnKind::Guaranteed),
        OwnKind::of_param(&ResolvedTy::String, SemParamPassing::Borrow, &none)
    );
    assert!(OwnKind::of_param(&ResolvedTy::String, SemParamPassing::ReadOnly, &none).is_err());
    let mut service = TypeFactService::new(TypeFactContext::default(), none.clone());
    service.require(&ResolvedTy::String).unwrap();
    assert_eq!(
        Ok(OwnKind::Owned),
        OwnKind::of_param(
            &ResolvedTy::String,
            SemParamPassing::ReadOnly,
            service.rows()
        )
    );
    // The slot decides before the class rule is consulted, so a type the
    // rule cannot decide is still `Guaranteed` in a borrow slot.
    assert_eq!(
        Ok(OwnKind::Guaranteed),
        OwnKind::of_param(&conn_ty(), SemParamPassing::Borrow, &none)
    );
    assert!(OwnKind::of_param(&conn_ty(), SemParamPassing::ReadOnly, &none).is_err());
}

#[test]
fn consuming_parameters_require_concrete_owners() {
    let mut service = TypeFactService::new(TypeFactContext::default(), TypeFactTable::new());
    service.require(&ResolvedTy::String).unwrap();
    service.require(&ResolvedTy::I64).unwrap();
    assert_eq!(
        OwnKind::of_param(
            &ResolvedTy::String,
            SemParamPassing::Consume,
            service.rows()
        ),
        Ok(OwnKind::Owned)
    );
    assert!(OwnKind::of_param(&ResolvedTy::I64, SemParamPassing::Consume, service.rows()).is_err());
    assert!(OwnKind::of_param(&conn_ty(), SemParamPassing::Consume, service.rows()).is_err());
    assert_eq!(
        OwnKind::of_param(
            &ResolvedTy::String,
            SemParamPassing::BorrowMut,
            service.rows()
        ),
        Ok(OwnKind::Guaranteed)
    );
}

fn conn_ty() -> ResolvedTy {
    ResolvedTy::named_for_test("Conn", vec![])
}

#[test]
fn pending_blocks_do_not_conflate_open_with_semantic_unreachable() {
    let open = PendingBlock::new(BlockId(0), Vec::new());
    assert!(open.is_open());
    assert!(open
        .into_sem_block()
        .expect_err("an unfilled builder block must fail finalization")
        .message()
        .contains("without a semantic terminator"));

    let mut completed = PendingBlock::new(BlockId(1), Vec::new());
    completed.terminator = Some(SemTerminator::Unreachable);
    assert!(!completed.is_open());
    let error = completed
        .append_op(SemOp {
            id: OpId(0),
            results: Vec::new(),
            kind: SemOpKind::ConstInteger(0),
            provenance: Provenance::Synthesized,
        })
        .expect_err("semantic unreachable must close the builder block");
    assert!(error.message().contains("after completed block bb1"));
    assert!(matches!(
        completed
            .into_sem_block()
            .expect("semantic unreachable is a completed block")
            .terminator,
        SemTerminator::Unreachable
    ));
}

#[test]
fn pending_blocks_reject_operations_after_a_semantic_terminator() {
    let mut completed = PendingBlock::new(BlockId(0), Vec::new());
    completed.terminator = Some(SemTerminator::Return { value: None });
    let error = completed
        .append_op(SemOp {
            id: OpId(0),
            results: Vec::new(),
            kind: SemOpKind::ConstInteger(0),
            provenance: Provenance::Synthesized,
        })
        .expect_err("completed blocks must reject late operations");
    assert!(error.message().contains("after completed block bb0"));
    assert!(completed.ops.is_empty());
}

fn lower_source_for_send_test(source: &str) -> crate::LoweredModule {
    let parsed = hew_parser::parse(source);
    assert!(parsed.errors.is_empty(), "{:?}", parsed.errors);
    let mut checker =
        hew_types::Checker::new(hew_types::module_registry::ModuleRegistry::new(Vec::new()));
    let facts = checker.check_program(&parsed.program);
    assert!(facts.errors.is_empty(), "{:?}", facts.errors);
    let hir = hew_hir::lower_program_host_target(&parsed.program, &facts, &hew_hir::ResolutionCtx);
    assert!(hir.diagnostics.is_empty(), "{:?}", hir.diagnostics);
    let root = hir
        .module
        .entry_exit_plan
        .as_ref()
        .map(|plan| plan.entry)
        .into_iter()
        .collect::<Vec<_>>();
    crate::lower_analyzed_module_with_roots(hew_hir::analyze_hir(&hir.module), &facts, &root)
        .expect("SIR lowering must succeed")
}

#[test]
fn generator_send_follows_bounded_operands_and_factory_captures() {
    let accepted = lower_source_for_send_test(include_str!(
        "../../tests/core-acceptance/cases/generator-send-operand-provenance.hew"
    ));
    assert!(
        accepted.generator_send_refusals.is_empty(),
        "{:?}",
        accepted.generator_send_refusals
    );
    assert!(
        accepted.unreached_refusals.is_empty(),
        "{:?}",
        accepted.unreached_refusals
    );

    for source in [
        include_str!("../../tests/core-acceptance/cases/generator-send-erased-closure-reject.hew"),
        include_str!("../../tests/core-acceptance/cases/generator-send-closure-tuple-reject.hew"),
        include_str!("../../tests/core-acceptance/cases/generator-send-bounded-operand-reject.hew"),
        include_str!(
            "../../tests/core-acceptance/cases/generator-send-bounded-tuple-field-reject.hew"
        ),
        include_str!(
            "../../tests/core-acceptance/cases/generator-send-aliased-tuple-field-reject.hew"
        ),
        include_str!(
            "../../tests/core-acceptance/cases/generator-send-projected-return-reject.hew"
        ),
        include_str!(
            "../../tests/core-acceptance/cases/generator-send-captured-factory-input-reject.hew"
        ),
    ] {
        let refused = lower_source_for_send_test(source);
        assert_eq!(
            refused.generator_send_refusals.len(),
            1,
            "{source}\n{:?}",
            refused.generator_send_refusals
        );
        assert_eq!(
            refused.generator_send_refusals[0].kind,
            crate::SirOwnershipError::InvalidGeneratorSend
        );
    }
}

#[test]
fn generator_send_checks_callable_returns_and_move_closure_fields() {
    let accepted = lower_source_for_send_test(include_str!(
        "../../tests/core-acceptance/cases/generator-send-callable-return.hew"
    ));
    assert!(
        accepted.generator_send_refusals.is_empty(),
        "{:?}",
        accepted.generator_send_refusals
    );
    assert!(
        accepted.unreached_refusals.is_empty(),
        "{:?}",
        accepted.unreached_refusals
    );

    let source =
        include_str!("../../tests/core-acceptance/cases/generator-send-callable-return-reject.hew");
    let refused = lower_source_for_send_test(source);
    let mut calls = refused
        .generator_send_refusals
        .iter()
        .map(|refusal| {
            assert_eq!(refusal.kind, crate::SirOwnershipError::InvalidGeneratorSend);
            let span = refusal
                .span
                .clone()
                .expect("Send refusal points to the call");
            let call = source[span].trim_end_matches(';');
            let expected = match call {
                "bounded_fn(f)" | "bounded_fn(factory)" | "bounded_option(wrapped)" => {
                    "no checked concrete frame"
                }
                _ => "captured `Rc<i64>`",
            };
            assert!(refusal.message.contains(expected), "{call}: {refusal:?}");
            call
        })
        .collect::<Vec<_>>();
    calls.sort_unstable();
    assert_eq!(
        calls,
        [
            "bounded((make_bad, 0))",
            "bounded_fn(bad_alternative)",
            "bounded_fn(bad_argument)",
            "bounded_fn(f)",
            "bounded_fn(factory)",
            "bounded_fn(second)",
            "bounded_fn<Generator<i64, ()>>(make_bad)",
            "bounded_option(wrapped)",
            "require_send(g)",
        ]
    );
}

#[test]
fn generator_send_rejects_non_send_fields_in_joined_tuple_returns() {
    let source =
        include_str!("../../tests/core-acceptance/cases/generator-send-joined-return-reject.hew");
    let lowered = lower_source_for_send_test(source);
    let mut refused_calls = lowered
        .generator_send_refusals
        .iter()
        .map(|refusal| {
            assert_eq!(refusal.kind, crate::SirOwnershipError::InvalidGeneratorSend);
            let span = refusal
                .span
                .clone()
                .expect("Send refusal points to the call");
            let call = source[span].trim_end_matches(';');
            if !matches!(call, "require_send(pair)" | "require_send(nested_pair)") {
                assert!(
                    refusal.message.contains("captured `Rc<i64>`"),
                    "{refusal:?}"
                );
            }
            call
        })
        .collect::<Vec<_>>();
    refused_calls.sort_unstable();
    assert_eq!(
        refused_calls,
        [
            "require_send(g)",
            "require_send(left(choose_swapped(true, (swap_good, swap_bad))))",
            "require_send(nested_pair)",
            "require_send(pair)",
            "require_send(right(choose(true, (good, bad))))",
            "require_send(swapped_g)",
        ]
    );
}

#[test]
fn generator_send_deduplicates_per_closure_and_site_and_separates_distinct_sites() {
    let multi_yield = lower_source_for_send_test(
        r"
        fn require_send<T: Send>(consume _v: T) {}
        fn main() {
            let g = gen {
                let x = Rc.new(7);
                yield x.get();
                yield 2;
            };
            require_send(g);
        }
        ",
    );
    assert_eq!(multi_yield.generator_send_refusals.len(), 1);
    assert_eq!(
        multi_yield.generator_send_refusals[0].kind,
        crate::SirOwnershipError::InvalidGeneratorSend
    );
    assert_eq!(
        multi_yield.generator_send_refusals[0].kind.code(),
        "InvalidSend"
    );

    let two_sites = lower_source_for_send_test(
        r"
        fn require_send<T: Send>(consume _v: T) {}
        fn make() -> Generator<i64, ()> {
            let r = Rc.new(7);
            gen { yield r.get(); }
        }
        fn main() {
            require_send(make());
            require_send(make());
        }
        ",
    );
    assert_eq!(two_sites.generator_send_refusals.len(), 2);
    assert_ne!(
        two_sites.generator_send_refusals[0].span,
        two_sites.generator_send_refusals[1].span
    );
    assert!(two_sites
        .generator_send_refusals
        .iter()
        .all(|r| r.kind == crate::SirOwnershipError::InvalidGeneratorSend));
}

#[test]
fn generator_send_refuses_demanded_and_undemanded_generic_instances_once_each() {
    let lowered = lower_source_for_send_test(
        r#"
        fn require_send<T: Send>(consume _v: T) {}
        fn generic_gs1<T>(consume _x: T) {
            let r = Rc.new(7);
            let g = gen { yield r.get(); };
            require_send(g);
        }
        fn generic_gs2<T>(consume _x: T) {
            let r = Rc.new(7);
            let n = r.get();
            let g = gen { let local = Rc.new(n); yield local.get(); yield 2; };
            require_send(g);
        }
        fn _undemanded() { generic_gs2("undemanded"); }
        fn main() { generic_gs1(1); }
        "#,
    );
    assert_eq!(lowered.generator_send_refusals.len(), 1);
    assert_eq!(
        lowered.generator_send_refusals[0].kind,
        crate::SirOwnershipError::InvalidGeneratorSend
    );
    assert_eq!(lowered.unreached_refusals.len(), 1);
    assert_eq!(
        lowered.unreached_refusals[0].kind,
        crate::SirOwnershipError::InvalidGeneratorSend
    );
}

#[test]
fn generator_send_missing_frame_emits_typed_refusal_without_internal_string_error() {
    let lowered = lower_source_for_send_test(
        r"
        fn require_send<T: Send>(consume _v: T) {}
        fn take(consume g: Generator<i64, ()>) {
            require_send(g);
        }
        fn main() {}
        ",
    );
    assert!(lowered.generator_send_refusals.is_empty());
    assert_eq!(lowered.unreached_refusals.len(), 1);
    assert_eq!(
        lowered.unreached_refusals[0].kind,
        crate::SirOwnershipError::InvalidGeneratorSend
    );
    assert!(lowered.unreached_refusals[0]
        .message
        .contains("checked concrete frame"));
}

fn lower_source_for_limit_test(source: &str) -> crate::LoweredModule {
    let parsed = hew_parser::parse(source);
    assert!(parsed.errors.is_empty(), "{:?}", parsed.errors);
    let mut checker =
        hew_types::Checker::new(hew_types::module_registry::ModuleRegistry::new(Vec::new()));
    let facts = checker.check_program(&parsed.program);
    assert!(facts.errors.is_empty(), "{:?}", facts.errors);
    let hir = hew_hir::lower_program_host_target(&parsed.program, &facts, &hew_hir::ResolutionCtx);
    assert!(hir.diagnostics.is_empty(), "{:?}", hir.diagnostics);
    crate::lower_module_with_roots(&hir.module, &facts, &[]).expect("root selection should succeed")
}

#[test]
fn polymorphic_recursion_tuple_doubling_fails_fast_with_limit() {
    // Pure-SIR polymorphic recursion (no value parameter / checker generic
    // requirement): reaches SIR specialization directly and must fail fast
    // in bounded time and memory rather than blowing up `require_type_facts`.
    let source = r"
fn f<T>(n: i64) -> i64 {
    if n == 0 { return 0; }
    f<(T, T)>(n - 1)
}

fn main() {
    println(f<i64>(3));
}
";
    let started = std::time::Instant::now();
    let lowered = lower_source_for_limit_test(source);
    let elapsed = started.elapsed();
    assert!(
        elapsed < std::time::Duration::from_secs(5),
        "polymorphic recursion must fail fast in bounded time, took {elapsed:?}"
    );
    assert!(
        lowered.module.callables.len() < 64,
        "tuple-doubling recursion must stop before exponential blowup, minted {} callables",
        lowered.module.callables.len()
    );
    let failed = lowered.callable_statuses.iter().find_map(|(_, status)| {
        if let crate::SirLoweringStatus::Failed {
            reason: crate::SirLoweringError::Limit(message),
            span,
            source,
        } = status
        {
            Some((message.as_str(), span.clone(), source.clone()))
        } else {
            None
        }
    });
    let (message, span, origin) = failed.expect("expected SirLoweringError::Limit");
    assert!(
        message.contains("cap"),
        "limit error should explain which cap fired: {message}"
    );
    assert!(
        span.is_some(),
        "limit error must preserve the function span"
    );
    assert_eq!(origin, crate::FunctionSourceOrigin::RootUnit);
}

#[test]
fn polymorphic_recursion_linear_depth_fails_fast_with_limit() {
    let source = r"
fn wrap<T>(n: i64) -> i64 {
    if n == 0 { return 0; }
    wrap<Option<T>>(n - 1)
}

fn main() {
    println(wrap<i64>(3));
}
";
    let started = std::time::Instant::now();
    let lowered = lower_source_for_limit_test(source);
    let elapsed = started.elapsed();
    assert!(
        elapsed < std::time::Duration::from_secs(5),
        "linear polymorphic recursion must fail fast in bounded time, took {elapsed:?}"
    );
    assert!(
        lowered.module.callables.len() <= super::SIR_SPECIALIZATION_TYPE_DEPTH_CAP + 4,
        "linear depth recursion must stop at the type-depth cap, minted {} callables",
        lowered.module.callables.len()
    );
    assert!(
        lowered.callable_statuses.iter().any(|(_, status)| matches!(
            status,
            crate::SirLoweringStatus::Failed {
                reason: crate::SirLoweringError::Limit(_),
                span: Some(_),
                source: crate::FunctionSourceOrigin::RootUnit,
            }
        )),
        "expected SirLoweringError::Limit with root span, got {:?}",
        lowered.callable_statuses
    );
}

#[test]
fn specialization_type_bounds_reject_deep_and_wide_trees_before_fact_work() {
    let mut deep = ResolvedTy::I64;
    for _ in 0..=super::SIR_SPECIALIZATION_TYPE_DEPTH_CAP {
        deep = ResolvedTy::Tuple(vec![deep]);
    }
    let err = super::check_type_specialization_bounds(&deep, "deep")
        .expect_err("depth past cap must fail");
    assert!(matches!(err, crate::SirLoweringError::Limit(_)));

    let wide = ResolvedTy::Tuple(vec![
        ResolvedTy::I64;
        super::SIR_SPECIALIZATION_TYPE_NODE_CAP
    ]);
    let err = super::check_type_specialization_bounds(&wide, "wide")
        .expect_err("node count past cap must fail");
    assert!(matches!(err, crate::SirLoweringError::Limit(_)));
}

#[test]
fn polymorphic_recursion_branching_instantiations_hits_instance_cap_fast() {
    let source = r"
fn branch<T>(n: i64) -> i64 {
    if n == 0 { return 0; }
    branch<(T, i64)>(n - 1) + branch<(i64, T)>(n - 1)
}

fn main() {
    println(branch<i64>(20));
}
";
    let started = std::time::Instant::now();
    let lowered = lower_source_for_limit_test(source);
    let elapsed = started.elapsed();
    assert!(
        elapsed < std::time::Duration::from_secs(5),
        "branching polymorphic recursion must fail fast in bounded time, took {elapsed:?}"
    );
    assert!(
        lowered.module.callables.len() <= super::SIR_GENERIC_INSTANCE_CAP + 8,
        "branching recursion must stop at the generic instance cap, minted {} callables",
        lowered.module.callables.len()
    );
    let message = lowered
        .callable_statuses
        .iter()
        .find_map(|(_, status)| match status {
            crate::SirLoweringStatus::Failed {
                reason: crate::SirLoweringError::Limit(message),
                span: Some(_),
                source: crate::FunctionSourceOrigin::RootUnit,
            } => Some(message.as_str()),
            _ => None,
        })
        .expect("expected SirLoweringError::Limit with root span");
    assert!(
        message.contains("generic instance cap"),
        "branching recursion should trip the generic instance cap specifically, got: {message}"
    );
}
