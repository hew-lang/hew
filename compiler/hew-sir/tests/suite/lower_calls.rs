use hew_hir::{lower_program_host_target, ResolutionCtx};
use hew_sir::{
    dump_sir, lower_module, verify_module, CallResult, CallUnwind, CallableId, CallableInstance,
    Edge, SemFunction, SemTerminator, SirLoweringStatus,
};
use hew_types::{module_registry::ModuleRegistry, Checker, ResolvedTy};

fn lower_hir(source: &str) -> (hew_hir::HirModule, hew_types::TypeCheckOutput) {
    let parsed = hew_parser::parse(source);
    assert!(
        parsed.errors.is_empty(),
        "source must parse before the SIR lowering test: {:#?}",
        parsed.errors
    );
    let mut checker = Checker::new(ModuleRegistry::new(Vec::new()));
    let type_check_output = checker.check_program(&parsed.program);
    let hir = lower_program_host_target(&parsed.program, &type_check_output, &ResolutionCtx);
    assert!(
        hir.diagnostics.is_empty(),
        "source must lower to HIR before the SIR lowering test: {:#?}",
        hir.diagnostics
    );
    (hir.module, type_check_output)
}

fn lower_source(source: &str) -> hew_sir::LoweredModule {
    let (hir, type_facts) = lower_hir(source);
    lower_module(&hir, &type_facts)
}

#[test]
fn bare_call_signature_keeps_the_handler_failure_separate_from_its_reply() {
    use hew_types::{actor_delivery::SendPolicy, Ty};
    let module = lower_source(
        r"actor Counter {
            receive fn read() -> Result<i64, string> { .Ok(1) }
        }
        fn main() { let c = spawn Counter; let _ = c.read(); }",
    )
    .module;
    let actor = &module.actors[0];
    let signature = |reply, error, request, metadata| {
        let result = Ty::result(reply, Ty::actor_error_with_request(error, request));
        actor.ask_signature(
            &module.defs,
            &hew_sir::ActorCallProtocol {
                actor: actor.id,
                message: actor.handlers[0].message_id,
                target: actor.handle_ty.clone(),
                result: ResolvedTy::from_ty(&result).unwrap(),
                policy: SendPolicy::Declared,
                sealed: false,
                metadata,
            },
        )
    };
    let reply = Ty::result(Ty::I64, Ty::String);
    for metadata in [false, true] {
        let valid = signature(reply.clone(), Ty::never_type(), Ty::never_type(), metadata).unwrap();
        assert_eq!(valid.params.len(), 1 + usize::from(metadata));
        if metadata {
            assert_eq!(valid.params[1].ty, ResolvedTy::Bytes);
            assert_eq!(valid.params[1].passing, hew_sir::SemParamPassing::Borrow);
        }
        assert!(signature(Ty::I64, Ty::String, Ty::never_type(), metadata).is_err());
        assert!(signature(reply.clone(), Ty::String, Ty::never_type(), metadata).is_err());
        assert!(signature(reply.clone(), Ty::never_type(), Ty::String, metadata).is_err());
    }
}

#[test]
fn task_publication_has_a_refusal_cleanup_before_consuming_inputs() {
    use hew_sir::SemOpKind;
    let module = lower_source(
        r#"
        fn echo(value: string) -> string { value }
        fn main() {
            let text = "retained";
            let first = fork echo(text);
            let second = fork { echo("capture") };
            println(await first);
            println(await second);
            select {
                result from echo(text) => println(result),
            }
        }
        "#,
    )
    .module;
    assert!(
        verify_module(&module).is_empty(),
        "{:?}",
        verify_module(&module)
    );
    let mut kinds = std::collections::BTreeSet::new();
    for function in &module.functions {
        for block in &function.blocks {
            let SemTerminator::Materialize {
                operation, failure, ..
            } = &block.terminator
            else {
                assert!(!block.ops.iter().any(|operation| matches!(
                    operation.kind,
                    SemOpKind::TaskInvoke { .. } | SemOpKind::TaskSpawn { .. }
                )));
                continue;
            };
            let kind = match operation.kind {
                SemOpKind::TaskInvoke { .. } => "invoke",
                SemOpKind::TaskSpawn { .. } => "spawn",
                _ => continue,
            };
            kinds.insert(kind);
            let refusal = &function.blocks[failure.target.0 as usize];
            assert!(matches!(
                refusal.terminator,
                SemTerminator::CheckedRaiseFault {
                    kind: hew_sir::TrapKind::HeapExceeded,
                    ..
                }
            ));
        }
    }
    assert_eq!(kinds, ["invoke", "spawn"].into_iter().collect());
}

fn direct_calls(
    function: &SemFunction,
) -> impl Iterator<Item = (CallableId, &CallResult, &Edge, &CallUnwind)> + '_ {
    function.blocks.iter().filter_map(|block| {
        if let SemTerminator::Call {
            callee,
            result,
            normal,
            unwind,
            ..
        } = &block.terminator
        {
            Some((
                *callee,
                result,
                normal.as_ref().expect("returning call"),
                unwind,
            ))
        } else {
            None
        }
    })
}

fn cleanup_terminal(function: &SemFunction, mut target: hew_sir::BlockId) -> hew_sir::BlockId {
    loop {
        match &function.blocks[target.0 as usize].terminator {
            SemTerminator::Goto(edge) => target = edge.target,
            _ => return target,
        }
    }
}

#[test]
fn returning_calls_require_a_successful_edge() {
    for source in [
        "fn identity(x: i64) -> i64 { x } fn main() -> i64 { identity(41) }",
        "fn main() { let identity = |x: i64| x; println(identity(41)); }",
    ] {
        let mut module = lower_source(source).module;
        assert!(verify_module(&module).is_empty());
        let call = module
            .functions
            .iter_mut()
            .flat_map(|function| &mut function.blocks)
            .find_map(|block| match &mut block.terminator {
                SemTerminator::Call { normal, .. } | SemTerminator::IndirectCall { normal, .. } => {
                    Some(normal)
                }
                _ => None,
            })
            .expect("source must invoke a callable");
        *call = None;
        assert!(verify_module(&module)
            .iter()
            .any(|diagnostic| format!("{diagnostic:?}").contains("normal edge")));
    }
}

#[test]
fn call_result_outside_its_normal_edge_is_rejected() {
    for location in [
        "argument",
        "operation",
        "unwind-edge",
        "unwind",
        "continuation",
    ] {
        let mut module =
            lower_source("fn identity(x: i64) -> i64 { x } fn main() -> i64 { identity(41) }")
                .module;
        assert!(verify_module(&module).is_empty());
        let main = module
            .functions
            .iter_mut()
            .find(|f| module.defs.path(f.declaration) == "main")
            .unwrap();
        let block = main
            .blocks
            .iter_mut()
            .find(|b| matches!(b.terminator, SemTerminator::Call { .. }))
            .unwrap();
        let SemTerminator::Call {
            args,
            result: CallResult::Value(result),
            normal,
            unwind,
            ..
        } = &mut block.terminator
        else {
            unreachable!()
        };
        let value = result.id;
        let target = match location {
            "argument" => {
                args[0].operand.value = value;
                None
            }
            "operation" => {
                block.ops[0].kind = hew_sir::SemOpKind::Unary {
                    op: hew_parser::ast::UnaryOp::Negate,
                    value: hew_sir::Operand { value },
                };
                None
            }
            "unwind" => {
                let CallUnwind::Cleanup(edge) = unwind else {
                    unreachable!()
                };
                Some(edge.target)
            }
            "unwind-edge" => {
                let CallUnwind::Cleanup(edge) = unwind else {
                    unreachable!()
                };
                edge.args.push(hew_sir::Operand { value });
                None
            }
            "continuation" => Some(normal.as_ref().expect("returning call").target),
            _ => unreachable!(),
        };
        if let Some(target) = target {
            main.blocks
                .iter_mut()
                .find(|b| b.id == target)
                .unwrap()
                .terminator = SemTerminator::Return {
                value: Some(hew_sir::BoundaryOperand {
                    operand: hew_sir::Operand { value },
                    decision: hew_sir::BoundaryDecision::Move,
                }),
            };
        }
        assert!(verify_module(&module).iter().any(|diagnostic| matches!(
            diagnostic.kind,
            hew_sir::SirDiagnosticKind::InvalidCallResultUse { value: found, .. } if found == value
        )), "call result used at {location} must be refused; only normal-edge forwarding defines the continuation value");
    }
}

/// `main` is intentionally written before its callee, so resolving the call
/// edge is what admits `add_one`.
const FORWARD_SCALAR_CALL: &str = r"
        fn main() -> i64 {
            add_one(41)
        }

        fn add_one(value: i64) -> i64 {
            value + 1
        }
        ";

#[test]
fn two_pass_lowering_resolves_forward_scalar_calls_through_callable_ids() {
    // The forward edge resolves through callable IDs, without any
    // name-to-symbol reconstruction.
    let lowered = lower_source(FORWARD_SCALAR_CALL);
    assert!(
        ["main", "add_one"].into_iter().all(|name| {
            matches!(
                lowered
                    .statuses
                    .iter()
                    .find(|source| source.name == name).map(|source| &source.status),
                Some(SirLoweringStatus::Lowered)
            )
        }),
        "the selected root call graph must lower even though unrelated stdlib bodies remain unsupported: {:#?}",
        lowered.statuses
    );
    let module = &lowered.module;
    for name in ["add_one", "main"] {
        assert!(
            module
                .callables
                .iter()
                .any(|callable| module.defs.path(callable.declaration) == name),
            "the entry and the callee its edge admits must both have a callable"
        );
    }
    // Callable IDs follow the entry's demand traversal, and that traversal is
    // a function of the program: lowering the same HIR twice assigns the same
    // IDs to the same declarations.
    let again = lower_source(FORWARD_SCALAR_CALL);
    assert_eq!(
        module
            .callables
            .iter()
            .map(|callable| (callable.id, callable.declaration))
            .collect::<Vec<_>>(),
        again
            .module
            .callables
            .iter()
            .map(|callable| (callable.id, callable.declaration))
            .collect::<Vec<_>>(),
        "callable IDs must be a function of the program, not of when a body ran"
    );
    assert_eq!(module.root_unit_callables.len(), 2);
    let entry = module
        .entry_callable
        .expect("root source main must establish an entry callable once in HIR-to-SIR lowering");
    assert_eq!(
        module
            .callable(entry)
            .map(|callable| callable.symbol.as_str()),
        Some("__hew_fn_main")
    );
    let main = module
        .function_index()
        .function(entry)
        .expect("selected entry must have a lowered scalar SIR body");
    let callee = direct_calls(main)
        .map(|(callee, _, _, _)| callee)
        .next()
        .expect("main must contain a resolved SIR direct call");
    assert_eq!(
        module
            .callable(callee)
            .map(|callable| callable.symbol.as_str()),
        Some("__hew_fn_add_one"),
        "SIR call must carry CallableId, whose table owns the exact private emitted symbol"
    );
    assert!(
        verify_module(module).is_empty(),
        "resolved direct-call SIR must verify: {:#?}",
        verify_module(module)
    );
    let (_, result, normal, unwind) = direct_calls(main)
        .next()
        .expect("main must contain its invoke terminator");
    let CallResult::Value(result) = result else {
        panic!("scalar direct call must define a value on its normal path");
    };
    assert_eq!(
        normal.args.as_slice(),
        &[hew_sir::Operand { value: result.id }]
    );
    assert_eq!(main.blocks[normal.target.0 as usize].args.len(), 1);
    let CallUnwind::Cleanup(cleanup) = unwind else {
        panic!("ordinary direct call must publish its unwind cleanup edge");
    };
    let cleanup_target = cleanup_terminal(main, cleanup.target);
    assert!(matches!(
        main.blocks[cleanup_target.0 as usize].terminator,
        SemTerminator::ResumeUnwind { .. }
    ));
}

#[test]
fn unit_direct_call_is_a_zero_result_sir_terminator() {
    let lowered = lower_source(
        r"
        fn unit_helper(value: i64) {
        }

        fn main() {
            unit_helper(7);
        }
        ",
    );
    let unit_helper = lowered
        .module
        .callables
        .iter()
        .find(|callable| lowered.module.defs.path(callable.declaration) == "unit_helper")
        .expect("unit-returning declaration must retain an ABI callable entry");
    assert_eq!(unit_helper.signature.return_ty, hew_types::ResolvedTy::Unit);
    assert!(
        lowered
            .module
            .function_index()
            .function(unit_helper.id)
            .is_some(),
        "unit return alone must not prevent its function body from reaching SIR"
    );
    let entry = lowered
        .module
        .entry_callable
        .expect("unit main is still the root entry callable");
    let main = lowered
        .module
        .function_index()
        .function(entry)
        .expect("unit main must lower to a SIR body");
    assert_eq!(main.return_ty, hew_types::ResolvedTy::Unit);
    let (_, result, normal, unwind) = direct_calls(main)
        .next()
        .expect("unit main must retain the direct call as a SIR terminator");
    assert!(
        matches!(result, CallResult::Unit),
        "a unit-returning direct call must not fabricate a unit SSA value"
    );
    assert!(
        verify_module(&lowered.module).is_empty(),
        "zero-result unit direct call must satisfy the module verifier: {:#?}",
        verify_module(&lowered.module)
    );
    assert!(normal.args.is_empty());
    assert!(matches!(unwind, CallUnwind::Cleanup(_)));
}

#[test]
fn scalar_binding_and_explicit_return_transfers_lower_without_erasing_resource_rules() {
    let lowered = lower_source(
        r"
        fn f(x: i64, y: i64) -> i64 {
            let z = if x > 0 {
                y + 1
            } else {
                y + 2
            };
            return z * 3;
        }

        fn main() -> i64 {
            f(1, 2)
        }
        ",
    );

    assert!(
        lowered
            .statuses
            .iter()
            .filter(|source| source.name == "f" || source.name == "main")
            .all(|source| matches!(source.status, SirLoweringStatus::Lowered)),
        "BitCopy binding/return transfers must be admitted without a legacy fallback: {:#?}",
        lowered.statuses
    );
    assert!(
        verify_module(&lowered.module).is_empty(),
        "the scalar transfer fixture must produce verified SIR: {:#?}",
        verify_module(&lowered.module)
    );
    let f = lowered
        .module
        .functions
        .iter()
        .find(|function| lowered.module.defs.path(function.declaration) == "f")
        .expect("the scalar helper must have a SIR body");
    assert!(
        f.blocks.iter().any(|block| matches!(
            block.terminator,
            hew_sir::SemTerminator::Return { value: Some(_) }
        )),
        "the explicit HIR return must remain a value-carrying SIR return"
    );
}

#[test]
fn unit_direct_call_in_an_explicit_return_is_a_control_transfer_not_a_discarded_read() {
    let lowered = lower_source(
        r"
        fn unit_helper() {
        }

        fn main() {
            return unit_helper();
        }
        ",
    );
    assert!(
        lowered
            .statuses
            .iter()
            .filter(|source| source.name == "unit_helper" || source.name == "main")
            .all(|source| matches!(source.status, SirLoweringStatus::Lowered)),
        "a Unit direct call returned to the caller must not be rejected as a discarded Read: {:#?}",
        lowered.statuses
    );
    let entry = lowered
        .module
        .entry_callable
        .expect("the unit main must retain a root callable");
    let main = lowered
        .module
        .function_index()
        .function(entry)
        .expect("the unit main must lower to SIR");
    assert!(
        direct_calls(main).any(|(_, result, _, _)| matches!(result, CallResult::Unit)),
        "the returned Unit call must remain a zero-result semantic call"
    );
    assert!(
        verify_module(&lowered.module).is_empty(),
        "the Unit-return transfer fixture must produce verified SIR: {:#?}",
        verify_module(&lowered.module)
    );
}

/// Recursive call resolution must use the callable table built before body
/// lowering, not a body-order-dependent symbol lookup.  This is the smallest
/// SIR-only proof that a strict component can contain a cycle.
#[test]
fn recursive_scalar_call_resolves_to_its_own_callable_id() {
    let lowered = lower_source(
        r"
        fn main() -> i64 {
            countdown(3)
        }

        fn countdown(value: i64) -> i64 {
            if value == 0 {
                0
            } else {
                countdown(value - 1)
            }
        }
        ",
    );
    assert!(
        lowered
            .statuses
            .iter()
            .filter(|source| source.name == "main" || source.name == "countdown")
            .all(|source| matches!(source.status, SirLoweringStatus::Lowered)),
        "recursive scalar fixture must lower as a closed SIR graph: {:#?}",
        lowered.statuses
    );

    let module = &lowered.module;
    let countdown = module
        .callables
        .iter()
        .find(|callable| module.defs.path(callable.declaration) == "countdown")
        .expect("recursive declaration must have a callable-table entry");
    let function = module
        .function_index()
        .function(countdown.id)
        .expect("recursive callable must have a lowered SIR body");
    let recursive_callee = direct_calls(function)
        .map(|(callee, _, _, _)| callee)
        .next()
        .expect("recursive SIR body must contain a direct call");
    assert_eq!(
        recursive_callee, countdown.id,
        "the recursive edge must name the stable CallableId rather than a reconstructed symbol"
    );
    assert!(
        verify_module(module).is_empty(),
        "recursive direct-call SIR must verify: {:#?}",
        verify_module(module)
    );
}

/// Generic SIR instances are discovered from checked call-site facts rather
/// than copied from HIR's legacy monomorphization registry.  This exercises
/// three core requirements together: nested generic forwarding, per-instance
/// deduplication, and a header-first self-recursive instance.
#[test]
#[allow(
    clippy::too_many_lines,
    reason = "the fixture intentionally verifies one complete instance graph, malformed-IR boundary, and dump"
)]
fn generic_scalar_instances_are_closed_cached_and_template_free() {
    let (hir, type_facts) = lower_hir(
        r"
        pub fn id<T>(x: T) -> T {
            let result: T = x;
            return result;
        }

        pub fn relay<U>(y: U) -> U {
            id(id(y))
        }

        pub fn countdown<T>(value: T, n: i64) -> T {
            if n == 0 {
                value
            } else {
                countdown(value, n - 1)
            }
        }

        fn main() -> i64 {
            let forwarded: i64 = relay(40);
            let counted: i64 = countdown(forwarded, 2);
            let flag: bool = id(true);
            if flag { counted } else { 0 }
        }
        ",
    );

    let lowered = lower_module(&hir, &type_facts);
    assert!(
        verify_module(&lowered.module).is_empty(),
        "closed generic SIR instances must verify without the legacy registry: {:#?}",
        verify_module(&lowered.module)
    );
    for name in ["id", "relay", "countdown"] {
        assert!(
            matches!(
                lowered
                    .statuses
                    .iter()
                    .find(|source| source.name == name)
                    .map(|source| &source.status),
                Some(SirLoweringStatus::GenericTemplate {
                    failed_instances: 0,
                    ..
                })
            ),
            "generic HIR origin `{name}` must remain a template, not an abstract SIR body: {:#?}",
            lowered.statuses
        );
    }
    assert!(matches!(
        lowered
            .statuses
            .iter()
            .find(|source| source.name == "main")
            .map(|source| &source.status),
        Some(SirLoweringStatus::Lowered)
    ));
    assert_eq!(
        lowered.module.generic_templates.len(),
        3,
        "SIR must retain only body-free template headers for id, relay, and countdown"
    );

    let generic_callables = lowered
        .module
        .callables
        .iter()
        .filter(|callable| matches!(&callable.instance, CallableInstance::Generic(_)))
        .collect::<Vec<_>>();
    assert_eq!(
        generic_callables.len(),
        4,
        "id<i64>, id<bool>, relay<i64>, and countdown<i64> must be the complete concrete SIR instance set: {generic_callables:#?}"
    );
    assert!(
        lowered.module.functions.iter().all(|function| ![
            "__hew_fn_id",
            "__hew_fn_relay",
            "__hew_fn_countdown"
        ]
        .contains(&function.name.as_str())),
        "generic origin templates must never appear as abstract SIR functions: {:#?}",
        lowered.module.functions
    );
    for callable in &generic_callables {
        let body = lowered
            .module
            .function_index()
            .function(callable.id)
            .expect("every requested concrete instance must have a body");
        assert_eq!(body.name, callable.symbol);
    }
    let find_instance = |name: &str, ty: ResolvedTy| {
        let template = lowered
            .module
            .generic_templates
            .iter()
            .find(|template| template.symbol == name)
            .expect("instance origin has a semantic template header");
        lowered
            .module
            .callable_for_instance(&hew_sir::SirInstanceKey {
                template: template.id.clone(),
                type_args: vec![ty],
            })
            .expect("required exact instance")
    };
    let id_i64 = find_instance("__hew_fn_id", ResolvedTy::I64);
    assert_ne!(
        id_i64.symbol,
        find_instance("__hew_fn_id", ResolvedTy::Bool).symbol
    );
    let CallableInstance::Generic(id_i64_key) = &id_i64.instance else {
        panic!("id<i64> must retain a semantic instance key")
    };
    assert_eq!(
        lowered
            .module
            .callable_for_instance(id_i64_key)
            .map(|callable| callable.id),
        Some(id_i64.id),
        "instance lookup must use the closed semantic key, not a mangled symbol"
    );
    let relay_i64 = find_instance("__hew_fn_relay", ResolvedTy::I64);
    let relay_body = lowered
        .module
        .function_index()
        .function(relay_i64.id)
        .expect("concrete relay<i64> body must be lowered");
    let relay_callees = direct_calls(relay_body)
        .map(|(callee, _, _, _)| callee)
        .collect::<Vec<_>>();
    assert_eq!(relay_callees, vec![id_i64.id, id_i64.id]);

    let countdown_i64 = find_instance("__hew_fn_countdown", ResolvedTy::I64);
    let countdown_body = lowered
        .module
        .function_index()
        .function(countdown_i64.id)
        .expect("concrete countdown<i64> body must be lowered");
    assert!(
        direct_calls(countdown_body).any(|(callee, _, _, _)| callee == countdown_i64.id),
        "self-recursive concrete instance must resolve through its preallocated CallableId"
    );
    assert!(
        lowered
            .callable_statuses
            .iter()
            .filter(|(id, _)| lowered
                .module
                .callables
                .iter()
                .any(|callable| callable.id == *id
                    && matches!(callable.instance, CallableInstance::Generic(_))))
            .all(|(_, status)| matches!(status, SirLoweringStatus::Lowered)),
        "every requested concrete instance must have a body: {:#?}",
        lowered.callable_statuses
    );
    let dump = dump_sir(&lowered.module);
    assert!(dump.contains(&format!("fn {}(", relay_i64.symbol)));
    assert!(dump.contains(&format!("fn {}(", countdown_i64.symbol)));

    let mut forged_signature = lowered.module.clone();
    let id_i64_index = usize::try_from(id_i64.id.0).expect("callable ID fits usize");
    forged_signature.callables[id_i64_index].signature.return_ty = ResolvedTy::Bool;
    assert!(
        verify_module(&forged_signature).iter().any(|diagnostic| matches!(
            &diagnostic.kind,
            hew_sir::SirDiagnosticKind::InvalidCallable { callable, reason }
                if *callable == id_i64.id
                    && reason.contains("semantic template signature after substitution")
        )),
        "the verifier must reject a generic callable whose concrete signature does not match its key: {:#?}",
        verify_module(&forged_signature)
    );

    let mut mixed_forms = lowered.module.clone();
    let mut forged_monomorphic = id_i64.clone();
    forged_monomorphic.id = hew_sir::CallableId(
        u32::try_from(mixed_forms.callables.len()).expect("test callable count fits u32"),
    );
    forged_monomorphic.instance = CallableInstance::Monomorphic;
    forged_monomorphic.symbol = "forged_id_monomorphic".to_string();
    mixed_forms.callables.push(forged_monomorphic);
    assert!(
        verify_module(&mixed_forms)
            .iter()
            .any(|diagnostic| matches!(
                &diagnostic.kind,
                hew_sir::SirDiagnosticKind::InvalidCallable { reason, .. }
                    if reason.contains("generic semantic template header")
            )),
        "the verifier must reject an abstract monomorphic body alongside a generic template: {:#?}",
        verify_module(&mixed_forms)
    );
}

/// The bound on specialization covers generic instances alone. A closure
/// literal makes one entry, however many a program writes.
#[test]
fn monomorphic_closures_are_not_bounded_by_the_specialization_cap() {
    use std::fmt::Write;

    let count = 1_100;
    let mut source = String::new();
    for index in 0..count {
        writeln!(source, "fn f{index}() -> i64 {{ let c = || {index}; c() }}").unwrap();
    }
    source.push_str("fn main() -> i64 { var total = 0;");
    for index in 0..count {
        write!(source, " total += f{index}();").unwrap();
    }
    source.push_str(" total }");
    let (hir, type_facts) = lower_hir(&source);

    let lowered = lower_module(&hir, &type_facts);

    let diagnostics = verify_module(&lowered.module);
    assert!(diagnostics.is_empty(), "{diagnostics:#?}");
    assert_eq!(lowered.module.closures.len(), count);
}

/// A generic instance header must be published before its body is lowered.
/// Otherwise the first body in this cycle could request `odd<i64>` but the
/// second body would be unable to resolve its edge back to `even<i64>`.
#[test]
fn generic_scalar_instances_support_mutual_recursion_without_legacy_monomorphisation() {
    let (hir, type_facts) = lower_hir(
        r"
        pub fn even<T>(value: T, count: i64) -> T {
            if count == 0 {
                value
            } else {
                odd(value, count - 1)
            }
        }

        pub fn odd<T>(value: T, count: i64) -> T {
            if count == 0 {
                value
            } else {
                even(value, count - 1)
            }
        }

        fn main() -> i64 {
            even(42, 2)
        }
        ",
    );

    let lowered = lower_module(&hir, &type_facts);
    assert!(
        verify_module(&lowered.module).is_empty(),
        "mutually recursive generic instances must verify without legacy monomorphisation: {:#?}",
        verify_module(&lowered.module)
    );
    let even = lowered
        .module
        .callables
        .iter()
        .find(|callable| callable.symbol.starts_with("__hew_fn_even$instance$"))
        .expect("main must request a concrete even<i64> callable");
    let odd = lowered
        .module
        .callables
        .iter()
        .find(|callable| callable.symbol.starts_with("__hew_fn_odd$instance$"))
        .expect("even<i64> must request a concrete odd<i64> callable");
    for (caller, expected_callee) in [(even, odd.id), (odd, even.id)] {
        let body = lowered
            .module
            .function_index()
            .function(caller.id)
            .expect("every predeclared concrete generic header must receive a body");
        assert!(
            direct_calls(body).any(|(callee, _, _, _)| callee == expected_callee),
            "{} must retain the cross-recursive edge to callable {}",
            caller.symbol,
            expected_callee.0
        );
    }
    assert!(
        lowered
            .callable_statuses
            .iter()
            .filter(|(id, _)| lowered
                .module
                .callables
                .iter()
                .any(|callable| callable.id == *id
                    && matches!(callable.instance, CallableInstance::Generic(_))))
            .all(|(_, status)| matches!(status, SirLoweringStatus::Lowered)),
        "the closed mutual-recursive instance graph must have no missing body: {:#?}",
        lowered.callable_statuses
    );
}

#[test]
fn supervisor_set_rejects_missing_or_noninteger_count_producer() {
    let lowered = lower_source(
        r"
actor Worker { receive fn read() -> i64 { 1 } }
supervisor Farm(size: i64) {
    children workers: Worker count: size + 1;
}
fn main() {
    let farm = spawn Farm { size: 2 };
    stop(farm);
    stopped(farm);
}
",
    );
    assert!(
        verify_module(&lowered.module).is_empty(),
        "{:#?}",
        verify_module(&lowered.module)
    );
    assert_eq!(lowered.module.supervisors.len(), 1);
    let mut missing = lowered.module.clone();
    missing.supervisors[0].children[0].count = None;
    assert!(format!("{:?}", verify_module(&missing))
        .contains("children set requires an actor and paired count and template"));

    let mut noninteger = lowered.module;
    noninteger.supervisors[0].children[0].count = noninteger.supervisors[0].children[0].spawn;
    assert!(format!("{:?}", verify_module(&noninteger))
        .contains("set size callable differs from its config or integer result"));
}

#[test]
fn inner_generic_call_in_while_condition_surfaces_via_substitution() {
    // `wrap<T>` is generic and is called from `main` at T=i64.
    // `should_continue<T>` is a generic function called inside the while
    // condition of `wrap`. Before the fix, the walker missed the While arm
    // so `should_continue$$i64` was never discovered during
    // closure-under-substitution.
    //
    // `should_continue` accepts T and returns bool by ordering T.
    // The outer `wrap` passes a concrete `i64` counter into `should_continue`
    // so the checker records `should_continue(counter)` with T=i64.
    let source = r"
        pub fn should_continue<T: PartialOrd>(x: T, limit: T) -> bool {
            x < limit
        }

        pub fn wrap<T>(limit: T) -> i64 {
            var count = 0;
            while should_continue(count, 3) {
                count = count + 1;
            }
            return count;
        }

        fn main() -> i64 {
            return wrap(10);
        }
    ";

    let (hir, facts) = lower_hir(source);
    let output = lower_module(&hir, &facts);
    assert!(
        verify_module(&output.module).is_empty(),
        "{:#?}",
        verify_module(&output.module)
    );
    // Both `wrap$$i64` and `should_continue$$i64` must appear in the
    // registry. `should_continue` is discovered only if the walker
    // traverses the while condition.
    let mono = &output.module.callables;
    assert!(
        mono.iter()
            .any(|m| output.module.defs.path(m.declaration) == "wrap"),
        "expected `wrap` in monomorphisation registry; got {mono:#?}"
    );
    assert!(
        mono.iter()
            .any(|m| output.module.defs.path(m.declaration) == "should_continue"),
        "expected `should_continue` in monomorphisation registry \
         (discovered via while-condition walker); got {mono:#?}"
    );
}

#[test]
fn inner_generic_call_in_for_range_body_surfaces_via_substitution() {
    // `accumulate<T>` is generic and is called from `main` at T=i64.
    // `passthrough<T>` is a generic function called inside the for-range body
    // of `accumulate`. Before the fix, the walker missed the ForRange arm
    // so `passthrough$$i64` was never discovered during
    // closure-under-substitution.
    let source = r"
        pub fn passthrough<T>(x: T) -> T {
            x
        }

        pub fn accumulate<T>(n: T) -> i64 {
            var result = 0;
            for i in 0..3 {
                result = passthrough(result);
            }
            return result;
        }

        fn main() -> i64 {
            return accumulate(5);
        }
    ";

    let (hir, facts) = lower_hir(source);
    let output = lower_module(&hir, &facts);
    assert!(
        verify_module(&output.module).is_empty(),
        "{:#?}",
        verify_module(&output.module)
    );
    // Both `accumulate$$i64` and `passthrough$$i64` must appear in the
    // registry. `passthrough` is discovered only if the walker traverses
    // the for-range body.
    let mono = &output.module.callables;
    assert!(
        mono.iter()
            .any(|m| output.module.defs.path(m.declaration) == "accumulate"),
        "expected `accumulate` in monomorphisation registry; got {mono:#?}"
    );
    assert!(
        mono.iter()
            .any(|m| output.module.defs.path(m.declaration) == "passthrough"),
        "expected `passthrough` in monomorphisation registry \
         (discovered via for-range-body walker); got {mono:#?}"
    );
}

#[test]
fn moved_resource_cleanup_has_no_fault_dispatch() {
    let lowered = lower_source(include_str!(
        "../../../../tests/core-acceptance/cases/empty-actor-handle-cleanup.hew"
    ));
    let module = &lowered.module;
    let checked = hew_sir::check_module(module).expect("resource transfer verifies");
    let transfer = module
        .functions
        .iter()
        .find(|body| body.name == "__hew_fn_transfer")
        .expect("main reaches the resource transfer");
    let lifetimes = checked
        .function(transfer.callable)
        .unwrap()
        .place_lifetimes();
    let end = transfer
        .blocks
        .iter()
        .filter(|block| matches!(block.terminator, SemTerminator::Return { .. }))
        .flat_map(|block| &block.ops)
        .find(|op| {
            matches!(op.kind, hew_sir::SemOpKind::EndLifetime { .. })
                && lifetimes.cleanup(op.id).is_some()
        })
        .expect("the moved local still ends its storage lifetime");
    let contents = lifetimes
        .cleanup_contents(end.id)
        .expect("local content partition");
    assert!(!contents.is_empty());
    assert!(contents
        .values()
        .all(|contents| *contents == hew_sir::LeafContents::Absent));
    assert!(
        module.release_effects[&transfer.params[0].ty]
            .whole
            .may_fault
    );
    assert!(transfer
        .blocks
        .iter()
        .all(|block| !matches!(block.terminator, SemTerminator::CleanupDispatch { .. })));
}

/// A generic match that turns out to need its scrutinee again lowers the body
/// a second time. Facts recorded against operation ids must describe the
/// lowering that was kept.
#[test]
fn a_body_lowered_again_keeps_no_facts_of_the_first_attempt() {
    let module = lower_source(
        "enum Slot<T> { Full(T, T); Half(T); Empty; }
        fn apply(work: fn() -> i64) -> i64 { work() }
        fn body<T>(consume slot: Slot<T>, consume other: T) -> (T, Slot<T>) {
            let kept = match slot { .Full(a, _) => a, .Half(a) => a, .Empty => other };
            var n = apply(|| { sleep(1ms); 1 });
            n += apply(|| 1);
            n += apply(|| 1);
            println(n);
            (kept, slot)
        }
        fn main() { let (kept, _) = body(.Full([1], [2]), [3]); println(kept.len()); }",
    )
    .module;
    let body = module
        .functions
        .iter()
        .find(|function| function.name.contains("body"))
        .expect("the generic body");
    let facts: Vec<_> = module
        .nonwaiting_applications
        .iter()
        .filter(|(caller, ..)| *caller == body.callable)
        .collect();
    assert_eq!(facts.len(), 2, "{facts:?}");
    for (_, operation, target) in facts {
        assert!(body.blocks.iter().any(|block| matches!(
            &block.terminator,
            SemTerminator::Call { id, callee, .. } if id == operation && callee == target
        )));
    }
}
