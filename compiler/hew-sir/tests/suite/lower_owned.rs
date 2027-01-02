use crate::checked;

use hew_hir::{lower_program_host_target, ResolutionCtx};
use hew_sir::{
    canonicalize_module_constant_cfg, lower_module, verify_module, BoundaryDecision, SemOpKind,
    SemParamPassing, SemTerminator, SirLoweringStatus, TrapKind,
};
use hew_types::{module_registry::ModuleRegistry, Checker};

fn lower_source(source: &str) -> hew_sir::LoweredModule {
    lower_source_with_registry(source, ModuleRegistry::new(Vec::new()))
}

fn lower_source_with_registry(source: &str, registry: ModuleRegistry) -> hew_sir::LoweredModule {
    let parsed = hew_parser::parse(source);
    assert!(
        parsed.errors.is_empty(),
        "parse errors: {:#?}",
        parsed.errors
    );
    let mut checker = Checker::new(registry);
    let facts = checker.check_program(&parsed.program);
    assert!(facts.errors.is_empty(), "type errors: {:#?}", facts.errors);
    let hir = lower_program_host_target(&parsed.program, &facts, &ResolutionCtx);
    assert!(
        hir.diagnostics.is_empty(),
        "HIR errors: {:#?}",
        hir.diagnostics
    );
    lower_module(&hir.module, &facts)
}

#[test]
fn allocation_failure_drains_machine_watch_borrows() {
    let lowered = lower_source(
        r#"
        type Notice { text: string; revision: i64; }
        type State { notices: Vec<Notice>; }
        type Cursor { id: i64; last_seen: i64; }
        actor Core {
            var committed: State;
            var cursors: Vec<Cursor>;
            receive fn read(id: i64) -> Notice {
                for i in 0..cursors.len() {
                    if cursors[i].id == id {
                        let notice = committed.notices[id + 1];
                        var cursor = cursors.remove(i);
                        cursor.last_seen = notice.revision;
                        cursors.push(cursor);
                        return notice;
                    }
                }
                panic("missing cursor")
            }
        }
        fn main() {
            let core = spawn Core {
                committed: State { notices: [Notice { text: "retained", revision: 1 }] },
                cursors: [Cursor { id: 0, last_seen: 0 }]
            };
            let _ = core.read(0);
        }
        "#,
    );
    let diagnostics = verify_module(&lowered.module);
    assert!(
        diagnostics.is_empty(),
        "{diagnostics:?}\n{}",
        hew_sir::dump_sir(&lowered.module)
    );
}

#[test]
fn later_parameter_copy_failure_closes_earlier_private_storage() {
    let lowered = lower_source(
        r#"
        fn put(var counts: HashMap<string, i64>, var key: string) {
            key = "replacement";
            counts.insert(key, 1);
        }
        fn main() {
            let counts: HashMap<string, i64> = HashMap.new();
            put(counts, "caller");
        }
        "#,
    );
    let diagnostics = verify_module(&lowered.module);
    assert!(
        diagnostics.is_empty(),
        "{diagnostics:?}\n{}",
        hew_sir::dump_sir(&lowered.module)
    );
}

fn cleanup_path(
    function: &hew_sir::SemFunction,
    mut target: hew_sir::BlockId,
) -> Vec<&hew_sir::SemBlock> {
    let mut path = Vec::new();
    loop {
        let block = &function.blocks[target.0 as usize];
        path.push(block);
        match &block.terminator {
            SemTerminator::Goto(edge) => target = edge.target,
            _ => break,
        }
    }
    path
}

fn cleanup_has_lifetime(path: &[&hew_sir::SemBlock], place: hew_sir::PlaceId) -> bool {
    path.iter()
        .copied()
        .flat_map(hew_sir::SemBlock::operations)
        .any(|op| matches!(op.kind, SemOpKind::EndLifetime { place: found } if found == place))
}

fn cleanup_ends_with_resume(path: &[&hew_sir::SemBlock]) -> bool {
    matches!(
        path.last().map(|block| &block.terminator),
        Some(SemTerminator::ResumeUnwind { .. })
    )
}

#[test]
fn canonical_string_length_uses_a_borrowing_runtime_operation() {
    let repo_root = std::path::PathBuf::from(env!("CARGO_MANIFEST_DIR"))
        .ancestors()
        .nth(2)
        .expect("hew-sir must live under the repository root")
        .to_path_buf();
    let lowered = lower_source_with_registry(
        r#"
        import std.string;

        fn echo_len(value: string) -> i64 { value.len() }
        fn main() { println(echo_len("hello")); }
        "#,
        ModuleRegistry::new(vec![repo_root]),
    );

    assert!(matches!(
        lowered
            .statuses
            .iter()
            .find(|status| status.name == "echo_len"),
        Some(status) if matches!(status.status, SirLoweringStatus::Lowered)
    ));
    let echo_len = lowered
        .module
        .functions
        .iter()
        .find(|function| lowered.module.defs.path(function.declaration) == "echo_len")
        .expect("the imported string-length caller must have a SIR body");
    assert!(echo_len.blocks.iter().any(|block| matches!(
        &block.terminator,
        SemTerminator::RtCall { family, args, .. }
            if *family == hew_types::RuntimeCallFamily::StringLen
                && args.len() == 1
                && args[0].decision == BoundaryDecision::Borrow
    )));
    assert!(verify_module(&lowered.module).is_empty());
}

#[test]
fn deferred_checked_field_copies_keep_exact_free_place_dependencies() {
    let lowered = lower_source(
        r#"
        fn staged_work() -> i64 { loop {} }
        machine Gate {
            events { Open; }
            emits { Pending { label: string; } }
            state Closed { label: string; }
            state Opened { label: string; value: i64; }
            on Open: Closed => Opened {
                emit Pending { label: state.label + ":pending" };
                Opened { label: state.label + ":candidate", value: staged_work() }
            }
            default { state }
        }
        fn main() {
            var gate: Gate = .Closed { label: "original" };
            defer {
                match gate {
                    .Closed { label } => println("rollback:" + label),
                    .Opened { label, value } => println(f"committed:{label}:{value}"),
                }
            }
            let report = gate.step(.Open);
        }
    "#,
    );
    assert!(
        verify_module(&lowered.module).is_empty(),
        "{:?}",
        verify_module(&lowered.module)
    );
    for name in ["staged_work", "main"] {
        assert!(
            matches!(
                lowered
                    .statuses
                    .iter()
                    .find(|status| status.name == name)
                    .map(|status| &status.status),
                Some(SirLoweringStatus::Lowered)
            ),
            "{name} must lower: {:?}",
            lowered.statuses
        );
    }
}

#[test]
fn core_owned_runtime_sources_lower_to_verified_sir() {
    let sources = [
        (
            "owned-call-return",
            include_str!("../../../../tests/core-acceptance/cases/owned-call-return.hew"),
            &["echo", "main"][..],
        ),
        (
            "bytes-copy-mutate",
            include_str!("../../../../tests/core-acceptance/cases/bytes-copy-mutate.hew"),
            &["main"][..],
        ),
        (
            "owned-branch-reassign",
            include_str!("../../../../tests/core-acceptance/cases/owned-branch-reassign.hew"),
            &["main"][..],
        ),
        (
            "owned-loop",
            include_str!("../../../../tests/core-acceptance/cases/owned-loop.hew"),
            &["append_mark", "main"][..],
        ),
        (
            "owned-early-return",
            include_str!("../../../../tests/core-acceptance/cases/owned-early-return.hew"),
            &["choose", "main"][..],
        ),
    ];

    for (name, source, source_functions) in sources {
        let lowered = lower_source(source);
        assert!(
            source_functions.iter().all(|source_function| matches!(
                lowered
                    .statuses
                    .iter()
                    .find(|status| status.name == *source_function)
                    .map(|status| &status.status),
                Some(SirLoweringStatus::Lowered)
            )),
            "{name} must lower each authored source function: {:#?}",
            lowered.statuses
        );
        assert!(
            verify_module(&lowered.module).is_empty(),
            "{name} must produce verified SIR: {:#?}",
            verify_module(&lowered.module)
        );
    }
}

#[test]
fn scalar_eval_print_uses_a_typed_runtime_operation() {
    let lowered = lower_source("fn main() { println(1 + 2); }");

    assert!(
        matches!(
            lowered.statuses.iter().find(|status| status.name == "main"),
            Some(status) if matches!(status.status, SirLoweringStatus::Lowered)
        ),
        "the eval wrapper must lower through the scalar print contract: {:#?}",
        lowered.statuses
    );
    let main = lowered
        .module
        .functions
        .iter()
        .find(|function| lowered.module.defs.path(function.declaration) == "main")
        .expect("the eval wrapper main must have a SIR body");
    assert!(main.blocks.iter().any(|block| matches!(
        block.terminator,
        SemTerminator::RtCall {
            family: hew_types::RuntimeCallFamily::Print {
                kind: hew_types::runtime_call::PrintKind::I64,
                newline: true
            },
            ..
        }
    )));
    assert!(verify_module(&lowered.module).is_empty());
}

#[test]
fn constant_owned_branch_that_needs_cleanup_remains_executable() {
    let mut lowered = lower_source(include_str!(
        "../../../../tests/core-acceptance/cases/owned-branch-reassign.hew"
    ));
    assert!(verify_module(&lowered.module).is_empty());

    let main_before = lowered
        .module
        .functions
        .iter()
        .find(|function| lowered.module.defs.path(function.declaration) == "main")
        .expect("owned branch acceptance entry must lower")
        .clone();
    let reports = canonicalize_module_constant_cfg(&mut lowered.module)
        .expect("an optional CFG fold must preserve an unsafe-to-discard branch");
    let main_report = reports
        .iter()
        .find(|(callable, _)| *callable == main_before.callable)
        .map(|(_, report)| report)
        .expect("the main callable must report canonicalization");
    let main_after = lowered
        .module
        .functions
        .iter()
        .find(|function| function.callable == main_before.callable)
        .expect("canonicalization must retain the main callable");
    assert_eq!(main_report.folded_branches, 0);
    assert!(!main_report.removed_blocks.is_empty());
    assert!(main_after
        .blocks
        .iter()
        .any(|block| matches!(block.terminator, SemTerminator::Return { .. })));
    assert!(main_after
        .blocks
        .iter()
        .flat_map(hew_sir::SemBlock::operations)
        .any(|op| matches!(op.kind, SemOpKind::EndLifetime { .. })));
    assert!(verify_module(&lowered.module).is_empty());
}

#[test]
fn bytes_runtime_transform_and_failure_edges_are_explicit_and_checked() {
    let lowered = lower_source(include_str!(
        "../../../../tests/core-acceptance/cases/bytes-copy-mutate.hew"
    ));
    assert!(verify_module(&lowered.module).is_empty());
    let main = lowered
        .module
        .functions
        .iter()
        .find(|function| lowered.module.defs.path(function.declaration) == "main")
        .expect("bytes acceptance entry must lower");

    let (push_result, push_normal) = main
        .blocks
        .iter()
        .find_map(|block| match &block.terminator {
            SemTerminator::RtCall {
                family: hew_types::RuntimeCallFamily::BytesPush,
                args,
                result: hew_sir::CallResult::Value(result),
                normal,
                unwind: hew_sir::CallUnwind::Cleanup(_),
                ..
            } => {
                assert_eq!(args.len(), 2);
                assert_eq!(args[0].decision, BoundaryDecision::Move);
                assert_eq!(args[1].decision, BoundaryDecision::Copy);
                assert_eq!(result.ty, hew_types::ResolvedTy::Bytes);
                assert_eq!(result.own, hew_sir::OwnKind::Owned);
                Some((result.id, normal.target))
            }
            _ => None,
        })
        .expect("bytes.push must consume one owner and return its updated owner");
    let push_continuation = main.blocks[push_normal.0 as usize].args[0].value;
    assert_ne!(push_result, push_continuation);
    let copy = main
        .bindings
        .iter()
        .find_map(|binding| match binding.target {
            hew_sir::BindingTarget::Place(place) if binding.name == "copy" => Some(place),
            _ => None,
        })
        .expect("the mutable source binding must have stable storage");
    assert!(main.blocks[push_normal.0 as usize].ops.iter().any(|op| matches!(&op.kind,
        SemOpKind::StoreInit { place, value } if *place == copy && value.value == push_continuation)),
        "the transformed receiver must return to the same local storage");

    let index_unwind = main
        .blocks
        .iter()
        .find_map(|block| match &block.terminator {
            SemTerminator::RtCall {
                family: hew_types::RuntimeCallFamily::BytesIndex,
                unwind: hew_sir::CallUnwind::Cleanup(edge),
                ..
            } => Some(edge.target),
            _ => None,
        })
        .expect("bytes index must have an explicit bounds-failure edge");
    let cleanup = cleanup_path(main, index_unwind);
    assert!(cleanup_has_lifetime(&cleanup, copy));
    assert!(cleanup_ends_with_resume(&cleanup));

    let mut wrong_push_boundary = lowered.module.clone();
    let push = wrong_push_boundary
        .functions
        .iter_mut()
        .flat_map(|function| &mut function.blocks)
        .find_map(|block| match &mut block.terminator {
            SemTerminator::RtCall {
                family: hew_types::RuntimeCallFamily::BytesPush,
                args,
                ..
            } => Some(args),
            _ => None,
        })
        .expect("fixture must contain bytes.push");
    push[0].decision = BoundaryDecision::Borrow;
    assert!(!verify_module(&wrong_push_boundary).is_empty());

    let mut missing_bounds_edge = lowered.module.clone();
    let index = missing_bounds_edge
        .functions
        .iter_mut()
        .flat_map(|function| &mut function.blocks)
        .find_map(|block| match &mut block.terminator {
            SemTerminator::RtCall {
                family: hew_types::RuntimeCallFamily::BytesIndex,
                unwind,
                ..
            } => Some(unwind),
            _ => None,
        })
        .expect("fixture must contain bytes index");
    *index = hew_sir::CallUnwind::NotApplicable;
    assert!(!verify_module(&missing_bounds_edge).is_empty());
}

#[test]
fn owned_string_and_bytes_calls_transfer_owners_and_clean_both_exits() {
    let lowered = lower_source(
        r#"
        fn keep_text(value: string) -> string { return value; }
        fn keep_bytes(value: bytes) -> bytes { value }
        fn use_values(text: string, data: bytes) {
            let kept_text = keep_text(text);
            let kept_bytes = keep_bytes(data);
        }
        fn main() { use_values("hello", b"ok"); }
        "#,
    );
    assert!(
        ["keep_text", "keep_bytes", "use_values", "main"]
            .into_iter()
            .all(|name| matches!(
                lowered
                    .statuses
                    .iter()
                    .find(|status| status.name == name)
                    .map(|status| &status.status),
                Some(SirLoweringStatus::Lowered)
            )),
        "owned call graph must lower: {:#?}",
        lowered.statuses
    );
    assert_eq!(
        lowered
            .module
            .string_literals
            .values()
            .cloned()
            .collect::<Vec<_>>(),
        ["hello"]
    );
    assert_eq!(
        lowered
            .module
            .bytes_literals
            .values()
            .cloned()
            .collect::<Vec<_>>(),
        [b"ok".to_vec()]
    );

    for callable in lowered.module.callables.iter().filter(|callable| {
        matches!(
            lowered.module.defs.path(callable.declaration),
            "keep_text" | "keep_bytes" | "use_values"
        )
    }) {
        assert!(callable
            .signature
            .params
            .iter()
            .all(|param| param.passing == SemParamPassing::Consume));
    }
    for function in lowered.module.functions.iter().filter(|function| {
        lowered.module.defs.path(function.declaration) == "keep_text"
            || lowered.module.defs.path(function.declaration) == "keep_bytes"
    }) {
        assert!(!function
            .blocks
            .iter()
            .flat_map(hew_sir::SemBlock::operations)
            .any(|op| { matches!(op.kind, SemOpKind::CopyValue { .. }) }));
    }
    for function in &lowered.module.functions {
        for block in &function.blocks {
            if let SemTerminator::Call { args, .. } = &block.terminator {
                assert!(args
                    .iter()
                    .all(|argument| argument.decision == BoundaryDecision::Move));
            }
        }
    }
    let use_values = lowered
        .module
        .functions
        .iter()
        .find(|function| lowered.module.defs.path(function.declaration) == "use_values")
        .expect("use_values must have a body");
    assert!(use_values
        .blocks
        .iter()
        .any(|block| matches!(block.terminator, SemTerminator::ResumeUnwind { .. })));
    assert!(use_values
        .blocks
        .iter()
        .any(|block| matches!(block.terminator, SemTerminator::Return { .. })));
    assert!(use_values
        .blocks
        .iter()
        .flat_map(hew_sir::SemBlock::operations)
        .any(|op| matches!(op.kind, SemOpKind::EndLifetime { .. })));
    assert!(
        verify_module(&lowered.module).is_empty(),
        "owned source SIR must verify: {:#?}",
        verify_module(&lowered.module)
    );
}

#[test]
fn owned_binding_aliases_copy_and_preserve_source() {
    let lowered = lower_source(
        r#"
        fn keep_text(value: string) {}
        fn keep_bytes(value: bytes) {}

        fn main() {
            let original_text = "original";
            let copied_text = original_text;
            keep_text(original_text);
            keep_text(copied_text);

            let original_bytes = b"original";
            var copied_bytes = original_bytes;
            keep_bytes(original_bytes);
            keep_bytes(copied_bytes);
        }
        "#,
    );
    assert!(
        ["keep_text", "keep_bytes", "main"]
            .into_iter()
            .all(|name| matches!(
                lowered
                    .statuses
                    .iter()
                    .find(|status| status.name == name)
                    .map(|status| &status.status),
                Some(SirLoweringStatus::Lowered)
            )),
        "owned aliases must leave both source and copy usable: {:#?}",
        lowered.statuses
    );
    assert!(
        verify_module(&lowered.module).is_empty(),
        "owned aliases must produce verified SIR: {:#?}",
        verify_module(&lowered.module)
    );

    let main = lowered
        .module
        .functions
        .iter()
        .find(|function| lowered.module.defs.path(function.declaration) == "main")
        .expect("main must lower");
    assert_eq!(
        main.blocks
            .iter()
            .flat_map(hew_sir::SemBlock::operations)
            .filter(|op| matches!(op.kind, SemOpKind::LoadCopy { .. }))
            .count(),
        2,
        "each ordinary owned alias must be an independent copy"
    );
    assert_eq!(
        main.blocks
            .iter()
            .filter_map(|block| match &block.terminator {
                SemTerminator::Call { args, .. } => Some(args),
                _ => None,
            })
            .filter(|args| { args.len() == 1 && args[0].decision == BoundaryDecision::Borrow })
            .count(),
        4,
        "both originals and both aliases must remain available to borrowed calls"
    );
}

#[test]
fn discarded_owned_binding_reads_preserve_source() {
    let lowered = lower_source(
        r#"
        fn keep_text(value: string) {}
        fn keep_bytes(value: bytes) {}

        fn main() {
            let text = "text";
            text;
            keep_text(text);

            let data = b"data";
            data;
            keep_bytes(data);
        }
        "#,
    );
    assert!(
        matches!(
            lowered
                .statuses
                .iter()
                .find(|status| status.name == "main")
                .map(|status| &status.status),
            Some(SirLoweringStatus::Lowered)
        ),
        "discarding a binding read must not consume its owner: {:#?}",
        lowered.statuses
    );
    assert!(
        verify_module(&lowered.module).is_empty(),
        "discarded binding reads must produce verified SIR: {:#?}",
        verify_module(&lowered.module)
    );
}

#[test]
fn discarded_owned_block_tails_copy_and_preserve_source() {
    let lowered = lower_source(
        r#"
        fn keep_text(value: string) {}
        fn keep_bytes(value: bytes) {}

        fn main() {
            let text = "text";
            { text };
            keep_text(text);

            let data = b"data";
            { data };
            keep_bytes(data);
        }
        "#,
    );
    assert!(
        matches!(
            lowered
                .statuses
                .iter()
                .find(|status| status.name == "main")
                .map(|status| &status.status),
            Some(SirLoweringStatus::Lowered)
        ),
        "discarding a block result must not consume its source: {:#?}",
        lowered.statuses
    );
    assert!(
        verify_module(&lowered.module).is_empty(),
        "discarded block results must produce verified SIR: {:#?}",
        verify_module(&lowered.module)
    );
}

#[test]
fn owned_block_expressions_destroy_inner_locals_at_scope_exit() {
    let lowered = lower_source(
        r#"
        fn keep(value: string) {}

        fn main() {
            let result = {
                let scratch = "scratch";
                "result"
            };
            keep(result);

            var selected = "initial";
            if true {
                selected = {
                    let branch_scratch = "branch";
                    "left"
                };
            } else {
                selected = "right";
            }
            keep(selected);
        }
        "#,
    );
    assert!(
        matches!(
            lowered
                .statuses
                .iter()
                .find(|status| status.name == "main")
                .map(|status| &status.status),
            Some(SirLoweringStatus::Lowered)
        ),
        "block-local owners must not escape into their enclosing expression state: {:#?}",
        lowered.statuses
    );
    assert!(
        verify_module(&lowered.module).is_empty(),
        "scoped owned block expressions must produce verified SIR: {:#?}",
        verify_module(&lowered.module)
    );

    let main = lowered
        .module
        .functions
        .iter()
        .find(|function| lowered.module.defs.path(function.declaration) == "main")
        .expect("main must lower");
    for source in ["scratch", "branch"] {
        let literal = lowered
            .module
            .string_literals
            .iter()
            .find_map(|(id, value)| (value == source).then_some(*id))
            .expect("scratch literal must be interned");
        let owner = main
            .blocks
            .iter()
            .flat_map(hew_sir::SemBlock::operations)
            .find_map(|op| match op.kind {
                SemOpKind::ConstStr(id) if id == literal => {
                    op.results.first().map(|result| result.id)
                }
                _ => None,
            })
            .expect("scratch literal must have a checked producer");
        let place = main
            .blocks
            .iter()
            .flat_map(hew_sir::SemBlock::operations)
            .find_map(|op| match op.kind {
                SemOpKind::StoreInit { place, ref value }
                    if checked::source(main, value.value) == owner =>
                {
                    Some(place)
                }
                _ => None,
            })
            .expect("scratch must initialize local storage");
        assert!(
            main.blocks.iter().any(|block| block.ops.iter().any(|op| {
                matches!(
                    op.kind,
                    SemOpKind::EndLifetime { place: ended } if ended == place
                )
            })),
            "`{source}` must be destroyed in its defining lexical block"
        );
    }
}

#[test]
fn nested_owned_call_arguments_live_until_outer_call() {
    for main_body in ["pair(make(), make());", "pair(\"literal\", make());"] {
        let lowered = lower_source(&format!(
            r#"
            fn make() -> string {{ "made" }}
            fn pair(first: string, second: string) {{}}
            fn main() {{ {main_body} }}
            "#,
        ));
        assert!(
            ["make", "pair", "main"].into_iter().all(|name| matches!(
                lowered
                    .statuses
                    .iter()
                    .find(|status| status.name == name)
                    .map(|status| &status.status),
                Some(SirLoweringStatus::Lowered)
            )),
            "a later argument must not consume an earlier outer-call argument ({main_body}): {:#?}",
            lowered.statuses
        );
        assert!(
            verify_module(&lowered.module).is_empty(),
            "nested argument evaluation must produce verified SIR ({main_body}): {:#?}",
            verify_module(&lowered.module)
        );

        let main = lowered
            .module
            .functions
            .iter()
            .find(|function| lowered.module.defs.path(function.declaration) == "main")
            .expect("main must lower");
        assert!(main.blocks.iter().any(|block| matches!(
            &block.terminator,
            SemTerminator::Call { args, .. }
                if args.len() == 2
                    && args.iter().all(|argument| argument.decision == BoundaryDecision::Borrow)
        )));
    }
}

#[test]
fn owned_string_reassignment_loop_and_early_return_verify() {
    let lowered = lower_source(
        r#"
        fn choose(flag: bool, input: string) -> string {
            var selected = "fallback";
            if flag {
                selected = input;
            } else {
                selected = "other";
            }

            var keep = flag;
            while keep {
                selected = "loop";
                keep = false;
            }

            if flag {
                return selected;
            }
            return "tail";
        }

        fn main() {
            let chosen = choose(true, "input");
        }
        "#,
    );
    assert!(
        ["choose", "main"].into_iter().all(|name| matches!(
            lowered
                .statuses
                .iter()
                .find(|status| status.name == name)
                .map(|status| &status.status),
            Some(SirLoweringStatus::Lowered)
        )),
        "owned control-flow graph must lower: {:#?}",
        lowered.statuses
    );
    assert!(
        verify_module(&lowered.module).is_empty(),
        "owned control-flow SIR must verify: {:#?}",
        verify_module(&lowered.module)
    );
    let choose = lowered
        .module
        .functions
        .iter()
        .find(|function| lowered.module.defs.path(function.declaration) == "choose")
        .expect("choose must lower");
    let hew_sir::BindingTarget::Place(selected) = choose
        .bindings
        .iter()
        .find(|binding| binding.name == "selected")
        .unwrap()
        .target
    else {
        panic!("selected must have stable local storage")
    };
    assert_eq!(
        choose
            .blocks
            .iter()
            .flat_map(hew_sir::SemBlock::operations)
            .filter(
                |op| matches!(op.kind, SemOpKind::StoreAssign { place, .. } if place == selected)
            )
            .count(),
        3
    );
    assert!(
        !choose
            .blocks
            .iter()
            .filter(|block| !choose
                .blocks
                .iter()
                .any(|predecessor| matches!(&predecessor.terminator,
                SemTerminator::Materialize { normal, .. } if normal.target == block.id)))
            .flat_map(|block| &block.args)
            .any(|arg| arg.own == hew_sir::OwnKind::Owned),
        "lexical owners must not become loop or branch SSA arguments"
    );
    assert!(choose.blocks.iter().any(|block| matches!(
        &block.terminator,
        SemTerminator::Goto(edge) if edge.target.0 <= block.id.0
    )));
    assert!(
        choose
            .blocks
            .iter()
            .filter(|block| matches!(block.terminator, SemTerminator::Return { value: Some(_) }))
            .count()
            >= 2
    );
}

#[test]
fn checked_arithmetic_failure_creates_exact_fault_before_owner_cleanup() {
    let lowered = lower_source(
        r#"
        fn increment(value: i64) -> i64 {
            let live = "owned";
            return value + 1;
        }

        fn main() {
            let answer = increment(41);
        }
        "#,
    );
    let increment = lowered
        .module
        .functions
        .iter()
        .find(|function| lowered.module.defs.path(function.declaration) == "increment")
        .expect("increment must lower");
    let failures = increment
        .blocks
        .iter()
        .find_map(|block| match &block.terminator {
            SemTerminator::CheckedBinary { failures, .. } => Some(failures),
            _ => None,
        })
        .expect("integer addition must lower as checked arithmetic");
    assert_eq!(
        failures
            .iter()
            .map(|failure| failure.kind)
            .collect::<Vec<_>>(),
        [TrapKind::IntegerOverflow]
    );
    let failure_block = increment
        .blocks
        .iter()
        .find(|block| block.id == failures[0].edge.target)
        .expect("checked failure edge must target a block");
    let SemTerminator::CheckedRaiseFault { kind, cleanup } = &failure_block.terminator else {
        panic!("arithmetic failure must create its fault before cleanup");
    };
    assert_eq!(*kind, TrapKind::IntegerOverflow);
    let cleanup_blocks = cleanup_path(increment, cleanup.target);
    let hew_sir::BindingTarget::Place(live) = increment
        .bindings
        .iter()
        .find(|binding| binding.name == "live")
        .unwrap()
        .target
    else {
        panic!("live must name local storage")
    };
    assert!(cleanup_has_lifetime(&cleanup_blocks, live));
    assert!(cleanup_ends_with_resume(&cleanup_blocks));
    assert!(verify_module(&lowered.module).is_empty());

    let mut wrong_kind = lowered.module.clone();
    let failure = wrong_kind
        .functions
        .iter_mut()
        .flat_map(|function| &mut function.blocks)
        .find_map(|block| match &mut block.terminator {
            SemTerminator::CheckedBinary { failures, .. } => failures.first_mut(),
            _ => None,
        })
        .expect("mutated fixture must contain checked arithmetic");
    failure.kind = TrapKind::DivideByZero;
    assert!(
        !verify_module(&wrong_kind).is_empty(),
        "the verifier must reject a checked edge with the wrong failure kind"
    );

    let mut non_trapping = lowered.module.clone();
    let (function_index, failure_target) = non_trapping
        .functions
        .iter()
        .enumerate()
        .find_map(|(function_index, function)| {
            function.blocks.iter().find_map(|block| {
                let SemTerminator::CheckedBinary { failures, .. } = &block.terminator else {
                    return None;
                };
                Some((function_index, failures[0].edge.target))
            })
        })
        .expect("mutated fixture must contain a checked failure edge");
    non_trapping.functions[function_index].blocks[failure_target.0 as usize].terminator =
        SemTerminator::Goto(hew_sir::Edge {
            target: failure_target,
            args: Vec::new(),
        });
    assert!(
        !verify_module(&non_trapping).is_empty(),
        "the verifier must reject a checked failure edge that can loop instead of trapping"
    );
}

/// A direct variant stores its fields inline, so building one acquires no
/// managed storage and needs no checked boundary; an indirect variant boxes
/// its payload and keeps its `HeapExceeded` refusal edge.
#[test]
fn only_indirect_variant_construction_is_checked_materialization() {
    let lowered = lower_source(
        r#"
        indirect enum Chain {
            End;
            Link(i64, Chain);
        }
        fn leaf(value: i64) -> i64 fails string {
            if value < 0 {
                return error "negative";
            }
            value
        }
        fn outer(value: i64) -> i64 fails string {
            let inner = leaf(value)?;
            inner + 1
        }
        fn label(text: string) -> Option<string> {
            .Some(text)
        }
        fn chain(value: i64) -> Chain {
            Chain.Link(value, Chain.End)
        }
        fn main() {
            match outer(1) {
                .Ok(value) => println(value),
                .Err(text) => println(text),
            }
            match label("kept") {
                .Some(text) => println(text),
                .None => println("none"),
            }
            let _ = chain(1);
        }
        "#,
    );
    let module = &lowered.module;
    assert!(
        verify_module(module).is_empty(),
        "{:?}",
        verify_module(module)
    );
    let variant_builds = |name: &str| {
        let function = module
            .functions
            .iter()
            .find(|function| function.name.ends_with(name))
            .expect("lowered function");
        let mut checked = 0;
        let mut direct = 0;
        for block in &function.blocks {
            if let SemTerminator::Materialize { operation, .. } = &block.terminator {
                if matches!(operation.kind, SemOpKind::VariantMake { .. }) {
                    checked += 1;
                }
            }
            direct += block
                .ops
                .iter()
                .filter(|op| matches!(op.kind, SemOpKind::VariantMake { .. }))
                .count();
        }
        (checked, direct)
    };
    // `Ok(value)`, `Err(..)` and `Some(text)` move or copy nothing into new storage.
    assert_eq!(variant_builds("leaf").0, 0);
    assert_eq!(variant_builds("outer").0, 0);
    assert!(variant_builds("outer").1 >= 2);
    assert_eq!(variant_builds("label"), (0, 1));
    // Each indirect `Chain` value boxes its payload under a checked acquisition.
    assert_eq!(variant_builds("chain"), (2, 0));
}

#[test]
fn recursive_passing_reaches_only_the_parameters_that_escape() {
    let lowered = lower_source(
        r#"
        fn first(v: Vec<i64>, label: string, n: i64) -> Vec<i64> {
            second(v, label, n)
        }
        fn second(v: Vec<i64>, label: string, n: i64) -> Vec<i64> {
            if n == 0 { println(label.len()); return v; }
            first(v, label, n - 1)
        }
        fn main() { println(first([1], "hi", 3).len()); }
    "#,
    );
    assert!(verify_module(&lowered.module).is_empty());
    for name in ["first", "second"] {
        let header = lowered
            .module
            .callables
            .iter()
            .find(|c| lowered.module.defs.path(c.declaration) == name)
            .unwrap();
        assert_eq!(header.signature.params[0].passing, SemParamPassing::Consume);
        assert_eq!(header.signature.params[1].passing, SemParamPassing::Borrow);
    }
}

#[test]
fn borrowed_function_value_adapts_to_the_same_owning_direct_body() {
    let lowered = lower_source(
        r#"
        fn keep(value: string) -> string { value }
        fn main() {
            let f: fn(string) -> string = keep;
            println(f(keep("hi")));
        }
    "#,
    );
    let module = &lowered.module;
    assert!(
        verify_module(module).is_empty(),
        "{}",
        hew_sir::dump_sir(module)
    );
    let (entry, direct) = module
        .callables
        .iter()
        .find_map(|header| {
            if let hew_sir::CallableInstance::DirectBody { entry } = header.instance {
                Some((module.callable(entry).unwrap(), header))
            } else {
                None
            }
        })
        .unwrap();
    assert_eq!(entry.signature.params[0].passing, SemParamPassing::Borrow);
    assert_eq!(direct.signature.params[0].passing, SemParamPassing::Consume);
    assert_eq!(module.functions.iter().flat_map(|f| &f.blocks)
        .filter(|block| matches!(block.terminator, SemTerminator::Call { callee, .. } if callee == direct.id)).count(), 2);
}

#[test]
fn reading_a_mutable_parameter_does_not_create_a_private_owner() {
    let lowered = lower_source(
        r"
        fn size(var items: Vec<i64>) -> i64 { items.len() }
        fn main() { println(size([1, 2])); }
    ",
    );
    let module = &lowered.module;
    assert!(verify_module(module).is_empty());
    let size = module
        .functions
        .iter()
        .find(|f| module.defs.path(f.declaration) == "size")
        .unwrap();
    assert_eq!(size.params[0].own, hew_sir::OwnKind::Guaranteed);
    assert!(!size
        .blocks
        .iter()
        .flat_map(hew_sir::SemBlock::operations)
        .any(|op| matches!(op.kind, SemOpKind::CopyValue { .. })));
}

#[test]
fn a_scope_result_moves_its_own_local_and_copies_an_outer_one() {
    let lowered = lower_source(
        r#"
        fn own() -> string {
            let got = scope { let inner = "inner".repeat(2); inner };
            got
        }
        fn outer() -> string {
            let kept = "kept".repeat(2);
            let got = scope { kept };
            println(got.len());
            kept
        }
        fn recovered() -> string {
            let kept = "kept".repeat(2);
            let got = scope { "fresh".repeat(2) } handle failure { kept };
            println(got.len());
            kept
        }
        fn main() { println(own().len() + outer().len() + recovered().len()); }
        "#,
    );
    let diagnostics = verify_module(&lowered.module);
    assert!(diagnostics.is_empty(), "{diagnostics:#?}");
    for (name, expected) in [("own", 0), ("outer", 1), ("recovered", 1)] {
        let function = lowered
            .module
            .functions
            .iter()
            .find(|function| lowered.module.defs.path(function.declaration) == name)
            .unwrap();
        let copies = function
            .blocks
            .iter()
            .flat_map(hew_sir::SemBlock::operations)
            .filter(|op| matches!(op.kind, SemOpKind::LoadCopy { .. }))
            .count();
        assert_eq!(copies, expected, "{name}");
    }
}
