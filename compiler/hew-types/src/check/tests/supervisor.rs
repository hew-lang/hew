#[allow(
    clippy::wildcard_imports,
    reason = "submodules mirror the legacy check namespace during the split"
)]
pub(super) use super::*;

#[test]
fn crash_hook_tail_inherits_its_declared_crash_action_type() {
    let source = r#"
import std.failure.{CrashInfo, CrashAction};

actor Cache {
    receive fn poison() { panic("x"); }

    #[on(crash)]
    fn on_crash(info: CrashInfo) -> CrashAction { .Restart }
}

fn main() { let cache = spawn Cache; let _ = cache.poison(); }
"#;
    let parsed = hew_parser::parse(source);
    assert!(parsed.errors.is_empty(), "{:#?}", parsed.errors);
    let output = Checker::new(test_registry()).check_program(&parsed.program);
    assert!(output.errors.is_empty(), "{:#?}", output.errors);
}

#[test]
fn supervisor_backoff_requires_the_stdlib_policy_identity() {
    for value in ["100", "Backoff { initial: 100ms, maximum: 1s }"] {
        let output = check_source(&format!(
            "type Backoff {{ initial: duration; maximum: duration; }}\nactor Worker {{}}\nsupervisor Team {{ backoff: {value}; child worker: Worker; }}"
        ));
        assert!(
            output.errors.iter().any(|error| matches!(
                error.kind,
                TypeErrorKind::SupervisorError {
                    subkind: SupervisorErrorKind::BackoffType
                }
            )),
            "{:#?}",
            output.errors
        );
    }
}

#[test]
fn child_backoff_requires_the_stdlib_policy_identity() {
    for value in ["5s", "Backoff { initial: 100ms, maximum: 1s }"] {
        let output = check_source(&format!(
            "type Backoff {{ initial: duration; maximum: duration; }}\nactor Worker {{}}\nsupervisor Team {{ child worker: Worker restart: permanent backoff: {value}; }}"
        ));
        assert!(
            output.errors.iter().any(|error| matches!(
                error.kind,
                TypeErrorKind::SupervisorError {
                    subkind: SupervisorErrorKind::BackoffType
                }
            )),
            "{:#?}",
            output.errors
        );
    }
}

#[test]
fn temporary_child_refuses_a_backoff_clause() {
    let declared = |restart: &str| {
        check_source(&format!(
            "import std.restart;\nactor Worker {{}}\nsupervisor Team {{ child worker: Worker restart: {restart} backoff: restart.immediate(); }}"
        ))
    };
    let refused = |output: &TypeCheckOutput| {
        output.errors.iter().any(|error| {
            matches!(
                error.kind,
                TypeErrorKind::SupervisorError {
                    subkind: SupervisorErrorKind::TemporaryBackoff
                }
            )
        })
    };
    let temporary = declared("temporary");
    assert!(refused(&temporary), "{:#?}", temporary.errors);
    let transient = declared("transient");
    assert!(!refused(&transient), "{:#?}", transient.errors);
}

#[test]
fn nested_supervisor_remains_a_valid_child_target() {
    let output = check_source(
        "actor Worker {\n    receive fn ping() {}\n}\n\nsupervisor Inner {\n    child worker: Worker;\n}\n\nsupervisor Root {\n    child inner: Inner;\n}\n",
    );
    assert!(
        output.errors.is_empty(),
        "a nested supervisor is a supervisable child target: {:#?}",
        output.errors
    );
}

#[test]
fn supervisor_stop_clause_checks_a_configured_duration() {
    let output = check_source(
        "actor Worker { receive fn ping() {} }\n\
         supervisor Team(grace: duration) { child worker: Worker stop: grace; }",
    );
    assert!(output.errors.is_empty(), "{:#?}", output.errors);

    let invalid = check_source(
        "actor Worker { receive fn ping() {} }\n\
         supervisor Team { child worker: Worker stop: \"later\"; }",
    );
    assert!(
        invalid
            .errors
            .iter()
            .any(|error| matches!(error.kind, TypeErrorKind::Mismatch { .. })),
        "{:#?}",
        invalid.errors
    );
}

#[test]
fn generic_supervisor_infers_config_and_child_type_before_function_projection() {
    let output = check_source(
        r#"fn main() {
    let group = spawn Group { seed: "owned" };
    let value: Result<string, ActorError> = group.worker.get();
    stop(group); stopped(group);
}

actor Worker<T> {
    let value: T;
    receive fn get() -> T {
        value
    }
}

supervisor Group<T>(seed: T) {
    child worker: Worker { value: seed };
}
"#,
    );
    assert!(output.errors.is_empty(), "{:#?}", output.errors);
}

#[test]
fn generic_supervisor_rejects_wrong_child_argument_type() {
    let output = check_source(
        r"actor Worker<T> {
    let value: T;
    receive fn get() -> T {
        value
    }
}

supervisor Group<T>(seed: T) {
    child worker: Worker<i64> { value: seed };
}
",
    );
    assert!(
        output
            .errors
            .iter()
            .any(|error| matches!(error.kind, TypeErrorKind::Mismatch { .. })),
        "{:#?}",
        output.errors
    );
}

#[test]
fn generic_supervisor_rejects_non_send_type_argument_at_spawn() {
    let output = check_source(
        r"
        supervisor Group<T> {}
        fn main() { let _ = spawn Group<Rc<i64>>; }
    ",
    );
    assert!(
        output.errors.iter().any(
            |error| matches!(error.kind, TypeErrorKind::BoundsNotSatisfied)
                && error.message.contains("Send")
        ),
        "{:#?}",
        output.errors
    );
}

#[test]
fn generic_supervisor_checks_nested_send_bounds() {
    let output = check_source(
        r#"actor Worker<T> {
    let value: T;
    receive fn get() -> T {
        value
    }
}

supervisor Group<T>(seed: Vec<T>) {
    child worker: Worker<Vec<T>> { value: seed };
}

fn main() {
    let group = spawn Group { seed: ["owned"] };
    let values: Result<Vec<string>, ActorError> = group.worker.get();
    stop(group); stopped(group);
}
"#,
    );
    assert!(output.errors.is_empty(), "{:#?}", output.errors);
}

#[test]
fn supervisor_init_arg_scalar_config_field_admitted() {
    // Config field access must be typed before constructing the child.
    let output = check_source(
        r"type AppConfig {
    size: i64;
}

actor Cache {
    var stored: i64;
    init(capacity: i64) {
        stored = capacity;
    }
    receive fn noop() {}
}

supervisor App(config: AppConfig) {
    child cache: Cache { capacity: config.size };
}
",
    );

    assert!(output.errors.is_empty(), "{:#?}", output.errors);
}

#[test]
fn supervisor_init_arg_config_nonexistent_field_surfaces_error() {
    // Typing the init-arg expr against the config param surfaces a real
    // diagnostic for a missing config field, at the arg-expr span.
    let output = check_source(
        r"type AppConfig {
    size: i64;
}

actor Cache {
    var capacity: i64;
    init(capacity: i64) {
        capacity = capacity;
    }
    receive fn noop() {}
}

supervisor App(config: AppConfig) {
    child cache: Cache { capacity: config.nonexistent };
}
",
    );

    assert!(
        output
            .errors
            .iter()
            .any(|e| e.message.contains("nonexistent") && e.message.contains("AppConfig")),
        "reading a non-existent config field must surface a typed error naming \
         the field and the config struct; errors: {:#?}",
        output.errors
    );
}

#[test]
fn supervisor_init_arg_config_field_type_mismatch_surfaces_error() {
    // A config field whose type does not match the actor init param surfaces a
    // type-mismatch diagnostic (the actor expects i64; the config field is
    // bool). The init-arg-expr typing is what makes this catchable.
    let output = check_source(
        r"type AppConfig {
    flag: bool;
}

actor Cache {
    var capacity: i64;
    init(capacity: i64) {
        capacity = capacity;
    }
    receive fn noop() {}
}

supervisor App(config: AppConfig) {
    child cache: Cache { capacity: config.flag };
}
",
    );

    // The arg expr types cleanly to bool; the mismatch against the i64 param is
    // reported by the spawn/constructor arg check. Either a Mismatch error or
    // a constructor-arg diagnostic is acceptable — assert at least one error
    // mentions the type clash so a silent accept fails the test.
    assert!(
        !output.errors.is_empty(),
        "a config field whose type mismatches the actor init param must produce \
         at least one diagnostic; errors: {:#?}",
        output.errors
    );
}

#[test]
fn supervisor_set_sizes_enforce_count_and_max() {
    for (sizes, valid) in [
        ("{} count: 1025", true),
        ("{} count: 2147483647", true),
        ("{} count: 2147483648", false),
        ("{} count: 0", true),
        ("{} count: 0 max: 0", true),
        ("{} count: 1 max: 0", false),
        ("{} count: -1", false),
        ("{} count: 2 max: 1", false),
        ("{} max: 2147483647 count: 2147483647", true),
        ("max: 2147483648", false),
        ("max: 0", true),
        ("max: -1", false),
    ] {
        let output = check_source(&format!(
            "actor Worker {{}} supervisor App {{ children workers: Worker {sizes}; }}"
        ));
        assert_eq!(
            output.errors.is_empty(),
            valid,
            "{sizes}: {:?}",
            output.errors
        );
    }
}

#[test]
fn supervisor_set_rejects_affine_keys_only_for_replay() {
    for (restart, valid) in [
        ("", true),
        ("restart: temporary", true),
        ("restart: permanent", false),
        ("restart: transient", false),
    ] {
        for field in ["let token: Guard;", "init(token: Guard) {}"] {
            let output = check_source(&format!(
                "
                #[resource] type Guard {{ id: i64; }}
                impl Guard {{ fn close(consume self) {{}} }}
                actor Worker {{ {field} }}
                supervisor App {{ children workers: Worker {restart}; }}"
            ));
            assert_eq!(
                output.errors.is_empty(),
                valid,
                "{restart}: {:?}",
                output.errors
            );
            if !valid {
                assert!(output
                    .errors
                    .iter()
                    .any(|error| error.kind.as_kind_str() == "E_SUPERVISOR_SET_AFFINE_KEY"));
            }
        }
    }
}

#[test]
fn supervisor_children_are_local_and_not_indexable() {
    for ty in [
        "Children<i64>",
        "Children<App>",
        "Children",
        "StartKeys<i64>",
    ] {
        let output = check_source(&format!(
            "actor Worker {{}} supervisor App {{ children workers: Worker; }}
            fn inspect(value: {ty}) {{}}"
        ));
        assert!(!output.errors.is_empty(), "{ty}");
    }
    for operation in [
        "s.workers[0]",
        "s.workers.get(0)",
        "restarted(s.workers)",
        "stopped(s.workers)",
        "stop(s.workers)",
        "terminate(s.workers)",
        "link(s.workers)",
    ] {
        let output = check_source(&format!(
            "actor Worker {{}} supervisor App {{ children workers: Worker; }}
            fn inspect(s: App) {{ let _ = {operation}; }}"
        ));
        assert!(!output.errors.is_empty(), "{operation}");
    }
    let output =
        check_source("actor Worker {} #[wire] type MessageBody { workers: Children<Worker> @1; }");
    assert!(
        output
            .errors
            .iter()
            .any(|error| error.message.contains("E_NOT_SERIALIZABLE")),
        "{:?}",
        output.errors
    );
}

#[test]
fn supervisor_children_wiring_binds_the_exact_set_and_member_keys() {
    let output = check_source(
        r#"actor Worker<T> { let id: T; }
        actor Consumer { init(workers: Children<Worker<i64>>, label: string) {} }
        supervisor App {
            child first: Consumer { label: "primary" } wired_to: { workers };
            children others: Consumer wired_to: { workers };
            children workers: Worker<i64>;
        }
        fn inspect(s: App) {
            let _ = spawn s.others { label: "extra" };
            let _ = spawn s.workers { id: 1 };
        }"#,
    );
    assert!(output.errors.is_empty(), "{:?}", output.errors);
}

#[test]
fn supervisor_children_refused_keys_are_consumed_by_retry() {
    let output = check_source(
        r"actor Job {}
        supervisor App { children jobs: Job; }
        fn inspect(s: App) {
            let result = spawn s.jobs {};
            match result {
                .Err(.Stopping(.Some(keys))) => {
                    let _ = keys.retry();
                    let _ = keys.retry();
                }
                _ => {}
            }
        }",
    );
    assert!(
        output
            .errors
            .iter()
            .any(|error| error.message.contains("moved") || error.message.contains("consumed")),
        "{:?}",
        output.errors
    );
}

#[test]
fn supervisor_set_count_checks_evaluated_constants() {
    let check_count = |count: &str| {
        check_source(&format!(
            "actor Worker {{}}
             supervisor App {{
                 strategy: one_for_all;
                 children workers: Worker {{}} count: {count};
             }}
             const NEGATIVE: i64 = -1;
             const OFFSET: i64 = TWO - 3;
             const TWO: _ = 2;
             const PENDING: _ = (-1, Option.None);
             fn takes(value: Option<i64>) {{}}
             fn main() {{ takes(PENDING.1); }}"
        ))
    };
    let literal = check_count("-1");
    let constant = check_count("NEGATIVE");
    assert_eq!(literal.errors.len(), 1, "{:#?}", literal.errors);
    assert_eq!(constant.errors.len(), 1, "{:#?}", constant.errors);
    assert_eq!(
        constant.errors[0].kind,
        TypeErrorKind::SupervisorError {
            subkind: SupervisorErrorKind::SetSizeRange,
        }
    );
    assert_eq!(constant.errors[0].kind, literal.errors[0].kind);
    assert_eq!(constant.errors[0].message, literal.errors[0].message);
    let computed = check_count("OFFSET");
    assert_eq!(computed.errors.len(), 1, "{:#?}", computed.errors);
    assert_eq!(computed.errors[0].message, literal.errors[0].message);
    let deferred = check_count("PENDING.0");
    assert_eq!(deferred.errors.len(), 1, "{:#?}", deferred.errors);
    assert_eq!(deferred.errors[0].message, literal.errors[0].message);
    let positive = check_count("TWO");
    assert!(positive.errors.is_empty(), "{:#?}", positive.errors);
}

#[test]
fn supervisor_set_count_negative_literal_is_rejected() {
    let output = check_source(
        r"actor Worker {
    receive fn ping() {}
}

supervisor App {
    strategy: one_for_all;
    children workers: Worker {} count: -3;
}
",
    );
    assert!(
        output
            .errors
            .iter()
            .any(|e| e.message.contains("E_SUPERVISOR_SET_SIZE_RANGE")),
        "a negative `count:` set must be rejected; errors: {:#?}",
        output.errors
    );
}

#[test]
fn supervisor_set_count_positive_literal_is_accepted() {
    let output = check_source(
        r"actor Worker {
    receive fn ping() {}
}

supervisor App {
    strategy: one_for_all;
    children workers: Worker {} count: 5;
}
",
    );
    assert!(
        !output
            .errors
            .iter()
            .any(|e| e.message.contains("E_SUPERVISOR_SET_SIZE")),
        "a positive `count:` set must be accepted; errors: {:#?}",
        output.errors
    );
}

#[test]
fn supervisor_set_count_string_literal_is_rejected() {
    let output = check_source(
        r#"actor Worker {
    receive fn ping() {}
}

supervisor App {
    strategy: one_for_all;
    children workers: Worker {} count: "five";
}
"#,
    );
    assert!(
        output
            .errors
            .iter()
            .any(|e| e.message.contains("E_SUPERVISOR_SET_SIZE_TYPE")),
        "a non-integer `count:` must be rejected; errors: {:#?}",
        output.errors
    );
}

#[test]
fn supervisor_set_count_dynamic_config_is_accepted() {
    let output = check_source(
        r"type AppConfig {
    workers: i64;
}

actor Worker {
    receive fn ping() {}
}

supervisor App(config: AppConfig) {
    strategy: one_for_all;
    children workers: Worker {} count: config.workers;
}
",
    );
    assert!(
        !output
            .errors
            .iter()
            .any(|e| e.message.contains("E_SUPERVISOR_SET_SIZE")),
        "a dynamic config-derived `count:` must be accepted; errors: {:#?}",
        output.errors
    );
}

#[test]
fn supervisor_wired_cycle_reports_distinct_kind() {
    let output = check_source(
        r"actor ActorA {
    init(dep: ActorB) {}
    receive fn ping() {}
}

actor ActorB {
    init(dep: ActorA) {}
    receive fn ping() {}
}

supervisor CycleApp {
    strategy: one_for_one;

    child a: ActorA wired_to: { dep: b };
    child b: ActorB wired_to: { dep: a };
}
",
    );

    let err = output
        .errors
        .iter()
        .find(|e| e.message.contains("E_SUPERVISOR_WIRED_CYCLE"))
        .expect("wired_to cycle a->b->a must emit E_SUPERVISOR_WIRED_CYCLE");
    assert_eq!(
        err.kind,
        TypeErrorKind::SupervisorError {
            subkind: SupervisorErrorKind::WiredCycle,
        }
    );
    assert_eq!(err.kind.as_kind_str(), "E_SUPERVISOR_WIRED_CYCLE");
}

#[test]
fn supervisor_wiring_binds_forward_generic_init_arguments_and_defaults() {
    let output = check_source(
        r#"
actor Ledger<T> { let value: T; receive fn get() -> T { value } }
actor Checkout<T> {
    let ledger: Ledger<T>;
    let label: string = "default";
    init(backend: Ledger<T>, count: i64) { self.ledger = backend; }
    receive fn ping() {}
}
supervisor Shop<T>(seed: T) {
    child checkout: Checkout<T> { count: 7 } wired_to: { backend: ledger };
    child ledger: Ledger<T> { value: seed };
}
"#,
    );
    assert!(output.errors.is_empty(), "{:#?}", output.errors);
    assert!(output
        .supervisor_startup_order
        .values()
        .any(|order| order == &[1, 0]));
    assert!(output
        .supervisor_wiring
        .values()
        .any(|bindings| bindings == &[("backend".to_string(), 1)]));
}

#[test]
fn supervisor_wiring_rejects_full_generic_mismatch_and_argument_collision() {
    for declaration in [
        "child checkout: Checkout<string> wired_to: { backend: ledger }; child ledger: Ledger<i64> { value: 1 };",
        "child ledger: Ledger<i64> { value: 1 }; child checkout: Checkout<i64> { backend: seed } wired_to: { backend: ledger };",
    ] {
        let source = format!(r"
actor Ledger<T> {{ let value: T; receive fn get() -> T {{ value }} }}
actor Checkout<T> {{ init(backend: Ledger<T>) {{}} receive fn ping() {{}} }}
supervisor Shop(seed: Ledger<i64>) {{ {declaration} }}
");
        let output = check_source(&source);
        assert!(!output.errors.is_empty(), "accepted invalid wiring: {source}");
        assert!(output.errors.iter().any(|error| matches!(error.kind, TypeErrorKind::SpawnArgDuplicate | TypeErrorKind::SupervisorError { subkind: SupervisorErrorKind::WiredToTypeMismatch })), "{:#?}", output.errors);
    }
}

#[test]
fn supervisor_wiring_follows_the_spawn_rules_for_fields() {
    let check = |supervisor: &str| {
        check_source(&format!(
            r"
actor Db {{ receive fn get() -> i64 {{ 1 }} }}
actor Other {{ receive fn get() -> i64 {{ 1 }} }}
actor Store {{ let db: Db; receive fn get() -> i64 {{ 1 }} }}
actor Late {{ let db: Db; init(source: Db) {{ self.db = source; }} }}
{supervisor}
"
        ))
    };
    let mismatch = TypeErrorKind::SupervisorError {
        subkind: SupervisorErrorKind::WiredToTypeMismatch,
    };
    for accepted in [
        "supervisor App { child store: Store wired_to: { db }; child db: Db; }",
        "supervisor App { child db: Db; children stores: Store wired_to: { db }; }",
    ] {
        let output = check(accepted);
        assert!(output.errors.is_empty(), "{accepted}: {:#?}", output.errors);
    }
    for (refused, expected) in [
        ("supervisor App { child o: Other; child store: Store wired_to: { db: o }; }", &mismatch),
        ("supervisor App { child o: Other; children stores: Store wired_to: { db: o }; }", &mismatch),
        ("supervisor App { child db: Db; child store: Store wired_to: { source: db }; }", &mismatch),
        ("supervisor App { child db: Db; children stores: Store wired_to: { source: db }; }", &mismatch),
        ("supervisor App(d: Db) { child db: Db; child store: Store { db: d } wired_to: { db }; }", &TypeErrorKind::SpawnArgDuplicate),
        ("supervisor App { child db: Db; child late: Late wired_to: { db, source: db }; }", &TypeErrorKind::ActorFieldDeferred),
    ] {
        let output = check(refused);
        assert!(
            output.errors.iter().any(|error| error.kind == *expected),
            "{refused}: {:#?}",
            output.errors
        );
    }
}

#[test]
fn supervisor_wiring_does_not_capture_source_configuration_names() {
    let output = check_source(
        r"
actor Ledger<T> { let value: T; receive fn get() -> T { value } }
actor Checkout<T> { let count: i64; init(backend: Ledger<T>) {} receive fn ping() {} }
supervisor Shop<T>(__hew_wired_0_1: i64, seed: T) {
    child checkout: Checkout<T> { count: __hew_wired_0_1 } wired_to: { backend: ledger };
    child ledger: Ledger<T> { value: seed };
}
",
    );
    assert!(output.errors.is_empty(), "{:#?}", output.errors);
}

#[test]
fn private_supervisor_in_directory_module_uses_peer_file_import_before_function_projection() {
    let workers_path = std::path::PathBuf::from("workers.hew");
    let first_peer = std::path::PathBuf::from("consumer/api.hew");
    let second_peer = std::path::PathBuf::from("consumer/sup.hew");
    let workers =
        hew_parser::parse("pub actor PeerWorker {\n    receive fn ping() -> i64 { 1 }\n}\n");
    assert!(workers.errors.is_empty(), "{:?}", workers.errors);
    let first =
        hew_parser::parse("pub fn use_sup(s: Sup) -> i64 {\n    let w = s.worker;\n    1\n}\n");
    assert!(first.errors.is_empty(), "{:?}", first.errors);
    let mut second = hew_parser::parse(
        "import workers.{PeerWorker};\n\nsupervisor Sup {\n    strategy: one_for_one;\n    child worker: PeerWorker;\n}\n",
    );
    assert!(second.errors.is_empty(), "{:?}", second.errors);
    let import = second
        .program
        .items
        .iter_mut()
        .find_map(|(item, _)| match item {
            Item::Import(import) => Some(import),
            _ => None,
        })
        .expect("peer import");
    import.resolved_items = Some(workers.program.items.clone().into());
    import.resolved_item_source_paths =
        std::iter::repeat_n(workers_path.clone(), workers.program.items.len()).collect();
    import.resolved_source_paths = vec![workers_path.clone()];

    let root_id = ModulePath::root();
    let workers_id = ModulePath::new(["workers"]);
    let consumer_id = ModulePath::new(["consumer"]);
    let mut consumer_items = first.program.items;
    let first_count = consumer_items.len();
    consumer_items.extend(second.program.items);
    let mut graph = ModuleGraph::new(root_id.clone());
    graph
        .add_module(Module {
            id: workers_id.clone(),
            items: workers.program.items.into(),
            imports: vec![],
            source_paths: vec![workers_path],
            doc: None,
        })
        .expect("workers module");
    graph
        .add_module(Module {
            id: consumer_id.clone(),
            items: consumer_items.into(),
            imports: vec![hew_parser::module::ModuleImport {
                target: workers_id.clone(),
                spec: Some(ImportSpec::Names(vec![ImportName {
                    name: Ident::new("PeerWorker"),
                    alias: None,
                }])),
                span: 0..29,
            }],
            source_paths: vec![first_peer.clone(), second_peer.clone()],
            doc: None,
        })
        .expect("consumer module");
    graph
        .add_module(Module {
            id: root_id.clone(),
            items: vec![].into(),
            imports: vec![],
            source_paths: vec!["main.hew".into()],
            doc: None,
        })
        .expect("root module");
    graph.item_sources.insert(
        "consumer".to_string(),
        std::iter::repeat_n(first_peer, first_count)
            .chain(std::iter::repeat_n(
                second_peer,
                graph.modules[&consumer_id].items.len() - first_count,
            ))
            .collect(),
    );
    graph.topo_order = vec![workers_id, consumer_id, root_id];

    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let output = checker.check_program(&Program {
        expansions: hew_parser::macro_syntax::ExpansionMap::default(),
        items: vec![],
        module_graph: Some(graph),
        module_doc: None,
    });
    assert!(
        output.errors.is_empty(),
        "private supervisor in directory module must resolve peer-file import before api projection: {:#?}",
        output.errors
    );
}

#[test]
fn supervisor_rejects_unimported_bare_child_when_root_has_same_named_actor() {
    let sup_mod = hew_parser::parse(
        "pub supervisor RootSup {\n    strategy: one_for_one;\n    child worker: Worker;\n}\n",
    );
    assert!(sup_mod.errors.is_empty(), "{:?}", sup_mod.errors);
    let root =
        hew_parser::parse("actor Worker {\n    receive fn ping() -> i64 { 1 }\n}\nfn main() {}\n");
    assert!(root.errors.is_empty(), "{:?}", root.errors);

    let root_id = ModulePath::root();
    let sup_id = ModulePath::new(["sup_mod"]);
    let mut graph = ModuleGraph::new(root_id.clone());
    graph
        .add_module(Module {
            id: sup_id.clone(),
            items: sup_mod.program.items.into(),
            imports: vec![],
            source_paths: vec![],
            doc: None,
        })
        .expect("sup module");
    graph
        .add_module(Module {
            id: root_id.clone(),
            items: root.program.items.into(),
            imports: vec![],
            source_paths: vec![],
            doc: None,
        })
        .expect("root module");
    graph.topo_order = vec![sup_id, root_id];

    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let output = checker.check_program(&Program {
        expansions: hew_parser::macro_syntax::ExpansionMap::default(),
        items: vec![],
        module_graph: Some(graph),
        module_doc: None,
    });
    assert!(
        output.errors.iter().any(|e| matches!(
            e.kind,
            TypeErrorKind::SupervisorError {
                subkind: SupervisorErrorKind::UnknownChildActor
            }
        )),
        "unimported bare child `Worker` must fail as UnknownChildActor instead of binding root `Worker`: {:#?}",
        output.errors
    );
}

#[test]
fn supervisor_rejects_private_child_actor_across_module_boundary() {
    let secret_mod = hew_parser::parse("actor HiddenWorker {\n    receive fn ping() {}\n}\n");
    assert!(secret_mod.errors.is_empty(), "{:?}", secret_mod.errors);
    let mut root = hew_parser::parse(
        "import secret_mod;\n\nsupervisor Root {\n    strategy: one_for_one;\n    child h: secret_mod.HiddenWorker;\n}\n",
    );
    assert!(root.errors.is_empty(), "{:?}", root.errors);
    for (item, _) in &mut root.program.items {
        if let Item::Import(import) = item {
            if import.path.to_string() == "secret_mod" {
                import.resolved_items = Some(secret_mod.program.items.clone().into());
            }
        }
    }

    let root_id = ModulePath::root();
    let secret_id = ModulePath::new(["secret_mod"]);
    let mut graph = ModuleGraph::new(root_id.clone());
    graph
        .add_module(Module {
            id: secret_id.clone(),
            items: secret_mod.program.items.into(),
            imports: vec![],
            source_paths: vec![],
            doc: None,
        })
        .expect("secret module");
    graph
        .add_module(Module {
            id: root_id.clone(),
            items: root.program.items.clone().into(),
            imports: vec![hew_parser::module::ModuleImport {
                target: secret_id.clone(),
                spec: None,
                span: 0..18,
            }],
            source_paths: vec![],
            doc: None,
        })
        .expect("root module");
    graph.topo_order = vec![secret_id, root_id];

    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let output = checker.check_program(&Program {
        expansions: hew_parser::macro_syntax::ExpansionMap::default(),
        items: root.program.items,
        module_graph: Some(graph),
        module_doc: None,
    });
    assert!(
        output
            .errors
            .iter()
            .any(|e| matches!(e.kind, TypeErrorKind::VisibilityViolationPrivate { .. })),
        "private child actor across module boundary must emit VisibilityViolationPrivate: {:#?}",
        output.errors
    );
    assert!(
        output.errors.iter().any(|e| matches!(
            e.kind,
            TypeErrorKind::SupervisorError {
                subkind: SupervisorErrorKind::UnknownChildActor
            }
        )),
        "private child actor must not resolve cleanly: {:#?}",
        output.errors
    );
}

#[test]
fn supervisor_intensity_requires_positive_duration_and_nonnegative_budget() {
    for bad_window in ["0s", "2ms - 2ms", "-1ns"] {
        let output = check_source(&format!(
            "actor Worker {{ receive fn ping() -> i64 {{ 1 }} }}\n\
             supervisor Pool {{\n\
                 strategy: one_for_one;\n\
                 intensity: 3 within {bad_window};\n\
                 child w: Worker;\n\
             }}\n\
             fn main() {{ let _s = spawn Pool; }}\n"
        ));
        assert!(
            output.errors.iter().any(|e| matches!(
                e.kind,
                TypeErrorKind::SupervisorError {
                    subkind: SupervisorErrorKind::IntensityWindow
                }
            )),
            "window `{bad_window}` must emit SupervisorIntensityWindow: {:#?}",
            output.errors
        );
    }

    let negative_restarts = check_source(
        "actor Worker {}\n\
         supervisor Pool {\n\
             intensity: 1 - 2 within 5s;\n\
             child w: Worker;\n\
         }\n",
    );
    assert!(
        negative_restarts.errors.iter().any(|e| matches!(
            e.kind,
            TypeErrorKind::SupervisorError {
                subkind: SupervisorErrorKind::IntensityRestarts
            }
        )),
        "out-of-range restarts must emit SupervisorIntensityRestarts: {:#?}",
        negative_restarts.errors
    );
}

#[test]
fn supervisor_restart_budget_folds_independent_limits() {
    let output = check_source(
        "const BASE: i64 = 3;
         const SLICE: duration = 500us;
         actor Worker {}
         supervisor Defaulted { child w: Worker; }
         supervisor Explicit { intensity: BASE + 1 within 2 * SLICE; child w: Worker; }
         supervisor Dynamic(n: i64, grace: duration) { intensity: n + 1 within 2 * grace; child w: Worker stop: 2 * grace; }
         supervisor Mixed(grace: duration) { intensity: 5000000000 within grace; child w: Worker; }
         supervisor Large { intensity: 0 within 5000000000s; child w: Worker; }",
    );
    assert!(output.errors.is_empty(), "{:#?}", output.errors);
    for (name, max_restarts, window_ns) in [
        ("Defaulted", Some(10), Some(5_000_000_000)),
        ("Explicit", Some(4), Some(1_000_000)),
        ("Dynamic", None, None),
        ("Mixed", Some(5_000_000_000), None),
        ("Large", Some(0), Some(5_000_000_000_000_000_000)),
    ] {
        let expected = SupervisorRestartBudget {
            max_restarts,
            window_ns,
        };
        let def = output
            .defs
            .lookup_path(name)
            .unwrap_or_else(|| panic!("expected declaration for `{name}`"));
        assert_eq!(
            output.supervisor_restart_budgets.get(&def),
            Some(&expected),
            "budget mismatch for `{name}`"
        );
    }
}

#[test]
fn supervisor_set_of_supervisors_rejected() {
    let output = check_source(
        "actor Worker { receive fn ping() -> i64 { 1 } }\n\
         supervisor Inner {\n\
             child w: Worker;\n\
         }\n\
         supervisor Outer {\n\
             strategy: one_for_all;\n\
             children p: Inner;\n\
         }\n\
         fn main() { let _s = spawn Outer; }\n",
    );
    assert!(
        output.errors.iter().any(|e| matches!(
            e.kind,
            TypeErrorKind::SupervisorError {
                subkind: SupervisorErrorKind::SetOfSupervisors
            }
        ) && e.kind.as_kind_str()
            == "E_SUPERVISOR_SET_OF_SUPERVISORS"),
        "set of supervisors must emit SupervisorSetOfSupervisors: {:#?}",
        output.errors
    );
}

#[test]
fn supervisor_self_supervision_rejected_without_duplicate_cycle() {
    for source in [
        "actor Worker { receive fn ping() -> i64 { 1 } }\n\
         supervisor Loop {\n\
             child w: Worker;\n\
             child me: Loop;\n\
         }\n\
         fn main() { let _s = spawn Loop; }\n",
        "actor Worker {}\n\
         supervisor Box<T> {\n\
             child w: Worker;\n\
             child inner: Box<i64>;\n\
         }\n",
    ] {
        let output = check_source(source);
        assert!(
            output.errors.iter().any(|e| matches!(
                e.kind,
                TypeErrorKind::SupervisorError {
                    subkind: SupervisorErrorKind::SelfSupervision
                }
            ) && e.kind.as_kind_str()
                == "E_SUPERVISOR_SELF_SUPERVISION"),
            "self-supervision must emit SupervisorSelfSupervision: {:#?}",
            output.errors
        );
        assert!(
            !output.errors.iter().any(|e| matches!(
                e.kind,
                TypeErrorKind::SupervisorError {
                    subkind: SupervisorErrorKind::SupervisionCycle
                }
            )),
            "self-supervision must not also emit SupervisionCycle: {:#?}",
            output.errors
        );
    }
}

#[test]
fn supervisor_mutual_and_generic_cycles_rejected_while_diamond_dag_accepted() {
    for cyclic in [
        "actor Worker { receive fn ping() -> i64 { 1 } }\n\
         supervisor A { child w: Worker; child b: B; }\n\
         supervisor B { child a: A; }\n\
         fn main() { let _s = spawn A; }\n",
        "actor Worker {}\n\
         supervisor A { child b: B; }\n\
         supervisor B { child c: C; }\n\
         supervisor C { child a: A; }\n",
        "actor Worker {}\n\
         supervisor A<T> { child b: B<T>; }\n\
         supervisor B<T> { child a: A<i64>; }\n",
    ] {
        let output = check_source(cyclic);
        assert!(
            output.errors.iter().any(|e| matches!(
                e.kind,
                TypeErrorKind::SupervisorError {
                    subkind: SupervisorErrorKind::SupervisionCycle
                }
            ) && e.kind.as_kind_str() == "E_SUPERVISOR_CYCLE"),
            "cyclic supervisors must emit SupervisorCycle: {:#?}",
            output.errors
        );
    }

    let diamond = check_source(
        "actor Worker {}\n\
         supervisor Leaf { child w: Worker; }\n\
         supervisor Left { child leaf: Leaf; }\n\
         supervisor Right { child leaf: Leaf; }\n\
         supervisor Root { child left: Left; child right: Right; }\n",
    );
    assert!(
        diamond.errors.is_empty(),
        "acyclic diamond supervisor graph must be accepted: {:#?}",
        diamond.errors
    );
}

#[test]
fn supervisor_cross_module_cycle_rejected_by_declaration_identity() {
    let mut mod_a =
        hew_parser::parse("import mod_b;\npub supervisor Alpha {\n    child b: mod_b.Beta;\n}\n");
    assert!(mod_a.errors.is_empty(), "{:#?}", mod_a.errors);
    let mut mod_b =
        hew_parser::parse("import mod_a;\npub supervisor Beta {\n    child a: mod_a.Alpha;\n}\n");
    assert!(mod_b.errors.is_empty(), "{:#?}", mod_b.errors);
    let mut root = hew_parser::parse("import mod_a;\nfn main() { let _s = spawn mod_a.Alpha; }\n");
    assert!(root.errors.is_empty(), "{:#?}", root.errors);

    let alpha_items_snapshot = mod_a.program.items.clone();
    let beta_items_snapshot = mod_b.program.items.clone();
    for (item, _) in &mut mod_a.program.items {
        if let Item::Import(import) = item {
            if import.path.to_string() == "mod_b" {
                import.resolved_items = Some(beta_items_snapshot.clone().into());
            }
        }
    }
    for (item, _) in &mut mod_b.program.items {
        if let Item::Import(import) = item {
            if import.path.to_string() == "mod_a" {
                import.resolved_items = Some(alpha_items_snapshot.clone().into());
            }
        }
    }
    for (item, _) in &mut root.program.items {
        if let Item::Import(import) = item {
            if import.path.to_string() == "mod_a" {
                import.resolved_items = Some(mod_a.program.items.clone().into());
            }
        }
    }

    let root_id = ModulePath::root();
    let a_id = ModulePath::new(["mod_a"]);
    let b_id = ModulePath::new(["mod_b"]);
    let mut graph = ModuleGraph::new(root_id.clone());
    graph
        .add_module(Module {
            id: a_id.clone(),
            items: mod_a.program.items.into(),
            imports: vec![hew_parser::module::ModuleImport {
                target: b_id.clone(),
                spec: None,
                span: 0..13,
            }],
            source_paths: vec![],
            doc: None,
        })
        .expect("mod_a");
    graph
        .add_module(Module {
            id: b_id.clone(),
            items: mod_b.program.items.into(),
            imports: vec![hew_parser::module::ModuleImport {
                target: a_id.clone(),
                spec: None,
                span: 0..13,
            }],
            source_paths: vec![],
            doc: None,
        })
        .expect("mod_b");
    graph
        .add_module(Module {
            id: root_id.clone(),
            items: root.program.items.clone().into(),
            imports: vec![hew_parser::module::ModuleImport {
                target: a_id.clone(),
                spec: None,
                span: 0..13,
            }],
            source_paths: vec![],
            doc: None,
        })
        .expect("root");
    graph.topo_order = vec![a_id, b_id, root_id];

    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let output = checker.check_program(&Program {
        expansions: hew_parser::macro_syntax::ExpansionMap::default(),
        items: root.program.items,
        module_graph: Some(graph),
        module_doc: None,
    });
    assert!(
        output.errors.iter().any(|e| matches!(
            e.kind,
            TypeErrorKind::SupervisorError {
                subkind: SupervisorErrorKind::SupervisionCycle
            }
        )),
        "cross-module supervision cycle must emit SupervisorCycle: {:#?}",
        output.errors
    );
}

mod supervisor_cycle_proptests {
    use std::fmt::Write as _;

    use super::*;
    use proptest::prelude::*;

    fn random_supervisor_graph() -> impl Strategy<Value = (usize, Vec<(usize, usize)>)> {
        (1usize..=7).prop_flat_map(|n| {
            let edge = (0..n, 0..n);
            (Just(n), prop::collection::vec(edge, 0..=(n * 2)))
        })
    }

    fn graph_has_cycle(n: usize, edges: &[(usize, usize)]) -> bool {
        let mut reach = vec![vec![false; n]; n];
        for &(u, v) in edges {
            reach[u][v] = true;
        }
        for k in 0..n {
            let pivot_row = reach[k].clone();
            for row in &mut reach {
                if !row[k] {
                    continue;
                }
                for (dst, &via_k) in row.iter_mut().zip(&pivot_row) {
                    if via_k {
                        *dst = true;
                    }
                }
            }
        }
        (0..n).any(|i| reach[i][i])
    }

    proptest! {
        #![proptest_config(ProptestConfig::with_cases(64))]

        #[test]
        fn supervisor_graph_cycle_refusal_matches_reference(
            (n, edges) in random_supervisor_graph()
        ) {
            let mut per_node: Vec<Vec<usize>> = vec![Vec::new(); n];
            for &(u, v) in &edges {
                per_node[u].push(v);
            }
            let mut source = String::from("actor Worker {}\n");
            for (u, targets) in per_node.iter().enumerate() {
                let _ = writeln!(source, "supervisor S{u} {{\n    child w: Worker;");
                for (idx, &v) in targets.iter().enumerate() {
                    let _ = writeln!(source, "    child c{idx}: S{v};");
                }
                source.push_str("}\n");
            }
            let output = check_source(&source);
            let has_self_loop = edges.iter().any(|&(u, v)| u == v);
            let non_self_edges: Vec<(usize, usize)> =
                edges.iter().copied().filter(|&(u, v)| u != v).collect();
            let has_multi_cycle = graph_has_cycle(n, &non_self_edges);
            let has_any_cycle = graph_has_cycle(n, &edges);

            let emitted_self = output.errors.iter().any(|e| matches!(
                e.kind,
                TypeErrorKind::SupervisorError {
                    subkind: SupervisorErrorKind::SelfSupervision
                }
            ));
            let emitted_cycle = output.errors.iter().any(|e| matches!(
                e.kind,
                TypeErrorKind::SupervisorError {
                    subkind: SupervisorErrorKind::SupervisionCycle
                }
            ));

            prop_assert_eq!(
                emitted_self,
                has_self_loop,
                "self-supervision mismatch:\n{}\n{:#?}",
                source,
                output.errors
            );
            prop_assert_eq!(
                emitted_cycle,
                has_multi_cycle,
                "multi-node cycle mismatch:\n{}\n{:#?}",
                source,
                output.errors
            );
            prop_assert_eq!(
                emitted_self || emitted_cycle,
                has_any_cycle,
                "overall cycle mismatch:\n{}\n{:#?}",
                source,
                output.errors
            );
            if !has_any_cycle {
                prop_assert!(
                    output.errors.is_empty(),
                    "acyclic graph must pass cleanly:\n{}\n{:#?}",
                    source,
                    output.errors
                );
            }
        }
    }
}
