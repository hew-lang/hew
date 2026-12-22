use super::check_source;
use crate::check::effects::SuspensionEffect;

fn suspends(output: &crate::TypeCheckOutput, declaration: &str) -> bool {
    output.suspension_effects.bodies.iter().any(|(body, effect)| {
        matches!(body, crate::check::effects::EffectBody::Declaration(id) if output.defs.path(*id) == declaration)
            && *effect == SuspensionEffect::MaySuspend
    })
}

fn offload_errors(output: &crate::TypeCheckOutput) -> Vec<&str> {
    output
        .errors
        .iter()
        .filter(|error| error.message.contains("[E_OFFLOAD_SIGNATURE]"))
        .map(|error| error.message.as_str())
        .collect()
}

#[test]
fn canonical_io_declarations_publish_suspension_without_symbol_alias_authority() {
    let source = "extern \"C\" { fn hew_stdin_read_line() -> bytes; } pub fn read() -> bytes { unsafe { hew_stdin_read_line() } }";
    let module = ["std".to_string(), "io".to_string()];
    let (output, module_idx) =
        super::check_source_in_canonical_std_module_with_index(source, &module);
    assert!(output.errors.is_empty(), "{:?}", output.errors);
    assert!(
        super::module_values(&output.direct_call_targets, module_idx).any(|target| matches!(
            target,
            crate::CallTarget::Runtime(crate::RuntimeCallFamily::AsyncIo(
                crate::runtime_call::AsyncIoOp::StdinReadLine
            ))
        ))
    );
    assert!(suspends(&output, "std.io.read"));
    let user = check_source(source);
    assert!(user.errors.is_empty(), "{:?}", user.errors);
    assert!(
        super::root_values(&user.direct_call_targets).all(|target| !matches!(
            target,
            crate::CallTarget::Runtime(crate::RuntimeCallFamily::AsyncIo(_))
        ))
    );
}

#[test]
fn a_shipped_io_signature_mismatch_is_rejected_at_the_declaration() {
    let source = r#"
extern "C" { fn hew_stdin_read_line() -> string; }
pub fn read() -> string { unsafe { hew_stdin_read_line() } }
"#;
    let (output, module) = super::check_source_in_canonical_std_module_with_index(
        source,
        &["std".into(), "io".into()],
    );
    assert!(
        output.errors.iter().any(|error| error.kind
            == crate::error::TypeErrorKind::MalformedStdSource
            && error.message.contains("hew_stdin_read_line")),
        "{:?}",
        output.errors
    );
    assert!(
        super::module_values(&output.direct_call_targets, module).all(
            |target| !matches!(target, crate::CallTarget::Extern { endpoint, .. }
            if endpoint == "hew_stdin_read_line")
        )
    );
    let user = check_source(source);
    assert!(user.errors.is_empty(), "{:?}", user.errors);
    assert!(super::root_values(&user.direct_call_targets).any(
        |target| matches!(target, crate::CallTarget::Extern { endpoint, .. }
            if endpoint == "hew_stdin_read_line")
    ));
}

#[test]
fn shipped_extern_method_signatures_are_checked_before_calls() {
    let (accepted, module) = super::check_source_in_canonical_std_module_with_index(
        r"
impl bytes {
    #[extern_symbol(hew_bytes_push)]
    pub fn push(self, byte: u8) {}
}
pub fn write(value: bytes) { var buffer = value; buffer.push(1); }
",
        &["std".into(), "io".into()],
    );
    assert!(accepted.errors.is_empty(), "{:?}", accepted.errors);
    assert!(
        super::module_values(&accepted.method_call_rewrites, module).any(|rewrite| matches!(
            rewrite,
            crate::MethodCallRewrite::RewriteToFunction {
                target: crate::CallTarget::Runtime(crate::RuntimeCallFamily::BytesPush),
                ..
            }
        ))
    );
    let rejected = super::check_source_in_canonical_std_module(
        r"
impl bytes {
    #[extern_symbol(hew_bytes_push)]
    pub fn push(self, byte: i64) {}
}
",
        &["std".into(), "io".into()],
    );
    assert!(
        rejected.errors.iter().any(|error| error.kind
            == crate::error::TypeErrorKind::MalformedStdSource
            && error.message.contains("hew_bytes_push")),
        "{:?}",
        rejected.errors
    );
}

#[test]
fn offload_marks_a_user_extern_call_as_suspending_by_declaration() {
    let output = check_source(
        r#"
extern "C" {
    #[offload]
    fn slow_lookup(key: string, attempt: i64) -> string;
    fn fast_lookup(key: string) -> string;
}
fn offloaded() -> Result<string, OffloadError> { unsafe { slow_lookup("key", 1) } }
fn direct() -> string { unsafe { fast_lookup("key") } }
fn main() {}
"#,
    );
    assert!(output.errors.is_empty(), "{:?}", output.errors);
    let offloaded: Vec<_> = super::root_values(&output.direct_call_targets)
        .filter_map(|target| match target {
            crate::CallTarget::Extern { declaration, .. } => {
                Some(output.extern_contracts.is_offload(*declaration))
            }
            _ => None,
        })
        .collect();
    assert_eq!(offloaded.iter().filter(|offload| **offload).count(), 1);
    assert_eq!(offloaded.iter().filter(|offload| !**offload).count(), 1);
    let root = output
        .defs
        .root_module_path()
        .unwrap_or_default()
        .to_string();
    let path = |name: &str| {
        if root.is_empty() {
            name.to_string()
        } else {
            format!("{root}.{name}")
        }
    };
    assert!(suspends(&output, &path("offloaded")));
    assert!(!suspends(&output, &path("direct")));
}

#[test]
fn offload_refuses_signatures_the_job_cannot_own() {
    let output = check_source(
        r#"
#[opaque]
type Db {}

#[resource]
type Session {
    id: i64;
}

extern "C" {
    #[offload]
    fn query(db: Db, sql: string) -> i32;
    #[offload]
    fn finish(consume session: Session);
    #[offload]
    fn open(path: string) -> Db;
    #[offload]
    fn log_all(format: string, ...);
    #[offload]
    fn copy_out(text: string, data: bytes, names: Vec<string>) -> Vec<string>;
}
fn main() {}
"#,
    );
    let errors = offload_errors(&output);
    assert!(
        errors
            .iter()
            .any(|error| error.contains("query") && error.contains("parameter 0")),
        "{errors:#?}"
    );
    assert!(
        errors
            .iter()
            .any(|error| error.contains("finish") && error.contains("`consume`")),
        "{errors:#?}"
    );
    assert!(
        errors
            .iter()
            .any(|error| error.contains("open") && error.contains("returns `Db`")),
        "{errors:#?}"
    );
    assert!(
        errors
            .iter()
            .any(|error| error.contains("log_all") && error.contains("variadic")),
        "{errors:#?}"
    );
    assert!(
        errors.iter().all(|error| !error.contains("copy_out")),
        "{errors:#?}"
    );
}

#[test]
fn offload_refuses_handles_and_pointers_inside_values() {
    let output = check_source(
        r#"
#[opaque]
type Db {}

type Wrap {
    db: Db;
    n: i64;
}

type Outer {
    inner: Wrap;
}

enum Slot {
    Empty;
    Held(Db);
}

type Labels {
    name: string;
    tags: Vec<string>;
}

type Report {
    labels: Labels;
    count: i64;
}

extern "C" {
    #[offload]
    fn q_wrap(w: Wrap) -> i32;
    #[offload]
    fn q_outer(o: Outer) -> i32;
    #[offload]
    fn q_slot(s: Slot) -> i32;
    #[offload]
    fn q_ret_wrap() -> Wrap;
    #[offload]
    fn q_ptr(p: *mut u8, n: i64) -> i64;
    #[offload]
    fn q_ret_ptr(n: i64) -> *const u8;
    #[offload]
    fn q_report(r: Report) -> Report;
}
fn main() {}
"#,
    );
    let errors = offload_errors(&output);
    let refused = |name: &str, part: &str, held: &str| {
        errors
            .iter()
            .any(|error| error.contains(name) && error.contains(part) && error.contains(held))
    };
    assert!(
        refused("q_wrap", "parameter 0", "`#[opaque]` handle"),
        "{errors:#?}"
    );
    assert!(
        refused("q_outer", "parameter 0", "`#[opaque]` handle"),
        "{errors:#?}"
    );
    assert!(
        refused("q_slot", "parameter 0", "`#[opaque]` handle"),
        "{errors:#?}"
    );
    assert!(
        refused("q_ret_wrap", "returns `Wrap`", "`#[opaque]` handle"),
        "{errors:#?}"
    );
    assert!(refused("q_ptr", "parameter 0", "pointer"), "{errors:#?}");
    assert!(refused("q_ret_ptr", "returns", "pointer"), "{errors:#?}");
    assert!(
        errors.iter().all(|error| !error.contains("q_report")),
        "{errors:#?}"
    );
}

#[test]
fn the_same_symbol_without_offload_stays_a_direct_call() {
    let output = check_source(
        r#"
extern "C" {
    #[offload]
    fn hew_sleep_ns(ns: i64);
}
fn parked() -> Result<(), OffloadError> { unsafe { hew_sleep_ns(1) } }
fn main() {}
"#,
    );
    assert!(output.errors.is_empty(), "{:?}", output.errors);
    let root = output
        .defs
        .root_module_path()
        .unwrap_or_default()
        .to_string();
    let parked = if root.is_empty() {
        "parked".to_string()
    } else {
        format!("{root}.parked")
    };
    assert!(suspends(&output, &parked));
    let plain = check_source(
        r#"
extern "C" {
    fn hew_sleep_ns(ns: i64);
}
fn parked() { unsafe { hew_sleep_ns(1) } }
fn main() {}
"#,
    );
    assert!(plain.errors.is_empty(), "{:?}", plain.errors);
    assert!(!suspends(&plain, &parked));
}

#[test]
fn semaphore_waits_require_canonical_extern_identity_and_publish_suspension() {
    let source = r#"
#[opaque]
type SemaphoreHandle {}
extern "C" {
    fn hew_semaphore_acquire(handle: SemaphoreHandle);
    fn hew_semaphore_acquire_timeout(handle: SemaphoreHandle, timeout_ms: i64) -> i32;
}
pub fn acquire(handle: SemaphoreHandle) { unsafe { hew_semaphore_acquire(handle) }; }
pub fn acquire_timeout(handle: SemaphoreHandle, timeout_ms: i64) -> bool {
    unsafe { hew_semaphore_acquire_timeout(handle, timeout_ms) != 0 }
}
"#;
    let output =
        super::check_source_in_canonical_std_module(source, &["std".into(), "semaphore".into()]);
    assert!(output.errors.is_empty(), "{:?}", output.errors);
    for (method, operation) in [
        ("acquire", crate::runtime_call::SemaphoreOp::Acquire),
        (
            "acquire_timeout",
            crate::runtime_call::SemaphoreOp::AcquireTimeout,
        ),
    ] {
        assert!(suspends(&output, &format!("std.semaphore.{method}")));
        assert!(output.direct_call_targets.values().any(|target| *target
            == crate::CallTarget::Runtime(crate::RuntimeCallFamily::Semaphore(operation))));
    }
    let user = check_source(source);
    assert!(user.errors.is_empty(), "{:?}", user.errors);
    assert!(user.direct_call_targets.values().all(|target| !matches!(
        target,
        crate::CallTarget::Runtime(crate::RuntimeCallFamily::Semaphore(_))
    )));
}

#[test]
fn shipped_semaphore_timeout_requires_the_c_abi_carrier() {
    use crate::runtime_call::SemaphoreOp;
    use crate::RuntimeCallFamily;

    for (params, result, accepted) in [
        ("sem: SemaphoreHandle, timeout_ms: i64", "bool", false),
        ("sem: SemaphoreHandle, timeout_ms: i64", "i32", true),
        ("sem: SemaphoreHandle, timeout_ms: i64", "string", false),
        ("sem: SemaphoreHandle", "i32", false),
    ] {
        let source = format!(
            "#[opaque] type SemaphoreHandle {{}}\n\
             extern \"C\" {{ fn hew_semaphore_acquire_timeout({params}) -> {result}; }}"
        );
        let output = super::check_source_in_canonical_std_module(
            &source,
            &["std".into(), "semaphore".into()],
        );
        let declaration = output
            .defs
            .lookup_path("std.semaphore.hew_semaphore_acquire_timeout")
            .unwrap();
        let family = output.extern_contracts.runtime_family(declaration);
        if accepted {
            assert!(output.errors.is_empty(), "{:?}", output.errors);
            assert_eq!(
                family,
                Some(Ok(RuntimeCallFamily::Semaphore(
                    SemaphoreOp::AcquireTimeout
                )))
            );
        } else {
            assert!(
                output.errors.iter().any(|error| {
                    error.kind == crate::error::TypeErrorKind::MalformedStdSource
                        && error.message.contains("hew_semaphore_acquire_timeout")
                }),
                "{:?}",
                output.errors
            );
            assert_eq!(family, Some(Err(())));
        }
    }
}

#[test]
fn shipped_receive_service_requires_its_actor_parameter_as_success_type() {
    for success in ["A", "i64"] {
        let source = format!(
            r#"
            #[resource]
            #[opaque]
            pub type PeerSession {{}}

            impl PeerSession {{
                #[extern_symbol(hew_service_receive)]
                pub fn receive_service<A>(self) -> Result<{success}, ActorError<Never, Never>> {{
                    panic("service import requires native lowering")
                }}

                pub fn close(consume self) {{ self.release(); }}

                #[extern_symbol(hew_peer_session_close)]
                fn release(consume self) {{}}
            }}
            "#
        );
        let output =
            super::check_source_in_canonical_std_module(&source, &["std".into(), "net".into()]);
        let method = output
            .defs
            .lookup_path(
                "std.net.PeerSession::<impl inherent for std.net.PeerSession>::receive_service",
            )
            .unwrap();
        if success == "A" {
            assert!(output.errors.is_empty(), "{:?}", output.errors);
            assert_eq!(
                output.extern_contracts.runtime_family(method),
                Some(Ok(crate::RuntimeCallFamily::Service(
                    crate::runtime_call::ServiceOp::Receive
                )))
            );
        } else {
            assert!(
                output.errors.iter().any(|error| {
                    error.kind == crate::error::TypeErrorKind::MalformedStdSource
                        && error.message.contains("hew_service_receive")
                }),
                "{:?}",
                output.errors
            );
        }
    }
}

#[test]
fn lookup_rejects_non_actor_types_through_generic_wrappers() {
    for invalid in ["i64", "Location", "Group"] {
        let source = format!(
            r#"actor Echo {{ receive fn ping() {{}} }}
               supervisor Group {{ child worker: Echo; }}
               fn find<A>() -> Result<A, LookupError> {{ Node.lookup<A>("echo") }}
               fn main() {{
                   let _ = find<Echo>();
                   let _ = find<{invalid}>();
               }}"#
        );
        let parsed = hew_parser::parse(&source);
        assert!(parsed.errors.is_empty(), "{:?}", parsed.errors);
        let output = super::Checker::new(super::test_registry()).check_program(&parsed.program);
        assert_eq!(output.errors.len(), 1, "{invalid}: {:?}", output.errors);
        let span = output.errors[0].span.clone();
        assert_eq!(&source[span], format!("find<{invalid}>()"));
    }
}

#[test]
fn service_arguments_are_checked_where_a_wrapper_selects_the_actor() {
    for (call, expected) in [
        ("acquire<i64>(peer)", "requires an actor or interface"),
        (
            "acquire<Option<Reader>>(peer)",
            "requires an actor or interface",
        ),
        ("acquire<Private>(peer)", "cannot cross nodes"),
        ("acquire<Group>(peer)", "requires an actor or interface"),
        (
            "peer.receive_service<i64>()",
            "requires an actor or interface",
        ),
        ("offer(peer, 7)", "requires an actor or interface"),
    ] {
        let source = format!(
            "import std.net;
             interface Reader {{ receive fn read() -> i64; }}
             actor Private {{ receive fn read() -> i64 {{ 1 }} }}
             supervisor Group {{ child worker: Private; }}
             fn accept<A>(peer: net.PeerSession) {{ let _actor = peer.receive_service<A>(); }}
             fn acquire<B>(peer: net.PeerSession) {{ accept<B>(peer); }}
             fn offer<A>(peer: net.PeerSession, value: A) {{ let _grant = peer.export(value); }}
             fn probe(peer: net.PeerSession) {{
                 acquire<Reader>(peer);
                 let _ = {call};
             }}"
        );
        let parsed = hew_parser::parse(&source);
        assert!(parsed.errors.is_empty(), "{:?}", parsed.errors);
        let output = super::Checker::new(super::test_registry()).check_program(&parsed.program);
        let start = source.find(call).unwrap();
        assert_eq!(output.errors.len(), 1, "{call}: {:?}", output.errors);
        assert!(
            output.errors[0].message.contains(expected),
            "{call}: {:?}",
            output.errors
        );
        assert_eq!(output.errors[0].span, start..start + call.len());
    }
}

#[test]
fn deadline_remaining_is_available_without_suspension() {
    let output = check_source(
        "#[nowait] fn budget() -> Option<duration> { deadline_remaining() } fn main() {}",
    );
    assert!(output.errors.is_empty(), "{:?}", output.errors);
}

#[test]
fn offload_exposes_timeout_through_the_result() {
    let output = check_source(
        r#"
        extern "C" { #[offload] fn lookup() -> i64; }
        fn read() -> i64 fails OffloadError { (unsafe { lookup(timeout: 2s) })? }
        fn main() {}
    "#,
    );
    assert!(output.errors.is_empty(), "{:?}", output.errors);
}

#[test]
fn operation_timeout_requires_one_named_duration_and_an_io_declaration() {
    use crate::error::TypeErrorKind;
    for (call, refusal) in [
        ("ordinary(1, timeout: 1s)", TypeErrorKind::NamedArgUnknown),
        (
            "read(1, timeout: 1s, timeout: 2s)",
            TypeErrorKind::NamedArgDuplicate,
        ),
    ] {
        let output = check_source(&format!(
            r#"
            extern "C" {{ #[offload] fn read(key: i64) -> i64; }}
            fn ordinary(key: i64) -> i64 {{ key }}
            fn main() {{ let _ = unsafe {{ {call} }}; }}
            "#
        ));
        assert!(
            output.errors.iter().any(|e| e.kind == refusal),
            "{call}: {:?}",
            output.errors
        );
    }
    let output = check_source(
        r#"
        extern "C" { #[offload] fn read(key: i64) -> i64; }
        fn main() { let _ = unsafe { read(1, timeout: "seconds") }; }
        "#,
    );
    assert!(
        output.errors.iter().any(
            |e| matches!(&e.kind, TypeErrorKind::Mismatch {expected, ..} if expected == "duration")
        ),
        "{:?}",
        output.errors
    );
}

#[test]
fn operation_timeout_marker_is_reserved_for_standard_library_declarations() {
    let output = check_source(
        r#"
        #[io_timeout]
        fn get(url: string) -> i64 { 1 }
        fn main() { let _ = get("x", timeout: 1s); }
        "#,
    );
    assert!(output.errors.iter().any(|error| matches!(
        &error.kind, crate::error::TypeErrorKind::UnknownAttribute { name } if name == "io_timeout"
    )), "{:?}", output.errors);
}

#[test]
fn blocking_on_checks_the_entire_foreign_signature() {
    let source = r#"
        #[resource] #[opaque] type Conn {}
        impl Conn { fn close(consume self) {} }
        #[opaque] type Bare {}
        #[resource] type Record { id: i64; }
        impl Record { fn close(consume self) {} }
        type Nested { item: Bare; }
        fn local(c: Conn) {}
        extern "C" {
            fn wrong(c: Bare);
            fn nonunit(c: Conn) -> i64;
            fn takes(consume c: Conn);
            fn extra(c: Conn, n: i64);
            fn rest(c: Conn, ...);
            #[blocking_on(c)] fn other(c: Conn);
            #[blocking_on] fn missing(c: Conn);
            #[blocking_on(d)] fn absent(c: Conn);
            #[blocking_on(c, n)] fn two(c: Conn, n: i64);
            #[blocking_on(c, typo: hook)] fn label(c: Conn);
            #[blocking_on(c)] #[blocking_on(c)] fn repeated(c: Conn);
            #[blocking_on(c)] #[offload] fn both(c: Conn);
            #[blocking_on(c)] fn scalar(c: i64);
            #[blocking_on(c)] fn bare(c: Bare);
            #[blocking_on(c)] fn record(c: Record);
            #[blocking_on(c)] fn wrapped(c: Nested);
            #[blocking_on(c)] fn consumed(consume c: Conn);
            #[blocking_on(c)] fn second(c: Conn, another: Conn);
            #[blocking_on(c)] fn nested(c: Conn, another: Vec<Nested>);
            #[blocking_on(c)] fn result(c: Conn) -> Nested;
            #[blocking_on(c)] fn pointer(c: Conn, addr: *const u8);
            #[blocking_on(c)] fn consume_arg(c: Conn, consume text: string);
            #[blocking_on(c)] fn variadic(c: Conn, ...);
            #[blocking_on(c, interrupt: absent_hook)] fn unknown_hook(c: Conn);
            #[blocking_on(c, interrupt: wrong)] fn wrong_type(c: Conn);
            #[blocking_on(c, interrupt: local)] fn hew_hook(c: Conn);
            #[blocking_on(c, interrupt: nonunit)] fn wrong_return(c: Conn);
            #[blocking_on(c, interrupt: takes)] fn consuming_hook(c: Conn);
            #[blocking_on(c, interrupt: extra)] fn wrong_arity(c: Conn);
            #[blocking_on(c, interrupt: rest)] fn variadic_hook(c: Conn);
            #[blocking_on(c, interrupt: other)] fn suspending_hook(c: Conn);
        }
        extern "rt" { #[blocking_on(c)] fn wrong_abi(c: Conn); }
        fn main() {}
    "#;
    let output = check_source(source);
    for (name, reason) in [
        ("missing", "expects"),
        ("absent", "must name"),
        ("two", "expects"),
        ("label", "expects"),
        ("repeated", "only one"),
        ("both", "only one"),
        ("scalar", "must be"),
        ("bare", "must be"),
        ("record", "must be"),
        ("wrapped", "must be"),
        ("consumed", "consume"),
        ("second", "parameter 1"),
        ("nested", "parameter 1"),
        ("result", "returns"),
        ("pointer", "pointer"),
        ("consume_arg", "consume"),
        ("variadic", "variadic"),
        ("wrong_abi", "C ABI"),
        ("unknown_hook", "absent_hook"),
        ("wrong_type", "interrupt"),
        ("hew_hook", "interrupt"),
        ("wrong_return", "interrupt"),
        ("consuming_hook", "interrupt"),
        ("wrong_arity", "interrupt"),
        ("variadic_hook", "interrupt"),
        ("suspending_hook", "interrupt"),
    ] {
        assert!(
            output
                .errors
                .iter()
                .any(|e| e.message.contains("[E_BLOCKING_ON_SIGNATURE]")
                    && e.message.contains(&format!("{name}` "))
                    && e.message.contains(reason)),
            "missing {name} / {reason}: {:?}",
            output.errors
        );
    }
}

#[test]
fn blocking_on_rejects_non_identifier_arguments_and_misplacement() {
    for source in [
        r#"extern "C" { #[blocking_on("c")] fn query(c: Conn); }"#,
        r#"extern "C" { #[blocking_on(c, interrupt: "wake")] fn query(c: Conn); }"#,
        r#"extern "C" { #[blocking_on(c, interrupt = wake)] fn query(c: Conn); }"#,
        "#[blocking_on(c)] fn ordinary(c: Conn) {}",
    ] {
        let parsed = hew_parser::parse(source);
        assert!(
            parsed
                .errors
                .iter()
                .any(|e| e.message.contains("E_BLOCKING_ON_SIGNATURE")),
            "{source}: {:?}",
            parsed.errors
        );
    }
}

#[test]
fn blocking_on_cannot_share_a_live_owner_with_another_task() {
    let output = check_source(
        r#"
        #[opaque] #[resource] type Conn {}
        impl Conn { fn close(consume self) {} }
        extern "C" {
            fn open() -> Conn;
            #[blocking_on(c)] fn query(c: Conn) -> i64;
        }
        fn use_conn(c: Conn) -> i64 {
            unsafe { query(c).expect("query") }
        }
        fn main() {
            let c = unsafe { open() };
            scope {
                let first = fork use_conn(c);
                let _second = use_conn(c);
                c.close();
                let _result = await first;
            };
        }
        "#,
    );
    assert!(
        output
            .errors
            .iter()
            .any(|e| e.message.contains("use of moved value `c`")),
        "{:?}",
        output.errors
    );
}

#[test]
fn offload_values_require_a_suspending_slot_and_return_the_pool_result() {
    let source = r#"
        extern "C" { #[offload] fn lookup() -> i64; }
        fn read() -> Result<i64, OffloadError> {
            let f: fn[suspends]() -> Result<i64, OffloadError> = unsafe { lookup };
            f()
        }
        fn main() {}
    "#;
    let errors = check_source(source).errors;
    assert!(errors.is_empty(), "{errors:?}");
    for invalid in [
        source.replace("[suspends]", ""),
        source.replace("Result<i64, OffloadError>", "i64"),
    ] {
        assert!(!check_source(&invalid).errors.is_empty(), "{invalid}");
    }
    let inferred = source.replace(": fn[suspends]() -> Result<i64, OffloadError>", "");
    for body in [source, &inferred] {
        let errors = check_source(&body.replace("fn read", "#[nowait] fn read")).errors;
        assert_eq!(errors.len(), 1, "{errors:?}");
        assert!(errors[0].message.contains("#[nowait]"), "{errors:?}");
    }
}
