#[allow(
    clippy::wildcard_imports,
    reason = "submodules mirror the legacy check namespace during the split"
)]
pub(super) use super::*;

// ── WASM compile-time reject tests ──────────────────────────────────────────
//
// These tests verify that `Channels`, `Semaphore`, `Timers`, and `Streams` features are
// rejected as compile-time errors (not warnings) when the WASM target is
// enabled.  The reject path is exercised by setting `checker.enable_wasm_target()`
// before calling `check_program`.
//
// Coverage:
//  - stream.pipe / Sink send/close → allowed on wasm32 (Sink is ungated)
//  - semaphore.new / try_acquire / release / count / close → allowed on wasm32
//  - Semaphore::acquire / Semaphore::acquire_timeout → allowed on wasm32
//  - sleep_ms → now an undefined-function error (removed; use sleep(duration))
//  - sleep → Timers warning
//  - Stream<T>::next → Streams error
//  - stream.* module constructor call → Streams error
//  - Non-wasm target: none of the above fire
mod wasm_rejects {
    use super::*;

    /// Parse `source`, enable the WASM target, run the type checker, and
    /// return the resulting output.
    fn check_wasm(source: &str) -> TypeCheckOutput {
        check_wasm_with_prelude_policy(source, false)
    }

    fn check_wasm_allowing_prelude_redeclaration(source: &str) -> TypeCheckOutput {
        check_wasm_with_prelude_policy(source, true)
    }

    fn check_wasm_with_prelude_policy(
        source: &str,
        allow_prelude_redeclaration: bool,
    ) -> TypeCheckOutput {
        let result = hew_parser::parse(source);
        assert!(
            result.errors.is_empty(),
            "parse errors in wasm_rejects test: {:?}",
            result.errors
        );
        let mut checker = Checker::new(ModuleRegistry::new(vec![]));
        checker.enable_wasm_target();
        checker.allow_prelude_redeclaration = allow_prelude_redeclaration;
        checker.check_program(&result.program)
    }

    /// Parse `source` without the WASM target and return the output.
    fn check_native(source: &str) -> TypeCheckOutput {
        let result = hew_parser::parse(source);
        assert!(
            result.errors.is_empty(),
            "parse errors in wasm_rejects test (native): {:?}",
            result.errors
        );
        let mut checker = Checker::new(ModuleRegistry::new(vec![]));
        checker.check_program(&result.program)
    }

    fn has_platform_limitation_error(output: &TypeCheckOutput) -> bool {
        output
            .errors
            .iter()
            .any(|e| e.kind == TypeErrorKind::PlatformLimitation)
    }

    fn has_platform_limitation_warning(output: &TypeCheckOutput) -> bool {
        output
            .warnings
            .iter()
            .any(|w| w.kind == TypeErrorKind::PlatformLimitation)
    }

    fn platform_error_contains(output: &TypeCheckOutput, fragment: &str) -> bool {
        output
            .errors
            .iter()
            .any(|e| e.kind == TypeErrorKind::PlatformLimitation && e.message.contains(fragment))
    }

    fn platform_warning_contains(output: &TypeCheckOutput, fragment: &str) -> bool {
        output
            .warnings
            .iter()
            .any(|w| w.kind == TypeErrorKind::PlatformLimitation && w.message.contains(fragment))
    }

    // ── sleep / sleep_until ──────────────────────────────────────────────────

    #[test]
    fn wasm_warns_sleep_duration() {
        let output = check_wasm("fn main() { sleep(100ms); }");
        assert!(
            has_platform_limitation_warning(&output),
            "sleep(duration) should emit a PlatformLimitation warning on WASM; got warnings: {:?}",
            output.warnings
        );
        assert!(
            platform_warning_contains(&output, "Timer"),
            "warning message should mention Timer feature; got: {:?}",
            output.warnings
        );
        assert!(
            !has_platform_limitation_error(&output),
            "sleep should NOT be a compile-time error on WASM (cooperative semantics); got errors: {:?}",
            output.errors
        );
    }

    #[test]
    fn wasm_warns_sleep_until() {
        let output = check_wasm("fn main() { let t = instant.now(); sleep_until(t); }");
        assert!(
            has_platform_limitation_warning(&output),
            "sleep_until should emit a PlatformLimitation warning on WASM; got warnings: {:?}",
            output.warnings
        );
        assert!(
            !has_platform_limitation_error(&output),
            "sleep_until should NOT be a compile-time error on WASM; got errors: {:?}",
            output.errors
        );
    }

    #[test]
    fn native_sleep_no_platform_error() {
        let output = check_native("fn main() { sleep(100ms); }");
        assert!(
            !has_platform_limitation_error(&output),
            "sleep should not emit PlatformLimitation on native target; got: {:?}",
            output.errors
        );
    }

    /// Regression for PR #920: `reject_if_wasm_incompatible_call` matched on
    /// the *raw* callee identifier before any resolution, so an ordinary
    /// user function bare-named `sleep`/`sleep_until` (nothing to do with
    /// the stdlib timer primitive) was flagged with the same WASM
    /// `PlatformLimitation` warning as the real builtin, purely by name.
    /// A user-defined `sleep`/`sleep_until` must compile on WASM with no
    /// diagnostic at all — it shadows the builtin entirely, and the
    /// unrelated body/signature proves this isn't the timer primitive.
    #[test]
    fn wasm_user_defined_sleep_does_not_warn() {
        let output = check_wasm_allowing_prelude_redeclaration(
            "fn sleep(x: i64) -> i64 { x + 1 } fn main() { sleep(41); }",
        );
        assert!(
            !has_platform_limitation_warning(&output),
            "a user-defined `sleep` function must not trigger the Timer PlatformLimitation warning; got warnings: {:?}",
            output.warnings
        );
        assert!(
            !has_platform_limitation_error(&output),
            "a user-defined `sleep` function must not trigger any PlatformLimitation error; got errors: {:?}",
            output.errors
        );
    }

    #[test]
    fn wasm_user_defined_sleep_until_does_not_warn() {
        let output = check_wasm_allowing_prelude_redeclaration(
            "fn sleep_until(x: i64) -> i64 { x } fn main() { sleep_until(1); }",
        );
        assert!(
            !has_platform_limitation_warning(&output),
            "a user-defined `sleep_until` function must not trigger the Timer PlatformLimitation warning; got warnings: {:?}",
            output.warnings
        );
        assert!(
            !has_platform_limitation_error(&output),
            "a user-defined `sleep_until` function must not trigger any PlatformLimitation error; got errors: {:?}",
            output.errors
        );
    }

    /// Lines of `source` the checker warned about, in order.
    fn timer_warning_lines(source: &str) -> Vec<usize> {
        let mut lines: Vec<_> = check_wasm_with_registry(source)
            .warnings
            .iter()
            .filter(|warning| warning.kind == TypeErrorKind::PlatformLimitation)
            .map(|warning| source[..warning.span.start].matches('\n').count() + 1)
            .collect();
        lines.sort_unstable();
        lines
    }

    #[test]
    fn every_spelling_of_a_timer_wait_warns() {
        let source = "import std.builtins;
import std.builtins.{sleep as nap, sleep_until as nap_until};
fn main() {
    nap(1ms);
    builtins.sleep(1ms);
    sleep(1ms);
    nap_until(instant.now());
    builtins.sleep_until(instant.now());
    let wait = nap;
    wait(1ms);
}
";
        assert_eq!(timer_warning_lines(source), [4, 5, 6, 7, 8, 9]);
    }

    #[test]
    fn a_source_function_named_sleep_does_not_stand_in_for_the_timer() {
        let source = "import std.builtins;
import std.builtins.{sleep as nap};
fn sleep(x: i64) -> i64 { x }
actor Clock {
    fn sleep_until(x: i64) -> i64 { x }
    receive fn run() -> i64 { sleep_until(1) }
}
fn main() {
    println(sleep(1));
    builtins.sleep(1ms);
    nap(1ms);
}
";
        assert_eq!(timer_warning_lines(source), [10, 11]);
    }

    /// `sleep_ms` was removed in the `sleep(duration)` migration. Calling it
    /// must produce an undefined-function error, not silently compile.
    #[test]
    fn sleep_ms_is_undefined_function_error() {
        let output = check_native("fn main() { sleep_ms(100); }");
        assert!(
            !output.errors.is_empty(),
            "sleep_ms should be rejected as undefined; got no errors"
        );
        let msg = output
            .errors
            .iter()
            .map(|e| e.message.as_str())
            .collect::<Vec<_>>()
            .join("; ");
        assert!(
            msg.contains("sleep_ms") || msg.contains("undefined") || msg.contains("unknown"),
            "error should mention `sleep_ms` or 'undefined'; got: {msg}"
        );
    }

    #[test]
    fn wasm_warns_on_every_attribute() {
        let output =
            check_wasm("actor Ticker { #[every(10ms)] receive fn tick() {} } fn main() {}");
        assert!(
            has_platform_limitation_warning(&output),
            "#[every] should emit a PlatformLimitation warning on WASM; got warnings: {:?}",
            output.warnings
        );
        assert!(
            platform_warning_contains(&output, "Timer"),
            "#[every] warning should mention Timer operations; got: {:?}",
            output.warnings
        );
        assert!(
            !has_platform_limitation_error(&output),
            "#[every] should NOT be a compile-time error on WASM; got errors: {:?}",
            output.errors
        );
    }

    #[test]
    fn native_every_attribute_no_platform_error() {
        let output =
            check_native("actor Ticker { #[every(10ms)] receive fn tick() {} } fn main() {}");
        assert!(
            !has_platform_limitation_error(&output),
            "#[every] should not emit PlatformLimitation on native target; got: {:?}",
            output.errors
        );
    }

    // ── stream.pipe ──────────────────────────────────────────────────────────

    #[test]
    fn native_pipe_new_no_platform_error() {
        let source = concat!(
            "import std.stream;\n",
            "fn main() {\n",
            "    let pair = stream.pipe(0);\n",
            "}\n",
        );
        let result = hew_parser::parse(source);
        assert!(
            result.errors.is_empty(),
            "parse errors: {:?}",
            result.errors
        );
        let mut checker = Checker::new(test_registry());
        let output = checker.check_program(&result.program);
        assert!(
            !has_platform_limitation_error(&output),
            "stream.pipe should not emit PlatformLimitation on native target; got: {:?}",
            output.errors
        );
    }

    // The pipe runs on wasm32, so the `for` loop and the `Stream<T>` methods
    // are admitted on both targets; the pair below is the parity oracle. The
    // backings that still need the native I/O reactor are rejected by their own
    // rows (`filesystem-streams`, `tcp-networking`).

    #[test]
    fn wasm_admits_for_await_pipe_stream() {
        let source = concat!(
            "import std.stream;\n",
            "fn main() {\n",
            "    let (sink, input): (stream.Sink<bytes>, stream.Stream<bytes>) = match stream.pipe(1) { .Ok(pair) => pair, .Err(error) => panic(error), };\n",
            "    sink.close();\n",
            "    for item in input {\n",
            "        println(item.to_string());\n",
            "    }\n",
            "}\n",
        );
        let result = hew_parser::parse(source);
        assert!(
            result.errors.is_empty(),
            "parse errors: {:?}",
            result.errors
        );
        let mut checker = Checker::new(test_registry());
        checker.enable_wasm_target();
        let output = checker.check_program(&result.program);
        assert!(
            !has_platform_limitation_error(&output),
            "`for` over a pipe stream should compile on WASM; got errors: {:?}",
            output.errors
        );
    }

    #[test]
    fn native_for_await_stream_no_platform_error() {
        let source = concat!(
            "import std.stream;\n",
            "fn main() {\n",
            "    let (tx, rx) = match stream.pipe(1) { .Ok(pair) => pair, .Err(error) => panic(error), };\n",
            "    let _ = tx.send(\"hello\");\n",
            "    tx.finish();\n",
            "    for item in rx {\n",
            "        println(item);\n",
            "    }\n",
            "}\n",
        );
        let result = hew_parser::parse(source);
        assert!(
            result.errors.is_empty(),
            "parse errors: {:?}",
            result.errors
        );
        let mut checker = Checker::new(test_registry());
        let output = checker.check_program(&result.program);
        assert!(
            !has_platform_limitation_error(&output),
            "`for` over Stream<T> should not emit PlatformLimitation on native target; got: {:?}",
            output.errors
        );
    }

    #[test]
    fn wasm_allows_non_blocking_semaphore_subset() {
        let source = concat!(
            "import std.semaphore;\n",
            "fn main() {\n",
            "    let sem = semaphore.new(1).expect(\"valid permit count\");\n",
            "    let _ = sem.count();\n",
            "    let _ = sem.try_acquire();\n",
            "    sem.release();\n",
            "    sem.close();\n",
            "}\n",
        );
        let result = hew_parser::parse(source);
        assert!(
            result.errors.is_empty(),
            "parse errors: {:?}",
            result.errors
        );
        let mut checker = Checker::new(test_registry());
        checker.enable_wasm_target();
        let output = checker.check_program(&result.program);
        assert!(
            !has_platform_limitation_error(&output),
            "non-blocking semaphore subset should be allowed on WASM; got errors: {:?}",
            output.errors
        );
    }

    #[test]
    fn wasm_allows_owned_semaphore_waits() {
        let source = concat!(
            "import std.semaphore;\n",
            "fn main() {\n",
            "    let sem = semaphore.new(1).expect(\"valid permit count\");\n",
            "    sem.acquire();\n",
            "    let _ = sem.acquire_timeout(10);\n",
            "    sem.close();\n",
            "}\n",
        );
        let result = hew_parser::parse(source);
        assert!(
            result.errors.is_empty(),
            "parse errors: {:?}",
            result.errors
        );
        let mut checker = Checker::new(test_registry());
        checker.enable_wasm_target();
        let output = checker.check_program(&result.program);
        assert!(
            !has_platform_limitation_error(&output),
            "owned semaphore waits should be admitted on WASM: {:?}",
            output.errors
        );
    }

    #[test]
    fn native_blocking_semaphore_methods_no_platform_error() {
        let source = concat!(
            "import std.semaphore;\n",
            "fn main() {\n",
            "    let sem = semaphore.new(1).expect(\"valid permit count\");\n",
            "    sem.acquire();\n",
            "    let _ = sem.acquire_timeout(10);\n",
            "    sem.release();\n",
            "    sem.close();\n",
            "}\n",
        );
        let result = hew_parser::parse(source);
        assert!(
            result.errors.is_empty(),
            "parse errors: {:?}",
            result.errors
        );
        let mut checker = Checker::new(test_registry());
        let output = checker.check_program(&result.program);
        assert!(
            !has_platform_limitation_error(&output),
            "blocking semaphore methods should not emit PlatformLimitation on native target; got: {:?}",
            output.errors
        );
    }

    // ── Stream<T> methods ────────────────────────────────────────────────────

    #[test]
    fn wasm_admits_pipe_stream_method() {
        // Use a function that accepts a Stream<string> and calls .next().
        // The stream module must be imported to register Stream types.
        let source = concat!(
            "import std.stream;\n",
            "fn consume(s: stream.Stream<string>) -> string {\n",
            "    s.next()\n",
            "}\n",
        );
        let result = hew_parser::parse(source);
        assert!(
            result.errors.is_empty(),
            "parse errors: {:?}",
            result.errors
        );
        let mut checker = Checker::new(test_registry());
        checker.enable_wasm_target();
        let output = checker.check_program(&result.program);
        assert!(
            !has_platform_limitation_error(&output),
            "Stream<T>::next should compile on WASM; got errors: {:?}",
            output.errors
        );
    }

    #[test]
    fn wasm_rejects_file_backed_stream_open() {
        let source = concat!(
            "import std.stream;\n",
            "fn main() {\n",
            "    let _ = stream.open(\"data.txt\");\n",
            "}\n",
        );
        let result = hew_parser::parse(source);
        assert!(
            result.errors.is_empty(),
            "parse errors: {:?}",
            result.errors
        );
        let mut checker = Checker::new(test_registry());
        checker.enable_wasm_target();
        let output = checker.check_program(&result.program);
        assert!(
            platform_error_contains(&output, "Ambient files and file-backed streams"),
            "stream.open reads through the native I/O reactor and must stay rejected; got: {:?}",
            output.errors
        );
    }

    #[test]
    fn native_stream_method_no_platform_error() {
        let source = concat!(
            "import std.stream;\n",
            "fn consume(s: stream.Stream<string>) -> string {\n",
            "    s.next()\n",
            "}\n",
        );
        let result = hew_parser::parse(source);
        assert!(
            result.errors.is_empty(),
            "parse errors: {:?}",
            result.errors
        );
        let mut checker = Checker::new(test_registry());
        let output = checker.check_program(&result.program);
        assert!(
            !has_platform_limitation_error(&output),
            "Stream<T>::next should not emit PlatformLimitation on native target; got: {:?}",
            output.errors
        );
    }

    // ── TLS / QUIC / DNS / OS reject ───────────────────────────────────────

    fn check_wasm_with_registry(source: &str) -> TypeCheckOutput {
        let result = hew_parser::parse(source);
        assert!(
            result.errors.is_empty(),
            "parse errors in wasm_rejects test: {:?}",
            result.errors
        );
        let mut checker = Checker::new(test_registry());
        checker.enable_wasm_target();
        checker.check_program(&result.program)
    }

    #[test]
    fn wasm_rejects_native_rc1_resource_modules() {
        let cases = [
            (
                "std.net.http.server",
                "server.listen(\"127.0.0.1:0\")",
                "HTTP server operations",
            ),
            (
                "std.process",
                "process.run(\"echo hew\")",
                "Process execution operations",
            ),
            (
                "std.net.smtp",
                "smtp.connect(\"127.0.0.1\", 25, \"\", \"\")",
                "std.net.smtp operations",
            ),
        ];

        for (module, expression, diagnostic_name) in cases {
            let short_name = module.rsplit('.').next().expect("module short name");
            let source =
                format!("import {module};\nfn main() {{ let _resource = {expression}; }}\n");
            let output = check_wasm_with_registry(&source);
            let precise_rejections = output
                .errors
                .iter()
                .filter(|error| {
                    error.kind == TypeErrorKind::PlatformLimitation
                        && error.message.contains(diagnostic_name)
                })
                .count();
            assert_eq!(
                precise_rejections, 1,
                "{short_name} resource construction must have one precise Wasm rejection: {:#?}",
                output.errors
            );
        }
    }

    #[test]
    fn wasm_rejects_file_stream_owner_through_alias_call_and_function_value() {
        let source = concat!(
            "import std.fs as files;\n",
            "fn main() {\n",
            "    let _result = files.read(\"/dev/null\");\n",
            "    let _producer = files.read;\n",
            "}\n",
        );
        let output = check_wasm_with_registry(source);
        let rejections = output
            .errors
            .iter()
            .filter(|error| {
                error.kind == TypeErrorKind::PlatformLimitation
                    && error
                        .message
                        .contains("Ambient files and file-backed streams")
            })
            .count();
        assert_eq!(
            rejections, 2,
            "both the aliased call and function value must reject at the capability boundary: {:#?}",
            output.errors
        );
    }

    #[test]
    fn wasm_named_std_function_imports_preserve_exact_owner_for_calls_and_values() {
        for (binding, import) in [
            ("read", "import std.fs.{ read };"),
            ("read_handle", "import std.fs.{ read as read_handle };"),
        ] {
            let source = format!(
                "{import}\nfn main() {{ let _result = {binding}(\"/dev/null\"); let _producer = {binding}; }}\n"
            );
            let parsed = hew_parser::parse(&source);
            assert!(
                parsed.errors.is_empty(),
                "parse errors: {:?}",
                parsed.errors
            );
            let mut checker = Checker::new(test_registry());
            checker.enable_wasm_target();
            let output = checker.check_program(&parsed.program);
            assert_eq!(
                output
                    .import_fn_name_aliases
                    .get(&(None, 0, binding.to_string())),
                Some(&"std.fs.read".to_string()),
                "named binding `{binding}` must retain exact source identity; all bindings: {:#?}",
                output.import_fn_name_aliases,
            );
            let rejections = output
                .errors
                .iter()
                .filter(|error| {
                    error.kind == TypeErrorKind::PlatformLimitation
                        && error
                            .message
                            .contains("Ambient files and file-backed streams")
                })
                .count();
            assert_eq!(
                rejections, 2,
                "named binding `{binding}` must preserve the std.fs.read policy for call and value positions: {:#?}",
                output.errors
            );
            assert!(
                !output.errors.iter().any(|error| {
                    matches!(
                        error.kind,
                        TypeErrorKind::UndefinedFunction | TypeErrorKind::UndefinedVariable
                    )
                }),
                "named binding `{binding}` must resolve as an actual function import: {:#?}",
                output.errors
            );
            assert!(
                !output
                    .warnings
                    .iter()
                    .any(|warning| warning.kind == TypeErrorKind::UnusedImport),
                "using named binding `{binding}` must credit its import: {:#?}",
                output.warnings
            );
            if binding == "read_handle" {
                assert!(
                    !output.sigs().contains("try_read"),
                    "a renamed import must not publish the original bare name"
                );
            }
        }
    }

    #[test]
    fn wasm_rejects_tls_module_call() {
        let source = concat!(
            "import std.net.tls;\n",
            "fn main() { let _ = tls.connect(\"host\", 443, tls.options()); }\n",
        );
        let output = check_wasm_with_registry(source);
        assert!(
            has_platform_limitation_error(&output),
            "tls.connect should be a compile-time error on WASM; got errors: {:?}",
            output.errors
        );
        assert!(
            platform_error_contains(&output, "std.net.tls"),
            "error message should mention TLS feature; got: {:?}",
            output.errors
        );
    }

    #[test]
    fn wasm_rejects_quic_module_call() {
        let source = concat!(
            "import std.net.quic;\n",
            "fn main() { quic.new_client(); }\n",
        );
        let output = check_wasm_with_registry(source);
        assert!(
            has_platform_limitation_error(&output),
            "quic.* should be a compile-time error on WASM; got errors: {:?}",
            output.errors
        );
        assert!(
            platform_error_contains(&output, "std.net.quic"),
            "error message should mention QUIC feature; got: {:?}",
            output.errors
        );
    }

    #[test]
    fn wasm_rejects_websocket_module_calls_and_values() {
        let source = concat!(
            "import std.net.websocket;\n",
            "fn main() {\n",
            "    let _ = websocket.connect(\"ws://127.0.0.1:9001/\", websocket.options());\n",
            "    websocket.listen(\"127.0.0.1:9002\");\n",
            "    let _connect = websocket.connect;\n",
            "    let _listen = websocket.listen;\n",
            "}\n",
        );
        let output = check_wasm_with_registry(source);
        assert!(
            has_platform_limitation_error(&output),
            "websocket calls and values should fail closed on WASM: {:?}",
            output.errors
        );
        assert!(platform_error_contains(&output, "std.net.websocket"));
    }

    #[test]
    fn wasm_admits_shutdown_observation_and_refuses_signal_subscriptions() {
        for (imports, observer, subscription) in [
            (
                "import std.os;",
                "os.wait_for_shutdown",
                "os.shutdown_signal",
            ),
            (
                "import std.os as system;",
                "system.wait_for_shutdown",
                "system.shutdown_signal",
            ),
            (
                "import std.os.{wait_for_shutdown as closing, shutdown_signal as signals};",
                "closing",
                "signals",
            ),
        ] {
            let allowed = check_wasm_with_registry(&format!(
                "{imports} fn main() {{ shutdown(); {observer}(); }}"
            ));
            assert!(allowed.errors.is_empty(), "{imports}: {:?}", allowed.errors);
            let refused = check_wasm_with_registry(&format!(
                "{imports} fn main() {{ let _ = {subscription}(); }}"
            ));
            assert!(
                platform_error_contains(&refused, "Termination signal"),
                "{imports}: {:?}",
                refused.errors
            );
        }
    }

    #[test]
    fn wasm_rejects_aliased_websocket_module_calls_and_values() {
        let source = concat!(
            "import std.net.websocket as ws;\n",
            "fn main() {\n",
            "    let _ = ws.connect(\"ws://127.0.0.1:9001/\", ws.options());\n",
            "    let _connect = ws.connect;\n",
            "}\n",
            "fn use_conn(conn: ws.Conn) { let _ = conn.send_text(\"payload\"); }\n",
            "fn use_server(server: ws.Server) { server.port(); }\n",
        );
        let output = check_wasm_with_registry(source);
        assert!(
            has_platform_limitation_error(&output),
            "aliased websocket calls and values should fail closed on WASM: {:?}",
            output.errors
        );
        assert!(platform_error_contains(&output, "std.net.websocket"));
    }

    #[test]
    fn native_only_module_aliases_require_shipped_source_authority() {
        let mut checker = Checker::new(test_registry());
        checker
            .module_import_bindings
            .insert((None, 0, "ws".to_string()), "acme.websocket".to_string());
        assert_eq!(
            checker.wasm_native_only_function_feature("ws", "connect"),
            None,
            "a user module sharing the websocket leaf must not inherit stdlib capability policy"
        );

        checker
            .module_import_bindings
            .insert((None, 0, "ws".to_string()), "std.net.websocket".to_string());
        checker
            .canonical_std_module_sources
            .insert("std.net.websocket".to_string());
        assert_eq!(
            checker.wasm_native_only_function_feature("ws", "connect"),
            Some(WasmUnsupportedFeature::WebSocket),
            "an alias of the shipped module must retain its exact native-only capability"
        );
    }

    #[test]
    fn wasm_rejects_websocket_handle_methods() {
        let source = concat!(
            "import std.net.websocket;\n",
            "fn use_conn(conn: websocket.Conn) { let _ = conn.send_text(\"payload\"); }\n",
            "fn use_server(server: websocket.Server) { server.port(); }\n",
        );
        let output = check_wasm_with_registry(source);
        assert!(
            has_platform_limitation_error(&output),
            "websocket handle methods should fail closed on WASM: {:?}",
            output.errors
        );
        assert!(platform_error_contains(&output, "std.net.websocket"));
    }

    #[test]
    fn wasm_rejects_dns_module_call() {
        let source = concat!(
            "import std.net.dns;\n",
            "fn main() { dns.resolve(\"example.com\"); }\n",
        );
        let output = check_wasm_with_registry(source);
        assert!(
            has_platform_limitation_error(&output),
            "dns.resolve should be a compile-time error on WASM; got errors: {:?}",
            output.errors
        );
        assert!(
            platform_error_contains(&output, "std.net.dns"),
            "error message should mention DNS feature; got: {:?}",
            output.errors
        );
    }

    #[test]
    fn wasm_rejects_os_module_call() {
        let source = concat!("import std.os;\n", "fn main() { os.env(\"HOME\"); }\n",);
        let output = check_wasm_with_registry(source);
        assert!(
            has_platform_limitation_error(&output),
            "os.* should be a compile-time error on WASM; got errors: {:?}",
            output.errors
        );
        assert!(
            platform_error_contains(&output, "std.os"),
            "error message should mention OS feature; got: {:?}",
            output.errors
        );
    }

    #[test]
    fn wasm_admits_crypto_random_bytes() {
        // hash.random_bytes is implemented via WASI random_get on wasm32-wasip1,
        // so the checker must admit it without PlatformLimitation errors.
        let source = concat!(
            "import std.crypto.hash;\n",
            "fn main() { let _ = hash.random_bytes(16); }\n",
        );
        let output = check_wasm_with_registry(source);
        assert!(
            output.errors.is_empty(),
            "hash.random_bytes should be admitted on WASM; got errors: {:?}",
            output.errors
        );
        assert!(
            !has_platform_limitation_warning(&output),
            "hash.random_bytes should not emit a PlatformLimitation warning on WASM; got warnings: {:?}",
            output.warnings
        );
    }

    /// Regression for PR #920: a user-defined bare function named
    /// `random_bytes` must never trigger any `PlatformLimitation` diagnostic.
    #[test]
    fn wasm_user_defined_random_bytes_does_not_reject() {
        let output =
            check_wasm("fn random_bytes(n: i64) -> i64 { n * 2 } fn main() { random_bytes(21); }");
        assert!(
            !has_platform_limitation_error(&output),
            "a user-defined `random_bytes` function must not trigger any PlatformLimitation error; got errors: {:?}",
            output.errors
        );
        assert!(
            !has_platform_limitation_warning(&output),
            "a user-defined `random_bytes` function must not trigger any PlatformLimitation warning either; got warnings: {:?}",
            output.warnings
        );
    }

    // ── Issue #2135: value-position (first-class fn reference) wasm checks ─

    #[test]
    fn wasm_admits_crypto_random_bytes_value_position() {
        // Taking hash.random_bytes as a first-class function value on wasm32
        // must be admitted cleanly now that WASI random_get backs it.
        let source = concat!(
            "import std.crypto.hash;\n",
            "fn main() { let _f = hash.random_bytes; }\n",
        );
        let output = check_wasm_with_registry(source);
        assert!(
            output.errors.is_empty(),
            "hash.random_bytes value-position reference should be admitted on WASM; got errors: {:?}",
            output.errors
        );
    }

    #[test]
    fn native_crypto_random_bytes_value_position_no_error() {
        // The same value-position reference must be accepted on native (non-wasm)
        // targets so the guard does not break native builds.
        let source = concat!(
            "import std.crypto.hash;\n",
            "fn main() { let _f = hash.random_bytes; }\n",
        );
        let result = hew_parser::parse(source);
        assert!(
            result.errors.is_empty(),
            "parse errors: {:?}",
            result.errors
        );
        let mut checker = Checker::new(test_registry());
        let output = checker.check_program(&result.program);
        assert!(
            !has_platform_limitation_error(&output),
            "hash.random_bytes value-position must not error on native target; got: {:?}",
            output.errors
        );
    }

    // ── Native sibling tests: no platform error on non-wasm target ────────

    // ── Additional value-position coverage: net, http_client, encrypt (#2135) ─
    // These tests verify that the manifest-generated module rejection slice
    // covers representative native-only modules in the value-position path.

    #[test]
    fn wasm_rejects_net_connect_value_position() {
        let source = concat!("import std.net;\n", "fn main() { let _f = net.connect; }\n",);
        let output = check_wasm_with_registry(source);
        assert!(
            has_platform_limitation_error(&output),
            "net.connect value-position reference must be a compile-time error on WASM; got: {:?}",
            output.errors
        );
    }

    #[test]
    fn wasm_rejects_http_client_request_value_position() {
        let source = concat!(
            "import std.net.http.client;\n",
            "fn main() { let _f = client.request; }\n",
        );
        let output = check_wasm_with_registry(source);
        assert!(
            has_platform_limitation_error(&output),
            "client.request value-position reference must be a compile-time error on WASM; got: {:?}",
            output.errors
        );
    }

    #[test]
    fn wasm_admits_encrypt_seal_value_position() {
        let source = concat!(
            "import std.crypto.encrypt;\n",
            "fn main() { let _f = encrypt.seal; }\n",
        );
        let output = check_wasm_with_registry(source);
        assert!(
            output.errors.is_empty(),
            "encrypt.seal value-position reference should be admitted on WASM; got: {:?}",
            output.errors
        );
    }

    // ── Over-reject regression: local bindings / params must not trigger guard ─

    #[test]
    fn wasm_admits_local_binding_named_net() {
        // A local let-binding named `net` must NOT trigger the value-position
        // guard because receiver_is_binding=true for local variables — the type
        // checker records a type for the object and check_field_access takes the
        // normal path.
        let source = r"type Conn {
    connect: i64;
}

fn main() {
    let net = Conn { connect: 42 };
    println(net.connect);
}
";
        let result = hew_parser::parse(source);
        assert!(
            result.errors.is_empty(),
            "parse errors: {:?}",
            result.errors
        );
        let mut checker = Checker::new(test_registry());
        checker.enable_wasm_target();
        let output = checker.check_program(&result.program);
        assert!(
            !has_platform_limitation_error(&output),
            "local binding named `net` must not produce PlatformLimitation on WASM; got: {:?}",
            output.errors
        );
    }

    #[test]
    fn wasm_admits_function_param_named_stream() {
        // A function parameter named `stream` must NOT trigger the guard.
        let source = r"type Packet {
    value: i64;
}

fn process(stream: Packet) -> i64 {
    stream.value
}

fn main() {
    let p = Packet { value: 7 };
    println(process(p));
}
";
        let result = hew_parser::parse(source);
        assert!(
            result.errors.is_empty(),
            "parse errors: {:?}",
            result.errors
        );
        let mut checker = Checker::new(test_registry());
        checker.enable_wasm_target();
        let output = checker.check_program(&result.program);
        assert!(
            !has_platform_limitation_error(&output),
            "function param named `stream` must not produce PlatformLimitation on WASM; got: {:?}",
            output.errors
        );
    }

    // ── Native sibling tests: no platform error on non-wasm target ────────

    #[test]
    fn native_tls_no_platform_error() {
        let source = concat!(
            "import std.net.tls;\n",
            "fn main() { let _ = tls.connect(\"host\", 443, tls.options()); }\n",
        );
        let result = hew_parser::parse(source);
        assert!(
            result.errors.is_empty(),
            "parse errors: {:?}",
            result.errors
        );
        let mut checker = Checker::new(test_registry());
        let output = checker.check_program(&result.program);
        assert!(
            !has_platform_limitation_error(&output),
            "tls.connect should not emit PlatformLimitation on native target; got: {:?}",
            output.errors
        );
        assert!(
            !has_platform_limitation_warning(&output),
            "tls.connect should not emit PlatformLimitation warning on native target; got: {:?}",
            output.warnings
        );
    }

    #[test]
    fn native_quic_no_platform_error() {
        let source = concat!(
            "import std.net.quic;\n",
            "fn main() { quic.new_client(); }\n",
        );
        let result = hew_parser::parse(source);
        assert!(
            result.errors.is_empty(),
            "parse errors: {:?}",
            result.errors
        );
        let mut checker = Checker::new(test_registry());
        let output = checker.check_program(&result.program);
        assert!(
            !has_platform_limitation_error(&output),
            "quic.* should not emit PlatformLimitation on native target; got: {:?}",
            output.errors
        );
        assert!(
            !has_platform_limitation_warning(&output),
            "quic.* should not emit PlatformLimitation warning on native target; got: {:?}",
            output.warnings
        );
    }

    #[test]
    fn native_dns_no_platform_error() {
        let source = concat!(
            "import std.net.dns;\n",
            "fn main() { dns.resolve(\"example.com\"); }\n",
        );
        let result = hew_parser::parse(source);
        assert!(
            result.errors.is_empty(),
            "parse errors: {:?}",
            result.errors
        );
        let mut checker = Checker::new(test_registry());
        let output = checker.check_program(&result.program);
        assert!(
            !has_platform_limitation_error(&output),
            "dns.resolve should not emit PlatformLimitation on native target; got: {:?}",
            output.errors
        );
        assert!(
            !has_platform_limitation_warning(&output),
            "dns.resolve should not emit PlatformLimitation warning on native target; got: {:?}",
            output.warnings
        );
    }

    #[test]
    fn native_os_no_platform_error() {
        let source = concat!("import std.os;\n", "fn main() { os.env(\"HOME\"); }\n",);
        let result = hew_parser::parse(source);
        assert!(
            result.errors.is_empty(),
            "parse errors: {:?}",
            result.errors
        );
        let mut checker = Checker::new(test_registry());
        let output = checker.check_program(&result.program);
        assert!(
            !has_platform_limitation_error(&output),
            "os.* should not emit PlatformLimitation on native target; got: {:?}",
            output.errors
        );
        assert!(
            !has_platform_limitation_warning(&output),
            "os.* should not emit PlatformLimitation warning on native target; got: {:?}",
            output.warnings
        );
    }

    #[test]
    fn native_crypto_random_bytes_no_platform_error() {
        let source = concat!(
            "import std.crypto.hash;\n",
            "fn main() { hash.random_bytes(16); }\n",
        );
        let result = hew_parser::parse(source);
        assert!(
            result.errors.is_empty(),
            "parse errors: {:?}",
            result.errors
        );
        let mut checker = Checker::new(test_registry());
        let output = checker.check_program(&result.program);
        assert!(
            !has_platform_limitation_error(&output),
            "hash.random_bytes should not emit PlatformLimitation error on native target; got: {:?}",
            output.errors
        );
        assert!(
            !has_platform_limitation_warning(&output),
            "hash.random_bytes should not emit PlatformLimitation warning on native target; got: {:?}",
            output.warnings
        );
    }

    // ── Deduplication: same call site emits only one error ─────────────────

    #[test]
    fn wasm_reject_deduplicates_same_span() {
        // Two consecutive calls at different call sites should produce two
        // warnings, not one (each span is unique).
        let output = check_wasm("fn main() { sleep(100ms); sleep(200ms); }");
        let count = output
            .warnings
            .iter()
            .filter(|w| w.kind == TypeErrorKind::PlatformLimitation && w.message.contains("Timer"))
            .count();
        assert_eq!(
            count, 2,
            "two distinct sleep call sites should produce two warnings; got: {:?}",
            output.warnings
        );
    }

    // ── Reject-level features now fail closed on WASM ────────────────────────

    fn supervisor_calls_source() -> &'static str {
        include_str!("../../../../tests/core-acceptance/cases/supervisor-restart-one-for-one.hew")
    }

    fn link_monitor_calls_source() -> &'static str {
        r"actor Worker {
    receive fn ping() {}
}

fn register() {
    let worker = spawn Worker;
    let result = monitor(worker);
    let _ = link(worker);
    match result {
        .Ok(m) => {
            let _ = m.close();
        }
        .Err(_) => {}
    }
}
"
    }

    fn monitor_result_is_not_int_source() -> &'static str {
        r"
            actor Worker {
                receive fn ping() {}
            }

            fn register() {
                let worker = spawn Worker;
                let _ok: Result<MonitorRef, LinkError> = monitor(worker);
                let x: i64 = monitor(worker);
                println(x);
            }
        "
    }

    fn monitor_ref_use_after_close_source() -> &'static str {
        r"actor Worker {
    receive fn ping() {}
}

fn register() {
    let worker = spawn Worker;
    match monitor(worker) {
        .Ok(m) => {
            let _ = m.close();
            let _ = m.close();
        }
        .Err(_) => {}
    }
}
"
    }

    fn structured_concurrency_scope_source() -> &'static str {
        // `scope { .. }` is a statement, not a `Primary` (HEW-SPEC-2026 §4.2),
        // so the WASM admission check sees it through a statement-expression.
        "fn main() { var result: i64 = 0; scope { result = 1 + 2; }; println(result); }"
    }

    fn scope_tasks_source() -> &'static str {
        r"
            fn main() {
                scope {
                    let task = fork compute();
                    await task;
                }
            }
            fn compute() -> i64 { 42 }
        "
    }

    #[test]
    fn wasm_supervisor_calls_are_admitted() {
        let output = check_wasm(supervisor_calls_source());
        assert!(
            output.errors.is_empty(),
            "WASI supervision: {:?}",
            output.errors
        );
    }

    #[test]
    fn native_supervisor_calls_no_platform_error() {
        let output = check_native(supervisor_calls_source());
        assert!(
            !has_platform_limitation_error(&output),
            "supervision operations should not emit PlatformLimitation on native target; got: {:?}",
            output.errors
        );
    }

    #[test]
    fn wasm_local_link_monitor_calls_are_admitted() {
        let output = check_wasm(link_monitor_calls_source());
        assert!(
            output.errors.is_empty(),
            "WASI local observations: {:?}",
            output.errors
        );
    }

    #[test]
    fn native_link_monitor_no_platform_error() {
        let output = check_native(link_monitor_calls_source());
        assert!(
            !has_platform_limitation_error(&output),
            "link/monitor operations should not emit PlatformLimitation on native target; got: {:?}",
            output.errors
        );
        assert!(
            output.errors.is_empty(),
            "link/monitor MonitorRef flow should typecheck cleanly on native target; got: {:?}",
            output.errors
        );
    }

    #[test]
    fn monitor_result_is_not_int() {
        let output = check_native(monitor_result_is_not_int_source());
        assert!(
            output
                .errors
                .iter()
                .any(|e| matches!(e.kind, TypeErrorKind::Mismatch { .. })),
            "monitor() should no longer typecheck as i64; got errors: {:?}",
            output.errors
        );
    }

    #[test]
    fn location_cannot_be_monitored() {
        let output =
            check_native("fn monitor_discovery(location: Location) { let _ = monitor(location); }");
        assert!(
            output.errors.iter().any(|error| {
                error.kind == TypeErrorKind::InvalidOperation
                    && error.message.contains("`monitor` expects an actor handle")
                    && error.message.contains("`Location` is not one")
            }),
            "discovery metadata must not grant actor lifecycle authority: {:?}",
            output.errors
        );
    }

    #[test]
    fn monitor_ref_use_after_close() {
        let output = check_native(monitor_ref_use_after_close_source());
        assert!(
            output
                .errors
                .iter()
                .any(|e| e.kind == TypeErrorKind::UseAfterMove),
            "second close() should surface UseAfterMove; got errors: {:?}",
            output.errors
        );
    }

    #[test]
    fn native_scope_no_platform_error() {
        let output = check_native(structured_concurrency_scope_source());
        assert!(
            !has_platform_limitation_error(&output),
            "scope expressions should not emit PlatformLimitation on native target; got: {:?}",
            output.errors
        );
    }

    #[test]
    fn native_scope_tasks_no_platform_error() {
        let output = check_native(scope_tasks_source());
        assert!(
            !has_platform_limitation_error(&output),
            "scope tasks should not emit PlatformLimitation on native target; got: {:?}",
            output.errors
        );
    }

    // The Node namespace uses the native mesh transport and is refused at
    // check time on wasm32, before undefined runtime imports can be emitted.

    #[test]
    fn wasm_service_acquisition_requires_native_transport() {
        let output = check_wasm_with_registry(
            "import std.net.service; fn discover() { let _ = service.wait_peer(); }",
        );
        assert!(
            platform_error_contains(&output, "Distributed node"),
            "{:?}",
            output.errors
        );
    }

    #[test]
    fn wasm_cluster_observation_refuses_operations_but_keeps_data_helpers() {
        for call in [
            "cluster.snapshot()",
            "cluster.watch()",
            r#"cluster.wait_registered("service")"#,
            "cluster.wait_departed(member)",
        ] {
            let source = format!(
                "import std.net.cluster; fn observe(member: cluster.Member) {{ let _ = {call}; }}"
            );
            let output = check_wasm_with_registry(&source);
            assert!(
                platform_error_contains(&output, "Distributed node"),
                "{call} must fail at native node capability admission: {:?}",
                output.errors
            );
        }
        let output = check_wasm_with_registry(
            "import std.net.cluster; fn local_names(view: cluster.Snapshot) -> i64 { view.local_registrations().len() }"
        );
        assert!(
            output.errors.is_empty(),
            "pure snapshot helpers remain portable: {:?}",
            output.errors
        );
    }

    #[test]
    fn wasm_rejects_node_start() {
        let output = check_wasm(r#"fn main() { Node.start("a@127.0.0.1:9000"); }"#);
        assert!(
            has_platform_limitation_error(&output),
            "Node::start should be a compile-time error on WASM; got errors: {:?}",
            output.errors
        );
        assert!(
            platform_error_contains(&output, "Distributed node"),
            "error message should mention the Distributed node feature; got: {:?}",
            output.errors
        );
    }

    #[test]
    fn wasm_rejects_node_connect() {
        let output = check_wasm(r#"fn main() { Node.connect("b@127.0.0.1:9001"); }"#);
        assert!(
            platform_error_contains(&output, "Distributed node"),
            "Node::connect should be a Distributed-node WASM error; got: {:?}",
            output.errors
        );
    }

    #[test]
    fn wasm_rejects_node_register_and_lookup() {
        // `Node::register` (actor-handle arg) and `Node::lookup` (Location result)
        // both ride the native registry transport and must fail closed too.
        let source = concat!(
            "actor Worker { receive fn ping() {} }\n",
            "fn main() {\n",
            "    let w = spawn Worker;\n",
            "    Node.register(\"w\", w);\n",
            "    let _ = Node.lookup(\"w\");\n",
            "}\n",
        );
        let output = check_wasm(source);
        let count = output
            .errors
            .iter()
            .filter(|e| {
                e.kind == TypeErrorKind::PlatformLimitation
                    && e.message.contains("Distributed node")
            })
            .count();
        assert!(
            count >= 2,
            "Node::register and Node::lookup should each fail closed on WASM; got errors: {:?}",
            output.errors
        );
    }

    #[test]
    fn native_node_calls_no_platform_error() {
        let source = concat!(
            "fn main() {\n",
            "    let config = NodeConfig.at(\"127.0.0.1:9000\");\n",
            "    let _ = Node.start(config);\n",
            "    let _ = Node.connect(\"127.0.0.1:9001\");\n",
            "}\n",
        );
        let output = check_native(source);
        assert!(
            !has_platform_limitation_error(&output),
            "Node:: calls must not emit PlatformLimitation on native; got: {:?}",
            output.errors
        );
        assert!(
            output.errors.is_empty(),
            "Node:: calls should typecheck cleanly on native; got: {:?}",
            output.errors
        );
    }

    // ── Ty::Error cascade-suppression regressions ────────────────────────────
    //
    // These tests verify that independent arg diagnostics are NOT suppressed
    // when the receiver/callee already has type Ty::Error.  Prior to the fix,
    // "bad arg" errors were silently dropped at every unknown-method `_` arm
    // and at `check_call_with_type` when called with a Ty::Error callee type.

    fn check_error_cascade(source: &str) -> Vec<TypeErrorKind> {
        let result = hew_parser::parse(source);
        assert!(
            result.errors.is_empty(),
            "parse errors: {:?}",
            result.errors
        );
        let mut checker = Checker::new(ModuleRegistry::new(vec![]));
        let output = checker.check_program(&result.program);
        output.errors.into_iter().map(|e| e.kind).collect()
    }

    #[test]
    fn bad_string_method_with_bad_arg_reports_both_errors() {
        // `s.nonexistent_method(undefined_arg)` must report BOTH:
        //   - "no method `nonexistent_method` on string"
        //   - "undefined variable `undefined_arg`"
        // Before the fix, only the first error was reported.
        let kinds =
            check_error_cascade(r"fn foo(s: string) { s.nonexistent_method(undefined_arg) }");
        assert!(
            kinds.contains(&TypeErrorKind::UndefinedMethod),
            "expected UndefinedMethod; got: {kinds:?}",
        );
        assert!(
            kinds.contains(&TypeErrorKind::UndefinedVariable),
            "expected UndefinedVariable (must not be cascade-suppressed); got: {kinds:?}",
        );
    }

    #[test]
    fn bad_vec_method_with_bad_arg_reports_both_errors() {
        // `v.nonexistent_method(undefined_arg)` on a Vec must report both errors.
        let kinds =
            check_error_cascade(r"fn foo(v: Vec<i64>) { v.nonexistent_method(undefined_arg) }");
        assert!(
            kinds.contains(&TypeErrorKind::UndefinedMethod),
            "expected UndefinedMethod; got: {kinds:?}",
        );
        assert!(
            kinds.contains(&TypeErrorKind::UndefinedVariable),
            "expected UndefinedVariable (must not be cascade-suppressed); got: {kinds:?}",
        );
    }

    #[test]
    fn bad_hashmap_method_with_bad_arg_reports_both_errors() {
        // `m.nonexistent_method(undefined_arg)` on a HashMap must report both errors.
        let kinds = check_error_cascade(
            r"fn foo(m: HashMap<string, i64>) { m.nonexistent_method(undefined_arg) }",
        );
        assert!(
            kinds.contains(&TypeErrorKind::UndefinedMethod),
            "expected UndefinedMethod; got: {kinds:?}",
        );
        assert!(
            kinds.contains(&TypeErrorKind::UndefinedVariable),
            "expected UndefinedVariable (must not be cascade-suppressed); got: {kinds:?}",
        );
    }

    #[test]
    fn error_typed_callable_still_checks_arg_errors() {
        // `let f = undefined_fn(); f(undefined_arg)` — when `f` has type Ty::Error
        // (because `undefined_fn` is unknown), the args to `f(...)` must still be
        // synthesized so `undefined_arg` errors are surfaced.
        let kinds =
            check_error_cascade(r"fn foo() { let f = undefined_fn(); let _ = f(undefined_arg); }");
        assert!(
            kinds.contains(&TypeErrorKind::UndefinedFunction),
            "expected UndefinedFunction for `undefined_fn`; got: {kinds:?}",
        );
        assert!(
            kinds.contains(&TypeErrorKind::UndefinedVariable),
            "expected UndefinedVariable (must not be cascade-suppressed); got: {kinds:?}",
        );
    }

    #[test]
    fn chained_bad_method_with_bad_arg_reports_arg_error() {
        // `s.bad_method().another_method(undefined_arg)` — the (Ty::Error, _) arm
        // already synthesizes args for chained calls, so `undefined_arg` SHOULD be
        // reported.  This test guards that the chained-call path is not regressed.
        let kinds = check_error_cascade(
            r"fn foo(s: string) { let _ = s.bad_method().another_method(undefined_arg); }",
        );
        assert!(
            kinds.contains(&TypeErrorKind::UndefinedMethod),
            "expected UndefinedMethod for `bad_method`; got: {kinds:?}",
        );
        assert!(
            kinds.contains(&TypeErrorKind::UndefinedVariable),
            "expected UndefinedVariable in chained call; got: {kinds:?}",
        );
    }

    #[test]
    fn simple_bad_method_chain_still_suppresses_duplicate_error() {
        // `s.bad_method().to_string()` — the `.to_string()` on the Ty::Error result
        // is correctly suppressed (not a new error). The (Ty::Error, _) arm must
        // NOT emit a duplicate diagnostic for the chained method.
        let kinds =
            check_error_cascade(r"fn foo(s: string) { let _ = s.bad_method().to_string(); }");
        assert_eq!(
            kinds,
            vec![TypeErrorKind::UndefinedMethod],
            "expected exactly [UndefinedMethod] — chain must stay suppressed; got: {kinds:?}",
        );
    }

    // ── Generated module classification projection ─────────────────────────

    #[test]
    fn native_only_wasm_modules_const_matches_rejection_table() {
        // Both projections are generated from native_only_modules in the
        // typed manifest. This test protects the consumer-facing shape and
        // proves every module classification points at a Reject feature.
        let mut from_const: Vec<&str> = crate::NATIVE_ONLY_WASM_MODULES.to_vec();
        from_const.sort_unstable();

        let mut from_table: Vec<&str> = crate::NATIVE_ONLY_WASM_MODULE_REJECTIONS
            .iter()
            .map(|rejection| {
                assert_eq!(
                    rejection.feature.disposition(),
                    crate::WasmFeatureDisposition::Reject,
                    "native-only module {} must map to a reject feature",
                    rejection.module
                );
                rejection.module
            })
            .collect();
        from_table.sort_unstable();

        assert_eq!(
            from_const, from_table,
            "generated module-name and typed-rejection projections must agree"
        );
    }

    #[test]
    fn usize_literal_range_follows_explicit_pointer_width_not_wasm_gate() {
        let over_u32 = hew_parser::parse("fn main() { let x: usize = 4294967296; let _ = x; }");
        assert!(over_u32.errors.is_empty(), "{:?}", over_u32.errors);

        let max_u32 = hew_parser::parse("fn main() { let x: usize = 4294967295; let _ = x; }");
        assert!(max_u32.errors.is_empty(), "{:?}", max_u32.errors);

        // Default width is 64-bit: 2^32 fits in usize.
        let mut default_checker = Checker::new(test_registry());
        let default_out = default_checker.check_program(&over_u32.program);
        assert_eq!(default_out.pointer_width, crate::PointerWidth::Bits64);
        assert!(
            default_out.errors.is_empty(),
            "64-bit usize must accept 4294967296; got: {:?}",
            default_out.errors
        );

        // Enabling wasm capability gates alone must NOT shrink pointer width.
        let mut wasm_gate_only = Checker::new(test_registry());
        wasm_gate_only.enable_wasm_target();
        let wasm_gate_out = wasm_gate_only.check_program(&over_u32.program);
        assert_eq!(wasm_gate_out.pointer_width, crate::PointerWidth::Bits64);
        assert!(
            wasm_gate_out.errors.is_empty(),
            "enable_wasm_target must not alter pointer width; got: {:?}",
            wasm_gate_out.errors
        );

        // Explicit 32-bit width rejects 2^32 and accepts u32::MAX.
        let mut bits32_checker = Checker::new(test_registry());
        bits32_checker.set_pointer_width(crate::PointerWidth::Bits32);
        let bits32_overflow = bits32_checker.check_program(&over_u32.program);
        assert_eq!(bits32_overflow.pointer_width, crate::PointerWidth::Bits32);
        assert!(
            !bits32_overflow.errors.is_empty(),
            "32-bit usize must reject 4294967296"
        );

        let bits32_ok = bits32_checker.check_program(&max_u32.program);
        assert_eq!(
            bits32_ok.pointer_width,
            crate::PointerWidth::Bits32,
            "pointer_width must survive reset_for_program"
        );
        assert!(
            bits32_ok.errors.is_empty(),
            "32-bit usize must accept 4294967295; got: {:?}",
            bits32_ok.errors
        );
    }
}
