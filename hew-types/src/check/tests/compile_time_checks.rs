//! Comprehensive positive and negative-control tests for compile-time
//! provable failure diagnostics.

#[allow(
    clippy::wildcard_imports,
    reason = "submodules mirror the legacy check namespace during the split"
)]
pub(super) use super::*;

fn check_with_stdlib_full(source: &str) -> (Vec<TypeError>, Vec<TypeError>) {
    parse_and_check_with_stdlib(source)
}

// ── Constant division/modulo by zero and out-of-range shifts ───────────

#[test]
fn rejects_constant_integer_div_and_mod_by_zero() {
    let output = check_source(
        "const ZERO: i64 = 0;
        fn main() {
            let x = 10;
            let _a = x / 0;
            let _b = x % 0;
            let _c = x / ZERO;
            let _d = x % (5 - 5);
            var y = 4;
            y /= 0;
            y %= ZERO;
        }",
    );
    let div_zero: Vec<_> = output
        .errors
        .iter()
        .filter(|e| e.kind == TypeErrorKind::DivisionByZero)
        .collect();
    assert_eq!(
        div_zero.len(),
        6,
        "expected 6 E_DIVISION_BY_ZERO errors, got: {:#?}",
        output.errors
    );
    assert!(div_zero
        .iter()
        .all(|e| e.kind.as_kind_str() == "E_DIVISION_BY_ZERO"));
}

#[test]
fn rejects_duration_div_and_mod_by_zero() {
    let output = check_source(
        "const ZERO_DUR: duration = 0s;
        fn main() {
            let d = 5s;
            let _a = d / 0s;
            let _b = d / ZERO_DUR;
            let _c = d / 0;
        }",
    );
    let div_zero: Vec<_> = output
        .errors
        .iter()
        .filter(|e| e.kind == TypeErrorKind::DivisionByZero)
        .collect();
    assert_eq!(
        div_zero.len(),
        3,
        "expected 3 E_DIVISION_BY_ZERO errors on duration, got: {:#?}",
        output.errors
    );
}

#[test]
fn allows_float_div_by_zero_and_runtime_int_divisors() {
    let output = check_source(
        "fn main() {
            let _nan = 0.0 / 0.0;
            let _inf = 1.0 / 0.0;
            let _ninf = -1.0 / 0.0;
            let runtime_zero = 0;
            let _r1 = 10 / runtime_zero;
            let _r2 = 10 % runtime_zero;
            let _ok = 10 / 2;
            let _short_or = true || (1 / 0 == 0);
            let _short_and = false && (1 / 0 == 0);
        }",
    );
    assert!(
        output.errors.is_empty(),
        "valid float div/0, runtime variables, and short-circuited dead branches must pass, got: {:#?}",
        output.errors
    );
}

#[test]
fn rejects_constant_shift_out_of_range() {
    let output = check_source(
        "const TOO_BIG: i64 = 64;
        fn main() {
            let a: i64 = 1;
            let _s1 = a << 64;
            let _s2 = a >> -1;
            let _s3 = a << TOO_BIG;
            let b: i32 = 1;
            let _s4 = b << 32;
            let c: u8 = 1;
            let _s5 = c >> 8;
            var d: i16 = 1;
            d <<= 16;
            d >>= -2;
        }",
    );
    let shift_errs: Vec<_> = output
        .errors
        .iter()
        .filter(|e| e.kind == TypeErrorKind::ShiftOverflow)
        .collect();
    assert_eq!(
        shift_errs.len(),
        7,
        "expected 7 E_SHIFT_OVERFLOW errors, got: {:#?}",
        output.errors
    );
    assert!(shift_errs
        .iter()
        .all(|e| e.kind.as_kind_str() == "E_SHIFT_OVERFLOW"));
}

#[test]
fn allows_valid_boundary_shifts_and_runtime_shift_counts() {
    let output = check_source(
        "fn main() {
            let a: i64 = 1;
            let _s1 = a << 0;
            let _s2 = a << 63;
            let b: i32 = 1;
            let _s3 = b << 31;
            let c: u8 = 1;
            let _s4 = c << 7;
            let runtime_shift = 64;
            let _s5 = a << runtime_shift;
        }",
    );
    assert!(
        output.errors.is_empty(),
        "valid shift boundaries and runtime variables must pass, got: {:#?}",
        output.errors
    );
}

// ── Invalid constant Duration in scope within, select after, mailbox ───

#[test]
fn rejects_non_positive_scope_within_and_negative_select_or_timer_durations() {
    let output = check_source(
        "const ZERO: duration = 0ms;
        const NEG: duration = -5ms;
        actor Ticker {
            receive fn start() {
                let _ = mailbox(self, after: -1ms).tick();
                let _ = mailbox(self, after: 1ms, overdue: NEG).tick();
            }
            receive fn tick() {}
        }
        fn main() {
            let _a = scope within 0s { 1 } handle _ { 0 };
            let _b = scope within ZERO { 1 } handle _ { 0 };
            let _c = scope within -10ms { 1 } handle _ { 0 };
            let _d = scope {
                let t = fork { 1 };
                select {
                    v from t => v,
                    after -1ms => 0,
                }
            };
            let _e = scope {
                let t = fork { 1 };
                select {
                    v from t => v,
                    after NEG => 0,
                }
            };
        }",
    );
    let dur_errs: Vec<_> = output
        .errors
        .iter()
        .filter(|e| e.kind == TypeErrorKind::InvalidDuration)
        .collect();
    assert_eq!(
        dur_errs.len(),
        7,
        "expected 7 E_INVALID_DURATION errors, got: {:#?}",
        output.errors
    );
    assert!(dur_errs
        .iter()
        .all(|e| e.kind.as_kind_str() == "E_INVALID_DURATION"));
}

#[test]
fn allows_valid_positive_and_zero_poll_durations() {
    let output = check_source(
        "const POS: duration = 10ms;
        actor Ticker {
            receive fn start() {
                let _ = mailbox(self, after: 0ms).tick();
                let _ = mailbox(self, after: POS, overdue: 1ms).tick();
            }
            receive fn tick() {}
        }
        fn main() {
            let _a = scope within 1ms { 1 } handle _ { 0 };
            let _b = scope within POS { 1 } handle _ { 0 };
            let _c = scope {
                let t = fork { 1 };
                select {
                    v from t => v,
                    after 0ms => 0,
                }
            };
            let dyn_dur = -1ms;
            let _d = scope within dyn_dur { 1 } handle _ { 0 };
        }",
    );
    assert!(
        output.errors.is_empty(),
        "valid positive durations, select after 0ms, timer after 0ms, and runtime durations must pass, got: {:#?}",
        output.errors
    );
}

// ── Constant negative index and const-bound OOB on Array ───────────────

#[test]
fn rejects_negative_constant_index_across_builtins_and_const_array_oob() {
    let output = check_source(
        r#"const NEG: i64 = -1;
        const OOB: i64 = 3;
        fn check_slice(sl: [i64]) -> i64 {
            sl[-1]
        }
        fn main() {
            let arr: [i64; 3] = [1, 2, 3];
            let _a1 = arr[OOB];
            let _a2 = arr[NEG];
            let _a3 = arr[1 + 2];
            let v: Vec<i64> = [10, 20];
            let _v1 = v[-1];
            let _v2 = v[NEG];
            let s = "abc";
            let _s1 = s[-1];
            let b = b"xyz";
            let _b1 = b[-2];
            let _ = check_slice;
        }"#,
    );
    let idx_errs: Vec<_> = output
        .errors
        .iter()
        .filter(|e| e.kind == TypeErrorKind::IndexOutOfRange)
        .collect();
    assert_eq!(
        idx_errs.len(),
        8,
        "expected 8 E_INDEX_OUT_OF_RANGE errors, got: {:#?}",
        output.errors
    );
}

#[test]
fn allows_valid_const_array_index_runtime_negative_and_hashmap_negative_key() {
    let output = check_source(
        r#"const VALID: i64 = 2;
        fn main() {
            let arr: [i64; 3] = [1, 2, 3];
            let _ok = arr[VALID];
            let v: Vec<i64> = [10, 20];
            let idx = -1;
            let _dyn = v[idx];
            var m: HashMap<i64, string> = HashMap.new();
            m.insert(-1, "neg");
            let _k = m[-1];
        }"#,
    );
    assert!(
        output.errors.is_empty(),
        "valid const array index, runtime index, and HashMap negative key must pass, got: {:#?}",
        output.errors
    );
}

// ── Stdlib literal/constant argument validation ─────────────────

#[test]
fn warns_on_invalid_stdlib_string_literals_and_accepts_valid_ones() {
    let source = r#"
import std.text.regex;
import std.metrics;
import std.os;
import std.time.cron;
import std.net.url;
import std.net.ipnet;
import std.text.semver;
import std.time.datetime;

const BAD_REGEX: string = "[unclosed";

fn main() {
    // Invalid literals — each should emit InvalidStdlibLiteral warning.
    let _r1 = regex.new("[unclosed");
    let _r2 = regex.new(BAD_REGEX);
    let _m1 = metrics.counter("123bad");
    let _m2 = metrics.gauge("heap.live_bytes");
    let _m3 = metrics.histogram("heap_live_bytes");
    let _m4 = metrics.counter("swim.alive");
    let _m5 = metrics.counter("actors.attributed_turns_by_handler_total");
    let _o1 = os.set_env("", "val");
    let _o2 = os.set_env("A=B", "val");
    let _o3 = os.remove_env("");
    let _c1 = cron.parse("not a cron");
    let _c2 = cron.parse("*/0 * * * *");
    let _u1 = url.parse("not-a-url");
    let _u2 = url.parse("http://example.com:99999/path");
    let _i1 = ipnet.cidr_contains("bad-cidr", "10.0.0.1");
    let _i2 = ipnet.cidr_contains("10.0.0.0/8", "bad-ip");
    let _i3 = ipnet.cidr_hosts("10.0.0.0/33");
    let _sv1 = semver.parse("1.2");
    let _sv2 = semver.parse("01.2.3");
    let _dt1 = datetime.format(timestamp.from_unix_secs(0), "%Q");
    let _dt2 = datetime.parse("2025-01-01", "%Y-%Z");

    // Valid literals — zero warnings expected.
    let _ok_r = regex.new("[a-z]+");
    let _ok_m = metrics.counter("app.requests.total");
    let _ok_m2 = metrics.counter("actor_turns_by_handler_total");
    let _ok_o = os.set_env("APP_MODE", "prod");
    let _ok_c1 = cron.parse("*/5 * * * *");
    let _ok_c2 = cron.parse("@daily");
    let _ok_u = url.parse("https://example.com:8443/v1?a=1#frag");
    let _ok_i = ipnet.cidr_contains("10.0.0.0/8", "10.1.2.3");
    let _ok_sv = semver.parse("1.2.3-alpha.1+build.42");
    let _ok_dt = datetime.format(timestamp.from_unix_secs(0), "%Y-%m-%dT%H:%M:%S");
}
"#;
    let (errors, warnings) = check_with_stdlib_full(source);
    assert!(errors.is_empty(), "unexpected errors: {errors:#?}");
    let stdlib_warnings: Vec<_> = warnings
        .iter()
        .filter(|w| w.kind == TypeErrorKind::Lint(LintId::InvalidStdlibLiteral))
        .collect();
    assert_eq!(
        stdlib_warnings.len(),
        21,
        "expected 21 invalid_stdlib_literal warnings, got {}:\n{:#?}",
        stdlib_warnings.len(),
        stdlib_warnings
    );
}

#[test]
fn accepts_leading_zero_cidr_prefixes_and_ignored_url_whitespace() {
    let (errors, warnings) = check_with_stdlib_full(
        r#"
import std.net.ipnet;
import std.net.url;

fn main() {
    let _network = ipnet.cidr_contains("10.0.0.0/08", "10.1.2.3");
    let _padded = ipnet.cidr_contains("010.0.0.0/8", "10.1.2.3");
    let _v6 = ipnet.cidr_hosts("2001:db8::/032");
    let _url = url.parse("ht\ttp\ns://example.com:8\r080/path");
}
"#,
    );
    assert!(errors.is_empty(), "{errors:#?}");
    assert!(
        warnings
            .iter()
            .all(|warning| warning.kind != TypeErrorKind::Lint(LintId::InvalidStdlibLiteral)),
        "{warnings:#?}"
    );

    let (errors, warnings) = check_with_stdlib_full(
        r#"
import std.net.ipnet;

fn main() {
    let _bad_v4 = ipnet.cidr_hosts("10.0.0.0/008");
    let _bad_v6 = ipnet.cidr_hosts("2001:db8::/0032");
}
"#,
    );
    assert!(errors.is_empty(), "{errors:#?}");
    let stdlib_warnings: Vec<_> = warnings
        .iter()
        .filter(|warning| warning.kind == TypeErrorKind::Lint(LintId::InvalidStdlibLiteral))
        .collect();
    assert_eq!(stdlib_warnings.len(), 2, "{stdlib_warnings:#?}");
}

#[test]
fn checks_numeric_bounds_and_errors_on_panicking_protobuf_field() {
    let source = r#"
import std.encoding.protobuf;
import std.stream;
import std.cache;
import std.net.tls;
import std.net.smtp;
import std.net.http.server;
import std.random;
import std.crypto.password;
import std.semaphore;

const BAD_FIELD: i64 = 0;
const NEG_SEM: i64 = -1;

fn check_http(req: server.Request) {
    let _ = req.respond_text(999, "bad");
}

fn check_http_ok(req: server.Request) {
    let _ = req.respond_text(200, "ok");
}

fn main() {
    // Hard errors: protobuf field numbers outside 1..=536870911 panic at run time.
    let msg = protobuf.new();
    msg.set_varint(0, 42);
    let _ = msg.get_string(536870912);
    let _ = msg.has_field(BAD_FIELD);
    msg.set_varint(1, 42);
    msg.close();

    // Warnings: fallible stdlib constructors/functions with provably invalid bounds.
    let _p1 = stream.pipe<i64>(-1);
    let _p_ok = stream.pipe<i64>(0);
    let _fw1 = stream.FixedWidth.new(0);
    let _fw_ok = stream.FixedWidth.new(4);
    let _c1: Result<cache.Cache<string, i64>, cache.CacheError> = cache.new(capacity: .Some(-1));
    let _c2: Result<cache.Cache<string, i64>, cache.CacheError> = cache.new(ttl: .Some(-5s));
    let _c_ok: Result<cache.Cache<string, i64>, cache.CacheError> = cache.new(capacity: .Some(0), ttl: .Some(0s));
    let _s1 = smtp.connect("localhost", 70000, "u", "p");
    let _s_ok = smtp.connect("localhost", 587, "u", "p");
    let _t1 = tls.connect("localhost", -1, tls.TlsOptions.default());
    let _r1 = random.randint(10, 5);
    let _r2 = random.randint(5, 5);
    let _r_ok = random.randint(0, 10);
    var rng = random.Rng.new(42);
    let _r3 = rng.range(10, 5);
    let _r3_ok = rng.range(0, 10);
    let _pw1 = password.hash_custom("secret", 0);
    let _pw_ok = password.hash_custom("secret", 4);
    let _sem_bad = semaphore.new(NEG_SEM);
    let _ = check_http;
    let _ = check_http_ok;
}
"#;
    let (errors, warnings) = check_with_stdlib_full(source);
    let proto_errs: Vec<_> = errors
        .iter()
        .filter(|e| e.kind == TypeErrorKind::InvalidStdlibArgument)
        .collect();
    assert_eq!(
        proto_errs.len(),
        3,
        "expected 3 E_INVALID_STDLIB_ARG errors on protobuf.Message, got: {errors:#?}"
    );
    let stdlib_warnings: Vec<_> = warnings
        .iter()
        .filter(|w| w.kind == TypeErrorKind::Lint(LintId::InvalidStdlibLiteral))
        .collect();
    assert_eq!(
        stdlib_warnings.len(),
        11,
        "expected 11 invalid_stdlib_literal warnings, got {}:\n{:#?}",
        stdlib_warnings.len(),
        stdlib_warnings
    );
    let sem_warnings: Vec<_> = warnings
        .iter()
        .filter(|w| w.kind == TypeErrorKind::Lint(LintId::SemaphoreProgress))
        .collect();
    assert_eq!(
        sem_warnings.len(),
        1,
        "expected 1 semaphore_progress warning for const NEG_SEM, got: {sem_warnings:#?}"
    );
}

// ── Dead recovery on infallible Result<T, Never> ───────────────────────

#[test]
fn warns_on_handle_and_try_over_infallible_result_never() {
    let source = "
fn infallible() -> Result<i64, Never> {
    .Ok(42)
}

fn fallible() -> Result<i64, string> {
    .Ok(42)
}

fn use_handle() -> i64 {
    let a = infallible() handle _ { 0 };
    let b = fallible() handle _ { 0 };
    a + b
}

fn use_try_never() -> i64 fails Never {
    infallible()?
}

fn use_try_fallible() -> i64 fails string {
    fallible()?
}

fn main() {
    let _ = use_handle();
    let _ = use_try_never();
    let _ = use_try_fallible();
}
";
    let output = check_source(source);
    assert!(
        output.errors.is_empty(),
        "unexpected errors: {:#?}",
        output.errors
    );
    let dead_warnings: Vec<_> = output
        .warnings
        .iter()
        .filter(|w| w.kind == TypeErrorKind::Lint(LintId::DeadErrorHandler))
        .collect();
    assert_eq!(
        dead_warnings.len(),
        2,
        "expected 2 dead_error_handler warnings (1 handle + 1 ?), got: {dead_warnings:#?}"
    );
}

#[test]
fn respects_hew_allow_suppression() {
    let source = "
fn infallible() -> Result<i64, Never> {
    .Ok(42)
}

fn main() {
    // hew:allow(dead_error_handler)
    let _ = infallible() handle _ { 0 };
}
";
    let parsed = hew_parser::parse(source);
    assert!(
        parsed.errors.is_empty(),
        "parse errors: {:?}",
        parsed.errors
    );
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let mut sources = LintSources::new();
    sources.set_root(source);
    checker.set_lint_sources(sources);
    let output = checker.check_program(&parsed.program);
    assert!(
        output.errors.is_empty(),
        "unexpected errors: {:#?}",
        output.errors
    );
    let dead_warnings: Vec<_> = output
        .warnings
        .iter()
        .filter(|w| w.kind == TypeErrorKind::Lint(LintId::DeadErrorHandler))
        .collect();
    assert!(
        dead_warnings.is_empty(),
        "hew:allow(dead_error_handler) should suppress warning, got: {dead_warnings:#?}"
    );
}
