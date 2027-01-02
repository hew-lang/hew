//! End-to-end tests for `hew check --show-costs` (text, JSON, WASI).

use crate::support;

use std::process::Command;

use serde_json::Value;
use support::{describe_output, hew_binary, require_codegen, strip_ansi};

fn write_fixture(name: &str, content: &str) -> (tempfile::TempDir, std::path::PathBuf) {
    let dir = support::tempdir();
    let path = dir.path().join(name);
    std::fs::write(&path, content).expect("write fixture");
    (dir, path)
}

#[test]
#[expect(
    clippy::too_many_lines,
    reason = "verifies text, structured JSON, and plain diagnostic JSON on one fixture"
)]
fn show_costs_text_and_json_cover_waits_copies_and_closes() {
    let source = "\
#[resource]
type Lease {
    id: i64;
}

impl Lease {
    fn close(consume self) {
        println(self.id);
    }
}

actor Printer {
    receive fn print_message(msg: string) -> i64 {
        msg.len()
    }
}

fn work(early: bool) {
    let lease = Lease { id: 1 };
    if early {
        return;
    }
    let printer = spawn Printer;
    let greeting = \"hello\";
    let _ = printer
        .print_message(
            greeting
        );
    println(greeting);
    println(lease.id);
}

fn main() {
    work(false);
}
";
    let (_dir, path) = write_fixture("service.hew", source);
    let path_str = path.to_str().unwrap();

    // 1. Human-readable text output
    let text_out = Command::new(hew_binary())
        .args(["check", "--show-costs", path_str])
        .output()
        .expect("hew binary must run");
    assert!(
        text_out.status.success(),
        "hew check --show-costs failed:\n{}",
        describe_output(&text_out)
    );
    let stdout = strip_ansi(&String::from_utf8_lossy(&text_out.stdout));
    assert!(
        stdout.contains("copy ") && stdout.contains("retain string"),
        "expected retain copy in text output:\n{stdout}"
    );
    assert!(
        stdout.contains("wait — Printer.print_message completion"),
        "expected actor wait in text output:\n{stdout}"
    );
    assert!(
        stdout.contains("close lease — Lease.close, early return"),
        "expected early return close in text output:\n{stdout}"
    );
    assert!(
        stdout.contains("close lease — Lease.close, scope exit"),
        "expected scope exit close in text output:\n{stdout}"
    );

    // 2. Structured JSON output (`--show-costs --format json`)
    let json_out = Command::new(hew_binary())
        .args(["check", "--show-costs", "--format", "json", path_str])
        .output()
        .expect("hew binary must run");
    assert!(
        json_out.status.success(),
        "hew check --show-costs --format json failed:\n{}",
        describe_output(&json_out)
    );
    let json_stdout = String::from_utf8_lossy(&json_out.stdout);
    let parsed: Value = serde_json::from_str(&json_stdout).unwrap_or_else(|err| {
        panic!("invalid JSON from --show-costs --format json: {err}\n{json_stdout}")
    });
    let events = parsed["events"].as_array().expect("events array");
    assert!(parsed["diagnostics"].is_array(), "diagnostics array");
    let ask_line = source
        .lines()
        .position(|l| l.contains("let _ = printer"))
        .unwrap()
        + 1;
    let arg_line = source.lines().position(|l| l.trim() == "greeting").unwrap() + 1;
    assert!(
        events.iter().any(|e| {
            e["category"] == "wait"
                && e["action"] == "actor_ask"
                && e["generated"] == false
                && e["span"]["start_line"]
                    .as_u64()
                    .is_some_and(|line| line >= ask_line as u64 && line < arg_line as u64)
        }),
        "expected multiline ask wait attributed to invocation lines {ask_line}..{arg_line}: {events:#?}"
    );
    assert!(
        events.iter().any(|e| {
            e["category"] == "copy"
                && e["action"] == "retain"
                && e["subject"] == "greeting"
                && e["generated"] == false
        }),
        "expected retain event for live greeting: {events:#?}"
    );
    assert!(
        events.iter().any(|e| {
            e["category"] == "close"
                && e["action"] == "early_return_close"
                && e["subject"] == "lease"
        }),
        "expected early_return_close event: {events:#?}"
    );
    assert!(
        events.iter().any(|e| {
            e["category"] == "close" && e["action"] == "scope_exit_close" && e["subject"] == "lease"
        }),
        "expected scope_exit_close event: {events:#?}"
    );

    // 3. Plain `--format json` without `--show-costs` remains a diagnostic array.
    let plain_json = Command::new(hew_binary())
        .args(["check", "--format", "json", path_str])
        .output()
        .expect("hew binary must run");
    assert!(plain_json.status.success());
    let plain_val: Value =
        serde_json::from_str(&String::from_utf8_lossy(&plain_json.stdout)).unwrap();
    assert!(
        plain_val.is_array(),
        "plain `hew check --format json` must stay a JSON array: {plain_val}"
    );
}

#[test]
#[expect(
    clippy::too_many_lines,
    reason = "verifies native-vs-WASI parity on one fixture"
)]
fn show_costs_supports_wasi_target_with_native_parity() {
    let source = "\
#[resource]
type Lease {
    id: i64;
}

impl Lease {
    fn close(consume self) {
        println(self.id);
    }
}

fn main() {
    let lease = Lease { id: 1 };
    let greeting = \"hello\";
    let moved = greeting;
    let live = \"world\";
    let alias = live;
    var items: Vec<string> = [\"a\"];
    let items2 = items.clone();
    items.push(\"b\");
    println(moved);
    println(live);
    println(alias);
    println(items.len() + items2.len() + lease.id);
}
";
    let (_dir, path) = write_fixture("wasi_cost.hew", source);
    let path_str = path.to_str().unwrap();

    let native_out = Command::new(hew_binary())
        .args(["check", "--show-costs", "--format", "json", path_str])
        .output()
        .expect("hew binary must run");
    assert!(
        native_out.status.success(),
        "native --show-costs failed:\n{}",
        describe_output(&native_out)
    );
    let wasi_out = Command::new(hew_binary())
        .args([
            "check",
            "--show-costs",
            "--format",
            "json",
            "--target",
            "wasm32-wasip1",
            path_str,
        ])
        .output()
        .expect("hew binary must run");
    assert!(
        wasi_out.status.success(),
        "hew check --show-costs --target wasm32-wasip1 failed:\n{}",
        describe_output(&wasi_out)
    );
    let native_json: Value =
        serde_json::from_str(&String::from_utf8_lossy(&native_out.stdout)).unwrap();
    let wasi_json: Value =
        serde_json::from_str(&String::from_utf8_lossy(&wasi_out.stdout)).unwrap();
    let native_events = native_json["events"].as_array().unwrap();
    let wasi_events = wasi_json["events"].as_array().unwrap();

    assert!(
        !wasi_events.is_empty(),
        "WASI cost report must not be empty"
    );
    assert!(
        wasi_events.iter().any(|e| {
            e["generated"] == false
                && e["action"] == "retain"
                && e["subject"] == "live"
                && e["type"] == "string"
        }),
        "expected retain on live string under WASI: {wasi_events:#?}"
    );
    assert!(
        wasi_events.iter().any(|e| {
            e["generated"] == false
                && e["action"] == "retain"
                && e["subject"] == "items"
                && e["type"] == "Vec<string>"
        }),
        "expected retain on Vec<string>.clone() under WASI: {wasi_events:#?}"
    );
    assert!(
        wasi_events.iter().any(|e| {
            e["generated"] == false
                && e["action"] == "conditional_detach"
                && e["subject"] == "items"
        }),
        "expected conditional_detach on items.push under WASI: {wasi_events:#?}"
    );
    assert!(
        wasi_events.iter().any(|e| {
            e["generated"] == false && e["action"] == "scope_exit_close" && e["subject"] == "lease"
        }),
        "expected scope_exit_close on lease under WASI: {wasi_events:#?}"
    );
    assert!(
        !wasi_events.iter().any(|e| {
            e["generated"] == false
                && e["category"] == "copy"
                && e["action"] == "retain"
                && e["subject"] == "greeting"
        }),
        "moved dead string must not report retain under WASI either: {wasi_events:#?}"
    );
    assert_eq!(
        native_events, wasi_events,
        "native and WASI cost reports must match identically"
    );
}

#[test]
fn show_costs_json_on_error_emits_consistent_envelope_and_exits_nonzero() {
    // 1. Type error
    let (_dir, path) = write_fixture("bad_type.hew", "fn main() { let x: i64 = \"oops\"; }\n");
    let out = Command::new(hew_binary())
        .args([
            "check",
            "--show-costs",
            "--format",
            "json",
            path.to_str().unwrap(),
        ])
        .output()
        .expect("hew binary must run");
    assert_eq!(out.status.code(), Some(1));
    let parsed: Value = serde_json::from_str(&String::from_utf8_lossy(&out.stdout)).unwrap();
    assert_eq!(parsed["events"].as_array().map(Vec::len), Some(0));
    let diags = parsed["diagnostics"]
        .as_array()
        .expect("error envelope has diagnostics array");
    assert!(diags.iter().any(|d| d["code"] == "E_TYPE_MISMATCH"));

    // 2. SIR ownership error
    let own_err = "\
#[resource]
type Tok { id: i64; }
impl Tok { fn close(consume self) { println(self.id); } }
fn main() {
    var m: HashMap<string, Tok> = HashMap.new();
    m.insert(\"a\", Tok { id: 1 });
    match m.get(\"a\") {
        Option.Some(t) => {
            m.insert(\"b\", Tok { id: 2 });
            println(t.id);
        }
        Option.None => println(\"none\"),
    }
}
";
    let (_dir2, path2) = write_fixture("bad_own.hew", own_err);
    let out2 = Command::new(hew_binary())
        .args([
            "check",
            "--show-costs",
            "--format",
            "json",
            path2.to_str().unwrap(),
        ])
        .output()
        .expect("hew binary must run");
    assert_eq!(out2.status.code(), Some(1));
    let parsed2: Value = serde_json::from_str(&String::from_utf8_lossy(&out2.stdout)).unwrap();
    assert_eq!(parsed2["events"].as_array().map(Vec::len), Some(0));
    let diags2 = parsed2["diagnostics"]
        .as_array()
        .expect("SIR error envelope has diagnostics array");
    assert!(diags2.iter().any(|d| d["code"] == "E_OWN_CONSUME_BORROWED"));
}

fn emit_debug_ir(path: &std::path::Path) -> String {
    let obj_path = path.with_extension("o");
    let ir_out = Command::new(hew_binary())
        .args([
            "build",
            "-g",
            "--emit-obj",
            "--emit-llvm",
            "-o",
            obj_path.to_str().unwrap(),
            path.to_str().unwrap(),
        ])
        .output()
        .expect("hew build -g --emit-obj --emit-llvm must run");
    assert!(
        ir_out.status.success(),
        "hew build -g --emit-obj --emit-llvm failed:\n{}",
        describe_output(&ir_out)
    );
    std::fs::read_to_string(path.with_extension("ll")).expect("emitted LLVM IR file must exist")
}

/// Parse `!N = !DILocation(line: L, ...)` metadata from LLVM IR and extract
/// `(resolved_line, instruction)` pairs for every `call` / `invoke` inside a
/// `define ... { ... }` body. Matching each check against the exact `DILocation`
/// line prevents `declare` prototypes, glue functions (`hew.val.clone.*`), or
/// calls on sibling lines from satisfying a check.
fn llvm_defined_calls_with_lines(ir: &str) -> Vec<(Option<usize>, &str)> {
    let mut dbg_lines = rustc_hash::FxHashMap::<u32, usize>::default();
    for line in ir.lines() {
        let trimmed = line.trim();
        let Some(rest) = trimmed.strip_prefix('!') else {
            continue;
        };
        let Some((id_str, rhs)) = rest.split_once(" = ") else {
            continue;
        };
        let Ok(id) = id_str.parse::<u32>() else {
            continue;
        };
        let rhs = rhs.strip_prefix("distinct ").unwrap_or(rhs);
        if let Some(after_loc) = rhs.strip_prefix("!DILocation(") {
            if let Some(after_line) = after_loc.strip_prefix("line: ") {
                let digits: String = after_line
                    .chars()
                    .take_while(char::is_ascii_digit)
                    .collect();
                // Line 0 marks compiler-made code, which CodeView needs.
                if let Some(line_no) = digits.parse().ok().filter(|&line| line != 0) {
                    dbg_lines.insert(id, line_no);
                }
            }
        }
    }

    let mut calls = Vec::new();
    let mut in_define = false;
    for line in ir.lines() {
        let trimmed = line.trim();
        if trimmed.starts_with("define ") {
            in_define = true;
            continue;
        }
        if in_define {
            if trimmed == "}" {
                in_define = false;
                continue;
            }
            if trimmed.contains("call ") || trimmed.contains("invoke ") {
                let dbg_line = trimmed.split(", !dbg !").nth(1).and_then(|after| {
                    let digits: String = after.chars().take_while(char::is_ascii_digit).collect();
                    digits
                        .parse::<u32>()
                        .ok()
                        .and_then(|id| dbg_lines.get(&id).copied())
                });
                calls.push((dbg_line, trimmed));
            }
        }
    }
    calls
}

fn has_ir_call_at_line(calls: &[(Option<usize>, &str)], line: usize, needle: &str) -> bool {
    calls
        .iter()
        .any(|(dbg_line, call)| *dbg_line == Some(line) && call.contains(needle))
}

fn line_of(source: &str, needle: &str) -> usize {
    source
        .lines()
        .position(|line| line.contains(needle))
        .unwrap_or_else(|| panic!("source missing line containing `{needle}`"))
        + 1
}

struct IrCostCheck {
    snippet: &'static str,
    action: &'static str,
    subject: Option<&'static str>,
    ty: &'static str,
    conditional: bool,
    ir_needle: &'static str,
}

#[test]
#[expect(
    clippy::too_many_lines,
    reason = "verifies site-specific cost classifications against defined LLVM IR calls"
)]
fn show_costs_classifications_match_emitted_llvm_ir() {
    assert!(
        llvm_defined_calls_with_lines("declare ptr @hew_vec_clone_owned(ptr)\n").is_empty(),
        "declare lines must never satisfy defined call checks"
    );
    assert!(
        !has_ir_call_at_line(
            &llvm_defined_calls_with_lines(
                "define internal void @hew.val.clone.arr() {\n  call ptr @hew_array_clone(ptr null)\n}\n"
            ),
            10,
            "@hew_array_clone("
        ),
        "glue calls without a matching !dbg DILocation must never satisfy a line check"
    );

    let source = "\
#[resource]
type Lease {
    id: i64;
}

impl Lease {
    fn close(consume self) {
        println(self.id);
    }
}

type Pt {
    x: i64;
    tag: string;
}

impl Clone for Pt {
    fn clone(self) -> Pt {
        Pt { x: self.x + 1, tag: self.tag }
    }
}

gen fn count(n: i64) -> i64 {
    var i = 0;
    while i < n {
        yield i;
        i = i + 1;
    }
}

actor A {
    receive fn f(n: i64) -> i64 { n }
}

actor C {
    let a: A;
    let b: A;
    receive fn pick(n: i64) -> i64 {
        let w = select {
            r from a.f(1) => match r { .Ok(v) => v, .Err(_) => -1, }
            r from b.f(2) => match r { .Ok(v) => v, .Err(_) => -2, }
        };
        w + n
    }
}

fn main() {
    var m: HashMap<string, string> = HashMap.new();
    m.insert(\"a\", \"b\");
    let m2 = m.clone();
    let ks = m.keys();
    var set: HashSet<string> = HashSet.new();
    set.insert(\"k\");
    let set2 = set.clone();
    let v: Vec<string> = [\"x\", \"y\"];
    let v2 = v.clone();
    var dst: Vec<string> = [\"first\"];
    dst.append(v);
    let sl = v[0..1];
    let arr: [string; 2] = [\"p\", \"q\"];
    let arr2 = arr;
    let nums: [i64; 3] = [1, 2, 3];
    let nums2 = nums;
    println(v[0]);
    println(arr[0]);
    let kept = [v[0]];
    let held = [arr[0]];
    println(m[\"a\"]);
    let kept_value = [m[\"a\"]];
    let _ = m.get(\"a\");
    let s1 = \"hello\";
    let s0 = \"hi\" + s1;
    let s2 = s1 + \"!\";
    let b1: bytes = b\"ab\";
    let b2 = b1 + b\"cd\";
    let b0 = b1[0..0];
    let l = Lease { id: 3 };
    l.close();
    var rl = Lease { id: 4 };
    rl = Lease { id: 5 };
    let p = Pt { x: 1, tag: \"t\" };
    let q = p.clone();
    let r = p;
    for x in count(2) {
        println(x);
    }
    let c = spawn C { a: spawn A, b: spawn A };
    let _ = c.pick(1);
    println(kept.len() + held.len() + kept_value.len() + m2.len() + ks.len() + set2.len() + v2.len() + dst.len() + sl.len() + arr2.len() + nums[0] + nums2[0] + s1.len() + s0.len() + s2.len() + b2.len() + b0.len() + rl.id + q.x + r.x + p.x);
}
";
    let (_dir, path) = write_fixture("cost_vs_ir.hew", source);
    let path_str = path.to_str().unwrap();

    // 1. Collect cost report JSON.
    let cost_out = Command::new(hew_binary())
        .args(["check", "--show-costs", "--format", "json", path_str])
        .output()
        .expect("hew check --show-costs must run");
    assert!(
        cost_out.status.success(),
        "hew check --show-costs failed:\n{}",
        describe_output(&cost_out)
    );
    let parsed: Value = serde_json::from_str(&String::from_utf8_lossy(&cost_out.stdout)).unwrap();
    let events = parsed["events"].as_array().expect("events array");

    // 2. Emit LLVM IR with debug locations (`-g --emit-obj --emit-llvm`).
    let ir = emit_debug_ir(&path);
    let ir_calls = llvm_defined_calls_with_lines(&ir);

    // 3. Cross-check each site-specific cost event directly against actual
    //    `call` / `invoke` instructions inside defined LLVM IR bodies.
    let checks = [
        // Collection & array retains -> refcount retain calls in defined IR
        IrCostCheck {
            snippet: "let v2 = v.clone();",
            action: "retain",
            subject: Some("v"),
            ty: "Vec<string>",
            conditional: false,
            ir_needle: "@hew_vec_clone_owned(",
        },
        IrCostCheck {
            snippet: "let m2 = m.clone();",
            action: "retain",
            subject: Some("m"),
            ty: "HashMap<string, string>",
            conditional: false,
            ir_needle: "@hew_hashmap_clone_layout(",
        },
        IrCostCheck {
            snippet: "let set2 = set.clone();",
            action: "retain",
            subject: Some("set"),
            ty: "HashSet<string>",
            conditional: false,
            ir_needle: "@hew_hashset_clone_layout(",
        },
        IrCostCheck {
            snippet: "let arr2 = arr;",
            action: "retain",
            subject: Some("arr"),
            ty: "[string; 2]",
            conditional: false,
            ir_needle: "@hew_array_clone(",
        },
        IrCostCheck {
            snippet: "let nums2 = nums;",
            action: "retain",
            subject: Some("nums"),
            ty: "[i64; 3]",
            conditional: false,
            ir_needle: "@hew_array_clone(",
        },
        // Managed-read lines -> managed get-clone calls in defined IR
        IrCostCheck {
            snippet: "let kept = [v[0]];",
            action: "retain",
            subject: Some("v"),
            ty: "string",
            conditional: false,
            ir_needle: "@hew_vec_get_clone_managed(",
        },
        IrCostCheck {
            snippet: "let held = [arr[0]];",
            action: "retain",
            subject: Some("arr"),
            ty: "string",
            conditional: false,
            ir_needle: "@hew_vec_get_clone_managed(",
        },
        IrCostCheck {
            snippet: "let kept_value = [m[\"a\"]];",
            action: "retain",
            subject: Some("m"),
            ty: "string",
            conditional: false,
            ir_needle: "@hew_hashmap_probe_get_clone_checked(",
        },
        IrCostCheck {
            snippet: "let _ = m.get(\"a\");",
            action: "retain",
            subject: Some("m"),
            ty: "string",
            conditional: true,
            ir_needle: "@hew_hashmap_probe_get_clone_checked(",
        },
        // Vec.append emits both destination conditional detach and element copy
        IrCostCheck {
            snippet: "dst.append(v);",
            action: "conditional_detach",
            subject: Some("dst"),
            ty: "Vec<string>",
            conditional: true,
            ir_needle: "@hew_vec_append_managed(",
        },
        IrCostCheck {
            snippet: "dst.append(v);",
            action: "element_copy",
            subject: Some("dst"),
            ty: "Vec<string>",
            conditional: false,
            ir_needle: "@hew_vec_append_managed(",
        },
        // Real O(n) element copies -> slice/keys allocating calls in defined IR
        IrCostCheck {
            snippet: "let sl = v[0..1];",
            action: "element_copy",
            subject: Some("v"),
            ty: "Vec<string>",
            conditional: false,
            ir_needle: "@hew_vec_slice_range_owned(",
        },
        IrCostCheck {
            snippet: "let ks = m.keys();",
            action: "element_copy",
            subject: Some("m"),
            ty: "HashMap<string, string>",
            conditional: false,
            ir_needle: "@hew_hashmap_keys_layout_checked(",
        },
        // Literal-prefix string concat -> deep_copy; variable-prefix -> retain + conditional_detach
        IrCostCheck {
            snippet: "let s0 = \"hi\" + s1;",
            action: "deep_copy",
            subject: None,
            ty: "string",
            conditional: false,
            ir_needle: "@hew_string_concat(",
        },
        IrCostCheck {
            snippet: "let s2 = s1 + \"!\";",
            action: "retain",
            subject: Some("s1"),
            ty: "string",
            conditional: false,
            ir_needle: "@hew_string_clone(",
        },
        IrCostCheck {
            snippet: "let s2 = s1 + \"!\";",
            action: "conditional_detach",
            subject: Some("s1"),
            ty: "string",
            conditional: true,
            ir_needle: "@hew_string_append_checked(",
        },
        IrCostCheck {
            snippet: "let b2 = b1 + b\"cd\";",
            action: "deep_copy",
            subject: Some("b1"),
            ty: "bytes",
            conditional: false,
            ir_needle: "@hew_bytes_concat_owned(",
        },
        IrCostCheck {
            snippet: "let b0 = b1[0..0];",
            action: "retain",
            subject: Some("b1"),
            ty: "bytes",
            conditional: true,
            ir_needle: "@hew_bytes_slice_owned(",
        },
        // User impl Clone: BOTH explicit .clone() AND implicit copy
        IrCostCheck {
            snippet: "let q = p.clone();",
            action: "user_clone",
            subject: Some("p"),
            ty: "Pt",
            conditional: false,
            ir_needle: "@\"__hew_fn_Pt::clone\"(",
        },
        IrCostCheck {
            snippet: "let r = p;",
            action: "user_clone",
            subject: Some("p"),
            ty: "Pt",
            conditional: false,
            ir_needle: "@hew_value_copy(",
        },
        // Resource closes: explicit, replacement, abandon, select temporary
        IrCostCheck {
            snippet: "l.close();",
            action: "explicit_close",
            subject: Some("l"),
            ty: "Lease",
            conditional: false,
            ir_needle: "@\"__hew_fn_Lease::close\"(",
        },
        IrCostCheck {
            snippet: "rl = Lease { id: 5 };",
            action: "replacement_close",
            subject: Some("rl"),
            ty: "Lease",
            conditional: false,
            ir_needle: "@\"__hew_fn_Lease::close\"(",
        },
        IrCostCheck {
            snippet: "for x in count(2)",
            action: "abandon_close",
            subject: None,
            ty: "Generator<i64, ()>",
            conditional: false,
            ir_needle: "@\"__hew_release_Resource(",
        },
        IrCostCheck {
            snippet: "r from a.f(1)",
            action: "temporary_close",
            subject: Some("a.f"),
            ty: "ActorCall",
            conditional: true,
            ir_needle: "@__hew_release_handle_actor_call(",
        },
    ];

    // An implicit copy reaches the authored `clone` through its type's copy
    // helper, which has no source line.
    assert!(
        ir_calls
            .iter()
            .any(|(line, call)| line.is_none() && call.contains("@\"__hew_fn_Pt::clone\"(")),
        "expected a copy helper to call the authored clone"
    );
    // Confirm the release helpers invoked at those lines actually call the
    // underlying generator and actor-call free functions in defined bodies.
    assert!(
        ir_calls
            .iter()
            .any(|(_, call)| call.contains("@hew_checked_generator_free(")),
        "expected release helper to call @hew_checked_generator_free("
    );
    assert!(
        ir_calls
            .iter()
            .any(|(_, call)| call.contains("@hew_actor_call_free(")),
        "expected release helper to call @hew_actor_call_free("
    );

    // An element that is only read is lent, so neither side shows a copy.
    for snippet in ["println(v[0]);", "println(arr[0]);", "println(m[\"a\"]);"] {
        let line = line_of(source, snippet);
        for copy in [
            "@hew_vec_get_clone_managed(",
            "@hew_hashmap_probe_get_clone_checked(",
        ] {
            assert!(!has_ir_call_at_line(&ir_calls, line, copy));
        }
        assert!(
            !events
                .iter()
                .any(|event| event["action"] == "retain" && event["span"]["start_line"] == line),
            "`{snippet}` copies nothing"
        );
    }

    for check in &checks {
        let expected_line = line_of(source, check.snippet);
        assert!(
            has_ir_call_at_line(&ir_calls, expected_line, check.ir_needle),
            "expected a `call`/`invoke` at !dbg line {expected_line} containing `{}` for `{}`\nmatching calls in module: {:?}",
            check.ir_needle,
            check.snippet,
            ir_calls
                .iter()
                .filter(|(_, call)| call.contains(check.ir_needle))
                .collect::<Vec<_>>()
        );
        assert!(
            events.iter().any(|e| {
                e["generated"] == false
                    && e["action"] == check.action
                    && e["type"] == check.ty
                    && e["conditional"] == check.conditional
                    && e["span"]["start_line"] == expected_line
                    && e.get("subject").and_then(Value::as_str) == check.subject
            }),
            "missing site-specific event at line {expected_line} (`{}`): action={}, subject={:?}, type={}, conditional={}\nevents:\n{events:#?}",
            check.snippet,
            check.action,
            check.subject,
            check.ty,
            check.conditional
        );
    }

    // Negative controls: dropping calls at one line must fail that line even
    // when sibling lines or glue functions call the exact same symbol.
    let arr2_line = line_of(source, "let arr2 = arr;");
    let without_arr2: Vec<_> = ir_calls
        .iter()
        .copied()
        .filter(|(line, _)| *line != Some(arr2_line))
        .collect();
    assert!(
        !has_ir_call_at_line(&without_arr2, arr2_line, "@hew_array_clone("),
        "sibling nums2 or glue functions must not satisfy arr2's line check"
    );
    let v0_line = line_of(source, "println(v[0]);");
    let without_v0: Vec<_> = ir_calls
        .iter()
        .copied()
        .filter(|(line, _)| *line != Some(v0_line))
        .collect();
    assert!(
        !has_ir_call_at_line(&without_v0, v0_line, "@hew_vec_get_clone_managed("),
        "sibling arr[0] must not satisfy v[0]'s line check"
    );

    // Verify no collection clone is falsely reported as element_copy when
    // codegen only emits retain calls.
    for (subject, ty) in [
        ("m", "HashMap<string, string>"),
        ("set", "HashSet<string>"),
        ("v", "Vec<string>"),
        ("arr", "[string; 2]"),
    ] {
        let clone_line = source
            .lines()
            .position(|l| {
                l.contains(&format!("{subject}.clone()")) || l.contains(&format!("= {subject};"))
            })
            .unwrap()
            + 1;
        assert!(
            !events.iter().any(|e| {
                e["generated"] == false
                    && e["action"] == "element_copy"
                    && e["subject"] == subject
                    && e["type"] == ty
                    && e["span"]["start_line"] == clone_line
            }),
            "{subject} ({ty}) clone at line {clone_line} must not be classified as element_copy"
        );
    }
}

#[test]
fn show_costs_authored_exceptional_closes_preserve_provenance() {
    let source = "\
#[resource]
type Lease {
    id: i64;
}

impl Lease {
    fn close(consume self) {
        println(self.id);
    }
}

fn get(n: i64) -> Lease { Lease { id: n } }
fn use_it(consume a: Lease, b: i64) {
    println(a.id + b);
}

actor A {
    receive fn f(x: i64, y: string) -> i64 { x + y.len() }
}

fn main() {
    use_it(get(1), get(2).id);
    let _ = get(3);
    let a = spawn A;
    let label = \"abc\";
    let _ = a.f(0, label);
    let r = policy(a, on_full: .Reject)
        .f(
            1,
            label,
        );
    println(label);
    let _ = r;
}
";
    let (_dir, path) = write_fixture("exceptional_provenance.hew", source);
    let parsed = cost_json(&path);
    let events = parsed["events"].as_array().expect("events array");

    // No authored exceptional close in `main` may lose provenance and hide as `generated: true`.
    assert!(
        !events
            .iter()
            .any(|e| e["callable"] == "main" && e["generated"] == true),
        "main must not emit generated: true events:\n{events:#?}"
    );
    let use_it_line = line_of(source, "use_it(get(1), get(2).id);");
    let lease_exceptional: Vec<&Value> = events
        .iter()
        .filter(|e| {
            e["callable"] == "main"
                && e["action"] == "exceptional_close"
                && e["type"] == "Lease"
                && e["generated"] == false
                && e["span"]["start_line"] == use_it_line
        })
        .collect();
    assert_eq!(
        lease_exceptional.len(),
        2,
        "expected authored exceptional closes for both get(1) and get(2) at line {use_it_line}:\n{events:#?}"
    );
    // Only rejection can return a sealed request. A waiting ask has
    // no request owner to release on its exceptional edge.
    let waiting = line_of(source, "let _ = a.f(");
    assert!(!events
        .iter()
        .any(|e| e["type"] == "ActorRequestOwner" && e["span"]["start_line"] == waiting));
    let ask_line = line_of(source, "let r = policy(");
    assert!(
        events.iter().any(|e| {
            e["callable"] == "main"
                && e["action"] == "exceptional_close"
                && e["type"] == "ActorRequestOwner"
                && e["generated"] == false
                && e["span"]["start_line"] == ask_line
        }),
        "expected authored ActorRequestOwner exceptional close at line {ask_line}:\n{events:#?}"
    );
}

#[test]
fn show_costs_tail_if_else_and_match_closing_braces() {
    let source = "\
#[resource]
type Lease {
    id: i64;
}

impl Lease {
    fn close(consume self) {
        println(self.id);
    }
}

fn pick(flag: bool) -> i64 {
    if flag {
        let first = Lease { id: 1 };
        first.id
    } else {
        let second = Lease { id: 2 };
        second.id
    }
}

fn nested_comment(n: i64) {
    if n > 0 {
        let x = Lease { id: n };
        println(x.id);
        /* outer /* } */ } */
    } else {
        println(0);
    }
}

fn match_arm(consume opt: Option<Lease>) -> i64 {
    match opt {
        .Some(bound) => {
            bound.id
        }
        .None => {
            let fallback = Lease { id: 9 };
            fallback.id
        }
    }
}

fn main() {
    println(pick(true));
    nested_comment(2);
    println(match_arm(.Some(Lease { id: 7 })));
}
";
    let (_dir, path) = write_fixture("tail_if_else_braces.hew", source);
    let output = Command::new(hew_binary())
        .args([
            "check",
            "--show-costs",
            "--format",
            "json",
            path.to_str().unwrap(),
        ])
        .output()
        .expect("hew check --show-costs must run");
    assert!(
        output.status.success(),
        "hew check --show-costs failed:\n{}",
        describe_output(&output)
    );
    let parsed: Value = serde_json::from_str(&String::from_utf8_lossy(&output.stdout)).unwrap();
    let events = parsed["events"].as_array().expect("events array");

    let expected_closes = [
        ("pick", "first", line_of(source, "first.id") + 1),
        ("pick", "second", line_of(source, "second.id") + 1),
        ("nested_comment", "x", line_of(source, "/* outer") + 1),
        ("match_arm", "bound", line_of(source, "bound.id") + 1),
        ("match_arm", "fallback", line_of(source, "fallback.id") + 1),
    ];
    for (callable, subject, expected_line) in expected_closes {
        let matches: Vec<&Value> = events
            .iter()
            .filter(|e| {
                e["generated"] == false
                    && e["callable"] == callable
                    && e["action"] == "scope_exit_close"
                    && e["subject"] == subject
            })
            .collect();
        assert_eq!(
            matches.len(),
            1,
            "expected one scope_exit_close for {callable}::{subject}, got:\n{matches:#?}"
        );
        assert_eq!(
            matches[0]["span"]["start_line"].as_u64(),
            Some(expected_line as u64),
            "{callable}::{subject} scope_exit_close must land on closing brace line {expected_line}, got:\n{:#?}",
            matches[0]
        );
    }
}

#[test]
fn show_costs_range_preserves_authored_field_copy_and_hides_loop_scaffolding() {
    let source = "\
fn main() {
    let start = 1;
    let end = 4;
    let r = start..end;
    println(r.start);
    for k in r {
        println(k);
    }
    for j in 0..3 {
        println(j);
    }
}
";
    let (_dir, path) = write_fixture("range_copies.hew", source);
    let output = Command::new(hew_binary())
        .args([
            "check",
            "--show-costs",
            "--format",
            "json",
            path.to_str().unwrap(),
        ])
        .output()
        .expect("hew check --show-costs must run");
    assert!(
        output.status.success(),
        "hew check --show-costs failed:\n{}",
        describe_output(&output)
    );
    let parsed: Value = serde_json::from_str(&String::from_utf8_lossy(&output.stdout)).unwrap();
    let events = parsed["events"].as_array().expect("events array");

    let field_line = line_of(source, "println(r.start);");
    assert!(
        events.iter().any(|e| {
            e["generated"] == false
                && e["action"] == "bit_copy"
                && e["subject"] == "r.start"
                && e["type"] == "i64"
                && e["span"]["start_line"] == field_line
        }),
        "expected authored r.start bit_copy at line {field_line}:\n{events:#?}"
    );
    let for_r_line = line_of(source, "for k in r");
    let for_lit_line = line_of(source, "for j in 0..3");
    assert!(
        !events.iter().any(|e| {
            e["action"] == "bit_copy"
                && (e["span"]["start_line"] == for_r_line
                    || e["span"]["start_line"] == for_lit_line)
        }),
        "for-range loop scaffolding must not emit synthetic bit_copy events:\n{events:#?}"
    );
}

#[test]
fn show_costs_hides_compiler_internal_subjects() {
    let source = "\
fn main() {
    var m: HashMap<string, string> = HashMap.new();
    m.insert(\"a\", \"b\");
    for (k, v) in m {
        println(k + v);
    }
}
";
    let (_dir, path) = write_fixture("no_internal_subjects.hew", source);
    let path_str = path.to_str().unwrap();

    let text_out = Command::new(hew_binary())
        .args(["check", "--show-costs", path_str])
        .output()
        .expect("hew check --show-costs must run");
    assert!(
        text_out.status.success(),
        "hew check --show-costs failed:\n{}",
        describe_output(&text_out)
    );
    let text = String::from_utf8_lossy(&text_out.stdout);

    let json_out = Command::new(hew_binary())
        .args(["check", "--show-costs", "--format", "json", path_str])
        .output()
        .expect("hew check --show-costs --format json must run");
    assert!(
        json_out.status.success(),
        "hew check --show-costs --format json failed:\n{}",
        describe_output(&json_out)
    );
    let parsed: Value = serde_json::from_str(&String::from_utf8_lossy(&json_out.stdout)).unwrap();
    let events = parsed["events"].as_array().expect("events array");

    let forbidden = ["__hew_", "$fork_", "$metadata"];
    for needle in forbidden {
        assert!(
            !text.contains(needle),
            "public text output leaked internal subject `{needle}`:\n{text}"
        );
        assert!(
            !events.iter().any(|e| {
                e.get("subject")
                    .and_then(Value::as_str)
                    .is_some_and(|s| s.contains(needle))
            }),
            "JSON events leaked internal subject `{needle}`:\n{events:#?}"
        );
    }
}

#[test]
fn show_costs_user_binding_with_internal_prefix_keeps_real_events() {
    let source = "\
fn main() {
    var __hew_literal_v: Vec<string> = [];
    let w = __hew_literal_v.clone();
    __hew_literal_v.push(\"z\");
    println(w.len() + __hew_literal_v.len());
}
";
    let (_dir, path) = write_fixture("user_internal_prefix.hew", source);
    let path_str = path.to_str().unwrap();

    let json_out = Command::new(hew_binary())
        .args(["check", "--show-costs", "--format", "json", path_str])
        .output()
        .expect("hew check --show-costs --format json must run");
    assert!(
        json_out.status.success(),
        "hew check --show-costs --format json failed:\n{}",
        describe_output(&json_out)
    );
    let parsed: Value = serde_json::from_str(&String::from_utf8_lossy(&json_out.stdout)).unwrap();
    let events = parsed["events"].as_array().expect("events array");

    let clone_line = line_of(source, "let w = __hew_literal_v.clone();");
    let push_line = line_of(source, "__hew_literal_v.push(\"z\");");
    assert!(
        events.iter().any(|e| {
            e["generated"] == false
                && e["action"] == "retain"
                && e["subject"] == "__hew_literal_v"
                && e["type"] == "Vec<string>"
                && e["span"]["start_line"] == clone_line
        }),
        "authored `__hew_literal_v` retain must preserve subject and event:\n{events:#?}"
    );
    assert!(
        events.iter().any(|e| {
            e["generated"] == false
                && e["action"] == "conditional_detach"
                && e["subject"] == "__hew_literal_v"
                && e["type"] == "Vec<string>"
                && e["conditional"] == true
                && e["span"]["start_line"] == push_line
        }),
        "authored `__hew_literal_v.push(...)` must not drop its real conditional_detach:\n{events:#?}"
    );
}

#[test]
fn ask_quota_refusal_reports_call_expression_location() {
    require_codegen();
    let source = "\
actor Sink {
    receive fn take(a: i64, b: i64, c: i64) -> i64 {
        a + b + c
    }
}

#[max_heap(16)]
actor Caller {
    let sink: Sink;
    receive fn send_large() -> i64 {
        let result = sink
            .take(
                1,
                2,
                3,
            );
        match result {
            .Ok(n) => n,
            .Err(_) => -1,
        }
    }
}

fn main() {
    let sink = spawn Sink;
    let caller = spawn Caller { sink: sink };
    match caller.send_large() {
        .Err(.Trapped(info)) => {
            assert(match info.trap { .Some(.HeapExceeded) => true, _ => false });
            match info.site {
                .Some(site) => println(f\"loc:{site.line}:{site.column}\"),
                .None => println(\"loc:none\"),
            }
        }
        _ => panic(\"expected heap quota refusal\"),
    }
}
";
    let (dir, path) = write_fixture("ask_quota_loc.hew", source);
    let bin_path = hew_testutil::compiled_binary_path(dir.path(), "ask_quota_loc");
    let build_out = Command::new(hew_binary())
        .args([
            "build",
            "-g",
            "-o",
            bin_path.to_str().unwrap(),
            path.to_str().unwrap(),
        ])
        .output()
        .expect("hew build -g must run");
    assert!(
        build_out.status.success(),
        "hew build -g failed:\n{}",
        describe_output(&build_out)
    );
    let run_out = Command::new(&bin_path)
        .output()
        .expect("compiled ask_quota_loc binary must run");
    assert_eq!(
        run_out.status.code(),
        Some(1),
        "unrecovered actor heap quota refusal should exit 1:\n{}",
        describe_output(&run_out)
    );
    let stdout = String::from_utf8_lossy(&run_out.stdout);
    let stderr = String::from_utf8_lossy(&run_out.stderr);
    let call_line = line_of(source, "let result = sink");
    let arg_line = line_of(source, "                3,");
    assert!(
        stdout.contains(&format!("loc:{call_line}:")),
        "ask quota refusal must report the call expression line ({call_line}), not the argument line ({arg_line}); got:\nstdout:\n{stdout}\nstderr:\n{stderr}"
    );
    assert!(
        !stdout.contains(&format!("loc:{arg_line}:")),
        "ask quota refusal must not report the argument line ({arg_line}); got:\n{stdout}"
    );
    assert!(
        stderr.contains(&format!("ask_quota_loc.hew:{call_line}:")),
        "runtime diagnostic must also point at the call expression line ({call_line}); got:\n{stderr}"
    );
}

fn cost_output(path: &std::path::Path, args: &[&str]) -> String {
    let output = Command::new(hew_binary())
        .args(["check", "--show-costs"])
        .args(args)
        .arg(path)
        .output()
        .expect("hew check --show-costs must run");
    assert!(output.status.success(), "{}", describe_output(&output));
    strip_ansi(&String::from_utf8_lossy(&output.stdout))
}

fn cost_json(path: &std::path::Path) -> Value {
    serde_json::from_str(&cost_output(path, &["--format", "json"])).unwrap()
}

#[test]
fn show_costs_distinguishes_retains_detaches_adapters_and_stream_reads() {
    let source = include_str!("../fixtures/show_costs_collections.hew");
    let (_dir, path) = write_fixture("collections.hew", source);
    let text = cost_output(&path, &[]);
    let json = cost_json(&path);
    let events = json["events"].as_array().unwrap();
    let line = |needle| line_of(source, needle);
    let ir = emit_debug_ir(&path);
    let calls = llvm_defined_calls_with_lines(&ir);
    let check_call = |statement, symbol: &str| {
        let number = line(statement);
        assert!(
            has_ir_call_at_line(&calls, number, symbol),
            "missing {symbol} at line {number}"
        );
        number
    };
    for (statement, ty, symbol) in [
        ("next[0] =", "[string; 1]", "@hew_vec_set_managed("),
        ("next[0] +=", "[string; 1]", "@hew_vec_open_slot("),
        ("next[0] +=", "string", "@hew_string_append_checked("),
        ("newer[0] +=", "[i64; 2]", "@hew_vec_make_unique_managed("),
        ("label +=", "string", "@hew_string_append_checked("),
        ("{label}!", "string", "@hew_string_append_literal_checked("),
        ("{label}{n}", "string", "@hew_string_append_i64_checked("),
        ("{label}{u}", "string", "@hew_string_append_u64_checked("),
        ("{label}{x}", "string", "@hew_string_append_f64_checked("),
        ("{label}{b}", "string", "@hew_string_append_bool_checked("),
    ] {
        let number = check_call(statement, symbol);
        assert!(
            text.lines().any(|s| s.contains(&format!(":{number}:"))
                && s.contains(&format!("possible detach on shared {ty}"))),
            "{text}"
        );
        // Refilling an open slot cannot detach the array a second time.
        assert_eq!(
            events
                .iter()
                .filter(|e| e["action"] == "conditional_detach"
                    && e["span"]["start_line"] == number
                    && e["type"] == ty
                    && e["conditional"] == true
                    && e["generated"] == false)
                .count(),
            1,
            "{statement} ({ty}): {events:#?}"
        );
    }
    for (statement, symbol) in [
        ("data.clear", "@hew_bytes_clear_managed("),
        ("label.clear", "@hew_string_clear_managed("),
    ] {
        let number = check_call(statement, symbol);
        assert!(!text.contains(&format!(":{number}:")), "{text}");
        assert!(!events
            .iter()
            .any(|e| e["span"]["start_line"] == number && e["action"] == "conditional_detach"));
    }

    check_call("let original", "@hew_string_clone(");
    assert!(
        text.contains("copy label — retain string [string]"),
        "{text}"
    );
    assert!(!text.contains("copy value —"), "{text}");
    assert!(events.iter().any(|e| e["callable"] == "keep<string>"
        && e["generated"] == false
        && e["generic_args"] == serde_json::json!(["string"])
        && e["subject"] == "label"
        && e["action"] == "retain"
        && e["span"]["start_line"] == line("let original")));
    assert!(events.iter().any(|e| e["callable"] == "keep<string>"
        && e["generated"] == true
        && e["subject"] == "value"
        && e["action"] == "retain"));

    let waits: Vec<_> = events
        .iter()
        .filter(|e| e["category"] == "wait")
        .map(|e| {
            (
                e["action"].as_str().unwrap(),
                e["span"]["start_line"].as_u64().unwrap(),
            )
        })
        .collect();
    assert_eq!(
        waits,
        [
            ("stream_send", line("yield") as u64),
            ("stream_recv", line("reader.recv") as u64)
        ]
    );
    assert_eq!(text.matches("wait —").count(), 2, "{text}");
    assert!(text.contains("wait — stream recv"), "{text}");
}

#[test]
fn missing_source_reports_a_json_error_with_and_without_costs() {
    let dir = support::tempdir();
    for extra in [None, Some("--show-costs")] {
        let output = Command::new(hew_binary())
            .current_dir(dir.path())
            .args(["check", "--format", "json", "missing.hew"])
            .args(extra)
            .output()
            .unwrap();
        assert_eq!(
            output.status.code(),
            Some(2),
            "{}",
            describe_output(&output)
        );
        let payload: Value = serde_json::from_slice(&output.stdout).unwrap();
        let diagnostics = if extra.is_some() {
            assert_eq!(payload["events"], serde_json::json!([]));
            &payload["diagnostics"]
        } else {
            &payload
        };
        assert_eq!(diagnostics.as_array().map(Vec::len), Some(1));
        assert_eq!(diagnostics[0]["severity"], "error");
        assert_eq!(diagnostics[0]["file"], "missing.hew");
        assert!(diagnostics[0]["message"]
            .as_str()
            .unwrap()
            .contains("cannot read"));
    }
}

/// Copying a tree retains its node, and a match that takes the fields out of a
/// node may copy it, nested patterns included. A match on a borrowed tree copies
/// nothing.
#[test]
fn show_costs_reports_shared_tree_nodes() {
    let source = "\
indirect enum Tree {
    Node(Tree, string, Tree);
    Leaf;
}

fn eat(consume t: Tree) -> i64 {
    match t {
        .Node(a, s, b) => s.len() + eat(a) + eat(b),
        .Leaf => 0,
    }
}

fn first(consume t: Option<Tree>) -> Tree {
    match t {
        .Some(.Node(a, _, _)) => a,
        .Some(.Leaf) => .Leaf,
        .None => .Leaf,
    }
}

fn read(t: Tree) -> i64 {
    match t {
        .Node(a, s, b) => s.len() + read(a) + read(b),
        .Leaf => 0,
    }
}

fn main() {
    let t = Tree.Node(.Leaf, \"b\", .Leaf);
    let copy = t;
    println(eat(t) + read(copy) + eat(first(.Some(copy))));
}
";
    let (_dir, path) = write_fixture("tree.hew", source);
    let output = Command::new(hew_binary())
        .args(["check", "--show-costs", "--format", "json"])
        .arg(&path)
        .output()
        .expect("hew binary must run");
    assert!(output.status.success(), "{}", describe_output(&output));
    let report: Value = serde_json::from_slice(&output.stdout).expect("a JSON report");
    let on_line = |text: &str, action: &str| {
        let line = source.lines().position(|line| line.trim() == text).unwrap() + 1;
        let events = report["events"].as_array().expect("events array");
        events.iter().any(|event| {
            event["action"] == action
                && event["type"] == "Tree"
                && event["span"]["start_line"].as_u64() == Some(line as u64)
        })
    };
    assert!(on_line("let copy = t;", "retain"), "{report:#}");
    let matches: std::collections::BTreeSet<_> = report["events"]
        .as_array()
        .expect("events array")
        .iter()
        .filter(|event| event["action"] == "conditional_detach" && event["generated"] == false)
        .map(|event| event["callable"].as_str().expect("a function name"))
        .collect();
    assert_eq!(
        matches,
        std::collections::BTreeSet::from(["eat", "first"]),
        "{report:#}"
    );
}
