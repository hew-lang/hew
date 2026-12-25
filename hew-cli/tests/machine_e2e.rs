mod support;

use std::process::Command;

use support::hew_binary;

#[test]
fn ordinary_machine_diagram_retains_typed_outputs_and_dynamic_targets() {
    let dir = support::tempdir();
    let input = dir.path().join("gate.hew");
    std::fs::write(
        &input,
        include_str!("../../tests/core-acceptance/cases/machine-wildcard-hooks.hew"),
    )
    .unwrap();
    let output = Command::new(hew_binary())
        .args(["machine", "diagram"])
        .arg(input)
        .args(["--format", "json"])
        .output()
        .unwrap();
    assert!(
        output.status.success(),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
    let diagram: serde_json::Value = serde_json::from_slice(&output.stdout).unwrap();
    assert_eq!(diagram["outputs"][0]["name"], "Trace");
    assert_eq!(diagram["outputs"][0]["fields"][0], "text");
    assert_eq!(diagram["transitions"][0]["to"], "_");
    assert_eq!(diagram["transitions"][0]["external"], true);
    for (format, marker) in [("mermaid", "<<choice>>"), ("dot", "shape=diamond")] {
        let output = Command::new(hew_binary())
            .args(["machine", "diagram"])
            .arg(dir.path().join("gate.hew"))
            .args(["--format", format])
            .output()
            .unwrap();
        assert!(
            output.status.success(),
            "{}",
            String::from_utf8_lossy(&output.stderr)
        );
        let text = String::from_utf8(output.stdout).unwrap();
        assert!(text.contains(marker), "{text}");
        assert!(text.contains("[external]"), "{text}");
        assert!(text.contains("entry"), "{text}");
        assert!(text.contains("Emits: Trace"), "{text}");
    }
}

fn machine_fixture() -> &'static str {
    "machine Light {\n    events {\n        Toggle;\n    }\n    state Off;\n    state On;\n    on Toggle: Off => On;\n    on Toggle: On => Off;\n}\n"
}

#[test]
fn machine_diagram_preserves_parallel_regions_history_and_source_logic() {
    let input = std::path::Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("../tests/core-acceptance/cases/machine-history-nested-regions.hew");
    let output = Command::new(hew_binary())
        .args(["machine", "diagram"])
        .arg(&input)
        .args(["--machine", "Pair", "--format", "json"])
        .output()
        .unwrap();
    assert!(
        output.status.success(),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
    let diagram: serde_json::Value = serde_json::from_slice(&output.stdout).unwrap();
    let regions = diagram["regions"].as_array().unwrap();
    assert_eq!(regions.len(), 2);
    assert_eq!(regions[0]["name"], "left");
    assert_eq!(regions[1]["name"], "right");
    assert_ne!(regions[0]["id"], regions[1]["id"]);
    assert_eq!(regions[0]["parentId"], regions[1]["parentId"]);
    assert_eq!(regions[0]["initial"], "L0");
    assert!(regions[0]["initialValue"]
        .as_str()
        .unwrap()
        .contains("to_upper"));
    let rules = diagram["transitions"].as_array().unwrap();
    assert_eq!(rules.len(), 4);
    assert_eq!(rules[0]["history"], true);
    assert!(rules[1]["action"].as_str().unwrap().contains("advanced"));
    for format in ["mermaid", "dot"] {
        let output = Command::new(hew_binary())
            .args(["machine", "diagram"])
            .arg(&input)
            .args(["--machine", "Pair", "--format", format])
            .output()
            .unwrap();
        assert!(
            output.status.success(),
            "{}",
            String::from_utf8_lossy(&output.stderr)
        );
        let text = String::from_utf8(output.stdout).unwrap();
        assert!(
            text.contains("region left") && text.contains("region right"),
            "{text}"
        );
        assert!(text.contains("[history]"), "{text}");
        assert!(text.contains("to_upper()"), "{text}");
        if format == "mermaid" {
            assert!(text.lines().any(|line| line.trim() == "--"), "{text}");
            assert!(text.contains("[*] -->"), "{text}");
        } else {
            assert!(text.contains("style=\"dashed\""), "{text}");
            assert!(text.contains("lhead=cluster_"), "{text}");
            assert!(text.contains("ltail=cluster_"), "{text}");
        }
    }

    let output = Command::new(hew_binary())
        .args(["machine", "diagram"])
        .arg(&input)
        .args(["--machine", "Nested", "--format", "json"])
        .output()
        .unwrap();
    assert!(
        output.status.success(),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
    let diagram: serde_json::Value = serde_json::from_slice(&output.stdout).unwrap();
    assert!(diagram["composites"]
        .as_array()
        .unwrap()
        .iter()
        .any(|node| node["entry"]
            .as_str()
            .is_some_and(|entry| entry.contains("emit Trace"))));
}

fn missing_import_fixture() -> &'static str {
    "machine TrafficLight {\n    events {\n        Tick;\n    }\n    state Red;\n    state Green;\n    state Yellow;\n    on Tick: Red => Green;\n    on Tick: Green => Yellow;\n    on Tick: Yellow => Red;\n}\n\nfn main() {\n    let _ = fs.read(\"test.txt\");\n}\n"
}

#[test]
fn machine_diagram_emits_mermaid_on_stdout() {
    let dir = support::tempdir();
    let input = dir.path().join("light.hew");
    std::fs::write(&input, machine_fixture()).unwrap();

    let output = Command::new(hew_binary())
        .arg("machine")
        .arg("diagram")
        .arg(&input)
        .output()
        .unwrap();

    assert!(output.status.success());
    assert!(output.stderr.is_empty());

    let stdout = String::from_utf8_lossy(&output.stdout);
    assert!(stdout.contains("stateDiagram-v2"), "stdout: {stdout}");
    assert!(
        !stdout.contains("[*] -->"),
        "callers choose the root state: {stdout}"
    );
    assert!(
        stdout.contains("state_0 --> state_1 : Toggle"),
        "stdout: {stdout}"
    );
    assert!(
        stdout.contains("state_1 --> state_0 : Toggle"),
        "stdout: {stdout}"
    );
}

#[test]
fn machine_diagram_dot_emits_graphviz_on_stdout() {
    let dir = support::tempdir();
    let input = dir.path().join("light.hew");
    std::fs::write(&input, machine_fixture()).unwrap();

    let output = Command::new(hew_binary())
        .arg("machine")
        .arg("diagram")
        .arg(&input)
        .args(["--format", "dot"])
        .output()
        .unwrap();

    assert!(output.status.success());
    assert!(output.stderr.is_empty());

    let stdout = String::from_utf8_lossy(&output.stdout);
    assert!(stdout.contains("digraph \"Light\" {"), "stdout: {stdout}");
    assert!(
        !stdout.contains("initial_root"),
        "callers choose the root state: {stdout}"
    );
    assert!(
        stdout.contains("state_0 -> state_1 [label=\"Toggle\""),
        "stdout: {stdout}"
    );
    assert!(
        stdout.contains("state_1 -> state_0 [label=\"Toggle\""),
        "stdout: {stdout}"
    );
}

fn composite_fixture() -> &'static str {
    "machine Conn {\n    events {\n        Connect;\n        Disconnect;\n    }\n    state Disconnected;\n    state Connected {\n        initial state Handshake {\n            initial state Authenticating;\n            state Active;\n        }\n        on Disconnect: _ => .Disconnected;\n    }\n    on Connect: Disconnected => .Authenticating;\n    on Connect: _ => _ {\n        state\n    }\n    on Disconnect: _ => _ {\n        state\n    }\n}\n"
}

#[test]
fn machine_diagram_renders_composite_nesting_in_mermaid() {
    // Authored compound nodes retain their nesting and initial-child markers.
    let dir = support::tempdir();
    let input = dir.path().join("conn.hew");
    std::fs::write(&input, composite_fixture()).unwrap();

    let output = Command::new(hew_binary())
        .arg("machine")
        .arg("diagram")
        .arg(&input)
        .output()
        .unwrap();

    assert!(
        output.status.success(),
        "stderr: {}",
        String::from_utf8_lossy(&output.stderr)
    );
    let stdout = String::from_utf8_lossy(&output.stdout);
    assert!(
        stdout.contains("state \"Connected\" as compound_1 {"),
        "mermaid must nest the composite block; stdout:\n{stdout}"
    );
    assert!(
        stdout.contains("[*] --> state_1"),
        "nested block must mark the initial substate; stdout:\n{stdout}"
    );
    assert!(
        stdout.contains("state \"Handshake\" as compound_0 {"),
        "{stdout}"
    );
    // Parent rules remain attached to the authored compound.
    assert!(
        stdout.contains("compound_1 --> state_0 : Disconnect"),
        "stdout:\n{stdout}"
    );
    assert!(
        !stdout.contains("Authenticating --> _ : Disconnect"),
        "{stdout}"
    );

    let dot = Command::new(hew_binary())
        .args(["machine", "diagram"])
        .arg(&input)
        .args(["--format", "dot"])
        .output()
        .unwrap();
    assert!(
        dot.status.success(),
        "{}",
        String::from_utf8_lossy(&dot.stderr)
    );
    let dot = String::from_utf8_lossy(&dot.stdout);
    assert!(dot.contains("subgraph cluster_compound_1 {"), "{dot}");
    assert!(dot.contains("initial_compound_1 -> compound_0"), "{dot}");
    assert!(
        dot.contains("compound_1 -> state_0 [label=\"Disconnect\""),
        "{dot}"
    );
}

#[test]
fn machine_diagram_composite_json_carries_composites_array() {
    let dir = support::tempdir();
    let input = dir.path().join("conn.hew");
    std::fs::write(&input, composite_fixture()).unwrap();

    let output = Command::new(hew_binary())
        .arg("machine")
        .arg("diagram")
        .arg(&input)
        .args(["--format", "json"])
        .output()
        .unwrap();

    assert!(
        output.status.success(),
        "stderr: {}",
        String::from_utf8_lossy(&output.stderr)
    );
    let stdout = String::from_utf8_lossy(&output.stdout);
    let diagram: serde_json::Value = serde_json::from_str(&stdout).expect("diagram JSON");
    let groups = diagram["composites"].as_array().expect("composites");
    assert_eq!(groups.len(), 2);
    assert_eq!(groups[0]["name"], "Handshake");
    assert_eq!(
        groups[0]["path"],
        serde_json::json!(["Connected", "Handshake"])
    );
    assert_eq!(groups[0]["parentId"], groups[1]["id"]);
    assert_eq!(groups[0]["initial"], "Authenticating");
    assert_eq!(groups[1]["initialId"], groups[0]["id"]);
    assert_eq!(
        groups[0]["members"],
        serde_json::json!(["Authenticating", "Active"])
    );
}

#[test]
fn machine_list_prints_summary_on_stdout() {
    let dir = support::tempdir();
    let input = dir.path().join("light.hew");
    std::fs::write(&input, machine_fixture()).unwrap();

    let output = Command::new(hew_binary())
        .arg("machine")
        .arg("list")
        .arg(&input)
        .output()
        .unwrap();

    assert!(output.status.success());
    assert!(output.stderr.is_empty());

    let stdout = String::from_utf8_lossy(&output.stdout);
    assert!(stdout.contains("machine Light {"), "stdout: {stdout}");
    assert!(stdout.contains("  States:"), "stdout: {stdout}");
    assert!(stdout.contains("    Off"), "stdout: {stdout}");
    assert!(stdout.contains("    On"), "stdout: {stdout}");
    assert!(stdout.contains("  Events:"), "stdout: {stdout}");
    assert!(stdout.contains("    Toggle"), "stdout: {stdout}");
    assert!(
        stdout.contains("  Transitions:\n    on Toggle: Off => On\n    on Toggle: On => Off\n"),
        "stdout: {stdout}"
    );
}

#[test]
fn machine_diagram_missing_file_exits_non_zero() {
    let dir = support::tempdir();
    let missing = dir.path().join("missing.hew");

    let output = Command::new(hew_binary())
        .arg("machine")
        .arg("diagram")
        .arg(&missing)
        .output()
        .unwrap();

    assert!(!output.status.success());

    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(stderr.contains("cannot read"), "stderr: {stderr}");
    assert!(stderr.contains("missing.hew"), "stderr: {stderr}");
}

#[test]
fn machine_diagram_no_machines_exits_non_zero() {
    let dir = support::tempdir();
    let input = dir.path().join("no_machine.hew");
    std::fs::write(&input, "fn main() -> i64 {\n    0\n}\n").unwrap();

    let output = Command::new(hew_binary())
        .arg("machine")
        .arg("diagram")
        .arg(&input)
        .output()
        .unwrap();

    assert!(!output.status.success());
    assert!(
        output.stdout.is_empty(),
        "stdout: {}",
        String::from_utf8_lossy(&output.stdout)
    );

    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(stderr.contains("No machines found in"), "stderr: {stderr}");
    assert!(stderr.contains("no_machine.hew"), "stderr: {stderr}");
}

#[test]
fn machine_diagram_fails_closed_on_missing_import() {
    let dir = support::tempdir();
    let input = dir.path().join("missing_import.hew");
    std::fs::write(&input, missing_import_fixture()).unwrap();

    let output = Command::new(hew_binary())
        .arg("machine")
        .arg("diagram")
        .arg(&input)
        .output()
        .unwrap();

    assert_eq!(output.status.code(), Some(1));
    let stdout = String::from_utf8_lossy(&output.stdout);
    assert!(
        !stdout.contains("stateDiagram-v2"),
        "must not emit a fabricated diagram; stdout: {stdout}"
    );
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(
        stderr.contains("undefined variable `fs`"),
        "stderr must surface the checker's missing-import diagnostic; stderr: {stderr}"
    );
}

#[test]
fn machine_list_fails_closed_on_missing_import() {
    let dir = support::tempdir();
    let input = dir.path().join("missing_import.hew");
    std::fs::write(&input, missing_import_fixture()).unwrap();

    let output = Command::new(hew_binary())
        .arg("machine")
        .arg("list")
        .arg(&input)
        .output()
        .unwrap();

    assert_eq!(output.status.code(), Some(1));
    let stdout = String::from_utf8_lossy(&output.stdout);
    assert!(
        !stdout.contains("machine TrafficLight"),
        "must not emit a fabricated inventory; stdout: {stdout}"
    );
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(
        stderr.contains("undefined variable `fs`"),
        "stderr must surface the checker's missing-import diagnostic; stderr: {stderr}"
    );
}

#[test]
fn machine_list_fails_closed_on_parse_error() {
    let dir = support::tempdir();
    let input = dir.path().join("parse_err.hew");
    std::fs::write(&input, "machine Broken {\n  state A\n  on A + => \n").unwrap();

    let output = Command::new(hew_binary())
        .arg("machine")
        .arg("list")
        .arg(&input)
        .output()
        .unwrap();

    assert_eq!(output.status.code(), Some(1));
    let stderr = String::from_utf8_lossy(&output.stderr);
    // Located diagnostics, anchored on the offending file: the machine command
    // fails closed rather than listing a half-parsed machine.
    assert!(
        stderr.contains("parse_err.hew:2:10: error"),
        "stderr: {stderr}"
    );
    assert!(stderr.contains("a state ends with `;`"), "stderr: {stderr}");
    assert!(
        String::from_utf8_lossy(&output.stdout).is_empty(),
        "must not emit a fabricated inventory; stdout: {}",
        String::from_utf8_lossy(&output.stdout)
    );
}

#[test]
fn machine_diagram_no_check_still_renders() {
    let dir = support::tempdir();
    let input = dir.path().join("missing_import.hew");
    std::fs::write(&input, missing_import_fixture()).unwrap();

    let output = Command::new(hew_binary())
        .arg("machine")
        .arg("diagram")
        .arg(&input)
        .arg("--no-check")
        .output()
        .unwrap();

    assert_eq!(output.status.code(), Some(0));
    let stdout = String::from_utf8_lossy(&output.stdout);
    assert!(stdout.contains("stateDiagram-v2"), "stdout: {stdout}");
}

#[test]
fn machine_list_fails_closed_on_zero_machines() {
    let dir = support::tempdir();
    let input = dir.path().join("no_machine.hew");
    std::fs::write(&input, "fn main() -> i64 {\n    0\n}\n").unwrap();

    let output = Command::new(hew_binary())
        .arg("machine")
        .arg("list")
        .arg(&input)
        .output()
        .unwrap();

    assert_eq!(output.status.code(), Some(1));
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(stderr.contains("No machines found in"), "stderr: {stderr}");
}

// ── Fixtures for new gap-filling tests ───────────────────────────────────────

/// Machine with `default { state }` — unhandled events stay in current state.
fn default_fixture() -> &'static str {
    "machine Tank {\n    events {\n        Fill;\n        Drain;\n    }\n    state Filling;\n    state Draining;\n    on Drain: Filling => Draining;\n    default { state }\n}\n"
}

/// Machine with `reenter` self-transitions.
fn reenter_fixture() -> &'static str {
    "machine Counter {\n    events {\n        Inc;\n        Reset;\n    }\n    state Zero;\n    state NonZero { value: i64; }\n    on Inc: Zero => NonZero { value: 1 }\n    on Inc: NonZero => NonZero reenter { value: state.value + 1 }\n    on Reset: NonZero => Zero;\n    on Reset: Zero => Zero reenter;\n}\n"
}

/// Machine with an `emits { … }` manifest.
/// Uses `default { state }` to satisfy exhaustiveness so the HIR check path works.
fn emits_fixture() -> &'static str {
    "machine Relay {\n    events {\n        Trigger;\n        Signal;\n    }\n    emits {\n        Signal;\n    }\n    state Idle;\n    state Active;\n    on Trigger: Idle => Active {\n        emit Signal;\n        .Active\n    }\n    on Trigger: Active => Idle;\n    default { state }\n}\n"
}

/// Generic machine — the ordinary HIR check path admits it. `default { state }`
/// satisfies exhaustiveness, which generic machines are checked for like any
/// other.
fn generic_fixture() -> &'static str {
    "machine Box<T> {\n    events {\n        Put { value: T; }\n        Take;\n    }\n    state Empty;\n    state Full { value: T; }\n    on Put { value }: Empty => Full { value: value }\n    on Take: Full => Empty;\n    default { state }\n}\n"
}

// ── fix 1: `has_default` arm visible in all renderers ────────────────────────

#[test]
fn machine_diagram_default_mermaid_emits_note() {
    let dir = support::tempdir();
    let input = dir.path().join("tank.hew");
    std::fs::write(&input, default_fixture()).unwrap();

    let output = Command::new(hew_binary())
        .args(["machine", "diagram"])
        .arg(&input)
        .arg("--no-check")
        .output()
        .unwrap();

    assert!(output.status.success());
    let stdout = String::from_utf8_lossy(&output.stdout);
    assert!(
        stdout.contains("unhandled events stay in current state"),
        "mermaid must note stay-on-unhandled semantics; stdout:\n{stdout}"
    );
}

#[test]
fn machine_diagram_default_dot_emits_label() {
    let dir = support::tempdir();
    let input = dir.path().join("tank.hew");
    std::fs::write(&input, default_fixture()).unwrap();

    let output = Command::new(hew_binary())
        .args(["machine", "diagram"])
        .arg(&input)
        .args(["--format", "dot", "--no-check"])
        .output()
        .unwrap();

    assert!(output.status.success());
    let stdout = String::from_utf8_lossy(&output.stdout);
    assert!(
        stdout.contains("unhandled events stay in current state"),
        "DOT must label stay-on-unhandled machines; stdout:\n{stdout}"
    );
}

#[test]
fn machine_diagram_default_json_has_default_true() {
    let dir = support::tempdir();
    let input = dir.path().join("tank.hew");
    std::fs::write(&input, default_fixture()).unwrap();

    let output = Command::new(hew_binary())
        .args(["machine", "diagram"])
        .arg(&input)
        .args(["--format", "json", "--no-check"])
        .output()
        .unwrap();

    assert!(output.status.success());
    let stdout = String::from_utf8_lossy(&output.stdout);
    assert!(
        stdout.contains("\"hasDefault\":true"),
        "JSON must carry hasDefault:true; stdout:\n{stdout}"
    );
}

#[test]
fn machine_diagram_no_default_json_has_default_false() {
    let dir = support::tempdir();
    let input = dir.path().join("light.hew");
    std::fs::write(&input, machine_fixture()).unwrap();

    let output = Command::new(hew_binary())
        .args(["machine", "diagram"])
        .arg(&input)
        .args(["--format", "json"])
        .output()
        .unwrap();

    assert!(output.status.success());
    let stdout = String::from_utf8_lossy(&output.stdout);
    assert!(
        stdout.contains("\"hasDefault\":false"),
        "JSON must carry hasDefault:false for trapping machines; stdout:\n{stdout}"
    );
}

// ── fix 2: `reenter` self-loops labelled in all renderers ────────────────────

#[test]
fn machine_diagram_reenter_mermaid_labels_edge() {
    let dir = support::tempdir();
    let input = dir.path().join("counter.hew");
    std::fs::write(&input, reenter_fixture()).unwrap();

    let output = Command::new(hew_binary())
        .args(["machine", "diagram"])
        .arg(&input)
        .output()
        .unwrap();

    assert!(output.status.success());
    let stdout = String::from_utf8_lossy(&output.stdout);
    assert!(
        stdout.contains("Inc [reenter]"),
        "mermaid must suffix [reenter] on reenter self-transition; stdout:\n{stdout}"
    );
    assert!(
        stdout.contains("Reset [reenter]"),
        "mermaid must suffix [reenter] on reenter self-transition; stdout:\n{stdout}"
    );
    // A non-reenter transition must NOT carry the suffix.
    assert!(
        stdout
            .lines()
            .any(|line| line.contains("state_0 --> state_1 : Inc") && !line.contains("[reenter]")),
        "non-reenter transition must not have [reenter]; stdout:\n{stdout}"
    );
}

#[test]
fn machine_diagram_reenter_dot_labels_edge() {
    let dir = support::tempdir();
    let input = dir.path().join("counter.hew");
    std::fs::write(&input, reenter_fixture()).unwrap();

    let output = Command::new(hew_binary())
        .args(["machine", "diagram"])
        .arg(&input)
        .args(["--format", "dot"])
        .output()
        .unwrap();

    assert!(output.status.success());
    let stdout = String::from_utf8_lossy(&output.stdout);
    assert!(
        stdout.contains("\"Inc [reenter]"),
        "DOT must include [reenter] in edge label; stdout:\n{stdout}"
    );
}

#[test]
fn machine_diagram_reenter_json_field() {
    let dir = support::tempdir();
    let input = dir.path().join("counter.hew");
    std::fs::write(&input, reenter_fixture()).unwrap();

    let output = Command::new(hew_binary())
        .args(["machine", "diagram"])
        .arg(&input)
        .args(["--format", "json"])
        .output()
        .unwrap();

    assert!(output.status.success());
    let stdout = String::from_utf8_lossy(&output.stdout);
    assert!(
        stdout.contains("\"reenter\":true"),
        "JSON must carry reenter:true for reenter transitions; stdout:\n{stdout}"
    );
    assert!(
        stdout.contains("\"reenter\":false"),
        "JSON must carry reenter:false for normal transitions; stdout:\n{stdout}"
    );
}

// ── fix 3: `emits {}` manifest surfaced in all renderers ─────────────────────

#[test]
fn machine_diagram_emits_mermaid_shows_note() {
    let dir = support::tempdir();
    let input = dir.path().join("relay.hew");
    std::fs::write(&input, emits_fixture()).unwrap();

    let output = Command::new(hew_binary())
        .args(["machine", "diagram"])
        .arg(&input)
        .output()
        .unwrap();

    assert!(output.status.success());
    let stdout = String::from_utf8_lossy(&output.stdout);
    assert!(
        stdout.contains("Emits: Signal"),
        "mermaid must show Emits note; stdout:\n{stdout}"
    );
}

#[test]
fn machine_diagram_emits_dot_tooltip() {
    let dir = support::tempdir();
    let input = dir.path().join("relay.hew");
    std::fs::write(&input, emits_fixture()).unwrap();

    let output = Command::new(hew_binary())
        .args(["machine", "diagram"])
        .arg(&input)
        .args(["--format", "dot"])
        .output()
        .unwrap();

    assert!(output.status.success());
    let stdout = String::from_utf8_lossy(&output.stdout);
    assert!(
        stdout.contains("Emits: Signal"),
        "DOT must include Emits tooltip; stdout:\n{stdout}"
    );
}

#[test]
fn machine_diagram_emits_json_root_field() {
    let dir = support::tempdir();
    let input = dir.path().join("relay.hew");
    std::fs::write(&input, emits_fixture()).unwrap();

    let output = Command::new(hew_binary())
        .args(["machine", "diagram"])
        .arg(&input)
        .args(["--format", "json"])
        .output()
        .unwrap();

    assert!(output.status.success());
    let stdout = String::from_utf8_lossy(&output.stdout);
    assert!(
        stdout.contains("\"emits\":[\"Signal\"]"),
        "JSON must carry emits array at root; stdout:\n{stdout}"
    );
}

#[test]
fn machine_list_shows_emits_section() {
    let dir = support::tempdir();
    let input = dir.path().join("relay.hew");
    std::fs::write(&input, emits_fixture()).unwrap();

    let output = Command::new(hew_binary())
        .args(["machine", "list"])
        .arg(&input)
        .output()
        .unwrap();

    assert!(output.status.success());
    let stdout = String::from_utf8_lossy(&output.stdout);
    assert!(
        stdout.contains("Emits: Signal"),
        "cmd_list must show Emits section; stdout:\n{stdout}"
    );
}

// ── fix 4: generic machines go through the ordinary HIR check path ───────────

#[test]
fn machine_diagram_generic_renders_through_the_check_path() {
    let dir = support::tempdir();
    let input = dir.path().join("box.hew");
    std::fs::write(&input, generic_fixture()).unwrap();

    // Default (check) path — a generic machine is checked like any other and
    // renders with nothing on stderr. The old AST fallback and its
    // "skipping HIR checks" warning are retired.
    let output = Command::new(hew_binary())
        .args(["machine", "diagram"])
        .arg(&input)
        .output()
        .unwrap();

    assert!(
        output.status.success(),
        "generic machine must render; stderr: {}",
        String::from_utf8_lossy(&output.stderr)
    );
    assert!(
        output.stderr.is_empty(),
        "the check path must not warn about generic machines; stderr:\n{}",
        String::from_utf8_lossy(&output.stderr)
    );
    let stdout = String::from_utf8_lossy(&output.stdout);
    assert!(
        stdout.contains("stateDiagram-v2"),
        "must produce diagram output; stdout:\n{stdout}"
    );
}

#[test]
fn machine_list_generic_lists_through_the_check_path() {
    let dir = support::tempdir();
    let input = dir.path().join("box.hew");
    std::fs::write(&input, generic_fixture()).unwrap();

    let output = Command::new(hew_binary())
        .args(["machine", "list"])
        .arg(&input)
        .output()
        .unwrap();

    assert!(
        output.status.success(),
        "generic machine list must not fail; stderr: {}",
        String::from_utf8_lossy(&output.stderr)
    );
    let stdout = String::from_utf8_lossy(&output.stdout);
    assert!(stdout.contains("machine Box {"), "stdout:\n{stdout}");
    assert!(stdout.contains("  States:"), "stdout:\n{stdout}");
    assert!(stdout.contains("    Empty"), "stdout:\n{stdout}");
    assert!(stdout.contains("    Full { value }"), "stdout:\n{stdout}");
    assert!(stdout.contains("  Events:"), "stdout:\n{stdout}");
    assert!(stdout.contains("    Put { value }"), "stdout:\n{stdout}");
    assert!(
        stdout.contains("    on Put: Empty => Full\n"),
        "stdout:\n{stdout}"
    );

    assert!(
        output.stderr.is_empty(),
        "the check path must not warn about generic machines; stderr:\n{}",
        String::from_utf8_lossy(&output.stderr)
    );
}

#[test]
fn machine_diagram_generic_json_carries_type_params() {
    let dir = support::tempdir();
    let input = dir.path().join("box.hew");
    std::fs::write(&input, generic_fixture()).unwrap();

    let output = Command::new(hew_binary())
        .args(["machine", "diagram"])
        .arg(&input)
        .args(["--format", "json"])
        .output()
        .unwrap();

    assert!(output.status.success());
    let stdout = String::from_utf8_lossy(&output.stdout);
    assert!(
        stdout.contains("\"typeParams\":[\"T\"]"),
        "JSON must carry typeParams for generic machine; stdout:\n{stdout}"
    );
}

#[test]
fn machine_diagram_wildcard_rules_retain_their_authored_scope() {
    let dir = support::tempdir();
    // Minimal wildcard machine: one wildcard source, one named target.
    // `default { state }` satisfies exhaustiveness so the HIR path works.
    let source = "machine Toggle {\n    events {\n        Flip;\n        Reset;\n    }\n    state A;\n    state B;\n    on Flip: A => B;\n    on Reset: _ => A;\n    default { state }\n}\n";
    let input = dir.path().join("toggle.hew");
    std::fs::write(&input, source).unwrap();

    let output = Command::new(hew_binary())
        .args(["machine", "diagram"])
        .arg(&input)
        .args(["--format", "json"])
        .output()
        .unwrap();

    assert!(output.status.success());
    let stdout = String::from_utf8_lossy(&output.stdout);
    let diagram: serde_json::Value = serde_json::from_str(&stdout).expect("diagram JSON");
    let transitions = diagram["transitions"]
        .as_array()
        .expect("transitions array")
        .clone();
    assert_eq!(transitions.len(), 2, "authored rules appear once");
    assert_eq!(transitions[1]["from"], "_");
    assert_eq!(transitions[1]["fromId"], "any_state");
    assert_eq!(transitions[1]["to"], "A");
    assert!(transitions[1]["scope"].is_null());

    let mermaid = Command::new(hew_binary())
        .args(["machine", "diagram"])
        .arg(&input)
        .output()
        .unwrap();
    assert!(mermaid.status.success());
    let mermaid = String::from_utf8_lossy(&mermaid.stdout).into_owned();
    assert!(
        mermaid.contains("any_state --> state_0 : Reset"),
        "mermaid must retain the same authored fallback; stdout:\n{mermaid}"
    );
}

#[test]
fn machine_diagram_json_event_fields_present() {
    // Events with payload fields must carry their field names in the JSON.
    let dir = support::tempdir();
    // `default { state }` satisfies exhaustiveness so the HIR check path works.
    let source = "machine Sender {\n    events {\n        Send { payload: i64; }\n        Ack;\n    }\n    state Idle;\n    state Waiting;\n    on Send: Idle => Waiting;\n    on Ack: Waiting => Idle;\n    default { state }\n}\n";
    let input = dir.path().join("sender.hew");
    std::fs::write(&input, source).unwrap();

    let output = Command::new(hew_binary())
        .args(["machine", "diagram"])
        .arg(&input)
        .args(["--format", "json"])
        .output()
        .unwrap();

    assert!(output.status.success());
    let stdout = String::from_utf8_lossy(&output.stdout);
    assert!(
        stdout.contains("\"fields\":[\"payload\"]"),
        "JSON must include event payload field names; stdout:\n{stdout}"
    );
    assert!(
        stdout.contains("\"fields\":[]"),
        "JSON must include empty fields array for payload-free events; stdout:\n{stdout}"
    );
}

// ── machines reached through an import (#3229) ───────────────────────────────

/// A file whose only machine arrives through an import: the machine lives in
/// `std/machines/toggle.hew` and the root declares none of its own.
fn imported_only_fixture() -> &'static str {
    "import std.machines.toggle.{Toggle};\n\
     fn main() {\n\
     \x20   var t: Toggle = .Off;\n\
     \x20   t.step(Toggle.Event.Flip).expect(\"machine step failed\");\n\
     \x20   println(t.state_name());\n\
     }\n"
}

/// A root machine beside an imported one, so the command has to render both.
fn local_and_imported_fixture() -> &'static str {
    "import std.machines.toggle.{Toggle};\n\nmachine Door {\n    events {\n        Push;\n    }\n    state Closed;\n    state Open;\n    on Push: Closed => Open;\n    on Push: Open => Closed;\n}\n\nfn main() {\n    var d: Door = .Closed;\n    d.step(.Push).expect(\"machine step failed\");\n    var t: Toggle = .Off;\n    t.step(Toggle.Event.Flip).expect(\"machine step failed\");\n    println(f\"{d.state_name()} {t.state_name()}\");\n}\n"
}

#[test]
fn machine_diagram_renders_a_machine_reached_only_through_an_import() {
    let dir = support::tempdir();
    let input = dir.path().join("driver.hew");
    std::fs::write(&input, imported_only_fixture()).unwrap();

    let output = Command::new(hew_binary())
        .args(["machine", "diagram"])
        .arg(&input)
        .output()
        .unwrap();

    assert!(
        output.status.success(),
        "a file that only drives an imported machine must diagram it; stderr: {}",
        String::from_utf8_lossy(&output.stderr)
    );
    let stdout = String::from_utf8_lossy(&output.stdout);
    assert!(stdout.contains("stateDiagram-v2"), "stdout:\n{stdout}");
    assert!(
        !stdout.contains("[*] -->"),
        "callers choose the root state: {stdout}"
    );
    assert!(
        stdout.contains("state_0 --> state_1 : Flip"),
        "stdout:\n{stdout}"
    );
    assert!(
        stdout.contains("state_1 --> state_0 : Flip"),
        "stdout:\n{stdout}"
    );
}

#[test]
fn machine_list_renders_a_machine_reached_only_through_an_import() {
    let dir = support::tempdir();
    let input = dir.path().join("driver.hew");
    std::fs::write(&input, imported_only_fixture()).unwrap();

    let output = Command::new(hew_binary())
        .args(["machine", "list"])
        .arg(&input)
        .output()
        .unwrap();

    assert!(
        output.status.success(),
        "stderr: {}",
        String::from_utf8_lossy(&output.stderr)
    );
    let stdout = String::from_utf8_lossy(&output.stdout);
    assert!(
        stdout.contains("machine std.machines.toggle.Toggle {"),
        "stdout:\n{stdout}"
    );
    assert!(stdout.contains("    Off"), "stdout:\n{stdout}");
    assert!(stdout.contains("    On"), "stdout:\n{stdout}");
    assert!(stdout.contains("    Flip"), "stdout:\n{stdout}");
    assert!(
        stdout.contains("    on Flip: Off => On\n"),
        "stdout:\n{stdout}"
    );
}

#[test]
fn machine_diagram_renders_the_local_and_the_imported_machine() {
    // Counterpart to the import-only case: rendering imported machines must not
    // cost the file its own, and `--machine` still selects one of the two.
    let dir = support::tempdir();
    let input = dir.path().join("both.hew");
    std::fs::write(&input, local_and_imported_fixture()).unwrap();

    let output = Command::new(hew_binary())
        .args(["machine", "diagram"])
        .arg(&input)
        .output()
        .unwrap();

    assert!(
        output.status.success(),
        "stderr: {}",
        String::from_utf8_lossy(&output.stderr)
    );
    let stdout = String::from_utf8_lossy(&output.stdout);
    assert_eq!(
        stdout.matches("stateDiagram-v2").count(),
        2,
        "one diagram for the local machine and one for the imported; stdout:\n{stdout}"
    );
    assert!(
        stdout.contains("state_0 --> state_1 : Push"),
        "stdout:\n{stdout}"
    );
    assert!(
        stdout.contains("state_0 --> state_1 : Flip"),
        "stdout:\n{stdout}"
    );

    let selected = Command::new(hew_binary())
        .args(["machine", "diagram"])
        .arg(&input)
        .args(["--machine", "Toggle"])
        .output()
        .unwrap();
    assert!(selected.status.success());
    let selected = String::from_utf8_lossy(&selected.stdout);
    assert_eq!(
        selected.matches("stateDiagram-v2").count(),
        1,
        "--machine must select one; stdout:\n{selected}"
    );
    assert!(
        !selected.contains("state_0 --> state_1 : Push"),
        "--machine Toggle must not render Door; stdout:\n{selected}"
    );

    let selected = Command::new(hew_binary())
        .args(["machine", "diagram"])
        .arg(&input)
        .args([
            "--machine",
            "std.machines.toggle.Toggle",
            "--format",
            "json",
        ])
        .output()
        .unwrap();
    assert!(
        selected.status.success(),
        "{}",
        String::from_utf8_lossy(&selected.stderr)
    );
    let selected: serde_json::Value = serde_json::from_slice(&selected.stdout).unwrap();
    assert_eq!(selected["qualifiedName"], "std.machines.toggle.Toggle");
    assert_eq!(selected["name"], "Toggle");
}

#[test]
fn machine_diagram_renders_no_machine_a_file_does_not_reach() {
    // Negative control for the import path: the standard library declares
    // machines, and a file that imports none of them must diagram none.
    let dir = support::tempdir();
    let input = dir.path().join("light.hew");
    std::fs::write(&input, machine_fixture()).unwrap();

    let output = Command::new(hew_binary())
        .args(["machine", "diagram"])
        .arg(&input)
        .output()
        .unwrap();

    assert!(output.status.success());
    let stdout = String::from_utf8_lossy(&output.stdout);
    assert_eq!(
        stdout.matches("stateDiagram-v2").count(),
        1,
        "only the file's own machine may render; stdout:\n{stdout}"
    );
    assert!(
        !stdout.contains("Flip"),
        "no unimported standard-library machine may appear; stdout:\n{stdout}"
    );
}

#[test]
fn machine_commands_succeed_on_every_compiling_machine_example() {
    // The shipped examples are the front door: every one that compiles must
    // diagram and list. The `reject_*` fixtures are deliberate compile errors
    // and are this test's negative control — they must keep failing, not be
    // skipped. `select_on_transition.hew` carries an imported machine beside an
    // f-string interpolation, so the pairing is covered here too.
    let examples = support::repo_root().join("examples/machine");
    let mut sources: Vec<std::path::PathBuf> = std::fs::read_dir(&examples)
        .unwrap_or_else(|e| panic!("read {}: {e}", examples.display()))
        .map(|entry| entry.unwrap().path())
        .filter(|path| path.extension().is_some_and(|ext| ext == "hew"))
        .collect();
    sources.sort();
    assert!(
        sources.len() > 1,
        "expected machine examples under {}",
        examples.display()
    );

    let mut rejected = 0usize;
    for source in &sources {
        let name = source.file_name().unwrap().to_string_lossy().into_owned();
        let reject_fixture = name.starts_with("reject_");
        if reject_fixture {
            rejected += 1;
        }

        for (subcommand, marker) in [("diagram", "stateDiagram-v2"), ("list", "machine ")] {
            let output = Command::new(hew_binary())
                .args(["machine", subcommand])
                .arg(source)
                .output()
                .unwrap();
            let stdout = String::from_utf8_lossy(&output.stdout);
            let stderr = String::from_utf8_lossy(&output.stderr);

            if reject_fixture {
                assert!(
                    !output.status.success(),
                    "{name} is a reject fixture; `machine {subcommand}` must refuse it; \
                     stdout:\n{stdout}"
                );
                continue;
            }

            assert!(
                output.status.success(),
                "{name}: `hew machine {subcommand}` must succeed; stderr:\n{stderr}"
            );
            assert!(
                stdout.contains(marker),
                "{name}: `machine {subcommand}` must render a machine; stdout:\n{stdout}"
            );
        }
    }
    assert!(
        rejected > 0,
        "the reject fixtures are this test's negative control; none were found"
    );
}

#[test]
fn machine_commands_cover_a_package_and_its_private_machines() {
    let package = support::tempdir();
    let write = |path: &str, text: &str| std::fs::write(package.path().join(path), text).unwrap();
    write(
        "hew.toml",
        "[package]\nname = \"doors\"\nversion = \"0.1.0\"\n",
    );
    write(
        "main.hew",
        "import lock;\nfn main() { println(lock.count()); }\n",
    );
    write(
        "lock.hew",
        "machine Lock {\n    events { Turn { key: i64; } }\n    state Shut;\n    state Open;\n    \
         on Turn { key }: Shut => Open when key == 7;\n    default { state }\n}\n\
         pub fn count() -> i64 { 1 }\n",
    );
    let run = |args: &[&str]| {
        let output = Command::new(hew_binary())
            .args(args)
            .current_dir(package.path())
            .output()
            .unwrap();
        assert!(
            output.status.success(),
            "{}",
            String::from_utf8_lossy(&output.stderr)
        );
        String::from_utf8(output.stdout).unwrap()
    };
    let text = run(&["machine", "list"]);
    assert!(
        text.starts_with("// lock.hew\nmachine lock.Lock {\n"),
        "{text}"
    );
    assert!(
        text.contains("    on Turn: Shut => Open when key == 7\n"),
        "{text}"
    );
    let json: serde_json::Value =
        serde_json::from_str(&run(&["machine", "list", ".", "--format", "json"])).unwrap();
    assert_eq!(json["schema"], "hew.machines/1");
    assert_eq!(json["machines"][0]["file"], "lock.hew");
    assert_eq!(json["machines"][0]["transitions"][0]["guard"], "key == 7");
    assert!(run(&["machine", "diagram"]).contains("stateDiagram-v2"));
}

#[test]
fn machine_diagram_without_checks_reports_a_parse_error_as_a_diagnostic() {
    let directory = support::tempdir();
    std::fs::write(
        directory.path().join("broken.hew"),
        "machine Light {\n    state On\n",
    )
    .unwrap();
    let output = Command::new(hew_binary())
        .args(["machine", "diagram", "broken.hew", "--no-check"])
        .current_dir(directory.path())
        .output()
        .unwrap();
    let stderr = support::strip_ansi(&String::from_utf8_lossy(&output.stderr));
    assert_eq!(output.status.code(), Some(1), "{stderr}");
    assert!(stderr.starts_with("broken.hew:"), "{stderr}");
    assert!(stderr.contains(": error"), "{stderr}");
    assert!(!stderr.contains("ParseError"), "{stderr}");
}
