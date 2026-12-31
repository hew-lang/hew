//! End-to-end coverage for move-state replay at defer materialization edges.

use crate::support;

use std::process::{Command, Output};

use support::{hew_binary, strip_ansi};

fn check_source(name: &str, source: &str) -> Output {
    let fixture = support::tempdir();
    let source_path = fixture.path().join(name);
    std::fs::write(&source_path, source).expect("write Hew fixture");
    Command::new(hew_binary())
        .args(["check", source_path.to_str().expect("UTF-8 fixture path")])
        .current_dir(fixture.path())
        .output()
        .expect("hew check must run")
}

const RESOURCE_DECL: &str = r"#[resource]
type Conn {
    fd: i64;
}

impl Conn {
    fn id(self) -> i64 {
        self.fd
    }

    fn close(consume self) {}
}
";

#[test]
fn defer_reads_recheck_unconditional_conditional_and_return_edges() {
    let source = format!(
        r#"{RESOURCE_DECL}
fn unconditional() {{
    let unconditional_conn = Conn {{ fd: 1 }};
    defer println(f"{{unconditional_conn.id()}}");
    unconditional_conn.close();
}}

fn conditional(take: bool) {{
    let conditional_conn = Conn {{ fd: 2 }};
    defer println(f"{{conditional_conn.id()}}");
    if take {{
        conditional_conn.close();
    }}
}}

fn early_return(leave: bool) {{
    let return_conn = Conn {{ fd: 3 }};
    defer println(f"{{return_conn.id()}}");
    if leave {{
        return_conn.close();
        return;
    }}
    println("normal exit keeps return_conn live");
}}

fn main() {{}}
"#
    );
    let fixture = support::tempdir();
    let path = fixture.path().join("defer_moved.hew");
    std::fs::write(&path, &source).expect("write Hew fixture");
    let output = Command::new(hew_binary())
        .args(["check", "--format=json", path.to_str().expect("UTF-8 path")])
        .current_dir(fixture.path())
        .output()
        .expect("hew check must run");
    assert!(!output.status.success(), "moved defer captures must reject");
    let diagnostics: Vec<serde_json::Value> =
        serde_json::from_slice(&output.stdout).expect("JSON diagnostics");
    let range = |span: &serde_json::Value| {
        let start = usize::try_from(span["start_byte"].as_u64().unwrap()).unwrap();
        let end = usize::try_from(span["end_byte"].as_u64().unwrap()).unwrap();
        start..end
    };
    let text = |span: &serde_json::Value| &source[range(span)];
    // Each defer read is refused at the read, points at the consume on its
    // own edge, and offers a repair.
    for name in ["unconditional_conn", "conditional_conn", "return_conn"] {
        let refusal = diagnostics
            .iter()
            .find(|d| d["code"] == "E_OWN_USE_AFTER_MOVE" && text(&d["span"]) == name)
            .unwrap_or_else(|| panic!("no refusal of {name}: {diagnostics:#?}"));
        let notes = refusal["notes"].as_array().expect("notes");
        assert_eq!(notes.len(), 1, "{refusal:#?}");
        let consumed = range(&notes[0]["span"]);
        assert_eq!(&source[consumed.clone()], name);
        assert!(
            source[consumed.end..].starts_with(".close()"),
            "{refusal:#?}"
        );
        assert!(
            !refusal["help"].as_array().expect("help").is_empty(),
            "{refusal:#?}"
        );
    }
}

#[test]
fn defer_reads_compile_when_every_materialization_edge_is_live() {
    let source = format!(
        r#"{RESOURCE_DECL}
fn live_on_every_edge(leave: bool) {{
    let edge_conn = Conn {{ fd: 1 }};
    defer println(f"{{edge_conn.id()}}");
    if leave {{
        return;
    }}
    println("normal exit");
}}

fn resource_is_not_consumed() {{
    let live_conn = Conn {{ fd: 2 }};
    defer println(f"{{live_conn.id()}}");
    println("body leaves resource live");
}}

fn main() {{
    live_on_every_edge(true);
    live_on_every_edge(false);
    resource_is_not_consumed();
}}
"#
    );
    let output = check_source("defer_live.hew", &source);
    assert!(
        output.status.success(),
        "live defer captures must compile:\n{}",
        strip_ansi(&String::from_utf8_lossy(&output.stderr))
    );
}

#[test]
fn defer_registration_still_rejects_forward_references() {
    let output = check_source(
        "defer_forward.hew",
        r#"fn main() {
    defer println(f"{later}");
    let later = 5;
}
"#,
    );
    assert!(
        !output.status.success(),
        "forward defer capture must reject"
    );

    let stderr = strip_ansi(&String::from_utf8_lossy(&output.stderr));
    assert!(
        stderr.contains("error[E_UNDEFINED_VARIABLE]: undefined variable `later`"),
        "registration must retain lexical scope checking:\n{stderr}"
    );
    assert!(
        !stderr.contains("use of moved value"),
        "forward-reference rejection must not be misreported as a move:\n{stderr}"
    );
}
