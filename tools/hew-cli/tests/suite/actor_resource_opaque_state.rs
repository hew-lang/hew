#![cfg(unix)]

use crate::support;

use std::path::Path;
use std::process::Command;

use support::{describe_output, hew_binary, repo_root, require_codegen};

fn assert_one_close(source: &Path) {
    let output = Command::new(hew_binary())
        .args(["test", "--format", "json", "--show-output"])
        .arg(source)
        .current_dir(repo_root())
        .env("MallocScribble", "1")
        .env("MallocPreScribble", "1")
        .env("MallocGuardEdges", "1")
        .output()
        .expect("run Hew test");
    assert!(output.status.success(), "{}", describe_output(&output));
    let finished = String::from_utf8_lossy(&output.stdout)
        .lines()
        .map(|line| serde_json::from_str::<serde_json::Value>(line).expect("test event"))
        .find(|event| event["event"] == "test_finished")
        .expect("test_finished event");
    assert_eq!(
        finished["output"], "closed\n",
        "actor teardown must call the resource close exactly once: {finished}"
    );
}

fn run_teardown_close_oracle(name: &str, actor_decl: &str, spawn_expr: &str) {
    require_codegen();

    let dir = tempfile::Builder::new()
        .prefix(&format!("actor-resource-state-{name}-"))
        .tempdir()
        .expect("tempdir");
    let source_path = dir.path().join(format!("{name}.hew"));
    let source = format!(
        r#"#[resource]
#[opaque]
type Dq {{}}

impl Dq {{
    fn close(consume self) {{
        unsafe {{ hew_proto_msg_free(self) }};
        println("closed");
    }}
}}

extern "C" {{
    fn hew_proto_msg_new() -> Dq;
    fn hew_proto_msg_free(consume dq: Dq);
}}

type Holder {{
    dq: Dq;
}}

{actor_decl}

#[test]
#[real_time]
fn actor_resource_state_closes_once() {{
    let keeper = {spawn_expr};
    match keeper.ping() {{
        .Ok(n) => assert(n == 1),
        .Err(_) => assert(false),
    }}
}}
"#
    );
    std::fs::write(&source_path, source).expect("write Hew source");

    assert_one_close(&source_path);
}

fn run_builtin_name_collision_teardown_oracle(type_name: &str) {
    require_codegen();

    let dir = tempfile::Builder::new()
        .prefix(&format!("actor-resource-state-collision-{type_name}-"))
        .tempdir()
        .expect("tempdir");
    let source_path = dir.path().join(format!("{type_name}.hew"));
    let source = format!(
        r#"#[resource]
#[opaque]
type {type_name} {{}}

impl {type_name} {{
    fn close(consume self) {{
        unsafe {{ hew_proto_msg_free(self) }};
        println("closed");
    }}
}}

extern "C" {{
    fn hew_proto_msg_new() -> {type_name};
    fn hew_proto_msg_free(consume handle: {type_name});
}}

actor Keeper {{
    let handle: {type_name};
    receive fn ping() -> i64 {{ 1 }}
}}

#[test]
#[real_time]
fn colliding_resource_closes_once() {{
    let keeper = spawn Keeper {{ handle: unsafe {{ hew_proto_msg_new() }} }};
    match keeper.ping() {{
        .Ok(n) => assert(n == 1),
        .Err(_) => assert(false),
    }}
}}
"#
    );
    std::fs::write(&source_path, source).expect("write Hew source");

    assert_one_close(&source_path);
}

fn run_imported_receiver_collision_teardown_oracle(package_import: bool) {
    require_codegen();

    let mode = if package_import { "package" } else { "file" };
    let dir = tempfile::Builder::new()
        .prefix(&format!("actor-resource-imported-receiver-{mode}-"))
        .tempdir()
        .expect("tempdir");
    let module_source = r#"#[resource]
#[opaque]
pub type UserReceiver {}

impl UserReceiver {
    fn close(consume self) {
        unsafe { hew_proto_msg_free(self) };
        println("closed");
    }
}

pub actor Keeper {
    let handle: UserReceiver = unsafe { hew_proto_msg_new() };
    receive fn ping() -> i64 { 1 }
}

extern "C" {
    fn hew_proto_msg_new() -> UserReceiver;
    fn hew_proto_msg_free(consume handle: UserReceiver);
}
"#;
    let (import, actor) = if package_import {
        let pkg = dir.path().join("hew/foo");
        std::fs::create_dir_all(&pkg).expect("create package");
        std::fs::write(
            pkg.join("hew.toml"),
            "[package]\nname = \"hew::foo\"\nversion = \"0.1.0\"\n",
        )
        .expect("write package manifest");
        std::fs::write(pkg.join("foo.hew"), module_source).expect("write package source");
        ("import hew.foo;", "foo.Keeper")
    } else {
        std::fs::write(dir.path().join("foo.hew"), module_source).expect("write file import");
        ("import foo;", "foo.Keeper")
    };
    let source_path = dir.path().join("main.hew");
    let source = format!(
        r#"{import}

fn main() {{
    let keeper = spawn {actor};
    match keeper.ping() {{
        .Ok(n) => if n != 1 {{ panic("wrong reply") }}
        .Err(_) => panic("ask failed"),
    }}
}}
"#
    );
    std::fs::write(&source_path, source).expect("write root source");

    let output = Command::new(hew_binary())
        .args(["run", source_path.to_str().expect("source path utf-8")])
        .current_dir(repo_root())
        .output()
        .expect("run imported collision test");
    assert!(
        output.status.success(),
        "{mode}-imported user UserReceiver must compile and run with user teardown;\n{}",
        describe_output(&output)
    );
    assert_eq!(
        output.stdout, b"closed\n",
        "{mode}-imported UserReceiver must close exactly once"
    );
}

#[test]
fn direct_resource_actor_state_closes_once_on_teardown() {
    run_teardown_close_oracle(
        "direct",
        r"actor Keeper {
    let dq: Dq;
    receive fn ping() -> i64 {
        1
    }
}
",
        "spawn Keeper { dq: unsafe { hew_proto_msg_new() } }",
    );
}

#[test]
fn wrapped_resource_actor_state_still_closes_once_on_teardown() {
    run_teardown_close_oracle(
        "wrapped",
        r"actor Keeper {
    let holder: Holder;
    receive fn ping() -> i64 {
        1
    }
}
",
        "spawn Keeper { holder: Holder { dq: unsafe { hew_proto_msg_new() } } }",
    );
}

#[test]
fn user_receiver_resource_shadow_closes_once_on_teardown() {
    run_builtin_name_collision_teardown_oracle("UserReceiver");
}

#[test]
fn user_monitor_ref_resource_closes_once_on_teardown() {
    run_builtin_name_collision_teardown_oracle("UserMonitorRef");
}

#[test]
fn package_imported_user_receiver_closes_once_without_runtime_close() {
    run_imported_receiver_collision_teardown_oracle(true);
}

#[test]
fn file_imported_user_receiver_closes_once_without_runtime_close() {
    run_imported_receiver_collision_teardown_oracle(false);
}
