mod support;

use std::path::Path;
use std::process::{Command, Output};

use support::{hew_binary, repo_root};

fn run_wire_check(current: &str, baseline: &str) -> Output {
    let dir = support::tempdir();
    let current_path = dir.path().join("current.hew");
    let baseline_path = dir.path().join("baseline.hew");
    std::fs::write(&current_path, current).unwrap();
    std::fs::write(&baseline_path, baseline).unwrap();

    check_paths(&current_path, &baseline_path)
}

fn check_paths(current: &Path, baseline: &Path) -> Output {
    Command::new(hew_binary())
        .args(["wire", "check"])
        .arg(current)
        .arg("--against")
        .arg(baseline)
        .current_dir(repo_root())
        .output()
        .unwrap()
}

#[test]
fn wire_check_cli_reports_compatible_warning_and_incompatible_exit_status() {
    let clean = run_wire_check(
        "#[wire]\ntype Msg {\n    id: string @1;\n}\n",
        "#[wire]\ntype Msg {\n    id: string @1;\n}\n",
    );
    let clean_stderr = String::from_utf8_lossy(&clean.stderr);
    assert!(clean.status.success(), "{clean_stderr}");
    assert!(
        clean.stdout.is_empty(),
        "clean wire check should not print to stdout: {}",
        String::from_utf8_lossy(&clean.stdout)
    );
    assert!(
        clean_stderr.contains("wire check: 0 error(s), 0 warning(s)"),
        "{clean_stderr}"
    );

    let warn_ok = run_wire_check(
        "#[wire]\ntype Msg {\n    id: string @1;\n    extra: i32 @2;\n}\n",
        "#[wire]\ntype Msg {\n    id: string @1;\n}\n",
    );
    let warn_stderr = String::from_utf8_lossy(&warn_ok.stderr);
    assert!(warn_ok.status.success(), "{warn_stderr}");
    assert!(
        warn_stderr.contains("warning:") && warn_stderr.contains("Msg.extra @2"),
        "{warn_stderr}"
    );
    assert!(
        warn_stderr.contains("wire check: 0 error(s), 1 warning(s)"),
        "{warn_stderr}"
    );

    let breaking = run_wire_check(
        "#[wire]\ntype Msg {\n    count: i32 @1;\n}\n",
        "#[wire]\ntype Msg {\n    count: string @1;\n}\n",
    );
    let breaking_stderr = String::from_utf8_lossy(&breaking.stderr);
    assert_eq!(breaking.status.code(), Some(1), "{breaking_stderr}");
    assert!(
        breaking_stderr.contains("error:") && breaking_stderr.contains("Msg.count @1"),
        "{breaking_stderr}"
    );
    assert!(
        breaking_stderr.contains("wire check: 1 error(s), 0 warning(s)"),
        "{breaking_stderr}"
    );
}

#[test]
fn wire_check_cli_exits_nonzero_on_frontend_and_io_errors() {
    let parse_err = run_wire_check(
        "#[wire]\ntype Msg { id: string @1; also_id: i32 @1; }\n",
        "#[wire]\ntype Msg {\n    id: string @1;\n}\n",
    );
    let parse_stderr = String::from_utf8_lossy(&parse_err.stderr);
    assert_eq!(parse_err.status.code(), Some(1), "{parse_stderr}");
    assert!(parse_stderr.contains("@1"), "{parse_stderr}");

    let dir = support::tempdir();
    let missing_path = dir.path().join("missing.hew");
    let baseline_path = dir.path().join("baseline.hew");
    std::fs::write(&baseline_path, "#[wire]\ntype Msg { id: string @1; }\n").unwrap();
    let io_err = Command::new(hew_binary())
        .args([
            "wire",
            "check",
            missing_path.to_str().unwrap(),
            "--against",
            baseline_path.to_str().unwrap(),
        ])
        .current_dir(repo_root())
        .output()
        .unwrap();
    let io_stderr = String::from_utf8_lossy(&io_err.stderr);
    assert_eq!(io_err.status.code(), Some(1), "{io_stderr}");
    assert!(io_stderr.contains("cannot read"), "{io_stderr}");
}

fn run_wire_emit(source: &str, actor: &str) -> Output {
    let dir = support::tempdir();
    let path = dir.path().join("server.hew");
    std::fs::write(&path, source).unwrap();
    Command::new(hew_binary())
        .args(["wire", "emit"])
        .arg(path)
        .args(["--actor", actor])
        .current_dir(repo_root())
        .output()
        .unwrap()
}

#[test]
fn wire_emit_publishes_only_the_selected_protocol_and_reachable_data() {
    let output = run_wire_emit(
        r"
#[wire] type Unrelated { secret: i64 @1; }
#[wire(version = 2)] type Page { text: string @3 since 1; }
#[wire] type Document { pages: Vec<Page> @4; }
#[wire] enum Analysis { Empty @1; Found(Page) @2; }
#[wire] type Problem { code: i64 @5; }
actor Analyzer {
    var secret: i64 = 19;
    fn helper() -> i64 { secret }
    receive fn local(data: Unrelated) { secret += data.secret; }
    #[wire]
    receive fn analyze(doc: Document) -> Analysis fails Problem {
        if doc.pages.is_empty() { return error Problem { code: secret }; }
        Analysis.Found(doc.pages[0])
    }
    #[wire]
    receive fn clear(value: i64 = 1929) { secret = value; }
}
",
        "Analyzer",
    );
    assert!(
        output.status.success(),
        "{}",
        support::describe_output(&output)
    );
    let source = String::from_utf8(output.stdout).unwrap();
    assert_eq!(
        source,
        r"#[wire(version = 2)]
pub type Page {
    text: string @3 since 1;
}

#[wire]
pub type Document {
    pages: Vec<Page> @4;
}

#[wire]
pub enum Analysis {
    Empty @1;
    Found(Page) @2;
}

#[wire]
pub type Problem {
    code: i64 @5;
}

pub interface Analyzer {
    receive fn analyze(doc: Document) -> Analysis fails Problem;

    receive fn clear(value: i64);
}
"
    );
    let dir = support::tempdir();
    let module = dir.path().join("contract.hew");
    std::fs::write(&module, source).unwrap();
    let formatted = Command::new(hew_binary())
        .args(["fmt", "--check"])
        .arg(module)
        .output()
        .unwrap();
    assert!(
        formatted.status.success(),
        "{}",
        support::describe_output(&formatted)
    );
    let client = dir.path().join("client.hew");
    std::fs::write(&client, "import contract as api;\nfn use_service(service: api.Analyzer, doc: api.Document) { let _ = service.analyze(doc); }\n").unwrap();
    let checked = Command::new(hew_binary())
        .arg("check")
        .arg(client)
        .output()
        .unwrap();
    assert!(
        checked.status.success(),
        "{}",
        support::describe_output(&checked)
    );
}

#[test]
fn wire_emit_refuses_missing_or_unrepresentable_contracts_without_partial_output() {
    for (source, reason) in [
        ("actor Other {}", "no actor named"),
        ("actor Selected { receive fn local() {} }", "no `#[wire]`"),
        (
            "type Private { n: i64; } actor Selected { #[wire] receive fn put(value: Private) {} }",
            "without `#[wire]`",
        ),
    ] {
        let output = run_wire_emit(source, "Selected");
        assert_eq!(
            output.status.code(),
            Some(1),
            "{}",
            support::describe_output(&output)
        );
        assert!(output.stdout.is_empty());
        assert!(
            String::from_utf8_lossy(&output.stderr).contains(reason),
            "{}",
            support::describe_output(&output)
        );
    }
}

#[test]
fn wire_emit_uses_the_declared_contract_instead_of_the_provider_shape() {
    let dir = support::tempdir();
    std::fs::write(
        dir.path().join("contracts.hew"),
        r"
#[wire] pub type Amount { value: i64 @3; }
pub interface Ledger<T> {
    receive fn post(amount: Amount, entry: T) -> T;
}
",
    )
    .unwrap();
    let path = dir.path().join("server.hew");
    std::fs::write(
        &path,
        r"
import contracts as api;
#[wire] type Private { secret: string @2; }
actor PrivateLedger: api.Ledger<i64> {
    #[wire]
    receive fn local(data: Private) {}
    receive fn post(delta: api.Amount, raw: i64) -> i64 { raw + delta.value }
}
",
    )
    .unwrap();
    let output = Command::new(hew_binary())
        .args(["wire", "emit"])
        .arg(path)
        .args(["--actor", "PrivateLedger"])
        .current_dir(dir.path())
        .output()
        .unwrap();
    assert!(
        output.status.success(),
        "{}",
        support::describe_output(&output)
    );
    assert_eq!(
        String::from_utf8(output.stdout).unwrap(),
        r"#[wire]
pub type Amount {
    value: i64 @3;
}

pub interface Ledger<T> {
    receive fn post(amount: Amount, entry: T) -> T;
}
"
    );
}

#[test]
fn wire_check_compares_service_operations_and_generic_binders() {
    let published = "pub interface Counter { receive fn count(key: string) -> i64; }";
    let extended =
        "interface Counter { receive fn count(key: string) -> i64; receive fn reset(); }";
    assert!(run_wire_check(extended, published).status.success());
    assert!(!run_wire_check(published, extended).status.success());
    let failing = "interface Counter { receive fn count(key: string) -> i64 fails string; }";
    for (baseline, current, reason) in [
        (
            published,
            "interface Counter { receive fn count(key: bytes) -> i64; }",
            "changed request from `(string)` to `(bytes)`",
        ),
        (
            published,
            "interface Counter { receive fn count(key: string) -> f64; }",
            "changed reply from `i64` to `f64`",
        ),
        (published, failing, "added `fails string`"),
        (
            "interface Counter { receive fn count(key: string) -> Result<i64, string>; }",
            failing,
            "added `fails string`",
        ),
        (failing, published, "removed `fails string`"),
        (
            failing,
            "interface Counter { receive fn count(key: string) -> i64 fails i64; }",
            "changed failure from `string` to `i64`",
        ),
        (
            published,
            "interface Counter { receive fn reset(); }",
            "missing service operation `Counter.count`",
        ),
    ] {
        let output = run_wire_check(current, baseline);
        let stderr = String::from_utf8_lossy(&output.stderr);
        assert_eq!(output.status.code(), Some(1), "{stderr}");
        assert!(
            stderr.contains("service operation `Counter.count`") && stderr.contains(reason),
            "{stderr}"
        );
    }
    for (current, baseline) in [
        (
            "actor Counter { #[wire] receive fn count(name: string) -> i64 { name.len() } }",
            published,
        ),
        (
            "interface Store<V> { receive fn get() -> V; }",
            "interface Store<T> { receive fn get() -> T; }",
        ),
    ] {
        let output = run_wire_check(current, baseline);
        assert!(
            output.status.success(),
            "{}",
            support::describe_output(&output)
        );
    }
}

#[test]
fn public_package_installs_without_the_provider_and_cannot_overwrite_it() {
    let root = support::tempdir();
    let provider = root.path().join("provider.hew");
    std::fs::write(&provider, "interface Store { receive fn get() -> i64; } actor Private: Store { receive fn get() -> i64 { 42 } receive fn reset() {} }").unwrap();
    let invoke = |dir: &std::path::Path, args: &[&str]| {
        Command::new(hew_binary())
            .current_dir(dir)
            .args(args)
            .output()
            .unwrap()
    };
    let emit = [
        "wire",
        "emit",
        "provider.hew",
        "--actor",
        "Private",
        "--package",
        "store",
    ];
    let output = invoke(root.path(), &emit);
    assert!(
        output.status.success(),
        "{}",
        support::describe_output(&output)
    );
    assert!(output.stdout.is_empty());
    assert!(!invoke(root.path(), &emit).status.success());
    std::fs::remove_file(provider).unwrap();
    let package = root.path().join("store");
    for file in ["store.hew", "README.md", "contract.json", "hew.toml"] {
        let text = std::fs::read_to_string(package.join(file)).unwrap();
        assert!(!text.contains("Private") && !text.contains("reset"));
    }
    let metadata: serde_json::Value =
        serde_json::from_slice(&std::fs::read(package.join("contract.json")).unwrap()).unwrap();
    assert!(metadata["operations"]["Store.get"]
        .as_str()
        .unwrap()
        .starts_with("Store.get#1:"));
    let client = root.path().join("client");
    std::fs::create_dir(&client).unwrap();
    std::fs::write(client.join("hew.toml"), "[package]\nname = 'consumer'\nversion = '1.0.0'\n[dependencies]\nstore = { path = '../store' }\n").unwrap();
    std::fs::write(
        client.join("main.hew"),
        "import store;\nfn read(kv: store.Store) { let _ = kv.get(); }\nfn main() {}",
    )
    .unwrap();
    for args in [&["install"][..], &["check", "main.hew"]] {
        let output = invoke(&client, args);
        assert!(
            output.status.success(),
            "{}",
            support::describe_output(&output)
        );
    }
}

#[test]
fn wire_check_compares_an_emitted_package_in_either_position() {
    let dir = support::tempdir();
    let package = dir.path().join("worker");
    let output = Command::new(hew_binary())
        .args([
            "wire",
            "emit",
            "examples/distributed/closed_worker/reference.hew",
            "--actor",
            "Worker",
            "--package",
        ])
        .arg(&package)
        .current_dir(repo_root())
        .output()
        .unwrap();
    assert!(
        output.status.success(),
        "{}",
        support::describe_output(&output)
    );
    let module = package.join("worker.hew");
    let contract = include_str!("../../examples/distributed/closed_worker/contract.hew");
    assert_eq!(std::fs::read_to_string(&module).unwrap(), contract);
    // The diagnostic field labels must not enter the revision 1 identity.
    let operations: serde_json::Value =
        serde_json::from_slice(&std::fs::read(package.join("contract.json")).unwrap()).unwrap();
    assert_eq!(
        operations,
        serde_json::json!({
            "package": "worker",
            "operations": {
                "Worker.compute": "Worker.compute#1:3a594e437eb6e2bcc1ce7c3c4eb723cb68c784522b7691c683e56331556464cf",
                "Worker.name": "Worker.name#1:28a77fa6db67949c2325364660538b46e16bdf5645e23314acd2501a6a283b8f"
            }
        })
    );
    let provider = repo_root().join("examples/distributed/closed_worker/reference.hew");
    let output = check_paths(&provider, &module);
    assert!(
        output.status.success(),
        "{}",
        support::describe_output(&output)
    );
    let file = dir.path().join("current.hew");
    std::fs::write(&file, contract.replace("value: i64 @1;", "value: i64 @9;")).unwrap();
    for (current, baseline, tags) in [
        (&file, &module, "from @1 to @9"),
        (&module, &file, "from @9 to @1"),
    ] {
        let output = check_paths(current, baseline);
        let stderr = String::from_utf8_lossy(&output.stderr);
        assert_eq!(output.status.code(), Some(1), "{stderr}");
        assert!(
            stderr.contains(&format!(
                "service operation `Worker.compute` changed tag of `Operand.value` {tags}"
            )) && !stderr.contains("Worker.name"),
            "{stderr}"
        );
    }
    std::fs::write(&file, contract).unwrap();
    for (current, baseline) in [(&file, &module), (&module, &file)] {
        let output = check_paths(current, baseline);
        assert!(
            output.status.success(),
            "{}",
            support::describe_output(&output)
        );
    }
}

#[test]
fn wire_check_selects_the_package_module_without_publishing_its_imports() {
    let dir = support::tempdir();
    let root = dir.path();
    std::fs::write(
        root.join("hew.toml"),
        "[package]\nname = 'reader'\nversion = '1.0.0'\nmain = 'reader.hew'\n",
    )
    .unwrap();
    std::fs::write(
        root.join("models.hew"),
        "#[wire] pub type Item { key: i64 @1; } pub interface Other { receive fn hidden(); }",
    )
    .unwrap();
    let module = root.join("reader.hew");
    std::fs::write(
        &module,
        "import models.{Item}; pub interface Reader { receive fn read() -> Item; }",
    )
    .unwrap();
    let unrelated = root.join("unrelated.hew");
    std::fs::write(
        &unrelated,
        "interface Unrelated { receive fn read() -> i64; }",
    )
    .unwrap();
    let output = check_paths(&unrelated, &module);
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert_eq!(output.status.code(), Some(1), "{stderr}");
    assert!(
        stderr.contains("missing service operation `Reader.read`"),
        "{stderr}"
    );
    assert!(
        !stderr.contains("Other.hidden") && !stderr.contains("Item.key"),
        "{stderr}"
    );
}

#[test]
fn wire_check_explains_imported_payload_changes_at_the_operation() {
    let release = |root: &Path, field: &str| {
        let service = root.join("service.hew");
        std::fs::write(
            &service,
            "import models.{Item}; interface Reader { receive fn get() -> Item; }",
        )
        .unwrap();
        std::fs::write(
            root.join("models.hew"),
            format!("#[wire] pub type Item {{ key: {field} @1; }}"),
        )
        .unwrap();
        service
    };
    let old = support::tempdir();
    let new = support::tempdir();
    let output = check_paths(&release(new.path(), "string"), &release(old.path(), "i64"));
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert_eq!(output.status.code(), Some(1), "{stderr}");
    assert!(
        stderr.contains(
            "service operation `Reader.get` changed payload of `Item.key` from `i64` to `string`"
        ),
        "{stderr}"
    );
}

#[test]
fn wire_check_selects_a_directory_module_from_a_peer() {
    let dir = support::tempdir();
    let root = dir.path();
    std::fs::write(
        root.join("hew.toml"),
        "[package]\nname = 'demo'\nversion = '1.0.0'\n",
    )
    .unwrap();
    let group = root.join("group");
    std::fs::create_dir(&group).unwrap();
    let peer = group.join("data.hew");
    std::fs::write(
        group.join("group.hew"),
        "pub interface Reader { receive fn read() -> Payload; }",
    )
    .unwrap();
    std::fs::write(&peer, "#[wire] pub type Payload { key: i64 @1; }").unwrap();
    let empty = root.join("empty.hew");
    std::fs::write(&empty, "").unwrap();
    let output = check_paths(&empty, &peer);
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert_eq!(output.status.code(), Some(1), "{stderr}");
    assert!(
        stderr.contains("missing service operation `Reader.read`")
            && stderr.contains("Payload.key @1"),
        "{stderr}"
    );
}

#[test]
fn wire_emit_packages_the_live_control_service_and_its_imported_records() {
    let root = support::tempdir();
    let dir = root.path();
    let node = dir.join("node.hew");
    let records = dir.join("network_records.hew");
    std::fs::write(
        &node,
        include_str!("../../hew-live/src/component/network/node.hew"),
    )
    .unwrap();
    let source = r"
#[wire] pub type Event { source: string @1; body: string @2; }
#[wire] pub type Delivery { destination: string @1; body: string @2; }
#[wire] pub type Snapshot { accepted: u64 @1; }
#[wire] pub type Unrelated { secret: i64 @1; }
";
    std::fs::write(&records, source).unwrap();
    let output = Command::new(hew_binary())
        .args([
            "wire",
            "emit",
            "--actor",
            "Control",
            "node.hew",
            "--package",
            "control",
        ])
        .current_dir(dir)
        .output()
        .unwrap();
    assert!(
        output.status.success(),
        "{}",
        support::describe_output(&output)
    );
    let contract = dir.join("control/control.hew");
    let published = std::fs::read_to_string(&contract).unwrap();
    for required in [
        "pub interface Control",
        "pub type Snapshot",
        "message: Delivery",
        "route(event: Event)",
    ] {
        assert!(published.contains(required), "{published}");
    }
    for private in [
        "network_records",
        "Unrelated",
        "GrantKeeper",
        "TransformJob",
        "live_control_",
    ] {
        assert!(!published.contains(private), "{published}");
    }
    let output = check_paths(&node, &contract);
    assert!(
        output.status.success(),
        "{}",
        support::describe_output(&output)
    );
    let diagnostics = String::from_utf8_lossy(&output.stderr);
    assert!(
        diagnostics.contains("wire check: 0 error(s), 0 warning(s)"),
        "{diagnostics}"
    );
    std::fs::write(
        &records,
        source.replace("source: string @1", "source: string @9"),
    )
    .unwrap();
    let output = check_paths(&node, &contract);
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert_eq!(output.status.code(), Some(1), "{stderr}");
    assert!(
        stderr.contains("Control.route")
            && stderr.contains("Event.source")
            && stderr.contains("@9"),
        "{stderr}"
    );
    std::fs::remove_file(node).unwrap();
    std::fs::remove_file(records).unwrap();
    std::fs::write(dir.join("client.hew"), "import control; fn send(c: control.Control, event: control.Event) { let _ = c.route(event); }").unwrap();
    let client = Command::new(hew_binary())
        .args(["check", "client.hew"])
        .current_dir(dir)
        .output()
        .unwrap();
    assert!(
        client.status.success(),
        "{}",
        support::describe_output(&client)
    );
}

#[test]
fn wire_emit_follows_transitive_type_ids_and_refuses_reachable_name_collisions() {
    let root = support::tempdir();
    let dir = root.path();
    std::fs::write(
        dir.join("platform.hew"),
        "#[wire] pub type Event { payload: bytes @8; }",
    )
    .unwrap();
    std::fs::write(
        dir.join("other.hew"),
        "#[wire] pub type Event { private_data: i64 @3; }",
    )
    .unwrap();
    std::fs::write(
        dir.join("messages.hew"),
        "import platform as p; #[wire] pub enum Action { Send(Vec<p.Event>) @3; Stop @2; }",
    )
    .unwrap();
    let emit = |extra: &str| {
        let source = format!("import messages as m; import other; actor Queue {{ #[wire] receive fn send(value: m.Action) {{}} {extra} }}");
        std::fs::write(dir.join("queue.hew"), source).unwrap();
        Command::new(hew_binary())
            .args([
                "wire",
                "emit",
                "queue.hew",
                "--actor",
                "Queue",
                "--package",
                "client_api",
            ])
            .current_dir(dir)
            .output()
            .unwrap()
    };
    let output = emit("#[wire] receive fn second(value: other.Event) {}");
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert_eq!(output.status.code(), Some(1), "{stderr}");
    assert!(
        stderr.contains("platform.Event") && stderr.contains("other.Event"),
        "{stderr}"
    );
    assert!(output.stdout.is_empty() && !dir.join("client_api").exists());
    let output = emit("receive fn local(value: other.Event) {}");
    assert!(
        output.status.success(),
        "{}",
        support::describe_output(&output)
    );
    let source = std::fs::read_to_string(dir.join("client_api/client_api.hew")).unwrap();
    assert!(
        source.contains("payload: bytes @8") && source.contains("Send(Vec<Event>)"),
        "{source}"
    );
    assert!(!source.contains("private_data"), "{source}");
}

#[test]
fn wire_emit_refuses_imported_private_data_and_generic_capture_before_writing() {
    let root = support::tempdir();
    let dir = root.path();
    std::fs::write(
        dir.join("events.hew"),
        r"
#[wire] pub type Event { value: i64 @1; }
#[wire] type Hidden { secret: string @1; }
#[wire] pub type Envelope { data: Hidden @1; }
",
    )
    .unwrap();
    for (provider, reason) in [
        ("actor Queue { #[wire] receive fn put(e: events.Envelope) {} }","private wire declaration `events.Hidden`"),
        ("actor Queue<Event> { #[wire] receive fn put(e: events.Event, other: Event) {} }","type parameter `Event`"),
        ("#[wire] type Pair<Event> { x: Event @1; y: events.Event @2; } actor Queue { #[wire] receive fn put(value: Pair<string>) {} }","type parameter `Event`"),
    ] {
        std::fs::write(dir.join("queue.hew"), format!("import events; {provider}")).unwrap();
        let output = Command::new(hew_binary()).args(["wire","emit","queue.hew","--actor","Queue","--package","client_api"]).current_dir(dir).output().unwrap();
        let stderr = String::from_utf8_lossy(&output.stderr);
        assert_eq!(output.status.code(), Some(1), "{stderr}");
        assert!(stderr.contains(reason), "{stderr}");
        assert!(output.stdout.is_empty() && !dir.join("client_api").exists());
    }
}
