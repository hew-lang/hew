mod support;

use std::path::Path;
use std::process::{Command, Output};

use support::{check_paths, hew_binary, repo_root, run_wire_check};

#[test]
fn wire_check_cli_reports_compatible_and_incompatible_exit_status() {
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

    let required = run_wire_check(
        "#[wire]\ntype Msg {\n    id: string @1;\n    extra: i32 @2;\n}\n",
        "#[wire]\ntype Msg {\n    id: string @1;\n}\n",
    );
    let required_stderr = String::from_utf8_lossy(&required.stderr);
    assert!(!required.status.success(), "{required_stderr}");
    assert!(
        required_stderr.contains("error:") && required_stderr.contains("Msg.extra @2"),
        "{required_stderr}"
    );
    assert!(
        required_stderr.contains("wire check: 1 error(s), 0 warning(s)"),
        "{required_stderr}"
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
    assert_eq!(io_err.status.code(), Some(2), "{io_stderr}");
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
#[open] #[wire] enum Analysis { Empty @1; Found(Page) @2; }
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

#[open]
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

const UNREACHABLE_REGISTRY: &str = "http://127.0.0.1:9";

fn contract_command(home: &Path, dir: &Path, args: &[&str]) -> Output {
    let mut cmd = support::hew_command();
    cmd.current_dir(dir)
        .env("HOME", home)
        .env("USERPROFILE", home)
        .env("HEW_HOME", home)
        .env("HEW_REGISTRY", UNREACHABLE_REGISTRY)
        .args(args);
    support::run_bounded_command(cmd, "service package handoff")
}

fn publish_store(home: &Path) {
    use std::fs;

    let publisher = support::tempdir();
    let dir = publisher.path();
    fs::write(
        home.join("config.toml"),
        "[defaults]\nauthor = 'Library team'\nlicense = 'MIT'\n",
    )
    .unwrap();
    fs::write(dir.join("engine.hew"), "pub fn value() -> i64 { 42 }").unwrap();
    fs::write(
        dir.join("provider.hew"),
        r"import engine;
interface Reader { receive fn get() -> i64; }
interface Writer { receive fn put(value: i64); }
interface Store: Reader + Writer {}
actor Private: Store {
    var hidden: i64 = 0;
    receive fn get() -> i64 { hidden + engine.value() }
    receive fn put(value: i64) { hidden = value; }
    receive fn reset() { hidden = 0; }
}",
    )
    .unwrap();
    let emit = [
        "wire",
        "emit",
        "provider.hew",
        "--actor",
        "Private",
        "--package",
        "store",
    ];
    let output = contract_command(home, dir, &emit);
    support::assert_success(&output, "emit the composed contract");
    assert!(output.stdout.is_empty());
    assert!(!contract_command(home, dir, &emit).status.success());

    // A provider copied into the output directory later must stay private.
    let package = dir.join("store");
    fs::copy(dir.join("provider.hew"), package.join("private.hew")).unwrap();
    support::assert_success(
        &contract_command(home, &package, &["pkg", "key", "generate"]),
        "generate a local test key",
    );
    support::assert_success(
        &contract_command(home, &package, &["pkg", "publish", "--local"]),
        "publish only to the temporary registry",
    );

    let registry = hew_pkg::registry::Registry::with_root(home.join("packages"));
    let cached = registry.package_dir_for(
        &hew_pkg::config::registry_identity(UNREACHABLE_REGISTRY),
        "store",
        "0.1.0",
    );
    let archive = fs::read(cached.join(".hew-registry-cache.tar.zst")).unwrap();
    let unpacked = dir.join("unpacked");
    hew_pkg::tarball::unpack(&archive, &unpacked).unwrap();
    let manifest = hew_pkg::manifest::parse_manifest(&unpacked.join("hew.toml")).unwrap();
    assert_eq!(manifest.package.authors.unwrap(), ["Library team"]);
    assert_eq!(manifest.package.license.as_deref(), Some("MIT"));
    let files = ["README.md", "contract.json", "hew.toml", "store.hew"];
    assert_eq!(fs::read_dir(&unpacked).unwrap().count(), files.len());
    for file in files {
        let text = fs::read_to_string(unpacked.join(file)).unwrap();
        for private in ["Private", "reset", "hidden", "engine", "Reader", "Writer"] {
            assert!(!text.contains(private), "{file}: {text}");
        }
    }
    let api = fs::read_to_string(unpacked.join("store.hew")).unwrap();
    assert!(fs::read_to_string(unpacked.join("README.md"))
        .unwrap()
        .contains(&api));
    let metadata: serde_json::Value =
        serde_json::from_slice(&fs::read(unpacked.join("contract.json")).unwrap()).unwrap();
    let operations = metadata["operations"].as_object().unwrap();
    assert_eq!(operations.len(), 2);
    for name in ["Store.get", "Store.put"] {
        assert!(operations[name]["request"].is_array());
        assert!(operations[name]["reply"].is_string());
    }
}

#[test]
fn installed_contract_exposes_only_the_published_interface() {
    use std::fs;

    let client = support::tempdir();
    let dir = client.path();
    fs::write(
        dir.join("hew.toml"),
        "[package]\nname = 'consumer'\nversion = '1.0.0'\n[dependencies]\nstore = '0.1.0'\n",
    )
    .unwrap();
    let registry = support::tempdir();
    publish_store(registry.path());
    let install = |args: &[&str]| {
        support::assert_success(
            &contract_command(registry.path(), dir, args),
            "offline install",
        );
    };
    install(&["pkg", "install", "--offline"]);
    fs::remove_dir_all(dir.join(".hew")).unwrap();
    install(&["pkg", "install", "--locked", "--offline"]);
    drop(registry);

    let check = |source: &str| {
        fs::write(
            dir.join("main.hew"),
            format!("import store;\n{source}\nfn main() {{}}"),
        )
        .unwrap();
        contract_command(dir, dir, &["check", "main.hew"])
    };
    let output = check(
        r#"fn _use(kv: store.Store) -> i64 { kv.put(1).expect("put"); kv.get().expect("get") }"#,
    );
    support::assert_success(
        &output,
        "use both inherited operations with only the installed library",
    );
    for (source, code) in [
        (
            "fn _reset(kv: store.Store) { kv.reset(); }",
            "E_UNDEFINED_METHOD",
        ),
        (
            "fn _owner(kv: store.Private) { let _ = kv; }",
            "E_UNDEFINED_TYPE",
        ),
    ] {
        let output = check(source);
        assert_eq!(output.status.code(), Some(1));
        assert!(
            String::from_utf8_lossy(&output.stderr).contains(code),
            "{}",
            support::describe_output(&output)
        );
    }
    fs::write(
        dir.join("changed.hew"),
        "interface Store { receive fn get() -> string; receive fn put(value: i64); }",
    )
    .unwrap();
    let output = contract_command(
        dir,
        dir,
        &[
            "wire",
            "check",
            "changed.hew",
            "--against",
            ".hew/packages/store/store.hew",
        ],
    );
    assert_eq!(output.status.code(), Some(1));
    assert!(
        String::from_utf8_lossy(&output.stderr)
            .contains("service operation `Store.get` changed reply"),
        "{}",
        support::describe_output(&output)
    );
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
    let metadata: serde_json::Value =
        serde_json::from_slice(&std::fs::read(package.join("contract.json")).unwrap()).unwrap();
    assert_eq!(metadata["package"], "worker");
    let graph: hew_codec::contract::Contract = serde_json::from_value(metadata).unwrap();
    assert!(graph.valid());
    assert_eq!(graph.operations.len(), 2);
    assert!(graph.operations.contains_key("Worker.compute"));
    assert!(graph.operations.contains_key("Worker.name"));
    assert!(graph.schemas.contains_key("Operand"));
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

#[test]
fn wire_emit_selects_a_public_provider_by_checked_path() {
    use std::fs;
    let temp = support::tempdir();
    let dir = temp.path();
    let root = dir.join("main.hew");
    let actor = "actor Worker { #[wire] receive fn compute(value: i64) -> i64 { value } }";
    fs::write(
        &root,
        format!("import left as active; import right; {actor}"),
    )
    .unwrap();
    fs::write(
        dir.join("left.hew"),
        format!("pub {actor} actor Hidden {{ #[wire] receive fn ping() {{}} }}"),
    )
    .unwrap();
    fs::write(dir.join("right.hew"), format!("pub {actor}")).unwrap();
    let emit =
        |name: &str| contract_command(dir, dir, &["wire", "emit", "main.hew", "--actor", name]);
    let bare = emit("Worker");
    support::assert_success(&bare, "emit the root worker");
    assert!(bare.stdout.starts_with(b"pub interface Worker"));
    let explicit = dir.join("explicit.hew");
    let unqualified = dir.join("unqualified.hew");
    fs::write(&unqualified, &bare.stdout).unwrap();
    fs::write(
        &explicit,
        format!(
            "#[wire(owner = \"Worker\")]\n{}",
            String::from_utf8_lossy(&bare.stdout)
        ),
    )
    .unwrap();
    support::assert_success(
        &check_paths(&unqualified, &explicit),
        "retain root identity",
    );
    for name in ["active.Worker", "left.Hidden", "missing.Worker"] {
        let out = emit(name);
        assert!(!out.status.success() && out.stdout.is_empty(), "{name}");
        assert!(String::from_utf8_lossy(&out.stderr).contains(name));
    }
    let view = dir.join("view.hew");
    let projected = emit("left.Worker");
    support::assert_success(&projected, "emit the imported worker");
    let expected = format!(
        "#[wire(owner = \"left.Worker\")]\n{}",
        String::from_utf8(bare.stdout).unwrap()
    );
    assert_eq!(projected.stdout, expected.as_bytes());
    fs::write(&view, expected).unwrap();
    support::assert_success(&check_paths(&root, &view), "check the provider entry");
    let sibling = dir.join("sibling.hew");
    fs::write(&sibling, emit("right.Worker").stdout).unwrap();
    assert!(!check_paths(&sibling, &view).status.success());
    fs::write(&root, format!("import view; import right; {actor}")).unwrap();
    assert!(!check_paths(&root, &view).status.success());
}

#[test]
fn qualified_wire_owner_survives_offline_package_install_and_reexport() {
    use std::fs;
    let temp = support::tempdir();
    let dir = temp.path();
    let registry = support::tempdir();
    let home = registry.path();
    let run = |directory: &Path, args: &[&str]| {
        support::assert_success(
            &contract_command(home, directory, args),
            "qualified package",
        );
    };
    fs::write(
        home.join("config.toml"),
        "[defaults]\nauthor = 'Queue team'\nlicense = 'MIT'\n",
    )
    .unwrap();
    let source = dir.join("source");
    fs::create_dir(&source).unwrap();
    fs::write(
        source.join("hew.toml"),
        "[package]\nname = 'acme.queue'\nversion = '1.0.0'\n",
    )
    .unwrap();
    fs::write(
        source.join("queue.hew"),
        "pub actor Worker { #[wire] receive fn compute(value: i64) -> i64 { value } }",
    )
    .unwrap();
    fs::write(dir.join("hew.toml"), "[package]\nname = 'provider'\nversion = '1.0.0'\n[dependencies]\n'acme.queue' = { path = 'source' }\n").unwrap();
    fs::write(
        dir.join("main.hew"),
        "import acme.queue as active; fn main() { let _ = spawn active.Worker; }",
    )
    .unwrap();
    run(dir, &["pkg", "install", "--offline"]);
    run(
        dir,
        &[
            "wire",
            "emit",
            "main.hew",
            "--actor",
            "acme.queue.Worker",
            "--package",
            "workers",
        ],
    );
    let package = dir.join("workers");
    let api = fs::read(package.join("workers.hew")).unwrap();
    let metadata: serde_json::Value =
        serde_json::from_slice(&fs::read(package.join("contract.json")).unwrap()).unwrap();
    assert_eq!(metadata["owner"], "acme.queue.Worker");
    assert_eq!(
        metadata["operations"]["acme.queue.Worker.compute"]["reply"],
        "i64"
    );
    run(&package, &["pkg", "key", "generate"]);
    run(&package, &["pkg", "publish", "--local"]);
    let copy = support::tempdir();
    let client = copy.path();
    fs::write(
        client.join("hew.toml"),
        "[package]\nname = 'consumer'\nversion = '1.0.0'\n[dependencies]\nworkers = '0.1.0'\n",
    )
    .unwrap();
    run(client, &["pkg", "install", "--offline"]);
    fs::write(
        client.join("main.hew"),
        "import workers as api;
        actor Local: api.Worker { receive fn compute(n: i64) -> i64 { n } }",
    )
    .unwrap();
    let out = contract_command(
        home,
        client,
        &["wire", "emit", "main.hew", "--actor", "Local"],
    );
    support::assert_success(&out, "re-export the installed interface");
    assert_eq!(out.stdout, api);
    support::assert_success(
        &check_paths(&client.join("main.hew"), &package.join("workers.hew")),
        "compare the installed provider",
    );
}

#[test]
fn wire_check_enforces_direction_for_nested_optional_members() {
    let schema = |field: &str| {
        format!("#[wire] type Value {{ value: i64 @1; {field} }} #[wire] type Entry {{ amount: Value @1; }} interface Ledger {{ receive fn post(request: Entry) -> Entry; }}")
    };
    let original = schema("");
    let extended = schema("memo: Option<string> @2 optional;");
    let retired = schema("reserved @2;");
    for (next, previous) in [(&extended, &original), (&retired, &extended)] {
        let output = run_wire_check(next, previous);
        assert!(
            output.status.success(),
            "{}",
            support::describe_output(&output)
        );
        let reverse = run_wire_check(previous, next);
        assert!(
            !reverse.status.success(),
            "{}",
            support::describe_output(&reverse)
        );
    }
}

#[test]
fn wire_check_refuses_unreserved_deletion_and_required_additions_even_with_since() {
    let original = "#[wire(version = 1)] type Value { value: i64 @1; }";
    let extended =
        "#[wire(version = 2)] type Value { value: i64 @1; memo: Option<string> @2 optional; }";
    let required = "#[wire(version = 2)] type Value { value: i64 @1; memo: string @2 since 2; }";
    for (next, previous) in [(original, extended), (required, original)] {
        let output = run_wire_check(next, previous);
        assert_eq!(
            output.status.code(),
            Some(1),
            "{}",
            support::describe_output(&output)
        );
        assert!(String::from_utf8_lossy(&output.stderr).contains("Value.memo"));
    }
}

#[test]
fn service_payloads_are_named_by_their_declaration_alone() {
    let roots = [support::tempdir(), support::tempdir()];
    let service = |root: &Path, name: &str, field: &str| {
        std::fs::write(
            root.join("left.hew"),
            "#[wire] pub type Value { n: i64 @1; }",
        )
        .unwrap();
        std::fs::write(
            root.join("right.hew"),
            format!("#[wire] pub type {name} {{ s: {field} @1; }}"),
        )
        .unwrap();
        let file = root.join("main.hew");
        std::fs::write(&file, format!("import left; import right as r; interface Api {{ receive fn put(a: left.Value, b: r.{name}) -> i64; }}")).unwrap();
        file
    };
    // Two payloads with one name cannot share a contract.
    let baseline = service(roots[0].path(), "Value", "string");
    let current = service(roots[1].path(), "Value", "string");
    let ambiguous = check_paths(&current, &baseline);
    let error = String::from_utf8_lossy(&ambiguous.stderr);
    assert!(
        !ambiguous.status.success() && error.contains("ambiguous wire name `Value`"),
        "{error}"
    );
    let baseline = service(roots[0].path(), "Text", "string");
    let current = service(roots[1].path(), "Text", "string");
    support::assert_success(&check_paths(&current, &baseline), "distinct payload names");
    service(roots[1].path(), "Text", "bytes");
    let changed = check_paths(&current, &baseline);
    let error = String::from_utf8_lossy(&changed.stderr);
    assert!(
        !changed.status.success() && error.contains("Text.s"),
        "{error}"
    );
}

fn emit_to(server: &Path, client: &Path) {
    let output = Command::new(hew_binary())
        .args(["wire", "emit"])
        .arg(server)
        .args(["--actor", "Store"])
        .current_dir(repo_root())
        .output()
        .unwrap();
    assert!(
        output.status.success(),
        "{}",
        support::describe_output(&output)
    );
    std::fs::write(client, output.stdout).unwrap();
}

fn assert_compatible(current: &Path, baseline: &Path) {
    let output = check_paths(current, baseline);
    assert!(
        output.status.success(),
        "{}",
        support::describe_output(&output)
    );
}

#[test]
fn wire_emit_leaves_out_skipped_fields_and_keeps_the_other_numbers() {
    let root = support::tempdir();
    for module in ["orders", "audit"] {
        std::fs::write(
            root.path().join(format!("{module}.hew")),
            "#[wire] pub type Event { value: i64 @1; }",
        )
        .unwrap();
    }
    // A skipped field first and another in the middle. The first names a
    // type whose name the contract already uses.
    let server = root.path().join("server.hew");
    std::fs::write(
        &server,
        r"import orders; import audit;
#[wire] type Carrier {
    #[serial(skip)] cache: Option<audit.Event> @1;
    order: orders.Event @2;
    #[serial(skip)] note: Option<string> @3;
    n: i64 @4;
}
actor Store { #[wire] receive fn put(value: Carrier) -> i64 { value.n } }
",
    )
    .unwrap();
    let client = root.path().join("client.hew");
    emit_to(&server, &client);
    assert_compatible(&client, &server);
    assert_compatible(&server, &client);
}

#[test]
fn a_client_emitted_from_a_skipped_field_admits_the_field_made_optional() {
    let root = support::tempdir();
    let server = root.path().join("server.hew");
    let provider = |cache: &str| {
        std::fs::write(
            &server,
            format!(
                "#[wire] type Carrier {{ {cache} n: i64 @2; }}
actor Store {{ #[wire] receive fn put(value: Carrier) -> i64 {{ value.n }} }}
"
            ),
        )
        .unwrap();
    };
    provider("#[serial(skip)] cache: Option<string> @1;");
    let client = root.path().join("client.hew");
    emit_to(&server, &client);
    // The provider starts sending the field. A client built from the first
    // emit has no claim on @1, so it is still compatible.
    provider("cache: Option<string> @1 optional;");
    assert_compatible(&server, &client);
}

#[test]
fn large_actor_needs_an_encodable_contract_only_for_peer_operations() {
    use std::fmt::Write as _;
    let root = support::tempdir();
    let file = root.path().join("main.hew");
    let program = |count, width| {
        let mut source = String::from("import std.net; actor Big {\n");
        let suffix = "a".repeat(width);
        for i in 0..count {
            writeln!(
                source,
                "#[wire] receive fn op_{i}_{suffix}() -> i64 {{ 1 }}"
            )
            .unwrap();
        }
        source.push_str("}\nfn main() { let _ = spawn Big; }\n");
        source
    };
    std::fs::write(&file, program(257, 256)).unwrap();
    let local = Command::new(hew_binary())
        .arg("run")
        .arg(&file)
        .output()
        .unwrap();
    support::assert_success(&local, "local wide actor");

    for (mut source, reason) in [
        (program(257, 1), "257 operations"),
        (program(256, 256), "encoded bytes"),
    ] {
        source.push_str(
            r"
            fn publish(peer: net.PeerSession, target: Big) {
                let _grant = peer.export(target);
            }
            fn acquire(peer: net.PeerSession) {
                let _ = peer.receive_service<Big>();
            }
        ",
        );
        std::fs::write(&file, source).unwrap();
        let check = Command::new(hew_binary())
            .arg("check")
            .arg(&file)
            .output()
            .unwrap();
        let error = String::from_utf8_lossy(&check.stderr);
        assert!(!check.status.success() && error.contains(reason), "{error}");
        assert_eq!(
            error.matches("error[E_WIRE_SERVICE_CONTRACT]").count(),
            2,
            "{error}"
        );
    }
}
