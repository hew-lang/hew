//! Every runtime result a bounded actor's caller charges, used and dropped
//! inside a `#[max_heap]` actor, on native `-O0`, native `-O2` and WASI.
//!
//! The probe table is keyed by the runtime-call classification: a family whose
//! contract asks its caller to publish the result and has no probe here fails
//! the test, so a new producer cannot skip the actor's accounting unnoticed.
//! Extern calls, codecs and interceptor metadata have no runtime family; they
//! are listed as further probes over the same budget.

mod support;

use std::path::Path;
use std::process::Command;

use hew_types::runtime_call::all_runtime_call_families;
use hew_types::RuntimeCallFamily as F;
use support::{
    describe_output, hew_binary, repo_root, require_codegen, require_wasi_runner, tempdir,
};

/// How the probe program reaches one caller-published runtime result.
#[derive(Clone, Copy)]
enum Probe {
    /// A statement adding a count to `n`, built from a fresh result.
    Run(&'static str),
    /// The producer needs a peer this single program does not have.
    NeedsPeer,
}

fn family_probe(family: F) -> Option<Probe> {
    use hew_types::runtime_call::{AsyncIoOp, EncodingFormat as Format, EncodingOp, FileReadOp};
    use Probe::{NeedsPeer, Run};
    Some(match family {
        F::AsyncIo(
            AsyncIoOp::TcpRead
            | AsyncIoOp::TlsRead
            | AsyncIoOp::QuicRecv
            | AsyncIoOp::HttpRequestBody,
        )
        | F::Service(hew_types::runtime_call::ServiceOp::Peer)
        | F::NodeStart
        | F::NodeConnect
        | F::NodeIdentityKey
        | F::NodeIdDisplay
        | F::LocationDisplay => NeedsPeer,
        F::AsyncIo(AsyncIoOp::StdinReadLine) => Run("n = n + stdin_probe();"),
        F::AsyncIo(AsyncIoOp::FileRead)
        | F::FileRead(FileReadOp::Collect | FileReadOp::LastError) => Run(
            // WASI has no preopened directory: the refusal carries a message.
            r#"n = n + match fs.read("probe.txt") { .Ok(text) => text.len(), .Err(e) => f"{e}".len() };"#,
        ),
        F::Encoding {
            format: Format::Json,
            op: EncodingOp::LastError | EncodingOp::Stringify | EncodingOp::GetString,
        } => Run("n = n + json_probe(i);"),
        F::Encoding {
            format: Format::Yaml,
            op: EncodingOp::LastError | EncodingOp::Stringify | EncodingOp::GetString,
        } => Run("n = n + yaml_probe(i);"),
        F::Encoding {
            format: Format::Toml,
            op:
                EncodingOp::LastError
                | EncodingOp::Stringify
                | EncodingOp::GetString
                | EncodingOp::GetDatetime,
        } => Run("n = n + toml_probe(i);"),
        F::BytesConcat => Run(r#"n = n + (f"a{i}".to_bytes() + "b".to_bytes()).len();"#),
        F::BytesDecodeUtf8 => Run("n = n + decode_probe(i);"),
        F::BytesDecodeUtf8Lossy => Run(r#"n = n + utf8.decode_lossy(f"a{i}".to_bytes()).len();"#),
        F::BytesSlice => Run(r#"n = n + f"abc{i}".to_bytes()[0..2].len();"#),
        F::BytesSliceFrom => Run(r#"n = n + f"abc{i}".to_bytes()[1..].len();"#),
        F::BytesNew => Run("n = n + bytes.new().len() + 1;"),
        F::RegexCaptureSpans | F::RegexGroupText => Run(
            r#"n = n + match f"hello {i}" { re"^hello (?P<name>[0-9]+)$" as m => m.name.len(), _ => 0 };"#,
        ),
        F::StringGetRange => {
            Run(r#"n = n + match f"abc{i}".get(0..2) { .Some(piece) => piece.len(), .None => 0 };"#)
        }
        F::StringSliceRange | F::StringSliceCodepoints => Run(r#"n = n + f"abc{i}"[0..2].len();"#),
        F::StringSliceCodepointsFrom => Run(r#"n = n + f"abc{i}"[1..].len();"#),
        F::StringConcat => Run(r#"n = n + (f"a{i}" + "b").len();"#),
        F::StructuralFormat => Run(r#"n = n + f"{[i, i]:?}".len();"#),
        F::StringSplit => Run(r#"n = n + f"a,{i}".split(",").len();"#),
        F::StringLines => Run(r#"n = n + f"a\n{i}".lines().len();"#),
        F::StringRepeat => Run(r#"n = n + f"{i}".repeat(3).len();"#),
        F::StringPadLeft => Run(r#"n = n + f"{i}".pad_left(8, '0').len();"#),
        F::StringPadRight => Run(r#"n = n + f"{i}".pad_right(8, '0').len();"#),
        F::StringReplace => Run(r#"n = n + f"a{i}".replace("a", "bb").len();"#),
        F::StringToUppercase => Run(r#"n = n + f"a{i}".to_upper().len();"#),
        F::StringToLowercase => Run(r#"n = n + f"A{i}".to_lower().len();"#),
        F::StringTrim => Run(r#"n = n + f" a{i} ".trim().len();"#),
        F::StringClone => Run(r#"n = n + f"a{i}".clone().len();"#),
        F::StringToBytes => Run(r#"n = n + f"a{i}".to_bytes().len();"#),
        F::U8ToString => Run("n = n + to_string(i as u8).len();"),
        F::I32ToString => Run("n = n + to_string(i as i32).len();"),
        F::I64ToString => Run("n = n + to_string(i).len();"),
        F::U32ToString => Run("n = n + to_string(i as u32).len();"),
        F::U64ToString => Run("n = n + to_string(i as u64).len();"),
        F::F64ToString => Run("n = n + to_string(i as f64).len();"),
        F::CharToString => Run("n = n + to_string('c').len();"),
        F::BoolToString => Run("n = n + to_string(i > 0).len();"),
        F::Vector(hew_types::runtime_call::VecValueOp::Join) => {
            Run(r#"n = n + ["a", f"{i}"].join(",").len();"#)
        }
        _ => return None,
    })
}

/// Encoding producers reached through each document model.
const HELPERS: &str = r#"
fn stdin_probe() -> i64 {
    let line = io.read_line() handle refused { return f"{refused}".len(); };
    match line {
        .Some(text) => text.len(),
        .None => 1,
    }
}

fn decode_probe(i: i64) -> i64 {
    let text = utf8.decode(f"a{i}".to_bytes()) handle refused { return refused.fmt().len(); };
    text.len()
}
fn json_probe(i: i64) -> i64 {
    var n = match json.parse("[") { .Ok(_) => 0, .Err(e) => f"{e}".len() };
    match json.parse(f"\{\"s\":\"v{i}\"}") {
        .Ok(doc) => {
            n = n + match doc.stringify() { .Ok(text) => text.len(), .Err(_) => 0 };
            n = n + match doc.get_field("s") {
                .Ok(.Some(field)) => match field.get_string() { .Ok(text) => text.len(), .Err(_) => 0 },
                _ => 0,
            };
        }
        .Err(_) => {}
    }
    n
}

fn yaml_probe(i: i64) -> i64 {
    var n = match yaml.parse("[") { .Ok(_) => 0, .Err(e) => f"{e}".len() };
    match yaml.parse(f"s: v{i}") {
        .Ok(doc) => {
            n = n + match doc.stringify() { .Ok(text) => text.len(), .Err(_) => 0 };
            n = n + match doc.get_field("s") {
                .Ok(.Some(field)) => match field.get_string() { .Ok(text) => text.len(), .Err(_) => 0 },
                _ => 0,
            };
        }
        .Err(_) => {}
    }
    n
}

fn toml_probe(i: i64) -> i64 {
    var n = match toml.parse("[") { .Ok(_) => 0, .Err(e) => f"{e}".len() };
    match toml.parse(f"s = \"v{i}\"\nd = 1979-05-27T07:32:00Z") {
        .Ok(doc) => {
            n = n + match doc.stringify() { .Ok(text) => text.len(), .Err(_) => 0 };
            n = n + match doc.get_field("s") {
                .Ok(.Some(field)) => match field.get_string() { .Ok(text) => text.len(), .Err(_) => 0 },
                _ => 0,
            };
            n = n + match doc.get_field("d") {
                .Ok(.Some(field)) => match field.get_datetime() { .Ok(text) => text.len(), .Err(_) => 0 },
                _ => 0,
            };
        }
        .Err(_) => {}
    }
    n
}
"#;

/// Producers outside the runtime-call families.
const FURTHER_PROBES: &[&str] = &[
    // An extern string result, as the user declares it.
    r#"n = n + unsafe { hew_string_to_uppercase(f"abc{i}") }.len();"#,
    r#"n = n + path.join("a", f"b{i}").len();"#,
    r#"n = n + match os.env("HEW_BUDGET_PROBE") { .Some(v) => v.len(), .None => 0 };"#,
    "n = n + os.args().len();",
    r#"n = n + json.encode(Pair { name: f"p{i}", tags: [f"t{i}"] }).len();"#,
    r#"n = n + match json.decode<Pair>(f"\{\"name\":\"p{i}\",\"tags\":[\"x\"]}") { .Ok(p) => p.name.len() + p.tags.len(), .Err(_) => 0 };"#,
    r#"n = n + cbor.encode(Pair { name: f"p{i}", tags: [] }).len();"#,
    "n = n + seen.len();",
    // Formatting, hashing and encoding walk a map or set through a cursor
    // that shares its storage while the actor still holds it.
    r#"var table: HashMap<string, string> = HashMap.new(); table.insert(f"k{i}", "v"); n = n + f"{table:?}".len() + json.encode(table).len();"#,
    r#"var members: HashSet<string> = HashSet.new(); members.insert(f"m{i}"); n = n + json.encode(members).len();"#,
    r#"var nested: HashMap<string, HashSet<i64>> = HashMap.new(); var inner: HashSet<i64> = HashSet.new(); inner.insert(i); nested.insert("k", inner); n = n + json.encode(nested).len();"#,
];

fn published_families() -> Vec<F> {
    all_runtime_call_families()
        .into_iter()
        .filter(|family| {
            family
                .semantic_contract()
                .is_some_and(hew_types::RuntimeSemanticContract::publishes_managed_result)
        })
        .collect()
}

fn program(probes: &[&str]) -> String {
    let body = probes.join("\n        ");
    format!(
        r#"import std.encoding.cbor;
import std.encoding.json;
import std.encoding.toml;
import std.encoding.utf8;
import std.encoding.yaml;
import std.fs;
import std.io;
import std.os;
import std.path;
{HELPERS}

extern "C" {{ fn hew_string_to_uppercase(s: string) -> string; }}

const TENANT: MetaKey<string> = MetaKey.new();

#[wire]
type Pair {{
    name: string;
    tags: Vec<string>;
}}

#[max_heap(1048576)]
actor Probe {{
    var seen: string = "";

    #[intercept]
    fn guard(call: Call<Self>) -> Outcome<Self> {{
        seen = match call.meta(TENANT) {{
            .Some(tenant) => tenant,
            .None => "",
        }};
        call.proceed()
    }}

    receive fn run(i: i64) -> i64 {{
        var n = 0;
        {body}
        n
    }}
}}

fn main() {{
    let probe = spawn Probe;
    var total = 0;
    for i in 0..3 {{
        total = total + with (TENANT: f"tenant{{i}}") {{
            probe.run(i).expect("probe fits its budget")
        }};
    }}
    println(total > 0);
    stop(probe);
    stopped(probe);
}}
"#
    )
}

fn run(dir: &Path, source: &Path, args: &[&str]) -> std::process::Output {
    Command::new(hew_binary())
        .arg("run")
        .args(args)
        .arg(source)
        .current_dir(dir)
        .env("HEW_STD", repo_root().join("std"))
        .env("HEW_BUDGET_PROBE", "value")
        .output()
        .expect("invoke hew run")
}

#[test]
fn bounded_actor_charges_every_runtime_result_it_receives() {
    let missing: Vec<_> = published_families()
        .into_iter()
        .filter(|family| family_probe(*family).is_none())
        .collect();
    assert!(
        missing.is_empty(),
        "caller-published runtime results without a budget probe: {missing:?}"
    );

    require_codegen();
    require_wasi_runner();
    let dir = tempdir();
    std::fs::write(dir.path().join("probe.txt"), "probe").expect("write probe input");
    let mut probes: Vec<&str> = Vec::new();
    for probe in published_families().into_iter().filter_map(family_probe) {
        if let Probe::Run(code) = probe {
            if !probes.contains(&code) {
                probes.push(code);
            }
        }
    }
    probes.extend_from_slice(FURTHER_PROBES);
    let source = dir.path().join("probe.hew");
    std::fs::write(&source, program(&probes)).expect("write probe program");

    for args in [
        &["--opt-level", "0"][..],
        &["--opt-level", "2"][..],
        &["--target", "wasm32-wasi"][..],
    ] {
        let output = run(dir.path(), &source, args);
        assert!(
            output.status.success() && output.stdout == b"true\n",
            "{args:?}: a bounded actor must charge and release each result:\n{}",
            describe_output(&output)
        );
    }
}

/// Node results need a running node, which WASI does not have (the
/// `distributed` feature of `wasm-capability-manifest.toml`). A peer refusal
/// carries `NodeError` text; publication and lookup carry opaque handles and
/// unit errors, which the actor holds without charge.
#[test]
fn bounded_actor_charges_node_results_it_receives() {
    require_codegen();
    let dir = tempdir();
    let source = dir.path().join("node.hew");
    std::fs::write(
        &source,
        r#"import std.net;
import std.net.cluster;
import std.os;

actor Echo {
    receive fn hi() -> i64 {
        1
    }
}

#[max_heap(1048576)]
actor Probe {
    receive fn run() -> string {
        let published = match Node.publish("probe-echo", spawn Echo, visibility: .Cluster) {
            .Ok(_) => "published",
            .Err(e) => f"publish {e}",
        };
        let missing = match Node.lookup<Echo>("absent") {
            .Ok(_) => "found",
            .Err(_) => "missing",
        };
        let peer = match Node.peer(Node.id().expect("node")) {
            .Ok(_) => "peer",
            .Err(e) => if f"{e}".len() > 0 { "refused" } else { "silent" },
        };
        f"{published} {missing} {peer}"
    }
}

fn main() {
    var config = NodeConfig.at("tcp://127.0.0.1:0");
    config.key = f"{os.temp_dir()}/hew-budget-node-{os.pid()}.key";
    Node.start(config).expect("start");
    let probe = spawn Probe;
    println(probe.run().expect("fits"));
    Node.shutdown();
}
"#,
    )
    .expect("write node probe");
    for level in ["0", "2"] {
        let output = run(dir.path(), &source, &["--opt-level", level]);
        assert!(
            output.status.success(),
            "O{level}: a bounded actor must charge and release node results:\n{}",
            describe_output(&output)
        );
        assert!(
            String::from_utf8_lossy(&output.stdout).starts_with("published missing "),
            "O{level}: {}",
            describe_output(&output)
        );
    }
}

/// A bounded TCP reader that keeps every chunk reports its own trap, with
/// the actor, handler and source location, and `main` goes on. WASI refuses
/// the program (`tcp-networking` in `wasm-capability-manifest.toml`).
#[test]
fn bounded_tcp_reader_traps_alone_with_its_location() {
    require_codegen();
    let dir = tempdir();
    let source = repo_root().join("tests/core-acceptance/cases/actor-owned-budget-tcp-reader.hew");
    for level in ["0", "2"] {
        let output = run(dir.path(), &source, &["--opt-level", level]);
        let stderr = String::from_utf8_lossy(&output.stderr);
        assert!(
            output.stdout == b"4194304\nhoarder trapped: HeapExceeded\nmain continues\n"
                && stderr.contains("hew: failure: HeapExceeded (200)")
                && stderr.contains("in actor Reader#2 handler Reader.hoard")
                && stderr.contains("at Reader.hoard (")
                && !stderr.contains("Reader.drain"),
            "O{level}: only the hoarding reader traps, at its own site:\n{}",
            describe_output(&output)
        );
    }
    let refused = run(dir.path(), &source, &["--target", "wasm32-wasi"]);
    assert!(
        !refused.status.success()
            && String::from_utf8_lossy(&refused.stderr).contains("E_TARGET_UNSUPPORTED"),
        "WASI must refuse TCP networking:\n{}",
        describe_output(&refused)
    );
}

/// A bounded QUIC reader drains a stream larger than its budget, and one that
/// keeps every chunk reports its own trap, with the actor, handler and source
/// location, and `main` goes on. WASI refuses the program (`quic` in
/// `wasm-capability-manifest.toml`).
#[test]
fn bounded_quic_reader_traps_alone_with_its_location() {
    require_codegen();
    let dir = tempdir();
    let source = repo_root().join("tests/core-acceptance/cases/actor-owned-budget-quic-reader.hew");
    for level in ["0", "2"] {
        let output = run(dir.path(), &source, &["--opt-level", level]);
        let stderr = String::from_utf8_lossy(&output.stderr);
        assert!(
            output.stdout == b"4194304\nhoarder trapped: HeapExceeded\nmain continues\n"
                && stderr.contains("hew: failure: HeapExceeded (200)")
                && stderr.contains("handler Reader.hoard")
                && stderr.contains("at Reader.hoard (")
                && !stderr.contains("Reader.drain"),
            "O{level}: only the hoarding reader traps, at its own site:\n{}",
            describe_output(&output)
        );
    }
    let refused = run(dir.path(), &source, &["--target", "wasm32-wasi"]);
    assert!(
        !refused.status.success()
            && String::from_utf8_lossy(&refused.stderr).contains("E_TARGET_UNSUPPORTED"),
        "WASI must refuse QUIC:\n{}",
        describe_output(&refused)
    );
}

/// A bounded TLS reader drains a stream of records larger than its budget,
/// and one that keeps every chunk reports its own trap, with the actor,
/// handler and source location, and `main` goes on. WASI refuses the program
/// (`tls` in `wasm-capability-manifest.toml`).
#[test]
fn bounded_tls_reader_traps_alone_with_its_location() {
    require_codegen();
    let dir = tempdir();
    let cases = repo_root().join("tests/core-acceptance");
    let source = cases.join("cases/actor-owned-budget-tls-reader.hew");
    std::fs::copy(
        cases.join("fixtures/actor-owned-budget-tls-reader/server.py"),
        dir.path().join("server.py"),
    )
    .expect("copy TLS peer");
    for level in ["0", "2"] {
        let output = run(dir.path(), &source, &["--opt-level", level]);
        let stderr = String::from_utf8_lossy(&output.stderr);
        assert!(
            output.stdout == b"4194304\nhoarder trapped: HeapExceeded\nmain continues\n"
                && stderr.contains("hew: failure: HeapExceeded (200)")
                && stderr.contains("handler Reader.hoard")
                && stderr.contains("at Reader.hoard (")
                && !stderr.contains("Reader.drain"),
            "O{level}: only the hoarding reader traps, at its own site:\n{}",
            describe_output(&output)
        );
    }
    let refused = run(dir.path(), &source, &["--target", "wasm32-wasi"]);
    assert!(
        !refused.status.success()
            && String::from_utf8_lossy(&refused.stderr).contains("E_TARGET_UNSUPPORTED"),
        "WASI must refuse TLS:\n{}",
        describe_output(&refused)
    );
}

/// A bounded actor that keeps most of its budget live drains a file stream in
/// chunks sized to the room it has left, and one that keeps every chunk
/// reports its own trap, with the actor and handler, and `main` goes on. The
/// case's `wasi` engine row runs the same program under `wasmtime`.
#[test]
fn bounded_file_reader_traps_alone_with_its_location() {
    require_codegen();
    let dir = tempdir();
    let cases = repo_root().join("tests/core-acceptance");
    let source = cases.join("cases/actor-owned-budget-file-reader.hew");
    std::fs::copy(
        cases.join("fixtures/actor-owned-budget-file-reader/block.txt"),
        dir.path().join("block.txt"),
    )
    .expect("copy block");
    for level in ["0", "2"] {
        let output = run(dir.path(), &source, &["--opt-level", level]);
        let stderr = String::from_utf8_lossy(&output.stderr);
        assert!(
            output.stdout == b"1048576\nhoarder trapped: HeapExceeded\nmain continues\n"
                && stderr.contains("hew: failure: HeapExceeded (200)")
                && stderr.contains("in actor Reader#1 handler Reader.hoard")
                && stderr.contains("at Reader.hoard (")
                && !stderr.contains("Reader.drain"),
            "O{level}: only the hoarding reader traps, at its own site:\n{}",
            describe_output(&output)
        );
    }
}

/// A bounded actor holding a regex pattern, a URL and a child process spawns
/// on a small budget: opaque handles are foreign bookkeeping. What they hand
/// back is charged, so a handler that keeps every match traps alone, at its
/// own site. WASI refuses the program (`process-execution` in
/// `wasm-capability-manifest.toml`).
#[test]
fn bounded_actor_holds_foreign_handles_and_charges_their_results() {
    require_codegen();
    let dir = tempdir();
    let source =
        repo_root().join("tests/core-acceptance/cases/actor-owned-budget-foreign-handles.hew");
    for level in ["0", "2"] {
        let output = run(dir.path(), &source, &["--opt-level", level]);
        let stderr = String::from_utf8_lossy(&output.stderr);
        assert!(
            output.stdout == b"14890\nhoarder trapped: HeapExceeded\nmain continues\n"
                && stderr.contains("hew: failure: HeapExceeded (200) at ")
                && stderr.contains("actor-owned-budget-foreign-handles.hew:40:")
                && stderr.contains("in actor Holder#1 handler Holder.hoard")
                && !stderr.contains("main.spawn"),
            "O{level}: the holder spawns and only its hoarding handler traps:\n{}",
            describe_output(&output)
        );
    }
    let refused = run(dir.path(), &source, &["--target", "wasm32-wasi"]);
    assert!(
        !refused.status.success()
            && String::from_utf8_lossy(&refused.stderr).contains("E_TARGET_UNSUPPORTED"),
        "WASI must refuse process execution:\n{}",
        describe_output(&refused)
    );
}

/// A bounded actor holds publication leases and publishes from its own
/// handlers: a lease keeps an actor reference and node bookkeeping, not
/// values of the actor type. WASI refuses the program (`node` in
/// `wasm-capability-manifest.toml`).
#[test]
fn bounded_actor_holds_and_makes_publications() {
    require_codegen();
    let dir = tempdir();
    let source = repo_root().join("tests/core-acceptance/cases/actor-owned-budget-publication.hew");
    for level in ["0", "2"] {
        let output = run(dir.path(), &source, &["--opt-level", level]);
        assert!(
            output.status.success() && output.stdout == b"20\n1\ntrue\n",
            "O{level}: a bounded actor publishes like any other:\n{}",
            describe_output(&output)
        );
    }
    let refused = run(dir.path(), &source, &["--target", "wasm32-wasi"]);
    assert!(
        !refused.status.success()
            && String::from_utf8_lossy(&refused.stderr).contains("E_TARGET_UNSUPPORTED"),
        "WASI must refuse node operations:\n{}",
        describe_output(&refused)
    );
}

/// A bounded actor holds opaque handles of every shape: a stream pair in a
/// field, a closure capturing one, a pair made and taken apart in a handler,
/// and a package's own generic opaque type.
/// Each is foreign bookkeeping, so the actor spawns and runs at O0 and O2.
#[test]
fn bounded_actor_holds_opaque_handles_of_every_shape() {
    require_codegen();
    let dir = tempdir();
    let source = dir.path().join("opaque_shapes.hew");
    std::fs::write(
        &source,
        r#"import std.stream;

#[opaque]
type Cell<T> {}

extern "C" {
    fn hew_stream_channel(capacity: i64) -> stream.StreamPair;
    fn hew_deque_new() -> Cell<i64>;
}

fn peek(pair: stream.StreamPair) -> i64 {
    1
}

#[max_heap(4096)]
actor Holder {
    let pair: stream.StreamPair;
    let probe: fn[send]() -> i64;
    let scalars: Cell<i64>;
    var rounds: i64;

    receive fn run(count: i64) -> i64 {
        for _ in 0..count {
            let local = unsafe { hew_stream_channel(4) };
            let input = stream.pair_stream<bytes>(local);
            let output = stream.pair_sink<bytes>(local);
            local.close();
            input.close();
            output.close();
            rounds = rounds + probe();
        }
        rounds + peek(pair)
    }
}

fn main() {
    let captured = unsafe { hew_stream_channel(4) };
    let holder = spawn Holder {
        pair: unsafe { hew_stream_channel(4) },
        probe: move || { peek(captured) + 2 },
        scalars: unsafe { hew_deque_new() },
        rounds: 0,
    };
    println(holder.run(500).expect("run"));
    stop(holder);
    stopped(holder);
}
"#,
    )
    .expect("write opaque holder");
    for level in ["0", "2"] {
        let output = run(dir.path(), &source, &["--opt-level", level]);
        assert!(
            output.status.success() && output.stdout == b"1501\n",
            "O{level}: a bounded actor holds every opaque shape:\n{}",
            describe_output(&output)
        );
    }
}
