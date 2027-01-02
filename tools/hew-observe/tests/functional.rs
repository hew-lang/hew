//! Functional profiler/observe HTTP harness for `hew observe`.
//!
//! `hew observe` is intentionally TUI-only in non-demo mode: it has no batch or
//! JSON output flag and exits when stdout is not a TTY. This harness therefore
//! exercises the documented profiler HTTP endpoints that the TUI consumes.

use std::collections::BTreeMap;
use std::path::{Path, PathBuf};
use std::process::{Child, Command, Stdio};
use std::time::{Duration, Instant};

use hew_observe_protocol::{
    actor_serial, ActorIdentity, ActorInfo, ClusterMember, ConnectionInfo, CrashEntry, Envelope,
    HistoryEntry, Memory, Metrics, RoutingSnapshot, SupervisorRow, TraceBatch,
    OBSERVE_SCHEMA_VERSION,
};
const FIXTURE_COUNTER_INCREMENTS: u64 = 7;
const EXPECTED_COUNTER_MESSAGES: u64 = FIXTURE_COUNTER_INCREMENTS + 1;
const EXPECTED_PINGER_MESSAGES: u64 = 1;
const EXPECTED_ACTORS_SPAWNED: u64 = 3;
// The stopped LocalCycle is freed once its terminal cleanup ends.
const EXPECTED_ACTORS_LIVE: u64 = EXPECTED_ACTORS_SPAWNED - 1;
const EXPECTED_ACTOR_TURNS: u64 = EXPECTED_COUNTER_MESSAGES + EXPECTED_PINGER_MESSAGES + 1;
const EXPECTED_TASKS_SPAWNED: u64 = EXPECTED_ACTORS_SPAWNED;

#[derive(Debug, Default)]
struct Snapshot {
    metrics: Metrics,
    actors: Vec<ActorInfo>,
    memory: Memory,
    _history: Vec<HistoryEntry>,
    _cluster_members: Vec<ClusterMember>,
    _connections: Vec<ConnectionInfo>,
    _routing: RoutingSnapshot,
    traces: TraceBatch,
    _supervisors: Vec<SupervisorRow>,
    _crashes: Vec<CrashEntry>,
    scrape: String,
}

struct ChildGuard {
    child: Option<Child>,
}

struct BuiltFixture {
    dir: tempfile::TempDir,
    binary: PathBuf,
}

impl ChildGuard {
    fn new(child: Child) -> Self {
        Self { child: Some(child) }
    }

    fn output_after_kill(mut self) -> String {
        let Some(mut child) = self.child.take() else {
            return "child process already collected".to_owned();
        };
        let _ = child.kill();
        match child.wait_with_output() {
            Ok(output) => format!(
                "stdout:\n{}\nstderr:\n{}",
                String::from_utf8_lossy(&output.stdout),
                String::from_utf8_lossy(&output.stderr)
            ),
            Err(error) => format!("failed to collect child output after kill: {error}"),
        }
    }
}

impl Drop for ChildGuard {
    fn drop(&mut self) {
        if let Some(child) = &mut self.child {
            if matches!(child.try_wait(), Ok(None)) {
                let _ = child.kill();
                let _ = child.wait();
            }
        }
    }
}

#[test]
#[ignore = "run by `make observe-functional-test` with built compiler artifacts"]
fn profiler_endpoint_captures_fixture_observability_data() {
    let fixture = build_fixture_binary();
    let port = hew_testutil::port::reserve_loopback_port();
    let base_url = format!("http://127.0.0.1:{port}");
    let child = ChildGuard::new(
        Command::new(&fixture.binary)
            .env("HEW_PPROF", format!("127.0.0.1:{port}"))
            .env("HEW_OBSERVE", "hot")
            .env("HEW_PROF_OUTPUT", "both")
            .current_dir(fixture.dir.path())
            .stdout(Stdio::piped())
            .stderr(Stdio::piped())
            .spawn()
            .unwrap_or_else(|error| {
                panic!("failed to start {}: {error}", fixture.binary.display())
            }),
    );

    let client = reqwest::blocking::Client::builder()
        .timeout(Duration::from_millis(750))
        .build()
        .expect("build HTTP client");

    match wait_for_valid_snapshot(&client, &base_url) {
        Ok(snapshot) => assert_snapshot_has_expected_data(&snapshot),
        Err(error) => {
            panic!("{error}\n{}", child.output_after_kill());
        }
    }
    let mut child = child;
    let deadline = Instant::now() + Duration::from_secs(20);
    while matches!(
        child.child.as_mut().expect("owned fixture").try_wait(),
        Ok(None)
    ) {
        assert!(
            Instant::now() < deadline,
            "fixture did not exit after its sleep"
        );
        std::thread::sleep(Duration::from_millis(50));
    }
    let output = child
        .child
        .take()
        .expect("owned fixture")
        .wait_with_output()
        .expect("collect fixture");
    assert!(
        output.status.success(),
        "fixture failed: {}",
        String::from_utf8_lossy(&output.stderr)
    );
    let profile =
        std::fs::read_to_string(fixture.dir.path().join("hew-profile.txt")).expect("exit profile");
    assert!(profile.contains("Live Rc blocks by payload type (including weak-only headers):\n  1 Option<RootCycle>\n"), "{profile}");
    assert!(
        !profile.contains("WeakOnly")
            && !profile.contains("FreedPayload")
            && !profile.contains("RcNode"),
        "{profile}"
    );
    assert!(
        fixture
            .dir
            .path()
            .join("hew-profile.pb.gz")
            .metadata()
            .expect("exit pprof")
            .len()
            > 0
    );
}

fn enrol_observe_nodes(directory: &Path, nodes: &[(&str, &Path, &str)]) {
    let authority = directory.join("authority.key");
    hew_runtime::cluster_admission::authority_identity(&authority)
        .expect("create cluster authority");
    for &(name, key, expected) in nodes {
        let identity =
            hew_runtime::node_signer::NodeSigner::load_or_create(key).expect("load identity");
        assert_eq!(
            &hew_runtime::peer_binding::hex_lower(identity.public().as_bytes()),
            expected
        );
        let credential = identity.public();
        let bundle = hew_runtime::cluster_admission::issue(&authority, &credential)
            .expect("issue enrolment");
        hew_runtime::cluster_admission::write_bundle(
            &directory.join(format!("{name}.enrollment")),
            &bundle,
        )
        .expect("install enrolment");
    }
}

/// `supervisor.restarts_by_child_total` reports each child's lifetime restart total
/// separately: a supervisor with two children restarted a different number of
/// times must emit two distinct series values, not a shared or collapsed one.
#[test]
#[ignore = "run by `make observe-functional-test` with built compiler artifacts"]
fn restarts_by_child_counts_each_child_separately() {
    let fixture = build_restarts_fixture_binary();
    let first_key = fixture.dir.path().join("first.key");
    let second_key = fixture.dir.path().join("second.key");
    let first_identity = mint_observe_identity(&fixture.binary, &first_key);
    let second_identity = mint_observe_identity(&fixture.binary, &second_key);
    enrol_observe_nodes(
        fixture.dir.path(),
        &[
            ("first", &first_key, &first_identity),
            ("second", &second_key, &second_identity),
        ],
    );
    let first_node_port = hew_testutil::port::reserve_loopback_port();
    let second_node_port = hew_testutil::port::reserve_loopback_port();
    let port = hew_testutil::port::reserve_loopback_port();
    let base_url = format!("http://127.0.0.1:{port}");
    let child = ChildGuard::new(
        Command::new(&fixture.binary)
            .env("HEW_PPROF", format!("127.0.0.1:{port}"))
            .env("HEW_OBSERVE", "hot")
            .env("HEW_WORKERS", "1")
            .env("HEW_OBSERVE_KEY", &first_key)
            .env(
                "HEW_OBSERVE_CLUSTER",
                fixture.dir.path().join("first.enrollment"),
            )
            .env(
                "HEW_OBSERVE_BIND",
                format!("tcp://127.0.0.1:{first_node_port}"),
            )
            .env(
                "HEW_OBSERVE_CONNECT",
                format!("tcp://127.0.0.1:{second_node_port}"),
            )
            .stdout(Stdio::piped())
            .stderr(Stdio::piped())
            .spawn()
            .unwrap_or_else(|error| {
                panic!("failed to start {}: {error}", fixture.binary.display())
            }),
    );
    let _peer = ChildGuard::new(
        Command::new(&fixture.binary)
            .env("HEW_WORKERS", "1")
            .env("HEW_OBSERVE", "hot")
            .env("HEW_OBSERVE_KEY", &second_key)
            .env(
                "HEW_OBSERVE_CLUSTER",
                fixture.dir.path().join("second.enrollment"),
            )
            .env(
                "HEW_OBSERVE_BIND",
                format!("tcp://127.0.0.1:{second_node_port}"),
            )
            .stdout(Stdio::piped())
            .stderr(Stdio::piped())
            .spawn()
            .expect("start authenticated observe peer"),
    );

    let client = reqwest::blocking::Client::builder()
        .timeout(Duration::from_millis(750))
        .build()
        .expect("build HTTP client");

    let deadline = Instant::now() + Duration::from_secs(10);
    let mut last_error = "restarts-by-child fixture was not contacted".to_owned();
    let mut scrape = String::new();
    while Instant::now() < deadline {
        match fetch_text(&client, &base_url, "/api/observe/scrape") {
            Ok(text) => {
                let a = restart_count(&text, "a");
                let b = restart_count(&text, "b");
                scrape = text;
                if a == Some(1) && b == Some(3) {
                    match validate_supervisor_drill_down(&client, &base_url) {
                        Ok(lossy) => {
                            wait_for_node_shutdown(&client, &base_url);
                            wait_for_supervisor_stop(&client, &base_url);
                            wait_for_actor_freed(&client, &base_url, &lossy);
                            return;
                        }
                        Err(error) => last_error = error,
                    }
                } else {
                    last_error = format!("observed restarts a={a:?} b={b:?}");
                }
            }
            Err(error) => last_error = error,
        }
        std::thread::sleep(Duration::from_millis(100));
    }
    panic!(
        "timed out waiting for the expected restart counts: {last_error}\n\
         last scrape:\n{scrape}\n{}",
        child.output_after_kill()
    );
}

fn mint_observe_identity(binary: &Path, key: &Path) -> String {
    let output = Command::new(binary)
        .env("HEW_OBSERVE_KEY", key)
        .env("HEW_OBSERVE_MINT", "1")
        .output()
        .expect("mint node identity");
    assert!(
        output.status.success(),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
    String::from_utf8(output.stdout)
        .expect("identity UTF-8")
        .lines()
        .find_map(|line| line.strip_prefix("IDENTITY ").map(str::to_owned))
        .expect("minted identity")
}

fn wait_for_node_shutdown(client: &reqwest::blocking::Client, base_url: &str) {
    let deadline = Instant::now() + Duration::from_secs(12);
    while Instant::now() < deadline {
        if let Ok(metrics) = fetch_json::<Metrics>(client, base_url, "/api/metrics") {
            if metrics.runtime_series.as_ref().is_some_and(|series| {
                ["node.peers", "node.routes", "swim.alive"]
                    .iter()
                    .all(|name| {
                        series
                            .iter()
                            .any(|metric| metric.name == *name && metric.value == 0)
                    })
            }) {
                let tree: Vec<SupervisorRow> = fetch_json(client, base_url, "/api/supervisors")
                    .expect("Observe remains live after Node.shutdown");
                let routing: RoutingSnapshot = fetch_json(client, base_url, "/api/routing/table")
                    .expect("routing snapshot remains live after shutdown");
                assert!(!tree.is_empty(), "supervisor roots remain observable");
                assert!(routing.routes.is_empty(), "retired node routes disappear");
                return;
            }
        }
        std::thread::sleep(Duration::from_millis(100));
    }
    panic!("Observe did not expose orderly node shutdown");
}

fn wait_for_supervisor_stop(client: &reqwest::blocking::Client, base_url: &str) {
    let deadline = Instant::now() + Duration::from_secs(10);
    while Instant::now() < deadline {
        let tree: Vec<SupervisorRow> = fetch_json(client, base_url, "/api/supervisors")
            .expect("supervisor snapshots remain valid during stop");
        if tree.is_empty() {
            return;
        }
        std::thread::sleep(Duration::from_millis(10));
    }
    panic!("stopped supervisor remained in the live tree");
}

/// A stopped actor is freed once its terminal cleanup ends, and its actor row
/// and mailbox loss series go with the allocation.
fn wait_for_actor_freed(
    client: &reqwest::blocking::Client,
    base_url: &str,
    identity: &ActorIdentity,
) {
    let label = format!("{{actor=\"{}\"}}", actor_serial(identity.actor_id));
    let deadline = Instant::now() + Duration::from_secs(10);
    while Instant::now() < deadline {
        let actors: Vec<ActorInfo> = fetch_json(client, base_url, "/api/actors")
            .expect("Observe remains live after the actor stops");
        let scrape = fetch_text(client, base_url, "/api/observe/scrape")
            .expect("scrape remains live after the actor stops");
        let listed = actors.iter().any(|actor| {
            actor.origin.as_ref().is_some_and(|origin| {
                origin.identity.actor_id == identity.actor_id
                    && origin.identity.spawn_serial == identity.spawn_serial
            })
        });
        if !listed && !scrape.contains(&label) {
            return;
        }
        std::thread::sleep(Duration::from_millis(10));
    }
    panic!("stopped actor {identity:?} remained observable");
}

/// The actor row, its identity and its loss series carry one serial.
fn validate_loss_serial(
    client: &reqwest::blocking::Client,
    base_url: &str,
    lossy: &ActorInfo,
    identity: &ActorIdentity,
) -> Result<(), String> {
    let serial = identity.spawn_serial.ok_or("missing Lossy serial")?;
    let scrape = fetch_text(client, base_url, "/api/observe/scrape")?;
    if actor_serial(lossy.id) != serial
        || !scrape.contains(&format!(
            "mailbox_dropped_new_total{{actor=\"{serial}\"}} 1\n"
        ))
    {
        return Err(format!("Lossy {serial} is not numbered alike: {scrape}"));
    }
    Ok(())
}

/// The role `role` names its supervisor, its current actor and each of its
/// crashes, as many as its `restarts`.
fn validate_role(
    role: &str,
    restarts: u64,
    rows: &[SupervisorRow],
    actors: &[ActorInfo],
    traces: &TraceBatch,
    crashes: &[CrashEntry],
) -> Result<(), String> {
    let details = rows
        .iter()
        .filter_map(|row| row.details.as_ref())
        .find(|details| details.role.as_deref() == Some(role))
        .ok_or_else(|| format!("missing structured role {role}"))?;
    if details.restarts != Some(restarts)
        || details.producer_instance_id != traces.producer_instance_id
    {
        return Err(format!("incorrect role details: {details:?}"));
    }
    let actor = details
        .actor
        .as_ref()
        .ok_or("missing current role incarnation")?;
    if !actors.iter().any(|candidate| {
        candidate.origin.as_ref().is_some_and(|origin| {
            origin.producer_instance_id == details.producer_instance_id
                && origin.identity.actor_id == actor.actor_id
                && origin.identity.spawn_serial == actor.spawn_serial
                && origin.identity.spawn_serial.is_some()
        })
    }) {
        return Err(format!("role {role} does not identify its current actor"));
    }
    let owner = details
        .owner
        .as_ref()
        .ok_or("missing supervisor identity")?;
    let owner_type = owner.actor_type.clone().ok_or("unnamed supervisor")?;
    if !traces.events.iter().any(|event| {
        event.event_type == "supervisor_restart"
            && event
                .subject
                .as_ref()
                .and_then(|subject| subject.actor.as_ref())
                .is_some_and(|actor| {
                    actor.actor_id == owner.actor_id
                        && actor.spawn_serial == owner.spawn_serial
                        && actor.spawn_serial.is_some()
                        && actor.actor_type == Some(owner_type.clone())
                })
    }) {
        return Err(format!(
            "missing alias-proof supervisor decision for {role}"
        ));
    }
    // Each crash names its role.
    let path = format!("{owner_type}#{}/{role}", actor_serial(owner.actor_id));
    let of_role: Vec<_> = crashes
        .iter()
        .filter(|crash| crash.supervisor.as_deref() == Some(&path))
        .collect();
    if of_role.len() as u64 != restarts {
        return Err(format!(
            "{path} crashed {} times: {crashes:?}",
            of_role.len()
        ));
    }
    Ok(())
}

/// Validate the drill-down and return the identity of the live `Lossy` actor
/// whose declared loss it observed.
fn validate_supervisor_drill_down(
    client: &reqwest::blocking::Client,
    base_url: &str,
) -> Result<ActorIdentity, String> {
    let rows: Vec<SupervisorRow> = fetch_json(client, base_url, "/api/supervisors")?;
    let actors: Vec<ActorInfo> = fetch_json(client, base_url, "/api/actors")?;
    let traces: TraceBatch = fetch_json(client, base_url, "/api/traces")?;
    if traces.events.iter().any(|event| {
        matches!(
            event.event_type.as_str(),
            "spawn" | "crash" | "stop" | "supervisor_restart"
        ) && event.handler_name.is_some()
    }) {
        return Err("lifecycle event reported an unrelated handler".to_owned());
    }
    let crashes: Vec<CrashEntry> = fetch_json(client, base_url, "/api/crashes")?;
    let known = ["crash", "supervisor_restart"];
    let events = traces.events.iter().map(|event| event.event_type.as_str());
    let order: Vec<_> = events.filter(|event| known.contains(event)).collect();
    if order.chunks(2).any(|pair| pair != known) {
        return Err(format!("a restart does not follow its crash: {order:?}"));
    }
    for (role, restarts) in [("a", 1), ("b", 3)] {
        validate_role(role, restarts, &rows, &actors, &traces, &crashes)?;
    }
    let lossy = actors
        .iter()
        .find(|actor| actor.actor_type == "Lossy")
        .ok_or("missing live Lossy actor")?;
    let mailbox = lossy.mailbox.as_ref().ok_or("missing mailbox details")?;
    if mailbox.capacity != 1
        || mailbox.policy != "drop_new"
        || mailbox.dropped_new != 1
        || mailbox.dropped_on_stop != 0
        || mailbox.dropped_old != 0
        || mailbox.coalesced != 0
    {
        return Err(format!("incorrect committed mailbox losses: {mailbox:?}"));
    }
    let identity = lossy
        .origin
        .as_ref()
        .map(|origin| origin.identity.clone())
        .ok_or("missing Lossy identity")?;
    validate_loss_serial(client, base_url, lossy, &identity)?;
    let metrics: Metrics = fetch_json(client, base_url, "/api/metrics")?;
    let series = metrics.runtime_series.ok_or("missing runtime series")?;
    for name in [
        "node.peers",
        "node.routes",
        "node.gossip_in_total",
        "node.gossip_out_total",
        "swim.alive",
        "registry.names",
    ] {
        if !series
            .iter()
            .any(|metric| metric.name == name && metric.value > 0)
        {
            return Err(format!("missing useful node metric {name}: {series:?}"));
        }
    }
    Ok(identity)
}

#[test]
#[ignore = "run by `make observe-functional-test` with the positive endpoint test"]
fn observe_snapshot_validation_rejects_no_data() {
    let snapshot = Snapshot {
        scrape: "actors_live 0\nactors_turns_total 0\nheap_live_bytes 0\n".to_owned(),
        ..Snapshot::default()
    };

    let error = validate_snapshot(&snapshot).expect_err("empty observe data must be rejected");
    assert_eq!(error, "expected exactly 1 Counter actor, observed 0");
}

fn build_fixture_binary() -> BuiltFixture {
    ensure_compiler_artifacts();

    let out_dir = tempfile::tempdir().expect("create fixture output directory");
    let binary = out_dir.path().join(format!(
        "observe-test-fixture{}",
        std::env::consts::EXE_SUFFIX
    ));
    let fixture = repo_root().join("examples/observe-test-fixture.hew");
    let hew = hew_binary_path();
    let output = Command::new(&hew)
        .args(["build"])
        .args([
            "--opt-level",
            &std::env::var("HEW_OBSERVE_TEST_OPT_LEVEL").unwrap_or_else(|_| "0".to_owned()),
        ])
        .arg(&fixture)
        .args(["-o"])
        .arg(&binary)
        .current_dir(repo_root())
        .output()
        .unwrap_or_else(|error| panic!("failed to run {} build: {error}", hew.display()));

    assert!(
        output.status.success(),
        "failed to build observe fixture with {}\nstdout:\n{}\nstderr:\n{}",
        hew.display(),
        String::from_utf8_lossy(&output.stdout),
        String::from_utf8_lossy(&output.stderr)
    );
    BuiltFixture {
        dir: out_dir,
        binary,
    }
}

fn build_restarts_fixture_binary() -> BuiltFixture {
    ensure_compiler_artifacts();

    let out_dir = tempfile::tempdir().expect("create restarts fixture output directory");
    let binary = out_dir.path().join(format!(
        "observe-restarts-fixture{}",
        std::env::consts::EXE_SUFFIX
    ));
    let fixture = repo_root().join("examples/observe-restarts-fixture.hew");
    let hew = hew_binary_path();
    let output = Command::new(&hew)
        .args(["build"])
        .args([
            "--opt-level",
            &std::env::var("HEW_OBSERVE_TEST_OPT_LEVEL").unwrap_or_else(|_| "0".to_owned()),
        ])
        .arg(&fixture)
        .args(["-o"])
        .arg(&binary)
        .current_dir(repo_root())
        .output()
        .unwrap_or_else(|error| panic!("failed to run {} build: {error}", hew.display()));

    assert!(
        output.status.success(),
        "failed to build observe-restarts fixture with {}\nstdout:\n{}\nstderr:\n{}",
        hew.display(),
        String::from_utf8_lossy(&output.stdout),
        String::from_utf8_lossy(&output.stderr)
    );
    BuiltFixture {
        dir: out_dir,
        binary,
    }
}

fn ensure_compiler_artifacts() {
    // Both artifacts are shared-target writes. Building either one here
    // directly would make this suite an unlocked writer racing every other
    // nextest process's read of the same paths.
    hew_testutil::ensure_hew_bin_built().expect("build the hew binary");
    hew_testutil::ensure_hew_lib_built().expect("build libhew.a");
}

fn repo_root() -> &'static Path {
    Path::new(env!("CARGO_MANIFEST_DIR"))
        .ancestors()
        .nth(2)
        .expect("hew-observe crate should live under the repository root")
}

fn target_dir() -> PathBuf {
    std::env::var_os("CARGO_TARGET_DIR").map_or_else(|| repo_root().join("target"), PathBuf::from)
}

fn profile_dir() -> &'static str {
    if cfg!(debug_assertions) {
        "debug"
    } else {
        "release"
    }
}

fn hew_binary_path() -> PathBuf {
    if let Some(path) = std::env::var_os("CARGO_BIN_EXE_hew") {
        return PathBuf::from(path);
    }
    target_dir()
        .join(profile_dir())
        .join(format!("hew{}", std::env::consts::EXE_SUFFIX))
}

fn wait_for_valid_snapshot(
    client: &reqwest::blocking::Client,
    base_url: &str,
) -> Result<Snapshot, String> {
    let deadline = Instant::now() + Duration::from_secs(10);
    let mut last_error = "profiler endpoint was not contacted".to_owned();
    while Instant::now() < deadline {
        match fetch_snapshot(client, base_url).and_then(|snapshot| {
            validate_snapshot(&snapshot)?;
            Ok(snapshot)
        }) {
            Ok(snapshot) => return Ok(snapshot),
            Err(error) => last_error = error,
        }
        std::thread::sleep(Duration::from_millis(100));
    }
    Err(format!(
        "timed out waiting for valid observe data from {base_url}: {last_error}"
    ))
}

fn fetch_snapshot(client: &reqwest::blocking::Client, base_url: &str) -> Result<Snapshot, String> {
    Ok(Snapshot {
        metrics: fetch_json(client, base_url, "/api/metrics")?,
        memory: fetch_json(client, base_url, "/api/memory")?,
        actors: fetch_json(client, base_url, "/api/actors")?,
        _history: fetch_json(client, base_url, "/api/metrics/history")?,
        _cluster_members: fetch_json(client, base_url, "/api/cluster/members")?,
        _connections: fetch_json(client, base_url, "/api/connections")?,
        _routing: fetch_json(client, base_url, "/api/routing/table")?,
        traces: fetch_json(client, base_url, "/api/traces")?,
        _supervisors: fetch_json(client, base_url, "/api/supervisors")?,
        _crashes: fetch_json(client, base_url, "/api/crashes")?,
        scrape: fetch_text(client, base_url, "/api/observe/scrape")?,
    })
}

fn fetch_json<T: serde::de::DeserializeOwned>(
    client: &reqwest::blocking::Client,
    base_url: &str,
    path: &str,
) -> Result<T, String> {
    let url = format!("{base_url}{path}");
    let response = client
        .get(&url)
        .send()
        .map_err(|error| format!("GET {url} failed: {error}"))?
        .error_for_status()
        .map_err(|error| format!("GET {url} returned non-success status: {error}"))?;
    let envelope: Envelope<T> = serde_json::from_reader(std::io::BufReader::new(response))
        .map_err(|error| format!("GET {url} returned invalid envelope JSON: {error}"))?;
    if envelope.schema_version != OBSERVE_SCHEMA_VERSION {
        return Err(format!(
            "GET {url} schema_version mismatch: expected {OBSERVE_SCHEMA_VERSION}, got {}",
            envelope.schema_version
        ));
    }
    Ok(envelope.data)
}

fn fetch_text(
    client: &reqwest::blocking::Client,
    base_url: &str,
    path: &str,
) -> Result<String, String> {
    let url = format!("{base_url}{path}");
    client
        .get(&url)
        .send()
        .map_err(|error| format!("GET {url} failed: {error}"))?
        .error_for_status()
        .map_err(|error| format!("GET {url} returned non-success status: {error}"))?
        .text()
        .map_err(|error| format!("GET {url} returned invalid text: {error}"))
}

fn validate_snapshot(snapshot: &Snapshot) -> Result<(), String> {
    let counter = exactly_one_actor(&snapshot.actors, "Counter")?;
    if counter.msgs != EXPECTED_COUNTER_MESSAGES {
        return Err(format!(
            "Counter processed {} messages, expected exactly {EXPECTED_COUNTER_MESSAGES}",
            counter.msgs
        ));
    }

    let pinger = exactly_one_actor(&snapshot.actors, "Pinger")?;
    if pinger.msgs != EXPECTED_PINGER_MESSAGES {
        return Err(format!(
            "Pinger processed {} messages, expected exactly {EXPECTED_PINGER_MESSAGES}",
            pinger.msgs
        ));
    }

    let sweep = snapshot
        .traces
        .events
        .iter()
        .find_map(|event| event.rc_sweep.as_ref())
        .ok_or("actor-terminal Rc sweep is missing from the typed trace batch")?;
    if sweep.count != 1
        || sweep.by_type.len() != 1
        || sweep.by_type[0].count != 1
        || !sweep.by_type[0].type_name.contains("RcNode")
    {
        return Err(format!("unexpected Rc sweep summary: {sweep:?}"));
    }

    let live = snapshot
        .memory
        .rc_live_by_type
        .as_ref()
        .ok_or("Rc census missing from memory")?;
    if live.len() != 2
        || live.iter().any(|entry| entry.count != 1)
        || !live.iter().any(|entry| entry.type_name == "WeakOnly")
        || !live
            .iter()
            .any(|entry| entry.type_name == "Option<RootCycle>")
    {
        return Err(format!("unexpected live Rc census: {live:?}"));
    }

    validate_scheduler_metrics(&snapshot.metrics)?;
    validate_memory_metrics(&snapshot.metrics)?;
    validate_scrape_metrics(&snapshot.scrape)?;
    Ok(())
}

fn exactly_one_actor<'a>(
    actors: &'a [ActorInfo],
    actor_type: &str,
) -> Result<&'a ActorInfo, String> {
    let matches = actors
        .iter()
        .filter(|actor| actor.actor_type == actor_type)
        .collect::<Vec<_>>();
    if matches.len() != 1 {
        return Err(format!(
            "expected exactly 1 {actor_type} actor, observed {}",
            matches.len()
        ));
    }
    Ok(matches[0])
}

fn validate_scheduler_metrics(metrics: &Metrics) -> Result<(), String> {
    if metrics.messages_sent < EXPECTED_ACTOR_TURNS {
        return Err(format!(
            "scheduler messages_sent={} below fixture boundary {EXPECTED_ACTOR_TURNS}",
            metrics.messages_sent
        ));
    }
    if metrics.messages_received < EXPECTED_ACTOR_TURNS {
        return Err(format!(
            "scheduler messages_received={} below fixture boundary {EXPECTED_ACTOR_TURNS}",
            metrics.messages_received
        ));
    }
    if metrics.tasks_spawned < EXPECTED_TASKS_SPAWNED {
        return Err(format!(
            "scheduler tasks_spawned={} below fixture boundary {EXPECTED_TASKS_SPAWNED}",
            metrics.tasks_spawned
        ));
    }
    if metrics.tasks_completed > metrics.tasks_spawned {
        return Err(format!(
            "scheduler tasks_completed={} exceeded tasks_spawned={}",
            metrics.tasks_completed, metrics.tasks_spawned
        ));
    }
    Ok(())
}

fn validate_memory_metrics(metrics: &Metrics) -> Result<(), String> {
    if metrics.peak_bytes_live == 0 {
        return Err("memory peak_bytes_live stayed at 0".to_owned());
    }
    if metrics.bytes_allocated < metrics.bytes_freed {
        return Err(format!(
            "memory bytes_allocated={} below bytes_freed={}",
            metrics.bytes_allocated, metrics.bytes_freed
        ));
    }
    if metrics.alloc_count < metrics.dealloc_count {
        return Err(format!(
            "memory alloc_count={} below dealloc_count={}",
            metrics.alloc_count, metrics.dealloc_count
        ));
    }
    if metrics.peak_bytes_live < metrics.bytes_live {
        return Err(format!(
            "memory peak_bytes_live={} below bytes_live={}",
            metrics.peak_bytes_live, metrics.bytes_live
        ));
    }
    Ok(())
}

fn validate_scrape_metrics(scrape: &str) -> Result<(), String> {
    let values = scrape_values(scrape);
    expect_scrape_value(&values, "actors_live", EXPECTED_ACTORS_LIVE)?;
    expect_scrape_value(&values, "actors_turns_total", EXPECTED_ACTOR_TURNS)?;
    expect_scrape_value(
        &values,
        "actors_attributed_turns_total",
        EXPECTED_ACTOR_TURNS,
    )?;
    expect_handler_turns(scrape, "Counter.increment", FIXTURE_COUNTER_INCREMENTS)?;
    expect_handler_turns(scrape, "Counter.total", 1)?;
    expect_handler_turns(scrape, "Pinger.ping", 1)?;
    Ok(())
}

fn scrape_values(scrape: &str) -> BTreeMap<String, u64> {
    scrape
        .lines()
        .filter_map(|line| {
            if line.starts_with('#') || line.contains('{') {
                return None;
            }
            let (name, value) = line.split_once(' ')?;
            let parsed = value.parse::<u64>().ok()?;
            Some((name.to_owned(), parsed))
        })
        .collect()
}

fn expect_scrape_value(
    values: &BTreeMap<String, u64>,
    name: &str,
    expected: u64,
) -> Result<(), String> {
    match values.get(name) {
        Some(actual) if *actual == expected => Ok(()),
        Some(actual) => Err(format!(
            "scrape metric {name}={actual}, expected exactly {expected}"
        )),
        None => Err(format!("scrape metric {name} missing")),
    }
}

fn expect_handler_turns(scrape: &str, handler: &str, expected: u64) -> Result<(), String> {
    let prefix = "actors_attributed_turns_by_handler_total{";
    let needle = format!("handler=\"{handler}\"");
    let mut observed = Vec::new();
    for line in scrape.lines() {
        if line.starts_with(prefix) && line.contains(&needle) {
            let (_, value) = line
                .rsplit_once(' ')
                .ok_or_else(|| format!("handler line has no value: {line}"))?;
            observed.push(
                value
                    .parse::<u64>()
                    .map_err(|error| format!("handler line value is not u64: {line}: {error}"))?,
            );
        }
    }
    match observed.as_slice() {
        [actual] if *actual == expected => Ok(()),
        [actual] => Err(format!(
            "handler {handler} turns={actual}, expected exactly {expected}"
        )),
        [] => Err(format!("handler {handler} turn series missing")),
        many => Err(format!(
            "handler {handler} emitted {} turn series, expected exactly 1",
            many.len()
        )),
    }
}

/// Read the `supervisor_restarts_by_child_total{...,child="<child>"}` value
/// off a scrape, regardless of which `supervisor="..."` label carries it —
/// the restarts-fixture registers exactly one supervisor, so the child label
/// alone disambiguates the row.
fn restart_count(scrape: &str, child: &str) -> Option<u64> {
    let prefix = "supervisor_restarts_by_child_total{";
    let needle = format!("child=\"{child}\"");
    scrape
        .lines()
        .find(|line| line.starts_with(prefix) && line.contains(&needle))
        .and_then(|line| line.rsplit_once(' '))
        .and_then(|(_, value)| value.parse::<u64>().ok())
}

fn assert_snapshot_has_expected_data(snapshot: &Snapshot) {
    validate_snapshot(snapshot).expect("snapshot should already have been validated");
}
