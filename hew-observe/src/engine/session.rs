//! A connection to one or more running programs and the last state read from
//! them. The state stays when a program ends.

#[cfg(unix)]
use std::path::{Path, PathBuf};
use std::time::{Duration, Instant};

use hew_observe_protocol::Recording;

use super::client::{
    ClientError, ClusterClient, ClusterMember, ConnectionInfo, ConnectionStatus, Metrics,
    ProfilerClient, RoutingSnapshot, TracePage,
};
#[cfg(unix)]
use super::discovery;
use super::map::{MapHistory, SystemMap};
use super::program::{Endpoint, Launch, Program};
use super::system::System;
use super::trace::TraceLog;

/// Bound trace catch-up work per node so a hot producer cannot starve metrics
/// or another node during one refresh.
const MAX_TRACE_PAGES_PER_REFRESH: usize = 8;

/// Scan interval for auto-discovery re-scans.
#[cfg(unix)]
const DISCOVERY_SCAN_INTERVAL: Duration = Duration::from_secs(3);

/// Everything one refresh reads.
#[derive(Debug, Clone, Default)]
pub struct Snapshot {
    pub metrics: Metrics,
    /// To the second while the program runs.
    pub uptime_ns: u64,
    pub system: System,
    pub map: SystemMap,
    pub trace: TraceLog,
    pub members: Vec<ClusterMember>,
    pub connections: Vec<ConnectionInfo>,
    pub routing: RoutingSnapshot,
    /// Messages sent each second since the previous reading.
    pub message_rate: Option<f64>,
}

#[derive(Debug)]
pub struct Session {
    pub now: Snapshot,
    pub status: ConnectionStatus,
    cluster: Option<ClusterClient>,
    base_url: String,
    active_node: String,
    multi_process: bool,
    /// Re-scan for a program while none is connected.
    auto_discover: bool,
    #[cfg(unix)]
    last_discovery_scan: Instant,
    last_read: Option<Instant>,
    started: Instant,
    map_history: MapHistory,
    /// The program this session started.
    program: Option<Program>,
}

impl Session {
    /// Follow a program from its start past its end.
    #[must_use]
    pub fn launched(launch: Launch) -> Self {
        let mut session = Self::build(None, launch.name.clone(), false);
        session.program = Some(Program::new(launch));
        session
    }

    /// Show the state that a program recorded as it ended.
    #[must_use]
    pub fn recorded(label: &str, recording: Recording) -> Self {
        let mut session = Self::build(None, label.to_owned(), false);
        session.finish(recording);
        session
    }

    #[must_use]
    pub fn program(&self) -> Option<&Program> {
        self.program.as_ref()
    }

    /// Whether the started program's owner asked the observer to end.
    pub fn must_stop(&mut self) -> bool {
        self.program.as_mut().is_some_and(Program::must_stop)
    }

    /// Whether any state was read, now or before the program ended.
    #[must_use]
    pub fn has_state(&self) -> bool {
        self.last_read.is_some()
    }

    /// Look at the started program: connect once it listens, and read what it
    /// recorded once it has ended. Whether there is anything new to show.
    pub fn poll_program(&mut self) -> bool {
        let Some(program) = &mut self.program else {
            return false;
        };
        let running = program.end.is_none();
        let news = program.poll();
        if running && program.end.is_some() {
            let recording = program.recording();
            self.cluster = None;
            self.status = ConnectionStatus::Disconnected;
            if let Some(recording) = recording {
                self.finish(recording);
            }
            return true;
        }
        if program.end.is_none() && self.cluster.is_none() {
            self.cluster = match &program.endpoint {
                #[cfg(unix)]
                Endpoint::Discovered => discovery::find_by_pid(program.pid)
                    .map(|found| ClusterClient::from_unix(&found.socket_path, &program.name)),
                #[cfg(not(unix))]
                Endpoint::Discovered => None,
                Endpoint::Tcp(address) => ClusterClient::new(std::slice::from_ref(address)).ok(),
            };
            if self.cluster.is_some() {
                self.refresh();
                return true;
            }
        }
        news
    }

    /// The last state of a program, over what was read while it ran.
    fn finish(&mut self, recording: Recording) {
        let elapsed_s = self
            .last_read
            .map_or(0.0, |last| last.elapsed().as_secs_f64());
        self.now.system = System::read(
            recording.actors,
            &recording.supervisors,
            &recording.crashes,
            &self.now.system,
            elapsed_s,
        );
        // An ended program has no rate: show its whole run.
        self.now.map = MapHistory::default().read(Duration::ZERO, &recording.edges);
        self.now.uptime_ns = recording.uptime_ns;
        self.now.metrics = recording.metrics;
        self.now.members = recording.members;
        self.now.connections = recording.connections;
        self.now.routing = recording.routing;
        let endpoint = self.active_node().to_owned();
        self.now.trace.ingest_recorded(&endpoint, recording.traces);
        self.status = ConnectionStatus::Disconnected;
        self.last_read = Some(Instant::now());
    }

    /// Connect to profilers over TCP.
    ///
    /// # Errors
    /// Returns an error if an address is not a valid HTTP endpoint.
    pub fn tcp(addresses: &[String]) -> Result<Self, ClientError> {
        let base_url = addresses
            .first()
            .map_or_else(|| "localhost:6060".to_owned(), Clone::clone);
        Ok(Self::build(
            Some(ClusterClient::new(addresses)?),
            base_url,
            false,
        ))
    }

    /// Connect to a profiler over a Unix domain socket.
    #[cfg(unix)]
    #[must_use]
    pub fn unix(socket_path: &Path, label: &str) -> Self {
        let cluster = ClusterClient::from_unix(socket_path, label);
        Self::build(Some(cluster), label.to_owned(), false)
    }

    /// Connect to several profilers over Unix domain sockets.
    #[cfg(unix)]
    #[must_use]
    pub fn unix_multi(targets: &[(PathBuf, String)]) -> Self {
        let cluster = ClusterClient::from_unix_nodes(targets);
        let label = targets
            .first()
            .map_or_else(String::new, |(_, label)| label.clone());
        let mut session = Self::build(Some(cluster), label, false);
        session.multi_process = true;
        session
    }

    /// Connect to a discovered profiler, and to another once it ends.
    #[cfg(unix)]
    #[must_use]
    pub fn discovered(socket_path: &Path, label: &str) -> Self {
        let cluster = ClusterClient::from_unix(socket_path, label);
        Self::build(Some(cluster), label.to_owned(), true)
    }

    /// Wait for a profiler to appear.
    #[cfg(unix)]
    #[must_use]
    pub fn waiting() -> Self {
        Self::build(None, String::new(), true)
    }

    /// Show a fixed state without a connection.
    #[must_use]
    pub fn fixed(label: &str, now: Snapshot) -> Self {
        let mut session = Self::build(None, label.to_owned(), false);
        session.now = now;
        session.status = ConnectionStatus::Connected;
        session
    }

    fn build(cluster: Option<ClusterClient>, base_url: String, auto_discover: bool) -> Self {
        Self {
            now: Snapshot::default(),
            status: ConnectionStatus::Connecting,
            cluster,
            active_node: base_url.clone(),
            base_url,
            multi_process: false,
            auto_discover,
            #[cfg(unix)]
            last_discovery_scan: Instant::now(),
            last_read: None,
            started: Instant::now(),
            map_history: MapHistory::default(),
            program: None,
        }
    }

    #[must_use]
    pub fn is_multi_node(&self) -> bool {
        self.configured_nodes() > 1
    }

    /// Whether it reads a program that someone else started.
    #[must_use]
    pub fn is_attached(&self) -> bool {
        self.program.is_none() && self.cluster.is_some()
    }

    /// Whether the nodes are processes on this computer.
    #[must_use]
    pub fn is_multi_process(&self) -> bool {
        self.multi_process
    }

    /// Whether no program has been found yet.
    #[must_use]
    pub fn is_waiting(&self) -> bool {
        self.cluster.is_none() && self.auto_discover
    }

    #[must_use]
    pub fn configured_nodes(&self) -> usize {
        self.cluster
            .as_ref()
            .map_or(1, |cluster| cluster.nodes.len().max(1))
    }

    #[must_use]
    pub fn connected_nodes(&self) -> usize {
        self.cluster.as_ref().map_or(0, |cluster| {
            cluster
                .nodes
                .iter()
                .filter(|node| node.client.status == ConnectionStatus::Connected)
                .count()
        })
    }

    #[must_use]
    pub fn active_node(&self) -> &str {
        if self.active_node.is_empty() {
            &self.base_url
        } else {
            &self.active_node
        }
    }

    /// Why the active node does not answer.
    #[must_use]
    pub fn last_error(&self) -> Option<&ClientError> {
        let cluster = self.cluster.as_ref()?;
        let node = cluster
            .nodes
            .iter()
            .find(|node| node.addr == self.active_node())?;
        node.client.last_error.as_ref()
    }

    /// Show the previous or next node that answers, or any configured node
    /// while none does.
    pub fn switch_node(&mut self, forward: bool) -> bool {
        let Some(cluster) = &self.cluster else {
            return false;
        };
        let connected: Vec<&str> = cluster
            .nodes
            .iter()
            .filter(|node| node.client.status == ConnectionStatus::Connected)
            .map(|node| node.addr.as_str())
            .collect();
        let candidates = if connected.is_empty() {
            cluster
                .nodes
                .iter()
                .map(|node| node.addr.as_str())
                .collect()
        } else {
            connected
        };
        let count = candidates.len();
        if count < 2 {
            return false;
        }
        let at = candidates
            .iter()
            .position(|label| *label == self.active_node());
        let next = match (at, forward) {
            (Some(at), true) => (at + 1) % count,
            (Some(at), false) => (at + count - 1) % count,
            (None, true) => 0,
            (None, false) => count - 1,
        };
        let label = candidates[next].to_owned();
        self.show_node(&label);
        self.refresh();
        true
    }

    /// Another node's state is no baseline for this one's rates.
    fn show_node(&mut self, label: &str) {
        if self.active_node() != label {
            self.now.system = System::default();
            self.now.map = SystemMap::default();
            self.map_history = MapHistory::default();
            self.now.message_rate = None;
            self.last_read = None;
        }
        label.clone_into(&mut self.active_node);
    }

    /// Read every endpoint of the shown node and the events of all nodes.
    pub fn refresh(&mut self) {
        #[cfg(unix)]
        if self.auto_discover {
            self.rediscover_with(discovery::scan_profilers);
        }
        let Some(cluster) = &mut self.cluster else {
            return;
        };
        let mut metrics: Vec<Option<Metrics>> = cluster
            .nodes
            .iter_mut()
            .map(|node| node.client.fetch_metrics())
            .collect();
        self.status = cluster.status();
        // The shown node stays while it answers, so an earlier one that
        // recovers does not replace it.
        let answers =
            |node: &&super::client::NodeClient| node.client.status == ConnectionStatus::Connected;
        let shown = if self.active_node.is_empty() {
            &self.base_url
        } else {
            &self.active_node
        };
        let Some(at) = cluster
            .nodes
            .iter()
            .position(|node| answers(&node) && node.addr == *shown)
            .or_else(|| cluster.nodes.iter().position(|node| answers(&node)))
        else {
            return;
        };
        let mut pages = Vec::new();
        for node in &mut cluster.nodes {
            pages.extend(
                trace_pages(&mut node.client)
                    .into_iter()
                    .map(|page| (node.addr.clone(), page)),
            );
        }
        let label = cluster.nodes[at].addr.clone();
        self.show_node(&label);
        let Some(cluster) = &mut self.cluster else {
            return;
        };
        let client = &mut cluster.nodes[at].client;
        let read_at = Instant::now();
        let elapsed_s = self
            .last_read
            .map_or(0.0, |last| read_at.duration_since(last).as_secs_f64());
        if let Some(infos) = client.fetch_actors() {
            let rows = client.fetch_supervisors().unwrap_or_default();
            let crashes = client.fetch_crashes().unwrap_or_default();
            self.now.system = System::read(infos, &rows, &crashes, &self.now.system, elapsed_s);
        }
        if let Some(edges) = client.fetch_edges() {
            let at = read_at.duration_since(self.started);
            self.now.map = self.map_history.read(at, &edges);
        }
        if let Some(members) = client.fetch_cluster_members() {
            self.now.members = members;
        }
        if let Some(connections) = client.fetch_connections() {
            self.now.connections = connections;
        }
        if let Some(routing) = client.fetch_routing() {
            self.now.routing = routing;
        }
        if let Some(metrics) = metrics[at].take() {
            let sent = metrics
                .messages_sent
                .saturating_sub(self.now.metrics.messages_sent);
            #[expect(
                clippy::cast_precision_loss,
                reason = "a displayed rate needs no more than f64 holds"
            )]
            let rate = (elapsed_s > 0.0).then(|| sent as f64 / elapsed_s);
            self.now.message_rate = rate;
            self.now.uptime_ns = metrics.timestamp_secs.saturating_mul(1_000_000_000);
            self.now.metrics = metrics;
        }
        self.last_read = Some(read_at);
        self.now.trace.ingest(pages);
    }

    /// Connect to the first program that `scan` finds, unless one is
    /// connected or the last scan was too recent.
    #[cfg(unix)]
    fn rediscover_with<F>(&mut self, scan: F)
    where
        F: FnOnce() -> Vec<discovery::DiscoveredProfiler>,
    {
        if self.last_discovery_scan.elapsed() < DISCOVERY_SCAN_INTERVAL {
            return;
        }
        self.last_discovery_scan = Instant::now();
        if self.cluster.is_some() && self.status != ConnectionStatus::Disconnected {
            return;
        }
        if let Some(found) = scan().first() {
            self.cluster = Some(ClusterClient::from_unix(&found.socket_path, &found.program));
            self.base_url.clone_from(&found.program);
            self.show_node(&found.program);
            self.status = ConnectionStatus::Connecting;
        }
    }
}

fn trace_pages(client: &mut ProfilerClient) -> Vec<TracePage> {
    let mut pages = Vec::new();
    if client.status != ConnectionStatus::Connected {
        return pages;
    }
    while pages.len() < MAX_TRACE_PAGES_PER_REFRESH {
        let Some(page) = client.fetch_traces() else {
            break;
        };
        let has_more = page.batch.has_more;
        pages.push(page);
        if !has_more {
            break;
        }
    }
    pages
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::collections::VecDeque;
    use std::io::{BufRead, BufReader, Write};
    use std::net::{TcpListener, TcpStream};
    use std::sync::{
        atomic::{AtomicBool, Ordering},
        Arc, Mutex,
    };
    use std::thread::{self, JoinHandle};

    struct TestTraceServer {
        addr: String,
        state: Arc<Mutex<TestTraceState>>,
        shutdown: Arc<AtomicBool>,
        worker: Option<JoinHandle<()>>,
    }

    struct TestTraceState {
        metrics_timestamp: u64,
        trace_requests: usize,
        trace_paths: Vec<String>,
        trace_responses: VecDeque<String>,
    }

    impl TestTraceServer {
        fn new(trace_responses: Vec<String>) -> Self {
            Self::with_metrics(trace_responses, 1)
        }

        fn with_metrics(trace_responses: Vec<String>, metrics_timestamp: u64) -> Self {
            let listener = TcpListener::bind("127.0.0.1:0").expect("bind trace test server");
            Self::from_listener(listener, trace_responses, metrics_timestamp)
        }

        /// Promote a held `dead_addr_guard()` listener into a live server
        /// without re-binding the port, so no sibling test can take it in between.
        fn from_dead_guard(
            guard: TcpListener,
            trace_responses: Vec<String>,
            metrics_timestamp: u64,
        ) -> Self {
            Self::from_listener(guard, trace_responses, metrics_timestamp)
        }

        fn from_listener(
            listener: TcpListener,
            trace_responses: Vec<String>,
            metrics_timestamp: u64,
        ) -> Self {
            listener
                .set_nonblocking(true)
                .expect("set nonblocking trace test server");
            let addr = listener
                .local_addr()
                .expect("read trace server addr")
                .to_string();
            let state = Arc::new(Mutex::new(TestTraceState {
                metrics_timestamp,
                trace_requests: 0,
                trace_paths: Vec::new(),
                trace_responses: trace_responses.into(),
            }));
            let shutdown = Arc::new(AtomicBool::new(false));
            let worker = {
                let state = Arc::clone(&state);
                let shutdown = Arc::clone(&shutdown);
                thread::spawn(move || loop {
                    match listener.accept() {
                        Ok((stream, _)) => {
                            if shutdown.load(Ordering::SeqCst) {
                                break;
                            }
                            handle_trace_request(stream, &state);
                        }
                        Err(e) if e.kind() == std::io::ErrorKind::WouldBlock => {
                            if shutdown.load(Ordering::SeqCst) {
                                break;
                            }
                            thread::sleep(Duration::from_millis(10));
                        }
                        Err(e) => panic!("accept trace test server connection: {e}"),
                    }
                })
            };
            Self {
                addr,
                state,
                shutdown,
                worker: Some(worker),
            }
        }

        fn addr(&self) -> String {
            self.addr.clone()
        }

        fn trace_requests(&self) -> usize {
            self.state
                .lock()
                .expect("lock trace server state")
                .trace_requests
        }

        fn trace_paths(&self) -> Vec<String> {
            self.state
                .lock()
                .expect("lock trace server state")
                .trace_paths
                .clone()
        }
    }

    impl Drop for TestTraceServer {
        fn drop(&mut self) {
            self.shutdown.store(true, Ordering::SeqCst);
            let _ = TcpStream::connect(&self.addr);
            if let Some(worker) = self.worker.take() {
                worker.join().expect("join trace test server");
            }
        }
    }

    fn handle_trace_request(mut stream: TcpStream, state: &Arc<Mutex<TestTraceState>>) {
        // Accepted sockets can inherit the listener's nonblocking mode on
        // Windows, so force blocking reads before parsing the request.
        stream
            .set_nonblocking(false)
            .expect("set blocking trace request stream");
        let mut reader = BufReader::new(stream.try_clone().expect("clone trace request stream"));
        let mut request_line = String::new();
        reader
            .read_line(&mut request_line)
            .expect("read trace request line");
        loop {
            let mut header = String::new();
            reader
                .read_line(&mut header)
                .expect("read trace request header");
            if header == "\r\n" || header.is_empty() {
                break;
            }
        }

        let path = request_line
            .split_whitespace()
            .nth(1)
            .expect("extract trace request path");
        let inner = trace_response_body(path, state);
        // Wrap in the observe envelope, as hew_runtime::profiler::server::envelope_json does.
        let body = format!(
            r#"{{"schema_version":"{}","data":{inner}}}"#,
            crate::engine::client::OBSERVE_SCHEMA_VERSION,
        );
        let response = format!(
            "HTTP/1.1 200 OK\r\nContent-Type: application/json\r\nContent-Length: {}\r\nConnection: close\r\n\r\n{body}",
            body.len()
        );
        stream
            .write_all(response.as_bytes())
            .expect("write trace response");
    }

    fn trace_response_body(path: &str, state: &Arc<Mutex<TestTraceState>>) -> String {
        match path {
            "/api/metrics" => {
                let metrics_timestamp = state
                    .lock()
                    .expect("lock trace server state")
                    .metrics_timestamp;
                format!(
                    r#"{{"timestamp_secs":"{metrics_timestamp}","tasks_spawned":"0","tasks_completed":"0","steals":"0","messages_sent":"0","messages_received":"0","active_workers":"0","alloc_count":"0","dealloc_count":"0","bytes_allocated":"0","bytes_freed":"0","bytes_live":"0","peak_bytes_live":"0","tcp_bytes_read":"0","tcp_bytes_written":"0","tcp_accept_count":"0","tcp_connect_count":"0","tcp_error_count":"0"}}"#
                )
            }
            "/api/actors" | "/api/metrics/history" | "/api/supervisors" | "/api/crashes" | "/api/edges" => {
                "[]".to_owned()
            }
            "/api/cluster/members" | "/api/connections" => "[]".to_owned(),
            "/api/routing/table" => r#"{"local_node_id":"unconfigured","local_route_slot":0,"session_incarnation":0,"routes":[]}"#.to_owned(),
            path if path.starts_with("/api/traces?") => {
                let mut state = state.lock().expect("lock trace server state");
                state.trace_requests += 1;
                state.trace_paths.push(path.to_owned());
                state
                    .trace_responses
                    .pop_front()
                    .unwrap_or_else(trace_empty_response)
            }
            _ => "null".to_owned(),
        }
    }

    fn trace_response(trace_id: &str, timestamp_ns: u64) -> String {
        let trace_number = trace_id.bytes().fold(0u64, |value, byte| {
            value.wrapping_mul(31).wrapping_add(u64::from(byte))
        });
        serde_json::to_string(&serde_json::json!({
            "producer_instance_id": "00000000000000000000000000000001",
            "stream_id": "00000000000000000000000000000002",
            "oldest_sequence": "1",
            "next_sequence": (timestamp_ns + 1).to_string(),
            "next_cursor": timestamp_ns.to_string(),
            "has_more": false,
            "overrun": null,
            "tracing_enabled": true,
            "sampling_mode": "all",
            "events_recorded_total": timestamp_ns.to_string(),
            "events_overwritten_total": "0",
            "events_sampled_out_total": "0",
            "batch_source_monotonic_ns": timestamp_ns.to_string(),
            "clock_anchor": {
                "monotonic_ns": "0",
                "unix_epoch_ns": "0",
                "uncertainty_ns": "1"
            },
            "events": [{
            "sequence": timestamp_ns.to_string(),
            "trace_id": format!("{trace_number:032x}"),
            "span_id": "0",
            "parent_span_id": "0",
            "subject": null,
            "source_attribution": "local_actor",
            "source_actor": {"actor_id":"42","spawn_serial":"42","actor_type":null},
            "destination_attribution": "remote_unknown",
            "destination_actor": null,
            "event_type": "send",
            "msg_type": 7,
            "timestamp_ns": timestamp_ns.to_string(),
            "handler_name": null,
        }]
        }))
        .expect("serialize trace response")
    }

    fn trace_response_with_more(trace_id: &str, timestamp_ns: u64, has_more: bool) -> String {
        let mut value: serde_json::Value =
            serde_json::from_str(&trace_response(trace_id, timestamp_ns))
                .expect("trace response fixture must parse");
        value["has_more"] = serde_json::Value::Bool(has_more);
        if has_more {
            value["next_sequence"] = serde_json::json!((timestamp_ns + 2).to_string());
            value["events_recorded_total"] = serde_json::json!((timestamp_ns + 1).to_string());
        }
        serde_json::to_string(&value).expect("serialize paged trace response")
    }

    fn trace_empty_response() -> String {
        serde_json::to_string(&serde_json::json!({
            "producer_instance_id": "00000000000000000000000000000001",
            "stream_id": "00000000000000000000000000000002",
            "oldest_sequence": "1",
            "next_sequence": "1",
            "next_cursor": "0",
            "has_more": false,
            "overrun": null,
            "tracing_enabled": true,
            "sampling_mode": "all",
            "events_recorded_total": "0",
            "events_overwritten_total": "0",
            "events_sampled_out_total": "0",
            "batch_source_monotonic_ns": "0",
            "clock_anchor": {"monotonic_ns":"0","unix_epoch_ns":"0","uncertainty_ns":"1"},
            "events": []
        }))
        .expect("serialize empty trace response")
    }

    fn trace_session(server: &TestTraceServer) -> Session {
        Session::tcp(&[server.addr()]).expect("trace server session should build")
    }

    fn trace_timestamps(session: &Session) -> Vec<u64> {
        session
            .now
            .trace
            .events
            .iter()
            .map(|event| event.timestamp_ns)
            .collect()
    }

    #[cfg(unix)]
    fn expire_scan(session: &mut Session) {
        session.last_discovery_scan = Instant::now()
            .checked_sub(DISCOVERY_SCAN_INTERVAL + Duration::from_millis(1))
            .unwrap_or_else(Instant::now);
    }

    /// Return a guaranteed-dead TCP address by binding an ephemeral port and
    /// *holding* the listener as a guard.  The caller must keep the returned
    /// `TcpListener` alive for the duration of the test; dropping it releases
    /// the port and ends the exclusion.
    ///
    /// Unlike bind-then-drop, holding the listener stops a sibling test from
    /// taking the port and making the "dead" address appear live.
    fn dead_addr_guard() -> (String, TcpListener) {
        let listener = TcpListener::bind("127.0.0.1:0").expect("bind dead-addr guard");
        let addr = listener
            .local_addr()
            .expect("read dead-addr guard local addr")
            .to_string();
        (addr, listener)
    }

    #[cfg(unix)]
    #[test]
    fn a_started_program_leaves_its_output_end_and_recording() {
        use crate::engine::program::{End, Stream};
        use std::process::{Command, Stdio};

        let dir = tempfile::tempdir().unwrap();
        let recording = dir.path().join("recording.json");
        let body = serde_json::to_string(&Recording {
            uptime_ns: 12_000_000,
            actors: vec![crate::engine::client::ActorInfo {
                id: 1,
                actor_type: "Cart".to_owned(),
                ..Default::default()
            }],
            ..Recording::default()
        })
        .unwrap();
        let body = hew_observe_protocol::envelope_json_raw(&body);
        std::fs::write(&recording, body).unwrap();
        let mut child = Command::new("sh")
            .args(["-c", "echo one; echo two >&2; exit 3"])
            .stdout(Stdio::piped())
            .stderr(Stdio::piped())
            .spawn()
            .unwrap();
        let mut session = Session::launched(Launch {
            name: "cart.hew".to_owned(),
            pid: child.id(),
            endpoint: Endpoint::Discovered,
            recording,
            stdout: Box::new(child.stdout.take().unwrap()),
            stderr: Box::new(child.stderr.take().unwrap()),
            poll: Box::new(move || child.try_wait()),
            stop: Box::new(|| false),
        });
        while session.program().unwrap().end.is_none()
            || session.program().unwrap().output().len() < 2
        {
            session.poll_program();
            std::thread::yield_now();
        }
        let program = session.program().unwrap();
        assert_eq!(program.end, Some(End::Exit(3)));
        let mut output: Vec<_> = program
            .output()
            .into_iter()
            .map(|line| (line.stream == Stream::Err, line.text))
            .collect();
        output.sort();
        assert_eq!(
            output,
            [(false, "one".to_owned()), (true, "two".to_owned())]
        );
        assert_eq!(session.now.system.actors[0].name, "Cart#1");
        assert_eq!(session.now.uptime_ns, 12_000_000);
        assert_eq!(session.status, ConnectionStatus::Disconnected);
        assert!(session.has_state());
    }

    #[test]
    fn refresh_keeps_fetching_traces() {
        let server = TestTraceServer::new(vec![
            trace_response("first", 1),
            trace_response("second", 2),
            trace_response_with_more("first", 1, true),
            trace_response("second", 2),
        ]);
        let mut session = trace_session(&server);

        session.refresh();
        session.refresh();

        assert_eq!(
            server.trace_requests(),
            2,
            "refreshes must continue fetching traces"
        );
        assert_eq!(trace_timestamps(&session), vec![1, 2]);

        session.cluster = Some(ClusterClient::new(&[server.addr()]).expect("replacement client"));
        session.refresh();

        assert_eq!(server.trace_requests(), 4);
        assert_eq!(trace_timestamps(&session), vec![1, 2]);
        assert_eq!(session.now.trace.discarded, 0);
        assert_eq!(server.trace_paths()[2], "/api/traces?limit=256");
    }

    #[test]
    fn trace_refresh_follows_cursor_while_batch_has_more() {
        let server = TestTraceServer::new(vec![
            trace_response_with_more("first", 1, true),
            trace_response_with_more("second", 2, false),
        ]);
        let mut session = trace_session(&server);

        session.refresh();

        assert_eq!(server.trace_requests(), 2);
        assert_eq!(trace_timestamps(&session), vec![1, 2]);
        assert!(
            !session.now.trace.has_more,
            "final page caught the cursor up"
        );
        assert_eq!(
            server.trace_paths(),
            vec![
                "/api/traces?limit=256".to_owned(),
                "/api/traces?stream_id=00000000000000000000000000000002&after=1&limit=256"
                    .to_owned(),
            ]
        );
    }

    #[test]
    fn trace_refresh_exposes_backlog_when_page_budget_is_exhausted() {
        let responses = (1..=MAX_TRACE_PAGES_PER_REFRESH)
            .map(|sequence| trace_response_with_more("busy", sequence as u64, true))
            .collect();
        let server = TestTraceServer::new(responses);
        let mut session = trace_session(&server);

        session.refresh();

        assert_eq!(server.trace_requests(), MAX_TRACE_PAGES_PER_REFRESH);
        assert_eq!(session.now.trace.events.len(), MAX_TRACE_PAGES_PER_REFRESH);
        assert!(
            session.now.trace.has_more,
            "exhausted budget must expose backlog"
        );
    }

    #[test]
    fn refresh_uses_first_connected_node_when_primary_is_down() {
        let live = TestTraceServer::new(Vec::new());
        let (dead_addr, _dead_guard) = dead_addr_guard();
        let live_addr = live.addr();
        let mut session =
            Session::tcp(&[dead_addr.clone(), live_addr.clone()]).expect("session should build");

        session.refresh();

        assert_eq!(session.status, ConnectionStatus::Connected);
        assert_eq!(session.connected_nodes(), 1);
        assert_eq!(session.active_node(), live_addr);
        assert_eq!(session.now.metrics.timestamp_secs, 1);
    }

    #[test]
    fn cycle_active_node_uses_configured_order_before_first_refresh() {
        let mut session = Session::tcp(&[
            "alpha:6060".to_owned(),
            "beta:6061".to_owned(),
            "gamma:6062".to_owned(),
        ])
        .expect("session should build");

        assert!(session.switch_node(true));
        assert_eq!(session.active_node(), "beta:6061");

        assert!(session.switch_node(false));
        assert_eq!(session.active_node(), "alpha:6060");
    }

    #[test]
    fn switch_active_node_skips_disconnected_nodes_and_refreshes() {
        let alpha = TestTraceServer::with_metrics(Vec::new(), 1);
        let beta = TestTraceServer::with_metrics(Vec::new(), 2);
        let (dead_addr, _dead_guard) = dead_addr_guard();
        let alpha_addr = alpha.addr();
        let beta_addr = beta.addr();
        let mut session = Session::tcp(&[alpha_addr.clone(), dead_addr, beta_addr.clone()])
            .expect("session should build");

        session.refresh();
        assert_eq!(session.active_node(), alpha_addr);
        assert_eq!(session.now.metrics.timestamp_secs, 1);

        assert!(session.switch_node(true));
        assert_eq!(session.active_node(), beta_addr);
        assert_eq!(session.now.metrics.timestamp_secs, 2);

        assert!(session.switch_node(true));
        assert_eq!(session.active_node(), alpha_addr);
        assert_eq!(session.now.metrics.timestamp_secs, 1);
    }

    #[test]
    fn refresh_does_not_snap_back_to_recovered_first_node() {
        let fallback = TestTraceServer::with_metrics(Vec::new(), 2);
        let (recovering_addr, recovering_guard) = dead_addr_guard();
        let fallback_addr = fallback.addr();
        let mut session = Session::tcp(&[recovering_addr.clone(), fallback_addr.clone()])
            .expect("session should build");

        session.refresh();
        assert_eq!(session.active_node(), fallback_addr);
        assert_eq!(session.now.metrics.timestamp_secs, 2);

        // Promote the guard listener directly into a live server — no
        // release-and-rebind gap, so no sibling test can steal the port.
        let _recovered = TestTraceServer::from_dead_guard(recovering_guard, Vec::new(), 1);
        session.refresh();

        assert_eq!(
            session.active_node(),
            fallback_addr,
            "recovering earlier node must not steal the active pane source"
        );
        assert_eq!(
            session.now.metrics.timestamp_secs, 2,
            "core panes must stay pinned to the current healthy node"
        );
    }

    // ── Rediscovery lifecycle tests (unix only) ──

    #[cfg(unix)]
    fn stub_profiler(pid: u32, program: &str) -> crate::engine::discovery::DiscoveredProfiler {
        crate::engine::discovery::DiscoveredProfiler {
            pid,
            socket_path: std::path::PathBuf::from(format!("/tmp/hew-test-{pid}.sock")),
            started: 0,
            program: program.to_owned(),
        }
    }

    /// A waiting app with an expired scan timer picks up a newly appeared
    /// profiler and transitions out of waiting mode.
    #[cfg(unix)]
    #[test]
    fn waiting_session_picks_up_appearing_profiler() {
        let mut session = Session::waiting();
        assert!(
            session.is_waiting(),
            "precondition: must start in waiting mode"
        );

        expire_scan(&mut session);
        session.rediscover_with(|| vec![stub_profiler(55, "myprog")]);

        assert!(
            !session.is_waiting(),
            "should leave waiting mode after profiler appears"
        );
        assert_eq!(
            session.status,
            ConnectionStatus::Connecting,
            "should transition to Connecting after discovering profiler"
        );
        assert!(
            session.base_url.contains("myprog"),
            "target label should reflect the discovered program name"
        );
    }

    /// The scan is gated by [`DISCOVERY_SCAN_INTERVAL`]; calling
    /// `rediscover_with` before the interval elapses must not invoke the
    /// scan callback.
    #[cfg(unix)]
    #[test]
    fn scan_interval_gate_prevents_premature_rediscovery() {
        let mut session = Session::waiting();
        // last_discovery_scan was just set to Instant::now() in new_waiting(),
        // so the interval has NOT elapsed yet.
        session.rediscover_with(|| panic!("scan must not be called within the interval"));
        // reaching here without a panic proves the gate works.
        assert!(session.is_waiting(), "should remain in waiting mode");
    }

    /// When no profilers are visible at scan time the session remains in waiting
    /// mode and is ready to try again on the next tick.
    #[cfg(unix)]
    #[test]
    fn waiting_session_stays_waiting_when_no_profilers_found() {
        let mut session = Session::waiting();
        expire_scan(&mut session);
        session.rediscover_with(Vec::new);

        assert!(
            session.is_waiting(),
            "should remain in waiting mode when scan returns empty"
        );
    }

    /// After a profiler appears and auto-connect fires, a second scan while
    /// already connecting must not disturb the in-progress connection.
    #[cfg(unix)]
    #[test]
    fn connecting_session_skips_rediscovery_scan() {
        let mut session = Session::waiting();
        // First scan: profiler appears → move to Connecting.
        expire_scan(&mut session);
        session.rediscover_with(|| vec![stub_profiler(55, "myprog")]);
        assert_eq!(session.status, ConnectionStatus::Connecting);

        // Second attempt while Connecting — scan callback must not be called
        // because needs_connect is false (cluster is Some and status is not
        // Disconnected).
        expire_scan(&mut session);
        session.rediscover_with(|| panic!("must not re-scan while connecting"));
        // Passing here proves the guard held.
    }
}
