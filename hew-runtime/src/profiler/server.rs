//! Profiling HTTP server.
//!
//! Runs on a dedicated OS thread (not a Hew actor) so it remains
//! responsive even when the scheduler is overloaded.

use crate::util::MutexExt;
use std::convert::Infallible;
use std::fmt::Write as _;
use std::sync::mpsc::SyncSender;
use std::sync::{Arc, Mutex};

pub use hew_observe_protocol::OBSERVE_SCHEMA_VERSION;
use hew_observe_protocol::{
    envelope_json_raw, ActorIdentity, DurationBucket, Durations, MessageEdge, TraceBatch,
    TraceClockAnchor, TraceEvent, TraceOverrun, TraceRequestError, TraceStreamMismatch,
    TraceSubject,
};
use http_body_util::Full;
use hyper::body::Bytes;
use hyper::header;
use hyper::server::conn::http1;
use hyper::service::service_fn;
use hyper::{Request, Response, StatusCode};
use hyper_util::rt::{TokioIo, TokioTimer};
use std::net::{IpAddr, Ipv6Addr, SocketAddr};
#[cfg(unix)]
use std::os::unix::net::UnixListener as StdUnixListener;
use std::time::Duration;
use tokio::net::TcpListener;
#[cfg(unix)]
use tokio::net::UnixListener;
use tokio::sync::{oneshot, OwnedSemaphorePermit, Semaphore};

use crate::profiler::allocator;
use crate::profiler::metrics::MetricsRing;
use crate::profiler::pprof;

// ── Dashboard assets (embedded at compile time) ───────────────��─────────

const DASHBOARD_HTML: &str = include_str!("dashboard/index.html");
const DASHBOARD_JS: &str = include_str!("dashboard/dashboard.js");

// ── Profiler context ────────────���───────────────────────────────────────

/// Shared context passed to the profiler HTTP server thread.
///
/// Owns the metrics ring. Distributed state is borrowed only under the node guard.
#[derive(Debug)]
pub struct ProfilerContext {
    pub ring: Arc<Mutex<MetricsRing>>,
}

// ── Server ───────────────────────────────────────────────���──────────────

/// Start the profiling HTTP server on a pre-bound `std::net::TcpListener`,
/// blocking the current thread.
///
/// The caller owns the bind step so startup can fail before tracing is enabled,
/// and tests can discover an ephemeral port (`bind("127.0.0.1:0")`) before any
/// client connects. The listener is set to non-blocking and converted to a
/// tokio listener inside the runtime. Sending or dropping the caller-owned
/// shutdown signal stops the server and releases its listener.
pub fn run_tcp_with_listener(
    listener: std::net::TcpListener,
    ctx: Arc<ProfilerContext>,
    shutdown: oneshot::Receiver<()>,
) {
    run_tcp_with_listener_inner(listener, ctx, None, shutdown);
}

/// Start the TCP server and report when all fallible listener/runtime setup is
/// complete. The profiler startup path waits for this signal before enabling
/// tracing, so a server that cannot actually accept connections cannot create
/// a phantom trace epoch.
pub(super) fn run_tcp_with_listener_ready(
    listener: std::net::TcpListener,
    ctx: Arc<ProfilerContext>,
    ready: SyncSender<Result<(), String>>,
    shutdown: oneshot::Receiver<()>,
) {
    run_tcp_with_listener_inner(listener, ctx, Some(ready), shutdown);
}

fn run_tcp_with_listener_inner(
    listener: std::net::TcpListener,
    ctx: Arc<ProfilerContext>,
    mut ready: Option<SyncSender<Result<(), String>>>,
    shutdown: oneshot::Receiver<()>,
) {
    let Some(rt) = build_runtime() else {
        report_startup(&mut ready, Err("failed to create tokio runtime".to_owned()));
        return;
    };
    if let Err(e) = listener.set_nonblocking(true) {
        eprintln!("[hew-pprof] failed to set listener nonblocking: {e}");
        report_startup(
            &mut ready,
            Err(format!("failed to set listener nonblocking: {e}")),
        );
        return;
    }

    rt.block_on(async move {
        let tokio_listener = match TcpListener::from_std(listener) {
            Ok(l) => l,
            Err(e) => {
                eprintln!("[hew-pprof] failed to wrap std listener: {e}");
                report_startup(&mut ready, Err(format!("failed to wrap TCP listener: {e}")));
                return;
            }
        };
        report_startup(&mut ready, Ok(()));
        serve_loop(Listener::Tcp(tokio_listener), ctx, shutdown).await;
    });
}

#[cfg(unix)]
/// Start the profiling HTTP server on an already bound Unix listener and
/// report when all fallible runtime/listener setup is complete.
pub(super) fn run_unix_with_listener_ready(
    listener: StdUnixListener,
    ctx: Arc<ProfilerContext>,
    ready: SyncSender<Result<(), String>>,
    shutdown: oneshot::Receiver<()>,
) {
    let mut ready = Some(ready);
    let Some(rt) = build_runtime() else {
        report_startup(&mut ready, Err("failed to create tokio runtime".to_owned()));
        return;
    };
    if let Err(e) = listener.set_nonblocking(true) {
        eprintln!("[hew-pprof] failed to set unix listener nonblocking: {e}");
        report_startup(
            &mut ready,
            Err(format!("failed to set unix listener nonblocking: {e}")),
        );
        return;
    }

    rt.block_on(async move {
        let listener = match UnixListener::from_std(listener) {
            Ok(l) => l,
            Err(e) => {
                eprintln!("[hew-pprof] failed to wrap unix listener: {e}");
                report_startup(
                    &mut ready,
                    Err(format!("failed to wrap unix listener: {e}")),
                );
                return;
            }
        };
        report_startup(&mut ready, Ok(()));
        serve_loop(Listener::Unix(listener), ctx, shutdown).await;
    });
}

fn report_startup(ready: &mut Option<SyncSender<Result<(), String>>>, result: Result<(), String>) {
    if let Some(ready) = ready.take() {
        let _ = ready.send(result);
    }
}

fn build_runtime() -> Option<tokio::runtime::Runtime> {
    match tokio::runtime::Builder::new_current_thread()
        .enable_all()
        .build()
    {
        Ok(rt) => Some(rt),
        Err(e) => {
            eprintln!("[hew-pprof] failed to create tokio runtime: {e}");
            None
        }
    }
}

const MAX_CONCURRENT_CONNECTIONS: usize = 64;
const HEADER_READ_TIMEOUT: Duration = Duration::from_secs(5);

#[derive(Debug, Clone, Copy)]
struct ServerLimits {
    max_connections: usize,
    header_read_timeout: Duration,
}

impl Default for ServerLimits {
    fn default() -> Self {
        Self {
            max_connections: MAX_CONCURRENT_CONNECTIONS,
            header_read_timeout: HEADER_READ_TIMEOUT,
        }
    }
}

/// Listener abstraction over TCP and Unix sockets.
enum Listener {
    Tcp(TcpListener),
    #[cfg(unix)]
    Unix(UnixListener),
}

/// Accept loop that works with both TCP and Unix socket listeners.
async fn serve_loop(
    listener: Listener,
    ctx: Arc<ProfilerContext>,
    shutdown: oneshot::Receiver<()>,
) {
    serve_loop_with_limits(listener, ctx, shutdown, ServerLimits::default()).await;
}

async fn serve_loop_with_limits(
    listener: Listener,
    ctx: Arc<ProfilerContext>,
    mut shutdown: oneshot::Receiver<()>,
    limits: ServerLimits,
) {
    let loopback_only = match &listener {
        Listener::Tcp(tcp) => tcp.local_addr().is_ok_and(|addr| addr.ip().is_loopback()),
        #[cfg(unix)]
        Listener::Unix(_) => false,
    };
    let connections = Arc::new(Semaphore::new(limits.max_connections));

    loop {
        match &listener {
            Listener::Tcp(l) => {
                let result = tokio::select! {
                    biased;
                    _ = &mut shutdown => break,
                    r = l.accept() => r,
                };
                if let Ok((stream, _)) = result {
                    let Ok(permit) = Arc::clone(&connections).try_acquire_owned() else {
                        drop(stream);
                        continue;
                    };
                    let io = TokioIo::new(stream);
                    spawn_connection(io, ctx.clone(), permit, loopback_only, limits);
                }
            }
            #[cfg(unix)]
            Listener::Unix(l) => {
                let result = tokio::select! {
                    biased;
                    _ = &mut shutdown => break,
                    r = l.accept() => r,
                };
                if let Ok((stream, _)) = result {
                    let Ok(permit) = Arc::clone(&connections).try_acquire_owned() else {
                        drop(stream);
                        continue;
                    };
                    let io = TokioIo::new(stream);
                    spawn_connection(io, ctx.clone(), permit, loopback_only, limits);
                }
            }
        }
    }
}

/// Spawn a hyper HTTP/1.1 connection handler for an accepted stream.
fn spawn_connection<I>(
    io: TokioIo<I>,
    ctx: Arc<ProfilerContext>,
    permit: OwnedSemaphorePermit,
    loopback_only: bool,
    limits: ServerLimits,
) where
    I: tokio::io::AsyncRead + tokio::io::AsyncWrite + Unpin + Send + 'static,
{
    tokio::spawn(async move {
        let _permit = permit;
        let service = service_fn(move |req| {
            let ctx = ctx.clone();
            async move { Ok::<_, Infallible>(handle_request(&req, &ctx, loopback_only)) }
        });
        let _ = http1::Builder::new()
            .timer(TokioTimer::new())
            .header_read_timeout(limits.header_read_timeout)
            .serve_connection(io, service)
            .await;
    });
}

// ── Request routing ────────────────────────────────────���────────────────

fn is_valid_port(port: &str) -> bool {
    !port.is_empty() && port.bytes().all(|b| b.is_ascii_digit()) && port.parse::<u16>().is_ok()
}

fn is_loopback_host(host: &str) -> bool {
    if host.is_empty()
        || host
            .bytes()
            .any(|b| b.is_ascii_whitespace() || b.is_ascii_control())
        || host.contains(['@', '/', '\\', '?', '#'])
    {
        return false;
    }
    if let Ok(sock) = host.parse::<SocketAddr>() {
        return sock.ip().is_loopback();
    }
    if let Ok(ip) = host.parse::<IpAddr>() {
        return ip.is_loopback();
    }
    if let Some(inner) = host.strip_prefix('[').and_then(|s| s.strip_suffix(']')) {
        return inner.parse::<Ipv6Addr>().is_ok_and(|ip| ip.is_loopback());
    }
    let name = match host.rsplit_once(':') {
        Some((name, port)) if !name.contains(':') => {
            if !is_valid_port(port) {
                return false;
            }
            name
        }
        Some(_) => return false,
        None => host,
    };
    name.eq_ignore_ascii_case("localhost")
        || name
            .parse::<std::net::Ipv4Addr>()
            .is_ok_and(|ip| ip.is_loopback())
}

fn extract_origin_host(origin: &str) -> Option<&str> {
    let rest = if origin
        .get(.."http://".len())
        .is_some_and(|prefix| prefix.eq_ignore_ascii_case("http://"))
    {
        &origin["http://".len()..]
    } else if origin
        .get(.."https://".len())
        .is_some_and(|prefix| prefix.eq_ignore_ascii_case("https://"))
    {
        &origin["https://".len()..]
    } else {
        return None;
    };
    if rest.is_empty()
        || rest.contains(['/', '?', '#', '@', '\\'])
        || rest
            .bytes()
            .any(|b| b.is_ascii_whitespace() || b.is_ascii_control())
    {
        return None;
    }
    Some(rest)
}

fn single_header_str<'a>(
    headers: &'a hyper::HeaderMap,
    name: &header::HeaderName,
) -> Result<Option<&'a str>, ()> {
    let mut values = headers.get_all(name).iter();
    let Some(first) = values.next() else {
        return Ok(None);
    };
    if values.next().is_some() {
        return Err(());
    }
    first.to_str().map(Some).map_err(|_| ())
}

fn validate_request_headers<B>(req: &Request<B>, loopback_only: bool) -> Result<(), &'static str> {
    let Ok(host) = single_header_str(req.headers(), &header::HOST) else {
        return Err("invalid Host header");
    };

    if loopback_only {
        let Some(host_value) = host else {
            return Err("missing Host header");
        };
        if !is_loopback_host(host_value) {
            return Err("non-loopback Host header rejected");
        }
    }

    let Ok(origin) = single_header_str(req.headers(), &header::ORIGIN) else {
        return Err("invalid Origin header");
    };
    if let Some(origin_value) = origin {
        let Some(origin_host) = extract_origin_host(origin_value) else {
            return Err("cross-origin request rejected");
        };
        let Some(host_value) = host else {
            return Err("cross-origin request rejected");
        };
        if !origin_host.eq_ignore_ascii_case(host_value) {
            return Err("cross-origin request rejected");
        }
        if loopback_only && !is_loopback_host(origin_host) {
            return Err("cross-origin request rejected");
        }
    }

    Ok(())
}

fn handle_request(
    req: &Request<hyper::body::Incoming>,
    ctx: &ProfilerContext,
    loopback_only: bool,
) -> Response<Full<Bytes>> {
    if let Err(reason) = validate_request_headers(req, loopback_only) {
        return forbidden_response(reason);
    }
    route_request(req.uri().path(), req.uri().query(), ctx)
}

fn route_request(path: &str, query: Option<&str>, ctx: &ProfilerContext) -> Response<Full<Bytes>> {
    match path {
        "/" => static_text_response(DASHBOARD_HTML, "text/html; charset=utf-8"),
        "/dashboard.js" => {
            static_text_response(DASHBOARD_JS, "application/javascript; charset=utf-8")
        }
        "/api/metrics" => serve_current_metrics(&ctx.ring),
        "/api/observe/scrape" => serve_observe_scrape(),
        "/api/memory" => serve_memory(),
        "/api/actors" => serve_actors(),
        "/api/metrics/history" => serve_history(&ctx.ring),
        "/api/cluster/members" => serve_cluster_members(),
        "/api/connections" => serve_connections(),
        "/api/routing/table" => serve_routing_table(),
        "/api/traces" => serve_traces(query),
        "/api/supervisors" => serve_supervisors(),
        "/api/crashes" => serve_crashes(),
        "/api/edges" => json_response(&edges_json()),
        "/debug/pprof/heap" => serve_pprof_heap(),
        "/debug/pprof/profile" => serve_flat_profile(),
        _ => not_found_response(),
    }
}

// ── Response helpers ────────────────��───────────────────────────────────

/// Serve a `&'static str` without copying.
fn static_text_response(body: &'static str, content_type: &str) -> Response<Full<Bytes>> {
    Response::builder()
        .status(StatusCode::OK)
        .header("Content-Type", content_type)
        .body(Full::new(Bytes::from_static(body.as_bytes())))
        .expect("valid response")
}

/// Serve an owned string as text.
fn text_response(body: String, content_type: &str) -> Response<Full<Bytes>> {
    Response::builder()
        .status(StatusCode::OK)
        .header("Content-Type", content_type)
        .body(Full::new(Bytes::from(body)))
        .expect("valid response")
}

fn json_response(body: &str) -> Response<Full<Bytes>> {
    json_response_with_status(StatusCode::OK, body)
}

fn json_response_with_status(status: StatusCode, body: &str) -> Response<Full<Bytes>> {
    Response::builder()
        .status(status)
        .header("Content-Type", "application/json; charset=utf-8")
        .header("X-Hew-Schema-Version", OBSERVE_SCHEMA_VERSION)
        .body(Full::new(Bytes::from(envelope_json_raw(body))))
        .expect("valid response")
}

fn not_found_response() -> Response<Full<Bytes>> {
    Response::builder()
        .status(StatusCode::NOT_FOUND)
        .body(Full::new(Bytes::from_static(b"404 Not Found")))
        .expect("valid response")
}

fn forbidden_response(reason: &'static str) -> Response<Full<Bytes>> {
    Response::builder()
        .status(StatusCode::FORBIDDEN)
        .body(Full::new(Bytes::from_static(reason.as_bytes())))
        .expect("valid response")
}

// ── API endpoints ───────────────────────────────────────────────────────

/// `GET /api/metrics` — current scheduler counters.
fn serve_current_metrics(ring: &Arc<Mutex<MetricsRing>>) -> Response<Full<Bytes>> {
    let ring_guard = ring.lock_or_recover();

    let snap = crate::profiler::metrics::MetricsSnapshot::capture(ring_guard.epoch());
    drop(ring_guard);

    json_response(&current_metrics_json(&snap))
}

/// `GET /api/observe/scrape` — current observe registry in scrape text format.
fn serve_observe_scrape() -> Response<Full<Bytes>> {
    text_response(crate::observe::scrape_text(), "text/plain; charset=utf-8")
}

pub(super) fn current_metrics_json(snap: &crate::profiler::metrics::MetricsSnapshot) -> String {
    let metrics = hew_observe_protocol::Metrics {
        timestamp_secs: snap.timestamp_secs,
        tasks_spawned: snap.tasks_spawned,
        tasks_completed: snap.tasks_completed,
        steals: snap.steals,
        messages_sent: snap.messages_sent,
        messages_received: snap.messages_received,
        active_workers: snap.active_workers,
        alloc_count: snap.alloc_count,
        dealloc_count: snap.dealloc_count,
        bytes_allocated: snap.bytes_allocated,
        bytes_freed: snap.bytes_freed,
        bytes_live: snap.bytes_live,
        peak_bytes_live: snap.peak_bytes_live,
        tcp_bytes_read: snap.tcp_bytes_read,
        tcp_bytes_written: snap.tcp_bytes_written,
        tcp_accept_count: snap.tcp_accept_count,
        tcp_connect_count: snap.tcp_connect_count,
        tcp_error_count: snap.tcp_error_count,
        runtime_series: Some(crate::observe::runtime_series_snapshot()),
    };
    serde_json::to_string(&metrics).expect("metrics snapshot is JSON serializable")
}

/// `GET /api/memory` — current allocator stats.
fn serve_memory() -> Response<Full<Bytes>> {
    let stats = allocator::snapshot();
    let memory = hew_observe_protocol::Memory {
        alloc_count: stats.alloc_count,
        dealloc_count: stats.dealloc_count,
        bytes_allocated: stats.bytes_allocated,
        bytes_freed: stats.bytes_freed,
        bytes_live: stats.bytes_live,
        peak_bytes_live: stats.peak_bytes_live,
        rc_live_by_type: Some(crate::observe::rc_live_by_type()),
    };
    json_response(&serde_json::to_string(&memory).expect("memory model serializes"))
}

/// `GET /api/metrics/history` — time-series from ring buffer.
fn serve_history(ring: &Arc<Mutex<MetricsRing>>) -> Response<Full<Bytes>> {
    let ring_guard = ring.lock_or_recover();
    let entries = ring_guard.read_all();
    drop(ring_guard);

    json_response(&history_json(&entries))
}

fn history_json(entries: &[crate::profiler::metrics::MetricsSnapshot]) -> String {
    // Build JSON array manually to avoid serde dependency for this path.
    let mut json = String::from("[");
    for (i, s) in entries.iter().enumerate() {
        if i > 0 {
            json.push(',');
        }
        let _ = write!(
            json,
            r#"{{"t":"{}","ts":"{}","tc":"{}","st":"{}","ms":"{}","mr":"{}","aw":"{}","ac":"{}","dc":"{}","ba":"{}","bf":"{}","bl":"{}","pb":"{}","tbr":"{}","tbw":"{}","tac":"{}","tcc":"{}","tec":"{}"}}"#,
            s.timestamp_secs,
            s.tasks_spawned,
            s.tasks_completed,
            s.steals,
            s.messages_sent,
            s.messages_received,
            s.active_workers,
            s.alloc_count,
            s.dealloc_count,
            s.bytes_allocated,
            s.bytes_freed,
            s.bytes_live,
            s.peak_bytes_live,
            s.tcp_bytes_read,
            s.tcp_bytes_written,
            s.tcp_accept_count,
            s.tcp_connect_count,
            s.tcp_error_count,
        );
    }
    json.push(']');

    json
}

/// `GET /debug/pprof/heap` — pprof-compatible heap profile (.pb.gz).
fn serve_pprof_heap() -> Response<Full<Bytes>> {
    let data = pprof::generate_heap_profile();
    Response::builder()
        .status(StatusCode::OK)
        .header("Content-Type", "application/octet-stream")
        .header("Content-Disposition", "attachment; filename=\"heap.pb.gz\"")
        .body(Full::new(Bytes::from(data)))
        .expect("valid response")
}

/// `GET /debug/pprof/profile` — gprof-style flat profile (text).
fn serve_flat_profile() -> Response<Full<Bytes>> {
    let body = pprof::generate_flat_profile();
    text_response(body, "text/plain; charset=utf-8")
}

/// Build the JSON array body for `/api/actors` from a snapshot slice.
///
/// Extracted for testability — `serve_actors` delegates here.
/// Uses `util::json_array` + `util::push_json_string` for all user-sourced
/// string fields so that RFC 8259 escaping (including `\b`, `\f`, and other
/// U+0000–U+001F control characters) is handled by the canonical helper.
pub(crate) fn actors_json(actors: &[crate::profiler::actor_registry::ActorSnapshot]) -> String {
    let actors: Vec<_> = actors
        .iter()
        .map(|actor| hew_observe_protocol::ActorInfo {
            id: actor.id,
            pid: actor.id,
            actor_type: actor.actor_type.clone(),
            state: actor.state.to_owned(),
            msgs: actor.messages_processed,
            time_ns: actor.processing_time_ns,
            mbox_depth: actor.mailbox_depth,
            mbox_hwm: actor.mailbox_hwm,
            origin: actor
                .identity
                .clone()
                .map(|identity| hew_observe_protocol::ActorOrigin {
                    producer_instance_id: crate::tracing::producer_instance_id(),
                    identity,
                }),
            mailbox: actor.mailbox.clone(),
            activity: actor.activity.clone(),
        })
        .collect();
    serde_json::to_string(&actors).expect("actor snapshot is JSON serializable")
}

/// `GET /api/actors` — per-actor stats and mailbox depths.
fn serve_actors() -> Response<Full<Bytes>> {
    let actors = crate::profiler::actor_registry::snapshot_all();
    json_response(&actors_json(&actors))
}

// ── Distributed runtime endpoints ───────────────────────────────────────

/// `GET /api/cluster/members` — cluster membership snapshot.
fn serve_cluster_members() -> Response<Full<Bytes>> {
    json_response(&cluster_members_json())
}

pub(super) fn cluster_members_json() -> String {
    crate::hew_node::with_current_node_snapshot(|node| {
        // SAFETY: the current-node guard retains all node subsystems.
        node.and_then(|node| unsafe { node.cluster.as_ref() })
            .map_or_else(
                || "[]".to_owned(),
                |cluster| (crate::node_hooks::get().expect("live node").members)(cluster),
            )
    })
}

/// `GET /api/connections` — connection snapshot.
fn serve_connections() -> Response<Full<Bytes>> {
    json_response(&connections_json())
}

pub(super) fn connections_json() -> String {
    crate::hew_node::with_current_node_snapshot(|node| {
        // SAFETY: the current-node guard retains all node subsystems.
        node.and_then(|node| unsafe { node.conn_mgr.as_ref() })
            .map_or_else(
                || "[]".to_owned(),
                |connections| {
                    (crate::node_hooks::get().expect("live node").connections)(connections)
                },
            )
    })
}

/// `GET /api/routing/table` — routing table snapshot.
fn serve_routing_table() -> Response<Full<Bytes>> {
    json_response(&routing_table_json())
}

pub(super) fn routing_table_json() -> String {
    crate::hew_node::with_current_node_snapshot(|node| {
        // SAFETY: the current-node guard retains all node subsystems.
        node.and_then(|node| unsafe { node.routing_table.as_ref() }).map_or_else(
            || r#"{"local_node_id":"unconfigured","local_route_slot":0,"session_incarnation":0,"routes":[]}"#.to_owned(),
            |routes| (crate::node_hooks::get().expect("live node").routes)(routes))
    })
}

pub(super) const MAX_TRACE_BATCH_LIMIT: usize = 256;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
struct TraceQuery<'a> {
    stream_id: Option<&'a str>,
    after: Option<u64>,
    limit: usize,
}

fn is_canonical_u64(value: &str) -> bool {
    !value.is_empty()
        && value.bytes().all(|byte| byte.is_ascii_digit())
        && (value == "0" || !value.starts_with('0'))
}

fn is_canonical_stream_id(value: &str) -> bool {
    value.len() == 32
        && value
            .bytes()
            .all(|byte| byte.is_ascii_digit() || (b'a'..=b'f').contains(&byte))
}

fn parse_trace_query(query: Option<&str>) -> Result<TraceQuery<'_>, &'static str> {
    let mut parsed = TraceQuery {
        stream_id: None,
        after: None,
        limit: MAX_TRACE_BATCH_LIMIT,
    };

    let Some(query) = query.filter(|query| !query.is_empty()) else {
        return Ok(parsed);
    };

    let mut saw_after = false;
    let mut saw_limit = false;
    for field in query.split('&') {
        let Some((name, value)) = field.split_once('=') else {
            return Err("trace query parameters must use name=value");
        };
        match name {
            "stream_id" => {
                if parsed.stream_id.is_some() {
                    return Err("stream_id must not be repeated");
                }
                if !is_canonical_stream_id(value) {
                    return Err("stream_id must be 32 lowercase hexadecimal characters");
                }
                parsed.stream_id = Some(value);
            }
            "after" => {
                if saw_after {
                    return Err("after must not be repeated");
                }
                saw_after = true;
                if !is_canonical_u64(value) {
                    return Err("after must be a canonical unsigned decimal integer");
                }
                parsed.after = Some(
                    value
                        .parse()
                        .map_err(|_| "after is outside the unsigned 64-bit range")?,
                );
            }
            "limit" => {
                if saw_limit {
                    return Err("limit must not be repeated");
                }
                saw_limit = true;
                if !is_canonical_u64(value) {
                    return Err("limit must be a canonical unsigned decimal integer");
                }
                let limit: usize = value
                    .parse()
                    .map_err(|_| "limit is outside the platform integer range")?;
                if !(1..=MAX_TRACE_BATCH_LIMIT).contains(&limit) {
                    return Err("limit must be between 1 and 256");
                }
                parsed.limit = limit;
            }
            _ => return Err("unknown trace query parameter"),
        }
    }

    if parsed.stream_id.is_some() != parsed.after.is_some() {
        return Err("stream_id and after must be supplied together");
    }

    Ok(parsed)
}

fn trace_error_response(status: StatusCode, error: &str, message: &str) -> Response<Full<Bytes>> {
    let error = TraceRequestError {
        error: error.to_owned(),
        message: message.to_owned(),
    };
    let body = serde_json::to_string(&error).expect("TraceRequestError must serialize");
    json_response_with_status(status, &body)
}

fn actor_identity(
    actor_id: Option<u64>,
    spawn_serial: Option<u64>,
    dispatch_ptr: usize,
) -> Option<ActorIdentity> {
    let actor_id = actor_id.filter(|id| *id != 0)?;
    let actor_type = crate::actor_names::registered_type(dispatch_ptr);
    Some(ActorIdentity {
        actor_id,
        spawn_serial,
        actor_type,
    })
}

fn trace_subject(record: &crate::tracing::TraceEventRecord) -> Option<TraceSubject> {
    let kind = record.subject_kind?;
    let id = record.subject_id?;
    let actor = if kind == "actor" {
        actor_identity(
            record.subject_actor_id,
            record.subject_spawn_serial,
            record.subject_dispatch_ptr,
        )
        .map(|identity| ActorIdentity {
            actor_type: identity
                .actor_type
                .or_else(|| record.subject_supervisor.as_deref().map(str::to_owned)),
            ..identity
        })
    } else {
        None
    };
    Some(TraceSubject {
        kind: kind.to_owned(),
        id,
        actor,
    })
}

fn trace_event_model(record: &crate::tracing::TraceEventRecord) -> TraceEvent {
    let event = record.event;
    let is_send = event.event_type == crate::tracing::SPAN_SEND;
    let source_actor = if is_send {
        actor_identity(
            record.source_actor_id,
            record.source_spawn_serial,
            record.source_dispatch_ptr,
        )
    } else {
        None
    };
    let destination_actor = if is_send {
        actor_identity(
            record.destination_actor_id,
            record.destination_spawn_serial,
            record.destination_dispatch_ptr,
        )
    } else {
        None
    };
    let attribution_name = |attribution| match attribution {
        crate::tracing::TraceActorAttribution::LocalActor => "local_actor",
        crate::tracing::TraceActorAttribution::External => "external",
        crate::tracing::TraceActorAttribution::RemoteUnknown => "remote_unknown",
        crate::tracing::TraceActorAttribution::NotApplicable => "not_applicable",
    };
    let attribution_dispatch_ptr = if is_send {
        record.destination_dispatch_ptr
    } else {
        record.subject_dispatch_ptr
    };
    let handler_name = if crate::tracing::event_carries_handler(event.event_type) {
        crate::actor_names::handler_name(attribution_dispatch_ptr, event.msg_type)
    } else {
        None
    };
    let event_type = crate::tracing::event_type_name(event.event_type)
        .map_or_else(|| format!("invalid:{}", event.event_type), str::to_owned);

    TraceEvent {
        sequence: record.sequence,
        trace_id: format!("{:016x}{:016x}", event.trace_id_hi, event.trace_id_lo),
        span_id: event.span_id,
        parent_span_id: event.parent_span_id,
        subject: trace_subject(record),
        source_attribution: attribution_name(record.source_attribution).to_owned(),
        source_actor,
        destination_attribution: attribution_name(record.destination_attribution).to_owned(),
        destination_actor,
        event_type,
        msg_type: event.msg_type,
        timestamp_ns: event.timestamp_ns,
        handler_name,
        reason: record.reason.as_deref().map(str::to_owned),
        rc_sweep: record.rc_sweep.clone(),
        live_execution: record.live_execution.clone(),
    }
}

pub(super) fn trace_batch_model(snapshot: &crate::tracing::TraceSnapshot) -> TraceBatch {
    let mut events: Vec<_> = snapshot.events.iter().map(trace_event_model).collect();
    if !crate::tracing::trace_stream_is_current(snapshot.stream_id) {
        for event in &mut events {
            event.handler_name = None;
            for actor in [
                event
                    .subject
                    .as_mut()
                    .and_then(|subject| subject.actor.as_mut()),
                event.source_actor.as_mut(),
                event.destination_actor.as_mut(),
            ]
            .into_iter()
            .flatten()
            {
                actor.actor_type = None;
            }
        }
    }
    let overrun = (snapshot.overrun_count != 0).then(|| TraceOverrun {
        first_missing_sequence: snapshot.oldest_sequence - snapshot.overrun_count,
        last_missing_sequence: snapshot.oldest_sequence - 1,
        count: snapshot.overrun_count,
    });
    TraceBatch {
        producer_instance_id: snapshot.producer_instance_id.to_string(),
        stream_id: snapshot.stream_id.to_string(),
        oldest_sequence: snapshot.oldest_sequence,
        next_sequence: snapshot.next_sequence,
        next_cursor: snapshot.next_cursor,
        has_more: snapshot.has_more,
        overrun,
        tracing_enabled: snapshot.enabled,
        sampling_mode: snapshot.sampling_mode.to_owned(),
        events_recorded_total: snapshot.events_recorded_total,
        events_overwritten_total: snapshot.events_overwritten_total,
        events_sampled_out_total: snapshot.events_sampled_out_total,
        batch_source_monotonic_ns: snapshot.batch_source_monotonic_ns,
        clock_anchor: TraceClockAnchor {
            monotonic_ns: snapshot.clock_anchor.monotonic_ns,
            unix_epoch_ns: snapshot.clock_anchor.unix_epoch_ns,
            uncertainty_ns: snapshot.clock_anchor.uncertainty_ns,
        },
        events,
    }
}

/// `GET /api/traces` — read a non-destructive batch of retained trace events.
fn serve_traces(query: Option<&str>) -> Response<Full<Bytes>> {
    let query = match parse_trace_query(query) {
        Ok(query) => query,
        Err(message) => {
            return trace_error_response(StatusCode::BAD_REQUEST, "invalid_trace_cursor", message);
        }
    };

    let expected_stream_id = query
        .stream_id
        .and_then(crate::tracing::TraceStreamId::parse_hex);
    match crate::tracing::trace_snapshot(expected_stream_id, query.after, query.limit) {
        Ok(snapshot) => {
            let batch = trace_batch_model(&snapshot);
            let body = serde_json::to_string(&batch).expect("TraceBatch must serialize");
            json_response(&body)
        }
        Err(crate::tracing::TraceSnapshotError::FutureCursor {
            after,
            next_sequence,
        }) => trace_error_response(
            StatusCode::BAD_REQUEST,
            "future_trace_cursor",
            &format!("after cursor {after} is not below the next sequence {next_sequence}"),
        ),
        Err(crate::tracing::TraceSnapshotError::StreamMismatch {
            requested,
            current,
            producer_instance_id,
        }) => {
            let mismatch = TraceStreamMismatch {
                error: "trace_stream_mismatch".to_owned(),
                requested_stream_id: requested.to_string(),
                current_stream_id: current.to_string(),
                current_producer_instance_id: producer_instance_id.to_string(),
            };
            let body =
                serde_json::to_string(&mismatch).expect("TraceStreamMismatch must serialize");
            json_response_with_status(StatusCode::CONFLICT, &body)
        }
    }
}

/// `GET /api/supervisors` — supervision tree rows.
fn serve_supervisors() -> Response<Full<Bytes>> {
    let json = crate::supervisor::snapshot_tree_json();
    json_response(&json)
}

/// `GET /api/crashes` — recent crash log entries.
fn serve_crashes() -> Response<Full<Bytes>> {
    let json = crate::crash::snapshot_crashes_json();
    json_response(&json)
}

/// `GET /api/edges` — messages by sender type, receiver type and handler.
pub(super) fn edges_json() -> String {
    let edges: Vec<MessageEdge> = crate::edges::snapshot()
        .into_iter()
        .map(|(key, counts)| MessageEdge {
            from_kind: ["task", "actor", "timer", "peer"][usize::from(key.from_kind).min(3)]
                .to_owned(),
            from_type: crate::actor_names::registered_type(key.from),
            to_type: crate::actor_names::type_name(key.to),
            handler: crate::actor_names::handler_name(key.to, key.msg_type),
            msg_type: key.msg_type,
            started: counts.started,
            handled: counts.handled.count(),
            failed: counts.failed,
            queued: durations_model(&counts.queued),
            handling: durations_model(&counts.handled),
        })
        .collect();
    serde_json::to_string(&edges).expect("MessageEdge must serialize")
}

fn durations_model(durations: &crate::edges::Durations) -> Durations {
    Durations {
        total_ns: durations.total_ns,
        max_ns: durations.max_ns,
        buckets: durations
            .used()
            .map(|(up_to_ns, count)| DurationBucket { up_to_ns, count })
            .collect(),
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::profiler::actor_registry::ActorSnapshot;
    use serde_json::json;
    use std::io::{Read, Write};

    fn make_snapshot(actor_type: &str, state: &'static str) -> ActorSnapshot {
        ActorSnapshot {
            id: 1,
            actor_type: actor_type.to_owned(),
            state,
            messages_processed: 0,
            processing_time_ns: 0,
            mailbox_depth: 0,
            mailbox_hwm: 0,
            identity: None,
            mailbox: None,
            activity: None,
        }
    }

    fn parse_actor_type(output: &str) -> String {
        let parsed: serde_json::Value =
            serde_json::from_str(output).expect("actors_json must produce valid JSON");
        let arr = parsed.as_array().expect("top-level must be an array");
        arr[0]["actor_type"]
            .as_str()
            .expect("actor_type must be a string")
            .to_owned()
    }

    #[test]
    fn actors_json_metacharacters_in_type_name_round_trip() {
        // `"`, `\`, `\n`, `\r`, `\t` must be escaped so serde can parse and
        // the round-tripped value equals the original.
        let snapshots = vec![make_snapshot("quo\"te\\slash\nline\rreturn\t", "idle")];
        let output = actors_json(&snapshots);
        assert_eq!(parse_actor_type(&output), "quo\"te\\slash\nline\rreturn\t");
    }

    #[test]
    fn actors_json_clean_type_name_round_trips() {
        let snapshots = vec![make_snapshot("MyActorType", "idle")];
        let output = actors_json(&snapshots);
        assert_eq!(parse_actor_type(&output), "MyActorType");
    }

    #[test]
    fn actors_json_control_chars_in_type_name_produce_valid_json() {
        // U+0008 (\b), U+000C (\f), and U+0001 are all control characters
        // that the RFC 8259-incomplete `json_escape` helper (removed) missed.
        // `util::push_json_string` handles them via the `ch.is_control()` arm.
        let snapshots = vec![make_snapshot("a\x08b\x0Cc\x01d", "idle")];
        let output = actors_json(&snapshots);
        // Must parse as valid JSON and round-trip the original value.
        assert_eq!(parse_actor_type(&output), "a\x08b\x0Cc\x01d");
    }

    #[test]
    fn metrics_history_json_round_trips_tcp_fields() {
        let json = history_json(&[crate::profiler::metrics::MetricsSnapshot {
            timestamp_secs: 7,
            tasks_spawned: 1,
            tasks_completed: 2,
            steals: 3,
            messages_sent: 4,
            messages_received: 5,
            active_workers: 6,
            alloc_count: 8,
            dealloc_count: 9,
            bytes_allocated: 10,
            bytes_freed: 11,
            bytes_live: 12,
            peak_bytes_live: 13,
            tcp_bytes_read: 14,
            tcp_bytes_written: 15,
            tcp_accept_count: 16,
            tcp_connect_count: 17,
            tcp_error_count: 18,
            ..Default::default()
        }]);
        let parsed: serde_json::Value =
            serde_json::from_str(&json).expect("history must be valid json");
        assert_eq!(
            parsed,
            json!([{
                "t": "7",
                "ts": "1",
                "tc": "2",
                "st": "3",
                "ms": "4",
                "mr": "5",
                "aw": "6",
                "ac": "8",
                "dc": "9",
                "ba": "10",
                "bf": "11",
                "bl": "12",
                "pb": "13",
                "tbr": "14",
                "tbw": "15",
                "tac": "16",
                "tcc": "17",
                "tec": "18"
            }])
        );
    }

    #[test]
    fn envelope_json_wraps_array_body_with_schema_version() {
        let env = envelope_json_raw("[]");
        let parsed: serde_json::Value =
            serde_json::from_str(&env).expect("envelope must be valid JSON");
        assert_eq!(parsed["schema_version"], json!("v1"));
        assert_eq!(parsed["data"], json!([]));
    }

    #[test]
    fn envelope_json_wraps_object_body_with_schema_version() {
        let env = envelope_json_raw(
            r#"{"local_node_id":"unconfigured","local_route_slot":0,"session_incarnation":0,"routes":[]}"#,
        );
        let parsed: serde_json::Value =
            serde_json::from_str(&env).expect("envelope must be valid JSON");
        assert_eq!(parsed["schema_version"], json!("v1"));
        assert_eq!(parsed["data"]["local_node_id"], json!("unconfigured"));
    }

    #[test]
    fn observe_schema_version_matches_canonical_constant() {
        // The producer + consumer copies of the schema-version string must
        // stay in lockstep. Hard-coded here so a drift in either crate trips
        // a producer-side test alongside any consumer-side mismatch.
        assert_eq!(OBSERVE_SCHEMA_VERSION, "v1");
    }

    #[test]
    fn current_metrics_json_round_trips_tcp_fields() {
        // The series list follows the hot tier, which other tests switch.
        let _guard = crate::runtime_test_guard();
        let json = current_metrics_json(&crate::profiler::metrics::MetricsSnapshot {
            timestamp_secs: 1,
            tasks_spawned: 2,
            tasks_completed: 3,
            steals: 4,
            messages_sent: 5,
            messages_received: 6,
            active_workers: 7,
            alloc_count: 8,
            dealloc_count: 9,
            bytes_allocated: 10,
            bytes_freed: 11,
            bytes_live: 12,
            peak_bytes_live: 13,
            tcp_bytes_read: 14,
            tcp_bytes_written: 15,
            tcp_accept_count: 16,
            tcp_connect_count: 17,
            tcp_error_count: 18,
            ..Default::default()
        });
        let mut parsed: serde_json::Value =
            serde_json::from_str(&json).expect("current metrics must be valid json");
        let series: Vec<hew_observe_protocol::RuntimeSeries> = serde_json::from_value(
            parsed
                .as_object_mut()
                .unwrap()
                .remove("runtime_series")
                .expect("current metrics include runtime series"),
        )
        .expect("runtime series retain typed decimal counter values");
        assert!(!series.is_empty());
        assert_eq!(
            series
                .into_iter()
                .map(|s| (s.name, s.kind))
                .collect::<Vec<_>>(),
            crate::observe::runtime_series_snapshot()
                .into_iter()
                .map(|s| (s.name, s.kind))
                .collect::<Vec<_>>()
        );
        assert_eq!(
            parsed,
            json!({
                "timestamp_secs": "1",
                "tasks_spawned": "2",
                "tasks_completed": "3",
                "steals": "4",
                "messages_sent": "5",
                "messages_received": "6",
                "active_workers": "7",
                "alloc_count": "8",
                "dealloc_count": "9",
                "bytes_allocated": "10",
                "bytes_freed": "11",
                "bytes_live": "12",
                "peak_bytes_live": "13",
                "tcp_bytes_read": "14",
                "tcp_bytes_written": "15",
                "tcp_accept_count": "16",
                "tcp_connect_count": "17",
                "tcp_error_count": "18"
            })
        );
    }

    #[test]
    fn trace_query_defaults_to_oldest_retained_batch() {
        assert_eq!(
            parse_trace_query(None),
            Ok(TraceQuery {
                stream_id: None,
                after: None,
                limit: 256,
            })
        );
    }

    #[test]
    fn trace_query_accepts_paired_canonical_cursor_and_limit() {
        assert_eq!(
            parse_trace_query(Some(
                "stream_id=0123456789abcdef0123456789abcdef&after=18446744073709551615&limit=1"
            )),
            Ok(TraceQuery {
                stream_id: Some("0123456789abcdef0123456789abcdef"),
                after: Some(u64::MAX),
                limit: 1,
            })
        );
    }

    #[test]
    fn trace_query_rejects_unpaired_or_noncanonical_cursor() {
        for query in [
            "stream_id=0123456789abcdef0123456789abcdef",
            "after=1",
            "stream_id=0123456789ABCDEF0123456789ABCDEF&after=1",
            "stream_id=0123456789abcdef0123456789abcdef&after=01",
            "stream_id=0123456789abcdef0123456789abcdef&after=+1",
            "stream_id=0123456789abcdef0123456789abcdef&after=18446744073709551616",
        ] {
            assert!(
                parse_trace_query(Some(query)).is_err(),
                "query unexpectedly accepted: {query}"
            );
        }
    }

    #[test]
    fn trace_query_rejects_duplicate_unknown_and_out_of_range_parameters() {
        for query in [
            "limit=0",
            "limit=257",
            "limit=01",
            "limit=1&limit=2",
            "wat=1",
            "limit",
        ] {
            assert!(
                parse_trace_query(Some(query)).is_err(),
                "query unexpectedly accepted: {query}"
            );
        }
    }

    #[test]
    fn host_header_validation_blocks_dns_rebinding_and_allows_loopback() {
        for valid in [
            "127.0.0.1",
            "127.0.0.1:6060",
            "127.0.0.2:8080",
            "localhost",
            "LOCALHOST:6060",
            "[::1]",
            "[::1]:6060",
            "::1",
        ] {
            let req = Request::builder()
                .uri("/api/metrics")
                .header(header::HOST, valid)
                .body(())
                .unwrap();
            assert!(
                validate_request_headers(&req, true).is_ok(),
                "loopback Host {valid:?} should be allowed"
            );
        }

        for rejected in [
            "evil.com",
            "evil.com:6060",
            "localhost.evil.com:6060",
            "0.0.0.0:6060",
            "192.168.1.10:6060",
            "127.0.0.1@evil.com",
            "localhost:abc",
            "",
        ] {
            let req = Request::builder()
                .uri("/api/metrics")
                .header(header::HOST, rejected)
                .body(())
                .unwrap();
            let err = validate_request_headers(&req, true)
                .expect_err(&format!("Host {rejected:?} should be rejected on loopback"));
            assert!(!err.is_empty());
        }

        // Missing Host header on loopback is rejected.
        let missing_host = Request::builder().uri("/api/metrics").body(()).unwrap();
        assert_eq!(
            validate_request_headers(&missing_host, true).unwrap_err(),
            "missing Host header"
        );

        // Duplicate Host header is rejected.
        let dup_host = Request::builder()
            .uri("/api/metrics")
            .header(header::HOST, "127.0.0.1:6060")
            .header(header::HOST, "127.0.0.1:6060")
            .body(())
            .unwrap();
        assert_eq!(
            validate_request_headers(&dup_host, true).unwrap_err(),
            "invalid Host header"
        );

        // Non-loopback-bound server allows non-loopback Host (e.g. explicit 0.0.0.0 bind).
        let remote_req = Request::builder()
            .uri("/api/metrics")
            .header(header::HOST, "metrics.internal:6060")
            .body(())
            .unwrap();
        assert!(validate_request_headers(&remote_req, false).is_ok());
    }

    #[test]
    fn origin_header_validation_rejects_cross_origin_and_allows_same_origin() {
        let same_origin = Request::builder()
            .uri("/api/metrics")
            .header(header::HOST, "127.0.0.1:6060")
            .header(header::ORIGIN, "http://127.0.0.1:6060")
            .body(())
            .unwrap();
        assert!(validate_request_headers(&same_origin, true).is_ok());

        for bad_origin in [
            "http://evil.com",
            "https://evil.com",
            "http://localhost:3000",
            "http://127.0.0.1:9999",
            "null",
            "file://",
            "http://127.0.0.1:6060/path",
        ] {
            let req = Request::builder()
                .uri("/api/metrics")
                .header(header::HOST, "127.0.0.1:6060")
                .header(header::ORIGIN, bad_origin)
                .body(())
                .unwrap();
            let err = validate_request_headers(&req, true)
                .expect_err(&format!("Origin {bad_origin:?} should be rejected"));
            assert_eq!(err, "cross-origin request rejected");
        }

        // Cross-origin requests are also rejected when bound to non-loopback.
        let remote_cross = Request::builder()
            .uri("/api/metrics")
            .header(header::HOST, "metrics.internal:6060")
            .header(header::ORIGIN, "http://evil.com")
            .body(())
            .unwrap();
        assert_eq!(
            validate_request_headers(&remote_cross, false).unwrap_err(),
            "cross-origin request rejected"
        );
    }

    /// A profiler server on a free loopback port, stopped by `stop`.
    struct TestServer {
        addr: std::net::SocketAddr,
        shutdown: oneshot::Sender<()>,
        thread: std::thread::JoinHandle<()>,
    }

    impl TestServer {
        fn start(limits: ServerLimits) -> Self {
            let listener = std::net::TcpListener::bind("127.0.0.1:0").expect("bind ephemeral");
            let addr = listener.local_addr().expect("local addr");
            listener.set_nonblocking(true).expect("nonblocking");
            let ctx = Arc::new(ProfilerContext {
                ring: Arc::new(Mutex::new(MetricsRing::new())),
            });
            let (shutdown, stopped) = oneshot::channel();
            let runtime = build_runtime().expect("tokio runtime");
            let thread = std::thread::spawn(move || {
                runtime.block_on(async move {
                    let listener = TcpListener::from_std(listener).expect("tokio listener");
                    serve_loop_with_limits(Listener::Tcp(listener), ctx, stopped, limits).await;
                });
            });
            Self {
                addr,
                shutdown,
                thread,
            }
        }

        /// Open a connection that never finishes its request headers.
        fn stall(&self) -> std::net::TcpStream {
            let mut stream = std::net::TcpStream::connect(self.addr).expect("connect");
            stream
                .write_all(b"GET /api/actors HTTP/1.1\r\nHost: 127.0.0.1\r\n")
                .expect("write partial headers");
            stream
        }

        /// The response to a complete request, empty when the server drops it.
        fn request(&self, host: &str) -> String {
            let mut stream = std::net::TcpStream::connect(self.addr).expect("connect");
            let mut response = String::new();
            let request =
                format!("GET /api/actors HTTP/1.1\r\nHost: {host}\r\nConnection: close\r\n\r\n");
            // In one write: the system can hold back the rest of a request that
            // is sent in parts for longer than the server waits. A dropped
            // connection can fail either call.
            let _ = stream.write_all(request.as_bytes());
            let _ = stream.read_to_string(&mut response);
            response
        }

        /// Repeat a request until a connection slot is free for it. The server
        /// frees a slot just after its client sees the connection end.
        fn request_when_free(&self, host: &str) -> String {
            loop {
                let response = self.request(host);
                if !response.is_empty() {
                    return response;
                }
                std::thread::yield_now();
            }
        }

        fn stop(self) {
            let _ = self.shutdown.send(());
            self.thread.join().expect("server thread exits cleanly");
        }
    }

    /// The server accepts connections in order, so both stalled ones hold
    /// their slots before it sees the third.
    #[test]
    fn a_connection_past_the_cap_is_dropped() {
        let server = TestServer::start(ServerLimits {
            max_connections: 2,
            header_read_timeout: Duration::from_hours(1),
        });
        let first = server.stall();
        let second = server.stall();
        assert_eq!(server.request("127.0.0.1"), "");

        drop(first);
        let response = server.request_when_free("127.0.0.1");
        assert!(response.starts_with("HTTP/1.1 200 OK"), "{response}");
        let rebound = server.request_when_free("evil.example:6060");
        assert!(rebound.starts_with("HTTP/1.1 403 Forbidden"), "{rebound}");
        drop(second);
        server.stop();
    }

    #[test]
    fn unfinished_headers_time_out_and_free_their_slot() {
        let server = TestServer::start(ServerLimits {
            max_connections: 1,
            header_read_timeout: Duration::from_millis(20),
        });
        let mut stalled = server.stall();
        let mut before_timeout = Vec::new();
        let _ = stalled.read_to_end(&mut before_timeout);
        assert!(before_timeout.is_empty(), "{before_timeout:?}");

        let response = server.request_when_free("127.0.0.1");
        assert!(response.starts_with("HTTP/1.1 200 OK"), "{response}");
        server.stop();
    }
}
