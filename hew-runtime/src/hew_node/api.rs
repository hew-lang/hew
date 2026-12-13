//! Process-wide node API: connect, start/shutdown, registry and identity FFI.

use super::{
    hew_node_free, hew_node_lookup_location, hew_node_new, hew_node_register,
    hew_node_set_auth_snapshot, hew_node_start, hew_node_unregister, with_current_node,
    with_current_node_read, with_current_node_snapshot, HewNode,
};
use crate::connection;
use crate::node_identity::{HewLocation, HewNodeId, Location};
use crate::peer_binding::{PeerAuthConfig, PeerAuthSnapshot, TransportSelection as PeerTransport};
use crate::set_last_error;
use crate::transport::HEW_CONN_INVALID;
use crate::vec::HewVec;
use hew_cabi::node::{NodeFailure, ALL, LOCAL, NETWORK};
use hew_cabi::string::{string_as_str, string_to_cstring, HewString};
use std::ffi::{c_char, c_int, CStr, CString};
use std::ptr;
use std::sync::atomic::Ordering;
use std::sync::{Arc, Mutex};

unsafe fn parse_connect_target(addr: *const c_char) -> Option<CString> {
    // SAFETY: caller validates non-null and C-string.
    let c_addr = unsafe { CStr::from_ptr(addr) };
    // A reconnect re-dials this text, so it must be UTF-8.
    let addr_text = c_addr.to_str().ok()?;
    if addr_text.contains('@') && crate::transport::unix_socket_path(addr_text).is_none() {
        return None;
    }
    if c_addr.to_bytes().is_empty() {
        return None;
    }
    CString::new(c_addr.to_bytes()).ok()
}

/// Validate seed syntax without resolving a hostname or requiring its peer
/// to be present. TCP's transport accepts numeric socket addresses; QUIC also
/// accepts a host and port through its existing platform resolver.
fn valid_seed_address(address: &str, transport: PeerTransport, local: bool) -> bool {
    if address.starts_with("unix:") || transport == PeerTransport::Unix {
        return (local || transport == PeerTransport::Unix)
            && crate::transport::unix_socket_path(address).is_some();
    }
    if address.parse::<std::net::SocketAddr>().is_ok() {
        return true;
    }
    if transport != PeerTransport::QuicMesh {
        return false;
    }
    let Some((host, port)) = address.rsplit_once(':') else {
        return false;
    };
    !host.is_empty()
        && !host
            .chars()
            .any(|character| character.is_whitespace() || "/\\@[]:#?".contains(character))
        && port.parse::<u16>().is_ok()
}

/// Connect to a remote node and register routing for its node ID.
///
/// The authenticated handshake establishes the peer identity; numeric route
/// aliases are internal to the receiving node.
///
/// # Safety
///
/// - `node` must be valid.
/// - `addr` must be a valid NUL-terminated C string.
#[no_mangle]
pub unsafe extern "C" fn hew_node_connect(node: *mut HewNode, addr: *const c_char) -> c_int {
    crate::transport::with_connection_attempt_deadline(|| {
        // SAFETY: caller's node and address contracts extend through admission.
        unsafe { node_connect_inner(node, addr) }
    })
}

unsafe fn node_connect_inner(node: *mut HewNode, addr: *const c_char) -> c_int {
    if node.is_null() || addr.is_null() {
        set_last_error("hew_node_connect: node or addr is null");
        return NodeFailure::Refused as c_int;
    }
    // SAFETY: caller guarantees node pointer validity.
    let node = unsafe { &*node };
    if node.transport.is_null() || node.conn_mgr.is_null() {
        set_last_error("hew_node_connect: node is not started");
        return NodeFailure::Refused as c_int;
    }

    // SAFETY: addr pointer is non-null and valid by caller contract.
    let Some(target_addr) = (unsafe { parse_connect_target(addr) }) else {
        set_last_error("hew_node_connect: invalid connect target");
        return NodeFailure::Config as c_int;
    };

    // SAFETY: transport pointer validated above.
    let t = unsafe { &*node.transport };
    // SAFETY: valid transport vtable pointer from transport object.
    let Some(ops) = (unsafe { t.ops.as_ref() }) else {
        set_last_error("hew_node_connect: transport ops are null");
        return NodeFailure::Refused as c_int;
    };
    let Some(connect_fn) = ops.connect else {
        set_last_error("hew_node_connect: transport connect op missing");
        return NodeFailure::Refused as c_int;
    };

    // SAFETY: transport impl and C string are valid.
    let _ = crate::stream_error::take_last_error();
    // SAFETY: transport and target address remain live for this connect.
    let conn_id = unsafe { connect_fn(t.r#impl, target_addr.as_ptr()) };
    if conn_id == HEW_CONN_INVALID {
        let kind = crate::stream_error::take_last_error_kind();
        let message = crate::stream_error::take_last_error()
            .unwrap_or_else(|| "hew_node_connect: transport connect failed".into());
        set_last_error(message);
        return if kind == crate::stream_error::IO_ERROR_KIND_PERMISSION_DENIED {
            NodeFailure::Refused as c_int
        } else {
            NodeFailure::Unreachable as c_int
        };
    }

    // SAFETY: conn_mgr pointer is valid and owned by this node; admission owns
    // conn_id from here and arms reconnect on the connection it keeps.
    if unsafe { connection::add_dialled_connection(node.conn_mgr, conn_id, &target_addr) } != 0 {
        // Admission closed conn_id on failure; no close needed here.
        let detail = {
            let error = crate::hew_last_error();
            if error.is_null() {
                None
            } else {
                // SAFETY: `hew_last_error` returns a live NUL-terminated string.
                Some(
                    unsafe { CStr::from_ptr(error) }
                        .to_string_lossy()
                        .into_owned(),
                )
            }
        };
        set_last_error(detail.map_or_else(
            || "hew_node_connect: failed to add connection".to_string(),
            |detail| format!("hew_node_connect: failed to add connection: {detail}"),
        ));
        return NodeFailure::Refused as c_int;
    }

    0
}

// ============================================================================
// Simplified Node API for Hew-language builtins
// ============================================================================
//
// These functions manage the CURRENT_NODE internally, providing a stateless
// interface for the compiler-generated code. Each corresponds to a
// `Node::*` builtin in the Hew language.

/// Per-process offset for receiver-local route-slot allocation.
///
/// When a process calls `Node::start` more than once, each call gets a
/// distinct offset added to the process base.
static LOCAL_ROUTE_SLOT_COUNTER: std::sync::atomic::AtomicU32 =
    std::sync::atomic::AtomicU32::new(0);

/// Per-process base for receiver-local route-slot allocation.
static PROCESS_ROUTE_SLOT_BASE: std::sync::OnceLock<u16> = std::sync::OnceLock::new();

/// Derive a non-zero local route-slot base from the OS process ID.
///
/// Uses a FNV-1a–style fold to spread the PID bits across the full u16
/// range, then forces non-zero because route slot zero is local dispatch.
fn process_route_slot_base() -> u16 {
    *PROCESS_ROUTE_SLOT_BASE.get_or_init(|| {
        let pid = std::process::id(); // u32 OS PID
                                      // FNV-1a 32-bit fold into 16 bits.
        let h = (2_166_136_261u32)
            .wrapping_mul(16_777_619)
            .wrapping_add(pid)
            .wrapping_mul(16_777_619)
            .wrapping_add(pid >> 8)
            .wrapping_mul(16_777_619)
            .wrapping_add(pid >> 16);
        #[expect(
            clippy::cast_possible_truncation,
            reason = "XOR of two u16-range halves of a u32 always fits in u16"
        )]
        let folded = ((h >> 16) ^ (h & 0xFFFF)) as u16;
        // Ensure non-zero (0 is local dispatch).
        if folded == 0 {
            1
        } else {
            folded
        }
    })
}

/// Map `(base, offset)` to a route slot in `1..=65535`.
///
/// A bare `base.wrapping_add(offset)` can wrap a second `Node::start` to `0`
/// when `base == 65535` (offset 1). Mapping through the
/// `1..=65535` ring (`1 + ((base - 1 + offset) mod 65535)`) keeps the result a
/// valid peer route slot for any base/offset, including the wrap case.
pub(super) fn next_local_route_slot(base: u16, offset: u32) -> u16 {
    // Work in u32 to avoid intermediate u16 wrap; the ring has 65535 slots
    // (1..=65535). `base` is already guaranteed non-zero by
    // `process_route_slot_base`, so `base - 1` is in `0..=65534`.
    let ring = 65_535u32;
    let zero_based = (u32::from(base) - 1 + (offset % ring)) % ring;
    #[expect(
        clippy::cast_possible_truncation,
        reason = "zero_based is in 0..65535 so 1 + zero_based fits in u16 (max 65535)"
    )]
    let route_slot = (1 + zero_based) as u16;
    route_slot
}

pub(super) fn select_local_route_slot(
    base: u16,
    offset: u32,
    bindings: &crate::peer_binding::PeerBindings,
) -> Option<std::num::NonZeroU16> {
    for attempt in 0..65_535 {
        let candidate = next_local_route_slot(base, offset.wrapping_add(attempt));
        if bindings.get(&candidate).is_none() {
            return std::num::NonZeroU16::new(candidate);
        }
    }
    None
}

// Bits 0 and 1 allow local and network node carriers respectively. Native
// embedders have both by default. Compiled entry points can only narrow this.
static BUILD_SUPPORT: std::sync::atomic::AtomicU8 = std::sync::atomic::AtomicU8::new(ALL);

/// Set the process ceiling before starting any actors or nodes.
#[no_mangle]
pub extern "C" fn hew_node_set_build_support(mask: u8) {
    BUILD_SUPPORT.fetch_and(mask, Ordering::AcqRel);
}

/// An explicit runtime restriction intersects the executable's build policy.
/// A misspelling or a non-Unicode value must never enable a listener.
pub(super) fn permitted(transport: PeerTransport, local: bool) -> bool {
    let allowed = match crate::env::ENV_LOCK
        .read_access(|()| std::env::var("HEW_NODE_SUPPORT"))
        .as_deref()
    {
        Err(std::env::VarError::NotPresent) | Ok("all") => ALL,
        Ok("local") => LOCAL,
        Ok("network") => NETWORK,
        _ => 0,
    } & BUILD_SUPPORT.load(Ordering::Acquire);
    let requested = match (transport, local) {
        (PeerTransport::Unix, true) => return false,
        (PeerTransport::Unix, false) => LOCAL,
        (_, false) => NETWORK,
        (_, true) => ALL,
    };
    allowed & requested == requested
}

/// ABI view of the source-owned `NodeConfig` record. `Node.start` consumes the
/// record, so this boundary copies the configuration into Rust values and
/// releases every managed field on all return paths.
#[repr(C)]
#[derive(Debug)]
pub struct HewNodeConfig {
    pub(super) bind: *const HewString,
    pub(super) transport: u8,
    pub(super) key: *const HewString,
    pub(super) cluster: *const HewString,
    pub(super) seeds: *mut HewVec,
    pub(super) local: *const HewString,
}

/// Keep public start, seed registration, rollback and shutdown mutually
/// exclusive. The active runtime slot owns the node and its immutable config.
static NODE_CONFIG_TRANSACTION: Mutex<()> = Mutex::new(());

const _: () = {
    assert!(std::mem::size_of::<HewNodeConfig>() == 6 * std::mem::size_of::<usize>());
    assert!(std::mem::offset_of!(HewNodeConfig, bind) == 0);
    assert!(std::mem::offset_of!(HewNodeConfig, transport) == std::mem::size_of::<usize>());
    assert!(std::mem::offset_of!(HewNodeConfig, key) == 2 * std::mem::size_of::<usize>());
    assert!(std::mem::offset_of!(HewNodeConfig, cluster) == 3 * std::mem::size_of::<usize>());
    assert!(std::mem::offset_of!(HewNodeConfig, local) == 5 * std::mem::size_of::<usize>());
    assert!(std::mem::offset_of!(HewNodeConfig, seeds) == 4 * std::mem::size_of::<usize>());
};

struct ConsumedNodeConfig(HewNodeConfig);

impl Drop for ConsumedNodeConfig {
    fn drop(&mut self) {
        for field in [self.0.bind, self.0.key, self.0.cluster, self.0.local] {
            if !field.is_null() {
                // SAFETY: this owner is created only from the moved managed fields
                // of one NodeConfig and drops each managed string once.
                unsafe { crate::string::hew_string_drop(field.cast_mut()) };
            }
        }
        if !self.0.seeds.is_null() {
            // SAFETY: this owner consumes the sole moved seed vector once.
            unsafe { crate::vec::hew_vec_free(self.0.seeds) };
        }
    }
}

fn start_error(kind: NodeFailure, message: impl Into<String>) -> c_int {
    set_last_error(message);
    kind as c_int
}

fn key_load_error(error: impl std::fmt::Display) -> c_int {
    let message = format!("Node.start: cannot load node identity: {error}");
    eprintln!("hew: {message} (fail-closed)");
    start_error(NodeFailure::Key, message)
}

/// Decode each managed seed once and reject malformed targets before key I/O.
fn seed_targets(
    config: &ConsumedNodeConfig,
    bind: &str,
    transport: PeerTransport,
    local: Option<&str>,
) -> Result<Vec<String>, c_int> {
    let seeds = config.0.seeds;
    if seeds.is_null() {
        return Err(start_error(NodeFailure::Config, "NodeConfig.seeds is null"));
    }
    // SAFETY: the consumed config owns the vector for this entire decode.
    let len = unsafe { crate::vec::hew_vec_len(seeds) };
    if len < 0 {
        return Err(start_error(
            NodeFailure::Config,
            "NodeConfig.seeds has an invalid length",
        ));
    }
    let own_socket = if transport == PeerTransport::Unix {
        Some(bind)
    } else {
        local
    }
    .and_then(crate::transport::unix_socket_path);
    let mut targets = Vec::new();
    for index in 0..len {
        // SAFETY: index is within the checked string-vector range.
        let seed = unsafe { crate::vec::hew_vec_get_str(seeds, index) };
        // SAFETY: the getter returns an owned managed string, possibly empty.
        let target_addr = unsafe { string_as_str(seed) }.to_owned();
        // SAFETY: balance the owned getter result, including on validation errors.
        unsafe { crate::string::hew_string_drop(seed.cast_mut()) };
        if target_addr.contains('\0')
            || !valid_seed_address(&target_addr, transport, local.is_some())
        {
            return Err(start_error(
                NodeFailure::Config,
                "Node::start: invalid seed address",
            ));
        }
        if target_addr != bind
            && !own_socket
                .is_some_and(|own| crate::transport::unix_socket_path(&target_addr) == Some(own))
            && !targets.contains(&target_addr)
        {
            targets.push(target_addr);
        }
    }
    Ok(targets)
}

fn start_snapshot(
    transport: PeerTransport,
    key: &str,
    cluster: &str,
) -> Result<PeerAuthSnapshot, c_int> {
    use std::path::Path;

    if key.is_empty() || key.contains('\0') {
        return Err(start_error(
            NodeFailure::Key,
            "Node::start: a valid identity key is required",
        ));
    }
    let mut auth = PeerAuthConfig::default();
    auth.transport = Some(transport);
    if let Some(policy) = cluster.strip_prefix("spiffe:") {
        let workload = crate::workload::Workload::load(Path::new(policy)).map_err(|error| {
            start_error(
                NodeFailure::Key,
                format!("Node::start: workload identity: {error}"),
            )
        })?;
        auth.workload = Some(Arc::new(workload));
    } else if !cluster.is_empty() {
        let admission =
            crate::cluster_admission::Admission::load(Path::new(cluster)).map_err(|error| {
                start_error(
                    NodeFailure::Key,
                    format!("Node::start: cluster enrolment: {error}"),
                )
            })?;
        auth.admission = Some(Arc::new(admission));
    }
    let signer = if key == ":ephemeral:" {
        if auth.workload.is_none() {
            return Err(start_error(
                NodeFailure::Key,
                "Node::start: ephemeral identity requires SPIFFE workload admission",
            ));
        }
        crate::node_signer::NodeSigner::ephemeral()
    } else {
        let path = Path::new(key);
        auth.identity_path = Some(path.to_path_buf());
        crate::node_signer::NodeSigner::load_or_create(path)
    }
    .map_err(key_load_error)?;
    auth.node_identity = Some(signer.node_id());
    auth.signer = Some(Arc::new(signer));
    if auth.workload.is_none() {
        auth.mesh_identity = Some(crate::node_tls::fresh_identity().map_err(key_load_error)?);
    }
    auth.validate_public()
        .map_err(|message| start_error(NodeFailure::Key, message))?;
    let offset = LOCAL_ROUTE_SLOT_COUNTER.fetch_add(1, Ordering::Relaxed);
    auth.local_route_slot =
        select_local_route_slot(process_route_slot_base(), offset, auth.bindings());
    if auth.local_route_slot.is_none() {
        return Err(start_error(
            NodeFailure::Config,
            "Node::start: no free local route slot remains after peer bindings",
        ));
    }
    auth.snapshot_for_start()
        .map_err(|message| start_error(NodeFailure::Key, message))
}

fn requested_transport(tag: u8) -> Result<PeerTransport, c_int> {
    match tag {
        0 => Ok(PeerTransport::Tcp),
        1 if cfg!(feature = "quic") => Ok(PeerTransport::QuicMesh),
        1 => Err(start_error(
            NodeFailure::Config,
            "Node::start: selected transport requires the hew-runtime quic feature",
        )),
        2 => Ok(PeerTransport::Unix),
        _ => Err(start_error(
            NodeFailure::Config,
            "Node::start: invalid NodeTransport tag",
        )),
    }
}

/// Start a node from one complete source-owned configuration record.
///
/// # Safety
///
/// The pointer must name a live compiler-lowered record. The call consumes
/// ownership of the managed strings and seed vector, including on failure.
#[no_mangle]
pub unsafe extern "C" fn hew_node_api_start_config(config: *const HewNodeConfig) -> c_int {
    if config.is_null() {
        return start_error(NodeFailure::Config, "Node::start: NodeConfig is null");
    }
    // SAFETY: the caller moves all managed fields to this transaction.
    let config = ConsumedNodeConfig(unsafe { config.read() });
    let _transaction = NODE_CONFIG_TRANSACTION
        .lock()
        .unwrap_or_else(std::sync::PoisonError::into_inner);
    if with_current_node_read(|current| *current != 0) {
        return start_error(
            NodeFailure::Refused,
            "Node::start: a node is already active",
        );
    }
    let transport = match requested_transport(config.0.transport) {
        Ok(selected) => selected,
        Err(status) => return status,
    };
    // SAFETY: the config owner keeps each managed string live, including
    // null handles representing empty strings, until the transaction ends.
    let (bind, key, cluster, local) = unsafe {
        (
            string_as_str(config.0.bind),
            string_as_str(config.0.key),
            string_as_str(config.0.cluster),
            string_as_str(config.0.local),
        )
    };
    let local = (!local.is_empty()).then_some(local);
    if !permitted(transport, local.is_some()) {
        return start_error(
            NodeFailure::Config,
            "Node::start: node support disabled for requested transport",
        );
    }
    if (transport == PeerTransport::Unix && crate::transport::unix_socket_path(bind).is_none())
        || local.is_some_and(|path| crate::transport::unix_socket_path(path).is_none())
    {
        return start_error(
            NodeFailure::Config,
            "Node::start: expected an absolute local socket path",
        );
    }
    if bind.is_empty() {
        return start_error(NodeFailure::Config, "Node::start: bind is empty");
    }
    let Ok(bind_c) = CString::new(bind) else {
        return start_error(NodeFailure::Config, "Node::start: bind contains NUL");
    };
    let seeds = match seed_targets(&config, bind, transport, local) {
        Ok(seeds) => seeds,
        Err(status) => return status,
    };
    let Ok(local_listener) = local.map(CString::new).transpose() else {
        return start_error(NodeFailure::Config, "Node::start: local path contains NUL");
    };
    let snapshot = match start_snapshot(transport, key, cluster) {
        Ok(snapshot) => snapshot,
        Err(status) => return status,
    };
    // The low-level start takes the route slot from the installed snapshot.
    // SAFETY: bind_c is live and NUL-terminated through the copy.
    let node = unsafe { hew_node_new(0, bind_c.as_ptr()) };
    if node.is_null() {
        return NodeFailure::Refused as c_int;
    }
    // SAFETY: this transaction exclusively owns the fresh, stopped node.
    unsafe {
        (*node).api_owned = true;
        (*node).local_listener = local_listener;
    }
    // SAFETY: the stopped node accepts its snapshot before publication.
    let mut status = unsafe { hew_node_set_auth_snapshot(node, snapshot) };
    if status == 0 {
        // SAFETY: this transaction owns the node throughout startup.
        status = unsafe { hew_node_start(node) };
    }
    if status == 0 {
        status = with_current_node_read(|current| {
            if *current != node as usize {
                // A low-level node won publication while we were starting.
                return start_error(NodeFailure::Refused, "Node::start: another node is active");
            }
            for target in seeds {
                // SAFETY: the read guard pins this node and its connection manager.
                if !unsafe { connection::start_seed((*node).conn_mgr, target) } {
                    return NodeFailure::Refused as c_int;
                }
            }
            0
        });
    }
    if status != 0 {
        // SAFETY: we own only this allocation. Free stops any workers already
        // started and clears the runtime slot only if this node published it.
        unsafe { hew_node_free(node) };
    }
    status
}

/// `Node::shutdown()` — Stop and free the current node.
///
/// # Safety
///
/// The runtime must remain live throughout shutdown.
#[no_mangle]
pub unsafe extern "C" fn hew_node_api_shutdown() -> c_int {
    let _transaction = NODE_CONFIG_TRANSACTION
        .lock()
        .unwrap_or_else(std::sync::PoisonError::into_inner);
    // Claim CURRENT_NODE under the write lock so exactly one caller owns the
    // stop/free sequence.
    let Some(ptr) = with_current_node(|guard| {
        let ptr = *guard as *mut HewNode;
        // SAFETY: the write guard pins this slot until ownership transfers.
        if ptr.is_null() || !unsafe { (*ptr).api_owned } {
            return None;
        }
        *guard = 0;
        if let Some(table) = super::reply_table_opt() {
            table.fail_all();
        }
        Some(ptr)
    }) else {
        return -1;
    };
    // SAFETY: the public API claimed this node and owns its stop and free.
    unsafe { hew_node_free(ptr) };
    0
}

/// `Node::connect(addr)` — Connect the current node to a peer.
///
/// # Safety
///
/// `addr` must be a valid null-terminated C string.
#[no_mangle]
pub unsafe extern "C" fn hew_node_api_connect(addr: *const c_char) -> c_int {
    if addr.is_null() {
        return -1;
    }
    with_current_node_read(|guard| {
        let node = *guard as *mut HewNode;
        if node.is_null() {
            set_last_error("Node::connect: no active node");
            return NodeFailure::Refused as c_int;
        }
        // SAFETY: node and addr are non-null and validated above.
        unsafe { hew_node_connect(node, addr) }
    })
}

/// `Node::connect(addr)` from compiled Hew, which passes the managed string.
///
/// # Safety
///
/// `addr` must be null or a live managed string.
#[no_mangle]
pub unsafe extern "C" fn hew_node_api_connect_string(addr: *const HewString) -> c_int {
    // SAFETY: caller supplies a live managed string for this synchronous copy.
    let Ok(addr) = (unsafe { string_to_cstring(addr) }) else {
        return -1;
    };
    // SAFETY: the CString is live and NUL-terminated for the call.
    unsafe { hew_node_api_connect(addr.as_ptr()) }
}

/// `Node::register(name, actor_ptr)` — Register a named actor.
///
/// # Safety
///
/// `name` must be a valid null-terminated C string. `actor` must be a valid
/// pointer to a live [`crate::actor::HewActor`].
#[no_mangle]
pub unsafe extern "C" fn hew_node_api_register(
    name: *const c_char,
    actor: *mut crate::actor::HewActor,
) -> c_int {
    if name.is_null() || actor.is_null() {
        return -1;
    }
    // SAFETY: actor was null-checked above and is a valid HewActor pointer.
    let actor_id = unsafe { (*actor).id };
    with_current_node_read(|guard| {
        let node = *guard as *mut HewNode;
        if node.is_null() {
            set_last_error("Node::register: no active node");
            return -1;
        }
        // SAFETY: node, name, and actor_id are validated above.
        unsafe { hew_node_register(node, name, actor_id) }
    })
}

/// Native direct-actor registration adapter for an already-known packed ID.
///
/// Source `Node.register` binds its ordinary actor handle through
/// [`super::names::hew_node_name_register`], preserving direct and role identity.
/// This native adapter accepts only an exact direct actor ID.
///
/// Returns 0 on success, -1 on any of the fail-closed conditions:
/// - `name` is null
/// - `pid` is 0 (sentinel for an invalid actor)
/// - The actor is not found in the live-actor table
/// - No node has been started
/// - Internal name-string allocation fails
///
/// On failure, the last error is set via `set_last_error` so callers can
/// retrieve a diagnostic string.
///
/// # Safety
///
/// `name` must be a valid null-terminated C string that remains live for
/// the duration of this call.
#[no_mangle]
pub unsafe extern "C" fn hew_node_api_register_by_pid(name: *const c_char, pid: u64) -> c_int {
    if name.is_null() {
        set_last_error("Node::register: name pointer is null");
        return -1;
    }
    if pid == 0 {
        set_last_error("Node::register: pid is zero (invalid actor)");
        return -1;
    }
    // Verify the actor is currently live in the actor table before attempting
    // to register it.  This prevents dangling registrations after an actor
    // stops between spawn and register.
    let is_live = crate::lifetime::live_actors::get_actor_ptr_by_id(pid).is_some();
    if !is_live {
        set_last_error(format!(
            "Node::register: actor {} is not live",
            crate::pid::hew_pid_serial(pid)
        ));
        return -1;
    }
    with_current_node_read(|guard| {
        let node = *guard as *mut HewNode;
        if node.is_null() {
            set_last_error("Node::register: no active node (call Node::start first)");
            return -1;
        }
        // SAFETY: node is non-null; name is non-null and caller guarantees a
        // valid C string; pid was validated above.
        unsafe { hew_node_register(node, name, pid) }
    })
}

/// `Node::unregister(name)` — remove a name registration from the active node.
///
/// The symmetric counterpart of [`hew_node_api_register_by_pid`]: it clears the
/// current mapping for `name` and broadcasts removal of that exact location so
/// a reordered old removal cannot erase a later re-registration. Returns 0 on
/// success, -1 on error (no active node, null name).
///
/// # Safety
///
/// `name` must be a valid null-terminated C string that remains live for the
/// duration of this call.
#[no_mangle]
pub unsafe extern "C" fn hew_node_api_unregister(name: *const c_char) -> c_int {
    if name.is_null() {
        set_last_error("Node::unregister: name pointer is null");
        return -1;
    }
    with_current_node_read(|guard| {
        let node = *guard as *mut HewNode;
        if node.is_null() {
            set_last_error("Node::unregister: no active node (call Node::start first)");
            return -1;
        }
        // SAFETY: node is non-null; name is non-null and caller guarantees a
        // valid C string.
        unsafe { hew_node_unregister(node, name) }
    })
}

/// `Node::lookup(name)` exact-location runtime entry point.
///
/// Writes `out` only when the name resolves successfully.
///
/// # Safety
///
/// `name` must be a valid null-terminated C string and `out` must be writable.
#[no_mangle]
pub unsafe extern "C" fn hew_node_api_lookup_location(
    name: *const c_char,
    out: *mut HewLocation,
) -> c_int {
    if name.is_null() || out.is_null() {
        return -1;
    }
    with_current_node_read(|guard| {
        let node = *guard as *mut HewNode;
        if node.is_null() {
            return -1;
        }
        // SAFETY: node is pinned by the read lock; caller guarantees name/output.
        unsafe { hew_node_lookup_location(node, name, out) }
    })
}

/// Managed-string adapter for compiler-owned `Node::lookup` calls.
///
/// The public C-string ABI remains available above; this adapter owns the
/// conversion boundary so a Hew `String` is never reinterpreted as a C string.
///
/// # Safety
///
/// `name` must be null (the Hew empty string) or a live managed string handle,
/// and `out` must be writable.
#[no_mangle]
pub unsafe extern "C" fn hew_node_api_lookup_location_string(
    name: *const HewString,
    out: *mut HewLocation,
) -> c_int {
    // SAFETY: caller supplies a live managed string for this synchronous copy.
    let Ok(name) = (unsafe { string_to_cstring(name) }) else {
        return -1;
    };
    // SAFETY: CString and output pointer satisfy the public ABI's requirements.
    unsafe { hew_node_api_lookup_location(name.as_ptr(), out) }
}

/// Return the active node's public signing key in lowercase hex for enrolment.
/// The caller owns the returned managed string. A null handle represents the
/// empty string when no public node is active.
#[no_mangle]
pub extern "C" fn hew_node_api_identity_key() -> *mut HewString {
    let export = with_current_node_snapshot(|node| {
        node.filter(|node| node.api_owned)
            .map(|node| node.auth.identity_export_string())
            .unwrap_or_default()
    });
    hew_cabi::string::string_from_str(&export)
}

/// `Node::id()` — write the stable key-derived node identity when configured.
///
/// Returns `0` and writes `out` on success; returns `-1` without writing when
/// no stable identity has been loaded.
///
/// # Safety
///
/// `out` must be writable when non-null.
#[no_mangle]
pub unsafe extern "C" fn hew_node_api_id(out: *mut HewNodeId) -> c_int {
    if out.is_null() {
        return -1;
    }
    let identity = with_current_node_snapshot(|node| {
        node.filter(|node| node.api_owned)
            .and_then(|node| node.auth.node_identity())
    });
    let Some(identity) = identity else {
        return -1;
    };
    // SAFETY: caller guarantees `out` is writable.
    unsafe { out.write(HewNodeId::from(identity)) };
    0
}

unsafe fn owned_identity_string(value: &str) -> *mut c_char {
    // SAFETY: `value` is valid UTF-8 and malloc_cstring copies the bytes.
    unsafe { crate::cabi::malloc_cstring(value.as_ptr(), value.len()) }
}

/// Format a `NodeId` as 32 lowercase hexadecimal digits.
///
/// # Safety
///
/// `node` must point to a readable `HewNodeId`.
#[no_mangle]
pub unsafe extern "C" fn hew_node_id_format(node: *const HewNodeId) -> *mut c_char {
    if node.is_null() {
        return ptr::null_mut();
    }
    // SAFETY: caller guarantees `node` is readable.
    let node = unsafe { *node };
    // SAFETY: the formatted string is copied into Hew-owned storage.
    unsafe { owned_identity_string(&format!("{:016x}{:016x}", node.hi, node.lo)) }
}

/// Format a full location as `<node-hex>/<target-kind>:<identity>@<session>`.
///
/// # Safety
///
/// `location` must point to a readable `HewLocation`.
#[no_mangle]
pub unsafe extern "C" fn hew_location_format(location: *const HewLocation) -> *mut c_char {
    if location.is_null() {
        return ptr::null_mut();
    }
    // SAFETY: caller guarantees `location` is readable.
    let location = unsafe { *location };
    let Ok(location) = Location::try_from(location) else {
        return ptr::null_mut();
    };
    // SAFETY: the formatted string is copied into Hew-owned storage.
    unsafe { owned_identity_string(&location.to_string()) }
}
