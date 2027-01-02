//! Optional edges from actor execution into the node runtime. Native hosts
//! and compiled programs both install the same table on first node creation.
//! No references to driver code are needed to execute a local actor call.
use crate::actor_native::NativeActorCompletion;
use crate::actor_observe::HewNativeActorObservation as Observation;
use crate::hew_node::{self as node, monitor_link, service_api::ImportedService, HewRemoteCall};
use crate::lifetime::local_handles::HewLocalPidId;
use crate::monitor::{ObservationAuthority, RemoteWatcherTarget, TerminalMonitorReason};
use crate::node_identity::Location;
use crate::wake::HewWaker;
use std::ffi::c_void;
use std::sync::{Arc, OnceLock};

type WatcherExit = fn(Vec<RemoteWatcherTarget>, TerminalMonitorReason, Option<&(i32, String)>);
type BeginWait =
    unsafe fn(&ImportedService, *const HewWaker) -> (Arc<NativeActorCompletion>, Box<Observation>);
type BeginCall = unsafe fn(
    &ImportedService,
    *const c_void,
    i32,
    *mut crate::mailbox::HewMsgEnvelope,
    usize,
    i64,
    *const HewWaker,
    crate::request_state::RequestKind,
) -> *mut HewRemoteCall;

#[derive(Debug)]
pub(crate) struct NodeHooks {
    pub retire_actor: fn(u64),
    pub retire_role: fn(HewLocalPidId),
    pub unregister: unsafe fn(u64),
    pub identity: fn(HewLocalPidId) -> Option<Location>,
    pub cleanup: fn(Location, ObservationAuthority, u64, bool),
    pub demonitor: fn(u64, Location, u64),
    pub notify: WatcherExit,
    pub wait: BeginWait,
    pub observe: unsafe fn(&mut Observation, &ImportedService, *const HewWaker),
    pub poll_observation: fn(&mut Observation) -> bool,
    pub retire_observation: fn(&mut Observation) -> bool,
    pub call: BeginCall,
    pub refuse_direct: fn(&ImportedService, *const c_void, i32) -> crate::internal::types::AskError,
    pub escape:
        fn(&HewRemoteCall) -> Option<Arc<dyn crate::actor_native::wait_graph::remote::Escape>>,
    pub poll: unsafe extern "C" fn(*mut HewRemoteCall) -> i32,
    pub take: unsafe fn(*mut HewRemoteCall, *mut c_void) -> crate::request_state::RequestOutcome,
    pub free: unsafe extern "C" fn(*mut HewRemoteCall),
    #[cfg(feature = "profiler")]
    pub members: fn(&crate::cluster::HewCluster) -> String,
    #[cfg(feature = "profiler")]
    pub connections: fn(&crate::connection::HewConnMgr) -> String,
    #[cfg(feature = "profiler")]
    pub routes: fn(&crate::routing::HewRoutingTable) -> String,
}

static HOOKS: OnceLock<NodeHooks> = OnceLock::new();

pub(crate) fn get() -> Option<&'static NodeHooks> {
    HOOKS.get()
}

pub(crate) fn install() {
    HOOKS.get_or_init(|| NodeHooks {
        retire_actor: node::retire_current_actor_names,
        retire_role: node::retire_current_role_names,
        unregister: node::unregister_actor_names,
        identity: node::service_api::local_actor_identity,
        cleanup: monitor_link::send_admitted_cleanup,
        demonitor: monitor_link::send_remote_demonitor,
        notify: monitor_link::fan_out_remote_monitor_down,
        wait: monitor_link::imported_actor_wait,
        observe: monitor_link::start_imported_observation,
        poll_observation: monitor_link::poll_imported_observation,
        retire_observation: monitor_link::retire_imported_observation,
        call: node::service_api::start_imported_actor_call,
        refuse_direct: node::service_api::refuse_direct_imported_actor,
        escape: node::remote_call_escape,
        poll: node::hew_remote_call_poll,
        take: node::take_imported_request,
        free: node::hew_remote_call_free,
        #[cfg(feature = "profiler")]
        members: crate::cluster::snapshot_members_json,
        #[cfg(feature = "profiler")]
        connections: crate::connection::snapshot_connections_json,
        #[cfg(feature = "profiler")]
        routes: crate::routing::snapshot_routing_json,
    });
}
