//! Independent verification host; never linked into Hew.
#![allow(
    dead_code,
    unused_imports,
    unused_macros,
    unexpected_cfgs,
    unsafe_op_in_unsafe_fn
)]
macro_rules! cabi_guard {
    ($condition:expr) => {
        if $condition {
            return;
        }
    };
    ($condition:expr, $result:expr) => {
        if $condition {
            return $result;
        }
    };
}

#[cfg(feature = "managed_budget")]
#[path = "../../../runtime/hew-runtime/src/owned_value_budget/budget_limit.rs"]
mod budget_limit;
#[cfg(feature = "vector")]
#[path = "../../../runtime/hew-runtime/src/bytes_value.rs"]
mod bytes_value;
#[cfg(feature = "cancellation")]
#[path = "../../../runtime/hew-runtime/src/cancel_state.rs"]
mod cancel_state;
#[cfg(feature = "cancellation_delivery")]
#[path = "../../../runtime/hew-runtime/src/cancel_token.rs"]
mod cancel_token;
#[cfg(feature = "sleep_teardown")]
#[path = "../../../runtime/hew-runtime/src/coro_sleep.rs"]
mod coro_sleep;
#[path = "../../../runtime/hew-runtime/src/coro_state/status.rs"]
mod coro_status;
#[cfg(all(test, feature = "failure_properties"))]
#[path = "timer_deadline_properties.rs"]
mod deadline_failure_properties;
mod environment;
#[cfg(any(feature = "semaphore", feature = "vector", feature = "managed_budget"))]
#[path = "../../../runtime/hew-runtime/src/failure_kinds.rs"]
mod failure_kinds;
#[path = "../../../runtime/hew-runtime/src/fault/codes.rs"]
mod fault_codes;
#[cfg(all(kani, feature = "deadline"))]
#[path = "timer_deadline.rs"]
mod formal_deadline;
#[cfg(feature = "managed_budget")]
#[path = "../../../runtime/hew-runtime/src/owned_value_budget/account.rs"]
mod managed_budget;
#[cfg(any(feature = "heap", feature = "vector"))]
#[path = "../../../runtime/hew-runtime/src/mem.rs"]
mod mem;
#[cfg(any(
    feature = "loom",
    feature = "executor_loom",
    feature = "channel_loom",
    feature = "reactor_loom",
    feature = "periodic_loom",
    feature = "worker_wake_loom",
    feature = "turn_wake_loom"
))]
mod models;
#[cfg(feature = "supervisor")]
#[path = "../../../runtime/hew-runtime/src/lifetime/pin_state.rs"]
mod pin_state;
#[cfg(any(feature = "semaphore", feature = "sleep_teardown"))]
mod program_end {
    /// No stop ends a `main` in these models.
    pub(crate) fn wait_status<T>(status: T, _pending: T) -> T {
        status
    }
}
#[cfg(feature = "cancellation_delivery")]
#[path = "../../../runtime/hew-runtime/src/recycle.rs"]
mod recycle;
#[cfg(feature = "semaphore")]
#[path = "../../../runtime/hew-runtime/src/semaphore.rs"]
mod semaphore;
#[cfg(any(
    feature = "deadline",
    feature = "sleep_teardown",
    feature = "timer",
    feature = "semaphore",
    feature = "reactor",
    feature = "periodic_loom"
))]
#[path = "../../../runtime/hew-runtime/src/timer_deadline.rs"]
mod timer_deadline;
#[cfg(feature = "timer")]
type HewTimerCb = unsafe extern "C" fn(*mut std::ffi::c_void);
#[path = "../../../runtime/hew-runtime/src/request_deadline.rs"]
mod request_deadline;
#[path = "sync.rs"]
mod runtime_sync;
#[cfg(feature = "timer")]
#[path = "../../../runtime/hew-runtime/src/timer_entry.rs"]
mod timer_kernel;
#[cfg(any(
    feature = "timer",
    feature = "sleep_teardown",
    feature = "semaphore",
    feature = "reactor_loom",
    feature = "periodic_loom"
))]
#[path = "../../../runtime/hew-runtime/src/timer_wheel.rs"]
mod timer_wheel;
#[path = "wake.rs"]
mod wake;
#[cfg(not(any(feature = "executor", feature = "periodic_loom")))]
use environment::actor;
use environment::edges;
#[cfg(all(
    any(feature = "semaphore", feature = "vector"),
    not(feature = "executor")
))]
use environment::internal;
#[cfg(any(feature = "runtime_loom", feature = "vector"))]
use environment::observe;
#[cfg(feature = "channel")]
use environment::pid;
#[cfg(any(
    feature = "timer",
    feature = "sleep_teardown",
    feature = "semaphore",
    feature = "reactor_loom"
))]
use environment::timer_periodic;
#[cfg(feature = "vector")]
use environment::trap_code;
use environment::{clock, coro_state, execution_context, fault, lifetime, platform, tracing, util};
#[cfg(feature = "executor")]
use executor::{actor, cont, internal};
#[cfg(feature = "executor")]
#[path = "../../../runtime/hew-runtime/src/internal/cont_tag.rs"]
mod cont_tag;
#[cfg(feature = "executor")]
#[path = "../../../runtime/hew-runtime/src/coro_exec.rs"]
mod coro_exec;
#[cfg(feature = "executor")]
mod executor;
#[cfg(feature = "runtime_loom")]
pub use executor::park_wake;
#[cfg(feature = "executor_loom")]
pub use executor::verify as verify_executor;
fn set_last_error(_: impl AsRef<str>) {}
#[cfg(kani)]
mod checks;
#[cfg(feature = "root_driver")]
mod root_driver;
#[cfg(feature = "root_driver")]
use root_driver::cont;
#[cfg(any(feature = "loom", feature = "channel_loom", feature = "executor_loom"))]
fn loom_model(bound: Option<usize>) -> loom::model::Builder {
    let mut model = loom::model::Builder::new();
    model.preemption_bound = bound;
    // Environment settings must not silently turn a complete bounded run
    // into a sample, an elapsed-time cutoff, or a resumed checkpoint.
    model.max_permutations = None;
    model.max_duration = None;
    model.checkpoint_file = None;
    model.expect_explicit_explore = false;
    model
}

#[cfg(feature = "loom")]
mod concurrent;
#[cfg(any(feature = "loom", feature = "runtime_loom"))]
mod lifecycle;
#[cfg(feature = "runtime_loom")]
pub use lifecycle::{semaphore_abandonment, semaphore_blocking_acquire_release_cancel};
#[cfg(feature = "runtime_loom")]
mod mpsc_loom;
#[cfg(feature = "runtime_loom")]
pub use mpsc_loom::mpsc_concurrent_producers;
#[cfg(feature = "runtime_loom")]
mod debugger_publication;
#[cfg(feature = "runtime_loom")]
pub use debugger_publication::debugger_pointer_during_publication;
#[cfg(feature = "runtime_loom")]
mod runtime_handle_loom;
#[cfg(feature = "runtime_loom")]
pub use runtime_handle_loom::runtime_handle_revive_release;
#[cfg(feature = "root_driver")]
#[path = "../../../runtime/hew-runtime/src/coro_root/poll.rs"]
mod root_poll;
#[cfg(feature = "loom")]
pub fn verify_concurrent_compositions(selection: Option<&str>) {
    let models = concurrent::models().into_iter().chain(lifecycle::models());
    models::run("composition", selection, models.collect());
}

#[cfg(feature = "vector")]
#[path = "../../../runtime/hew-runtime/src/direct_drop.rs"]
pub(crate) mod direct_drop;
#[cfg(feature = "vector")]
pub mod vector_host;
#[cfg(feature = "vector")]
use vector_host::{
    abandoned_release, bytes, code_owner, layout_intrinsics, owned_value_budget, release_walker,
    string, trait_object,
};
#[cfg(feature = "vector")]
#[path = "../../../runtime/hew-runtime/src/vec.rs"]
pub mod vec;

#[cfg(feature = "channel")]
mod channel_host;
#[cfg(feature = "channel")]
use channel_host::{channel_common, code_owner, driver, release_walker};
#[cfg(feature = "channel")]
#[path = "../../../runtime/hew-runtime/src/channel_core.rs"]
mod channel_core;
#[cfg(feature = "channel")]
#[path = "../../../runtime/hew-runtime/src/channel_envelope.rs"]
mod channel_envelope;
#[cfg(feature = "channel")]
mod channels;
#[cfg(feature = "runtime_loom")]
pub use channels::channel_send_close_recv;
#[cfg(feature = "channel_loom")]
pub use channels::verify;

#[cfg(feature = "reactor_loom")]
mod reactor;
#[cfg(feature = "reactor")]
#[path = "../../../runtime/hew-runtime/src/reactor_wait.rs"]
mod reactor_wait;
#[cfg(feature = "reactor_loom")]
pub use reactor::verify as verify_reactor;

#[cfg(all(kani, feature = "reactor"))]
mod reactor_ordering;

#[cfg(feature = "worker_wake_loom")]
#[path = "../../../runtime/hew-runtime/src/scheduler_wake.rs"]
mod scheduler_wake;
#[cfg(feature = "worker_wake_loom")]
mod worker_wake;
#[cfg(feature = "worker_wake_loom")]
pub use worker_wake::verify as verify_worker_wake;

#[cfg(feature = "turn_wake_loom")]
mod turn_wake;
#[cfg(feature = "turn_wake_loom")]
#[path = "../../../runtime/hew-runtime/src/turn_wake_handshake.rs"]
mod turn_wake_handshake;
#[cfg(feature = "turn_wake_loom")]
pub use turn_wake::verify as verify_turn_wake;

// The wait slot's own Loom models, run against the production slot.
#[cfg(all(test, feature = "wait_slot_loom"))]
mod wait_slot;
#[cfg(all(test, feature = "wait_slot_loom"))]
#[path = "../../../runtime/hew-runtime/src/actor_native_wait_graph_loom.rs"]
mod wait_slot_models;

#[cfg(feature = "periodic_loom")]
mod periodic;
#[cfg(feature = "periodic_loom")]
use periodic::{actor, actor_caller};
#[cfg(feature = "periodic_loom")]
#[path = "periodic_host.rs"]
mod timer_periodic;
#[cfg(feature = "periodic_loom")]
pub use periodic::verify as verify_periodic;

#[cfg(feature = "pipeline")]
pub mod pipeline_ledger;

#[cfg(feature = "one_shot")]
#[path = "../../../runtime/hew-runtime/src/timer_actor/protocol.rs"]
mod one_shot_protocol;
