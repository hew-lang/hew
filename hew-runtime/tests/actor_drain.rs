//! Exercise the exported drain ABI on the native and WASI process drivers.
//! Run the guest with `make wasi-actor-drain-check`.

use std::ffi::c_void;
use std::ptr;
use std::sync::atomic::{AtomicUsize, Ordering};

use hew_runtime::actor::{
    hew_actor_drain_outcome_free, hew_actor_drain_set, hew_actor_free, hew_actor_self,
    hew_actor_send, hew_actor_set_terminate, hew_actor_spawn, hew_actor_trap, DrainOutcomeRepr,
    HewActor,
};
use hew_runtime::actor_balance::actor_box_counts;
use hew_runtime::execution_context::HewExecutionContext;

static DELIVERIES: AtomicUsize = AtomicUsize::new(0);
static STOPS: AtomicUsize = AtomicUsize::new(0);

unsafe extern "C-unwind" fn dispatch(
    _ctx: *mut HewExecutionContext,
    _state: *mut c_void,
    message: i32,
    _data: *mut c_void,
    _size: usize,
    _borrow_mode: i32,
) -> *mut c_void {
    DELIVERIES.fetch_add(1, Ordering::Relaxed);
    if message == 2 {
        // SAFETY: the driver installed this actor's context for this turn.
        unsafe { hew_actor_trap(hew_actor_self(), 77) };
    } else if message == 3 {
        // No other work can advance our own turn. This bounded wait must
        // return incomplete without invoking process-wide stall recovery.
        // SAFETY: our activation keeps this actor live.
        let id = unsafe { (*hew_actor_self()).id };
        check_drain(&[id], u64::MAX, &[id], &[]);
    }
    ptr::null_mut()
}

unsafe extern "C-unwind" fn on_stop(_state: *mut c_void) {
    STOPS.fetch_add(1, Ordering::Relaxed);
}

fn spawn() -> (*mut HewActor, u64) {
    let mut state = 0_u8;
    // SAFETY: spawn copies the byte and the callback retains no pointers.
    let actor = unsafe { hew_actor_spawn((&raw mut state).cast(), 1, Some(dispatch)) };
    assert!(!actor.is_null());
    // SAFETY: this freshly spawned actor is idle and exclusively test-owned.
    unsafe {
        hew_actor_set_terminate(actor, on_stop);
        (actor, (*actor).id)
    }
}

fn check_drain(ids: &[u64], timeout: u64, live: &[u64], crashed: &[u64]) {
    let mut out = DrainOutcomeRepr::default();
    // SAFETY: the ID slice and output storage live across the call.
    let status = unsafe { hew_actor_drain_set(ids.as_ptr(), ids.len(), timeout, &raw mut out) };
    assert_eq!(status, 0);
    for (data, len, expected) in [
        (out.still_live_ptr, out.still_live_len, live),
        (out.crashed_ptr, out.crashed_len, crashed),
    ] {
        assert_eq!(len, expected.len());
        assert_eq!(data.is_null(), expected.is_empty());
        if len != 0 {
            // SAFETY: a successful drain returned this non-null array of IDs.
            assert_eq!(unsafe { std::slice::from_raw_parts(data, len) }, expected);
        }
    }
    for _ in 0..2 {
        // SAFETY: release resets the initialized outcome to empty storage.
        unsafe { hew_actor_drain_outcome_free(&raw mut out) };
        assert!(out.still_live_ptr.is_null() && out.crashed_ptr.is_null());
        assert_eq!((out.still_live_len, out.crashed_len), (0, 0));
    }
}

#[test]
fn drain_set_on_driver() {
    // Native chooses its process driver before the test initializes a runtime.
    // A fresh process also avoids changing other tests' environment.
    #[cfg(not(target_arch = "wasm32"))]
    if !hew_runtime::driver::hew_test_driver_active() {
        let status = std::process::Command::new(std::env::current_exe().unwrap())
            .env("HEW_DETERMINISTIC", "schedule=fifo")
            .args(["--exact", "drain_set_on_driver"])
            .status()
            .unwrap();
        assert!(status.success());
        return;
    }
    #[cfg(not(target_arch = "wasm32"))]
    let runtime = hew_runtime::runtime_handle::hew_runtime_new();

    check_drain(&[], 0, &[], &[]);
    let (allocated, freed) = actor_box_counts();
    let (normal, first) = spawn();
    let (faulting, second) = spawn();
    let (other, third) = spawn();
    // SAFETY: all actors are live. Neither message has a payload.
    unsafe {
        hew_actor_send(normal, 1, ptr::null_mut(), 0);
        hew_actor_send(faulting, 2, ptr::null_mut(), 0);
    }
    let ids = [second, first, second];
    check_drain(&ids, 0, &[first, second], &[]);
    assert_eq!(DELIVERIES.load(Ordering::Relaxed), 0);
    assert_eq!(actor_box_counts(), (allocated + 3, freed));

    check_drain(&ids, u64::MAX, &[], &[second]);
    assert_eq!(DELIVERIES.load(Ordering::Relaxed), 2);
    assert_eq!(STOPS.load(Ordering::Relaxed), 1);
    assert_eq!(actor_box_counts(), (allocated + 3, freed + 1));
    check_drain(&ids, 0, &[], &[second]);
    // SAFETY: a crashed raw actor stays tracked for caller-directed cleanup.
    assert_eq!(unsafe { hew_actor_free(faulting) }, 0);
    check_drain(&ids, 0, &[], &[]);

    // SAFETY: the drain never owned the unlisted actor.
    unsafe { hew_actor_send(other, 3, ptr::null_mut(), 0) };
    check_drain(&[third], 5_000_000_000, &[], &[]);
    assert_eq!(DELIVERIES.load(Ordering::Relaxed), 3);
    assert_eq!(STOPS.load(Ordering::Relaxed), 2);
    assert_eq!(actor_box_counts(), (allocated + 3, freed + 3));

    #[cfg(not(target_arch = "wasm32"))]
    // SAFETY: this is the one owning handle returned above.
    unsafe {
        hew_runtime::runtime_handle::hew_runtime_release(runtime);
    };
}
