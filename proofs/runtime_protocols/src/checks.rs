//! Production kernels checked with symbolic inputs and bounded heap graphs.
use crate::wake::{HewWaker, OwnedWaker};
use std::cell::Cell;
use std::ffi::c_void;
#[cfg(feature = "waker")]
#[derive(Default)]
struct Probe {
    refs: std::sync::atomic::AtomicUsize,
    wakes: std::sync::atomic::AtomicUsize,
}
#[cfg(feature = "waker")]
unsafe extern "C" fn retain(context: *mut c_void) {
    let probe = &*context.cast::<Probe>();
    assert!(
        probe.refs.fetch_add(1, std::sync::atomic::Ordering::SeqCst) > 0,
        "protocol: retained a dead target"
    );
}
#[cfg(feature = "waker")]
unsafe extern "C" fn release(context: *mut c_void) {
    let probe = &*context.cast::<Probe>();
    assert!(
        probe.refs.fetch_sub(1, std::sync::atomic::Ordering::SeqCst) > 0,
        "protocol: target reference released twice"
    );
}
#[cfg(feature = "waker")]
unsafe extern "C" fn wake(context: *mut c_void) {
    let probe = &*context.cast::<Probe>();
    assert!(
        probe.refs.load(std::sync::atomic::Ordering::SeqCst) > 0,
        "protocol: woke a released target"
    );
    probe
        .wakes
        .fetch_add(1, std::sync::atomic::Ordering::SeqCst);
}
#[cfg(feature = "waker")]
fn descriptor(probe: &Probe) -> HewWaker {
    probe.refs.store(1, std::sync::atomic::Ordering::SeqCst);
    HewWaker {
        context: std::ptr::from_ref(probe).cast_mut().cast(),
        wake,
        retain,
        release,
    }
}
#[cfg(feature = "waker")]
#[kani::stub(core::panicking::panic_fmt, unexpected_panic)]
#[kani::proof]
#[kani::unwind(5)]
fn core_waker_retains_clones_and_releases_exactly_once() {
    let probe = Probe::default();
    let descriptor = descriptor(&probe);
    let mut slots = [Some(unsafe { OwnedWaker::retain(&descriptor) }), None];
    let mut creator = true;
    let mut expected_wakes = 0;
    for _ in 0..4 {
        let operation: u8 = kani::any();
        let source: usize = kani::any();
        let target: usize = kani::any();
        kani::assume(operation < 4 && source < 2 && target < 2);
        match operation {
            0 => {
                if slots[target].is_none() {
                    slots[target] = slots[source].clone();
                }
            }
            1 => {
                if let Some(waker) = &slots[source] {
                    waker.wake();
                    expected_wakes += 1;
                }
            }
            2 => drop(slots[source].take()),
            _ => {
                if creator {
                    unsafe { release(descriptor.context) };
                    creator = false;
                }
            }
        }
        let owners = usize::from(slots[0].is_some())
            + usize::from(slots[1].is_some())
            + usize::from(creator);
        assert_eq!(
            probe.refs.load(std::sync::atomic::Ordering::SeqCst),
            owners,
            "protocol: waker ownership accounting disagrees"
        );
        assert_eq!(
            probe.wakes.load(std::sync::atomic::Ordering::SeqCst),
            expected_wakes,
            "protocol: readiness callback count changed"
        );
    }
    drop(slots);
    if creator {
        unsafe { release(descriptor.context) };
    }
    assert_eq!(
        probe.refs.load(std::sync::atomic::Ordering::SeqCst),
        0,
        "protocol: retained target leaked"
    );
}

#[cfg(feature = "cancellation")]
#[kani::proof]
fn core_cancellation_preserves_the_first_nonzero_reason() {
    use crate::cancel_state::request;
    use crate::cancel_state::HewCancellationState;
    use crate::runtime_sync::AtomicI32;
    use std::sync::atomic::Ordering;
    let old_state: i32 = kani::any();
    let old_reason: i32 = kani::any();
    let first: i32 = kani::any();
    let second: i32 = kani::any();
    let state = AtomicI32::new(old_state);
    let reason = AtomicI32::new(old_reason);
    let won = request(&state, &reason, first);
    let expected_reason = if old_reason != 0 {
        old_reason
    } else if first == 0 {
        1
    } else {
        first
    };
    let active = HewCancellationState::Active as i32;
    assert_eq!(
        won,
        old_state == active,
        "protocol: cancellation publication admitted the wrong owner"
    );
    assert_eq!(
        reason.load(Ordering::Acquire),
        expected_reason,
        "protocol: winning cancellation reason was replaced"
    );
    assert!(
        !request(&state, &reason, second),
        "protocol: cancellation was published twice"
    );
    assert_eq!(
        reason.load(Ordering::Acquire),
        expected_reason,
        "protocol: later requester replaced the cancellation reason"
    );
    assert_eq!(
        state.load(Ordering::Acquire),
        if old_state == active {
            HewCancellationState::CancelRequested as i32
        } else {
            old_state
        },
        "protocol: cancellation reversed an existing state"
    );
}

#[cfg(feature = "await")]
#[kani::proof]
fn core_await_settlement_authorizes_cleanup_once() {
    use crate::await_state::{cancellation_status, settle, AwaitCancelStatus};
    use crate::runtime_sync::AtomicI32;
    use std::sync::atomic::Ordering;
    let previous: i32 = kani::any();
    let raw_cancel: i32 = kani::any();
    let complete: bool = kani::any();
    let wake_actor: bool = kani::any();
    let pending = AwaitCancelStatus::Pending as i32;
    let state = AtomicI32::new(previous);
    let status = if complete {
        AwaitCancelStatus::Completed
    } else {
        cancellation_status(raw_cancel)
    };
    // A cancellation input names a timeout by the timed-out status itself.
    let expected = if complete {
        AwaitCancelStatus::Completed
    } else if raw_cancel == AwaitCancelStatus::TimedOut as i32 {
        AwaitCancelStatus::TimedOut
    } else {
        AwaitCancelStatus::Cancelled
    } as i32;
    assert_eq!(
        status as i32, expected,
        "protocol: cancellation input selected an invalid terminal outcome"
    );
    let result = settle(&state, status, wake_actor);
    assert_eq!(
        result.is_some(),
        previous == pending,
        "protocol: await admitted a second terminal owner"
    );
    if let Some(effects) = result {
        assert_eq!(
            effects.cleanup, !complete,
            "protocol: await selected the wrong cleanup policy"
        );
        assert_eq!(
            effects.wake,
            !complete && wake_actor,
            "protocol: await selected the wrong wake policy"
        );
    }
    assert_eq!(
        state.load(Ordering::Acquire),
        if previous == pending {
            expected
        } else {
            previous
        },
        "protocol: losing settlement changed the terminal outcome"
    );
    assert!(
        settle(&state, cancellation_status(kani::any()), true).is_none(),
        "protocol: await authorized cleanup twice"
    );
}
#[cfg(feature = "timer")]
unsafe extern "C" fn timer_count(data: *mut c_void) {
    let count = &*data.cast::<Cell<usize>>();
    count.set(count.get() + 1);
}

#[cfg(feature = "timer")]
#[kani::stub(core::panicking::panic_fmt, unexpected_panic)]
#[kani::proof]
#[kani::unwind(4)]
fn core_timer_removal_preserves_sibling_links() {
    use crate::timer_kernel::*;
    let target: usize = kani::any();
    let wrong_generation: u64 = kani::any();
    kani::assume(target < 3 && wrong_generation != target as u64 + 1);
    let payloads = [Cell::new(0usize), Cell::new(0usize), Cell::new(0usize)];
    let mut nodes = [std::ptr::null_mut(); 3];
    let mut head = std::ptr::null_mut();
    let mut live = Live::default();
    for i in 0..3 {
        let node = Box::into_raw(Box::new(HewTimerEntry::new(
            crate::timer_deadline::Deadline::from_millis(1),
            i as u64 + 1,
            Some(timer_count),
            std::ptr::from_ref(&payloads[i]).cast_mut().cast(),
        )));
        nodes[i] = node;
        live.insert(node as usize, node);
        prepend(&mut head, node, Bucket::Overflow);
    }
    assert!(
        remove_entry_from_list(|_| &mut head, &mut live, nodes[target], wrong_generation).is_none(),
        "protocol: stale timer generation claimed a live payload"
    );
    assert_eq!(
        remove_entry_from_list(|_| &mut head, &mut live, nodes[target], target as u64 + 1),
        Some(std::ptr::from_ref(&payloads[target]).cast_mut().cast()),
        "protocol: timer removal transferred the wrong payload"
    );
    assert!(
        remove_entry_from_list(|_| &mut head, &mut live, nodes[target], target as u64 + 1)
            .is_none(),
        "protocol: timer payload was removed twice"
    );
    for i in (0..3).rev() {
        if i != target {
            assert_eq!(
                head, nodes[i],
                "protocol: timer removal corrupted a sibling link"
            );
            head = unsafe { (*head).next_entry() };
            unsafe {
                drop(Box::from_raw(nodes[i]));
            }
        }
    }
    assert!(
        head.is_null(),
        "protocol: timer removal retained a dangling list link"
    );
}

#[cfg(feature = "timer")]
#[kani::stub(core::panicking::panic_fmt, unexpected_panic)]
#[kani::proof]
#[kani::unwind(2)]
fn core_timer_removal_and_collection_have_one_payload_owner() {
    use crate::timer_kernel::*;
    let deadline: u64 = kani::any();
    let now: u64 = kani::any();
    let fraction: u32 = kani::any();
    let now_fraction: u32 = kani::any();
    kani::assume(fraction < 1_000_000 && now_fraction < 1_000_000);
    let generation: u64 = kani::any();
    kani::assume(generation != 0);
    let remove_first: bool = kani::any();
    let count = Cell::new(0usize);
    let data = std::ptr::from_ref(&count).cast_mut().cast();
    let node = Box::into_raw(Box::new(HewTimerEntry::new(
        crate::timer_deadline::Deadline {
            millis: deadline,
            fraction_ns: fraction,
        },
        generation,
        Some(timer_count),
        data,
    )));
    let mut live = Live::default();
    live.insert(node as usize, node);
    let mut head = node;
    let mut removed = if remove_first {
        remove_entry_from_list(|_| &mut head, &mut live, node, generation)
    } else {
        None
    };
    let mut collected = Vec::new();
    collect_expired_entries_at(
        &mut head,
        crate::timer_deadline::Deadline {
            millis: now,
            fraction_ns: now_fraction,
        },
        &mut collected,
        &mut live,
    );
    let after_collection = remove_entry_from_list(|_| &mut head, &mut live, node, generation);
    if removed.is_none() {
        removed = after_collection;
    } else {
        assert!(
            after_collection.is_none(),
            "protocol: timer removal claimed a payload twice"
        );
    }
    let fired = fire_expired_entries(collected);
    assert_eq!(
        fired,
        i32::from(
            !remove_first && (deadline < now || (deadline == now && fraction <= now_fraction))
        ),
        "protocol: timer fired early or after removal"
    );
    assert_eq!(
        count.get() + usize::from(removed.is_some()),
        1,
        "protocol: removal and collection lost or duplicated payload ownership"
    );
    assert!(head.is_null(), "protocol: terminal timer stayed linked");
}

fn unexpected_panic(_: std::fmt::Arguments<'_>) -> ! {
    assert!(false, "protocol: unexpected runtime panic");
    kani::assume(false);
    loop {}
}

#[cfg(feature = "supervisor")]
#[kani::proof]
fn supervisor_pin_count_cannot_wrap_or_reopen_closed_admission() {
    let state: usize = kani::any();
    let expected = if (state as u128) < (1u128 << (usize::BITS - 1)) - 1 {
        Some(state + 1)
    } else {
        None
    };
    assert_eq!(
        crate::pin_state::next_pin(state),
        expected,
        "lifecycle: pin overflow or closed admission"
    );
}

// hew_read_slot_new initializes await_cancel to null. This scenario never
// calls hew_read_slot_set_await_cancel. Prove both edges unreachable without
// pulling the cancellation tree's thread-local cleanup into Kani.
#[cfg(feature = "read_slot")]
unsafe extern "C" fn unexpected_complete(_: *mut crate::await_cancel::HewAwaitCancel) -> i32 {
    panic!("lifecycle: completed an unattached await")
}

#[cfg(feature = "read_slot")]
unsafe extern "C" fn unexpected_free(_: *mut crate::await_cancel::HewAwaitCancel) {
    panic!("lifecycle: freed an unattached await")
}

#[cfg(feature = "read_slot")]
#[kani::proof]
#[kani::unwind(3)]
#[kani::stub(core::panicking::panic_fmt, unexpected_panic)]
#[kani::stub(crate::await_cancel::hew_await_cancel_complete, unexpected_complete)]
#[kani::stub(crate::await_cancel::hew_await_cancel_free, unexpected_free)]
fn read_slot_teardown_preserves_terminal_status_and_retained_lifetime() {
    use crate::read_slot::*;
    let cancel_first: bool = kani::any();
    let raw_reason: i32 = kani::any();
    // A deposit publishes any status but the one that means no deposit.
    let status: ReadStatus = kani::any();
    kani::assume(status != ReadStatus::Pending);
    // A cancellation reason names a timeout by the await timed-out code.
    let cancelled = if raw_reason == crate::await_state::AwaitCancelStatus::TimedOut as i32 {
        ReadStatus::TimedOut
    } else {
        ReadStatus::Cancelled
    } as i32;
    unsafe {
        let slot = hew_read_slot_new();
        read_slot_retain(slot); // queued registration's independent lifetime
        if cancel_first {
            hew_read_slot_cancel_cleanup(slot.cast(), raw_reason);
        }
        let notified = read_slot_deposit_status(slot, status);
        assert_eq!(
            notified, !cancel_first,
            "lifecycle: slot woke cancelled work or lost readiness"
        );
        hew_read_slot_cancel_cleanup(slot.cast(), raw_reason);
        hew_read_slot_free(slot); // creator gone; registration still owns slot
        assert_eq!(
            hew_read_slot_status(slot),
            if cancel_first {
                cancelled
            } else {
                status as i32
            },
            "lifecycle: read-slot terminal outcome was replaced"
        );
        assert!(
            !read_slot_deposit_status(slot, ReadStatus::Eof),
            "lifecycle: read-slot readiness published twice"
        );
        assert!(
            hew_read_slot_take(slot).ptr.is_null(),
            "lifecycle: readiness slot fabricated a payload"
        );
        hew_read_slot_free(slot);
    }
}

#[cfg(feature = "managed_budget")]
#[kani::proof]
fn managed_quota_counts_all_live_and_reserved_bytes_without_overflow() {
    let live: u64 = kani::any();
    let reserved: u64 = kani::any();
    let bytes: u64 = kani::any();
    let limit: Option<u64> = kani::any();
    let total = u128::from(live) + u128::from(reserved) + u128::from(bytes);
    let expected = bytes == 0
        || total <= u128::from(u64::MAX) && limit.is_none_or(|cap| total <= u128::from(cap));
    assert_eq!(
        crate::budget_limit::admits(live, reserved, bytes, limit),
        expected,
        "lifecycle: managed quota overflowed or ignored an outstanding reservation"
    );
}
