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

#[cfg(feature = "timer")]
#[kani::stub(core::panicking::panic_fmt, unexpected_panic)]
#[kani::proof]
#[kani::unwind(3)]
fn core_timer_index_radix_three_keys_branching() {
    use crate::timer_kernel::RadixIndex;
    // Every order of three distinct keys below eight, removing any one of them:
    // a split above an existing branch, a descent below it, and a collapse at
    // the root or beneath it. One symbolic query checks every live and absent
    // key below eight.
    let b0: u8 = kani::any();
    let b1: u8 = kani::any();
    let b2: u8 = kani::any();
    let q_before: u8 = kani::any();
    let q_after: u8 = kani::any();
    kani::assume(b0 < 8 && b1 < 8 && b2 < 8 && q_before < 8 && q_after < 8);
    kani::assume(b0 != b1 && b1 != b2 && b0 != b2);
    let k0 = usize::from(b0);
    let k1 = usize::from(b1);
    let k2 = usize::from(b2);

    let mut index = RadixIndex::new();
    index.insert(k0, 1u8);
    index.insert(k1, 2u8);
    index.insert(k2, 3u8);
    let expected_before = if q_before == b0 {
        Some(&1)
    } else if q_before == b1 {
        Some(&2)
    } else if q_before == b2 {
        Some(&3)
    } else {
        None
    };
    assert_eq!(
        index.get(usize::from(q_before)),
        expected_before,
        "protocol: radix lookup disagreed with inserted entries"
    );

    let keys = [k0, k1, k2];
    let vals = [1u8, 2u8, 3u8];
    let target: usize = kani::any();
    kani::assume(target < 3);
    assert_eq!(
        index.remove(keys[target]),
        Some(vals[target]),
        "protocol: radix remove returned wrong value"
    );
    let expected_after = if usize::from(q_after) == keys[target] {
        None
    } else if q_after == b0 {
        Some(&1)
    } else if q_after == b1 {
        Some(&2)
    } else if q_after == b2 {
        Some(&3)
    } else {
        None
    };
    assert_eq!(
        index.get(usize::from(q_after)),
        expected_after,
        "protocol: radix removal lost a sibling or left the removed key"
    );
    // Dropping `index` frees the one branch its two entries share.
}

#[cfg(feature = "timer")]
#[kani::stub(core::panicking::panic_fmt, unexpected_panic)]
#[kani::proof]
#[kani::unwind(3)]
fn core_timer_index_radix_two_keys_full_width() {
    use crate::timer_kernel::RadixIndex;
    let k0: usize = kani::any();
    let k1: usize = kani::any();
    let missing: usize = kani::any();
    kani::assume(k0 != k1 && missing != k0 && missing != k1);

    let mut index = RadixIndex::new();
    index.insert(k0, 1u8);
    index.insert(k1, 2u8);
    assert_eq!(
        index.get(k0),
        Some(&1),
        "protocol: radix lost first full-width key"
    );
    assert_eq!(
        index.get(k1),
        Some(&2),
        "protocol: radix lost second full-width key"
    );
    assert_eq!(
        index.get(missing),
        None,
        "protocol: radix matched an absent full-width key"
    );

    let remove_first: bool = kani::any();
    let (removed_key, removed_val, kept_key, kept_val) = if remove_first {
        (k0, 1u8, k1, 2u8)
    } else {
        (k1, 2u8, k0, 1u8)
    };
    assert_eq!(
        index.remove(missing),
        None,
        "protocol: radix removed an absent key"
    );
    assert_eq!(
        index.remove(removed_key),
        Some(removed_val),
        "protocol: radix removed wrong value"
    );
    assert_eq!(
        index.remove(removed_key),
        None,
        "protocol: radix removed the same key twice"
    );
    assert_eq!(
        index.get(kept_key),
        Some(&kept_val),
        "protocol: radix removal lost surviving sibling"
    );
    assert_eq!(
        index.remove(kept_key),
        Some(kept_val),
        "protocol: radix failed to drain surviving key"
    );
    assert!(index.is_empty(), "protocol: drained radix is not empty");
}

/// Three keys of any width: every depth and spacing of two branches, with the
/// second key's removal collapsing whichever branch holds it.
#[cfg(feature = "timer")]
#[kani::stub(core::panicking::panic_fmt, unexpected_panic)]
#[kani::proof]
#[kani::unwind(4)]
fn core_timer_index_radix_three_keys_full_width() {
    use crate::timer_kernel::RadixIndex;
    let k: [usize; 3] = kani::any();
    let query: usize = kani::any();
    kani::assume(k[0] != k[1] && k[0] != k[2] && k[1] != k[2]);
    let mut index = RadixIndex::new();
    index.insert(k[0], 1u8);
    index.insert(k[1], 2);
    index.insert(k[2], 3);
    let holds = |key: usize| {
        if key == k[0] {
            Some(1)
        } else if key == k[1] {
            Some(2)
        } else if key == k[2] {
            Some(3)
        } else {
            None
        }
    };
    assert_eq!(
        index.get(query).copied(),
        holds(query),
        "protocol: radix lookup disagreed with three full-width entries"
    );
    assert_eq!(
        index.remove(k[1]),
        Some(2),
        "protocol: radix removed the wrong full-width entry"
    );
    assert_eq!(
        index.get(query).copied(),
        holds(query).filter(|_| query != k[1]),
        "protocol: full-width removal lost a sibling or left the removed key"
    );
    kani::cover!(
        k[0] ^ k[1] == 1 && (k[0] ^ k[2]) >> (usize::BITS - 1) == 1,
        "timer cover: branches at the lowest and highest bits"
    );
}

/// Registering a live key again panics, for any key and either position in a
/// tree of one or two entries. `should_panic` alone accepts one panicking path,
/// so a return from the second insert fails as the null read it leads to.
#[cfg(feature = "timer")]
#[kani::proof]
#[kani::should_panic]
#[kani::unwind(3)]
fn core_timer_index_radix_duplicate_key_panics() {
    use crate::timer_kernel::RadixIndex;
    let k0: usize = kani::any();
    let k1: usize = kani::any();
    let mut index = RadixIndex::new();
    index.insert(k0, 1u8);
    let mut twin = k0;
    if kani::any() {
        kani::assume(k0 != k1);
        index.insert(k1, 2);
        if kani::any() {
            twin = k1;
        }
    }
    index.insert(twin, 3);
    unsafe { std::ptr::null::<u8>().read_volatile() };
}

#[cfg(feature = "timer")]
fn three_bit_key() -> usize {
    let key: u8 = kani::any();
    kani::assume(key < 8);
    usize::from(key)
}

/// Four live keys reach what three cannot: an insert that descends past two
/// branches, and a Drop with a branch under both children of the root.
#[cfg(feature = "timer")]
#[kani::stub(core::panicking::panic_fmt, unexpected_panic)]
#[kani::proof]
#[kani::unwind(5)]
fn core_timer_index_radix_four_keys_nested_drop() {
    use crate::timer_kernel::RadixIndex;
    let k = [
        three_bit_key(),
        three_bit_key(),
        three_bit_key(),
        three_bit_key(),
    ];
    kani::assume(k[0] != k[1] && k[0] != k[2] && k[0] != k[3]);
    kani::assume(k[1] != k[2] && k[1] != k[3] && k[2] != k[3]);
    let query = three_bit_key();
    let mut index = RadixIndex::new();
    index.insert(k[0], 1u8);
    index.insert(k[1], 2);
    index.insert(k[2], 3);
    index.insert(k[3], 4);
    let expected = if query == k[0] {
        Some(1)
    } else if query == k[1] {
        Some(2)
    } else if query == k[2] {
        Some(3)
    } else if query == k[3] {
        Some(4)
    } else {
        None
    };
    assert_eq!(
        index.get(query).copied(),
        expected,
        "protocol: radix lookup disagreed with four inserted entries"
    );
    assert_eq!(
        index.get_mut(query).copied(),
        expected,
        "protocol: radix mutable lookup disagreed with lookup"
    );
    kani::cover!(
        k[0] == 0 && k[1] == 1 && k[2] == 4 && k[3] == 5,
        "timer cover: branch under both children"
    );
    kani::cover!(
        k[0] == 0 && k[1] == 4 && k[2] == 1 && k[3] == 2,
        "timer cover: split between two branches"
    );
}

#[cfg(feature = "timer")]
#[kani::stub(core::panicking::panic_fmt, unexpected_panic)]
#[kani::proof]
#[kani::unwind(8)]
fn core_timer_index_radix_visits_each_entry_in_key_order() {
    use crate::timer_kernel::RadixIndex;
    let k = [three_bit_key(), three_bit_key(), three_bit_key()];
    kani::assume(k[0] != k[1] && k[0] != k[2] && k[1] != k[2]);
    let mut index = RadixIndex::new();
    index.insert(k[0], 1u8);
    index.insert(k[1], 2);
    index.insert(k[2], 3);
    let mut visits = 0u8;
    let mut last = None;
    index.visit(&mut |key, value| {
        assert!(
            key == k[usize::from(*value) - 1] && last.is_none_or(|last| last < key),
            "protocol: radix visit repeated, reordered or mislabelled an entry"
        );
        last = Some(key);
        visits += 1;
    });
    assert_eq!(visits, 3, "protocol: radix visit lost an entry");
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

#[cfg(feature = "read_slot")]
#[kani::proof]
#[kani::unwind(3)]
#[kani::stub(core::panicking::panic_fmt, unexpected_panic)]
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
