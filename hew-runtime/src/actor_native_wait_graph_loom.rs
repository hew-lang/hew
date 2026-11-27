//! Loom models of the wait slot, compiled from the production slot source
//! against Loom's atomics.

mod sync {
    pub(super) use loom::hint::spin_loop;
    pub(super) use loom::sync::atomic::{fence, AtomicU64, AtomicU8, Ordering};
    pub(super) use loom::sync::Mutex;
}

#[path = "actor_native_wait_graph_slot.rs"]
#[allow(dead_code, reason = "the models drive a subset of the slot")]
#[expect(
    clippy::duplicate_mod,
    reason = "the models compile the production slot again against Loom's atomics"
)]
mod slot;

use crate::lifetime::live_actors::ActorIncarnation;
use loom::sync::atomic::{AtomicBool, Ordering};
use loom::sync::Arc;
use slot::ActorWaitSlot;

fn target(id: u64) -> ActorIncarnation {
    ActorIncarnation::from_parts(id, id + 1)
}

/// A slot registered on `on` and armed, ready for its pending poll.
fn armed(on: ActorIncarnation) -> (ActorWaitSlot, u64) {
    let slot = ActorWaitSlot::default();
    let seq = slot.install(Some(on), &[], false);
    slot.prepare(seq);
    (slot, seq)
}

fn model(body: impl Fn() + Sync + Send + 'static) {
    let mut builder = loom::model::Builder::new();
    builder.preemption_bound = Some(3);
    builder.check(body);
}

/// Two actors closing a cycle at once: at least one sees the other pending.
#[test]
fn loom_concurrent_cycle_is_seen_by_one_member() {
    model(|| {
        let (a, a_seq) = armed(target(20));
        let (b, b_seq) = armed(target(10));
        let (a, b) = (Arc::new(a), Arc::new(b));
        let (a2, b2) = (a.clone(), b.clone());
        let other = loom::thread::spawn(move || {
            assert!(b2.try_mark_pending(b_seq));
            a2.is_pending()
        });
        assert!(a.try_mark_pending(a_seq));
        let a_saw_b = b.is_pending();
        let b_saw_a = other.join().unwrap();
        assert!(a_saw_b || b_saw_a, "both members missed the cycle");
    });
}

/// A wake that satisfies the predicate never leaves its wait pending.
#[test]
fn loom_wake_never_leaves_a_satisfied_wait_pending() {
    model(|| {
        let slot = ActorWaitSlot::default();
        let seq = slot.install(Some(target(10)), &[], false);
        let slot = Arc::new(slot);
        let ready = Arc::new(AtomicBool::new(false));
        let (waker_slot, waker_ready) = (slot.clone(), ready.clone());
        let waker = loom::thread::spawn(move || {
            waker_ready.store(true, Ordering::Release);
            waker_slot.disarm();
        });
        slot.prepare(seq);
        let pending = !ready.load(Ordering::Acquire) && slot.try_mark_pending(seq);
        waker.join().unwrap();
        assert!(
            !pending || !slot.is_pending(),
            "a satisfied wait stayed pending"
        );
    });
}

/// A walk that reads a slot while its owner registers a new wait sees one
/// registration's target or none, never a mix of two.
#[test]
fn loom_snapshot_never_reads_a_torn_registration() {
    model(|| {
        let (slot, first) = armed(target(10));
        assert!(slot.try_mark_pending(first));
        let slot = Arc::new(slot);
        let owner = slot.clone();
        let next = loom::thread::spawn(move || {
            let second = owner.install(Some(target(20)), &[], false);
            owner.prepare(second);
            assert!(owner.try_mark_pending(second));
            second
        });
        let read = slot.snapshot_if_pending();
        let second = next.join().unwrap();
        if let Some(node) = read {
            let expected = if node.seq == first {
                target(10)
            } else {
                assert_eq!(node.seq, second);
                target(20)
            };
            assert_eq!(node.primary_target, Some(expected), "torn registration");
        }
    });
}

/// A wake and re-pend between a walk's read and its validation refutes the
/// read, although the slot is pending again under the same registration.
#[test]
fn loom_re_pend_after_a_read_is_not_pending_throughout() {
    model(|| {
        let (slot, seq) = armed(target(10));
        assert!(slot.try_mark_pending(seq));
        let slot = Arc::new(slot);
        let read = Arc::new(AtomicBool::new(false));
        let (owner, owner_read) = (slot.clone(), read.clone());
        let repend = loom::thread::spawn(move || {
            while !owner_read.load(Ordering::Acquire) {
                loom::thread::yield_now();
            }
            assert!(owner.disarm());
            owner.prepare(seq);
            assert!(owner.try_mark_pending(seq));
        });
        let node = slot.snapshot_if_pending().expect("pending");
        read.store(true, Ordering::Release);
        repend.join().unwrap();
        assert!(slot.is_pending());
        assert!(!slot.pending_since(&node), "a re-pend hid the wake");
        assert!(!slot.claim_pending(&node), "a stale read claimed the wait");
    });
}

/// A cycle claim and a wake racing on one pending wait: exactly one wins.
#[test]
fn loom_claim_and_wake_have_one_winner() {
    model(|| {
        let (slot, seq) = armed(target(10));
        assert!(slot.try_mark_pending(seq));
        let node = slot.snapshot_if_pending().expect("pending");
        let slot = Arc::new(slot);
        let waker_slot = slot.clone();
        let waker = loom::thread::spawn(move || waker_slot.disarm());
        let claimed = slot.claim_pending(&node);
        let woke = waker.join().unwrap();
        assert!(claimed != woke, "claimed {claimed}, woke {woke}");
        assert!(!slot.is_pending());
    });
}
