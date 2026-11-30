//! What a walk reads from the production wait slot: one registration's
//! targets and blocking rule, and never a wait that has not pended. The slot's
//! own Loom models cover its wake and claim races.
//!
//! The actor's turn owns its slot, so registering, arming and confirming never
//! race each other; walks and wakes run on other threads.

mod sync {
    pub(super) use loom::hint::spin_loop;
    pub(super) use loom::sync::atomic::{fence, AtomicU64, AtomicU8, Ordering};
    pub(super) use loom::sync::Mutex;
}

#[path = "../../../hew-runtime/src/actor_native_wait_graph_slot.rs"]
mod slot;

use crate::lifetime::live_actors::ActorIncarnation;
use loom::sync::Arc;
use slot::ActorWaitSlot;

/// One wait an actor registers.
#[derive(Clone, Copy)]
struct Wait {
    targets: &'static [u64],
    external_progress: bool,
}

const ASK: Wait = Wait {
    targets: &[10],
    external_progress: false,
};
/// A `select` over several actors.
const SELECT: Wait = Wait {
    targets: &[20, 21, 22],
    external_progress: false,
};
/// A `select` a timer or another outside source can also complete.
const ESCAPING: Wait = Wait {
    targets: &[30, 31],
    external_progress: true,
};

fn target(id: &u64) -> ActorIncarnation {
    ActorIncarnation::from_id(*id)
}

impl Wait {
    fn install(self, slot: &ActorWaitSlot) -> u64 {
        let extra: Vec<_> = self.targets[1..].iter().map(target).collect();
        slot.install(
            self.targets.first().map(target),
            &extra,
            self.external_progress,
        )
    }

    fn pend(self, slot: &ActorWaitSlot) -> u64 {
        let seq = self.install(slot);
        slot.prepare(seq);
        assert!(slot.try_mark_pending(seq));
        seq
    }

    /// A walk that read this registration saw all of it.
    fn assert_whole(self, node: &slot::PendingNode) {
        let expected: Vec<_> = self.targets.iter().map(target).collect();
        let read: Vec<_> = node.targets().collect();
        assert_eq!(read, expected, "torn targets");
        assert_eq!(node.can_block, !self.external_progress, "torn flags");
    }
}

fn model(body: impl Fn() + Sync + Send + 'static) {
    let mut builder = loom::model::Builder::new();
    builder.preemption_bound = None;
    builder.check(body);
}

/// A walk that reads a slot while its owner replaces `before` with a pending
/// `after` sees all of one of them, or neither.
fn replacement_is_read_whole(before: Wait, after: Wait) {
    model(move || {
        let slot = Arc::new(ActorWaitSlot::default());
        let first = before.pend(&slot);
        let owner = slot.clone();
        let next = loom::thread::spawn(move || after.pend(&owner));
        let read = slot.snapshot_if_pending();
        let second = next.join().unwrap();
        if let Some(node) = read {
            if node.seq == first {
                before.assert_whole(&node);
            } else {
                assert_eq!(node.seq, second);
                after.assert_whole(&node);
            }
        }
        let node = slot.snapshot_if_pending().expect("pending");
        assert_eq!(node.seq, second);
        after.assert_whole(&node);
    });
}

#[test]
fn loom_select_replacing_an_ask_is_read_whole() {
    replacement_is_read_whole(ASK, SELECT);
}

#[test]
fn loom_ask_replacing_a_select_is_read_whole() {
    replacement_is_read_whole(SELECT, ASK);
}

#[test]
fn loom_escaping_select_replacing_a_select_is_read_whole() {
    replacement_is_read_whole(SELECT, ESCAPING);
}

#[test]
fn loom_ask_replacing_an_escaping_select_is_read_whole() {
    replacement_is_read_whole(ESCAPING, ASK);
}

/// A registration is not pending until its owner confirms it, even when it
/// replaces one that was.
#[test]
fn loom_unconfirmed_registration_is_never_read_as_pending() {
    model(|| {
        let slot = Arc::new(ActorWaitSlot::default());
        let first = ASK.pend(&slot);
        let owner = slot.clone();
        let next = loom::thread::spawn(move || {
            let second = SELECT.install(&owner);
            owner.prepare(second);
        });
        let read = slot.snapshot_if_pending();
        next.join().unwrap();
        if let Some(node) = read {
            assert_eq!(node.seq, first, "an unconfirmed registration was read");
            ASK.assert_whole(&node);
        }
        assert!(!slot.is_pending(), "an unconfirmed registration is pending");
        assert!(slot.snapshot_if_pending().is_none());
    });
}

/// Without a target there is nothing for a cycle to run through.
#[test]
fn loom_wait_without_a_target_cannot_block() {
    model(|| {
        let slot = ActorWaitSlot::default();
        let seq = slot.install(None, &[], false);
        slot.prepare(seq);
        assert!(slot.try_mark_pending(seq));
        let node = slot.snapshot_if_pending().expect("pending");
        assert_eq!(node.targets().count(), 0);
        assert!(!node.can_block, "a wait without a target blocks");
    });
}

/// A walk that reads a slot while its owner ends the wait sees all of it or
/// nothing, and nothing afterwards.
#[test]
fn loom_ended_wait_is_read_whole_or_not_at_all() {
    model(|| {
        let slot = Arc::new(ActorWaitSlot::default());
        let seq = SELECT.pend(&slot);
        let owner = slot.clone();
        let end = loom::thread::spawn(move || owner.clear_on_free(seq, true));
        let read = slot.snapshot_if_pending();
        end.join().unwrap();
        if let Some(node) = read {
            assert_eq!(node.seq, seq);
            SELECT.assert_whole(&node);
        }
        assert!(!slot.is_pending(), "an ended wait is pending");
        assert!(
            slot.snapshot_if_pending().is_none(),
            "an ended wait is read"
        );
        slot.prepare(seq);
        assert!(!slot.try_mark_pending(seq), "an ended wait pended again");
    });
}

/// Each arming confirms at most one pending period, and a wake or a cycle
/// claim ends it.
#[test]
fn loom_wait_pends_once_per_arming() {
    model(|| {
        let slot = ActorWaitSlot::default();
        let seq = ASK.pend(&slot);
        assert!(!slot.try_mark_pending(seq), "one arming confirmed twice");
        assert!(slot.disarm(), "a pending wait was not withdrawn");
        assert!(!slot.try_mark_pending(seq), "a woken wait pended unarmed");
        slot.prepare(seq);
        assert!(slot.try_mark_pending(seq), "an armed wait did not pend");
        let node = slot.snapshot_if_pending().expect("pending");
        assert!(slot.claim_pending(&node), "a pending wait was not claimed");
        assert!(!slot.is_pending(), "a claimed wait is pending");
        assert!(!slot.try_mark_pending(seq), "a claimed wait pended unarmed");
        slot.prepare(seq);
        assert!(slot.try_mark_pending(seq), "an armed wait did not pend");
    });
}

/// Operations on a replaced registration leave its successor pending.
#[test]
fn loom_replaced_registration_cannot_touch_its_successor() {
    model(|| {
        let slot = ActorWaitSlot::default();
        let first = SELECT.pend(&slot);
        let second = ESCAPING.install(&slot);
        slot.prepare(second);
        assert!(!slot.try_mark_pending(first), "a replaced wait pended");
        assert!(
            slot.try_mark_pending(second),
            "a replaced wait disarmed another"
        );
        let node = slot.snapshot_if_pending().expect("pending");
        slot.prepare(first);
        assert!(!slot.try_mark_pending(first), "a replaced wait pended");
        slot.clear_on_free(first, true);
        assert!(slot.pending_since(&node), "a replaced wait ended another");
        let node = slot.snapshot_if_pending().expect("pending");
        assert_eq!(node.seq, second);
        ESCAPING.assert_whole(&node);
    });
}

/// The end of a wait revives neither it nor the one it replaced, and leaves the
/// slot to the next.
#[test]
fn loom_ended_wait_is_never_revived() {
    model(|| {
        let slot = ActorWaitSlot::default();
        let first = ASK.pend(&slot);
        let second = SELECT.pend(&slot);
        slot.clear_on_free(second, true);
        for ended in [first, second] {
            slot.prepare(ended);
            assert!(!slot.try_mark_pending(ended), "an ended wait pended again");
        }
        let third = ESCAPING.pend(&slot);
        let node = slot.snapshot_if_pending().expect("pending");
        ESCAPING.assert_whole(&node);
        for ended in [first, second] {
            slot.prepare(ended);
            assert!(!slot.try_mark_pending(ended), "an ended wait pended again");
            slot.clear_on_free(ended, true);
        }
        assert_eq!(node.seq, third);
        assert!(slot.pending_since(&node), "an ended wait ended another");
    });
}

/// Two actors closing a cycle at once: at least one's walk reads the other's
/// registration. The slot's own model covers the pending read alone.
#[test]
fn loom_concurrent_cycle_is_walked_by_one_member() {
    model(|| {
        let slots = Arc::new([ActorWaitSlot::default(), ActorWaitSlot::default()]);
        let confirm = |slots: &[ActorWaitSlot; 2], own: usize, seq| {
            assert!(slots[own].try_mark_pending(seq));
            slots[1 - own].snapshot_if_pending().is_some()
        };
        let [first, second] = [0, 1].map(|n| {
            let seq = ASK.install(&slots[n]);
            slots[n].prepare(seq);
            seq
        });
        let others = slots.clone();
        let other = loom::thread::spawn(move || confirm(&others, 1, second));
        let walked = confirm(&slots, 0, first);
        assert!(
            other.join().unwrap() || walked,
            "both members missed the cycle"
        );
    });
}
