//! What a walk reads from the production wait slot: one registration's
//! targets and whether a report may fault it, and never a wait that has not
//! pended; and what a report finds there: that registration's waker, which its
//! end releases. The slot's own Loom models cover its wake and claim races and
//! the cycles walks find.
//!
//! The continuation that owns a slot registers, arms and confirms its waits.
//! Another continuation of the turn can end one while the owner registers the
//! next; walks and wakes run on other threads.

mod sync {
    pub(super) use loom::hint::spin_loop;
    pub(super) use loom::sync::atomic::{fence, AtomicU64, AtomicU8, AtomicUsize, Ordering};
    pub(super) use loom::sync::Mutex;
}

/// The waker a registration keeps for a report to resume its operation.
#[derive(Clone, Debug)]
struct OwnedWaker;

#[path = "../../../runtime/hew-runtime/src/actor_native_wait_graph_slot.rs"]
#[allow(dead_code, reason = "the models drive a subset of the slot")]
mod slot;

use crate::lifetime::live_actors::ActorIncarnation;
use crate::lifetime::local_handles::HewLocalPidId;
use loom::sync::Arc;
use slot::{PendingNode, WaitSlot};

/// One wait a continuation registers.
#[derive(Clone, Copy)]
struct Wait {
    targets: &'static [u64],
    /// Its operation finishes mandatory cleanup, which no report may fault.
    shielded: bool,
    /// It keeps a waker for a report to resume it.
    woken: bool,
}

const ASK: Wait = Wait {
    targets: &[10],
    shielded: false,
    woken: false,
};
/// A `select` over several actors.
const SELECT: Wait = Wait {
    targets: &[20, 21, 22],
    shielded: false,
    woken: false,
};
/// Cleanup waiting on two actors, which a report may not fault.
const CLEANUP: Wait = Wait {
    targets: &[30, 31],
    shielded: true,
    woken: false,
};
/// An ask a report resumes, as in a turn that also runs tasks.
const RESUMED: Wait = Wait {
    targets: &[40],
    shielded: false,
    woken: true,
};
/// A wait on the turn's own tasks alone.
const TASKS: Wait = Wait {
    targets: &[],
    shielded: false,
    woken: true,
};

static WAKER: OwnedWaker = OwnedWaker;

/// An id and token that agree, so a torn pair of them equals no actor.
fn target(id: &u64) -> ActorIncarnation {
    ActorIncarnation::from_parts(*id, HewLocalPidId::for_actor_address(*id))
}

impl Wait {
    fn install(self, slot: &WaitSlot) -> u64 {
        let targets: Vec<_> = self.targets.iter().map(target).collect();
        slot.install(&slot::Wait {
            primary: targets.first().copied(),
            extra: targets.get(1..).unwrap_or_default(),
            waker: self.woken.then_some(&WAKER),
            shielded: self.shielded,
        })
    }

    fn pend(self, slot: &WaitSlot) -> u64 {
        let seq = self.install(slot);
        slot.prepare(seq);
        assert!(slot.try_mark_pending(seq));
        seq
    }

    /// A walk that read this registration saw all of it.
    fn assert_whole(self, node: &PendingNode) {
        let expected: Vec<_> = self.targets.iter().map(target).collect();
        assert_eq!(node.targets(), expected, "torn targets");
        assert_eq!(
            node.can_fault(),
            !self.targets.is_empty() && !self.shielded,
            "torn flags"
        );
    }

    /// A report on this registration, read once its owner is quiet, finds its
    /// waker.
    fn assert_reachable(self, slot: &WaitSlot, node: &PendingNode) {
        assert_eq!(
            slot.waker(node).is_some(),
            self.woken,
            "a report found another registration's waker"
        );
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
        let slot = Arc::new(WaitSlot::default());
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
        after.assert_reachable(&slot, &node);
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
fn loom_cleanup_replacing_a_select_is_read_whole() {
    replacement_is_read_whole(SELECT, CLEANUP);
}

#[test]
fn loom_ask_replacing_cleanup_is_read_whole() {
    replacement_is_read_whole(CLEANUP, ASK);
}

#[test]
fn loom_resumed_ask_replacing_a_select_is_read_whole() {
    replacement_is_read_whole(SELECT, RESUMED);
}

#[test]
fn loom_wait_on_tasks_replacing_an_ask_is_read_whole() {
    replacement_is_read_whole(ASK, TASKS);
}

/// A registration is not pending until its owner confirms it, even when it
/// replaces one that was.
#[test]
fn loom_unconfirmed_registration_is_never_read_as_pending() {
    model(|| {
        let slot = Arc::new(WaitSlot::default());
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

/// A wait on no actor, such as one on the turn's own tasks, is no step of a
/// cycle a report may fault.
#[test]
fn loom_wait_on_tasks_alone_cannot_fault() {
    model(|| {
        let slot = WaitSlot::default();
        TASKS.pend(&slot);
        let node = slot.snapshot_if_pending().expect("pending");
        TASKS.assert_whole(&node);
        assert!(!node.can_fault(), "a wait on no actor can fault");
    });
}

/// A walk that reads a slot while its owner ends `wait` sees all of it or
/// nothing, and nothing afterwards; the end releases its waker, and the wait
/// never pends again.
fn ended_wait_is_read_whole_or_not_at_all(wait: Wait) {
    model(move || {
        let slot = Arc::new(WaitSlot::default());
        let seq = wait.pend(&slot);
        let owner = slot.clone();
        let end = loom::thread::spawn(move || owner.retire(seq));
        let read = slot.snapshot_if_pending();
        assert!(end.join().unwrap(), "a pending wait ended as not pending");
        if let Some(node) = &read {
            assert_eq!(node.seq, seq);
            wait.assert_whole(node);
            assert!(slot.waker(node).is_none(), "an ended wait kept its waker");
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

#[test]
fn loom_ended_select_is_read_whole_or_not_at_all() {
    ended_wait_is_read_whole_or_not_at_all(SELECT);
}

#[test]
fn loom_ended_resumed_ask_is_read_whole_or_not_at_all() {
    ended_wait_is_read_whole_or_not_at_all(RESUMED);
}

#[test]
fn loom_ended_ask_is_read_whole_or_not_at_all() {
    ended_wait_is_read_whole_or_not_at_all(ASK);
}

/// Another continuation of the turn, such as a task a generator moved to, ends
/// a woken registration while the owner pends `after`: the end withdraws
/// nothing of `after` and releases the ended wait's waker.
fn end_from_another_continuation_spares(after: Wait) {
    model(move || {
        let slot = Arc::new(WaitSlot::default());
        let first = RESUMED.pend(&slot);
        let ended = slot.snapshot_if_pending().expect("pending");
        assert!(slot.disarm(), "a pending wait was not woken");
        let other = slot.clone();
        let end = loom::thread::spawn(move || other.retire(first));
        // A wake that withdraws an armed wait makes its operation poll again.
        let second = loop {
            let seq = after.install(&slot);
            slot.prepare(seq);
            if slot.try_mark_pending(seq) {
                break seq;
            }
        };
        assert!(!end.join().unwrap(), "a woken wait ended as pending");
        let node = slot
            .snapshot_if_pending()
            .expect("an end withdrew the next wait");
        assert_eq!(node.seq, second);
        after.assert_whole(&node);
        after.assert_reachable(&slot, &node);
        assert!(slot.waker(&ended).is_none(), "an ended wait kept its waker");
    });
}

#[test]
fn loom_end_from_another_continuation_spares_an_ask() {
    end_from_another_continuation_spares(ASK);
}

#[test]
fn loom_end_from_another_continuation_spares_a_resumed_ask() {
    end_from_another_continuation_spares(RESUMED);
}

/// Each arming confirms at most one pending period, and a wake or a cycle
/// claim ends it.
#[test]
fn loom_wait_pends_once_per_arming() {
    model(|| {
        let slot = WaitSlot::default();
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
        let slot = WaitSlot::default();
        let first = SELECT.pend(&slot);
        let second = CLEANUP.install(&slot);
        slot.prepare(second);
        assert!(!slot.try_mark_pending(first), "a replaced wait pended");
        assert!(
            slot.try_mark_pending(second),
            "a replaced wait disarmed another"
        );
        let node = slot.snapshot_if_pending().expect("pending");
        slot.prepare(first);
        assert!(!slot.try_mark_pending(first), "a replaced wait pended");
        assert!(!slot.retire(first), "a replaced wait ended as pending");
        assert!(slot.pending_since(&node), "a replaced wait ended another");
        let node = slot.snapshot_if_pending().expect("pending");
        assert_eq!(node.seq, second);
        CLEANUP.assert_whole(&node);
    });
}

/// The end of a wait revives neither it nor the one it replaced, and leaves the
/// slot to the next, whether or not it kept more than one target.
#[test]
fn loom_ended_wait_is_never_revived() {
    model(|| {
        let slot = WaitSlot::default();
        // The first is replaced; the others end, with and without extras.
        let mut ended = vec![ASK.pend(&slot)];
        for wait in [SELECT, ASK] {
            let seq = wait.pend(&slot);
            assert!(slot.retire(seq));
            ended.push(seq);
            for &seq in &ended {
                slot.prepare(seq);
                assert!(!slot.try_mark_pending(seq), "an ended wait pended again");
            }
        }
        let fourth = CLEANUP.pend(&slot);
        let node = slot.snapshot_if_pending().expect("pending");
        CLEANUP.assert_whole(&node);
        for &seq in &ended {
            slot.prepare(seq);
            assert!(!slot.try_mark_pending(seq), "an ended wait pended again");
            assert!(!slot.retire(seq), "an ended wait ended again");
        }
        assert_eq!(node.seq, fourth);
        assert!(slot.pending_since(&node), "an ended wait ended another");
    });
}

/// Two actors closing a cycle at once: at least one's walk reads the other's
/// registration. The slot's own model covers the pending read alone.
#[test]
fn loom_concurrent_cycle_is_walked_by_one_member() {
    model(|| {
        let slots = Arc::new([WaitSlot::default(), WaitSlot::default()]);
        let confirm = |slots: &[WaitSlot; 2], own: usize, seq| {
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
