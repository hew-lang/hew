//! The outgoing wait slot each continuation of an actor turn carries.
//!
//! Foreign threads inspect or disarm a slot without a lock: an actor's own
//! slot under a `live_actors` pin, a task's through its retained record. The
//! slot names its atomics through the parent's `sync` module, so the Loom
//! models compile this same file against Loom's atomics.

use super::sync::{fence, spin_loop, AtomicU64, AtomicU8, AtomicUsize, Mutex, Ordering};
use super::OwnedWaker;
use crate::lifetime::live_actors::ActorIncarnation;
use crate::lifetime::local_handles::HewLocalPidId;
use std::sync::PoisonError;

/// The low bits of [`ActorWaitSlot::state`] hold the registration's mode,
/// zero while it is disarmed.
const MODE_MASK: u64 = 0b11;
const ARMED: u64 = 1;
const PENDING: u64 = 2;
/// Set with `PENDING` on a wait that a crash of its actor cuts short.
const CUT_BY_CRASH: u64 = 0b100;
/// The bits above both count entries into `PENDING`.
const EPOCH_ONE: u64 = CUT_BY_CRASH << 1;

const FLAG_HAS_EXTRA: u8 = 1 << 0;
const FLAG_SHIELDED: u8 = 1 << 1;

/// A wait as its continuation registers it.
#[derive(Clone, Copy, Debug, Default)]
pub(crate) struct Wait<'a> {
    /// The first actor it waits on. Without one it waits on tasks of its own
    /// turn alone.
    pub(crate) primary: Option<ActorIncarnation>,
    pub(crate) extra: &'a [ActorIncarnation],
    /// Resumes the operation itself, for a report that must reach it.
    pub(crate) waker: Option<&'a OwnedWaker>,
    /// The operation finishes mandatory cleanup, which no report may fault.
    pub(crate) shielded: bool,
}

/// What a registration carries beyond its first target.
#[derive(Debug, Default)]
struct Extra {
    seq: u64,
    targets: Box<[ActorIncarnation]>,
    waker: Option<OwnedWaker>,
}

/// One continuation's outgoing wait registration: the actors whose reply,
/// termination or mailbox admission it awaits. The default slot was never
/// installed and is disarmed.
#[derive(Debug, Default)]
pub(crate) struct WaitSlot {
    /// Monotonic seqlock/generation counter:
    /// - `0`: never installed.
    /// - Odd (`seq & 1 == 1`): an install or an end holds the slot. Another
    ///   continuation of the turn, such as a task a generator moved to, can
    ///   end a registration while the owner installs the next one.
    /// - Even (`seq >= 2`): published registration ID (or cleared generation).
    seq: AtomicU64,
    /// The mode, with a count of entries into `PENDING` above it. Bumping the
    /// count in the same RMW that enters `PENDING` lets one comparison of the
    /// whole word prove the slot stayed pending, which a disarm and re-pend
    /// under one registration would otherwise hide.
    state: AtomicU64,
    flags: AtomicU8,
    primary_actor_id: AtomicU64,
    primary_token: AtomicUsize,
    /// Cold part of a registration with two or more targets, or with the waker
    /// of a wait that only its own operation resumes. A single-target wait
    /// without a waker never locks or allocates this field; once allocated,
    /// it stays with the slot and a retired registration leaves it empty.
    extra: Mutex<Option<Box<Extra>>>,
}

/// One pending registration as a foreign walk read it.
#[derive(Clone, Debug)]
pub(crate) struct PendingNode {
    /// Registration this snapshot was read in.
    pub(crate) seq: u64,
    /// The state word it was pending in; equal later only if it stayed pending.
    state: u64,
    pub(crate) primary_target: Option<ActorIncarnation>,
    extra_targets: Box<[ActorIncarnation]>,
    shielded: bool,
}

impl PendingNode {
    /// Whether the wait is one on an actor that a report may fault.
    pub(crate) fn can_fault(&self) -> bool {
        self.primary_target.is_some() && !self.shielded
    }

    pub(crate) fn target(&self, index: usize) -> Option<ActorIncarnation> {
        match index.checked_sub(1) {
            None => self.primary_target,
            Some(extra) => self.extra_targets.get(extra).copied(),
        }
    }

    #[cfg(test)]
    pub(crate) fn targets(&self) -> Vec<ActorIncarnation> {
        (0..).map_while(|index| self.target(index)).collect()
    }
}

impl WaitSlot {
    /// Publish a new registration and return its sequence.
    #[inline]
    pub(crate) fn install(&self, wait: &Wait<'_>) -> u64 {
        self.disarm();

        let mut observed = self.seq.load(Ordering::Acquire);
        let odd = loop {
            if (observed & 1) != 0 {
                spin_loop();
                observed = self.seq.load(Ordering::Acquire);
                continue;
            }
            match self.seq.compare_exchange_weak(
                observed,
                observed + 1,
                Ordering::AcqRel,
                Ordering::Acquire,
            ) {
                Ok(_) => break observed + 1,
                Err(next) => observed = next,
            }
        };
        let reg_seq = odd + 1;
        // The disarm and the odd sequence must be visible before any field
        // store below. The CAS's release half orders only earlier writes, so
        // without this fence a weakly ordered core can publish a new field to a
        // walk that still finds the old state word after its copy, and accept a
        // torn target.
        fence(Ordering::Release);

        let has_extra = !wait.extra.is_empty() || wait.waker.is_some();
        let flags = if has_extra { FLAG_HAS_EXTRA } else { 0 }
            | if wait.shielded { FLAG_SHIELDED } else { 0 };
        let primary = wait.primary.unwrap_or(ActorIncarnation::NONE);
        self.primary_actor_id
            .store(primary.actor_id(), Ordering::Relaxed);
        self.primary_token
            .store(primary.token().as_usize(), Ordering::Relaxed);
        self.flags.store(flags, Ordering::Relaxed);

        if has_extra {
            let fresh = Extra {
                seq: reg_seq,
                targets: wait.extra.into(),
                waker: wait.waker.cloned(),
            };
            // The slot keeps its cold part once it has one, so a turn whose
            // waits each carry a waker allocates it only once.
            let mut extra = self.extra.lock().unwrap_or_else(PoisonError::into_inner);
            let replaced = if let Some(kept) = extra.as_deref_mut() {
                Some(std::mem::replace(kept, fresh))
            } else {
                *extra = Some(Box::new(fresh));
                None
            };
            drop(extra);
            // A waker's last reference can free its target: release it unlocked.
            drop(replaced);
        }

        self.seq.store(reg_seq, Ordering::Release);
        reg_seq
    }

    /// Publish a new registration and arm it immediately on the owning thread.
    #[inline]
    pub(crate) fn install_prepared(&self, wait: &Wait<'_>) -> u64 {
        let reg_seq = self.install(wait);
        self.arm_now();
        reg_seq
    }

    /// Withdraw the registration's armed or pending state; true when it was
    /// pending. The RMW synchronizes with `prepare`'s, so a predicate release
    /// store sequenced before the disarm happens-before the predicate check
    /// sequenced after `prepare`.
    #[inline]
    pub(crate) fn disarm(&self) -> bool {
        self.state.fetch_and(!MODE_MASK, Ordering::SeqCst) & MODE_MASK == PENDING
    }

    /// Arm `reg_seq` before its operation checks the predicate.
    #[inline]
    pub(crate) fn prepare(&self, reg_seq: u64) {
        if self.seq.load(Ordering::Acquire) != reg_seq {
            return;
        }
        self.arm_now();
    }

    #[inline]
    fn arm_now(&self) {
        let _ = self
            .state
            .fetch_update(Ordering::SeqCst, Ordering::SeqCst, |word| {
                Some((word & !MODE_MASK) | ARMED)
            });
    }

    /// Confirm an armed `reg_seq` as pending, beginning a new pending period;
    /// false when a wake disarmed it first. The transition and every
    /// [`Self::is_pending`] read are `SeqCst`, so two actors closing a cycle
    /// concurrently cannot both read the other's slot as not yet pending.
    #[inline]
    pub(crate) fn try_mark_pending(&self, reg_seq: u64) -> bool {
        self.try_mark_pending_as(reg_seq, false)
    }

    /// [`Self::try_mark_pending`], saying whether a crash of the actor cuts
    /// the wait short. See [`Self::withdraw_for_crash`].
    #[inline]
    pub(crate) fn try_mark_pending_as(&self, reg_seq: u64, cut_by_crash: bool) -> bool {
        if self.seq.load(Ordering::Acquire) != reg_seq {
            return false;
        }
        let mut word = self.state.load(Ordering::Acquire);
        loop {
            if word & MODE_MASK != ARMED {
                return false;
            }
            let cut = if cut_by_crash { CUT_BY_CRASH } else { 0 };
            let epoch = word & !(MODE_MASK | CUT_BY_CRASH);
            let pending = epoch.wrapping_add(EPOCH_ONE) | cut | PENDING;
            match self
                .state
                .compare_exchange(word, pending, Ordering::SeqCst, Ordering::Acquire)
            {
                Ok(_) => break,
                Err(next) => word = next,
            }
        }
        true
    }

    /// Withdraw a pending wait that a crash asked for by another thread cuts
    /// short. A wait of cleanup outlasts the crash, so it stays: nothing
    /// would poll it again to register it anew.
    pub(crate) fn withdraw_for_crash(&self) {
        let _ = self
            .state
            .fetch_update(Ordering::SeqCst, Ordering::SeqCst, |word| {
                (word & (MODE_MASK | CUT_BY_CRASH) == PENDING | CUT_BY_CRASH)
                    .then_some(word & !MODE_MASK)
            });
    }

    /// The continuation's own current registration.
    pub(crate) fn current(&self) -> u64 {
        self.seq.load(Ordering::Relaxed)
    }

    #[inline]
    pub(crate) fn is_pending(&self) -> bool {
        self.state.load(Ordering::SeqCst) & MODE_MASK == PENDING
    }

    /// Whether this slot has stayed pending since `node` was read from it.
    #[inline]
    pub(crate) fn pending_since(&self, node: &PendingNode) -> bool {
        self.state.load(Ordering::SeqCst) == node.state
    }

    /// Disarm the registration `node` read while it is still pending in the
    /// same period; false when a wake won.
    #[inline]
    pub(crate) fn claim_pending(&self, node: &PendingNode) -> bool {
        self.state
            .compare_exchange(
                node.state,
                node.state & !MODE_MASK,
                Ordering::SeqCst,
                Ordering::Acquire,
            )
            .is_ok()
    }

    /// Retire `reg_seq` unless a newer registration already replaced it; true
    /// when it was still pending.
    ///
    /// The end takes the odd sequence before it withdraws anything, so an end
    /// from another continuation of the turn either finishes before the
    /// owner's next install begins or finds `reg_seq` replaced, and never
    /// withdraws or reads the newer registration.
    #[inline]
    pub(crate) fn retire(&self, reg_seq: u64) -> bool {
        let current = self
            .seq
            .compare_exchange(reg_seq, reg_seq + 1, Ordering::AcqRel, Ordering::Acquire)
            .is_ok();
        let was_pending = current && self.disarm();
        let retired = if !current || self.flags.load(Ordering::Relaxed) & FLAG_HAS_EXTRA != 0 {
            let mut extra = self.extra.lock().unwrap_or_else(PoisonError::into_inner);
            extra
                .as_deref_mut()
                .filter(|extra| extra.seq == reg_seq)
                .map(std::mem::take)
        } else {
            None
        };
        if current {
            self.seq.store(reg_seq + 2, Ordering::Release);
        }
        // A waker's last reference can free its target: release it unlocked.
        drop(retired);
        was_pending
    }

    /// The waker of the operation `node` was read from, if it left one.
    pub(crate) fn waker(&self, node: &PendingNode) -> Option<OwnedWaker> {
        self.extra
            .lock()
            .unwrap_or_else(PoisonError::into_inner)
            .as_ref()
            .filter(|extra| extra.seq == node.seq)
            .and_then(|extra| extra.waker.clone())
    }

    /// Read the current registration if it is pending, never a torn target.
    ///
    /// The state is read first: seeing it pending synchronizes with the
    /// transition that made it so, and the sequence read after it is then no
    /// older than that registration. The other way around, a member that
    /// pended last could read a stale sequence and miss the cycle it closes.
    /// The copy stands only if the state word is unchanged after it: a new
    /// registration disarms the slot before it writes, an end disarms it
    /// before it releases its targets, and each pending period counts anew,
    /// so an unchanged word proves one registration stayed pending
    /// throughout. An odd sequence, held by an end that has not yet disarmed,
    /// is read again. A wake or a newer registration after the read refutes
    /// the node later, when [`Self::pending_since`] compares its state.
    pub(crate) fn snapshot_if_pending(&self) -> Option<PendingNode> {
        loop {
            let state = self.state.load(Ordering::SeqCst);
            if state & MODE_MASK != PENDING {
                return None;
            }
            let seq = self.seq.load(Ordering::Acquire);
            if seq & 1 != 0 {
                spin_loop();
                continue;
            }
            let flags = self.flags.load(Ordering::Relaxed);
            let primary = ActorIncarnation::from_parts(
                self.primary_actor_id.load(Ordering::Relaxed),
                HewLocalPidId::from_usize(self.primary_token.load(Ordering::Relaxed)),
            );
            let extra_targets = if (flags & FLAG_HAS_EXTRA) != 0 {
                self.extra
                    .lock()
                    .unwrap_or_else(PoisonError::into_inner)
                    .as_ref()
                    .map(|extra| extra.targets.clone())
                    .unwrap_or_default()
            } else {
                Box::default()
            };
            fence(Ordering::Acquire);
            if self.state.load(Ordering::SeqCst) == state {
                return Some(PendingNode {
                    seq,
                    state,
                    primary_target: (!primary.is_none()).then_some(primary),
                    extra_targets,
                    shielded: flags & FLAG_SHIELDED != 0,
                });
            }
            spin_loop();
        }
    }
}
