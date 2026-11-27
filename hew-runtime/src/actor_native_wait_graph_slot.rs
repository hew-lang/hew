//! The inline outgoing wait slot each actor carries.
//!
//! Foreign threads inspect or disarm a slot while holding a `live_actors` pin
//! on its actor, without a lock. The slot names its atomics through the
//! parent's `sync` module, so the Loom models compile this same file against
//! Loom's atomics.

use super::sync::{fence, spin_loop, AtomicU64, AtomicU8, Mutex, Ordering};
use crate::lifetime::live_actors::ActorIncarnation;
use std::sync::PoisonError;

/// The low bits of [`ActorWaitSlot::state`] hold the registration's mode,
/// zero while it is disarmed.
const MODE_MASK: u64 = 0b11;
const ARMED: u64 = 1;
const PENDING: u64 = 2;
/// The bits above the mode count entries into `PENDING`.
const EPOCH_ONE: u64 = MODE_MASK + 1;

const FLAG_CAN_BLOCK: u8 = 1 << 0;
const FLAG_HAS_EXTRA: u8 = 1 << 1;

/// Per-actor outgoing wait registration stored inside [`crate::actor::HewActor`].
/// The default slot was never installed and is disarmed.
#[derive(Debug, Default)]
pub(crate) struct ActorWaitSlot {
    /// Monotonic seqlock/generation counter:
    /// - `0`: never installed.
    /// - Odd (`seq & 1 == 1`): `install` is updating target metadata.
    /// - Even (`seq >= 2`): published registration ID (or cleared generation).
    seq: AtomicU64,
    /// The mode, with a count of entries into `PENDING` above it. Bumping the
    /// count in the same RMW that enters `PENDING` lets one comparison of the
    /// whole word prove the slot stayed pending, which a disarm and re-pend
    /// under one registration would otherwise hide.
    state: AtomicU64,
    flags: AtomicU8,
    primary_actor_id: AtomicU64,
    primary_spawn_serial: AtomicU64,
    /// Cold overflow list populated only when a multi-arm `select` registers
    /// two or more actor targets. Single-target asks and waits never lock or
    /// allocate this field.
    extra_targets: Mutex<Option<(u64, Box<[ActorIncarnation]>)>>,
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
    pub(crate) can_block: bool,
}

impl PendingNode {
    pub(crate) fn targets(&self) -> impl Iterator<Item = ActorIncarnation> + '_ {
        self.primary_target
            .into_iter()
            .chain(self.extra_targets.iter().copied())
    }
}

impl ActorWaitSlot {
    /// Publish a new registration and return its sequence.
    #[inline]
    pub(crate) fn install(
        &self,
        primary_target: Option<ActorIncarnation>,
        extra_targets: &[ActorIncarnation],
        external_progress: bool,
    ) -> u64 {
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
        // The odd sequence must be visible before any field store below. The
        // CAS's release half orders only earlier writes, so without this fence
        // a weakly ordered core can publish a new field while readers still see
        // the old even sequence on both sides of their copy, and accept a torn
        // target.
        fence(Ordering::Release);

        let mut flags = 0u8;
        if !external_progress && primary_target.is_some() {
            flags |= FLAG_CAN_BLOCK;
        }
        if !extra_targets.is_empty() {
            flags |= FLAG_HAS_EXTRA;
        }

        let (pid, serial) = primary_target.map_or((0, 0), |t| (t.actor_id(), t.spawn_serial()));
        self.primary_actor_id.store(pid, Ordering::Relaxed);
        self.primary_spawn_serial.store(serial, Ordering::Relaxed);
        self.flags.store(flags, Ordering::Relaxed);

        if (flags & FLAG_HAS_EXTRA) != 0 {
            *self
                .extra_targets
                .lock()
                .unwrap_or_else(PoisonError::into_inner) = Some((reg_seq, extra_targets.into()));
        }

        self.seq.store(reg_seq, Ordering::Release);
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
        let _ = self
            .state
            .fetch_update(Ordering::SeqCst, Ordering::SeqCst, |word| {
                Some((word & !MODE_MASK) | ARMED)
            });
        if self.seq.load(Ordering::Acquire) != reg_seq {
            self.disarm();
        }
    }

    /// Confirm an armed `reg_seq` as pending, beginning a new pending period;
    /// false when a wake disarmed it first. The transition and every
    /// [`Self::is_pending`] read are `SeqCst`, so two actors closing a cycle
    /// concurrently cannot both read the other's slot as not yet pending.
    #[inline]
    pub(crate) fn try_mark_pending(&self, reg_seq: u64) -> bool {
        if self.seq.load(Ordering::Acquire) != reg_seq {
            return false;
        }
        let mut word = self.state.load(Ordering::Acquire);
        loop {
            if word & MODE_MASK != ARMED {
                return false;
            }
            let pending = ((word & !MODE_MASK).wrapping_add(EPOCH_ONE)) | PENDING;
            match self
                .state
                .compare_exchange(word, pending, Ordering::SeqCst, Ordering::Acquire)
            {
                Ok(_) => break,
                Err(next) => word = next,
            }
        }
        if self.seq.load(Ordering::Acquire) != reg_seq {
            self.disarm();
            return false;
        }
        true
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
        self.seq.load(Ordering::Acquire) == node.seq
            && self
                .state
                .compare_exchange(
                    node.state,
                    node.state & !MODE_MASK,
                    Ordering::SeqCst,
                    Ordering::Acquire,
                )
                .is_ok()
    }

    /// Retire `reg_seq` unless a newer registration already replaced it.
    #[inline]
    pub(crate) fn clear_on_free(&self, reg_seq: u64, had_extra: bool) {
        if self.seq.load(Ordering::Acquire) != reg_seq {
            return;
        }
        self.disarm();
        if had_extra {
            let mut extra = self
                .extra_targets
                .lock()
                .unwrap_or_else(PoisonError::into_inner);
            if extra.as_ref().is_some_and(|(s, _)| *s == reg_seq) {
                *extra = None;
            }
        }
        let _ =
            self.seq
                .compare_exchange(reg_seq, reg_seq + 2, Ordering::AcqRel, Ordering::Acquire);
    }

    /// Read the current registration if it is pending, never a torn target.
    pub(crate) fn snapshot_if_pending(&self) -> Option<PendingNode> {
        loop {
            let seq1 = self.seq.load(Ordering::Acquire);
            if seq1 == 0 || (seq1 & 1) != 0 {
                return None;
            }
            let state = self.state.load(Ordering::SeqCst);
            if state & MODE_MASK != PENDING {
                return None;
            }
            let flags = self.flags.load(Ordering::Relaxed);
            let pid = self.primary_actor_id.load(Ordering::Relaxed);
            let serial = self.primary_spawn_serial.load(Ordering::Relaxed);
            let extra_targets = if (flags & FLAG_HAS_EXTRA) != 0 {
                self.extra_targets
                    .lock()
                    .unwrap_or_else(PoisonError::into_inner)
                    .as_ref()
                    .filter(|(s, _)| *s == seq1)
                    .map(|(_, targets)| targets.clone())
                    .unwrap_or_default()
            } else {
                Box::default()
            };
            fence(Ordering::Acquire);
            let seq2 = self.seq.load(Ordering::Relaxed);
            if seq1 == seq2 {
                let now = self.state.load(Ordering::SeqCst);
                if now & MODE_MASK != PENDING {
                    return None;
                }
                if now == state {
                    let primary_target =
                        (pid != 0).then(|| ActorIncarnation::from_parts(pid, serial));
                    let can_block = (flags & FLAG_CAN_BLOCK) != 0;
                    return Some(PendingNode {
                        seq: seq1,
                        state,
                        primary_target,
                        extra_targets,
                        can_block,
                    });
                }
            }
            spin_loop();
        }
    }
}
