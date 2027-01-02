use std::collections::BTreeMap;
use std::sync::Mutex;

use super::RoleLabel;
use crate::util::MutexExt as _;

/// A supervised crash's record id.
///
/// Rides the system-message payloads that transfer the record's ownership, so a
/// ruling names the exact crash it is about. [`FaultRecord::NONE`] is the
/// "no record" value carried by events that predate a record (a graceful child
/// stop) or by a test that drives a dispatch arm directly.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) struct FaultRecord(u64);

impl FaultRecord {
    /// No record. Settling it is a no-op.
    pub(crate) const NONE: Self = Self(0);

    /// Reconstruct a record id received over a message payload.
    pub(crate) const fn from_raw(raw: u64) -> Self {
        Self(raw)
    }

    /// The id to place in a message payload.
    pub(crate) const fn as_raw(self) -> u64 {
        self.0
    }

    /// Whether this names a real record.
    pub(crate) const fn is_some(self) -> bool {
        self.0 != 0
    }
}

/// How an authority ruled on one fault record.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum FaultRuling {
    /// The restart that answers the crash took effect.
    Handled,
    /// The supervisor's declared policy leaves the child down: a `temporary`
    /// child, or an `#[on(crash)]` hook that answered `GiveUp`. The crash was
    /// ruled on as the program asked, so it does not fail the run.
    Accepted,
    /// No recovery authority remains, or a transfer to one failed.
    Unrecovered,
}

/// The run's faults. One lock covers them, so no reader sees a crash between
/// two of its states. It is a leaf: nothing is called while it is held.
#[derive(Debug)]
pub(crate) struct ExitStatusAuthority(Mutex<Faults>);

#[derive(Debug)]
struct Faults {
    /// Crashes whose teardown has begun but whose record has not been opened
    /// yet. See [`CrashPublication`](super::CrashPublication).
    publishing: u64,
    /// How many records were ever opened, which is the id of the last one.
    /// Not reset with the rest, so a ruling that arrives after a reset can't
    /// settle a record of the next run.
    opened: u64,
    /// The crashes that await their ruling, with how each role is named.
    open: BTreeMap<u64, RoleLabel>,
    /// The faults that reached a state with no recovery authority left. Never
    /// lowered within a runtime lifetime.
    unrecovered: u64,
}

impl ExitStatusAuthority {
    pub(crate) const fn new() -> Self {
        Self(Mutex::new(Faults {
            publishing: 0,
            opened: 0,
            open: BTreeMap::new(),
            unrecovered: 0,
        }))
    }

    pub(super) fn record_unrecovered(&self) {
        self.0.lock_or_recover().unrecovered += 1;
    }

    pub(super) fn begin_publication(&self) {
        self.0.lock_or_recover().publishing += 1;
    }

    pub(super) fn end_publication(&self) {
        let mut faults = self.0.lock_or_recover();
        // A guard can outlive the reset that cleared its count.
        faults.publishing = faults.publishing.saturating_sub(1);
    }

    pub(super) fn open_record(&self, label: RoleLabel) -> FaultRecord {
        let mut faults = self.0.lock_or_recover();
        faults.opened += 1;
        let id = faults.opened;
        faults.open.insert(id, label);
        FaultRecord(id)
    }

    /// Apply the record's one ruling. Returns whether the record was open.
    pub(super) fn settle(&self, record: FaultRecord, ruling: FaultRuling) -> bool {
        let mut faults = self.0.lock_or_recover();
        let settled = faults.open.remove(&record.0).is_some();
        if settled && ruling == FaultRuling::Unrecovered {
            faults.unrecovered += 1;
        }
        settled
    }

    /// How the role of a crash that still awaits its ruling is named.
    pub(super) fn label(&self, record: FaultRecord) -> Option<RoleLabel> {
        self.0.lock_or_recover().open.get(&record.0).cloned()
    }

    pub(super) fn faulted(&self) -> bool {
        let faults = self.0.lock_or_recover();
        faults.publishing > 0 || faults.unrecovered > 0 || !faults.open.is_empty()
    }

    /// The crashes that make the run fail: unrecovered, or never ruled on.
    pub(super) fn unrecovered_count(&self) -> u64 {
        let faults = self.0.lock_or_recover();
        faults.unrecovered + faults.open.len() as u64
    }

    #[cfg(any(test, not(target_arch = "wasm32")))]
    pub(super) fn unsettled(&self) -> bool {
        let faults = self.0.lock_or_recover();
        faults.publishing > 0 || !faults.open.is_empty()
    }

    pub(super) fn reset(&self) {
        let mut faults = self.0.lock_or_recover();
        faults.publishing = 0;
        faults.open.clear();
        faults.unrecovered = 0;
    }
}
