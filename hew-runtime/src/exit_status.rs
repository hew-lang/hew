//! Process exit-status authority for a Hew runtime program.
//!
//! ## Why this module exists
//!
//! An actor fault that no supervisor recovered must make the process exit
//! non-zero. That is a property of the RUN, not of the shutdown path taken to
//! end it, so it lives here as one authority every termination path consults —
//! `hew_shutdown_wait`, the native `main`-return epilogue, the synthetic cancel
//! return, and the `exit()` builtin alike.
//!
//! ## The fault-record state machine
//!
//! The rule this module exists to hold is that a crash is HANDLED only when a
//! supervisor's recovery took EFFECT — a child that is alive again, a ruling
//! that actually arrived. Not when one was intended: a non-null parent pointer,
//! a message that was sent, a timer that was requested. Every one of those is a
//! plan that can fail after it is made.
//!
//! One record per SUPERVISED actor crash, created at the crash site before the
//! supervisor is notified. An UNSUPERVISED crash creates no record — no
//! authority exists to rule on it, so it is [`Unrecovered`] immediately.
//!
//! A record carries an id, and the id travels on the messages that transfer its
//! ownership (`ChildEvent`, `ChildSupervisorEscalation`, `DelayedRestartEvent`),
//! so a ruling settles exactly the record it is about.
//!
//! ```text
//!                     ┌──────────────────────────────┐
//!                     │  Open(child, supervisor)     │  COUNTS AS FAILING
//!                     └──────────────┬───────────────┘
//!        ┌──────────────┬────────────┼─────────────┬──────────────────┐
//!        │              │            │             │                  │
//!   restart returns   timer      escalation    recovery fails     ruling never
//!   a NON-NULL child  ARMED      ACCEPTED      (breaker / spent   arrives
//!   (or policy        (admitted   by a live     budget / spec          │
//!   ACCEPTS: see 6)    + spawned) parent        retired)               │
//!        │              │            │             │                   │
//!        ▼              ▼            ▼             │                   │
//!    ┌────────┐   ┌────────────┐ ┌───────────┐     │                   │
//!    │Handled │   │ArmedFor    │ │Escalated  │     │              stays Open
//!    │        │   │Restart     │ │(to parent)│     │              (failing)
//!    └────────┘   └─────┬──────┘ └─────┬─────┘     │
//!    terminal-       PROVISIONAL    PROVISIONAL    │
//!     success        record stays   record stays   │
//!                    Open, owned    Open, owned    │
//!                    by the timer   by the parent  │
//!                          │              │        │
//!            fires: restart│      parent's│ruling  │
//!            effect rules  │      rules   │        │
//!                          └──────┬───────┘        │
//!                                 ▼                ▼
//!                          ┌─────────────────────────────┐
//!                          │        Unrecovered          │ terminal-failure
//!                          └─────────────────────────────┘
//! ```
//!
//! ### Rules
//!
//! 1. A record is settled by EXACTLY ONE ruling. [`FaultRuling::Escalated`] and
//!    [`FaultRuling::ArmedForRestart`] are explicitly NOT settles: they hand the
//!    SAME record to the next authority, which settles it.
//! 2. A provisional escalation the parent then RECOVERS clears the record.
//!    Nested budget exhaustion followed by a successful parent restart is not
//!    terminal — the subtree was recovered, which is what the tree is for.
//! 3. A transfer that FAILS settles `Unrecovered`, never `Handled`: a null
//!    parent actor, an un-representable child-supervisor index, a refused
//!    `send_system_message` to a stopped or closed parent, a refused timer
//!    admission, a failed timer thread spawn, or an armed timer SHUTDOWN
//!    CANCELS before it fires. Handing a record to an authority that never
//!    receives it — or cancelling that authority before it acts — is not
//!    recovery.
//! 4. A record whose ruling never arrives stays Open, and Open counts as
//!    failing. Shutdown quiesces (bounded) so a ruling that IS coming lands
//!    first; what remains open after that genuinely never came.
//! 5. `Unrecovered` is terminal and monotonic. A later `Handled` on a DIFFERENT
//!    record cannot retract it.
//! 6. A ruling the program declared settles [`FaultRuling::Accepted`]: a
//!    `temporary` child is never restarted, and an `#[on(crash)]` hook that
//!    answers `GiveUp` chose to leave the child down. The supervisor ruled as
//!    asked, so neither fails the run. A spent restart budget is a recovery
//!    that failed, and stays `Unrecovered`.
//!
//! ## The final exit code
//!
//! [`final_exit_code`] is the one place the status becomes a number:
//!
//! ```text
//! user_code = main's code, else the first non-zero shutdown(code:), else 0
//! final     = user_code    if user_code != 0
//!           = 1            if any record is Open or Unrecovered, the program
//!                          stalled, a shutdown deadline cancelled work, or a
//!                          cancelled actor never yielded
//!           = 0            otherwise
//! ```
//!
//! A deliberate non-zero code the program chose is never overwritten — it is
//! already a failure and carries more information than `1`. A `0` never masks a
//! fault or a program that could not finish its work.

use std::ffi::c_int;
use std::sync::atomic::{AtomicBool, AtomicI64, Ordering};

use crate::util::MutexExt as _;

mod state;

pub(crate) use state::{ExitStatusAuthority, FaultRecord, FaultRuling};

/// The installed authority for this process.
static AUTHORITY: ExitStatusAuthority = ExitStatusAuthority::new();

/// Record a fault that no supervision authority can rule on.
///
/// Idempotent and monotonic within a runtime lifetime — the process exit status
/// only ever moves from success to failure.
pub(crate) fn record_unrecovered_actor_fault() {
    AUTHORITY.record_unrecovered();
}

/// Open a supervised crash's record, at the crash site, before its supervisor
/// is notified.
///
/// The returned id must reach a ruling. Until it does the fault counts as
/// failing, so a ruling that is never delivered — a stopping supervisor, a
/// closed mailbox, workers joined by an immediate shutdown — leaves the status
/// non-zero rather than silently successful.
pub(crate) fn open_supervised_fault() -> FaultRecord {
    AUTHORITY.open_record()
}

/// Apply an authority's ruling to one record.
///
/// A ruling that settles the record here also clears its role attribution and
/// releases every restart barrier waiting on those roles. Routing both through
/// this one function is what makes "a settled record is never still pending
/// under a role" structural rather than a rule each of the six settle sites
/// has to remember.
///
/// A crash in a subtree that an ancestor's restart has taken over is that
/// restart's to rule on (spec 5.3, 5.5): an `Unrecovered` ruling made below,
/// where the subtree's own supervisor can no longer act, joins the record the
/// restart answers and settles with it, or takes that record's ruling when
/// the restart has already settled. Which of the two depends only on when
/// the ruling made below arrives, so both give the same answer.
pub(crate) fn settle_supervised_fault(record: FaultRecord, ruling: FaultRuling) {
    let ruling = if ruling == FaultRuling::Unrecovered {
        match join_handed_over(record) {
            HandOver::Joined => return,
            HandOver::Answered(answer) => answer,
            HandOver::None => ruling,
        }
    } else {
        ruling
    };
    let settled = {
        // The record closes and its hand-overs learn the ruling as one step:
        // a join finds the record open or the ruling, never neither.
        let mut handed = HANDED_OVER.lock_or_recover();
        let settled = AUTHORITY.settle(record, ruling);
        if settled {
            for subtree in handed
                .iter_mut()
                .filter(|subtree| subtree.into == record.as_raw())
            {
                subtree.answer.get_or_insert(ruling);
            }
        }
        settled
    };
    if settled {
        release_marks(record);
        for joined in take_joined(record) {
            settle_supervised_fault(joined, ruling);
        }
        forget_answered_subtrees();
    }
    // The parent can arm its restart before the child acknowledges the
    // escalation. Only a final ruling can retire the parent's work.
    if settled {
        ARMED_RESTARTS
            .lock_or_recover()
            .retain(|restart| *restart != record);
    } else if ruling == FaultRuling::ArmedForRestart {
        let mut armed = ARMED_RESTARTS.lock_or_recover();
        if AUTHORITY.is_open(record) && !armed.contains(&record) {
            armed.push(record);
        }
    }
    crate::program_end::idle_edge();
}

/// The records of crashed children whose restart is in progress inside a
/// supervisor turn that waits for a replacement's construction, which a
/// resumable restart would instead have armed and returned from.
static RESTARTING: std::sync::Mutex<Vec<FaultRecord>> = std::sync::Mutex::new(Vec::new());

/// Count `records` as armed restarts while the guard lives: a restart that
/// runs a replacement's construction, which may wait.
pub(crate) fn restarting(records: Vec<FaultRecord>) -> Restarting {
    RESTARTING.lock_or_recover().extend_from_slice(&records);
    Restarting(records)
}

/// See [`restarting`].
pub(crate) struct Restarting(Vec<FaultRecord>);

impl Drop for Restarting {
    fn drop(&mut self) {
        let mut restarting = RESTARTING.lock_or_recover();
        for record in &self.0 {
            if let Some(at) = restarting.iter().position(|held| held == record) {
                restarting.swap_remove(at);
            }
        }
    }
}

/// Armed restarts and those in progress, each once.
fn pending_restarts() -> Vec<FaultRecord> {
    let mut records = ARMED_RESTARTS.lock_or_recover().clone();
    for record in RESTARTING.lock_or_recover().iter() {
        if !records.contains(record) {
            records.push(*record);
        }
    }
    records
}

/// Bounded by [`state::MAX_OPEN_RECORDS`], since a record is settled once.
static ARMED_RESTARTS: std::sync::Mutex<Vec<FaultRecord>> = std::sync::Mutex::new(Vec::new());

/// Whether a crashed child's restart is armed and has yet to take effect.
#[cfg(not(target_arch = "wasm32"))]
pub(crate) fn has_armed_restarts() -> bool {
    !pending_restarts().is_empty()
}

/// Whether an armed restart can wake the program by itself. A group restart
/// waiting for the siblings it stops, or for a replacement's `init`, cannot:
/// what it waits on is the program's own work, so a stop hook or an `init`
/// stuck there is a stall the ladder reports (HEW-SPEC-2026 §5.9.5). The
/// restart is that of the crashed role's supervisor, or of one above it that
/// rebuilds a subtree which escalated.
#[cfg(not(target_arch = "wasm32"))]
pub(crate) fn has_waking_armed_restarts() -> bool {
    pending_restarts().into_iter().any(|record| {
        !fault_chain(record).into_iter().any(|supervisor| {
            crate::lifetime::local_handles::pin_current_supervisor(supervisor)
                .is_some_and(|pin| crate::supervisor::group_waits_on_program(pin.supervisor()))
        })
    })
}

/// Each armed restart, with whether a supervisor on its fault chain still
/// holds a group restart the program waits on.
#[cfg(feature = "stall-dump")]
pub(crate) fn describe_armed_restarts(out: &mut String) {
    use std::fmt::Write as _;
    for record in pending_restarts() {
        let label = fault_label(record).map(|label| label.path);
        for supervisor in fault_chain(record) {
            let waits = crate::lifetime::local_handles::pin_current_supervisor(supervisor)
                .map(|pin| crate::supervisor::group_waits_on_program(pin.supervisor()));
            let _ = writeln!(
                out,
                "armed restart record={} role={label:?} supervisor_group_waits={waits:?}",
                record.as_raw()
            );
        }
    }
}

/// Whether a restart of a child that is not `#[background]` is armed and has
/// yet to take effect. A `#[background]` child's backoff is not work
/// (HEW-SPEC-2026 §5.9.1).
pub(crate) fn has_foreground_armed_restarts() -> bool {
    pending_restarts()
        .into_iter()
        .any(|record| !restarts_background_child(record))
}

/// Whether `record`'s armed restart brings back a `#[background]` child.
fn restarts_background_child(record: FaultRecord) -> bool {
    fault_label(record).is_some_and(|label| label.background)
}

/// The role path of each child whose armed restart holds the program, as its
/// crash report names it.
pub(crate) fn armed_restart_roles() -> Vec<String> {
    let mut roles: Vec<String> = pending_restarts()
        .into_iter()
        .filter_map(fault_label)
        .filter(|label| !label.background)
        .map(|label| label.path)
        .collect();
    roles.sort();
    roles
}

/// Whether ONE named record is still awaiting a ruling.
///
/// Tests assert on their own record rather than on the table's total, so a
/// record another test opens concurrently cannot confound the answer.
#[cfg(test)]
pub(crate) fn supervised_fault_is_open(record: FaultRecord) -> bool {
    AUTHORITY.is_open(record)
}

// ── Role attribution ────────────────────────────────────────────────────────

/// How a crashed role is named and counted while its record is open, read
/// when it crashed: a supervisor that escalates ends before the restart above
/// it brings the role back.
#[derive(Clone, Debug, Default)]
pub(crate) struct RoleLabel {
    /// The role's path, as its crash report names it.
    pub(crate) path: String,
    /// Whether the child's actor type is `#[background]`.
    pub(crate) background: bool,
}

/// The roles one open supervised record is pending under: the role that
/// crashed, and each book slot its crash marked.
struct FaultMarks {
    record: u64,
    label: RoleLabel,
    /// The supervisor of the crashed role and each one above it, innermost
    /// first.
    chain: Vec<crate::lifetime::local_handles::HewLocalPidId>,
    marks: Vec<(
        std::sync::Arc<crate::supervisor::RoleBook>,
        crate::supervisor::Slot,
    )>,
}

/// Bounded by [`state::MAX_OPEN_RECORDS`]: a record is marked once and
/// released when it settles.
static FAULT_MARKS: std::sync::Mutex<Vec<FaultMarks>> = std::sync::Mutex::new(Vec::new());

/// Keep the slots `record`'s crash marked, to clear when it settles.
pub(crate) fn mark_supervised_fault(
    record: FaultRecord,
    label: RoleLabel,
    chain: Vec<crate::lifetime::local_handles::HewLocalPidId>,
    marks: Vec<(
        std::sync::Arc<crate::supervisor::RoleBook>,
        crate::supervisor::Slot,
    )>,
) {
    if !record.is_some() {
        return;
    }
    let mut open = FAULT_MARKS.lock_or_recover();
    // A settle releases the marks after it takes this lock, so a record still
    // open here is released later.
    if AUTHORITY.is_open(record) {
        open.push(FaultMarks {
            record: record.as_raw(),
            label,
            chain,
            marks,
        });
        return;
    }
    drop(open);
    // Settled before its marks were kept: clear them now.
    for (book, slot) in marks {
        crate::supervisor::end_held(
            book.write(slot, crate::supervisor::Event::Settled(record.as_raw()))
                .end,
        );
    }
}

/// A subtree an ancestor's restart has taken over.
struct HandedOver {
    /// The subtree's supervisor. A token names one incarnation and is never
    /// reused, so a crash under the replacement never matches.
    token: crate::lifetime::local_handles::HewLocalPidId,
    /// The record whose ruling decides the subtree.
    into: u64,
    /// That ruling, once the record has settled.
    answer: Option<FaultRuling>,
    /// The end of the subtree's supervisor, which follows the end of every
    /// actor below it; `None` when no supervisor holds the token.
    end: Option<std::sync::Arc<crate::actor_native::NativeActorCompletion>>,
}

impl HandedOver {
    /// Whether no crash of the subtree can ask for the ruling unless it is
    /// still marked: the ruling is known and the subtree's supervisor has
    /// ended. Both only ever become true.
    fn has_ended(&self) -> bool {
        self.answer.is_some() && self.end.as_ref().is_none_or(|end| end.is_settled())
    }
}

/// Subtrees an ancestor's restart has taken over. An entry stays while a
/// crash of its subtree can still ask for the ruling (see
/// [`forget_answered_subtrees`]): a ruling that settles at once, as one
/// for a `temporary` role does, comes before the subtree has stopped, and a
/// sibling can still crash while it stops. One entry per handed-over
/// supervisor that has not ended, or whose crashes are still open: bounded
/// by the live supervisors and [`state::MAX_OPEN_RECORDS`].
static HANDED_OVER: std::sync::Mutex<Vec<HandedOver>> = std::sync::Mutex::new(Vec::new());

/// Records waiting on the record of the restart that took their subtree:
/// `(joined, into)`. Bounded by [`state::MAX_OPEN_RECORDS`].
static JOINED: std::sync::Mutex<Vec<(u64, u64)>> = std::sync::Mutex::new(Vec::new());

/// Hand the subtree of the supervisor `token` to the restart that answers
/// `record`: an escalation it made, or a parent's restart that stops it. The
/// first hand-over stands until its record settles.
pub(crate) fn hand_over_subtree(
    token: crate::lifetime::local_handles::HewLocalPidId,
    record: FaultRecord,
) {
    let end = crate::lifetime::local_handles::current_supervisor_completion(token);
    let mut handed = HANDED_OVER.lock_or_recover();
    // A record closes under this lock, so one open here answers the entry
    // when it settles.
    if AUTHORITY.is_open(record)
        && !handed
            .iter()
            .any(|subtree| subtree.token == token && subtree.answer.is_none())
    {
        // A later hand-over of the same subtree replaces a settled one.
        handed.retain(|subtree| subtree.token != token);
        handed.push(HandedOver {
            token,
            into: record.as_raw(),
            answer: None,
            end,
        });
    }
}

/// How a restart that took over the subtree of a record's crash rules on it.
enum HandOver {
    /// No restart took the subtree over.
    None,
    /// The record waits on the restart's open record and settles with it.
    Joined,
    /// The restart's record has settled with this ruling.
    Answered(FaultRuling),
}

/// Join `record` to the record of a restart that took over a subtree its
/// crash is in, or read that record's ruling when it has settled.
fn join_handed_over(record: FaultRecord) -> HandOver {
    if !AUTHORITY.is_open(record) {
        return HandOver::None;
    }
    let chain = FAULT_MARKS
        .lock_or_recover()
        .iter()
        .find(|marks| marks.record == record.as_raw())
        .map(|marks| marks.chain.clone())
        .unwrap_or_default();
    // Held across the join: the restart's record settles under this lock and
    // takes its joined records afterwards.
    let handed = HANDED_OVER.lock_or_recover();
    let Some(subtree) = chain.iter().find_map(|token| {
        handed
            .iter()
            .find(|subtree| subtree.token == *token && subtree.into != record.as_raw())
    }) else {
        return HandOver::None;
    };
    if let Some(answer) = subtree.answer {
        return HandOver::Answered(answer);
    }
    let into = subtree.into;
    let mut joined = JOINED.lock_or_recover();
    for entry in joined.iter_mut() {
        if entry.1 == record.as_raw() {
            entry.1 = into;
        }
    }
    joined.push((record.as_raw(), into));
    HandOver::Joined
}

/// Forget each settled hand-over that no crash of its subtree can still ask
/// about. Run as a record settles and as a supervisor ends.
///
/// The ends are read before the marks. A crash marks its record before the
/// actor that crashed ends, and so before its supervisor ends; an end seen
/// here therefore comes after every mark below it, and the marks read next
/// include them all. Read the other way round, a crash could mark and its
/// supervisor end between the two reads, and the ruling it needs would go.
pub(crate) fn forget_answered_subtrees() {
    let ended: Vec<_> = HANDED_OVER
        .lock_or_recover()
        .iter()
        .filter(|subtree| subtree.has_ended())
        .map(|subtree| (subtree.token, subtree.into))
        .collect();
    #[cfg(test)]
    crate::supervisor::order_hooks::hit(
        crate::supervisor::order_hooks::Point::HandOverSweep,
        crate::supervisor::order_hooks::thread_mark(),
    );
    if ended.is_empty() {
        return;
    }
    let pending: Vec<_> = FAULT_MARKS
        .lock_or_recover()
        .iter()
        .flat_map(|marks| marks.chain.iter().copied())
        .collect();
    HANDED_OVER.lock_or_recover().retain(|subtree| {
        !ended.contains(&(subtree.token, subtree.into)) || pending.contains(&subtree.token)
    });
}

/// Join `record` to `into`, the record a delayed restart carries for both:
/// it settles with `into`'s ruling.
pub(crate) fn join_supervised_fault(record: FaultRecord, into: FaultRecord) {
    if record == into || !AUTHORITY.is_open(record) {
        return;
    }
    {
        let mut joined = JOINED.lock_or_recover();
        // `into` settles before it takes this lock, so one still open here
        // takes `record` with it when it does.
        if AUTHORITY.is_open(into) {
            for entry in joined.iter_mut() {
                if entry.1 == record.as_raw() {
                    entry.1 = into.as_raw();
                }
            }
            joined.push((record.as_raw(), into.as_raw()));
            return;
        }
    }
    settle_supervised_fault(record, FaultRuling::Unrecovered);
}

/// The records joined to `record`, now that it settled.
fn take_joined(record: FaultRecord) -> Vec<FaultRecord> {
    let mut joined = JOINED.lock_or_recover();
    let mut taken = Vec::new();
    joined.retain(|&(held, into)| {
        let keep = into != record.as_raw();
        if !keep {
            taken.push(FaultRecord::from_raw(held));
        }
        keep
    });
    taken
}

/// Clear `record`'s marks: each role it held returns to its own ruling, and
/// a request held behind it applies to the running occupant.
fn release_marks(record: FaultRecord) {
    let released = {
        let mut open = FAULT_MARKS.lock_or_recover();
        open.iter()
            .position(|marks| marks.record == record.as_raw())
            .map(|position| open.swap_remove(position))
    };
    for (book, slot) in released.into_iter().flat_map(|marks| marks.marks) {
        crate::supervisor::end_held(
            book.write(slot, crate::supervisor::Event::Settled(record.as_raw()))
                .end,
        );
    }
}

/// Whether `record` still holds its marks.
#[cfg(test)]
pub(crate) fn fault_is_marked(record: FaultRecord) -> bool {
    FAULT_MARKS
        .lock_or_recover()
        .iter()
        .any(|marks| marks.record == record.as_raw())
}

/// How the role `record`'s crash occupied is named and counted.
fn fault_label(record: FaultRecord) -> Option<RoleLabel> {
    FAULT_MARKS
        .lock_or_recover()
        .iter()
        .find(|marks| marks.record == record.as_raw())
        .map(|marks| marks.label.clone())
}

/// The supervisor of the role `record`'s crash occupied and each one above
/// it, innermost first.
#[cfg(not(target_arch = "wasm32"))]
fn fault_chain(record: FaultRecord) -> Vec<crate::lifetime::local_handles::HewLocalPidId> {
    FAULT_MARKS
        .lock_or_recover()
        .iter()
        .find(|marks| marks.record == record.as_raw())
        .map(|marks| marks.chain.clone())
        .unwrap_or_default()
}

/// Whether this runtime's fault accounting is still moving.
///
/// True while a crash is mid-publication ([`CrashPublication`]) or a supervised
/// record is still awaiting a ruling. Read by every termination path before it
/// resolves an exit code: reading the authority while either is true asks a
/// question whose answer has not been decided yet, which is what made a
/// program's exit status depend on which thread ran first.
#[cfg(not(target_arch = "wasm32"))]
pub(crate) fn has_unsettled_faults() -> bool {
    AUTHORITY.unsettled()
}

/// A crash whose teardown has started and whose record is not open yet.
///
/// Held from the FIRST instruction of a crash-recovery frame — before the
/// terminal CAS, and therefore before the reply-channel crash fallback, the
/// mailbox close, and the queued-ask retirement that between them release every
/// thread waiting on the crashing actor. A thread woken by any of those runs on
/// immediately, and if the next thing it does is `exit(0)` it reads this
/// authority.
///
/// The scheduler's crash frames cannot open the real record themselves: only
/// `actor::hew_actor_trap_inner`, at the terminal CAS it wins, knows whether
/// the crash is supervised and owns the id the supervisor's ruling settles.
/// Between the wake and that publication the authority would otherwise read
/// CLEAN over a crash already in progress. This guard closes exactly that
/// window — it makes the run count as failing for its duration, and every
/// termination path waits it out ([`has_unsettled_faults`]) rather than
/// sampling the authority mid-crash.
///
/// It is a COUNT, not a record: a frame raises and lowers its own, so a crash
/// published by another thread can never consume or duplicate it.
pub(crate) struct CrashPublication;

impl CrashPublication {
    /// Raise the in-flight count for one crash teardown.
    pub(crate) fn begin() -> Self {
        AUTHORITY.begin_publication();
        Self
    }
}

impl Drop for CrashPublication {
    fn drop(&mut self) {
        AUTHORITY.end_publication();
        crate::program_end::idle_edge();
    }
}

/// True when this runtime carries a fault that was not recovered — either
/// terminally recorded, or still awaiting a ruling that may never come.
pub(crate) fn unrecovered_actor_fault() -> bool {
    AUTHORITY.faulted()
}

/// How the run ended, apart from its actor faults: the code a shutdown request
/// asked for and whether the program failed to finish its accepted work.
struct RunOutcome {
    /// The first non-zero `shutdown(code:)`; zero while no request named one.
    requested_code: AtomicI64,
    /// The program stalled, a shutdown deadline cancelled work, or a cancelled
    /// actor never yielded.
    unfinished: AtomicBool,
}

impl RunOutcome {
    const fn new() -> Self {
        Self {
            requested_code: AtomicI64::new(0),
            unfinished: AtomicBool::new(false),
        }
    }

    fn request_code(&self, code: i64) {
        if code != 0 {
            let _ =
                self.requested_code
                    .compare_exchange(0, code, Ordering::AcqRel, Ordering::Acquire);
        }
    }

    fn user_code(&self, main_code: i64) -> i64 {
        if main_code != 0 {
            main_code
        } else {
            self.requested_code.load(Ordering::Acquire)
        }
    }

    fn reset(&self) {
        self.requested_code.store(0, Ordering::Release);
        self.unfinished.store(false, Ordering::Release);
    }
}

static OUTCOME: RunOutcome = RunOutcome::new();

/// Record the code a `shutdown(code:)` request named. The first non-zero code
/// wins; a zero code leaves the status to `main` and the fault record.
pub(crate) fn record_requested_code(code: i64) {
    OUTCOME.request_code(code);
}

/// Record that the program ended without finishing its accepted work: it
/// stalled, a shutdown deadline cancelled turns, or a cancelled actor never
/// yielded.
pub(crate) fn record_unfinished_work() {
    OUTCOME.unfinished.store(true, Ordering::Release);
}

/// Whether the program ended without finishing its accepted work.
#[cfg(not(target_arch = "wasm32"))]
pub(crate) fn unfinished_work() -> bool {
    OUTCOME.unfinished.load(Ordering::Acquire)
}

/// The exit-code rule, as a pure function of its two inputs. See the module
/// docs; this is the only place the two are combined.
pub(crate) const fn exit_code_rule(user_code: i64, failed: bool) -> i64 {
    if user_code != 0 {
        user_code
    } else if failed {
        1
    } else {
        0
    }
}

/// Apply [`exit_code_rule`] against the installed authority. `main_code` is
/// the code `main` returned or `exit()` named; a zero defers to the first
/// non-zero shutdown request code.
pub(crate) fn final_exit_code(main_code: i64) -> i64 {
    let user_code = OUTCOME.user_code(main_code);
    let faulted = unrecovered_actor_fault();
    if faulted && user_code == 0 {
        crate::crash::report_unrecovered_exit();
    }
    exit_code_rule(
        user_code,
        faulted || OUTCOME.unfinished.load(Ordering::Acquire),
    )
}

/// Truncate a final exit code to the portable process-exit byte range
/// (0-255), the one place every process-exit path (the `exit()` builtin, a
/// `shutdown(code:)` request, the `main`-return epilogue) applies this rule.
///
/// POSIX does this at the OS level: `waitpid` masks whatever value `exit(3)`
/// is given. Windows keeps the full 32-bit exit code, and wasmtime hands
/// `proc_exit`'s code to a host that masks it. Applying the truncation here
/// makes it a portable rule: the observed status is one byte on every target.
///
/// A non-zero code never reads as success: one whose low byte is zero
/// (`exit(256)`) becomes 1.
pub(crate) fn to_process_exit_byte(code: i64) -> i32 {
    let byte = i32::try_from(code.rem_euclid(256)).expect("a remainder of 256 fits");
    if byte == 0 && code != 0 {
        1
    } else {
        byte
    }
}

/// C ABI: apply [`to_process_exit_byte`] directly.
///
/// A program with no actors, spawns or other process-runtime dependency
/// never calls `hew_native_runtime_finish` (codegen skips it entirely to
/// avoid pulling in the scheduler for a program that never needs it), so its
/// native `main` returns its raw status straight to the OS. Codegen calls
/// this symbol on that return value unconditionally, on every target.
#[no_mangle]
pub extern "C" fn hew_process_exit_byte(code: i32) -> i32 {
    crate::program_end::leave();
    // `main` has ended, so a signal has nothing left to ask of it.
    #[cfg(not(target_arch = "wasm32"))]
    crate::shutdown_signal::disarm_runtime_handlers();
    let status = to_process_exit_byte(final_exit_code(i64::from(code)));
    crate::output::flush();
    #[cfg(not(target_arch = "wasm32"))]
    crate::shutdown_signal::end_as_signalled();
    crate::test_report::finish(status);
    status
}

/// Clear the authority for a freshly initialized runtime, so a previous
/// runtime's fault cannot colour a new one.
pub fn reset_process_exit_status() {
    AUTHORITY.reset();
    OUTCOME.reset();
    FAULT_MARKS.lock_or_recover().clear();
    HANDED_OVER.lock_or_recover().clear();
    JOINED.lock_or_recover().clear();
    ARMED_RESTARTS.lock_or_recover().clear();
    RESTARTING.lock_or_recover().clear();
}

/// C ABI: the process exit status of a `main` that returned zero.
///
/// The [`final_exit_code`] of a zero `main` code, as a process exit byte: the
/// first non-zero shutdown request code, else `1` when an actor fault went
/// unrecovered or the program did not finish its accepted work, else `0`.
/// The native `main` return path reads this after its program-end epilogue
/// has joined the scheduler, so faults raised while stopping are included.
///
/// Safe to call on a runtime that was never initialized: no actor ever crashed,
/// so the answer is the requested code or `0`.
#[must_use]
pub extern "C" fn hew_runtime_exit_status() -> c_int {
    to_process_exit_byte(final_exit_code(0))
}

#[cfg(test)]
mod tests {
    use super::{exit_code_rule, ExitStatusAuthority, FaultRecord, FaultRuling, RunOutcome};

    /// A crash counts as failing from the instant its teardown begins, not from
    /// the instant its record is opened. The teardown wakes other threads in
    /// between; whatever they do next — `exit(0)` included — must not be able
    /// to read a clean status over a crash already under way.
    #[test]
    fn a_crash_counts_as_failing_while_its_publication_is_in_flight() {
        let authority = ExitStatusAuthority::new();
        assert!(!authority.faulted());

        authority.begin_publication();
        assert!(
            authority.faulted(),
            "a crash in teardown is not a clean run"
        );
        assert!(authority.unsettled());

        // The trap opens the real record before the frame lowers its count, so
        // there is no instant in between at which the run reads clean.
        let record = authority.open_record();
        authority.end_publication();
        assert!(authority.faulted());

        assert!(authority.settle(record, FaultRuling::Handled));
        assert!(!authority.faulted(), "a recovered crash leaves no residue");
        assert!(!authority.unsettled());
    }

    /// Two crashes in flight at once each hold their own count: the first to
    /// finish publishing must not clear the second's window.
    #[test]
    fn concurrent_crash_publications_each_hold_the_status_open() {
        let authority = ExitStatusAuthority::new();
        authority.begin_publication();
        authority.begin_publication();
        authority.end_publication();
        assert!(
            authority.unsettled(),
            "the second crash is still mid-teardown"
        );
        authority.end_publication();
        assert!(!authority.unsettled());
    }

    /// A guard that outlives a reset must not wrap the counter and pin the next
    /// run's status at "a crash is in flight" forever.
    #[test]
    fn lowering_a_publication_count_past_zero_stays_at_zero() {
        let authority = ExitStatusAuthority::new();
        authority.begin_publication();
        authority.reset();
        authority.end_publication();
        assert!(!authority.unsettled());
        assert!(!authority.faulted());
    }

    /// A supervised crash counts as failing from the moment it is opened: its
    /// supervisor may never rule, and an unsettled fault must not read as
    /// success.
    #[test]
    fn an_open_record_is_failing_until_a_ruling_settles_it() {
        let authority = ExitStatusAuthority::new();
        assert!(!authority.faulted());
        let record = authority.open_record();
        assert!(authority.faulted());
        assert!(authority.settle(record, FaultRuling::Handled));
        assert!(!authority.faulted());
    }

    /// Escalation is a TRANSFER, not a settle: the record stays open until the
    /// parent rules. Concluding "handled" from the send is the bug this pins.
    #[test]
    fn escalation_leaves_the_record_open_for_the_parent() {
        let authority = ExitStatusAuthority::new();
        let record = authority.open_record();
        assert!(!authority.settle(record, FaultRuling::Escalated));
        assert!(
            authority.faulted(),
            "an escalated record is provisional, not recovered"
        );
        // The parent recovers the subtree: the SAME record is cleared.
        assert!(authority.settle(record, FaultRuling::Handled));
        assert!(!authority.faulted());
    }

    /// One run of the hand-over rules: two children of a supervisor crash,
    /// it gives up on the first crash, and its parent's restart takes the
    /// subtree over.
    struct HandOverRun {
        _runtime: crate::RuntimeTestGuard,
        subtree: crate::lifetime::local_handles::HewLocalPidId,
        first: FaultRecord,
        second: FaultRecord,
    }

    impl HandOverRun {
        /// Both crashes are open and marked, as each crash frame leaves them,
        /// and the supervisor has given up on the first.
        fn begin() -> Self {
            let runtime = crate::runtime_test_guard();
            super::reset_process_exit_status();
            let subtree = token(0x51);
            let first = crash_under(subtree);
            let second = crash_under(subtree);
            super::hand_over_subtree(subtree, first);
            super::settle_supervised_fault(first, FaultRuling::Escalated);
            Self {
                _runtime: runtime,
                subtree,
                first,
                second,
            }
        }

        /// The stopped supervisor hears of the second crash, which it can no
        /// longer rule on.
        fn second_crash_is_heard(&self) {
            super::settle_supervised_fault(self.second, FaultRuling::Unrecovered);
        }

        /// The exit code of the run, then the exit code once a later crash
        /// under the subtree is ruled unrecovered: a ruling still kept for
        /// the subtree would answer it instead.
        fn end(self) -> (i64, i64) {
            let run = super::final_exit_code(0);
            let later = crash_under(self.subtree);
            super::settle_supervised_fault(later, FaultRuling::Unrecovered);
            let outcome = (run, super::final_exit_code(0));
            super::reset_process_exit_status();
            drop(self);
            outcome
        }
    }

    fn token(address: u64) -> crate::lifetime::local_handles::HewLocalPidId {
        crate::lifetime::local_handles::HewLocalPidId::for_actor_address(address)
    }

    /// Open and mark the record of a crash under the supervisor `subtree`.
    fn crash_under(subtree: crate::lifetime::local_handles::HewLocalPidId) -> FaultRecord {
        let record = super::open_supervised_fault();
        let label = super::RoleLabel {
            path: String::from("Root/Inner/leaf"),
            background: false,
        };
        super::mark_supervised_fault(record, label, vec![subtree], Vec::new());
        record
    }

    /// A crash in a subtree that a restart took over is answered by that
    /// restart, whether the stopped supervisor hears of the crash before the
    /// restart settles or after. Once both have settled, the ruling answers
    /// no later crash.
    #[test]
    fn a_crash_in_a_restarted_subtree_is_answered_by_the_restart_at_any_time() {
        let before = HandOverRun::begin();
        before.second_crash_is_heard();
        super::settle_supervised_fault(before.first, FaultRuling::Handled);
        let before = before.end();

        let after = HandOverRun::begin();
        super::settle_supervised_fault(after.first, FaultRuling::Handled);
        after.second_crash_is_heard();
        let after = after.end();

        assert_eq!(
            (before, after),
            ((0, 1), (0, 1)),
            "(exit code, then after a later crash) heard before the restart settled, and after"
        );
    }

    /// A ruling can settle before the subtree it answers has stopped, as one
    /// for a `temporary` role does at once, and a sibling can still crash
    /// while the subtree stops. That crash takes the ruling, which is kept
    /// until the subtree's supervisor has ended, and answers no crash after.
    #[test]
    fn a_crash_while_its_subtree_stops_takes_a_ruling_that_settled_first() {
        let _runtime = crate::runtime_test_guard();
        super::reset_process_exit_status();
        let sup = crate::supervisor::test_tree::unstarted();
        // SAFETY: the test owns the supervisor until it stops it.
        let subtree = unsafe { (*sup).token() };
        let first = crash_under(subtree);
        super::hand_over_subtree(subtree, first);
        super::settle_supervised_fault(first, FaultRuling::Escalated);
        super::settle_supervised_fault(first, FaultRuling::Accepted);
        let late = crash_under(subtree);
        super::settle_supervised_fault(late, FaultRuling::Unrecovered);
        let stopping = super::final_exit_code(0);
        // SAFETY: as above.
        unsafe { crate::supervisor::hew_supervisor_stop(sup) };
        let after_end = crash_under(subtree);
        super::settle_supervised_fault(after_end, FaultRuling::Unrecovered);
        let ended = super::final_exit_code(0);
        super::reset_process_exit_status();
        assert_eq!(
            (stopping, ended),
            (0, 1),
            "(exit code while the subtree stops, after a crash once it ended)"
        );
    }

    /// A sweep that runs while a late crash marks its record and the
    /// subtree's supervisor ends keeps the ruling for that crash, whichever
    /// table it read first.
    #[test]
    fn a_sweep_racing_a_late_crash_and_the_end_keeps_the_ruling() {
        use crate::supervisor::order_hooks::{self, Point};
        let _runtime = crate::runtime_test_guard();
        super::reset_process_exit_status();
        let _hooks = order_hooks::Reset::install();
        let sup = crate::supervisor::test_tree::unstarted();
        // SAFETY: the test owns the supervisor until it stops it.
        let subtree = unsafe { (*sup).token() };
        let first = crash_under(subtree);
        super::hand_over_subtree(subtree, first);
        super::settle_supervised_fault(first, FaultRuling::Escalated);
        super::settle_supervised_fault(first, FaultRuling::Accepted);
        let (mark_tx, mark_rx) = std::sync::mpsc::channel();
        let (go_tx, go_rx) = std::sync::mpsc::channel::<()>();
        let sweep = std::thread::spawn(move || {
            mark_tx.send(order_hooks::thread_mark()).expect("send mark");
            go_rx.recv().expect("go");
            super::forget_answered_subtrees();
        });
        order_hooks::hold(Point::HandOverSweep, mark_rx.recv().expect("mark"));
        go_tx.send(()).expect("go");
        order_hooks::wait_held(Point::HandOverSweep);
        let late = crash_under(subtree);
        // SAFETY: as above.
        unsafe { crate::supervisor::hew_supervisor_stop(sup) };
        order_hooks::release(Point::HandOverSweep);
        sweep.join().expect("sweep");
        super::settle_supervised_fault(late, FaultRuling::Unrecovered);
        let code = super::final_exit_code(0);
        super::reset_process_exit_status();
        assert_eq!(code, 0, "the late crash takes the ruling it was handed");
    }

    /// A restart that fails leaves a crash heard afterwards unrecovered, and
    /// one that escalates further up leaves it to the ruling made there.
    #[test]
    fn a_crash_heard_late_takes_the_answer_its_subtrees_restart_got() {
        let failed = HandOverRun::begin();
        super::settle_supervised_fault(failed.first, FaultRuling::Unrecovered);
        // The late crash adds nothing to an already failed run, and does not
        // clear it either.
        failed.second_crash_is_heard();
        let failed = failed.end();

        let escalated = HandOverRun::begin();
        // The parent gives up in turn: the record stays open further up.
        super::settle_supervised_fault(escalated.first, FaultRuling::Escalated);
        escalated.second_crash_is_heard();
        let open_above = super::final_exit_code(0);
        super::settle_supervised_fault(escalated.first, FaultRuling::Handled);
        let escalated = escalated.end();

        assert_eq!(
            (failed, open_above, escalated),
            ((1, 1), 1, (0, 1)),
            "(failed restart, while open further up, restarted further up)"
        );
    }

    /// The kept ruling answers only the subtree the restart replaced: a crash
    /// in the replacement, which no supervisor recovers, fails the run.
    #[test]
    fn a_crash_in_the_replacement_subtree_is_not_answered_by_the_old_restart() {
        let run = HandOverRun::begin();
        super::settle_supervised_fault(run.first, FaultRuling::Handled);
        // The old subtree's second crash is still to be heard, so the ruling
        // is kept while the replacement crashes.
        let replacement = crash_under(token(0x52));
        super::settle_supervised_fault(replacement, FaultRuling::Unrecovered);
        run.second_crash_is_heard();
        assert_eq!(run.end(), (1, 1));
    }

    /// A subtree handed over again before a late crash is heard is ruled by
    /// the later hand-over, not by the settled one.
    #[test]
    fn a_later_hand_over_of_a_subtree_replaces_its_settled_one() {
        let run = HandOverRun::begin();
        super::settle_supervised_fault(run.first, FaultRuling::Handled);
        let third = crash_under(run.subtree);
        super::hand_over_subtree(run.subtree, third);
        super::settle_supervised_fault(third, FaultRuling::Escalated);
        run.second_crash_is_heard();
        let joined = super::final_exit_code(0);
        super::settle_supervised_fault(third, FaultRuling::Unrecovered);
        assert_eq!((joined, run.end()), (1, (1, 1)));
    }

    /// Arming a restart timer is likewise a transfer: the timer's fire rules.
    #[test]
    fn arming_a_restart_timer_leaves_the_record_open_for_the_timer() {
        let authority = ExitStatusAuthority::new();
        let record = authority.open_record();
        assert!(!authority.settle(record, FaultRuling::ArmedForRestart));
        assert!(authority.faulted());
        assert!(authority.settle(record, FaultRuling::Unrecovered));
        assert!(authority.faulted(), "the fire found no child to restart");
    }

    /// A ruling settles exactly one record; a second ruling on the same record
    /// does not settle a sibling's.
    #[test]
    fn a_ruling_settles_exactly_one_record() {
        let authority = ExitStatusAuthority::new();
        let first = authority.open_record();
        let second = authority.open_record();
        assert!(authority.settle(first, FaultRuling::Handled));
        assert!(
            !authority.settle(first, FaultRuling::Handled),
            "a double-settle must not consume the sibling's record"
        );
        assert!(authority.faulted(), "the second record is still open");
        assert!(authority.settle(second, FaultRuling::Handled));
        assert!(!authority.faulted());
    }

    /// A policy the program declared (a `temporary` child, a hook answering
    /// `GiveUp`) settles the record without failing the run.
    #[test]
    fn an_accepted_ruling_settles_without_failing_the_run() {
        let authority = ExitStatusAuthority::new();
        let record = authority.open_record();
        assert!(authority.faulted(), "an open record counts as failing");
        assert!(authority.settle(record, FaultRuling::Accepted));
        assert!(!authority.faulted());
        assert!(!authority.is_open(record));
    }

    /// Two unrelated supervisors: one recovers its child, the other does not.
    /// The handled one must not clear the unrecovered one.
    #[test]
    fn one_handled_supervisor_does_not_clear_an_unrecovered_sibling() {
        let authority = ExitStatusAuthority::new();
        let handled = authority.open_record();
        let unrecovered = authority.open_record();
        authority.settle(unrecovered, FaultRuling::Unrecovered);
        authority.settle(handled, FaultRuling::Handled);
        assert!(authority.faulted());
    }

    /// `Unrecovered` is terminal: a later handled record cannot retract it.
    #[test]
    fn a_later_handled_record_cannot_retract_a_terminal_fault() {
        let authority = ExitStatusAuthority::new();
        authority.record_unrecovered();
        let record = authority.open_record();
        authority.settle(record, FaultRuling::Handled);
        assert!(authority.faulted());
    }

    /// A graceful stop carries no record, so a supervisor that declines to
    /// restart it rules on no fault and the run stays successful.
    #[test]
    fn an_unrecovered_ruling_without_a_record_is_no_fault() {
        let authority = ExitStatusAuthority::new();
        assert!(!authority.settle(FaultRecord::NONE, FaultRuling::Unrecovered));
        assert!(!authority.faulted());
    }

    /// The shipped rule: a deliberate non-zero user code always wins, a zero
    /// user code never masks a fault.
    #[test]
    fn exit_code_rule_keeps_user_codes_and_reports_faults() {
        assert_eq!(exit_code_rule(0, false), 0);
        assert_eq!(exit_code_rule(0, true), 1);
        assert_eq!(exit_code_rule(7, false), 7);
        assert_eq!(exit_code_rule(7, true), 7);
    }

    /// An armed restart is work from the ruling that arms it until the ruling
    /// that settles it; a record settled before it was armed never is.
    #[cfg(not(target_arch = "wasm32"))]
    #[test]
    fn an_armed_restart_is_work_until_it_is_settled() {
        use super::{has_armed_restarts, open_supervised_fault, settle_supervised_fault};
        let _runtime = crate::runtime_test_guard();
        super::reset_process_exit_status();
        let record = open_supervised_fault();
        assert!(!has_armed_restarts(), "a ruling is still to come");
        settle_supervised_fault(record, FaultRuling::ArmedForRestart);
        assert!(has_armed_restarts());
        assert!(crate::shutdown::work_remains());
        // The parent can arm a replacement before the child returns from
        // publishing the escalation. The child's acknowledgement comes last.
        settle_supervised_fault(record, FaultRuling::Escalated);
        assert!(has_armed_restarts(), "the parent still owns the restart");
        assert!(crate::shutdown::work_remains());
        settle_supervised_fault(record, FaultRuling::Handled);
        assert!(!has_armed_restarts());
        assert!(!crate::shutdown::work_remains());
        settle_supervised_fault(record, FaultRuling::ArmedForRestart);
        assert!(!has_armed_restarts(), "the record was already settled");
        super::reset_process_exit_status();
    }

    /// The observed status is the code's low byte, except that a code whose
    /// low byte is zero still reads as a failure.
    #[test]
    fn a_non_zero_code_never_reads_as_success() {
        for (code, status) in [
            (0, 0),
            (1, 1),
            (255, 255),
            (256, 1),
            (257, 1),
            (-1, 255),
            (-256, 1),
            (512, 1),
            (i64::from(i32::MIN), 1),
        ] {
            assert_eq!(super::to_process_exit_byte(code), status, "exit({code})");
        }
    }

    /// `main`'s non-zero code wins; otherwise the first non-zero shutdown
    /// code does, and a zero request code never claims the slot.
    #[test]
    fn the_first_non_zero_request_code_stands_in_for_a_zero_main_code() {
        let outcome = RunOutcome::new();
        assert_eq!(outcome.user_code(0), 0);
        outcome.request_code(0);
        outcome.request_code(3);
        outcome.request_code(5);
        assert_eq!(outcome.user_code(0), 3);
        assert_eq!(outcome.user_code(4), 4, "main returning 4 wins");
        outcome.reset();
        assert_eq!(outcome.user_code(0), 0);
    }
}
