//! The program's stop order (HEW-SPEC-2026 §5.9.4): one sequencer for every
//! engine. It runs on the process thread once `main` has returned and the
//! program's work has ended, so nothing it waits for runs beneath it.

use std::sync::Arc;

use crate::actor_native::{EndCause, NativeActorCompletion};
use crate::lifetime::live_actors::{ActorIncarnation, StopSelection};

/// Where the stop order is.
enum Stage {
    /// Pick the next phase.
    Next,
    /// Supervisor stops under way finish: one already requested (P1), or the
    /// top-level supervisor this stop published (P4).
    UnderWay,
    /// The ends this stop began, `#[background]` actors (P2) or unsupervised
    /// ones (P3), finish together.
    Ending(Vec<(ActorIncarnation, Arc<NativeActorCompletion>)>),
    /// Top-level supervisors still to stop, latest spawned last in the list.
    Roots(Vec<crate::supervisor::roots::TakenSupervisorRoot>),
    /// A pass found nothing to stop; once the runtime is quiet, no spawn is
    /// still publishing.
    Confirm,
}

/// A phase waits only on its own members' ends. It never asks whether the
/// runtime is quiet, except to confirm that nothing is left, and never cancels
/// anything: a stall is the idle point's to recover.
pub(crate) struct ProgramStop {
    selection: StopSelection,
    stage: Stage,
    /// Ends a stall left behind: they are not stopped again, and the stop
    /// fails.
    left: Vec<ActorIncarnation>,
    /// Top-level trees handed back to runtime cleanup, which keeps them.
    returned: Vec<*mut crate::supervisor::HewSupervisor>,
    confirmed: bool,
}

impl ProgramStop {
    /// Close admission of outside work (D625) and begin the order.
    /// `StopSelection::Unsupervised` is the program's end: supervisor stops
    /// under way, then top-level supervisors, take part. A runtime torn down
    /// without the program's end stops every actor itself and leaves
    /// supervisor roots registered for its cleanup.
    pub(crate) fn begin(selection: StopSelection) -> Self {
        crate::platform::executor::close_stop_admission();
        Self {
            selection,
            stage: Stage::Next,
            left: Vec::new(),
            returned: Vec::new(),
            confirmed: false,
        }
    }

    /// Run the order to its end on this thread. True when every actor ended;
    /// false when a stall left one behind, a tree went back to runtime
    /// cleanup, or nothing could move at all.
    pub(crate) fn run(mut self) -> bool {
        loop {
            let edge = super::EdgeSample::take();
            if let Some(complete) = self.poll() {
                return complete;
            }
            if super::wait_for_edge(edge, None, || self.waits()) == super::Recovery::Stuck {
                // Nothing in the end-of-life table can move: the stall is
                // reported, and the run ends unfinished.
                if self.selection == StopSelection::Unsupervised {
                    super::exit_stalled();
                }
                return false;
            }
        }
    }

    /// Terminate every `#[background]` actor and wait until no turn of it runs
    /// on. Its cleanup may still wait for the shutdown.
    pub(super) fn end_background() {
        // Such an actor can spawn another until it has ended itself, also after
        // the others were listed. So the list is whole only if no actor was
        // spawned between the look and the end of everything on it.
        loop {
            let spawned = crate::lifetime::live_actors::tracked_so_far();
            let actors = crate::lifetime::live_actors::unfinished_in_reverse_spawn_order(
                StopSelection::Background,
            );
            let ends = Self::end(&actors, EndCause::Terminate);
            let runs = || {
                ends.iter()
                    .any(|(_, end)| !end.is_settled() && !end.cleanup_in_progress())
            };
            while runs() {
                let edge = super::EdgeSample::take();
                if runs() && super::wait_for_edge(edge, None, runs) == super::Recovery::Stuck {
                    return;
                }
            }
            if crate::lifetime::live_actors::tracked_so_far() == spawned {
                return;
            }
        }
    }

    /// Whether what the current stage waits for has not ended.
    fn waits(&self) -> bool {
        match &self.stage {
            Stage::Next => false,
            Stage::UnderWay => {
                crate::lifetime::local_handles::current_supervisor_teardowns_in_flight()
            }
            Stage::Roots(roots) => Self::root_stop_under_way(roots),
            Stage::Ending(ends) => ends.iter().any(|(_, end)| !end.is_settled()),
            Stage::Confirm => !crate::platform::executor::program_quiet(),
        }
    }

    /// Take the order as far as it goes without waiting. `Some` once it is
    /// over.
    fn poll(&mut self) -> Option<bool> {
        loop {
            match std::mem::replace(&mut self.stage, Stage::Next) {
                Stage::Next => {
                    if let Some(next) = self.next_phase() {
                        self.confirmed = false;
                        self.stage = next;
                    } else if self.confirmed {
                        return Some(self.returned.is_empty() && !Self::any_left());
                    } else {
                        self.stage = Stage::Confirm;
                    }
                }
                Stage::UnderWay => {
                    if crate::lifetime::local_handles::current_supervisor_teardowns_in_flight() {
                        self.stage = Stage::UnderWay;
                        return None;
                    }
                }
                Stage::Ending(mut ends) => {
                    for (live, end) in &ends {
                        if end.is_left() && !self.left.contains(live) {
                            self.left.push(*live);
                        }
                    }
                    ends.retain(|(_, end)| !end.is_settled());
                    if !ends.is_empty() {
                        self.stage = Stage::Ending(ends);
                        return None;
                    }
                }
                Stage::Roots(mut roots) => {
                    // One at a time: the tree stopped last has finished.
                    if Self::root_stop_under_way(&roots) {
                        self.stage = Stage::Roots(roots);
                        return None;
                    }
                    if let Some(root) = roots.pop() {
                        let supervisor = root.supervisor();
                        if !root.stop() {
                            // A tree handed back to runtime cleanup stays
                            // with it.
                            self.returned.push(supervisor);
                        }
                        self.stage = Stage::Roots(roots);
                    }
                }
                Stage::Confirm => {
                    if !crate::platform::executor::program_quiet() {
                        self.stage = Stage::Confirm;
                        return None;
                    }
                    self.confirmed = true;
                }
            }
        }
    }

    /// The next phase with members, in the order of HEW-SPEC-2026 §5.9.4. A
    /// stop hook may start any of them, so the order repeats until a pass
    /// finds none.
    fn next_phase(&self) -> Option<Stage> {
        let program = self.selection == StopSelection::Unsupervised;
        // P1: a supervisor stop under way, such as one `main` or a stop hook
        // requested, finishes first, hooks included: they may still call any
        // actor the order ends next.
        if program && crate::lifetime::local_handles::current_supervisor_teardowns_in_flight() {
            return Some(Stage::UnderWay);
        }
        // P2: `#[background]` actors end quietly (§5.9.1).
        let background = self.unfinished(StopSelection::Background);
        if !background.is_empty() {
            return Some(Stage::Ending(Self::end(&background, EndCause::Terminate)));
        }
        // P3: unsupervised actors, closed together, then asked in reverse
        // spawn order, so their stop hooks may still call supervised services.
        let actors = self.unfinished(self.selection);
        if !actors.is_empty() {
            return Some(Stage::Ending(Self::end(&actors, EndCause::Stop)));
        }
        // P4: top-level supervisors, latest spawned first, one at a time.
        if program {
            let (roots, returned): (Vec<_>, Vec<_>) =
                crate::supervisor::roots::take_supervisor_roots()
                    .into_iter()
                    .partition(|root| !self.returned.contains(&root.supervisor()));
            for root in returned {
                // Its stop finds the tree handed back and registers it again.
                let _ = root.stop();
            }
            if !roots.is_empty() {
                return Some(Stage::Roots(roots));
            }
        }
        None
    }

    /// Whether a root stop is under way beside the roots still to stop, each
    /// of which holds its own teardown lease.
    fn root_stop_under_way(roots: &[crate::supervisor::roots::TakenSupervisorRoot]) -> bool {
        let held = roots.iter().filter(|root| root.holds_lease()).count();
        crate::lifetime::local_handles::current_supervisor_teardown_leases() > held
    }

    /// Whether a stall left an actor behind anywhere: in this order, in a
    /// supervisor's stop or in a group restart it interrupted. Such an actor
    /// is never freed.
    fn any_left() -> bool {
        crate::lifetime::live_actors::snapshot_live_incarnations()
            .into_iter()
            .filter_map(crate::lifetime::live_actors::pin_incarnation)
            .any(|pin| {
                pin.actor()
                    .native_completion()
                    .is_some_and(|completion| completion.is_left())
            })
    }

    fn unfinished(&self, selection: StopSelection) -> Vec<ActorIncarnation> {
        let mut actors = crate::lifetime::live_actors::unfinished_in_reverse_spawn_order(selection);
        actors.retain(|live| !self.left.contains(live));
        actors
    }

    /// Close admission for the whole group, then begin each end in order.
    fn end(
        actors: &[ActorIncarnation],
        cause: EndCause,
    ) -> Vec<(ActorIncarnation, Arc<NativeActorCompletion>)> {
        let pinned: Vec<_> = actors
            .iter()
            .filter_map(|&live| {
                let pin = crate::lifetime::live_actors::pin_incarnation(live)?;
                let completion = pin.actor().native_completion().cloned()?;
                Some((live, pin, completion))
            })
            .collect();
        if cause == EndCause::Stop {
            for (_, pin, completion) in &pinned {
                if !completion.is_settled() {
                    // SAFETY: the identity pin retains this exact allocation.
                    unsafe { crate::actor::close_admission(pin.as_ptr(), cause) };
                }
            }
        }
        pinned
            .into_iter()
            .map(|(live, pin, completion)| {
                if !completion.is_settled() {
                    // SAFETY: the identity pin retains this exact allocation
                    // for the request. Workers own its cleanup.
                    unsafe { crate::actor::begin_end(pin.as_ptr(), cause) };
                }
                (live, completion)
            })
            .collect()
    }
}
