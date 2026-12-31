//! Carries out what a supervisor tree decided (`supervision`).
//!
//! Commands run on the thread whose event led to them, once it holds no
//! supervision lock. One can lead to another event, whose commands join the
//! end of the same queue: the stack never grows with the size of a tree.

use std::cell::RefCell;
use std::collections::VecDeque;
use std::sync::atomic::{fence, Ordering};
use std::sync::Arc;

use super::tree::{token_of, Order, Tree};
use super::{lifecycle, HewSupervisor};
use crate::actor_native::EndCause;
use crate::exit_status::{FaultRecord, FaultRuling};
use crate::lifetime::live_actors::{pin_actor, ActorPin};
use crate::lifetime::local_handles::{pin_current_supervisor, SupervisorPin};
use crate::supervision::{Command, NodeId, Outcome, Request};

enum Step {
    Command(Order),
    /// Everything an event led to is under way, so whatever waits for the
    /// tree can look again: a start in a cancelled construction then finds
    /// the cancellation, not what the event left it to join.
    Changed,
}

#[derive(Default)]
struct Queue {
    steps: VecDeque<(Arc<Tree>, Step)>,
    running: bool,
}

thread_local! {
    static QUEUE: RefCell<Queue> = RefCell::default();
}

/// Marks this thread's queue as being emptied, also through an unwind.
struct Running;

impl Drop for Running {
    fn drop(&mut self) {
        QUEUE.with_borrow_mut(|queue| queue.running = false);
    }
}

/// Carry out `commands`, after whatever this thread is already carrying out.
pub(super) fn carry_out(tree: &Arc<Tree>, commands: Vec<Order>) {
    let running = QUEUE.with_borrow_mut(|queue| {
        queue.steps.extend(
            commands
                .into_iter()
                .map(Step::Command)
                .chain([Step::Changed])
                .map(|step| (Arc::clone(tree), step)),
        );
        std::mem::replace(&mut queue.running, true)
    });
    if !running {
        let _running = Running;
        drain();
    }
}

/// Empty this thread's queue. A teardown that finishes a tree on its own
/// thread waits for what these commands do, so it empties the queue itself.
/// Returns whether there was anything to do.
pub(super) fn drain() -> bool {
    let mut any = false;
    while let Some((tree, step)) = QUEUE.with_borrow_mut(|queue| queue.steps.pop_front()) {
        match step {
            Step::Command((reporter, command)) => execute(&tree, &command, reporter.as_ref()),
            Step::Changed => tree.changed(),
        }
        any = true;
    }
    any
}

/// The cause a request ends `actor` with: a stop whose bound is zero cuts it
/// at once (spec 5.10.2).
pub(super) fn end_cause(actor: &ActorPin, request: Request) -> EndCause {
    let cut = actor
        .actor()
        .native_completion()
        .and_then(|completion| completion.seat.get())
        .is_some_and(|seat| seat.stop_ns == 0);
    match request {
        Request::Terminate => EndCause::Terminate,
        Request::Stop if cut => EndCause::Bound,
        Request::Stop => EndCause::Stop,
    }
}

/// End `actor`, whose cause the tree recorded as it decided this. One without
/// a seat is being installed: only its installer knows the role's `stop:`
/// clause, and it finds the cause and carries out this end itself.
fn end_actor(actor: u64, request: Request) {
    let Some(pin) = pin_actor(token_of(actor)) else {
        return;
    };
    // Pairs with the installer's, between the seat and the cause.
    fence(Ordering::SeqCst);
    let seated = pin
        .actor()
        .native_completion()
        .is_some_and(|completion| completion.seat.get().is_some());
    if seated {
        // SAFETY: the pin keeps the incarnation live.
        unsafe { crate::actor::begin_end(pin.as_ptr(), end_cause(&pin, request)) };
    }
}

/// The supervisor `node`, unless its teardown has closed it.
fn pin(node: NodeId) -> Option<SupervisorPin> {
    pin_current_supervisor(token_of(node.0))
}

fn trace(supervisor: *mut HewSupervisor, span: i32, value: i32) {
    crate::tracing::record_supervisor_event(super::supervisor_actor_id(supervisor), span, value);
}

/// `reporter` is the supervisor a report is about.
fn execute(tree: &Arc<Tree>, command: &Command, reporter: Option<&SupervisorPin>) {
    #[cfg(test)]
    if let Command::Exhausted { node, .. } = *command {
        super::order_hooks::hit(
            super::order_hooks::Point::GiveUpDecided,
            token_of(node.0).as_usize(),
        );
    }
    match *command {
        Command::EndActor { actor, request, .. } => end_actor(actor, request),
        // It never ran, so it has nothing to stop gracefully (spec 5.3).
        Command::DiscardActor { actor } => end_actor(actor, Request::Terminate),
        Command::EndNode {
            node,
            request,
            failed,
        } => lifecycle::end_node(token_of(node.0), request, failed),
        Command::Build {
            recovery,
            node,
            role,
        } => {
            if let Some(pin) = pin(node) {
                #[cfg(test)]
                super::order_hooks::hit(
                    super::order_hooks::Point::Constructing,
                    pin.supervisor() as usize,
                );
                // SAFETY: the pin keeps the supervisor live.
                unsafe { &(*pin.supervisor()).builder }.push(recovery, role);
                super::builder::signal(token_of(node.0));
            }
        }
        Command::CancelBuild {
            recovery,
            node,
            role,
        } => {
            // A closed supervisor's teardown cancels what it constructs.
            if let Some(pin) = pin(node) {
                // SAFETY: as above.
                unsafe { &(*pin.supervisor()).builder }.cancel(&pin.control(), recovery, role);
            }
        }
        Command::Arm {
            node,
            arming,
            delay,
        } => {
            if let Some(pin) = reporter {
                trace(
                    pin.supervisor(),
                    crate::tracing::SPAN_SUPERVISOR_BACKOFF,
                    i32::try_from(delay.div_ceil(1_000_000)).unwrap_or(i32::MAX),
                );
            }
            tree.arm(node, arming, delay);
        }
        Command::Disarm { arming } => tree.disarm(arming),
        Command::Settle { fault, outcome } => crate::exit_status::settle_supervised_fault(
            FaultRecord::from_raw(fault.0.get()),
            match outcome {
                Outcome::Recovered => FaultRuling::Handled,
                Outcome::Accepted => FaultRuling::Accepted,
                Outcome::Unrecovered => FaultRuling::Unrecovered,
            },
        ),
        Command::Spent { node, role } => {
            if let Some(pin) = pin(node) {
                // SAFETY: as above.
                super::declaration::spend(unsafe { &*pin.supervisor() }, role);
            }
        }
        Command::Restarting { .. } => {
            if let Some(pin) = reporter {
                trace(
                    pin.supervisor(),
                    crate::tracing::SPAN_SUPERVISOR_RESTART,
                    // SAFETY: as above.
                    unsafe { (*pin.supervisor()).strategy },
                );
                crate::observe::record_actor_restart();
            }
        }
        Command::Exhausted { role, restarts, .. } => {
            if let Some(pin) = reporter {
                trace(
                    pin.supervisor(),
                    crate::tracing::SPAN_SUPERVISOR_MAX_RESTARTS,
                    i32::try_from(restarts).unwrap_or(i32::MAX),
                );
                // SAFETY: as above.
                lifecycle::report_giveup(unsafe { &*pin.supervisor() }, role, restarts);
            }
        }
        Command::Escalated { .. } => {
            if let Some(pin) = reporter {
                // SAFETY: as above.
                let place = unsafe { &*pin.supervisor() }.place();
                trace(
                    pin.supervisor(),
                    crate::tracing::SPAN_SUPERVISOR_ESCALATE,
                    place.map_or(0, |seat| i32::try_from(seat.slot.index).unwrap_or(i32::MAX)),
                );
            }
        }
        Command::FailProgram => crate::program_end::request_for_failed_tree(),
    }
}
