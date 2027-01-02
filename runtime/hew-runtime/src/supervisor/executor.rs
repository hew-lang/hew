//! Carries out what a supervisor tree decided (`supervision`).
//!
//! Commands run on the thread whose event led to them, once it holds no
//! supervision lock. One can lead to another event, whose commands join the
//! end of the same queue: the stack never grows with the size of a tree.

use std::cell::RefCell;
use std::collections::VecDeque;
use std::sync::atomic::{fence, Ordering};
use std::sync::Arc;

use super::lifecycle;
use super::tree::{token_of, Report, Tree, UnderWay};
use crate::actor_native::EndCause;
use crate::exit_status::{FaultRecord, FaultRuling};
use crate::lifetime::live_actors::{pin_actor, ActorPin};
use crate::lifetime::local_handles::{pin_current_supervisor, SupervisorPin};
use crate::supervision::{Command, NodeId, Outcome, Request};

enum Step {
    Command(Command),
    /// Everything an event led to is under way, so whatever waits for the
    /// tree can look again: a start in a cancelled construction then finds
    /// the cancellation, not what the event left it to join.
    Changed(UnderWay),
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
pub(super) fn carry_out(tree: &Arc<Tree>, commands: Vec<Command>, under_way: UnderWay) {
    let running = QUEUE.with_borrow_mut(|queue| {
        queue.steps.extend(
            commands
                .into_iter()
                .map(Step::Command)
                .chain([Step::Changed(under_way)])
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
            Step::Command(command) => execute(&tree, &command),
            Step::Changed(under_way) => {
                // Whatever looks again must not find these under way.
                drop(under_way);
                tree.changed();
            }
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

/// Tell traces and stderr what a supervisor decided.
pub(super) fn write(report: &Report) {
    let supervisor = report.supervisor.supervisor();
    // SAFETY: the report's pin keeps the supervisor live.
    let sup = unsafe { &*supervisor };
    let trace = |span, value| {
        if let Some(context) = report.trace {
            let actor = super::supervisor_actor_id(supervisor);
            crate::tracing::record_supervisor_event(context, actor, span, value);
        }
    };
    match report.decision {
        Command::Arm { delay, .. } => trace(
            crate::tracing::SPAN_SUPERVISOR_BACKOFF,
            i32::try_from(delay.div_ceil(1_000_000)).unwrap_or(i32::MAX),
        ),
        Command::Restarting { .. } => {
            trace(crate::tracing::SPAN_SUPERVISOR_RESTART, sup.strategy);
            crate::observe::record_actor_restart();
        }
        Command::Exhausted { role, restarts, .. } => {
            trace(
                crate::tracing::SPAN_SUPERVISOR_MAX_RESTARTS,
                i32::try_from(restarts).unwrap_or(i32::MAX),
            );
            lifecycle::report_giveup(sup, role, restarts);
        }
        Command::Escalated { .. } => trace(
            crate::tracing::SPAN_SUPERVISOR_ESCALATE,
            sup.place()
                .map_or(0, |seat| i32::try_from(seat.slot.index).unwrap_or(i32::MAX)),
        ),
        _ => {}
    }
}

/// Where a test can hold a thread between a decision and its report.
#[cfg(test)]
fn decided(command: &Command) {
    use super::order_hooks::{hit, Point};
    match *command {
        Command::Restarting { node, .. } => hit(Point::RestartDecided, token_of(node.0).as_usize()),
        Command::Exhausted { node, .. } => hit(Point::GiveUpDecided, token_of(node.0).as_usize()),
        _ => {}
    }
}

fn execute(tree: &Arc<Tree>, command: &Command) {
    #[cfg(test)]
    decided(command);
    match *command {
        Command::EndActor { actor, request, .. } | Command::DiscardActor { actor, request } => {
            end_actor(actor, request);
        }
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
            tree.write_reports();
            #[cfg(test)]
            super::order_hooks::hit(
                super::order_hooks::Point::DelayArming,
                token_of(node.0).as_usize(),
            );
            tree.arm(node, arming, delay);
        }
        Command::Disarm { arming } => tree.disarm(arming),
        Command::Declined { fault } => {
            crate::exit_status::report_declined_fault(FaultRecord::from_raw(fault.0.get()));
        }
        Command::Settle { fault, outcome, .. } => crate::exit_status::settle_supervised_fault(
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
        Command::Restarting { .. } | Command::Exhausted { .. } | Command::Escalated { .. } => {
            tree.write_reports();
        }
        Command::FailProgram => crate::program_end::request_for_failed_tree(),
    }
}
