//! One connection's outgoing frames, written in the order they were accepted.
//!
//! Every sender on a published connection adds its frame here and returns. At
//! most one thread writes at a time, so a peer that stops reading holds one
//! thread of the runtime's writer pool, for at most
//! [`crate::transport::WRITE_STALL_LIMIT`], and never a scheduler worker or a
//! lock that another connection needs.

use std::collections::{BTreeMap, HashMap, VecDeque};
use std::ffi::c_void;
use std::sync::{Arc, Condvar, Mutex};
use std::time::{Duration, Instant};

use crate::blocking_pool::PoolUnavailable;
use crate::internal::types::AskError;
use crate::set_last_error;
use crate::transport::connection_attempt_remaining;
use crate::util::{CondvarExt, MutexExt};
use crate::wake::OwnedWaker;

use super::channel::{ChannelError, ChannelProtection};
use super::send::SendClaim;

/// Unsent bytes a connection holds before new calls to its peer wait, new
/// requests from the peer are refused, and forwarded relay chunks stop.
/// Frames that can do neither, such as refusals and notices, are held to the
/// same amount of their own; past it the connection closes.
pub(crate) const QUEUE_LIMIT: usize = 64 * 1024 * 1024;
/// What a queued frame costs beyond its payload.
const FRAME_COST: usize = 256;
/// Failure-detector messages held for a peer. The oldest is dropped for a new
/// one, which carries this node's latest state.
const PROBE_LANE: usize = 16;
/// Frames one pool thread writes before it lets another connection have it.
const TURN: usize = 32;

/// How a queued frame is bounded.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum Bound {
    /// Its sender waits for room, or is limited in number by what admitted it.
    Sender,
    /// Nothing holds its sender back, so the peer must keep up.
    Peer,
}

type Prepare = Box<dyn FnOnce() -> Option<Vec<u8>> + Send>;
type Complete = Box<dyn FnOnce(&SendClaim, Result<(), ChannelError>) + Send>;

struct Frame {
    claim: SendClaim,
    prepare: Prepare,
    complete: Complete,
    cost: usize,
    bound: Bound,
}

#[derive(Default)]
struct State {
    frames: BTreeMap<u64, Frame>,
    probes: VecDeque<(SendClaim, Vec<u8>)>,
    next: u64,
    /// Cost of every frame held, including the one being written.
    queued: usize,
    /// The part of `queued` bounded by the peer.
    unheld: usize,
    /// A pool thread has been asked for and has not started.
    scheduled: bool,
    /// A thread is writing.
    writing: bool,
    /// Calls to wake once there is room, by request.
    waiting: HashMap<u64, OwnedWaker>,
}

impl State {
    fn release(&mut self, cost: usize, bound: Bound) -> Vec<OwnedWaker> {
        self.queued -= cost;
        if bound == Bound::Peer {
            self.unheld -= cost;
        }
        if self.queued < QUEUE_LIMIT {
            self.waiting.drain().map(|(_, waker)| waker).collect()
        } else {
            Vec::new()
        }
    }

    fn is_empty(&self) -> bool {
        self.frames.is_empty() && self.probes.is_empty()
    }
}

#[derive(Default)]
pub(super) struct Outbox {
    state: Mutex<State>,
    /// A frame finished, or the writing thread stopped.
    changed: Condvar,
}

/// A queued frame that can still be taken back.
pub(crate) struct Queued {
    channel: std::sync::Weak<ChannelProtection>,
    id: u64,
}

impl Queued {
    /// Drop the frame unless its write has begun.
    pub(crate) fn cancel(&self) {
        if let Some(channel) = self.channel.upgrade() {
            channel.outbox.take(self.id);
        }
    }
}

impl Outbox {
    fn take(&self, id: u64) -> bool {
        let (frame, wakers) = {
            let mut state = self.state.lock_or_recover();
            let Some(frame) = state.frames.remove(&id) else {
                return false;
            };
            let wakers = state.release(frame.cost, frame.bound);
            self.changed.notify_all();
            (frame, wakers)
        };
        drop(frame);
        wake(wakers);
        true
    }

    pub(super) fn full(&self) -> bool {
        self.state.lock_or_recover().queued >= QUEUE_LIMIT
    }

    /// Whether a call must wait for room, in which case `waker` runs once
    /// there is some.
    pub(super) fn wait_as(&self, request: u64, waker: &OwnedWaker) -> bool {
        let mut state = self.state.lock_or_recover();
        if state.queued < QUEUE_LIMIT {
            return false;
        }
        state.waiting.insert(request, waker.clone());
        true
    }

    pub(super) fn stop_waiting(&self, request: u64) {
        let waker = self.state.lock_or_recover().waiting.remove(&request);
        drop(waker);
    }

    /// Block until there is room, for at most `limit`.
    pub(super) fn wait_for_room(&self, limit: Duration) -> bool {
        let deadline = Instant::now() + limit;
        let mut state = self.state.lock_or_recover();
        while state.queued >= QUEUE_LIMIT {
            let left = deadline.saturating_duration_since(Instant::now());
            if left.is_zero() {
                return false;
            }
            state = self.changed.wait_timeout_or_recover(state, left).0;
        }
        true
    }

    /// Fill the queue in a test without holding the bytes.
    #[cfg(test)]
    pub(super) fn occupy_for_test(&self, bytes: usize) {
        self.state.lock_or_recover().queued += bytes;
    }

    #[cfg(test)]
    pub(super) fn vacate_for_test(&self, bytes: usize) {
        let wakers = {
            let mut state = self.state.lock_or_recover();
            let wakers = state.release(bytes, Bound::Sender);
            self.changed.notify_all();
            wakers
        };
        wake(wakers);
    }
}

fn wake(wakers: Vec<OwnedWaker>) {
    for waker in wakers {
        waker.wake();
    }
}

/// Queue a frame whose payload takes about `size` bytes.
///
/// # Errors
/// Refuses without running either closure when the connection had to be closed
/// ([`AskError::ConnectionDropped`]) or no thread can write it.
pub(super) fn queue(
    claim: SendClaim,
    bound: Bound,
    size: usize,
    prepare: Prepare,
    complete: Complete,
) -> Result<Queued, AskError> {
    let channel = Arc::clone(claim.channel());
    let frame = Frame {
        claim,
        prepare,
        complete,
        cost: size.saturating_add(FRAME_COST),
        bound,
    };
    let mut state = channel.outbox.state.lock_or_recover();
    if bound == Bound::Peer && state.unheld.saturating_add(frame.cost) > QUEUE_LIMIT {
        drop(state);
        set_last_error("connection closed: its peer is not reading what it caused");
        channel.interrupt();
        return Err(AskError::ConnectionDropped);
    }
    if let Err(reason) = schedule(&channel, &mut state) {
        drop(state);
        return Err(reason);
    }
    let id = insert(&mut state, frame);
    drop(state);
    #[cfg(any(test, feature = "fuzzing"))]
    write_scripted(&channel);
    Ok(Queued {
        channel: Arc::downgrade(&channel),
        id,
    })
}

fn insert(state: &mut State, frame: Frame) -> u64 {
    let id = state.next;
    state.next += 1;
    state.queued += frame.cost;
    if frame.bound == Bound::Peer {
        state.unheld += frame.cost;
    }
    state.frames.insert(id, frame);
    id
}

/// Queue a failure-detector message, which goes out before any other frame.
pub(super) fn queue_probe(claim: SendClaim, bytes: Vec<u8>) -> bool {
    let channel = Arc::clone(claim.channel());
    let displaced = {
        let mut state = channel.outbox.state.lock_or_recover();
        if schedule(&channel, &mut state).is_err() {
            return false;
        }
        state.probes.push_back((claim, bytes));
        (state.probes.len() > PROBE_LANE).then(|| state.probes.pop_front())
    };
    drop(displaced);
    #[cfg(any(test, feature = "fuzzing"))]
    write_scripted(&channel);
    true
}

#[cfg(any(test, feature = "fuzzing"))]
fn write_scripted(channel: &Arc<ChannelProtection>) {
    if !channel.scripted() {
        return;
    }
    {
        let mut state = channel.outbox.state.lock_or_recover();
        if state.writing {
            return;
        }
        state.writing = true;
    }
    write_frames(channel, || false);
}

/// Queue a frame and wait until it is written. While no other thread writes,
/// this one does, so a relayed connection's writer never waits for a pool
/// thread to serve the connection that carries it.
pub(super) fn send_and_wait(claim: SendClaim, bytes: Vec<u8>) -> bool {
    let channel = Arc::clone(claim.channel());
    let result = Arc::new(Mutex::new(None));
    let written = Arc::clone(&result);
    let mut state = channel.outbox.state.lock_or_recover();
    let id = insert(
        &mut state,
        Frame {
            claim,
            cost: bytes.len() + FRAME_COST,
            bound: Bound::Sender,
            prepare: Box::new(move || Some(bytes)),
            complete: Box::new(move |_, result| {
                *written.lock_or_recover() = Some(result.is_ok());
            }),
        },
    );
    loop {
        if let Some(sent) = *result.lock_or_recover() {
            return sent;
        }
        let left = connection_attempt_remaining();
        if left.is_some_and(|left| left.is_zero()) {
            drop(state);
            channel.outbox.take(id);
            return false;
        }
        if state.writing {
            state = match left {
                Some(left) => {
                    channel
                        .outbox
                        .changed
                        .wait_timeout_or_recover(state, left)
                        .0
                }
                None => channel.outbox.changed.wait_or_recover(state),
            };
            continue;
        }
        state.writing = true;
        drop(state);
        write_frames(&channel, || {
            result.lock_or_recover().is_some()
                || connection_attempt_remaining().is_some_and(|left| left.is_zero())
        });
        state = channel.outbox.state.lock_or_recover();
    }
}

/// Make sure a thread writes what is queued.
fn schedule(channel: &Arc<ChannelProtection>, state: &mut State) -> Result<(), AskError> {
    unsafe extern "C" fn run(context: *mut c_void) {
        // SAFETY: successful submission transfers this reference to one callback.
        let channel = unsafe { Arc::from_raw(context.cast::<ChannelProtection>()) };
        {
            let mut state = channel.outbox.state.lock_or_recover();
            state.scheduled = false;
            if state.writing {
                return;
            }
            state.writing = true;
        }
        let mut turn = 0;
        write_frames(&channel, || {
            turn += 1;
            turn > TURN
        });
    }
    if state.writing || state.scheduled {
        return Ok(());
    }
    #[cfg(any(test, feature = "fuzzing"))]
    if channel.scripted() {
        return Ok(());
    }
    let Some(pool) = crate::blocking_pool::writer_pool_opt() else {
        return Err(AskError::LocalShutdown);
    };
    let context = Arc::into_raw(Arc::clone(channel));
    // SAFETY: the callback owns its channel reference, and each queued frame
    // holds the lease that keeps the connection alive until it is written.
    unsafe { crate::blocking_pool::submit_on_worker(pool, run, context.cast_mut().cast()) }
        .map_err(|reason| {
            // SAFETY: the pool only takes ownership on successful admission.
            drop(unsafe { Arc::from_raw(context) });
            match reason {
                PoolUnavailable::Stopped => AskError::LocalShutdown,
                PoolUnavailable::NoWorker => AskError::WorkerAtCapacity,
            }
        })?;
    state.scheduled = true;
    Ok(())
}

/// Write queued frames until none is left, or `stop` says so before the next
/// one and another thread can take over. The caller has set `writing`.
fn write_frames(channel: &Arc<ChannelProtection>, mut stop: impl FnMut() -> bool) {
    #[cfg(debug_assertions)]
    assert!(
        !crate::hew_node::holds_node_guard(),
        "a connection write would hold up every user of the current node"
    );
    let outbox = &channel.outbox;
    loop {
        let stop = stop();
        let mut state = outbox.state.lock_or_recover();
        if state.is_empty() {
            state.writing = false;
            outbox.changed.notify_all();
            return;
        }
        if stop {
            state.writing = false;
            if schedule(channel, &mut state).is_ok() {
                outbox.changed.notify_all();
                return;
            }
            state.writing = true;
        }
        if let Some((claim, bytes)) = state.probes.pop_front() {
            drop(state);
            // Another sender's connection attempt does not limit this write.
            crate::transport::without_connection_attempt_deadline(|| {
                let _ = claim.write(|| Some(bytes), true);
            });
            continue;
        }
        let Some((_, frame)) = state.frames.pop_first() else {
            continue;
        };
        drop(state);
        crate::transport::without_connection_attempt_deadline(|| {
            let result = frame.claim.write(frame.prepare, false);
            let wakers = outbox
                .state
                .lock_or_recover()
                .release(frame.cost, frame.bound);
            (frame.complete)(&frame.claim, result);
            wake(wakers);
        });
        // Taking the lock orders this after a waiter's check of its result.
        drop(outbox.state.lock_or_recover());
        outbox.changed.notify_all();
    }
}
