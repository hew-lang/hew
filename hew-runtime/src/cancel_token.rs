//! Cancellation tokens: the runtime's cancellation authority.
//!
//! Tokens form a parent-child tree rooted at the process entry. A scope, a
//! task, an actor call and the root driver each hold one; cancelling a parent
//! is observed by every descendant. The tree carries no thread state, so it is
//! the same authority on every target.
//!
//! Cancellation is rare and nesting is common, so the cancelling side does the
//! walk: a request sweeps down the tree, marks every descendant and wakes its
//! subscribers. Making, polling, subscribing to and releasing a token cost the
//! same at any depth.

use crate::request_deadline::RequestDeadline;
use crate::runtime_sync::{AtomicI32, InlineMutex};
use smallvec::SmallVec;
use std::cell::UnsafeCell;
use std::ptr;
use std::sync::atomic::{AtomicI64, AtomicUsize, Ordering};
use std::sync::Arc;

#[path = "cancel_token_wake.rs"]
mod wake;
pub use wake::{hew_cancel_observe, hew_cancel_unobserve, HewCancelObserver};

// ── Cancellation tokens ─────────────────────────────────────────────────

#[path = "cancel_state.rs"]
mod state;
pub(crate) use state::HewCancellationState;

/// Opaque, ref-counted cancellation token used by scope-owned tasks.
///
/// Tokens form a parent-child tree: cancelling a parent is observed by every
/// descendant through [`hew_cancel_token_is_requested`]. The tree is owned by
/// task scopes and tasks; raw FFI handles returned by scope accessors are
/// borrowed unless the function explicitly says otherwise.
#[derive(Debug)]
pub struct HewCancellationToken {
    refs: AtomicUsize,
    state: AtomicI32,
    reason: AtomicI32,
    /// The reason the parent reads for its own cancellation, or zero while no
    /// ancestor's request has reached this token.
    inherited: AtomicI32,
    parent: *mut HewCancellationToken,
    /// This token's own deadline.
    deadline_ns: AtomicI64,
    /// The earliest deadline of this token and its ancestors.
    effective_deadline_ns: AtomicI64,
    /// What a request on this token or an ancestor must reach.
    below: InlineMutex<Below>,
    /// This token's place among its parent's children, guarded by the
    /// parent's `below` lock.
    siblings: UnsafeCell<Siblings>,
}

#[derive(Debug)]
struct Below {
    /// Readiness subscribers; token state remains the cancellation authority.
    /// Each entry is live: its owner removes it under this lock first.
    observers: SmallVec<[*const HewCancelObserver; 2]>,
    first_child: *mut HewCancellationToken,
}

#[derive(Debug)]
struct Siblings {
    previous: *mut HewCancellationToken,
    next: *mut HewCancellationToken,
}

// SAFETY: token state is atomic, or guarded by the token's or its parent's
// `below` lock. The parent pointer is retained for the token lifetime, and
// released only when this token's ref-count reaches zero.
unsafe impl Send for HewCancellationToken {}
// SAFETY: as for `Send`.
unsafe impl Sync for HewCancellationToken {}

impl HewCancellationToken {
    /// The reason of the nearest requested boundary that has reached this
    /// token, or zero. Losing a race never masks cancellation of an enclosing
    /// operation.
    fn reached_reason(&self) -> i32 {
        let own = if token_state(self).is_requested() {
            self.reason.load(Ordering::Acquire)
        } else {
            0
        };
        if own != 0 && own != crate::fault::HEW_FAULT_RACE_LOST {
            return own;
        }
        match self.inherited.load(Ordering::Acquire) {
            0 => own,
            inherited => inherited,
        }
    }

    /// Set this token's own deadline, before it has any children: a child
    /// takes its ancestors' earliest deadline when it is made.
    pub(crate) fn set_deadline(&self, deadline: RequestDeadline) {
        debug_assert!(self.below.lock().first_child.is_null());
        let effective =
            RequestDeadline::from_raw(self.effective_deadline_ns.load(Ordering::Acquire));
        self.effective_deadline_ns
            .store(effective.earlier(deadline).raw(), Ordering::Release);
        self.deadline_ns.store(deadline.raw(), Ordering::Release);
    }

    /// Retain a token found in its parent's child list. One whose last
    /// reference is gone is waiting for that list's lock to leave it.
    fn try_retain(&self) -> bool {
        self.refs
            .fetch_update(Ordering::Relaxed, Ordering::Relaxed, |refs| {
                (refs != 0).then_some(refs + 1)
            })
            .is_ok()
    }

    /// Leave the parent's child list.
    ///
    /// # Safety
    /// `self` has no references left and still holds its parent's.
    unsafe fn unlink(&self) {
        // SAFETY: the caller still holds the parent, if any.
        let Some(parent) = (unsafe { self.parent.as_ref() }) else {
            return;
        };
        let mut below = parent.below.lock();
        // SAFETY: the parent's lock guards every link of its child list, and
        // each listed sibling stays allocated until it has left the list.
        unsafe {
            let Siblings { previous, next } = *self.siblings.get();
            if let Some(previous) = previous.as_ref() {
                (*previous.siblings.get()).next = next;
            } else {
                below.first_child = next;
            }
            if let Some(next) = next.as_ref() {
                (*next.siblings.get()).previous = previous;
            }
        }
    }
}

unsafe fn hew_cancel_token_retain_impl(token: *mut HewCancellationToken) {
    if !token.is_null() {
        // SAFETY: caller guarantees `token` is a live token pointer.
        unsafe { (*token).refs.fetch_add(1, Ordering::Relaxed) };
    }
}

unsafe fn hew_cancel_token_release_impl(mut token: *mut HewCancellationToken) {
    while !token.is_null() {
        // SAFETY: the caller or the child being freed owns this reference.
        if unsafe { (*token).refs.fetch_sub(1, Ordering::Release) } != 1 {
            return;
        }
        // Every other owner's use happens before the free. This is a load and
        // not a fence, which ThreadSanitizer does not model.
        // SAFETY: the last reference is still held here.
        unsafe { (*token).refs.load(Ordering::Acquire) };
        // SAFETY: the last reference keeps its parent link readable.
        let parent = unsafe { (*token).parent };
        // SAFETY: no reference is left and the parent is still held.
        unsafe { (*token).unlink() };
        // SAFETY: this was the last reference, so retire the record.
        unsafe { crate::recycle::free_boxed(&TOKENS, token) };
        token = parent;
    }
}

pub(crate) fn token_state(token: &HewCancellationToken) -> HewCancellationState {
    HewCancellationState::from_i32(token.state.load(Ordering::Acquire))
}

/// Increment the reference count on `token`.
///
/// Null is accepted and treated as a no-op.
///
/// # Safety
///
/// If non-null, `token` must be a live pointer returned by
/// [`hew_cancel_token_new_child`] or borrowed from
/// [`hew_task_scope_cancel_token`]. The caller must guarantee the token is not
/// concurrently freed.
#[no_mangle]
pub unsafe extern "C" fn hew_cancel_token_retain(token: *mut HewCancellationToken) {
    // SAFETY: delegated to impl; caller upholds the same contract.
    unsafe { hew_cancel_token_retain_impl(token) }
}

/// Decrement the reference count on `token`, freeing it when it reaches zero.
///
/// Null is accepted and treated as a no-op. When the last reference is dropped,
/// ancestor references are released until a retained ancestor is reached.
///
/// # Safety
///
/// If non-null, `token` must be a live pointer returned by
/// [`hew_cancel_token_new_child`] or borrowed from
/// [`hew_task_scope_cancel_token`]. After this call returns the pointer must
/// not be used (it may have been freed).
#[no_mangle]
pub unsafe extern "C" fn hew_cancel_token_release(token: *mut HewCancellationToken) {
    // SAFETY: delegated to impl; caller upholds the same contract.
    unsafe { hew_cancel_token_release_impl(token) }
}

/// Create a cancellation token derived from `parent`.
///
/// Passing null creates a root token. The returned token is owned by the caller
/// and must be attached to a scope/task that will release it.
///
/// # Safety
///
/// If `parent` is non-null, it must be a valid pointer returned by
/// [`hew_cancel_token_new_child`] or borrowed from
/// [`hew_task_scope_cancel_token`].
pub unsafe extern "C" fn hew_cancel_token_new_child(
    parent: *mut HewCancellationToken,
) -> *mut HewCancellationToken {
    // SAFETY: caller guarantees `parent` is valid; the child keeps a reference.
    unsafe { hew_cancel_token_retain_impl(parent) };
    // SAFETY: as above.
    let above = unsafe { parent.as_ref() };
    let token = crate::recycle::boxed(
        &TOKENS,
        HewCancellationToken {
            refs: AtomicUsize::new(1),
            state: AtomicI32::new(HewCancellationState::Active as i32),
            reason: AtomicI32::new(0),
            inherited: AtomicI32::new(0),
            parent,
            deadline_ns: AtomicI64::new(-1),
            effective_deadline_ns: AtomicI64::new(above.map_or(-1, |parent| {
                parent.effective_deadline_ns.load(Ordering::Acquire)
            })),
            below: InlineMutex::new(Below {
                observers: SmallVec::new(),
                first_child: ptr::null_mut(),
            }),
            siblings: UnsafeCell::new(Siblings {
                previous: ptr::null_mut(),
                next: ptr::null_mut(),
            }),
        },
    );
    if let Some(parent) = above {
        let mut below = parent.below.lock();
        // SAFETY: the token is unpublished, and the parent's lock guards the
        // links of its child list.
        unsafe {
            // The sweep of a request takes this lock after publishing it, so
            // it finds the token in the list or the token finds the request.
            (*token)
                .inherited
                .store(parent.reached_reason(), Ordering::Release);
            let next = std::mem::replace(&mut below.first_child, token);
            (*(*token).siblings.get()).next = next;
            if let Some(next) = next.as_ref() {
                (*next.siblings.get()).previous = token;
            }
        }
    }
    token
}

thread_local! {
    /// Retired token blocks, reused by the next token made on this thread.
    static TOKENS: crate::recycle::BoxCache<HewCancellationToken> =
        const { crate::recycle::BoxCache::new() };
}

/// The tokens in `token`'s ancestry, the subscriptions registered on them,
/// and the references held on `token` itself.
#[cfg(test)]
pub(crate) unsafe fn ancestry_load(mut token: *mut HewCancellationToken) -> (usize, usize, usize) {
    // SAFETY: the caller retains `token`, which retains its ancestry.
    let refs = unsafe { token.as_ref() }.map_or(0, |token| token.refs.load(Ordering::Acquire));
    let (mut tokens, mut subscriptions) = (0, 0);
    // SAFETY: as above.
    while let Some(current) = unsafe { token.as_ref() } {
        tokens += 1;
        subscriptions += current.below.lock().observers.len();
        token = current.parent;
    }
    (tokens, subscriptions, refs)
}

/// Read the minimum explicit scope deadline in this retained ancestry.
pub(crate) unsafe fn token_deadline(token: *mut HewCancellationToken) -> RequestDeadline {
    // SAFETY: the caller retains the optional token through this borrow.
    unsafe { token.as_ref() }.map_or_else(RequestDeadline::default, |token| {
        RequestDeadline::from_raw(token.effective_deadline_ns.load(Ordering::Acquire))
    })
}

/// Whether `token` is `ancestor` or below it, so that a request on `ancestor`
/// reaches it.
///
/// # Safety
/// `token` is null or live through this call.
pub(crate) unsafe fn descends_from(
    mut token: *const HewCancellationToken,
    ancestor: *const HewCancellationToken,
) -> bool {
    // SAFETY: the caller retains `token`, which retains its ancestry.
    while let Some(current) = unsafe { token.as_ref() } {
        if std::ptr::eq(token, ancestor) {
            return true;
        }
        token = current.parent;
    }
    false
}

/// Request cancellation on `token`.
///
/// The transition from `Active` to `CancelRequested` happens at most once.
/// Descendant tokens observe the request transitively.
///
/// # Safety
///
/// `token` must be a valid pointer returned by [`hew_cancel_token_new_child`]
/// or borrowed from [`hew_task_scope_cancel_token`].
pub unsafe extern "C" fn hew_cancel_token_cancel(token: *mut HewCancellationToken, reason: i32) {
    cabi_guard!(token.is_null());
    // SAFETY: caller guarantees `token` is valid.
    let t = unsafe { &*token };
    // Publish the winning reason before making cancellation observable. A
    // competing requester may publish the state, but cannot replace the reason.
    if state::request(&t.state, &t.reason, reason) {
        crate::tracing::record_substrate_event(
            crate::tracing::current_actor_id_or_zero(),
            crate::tracing::SPAN_CANCELLATION_FIRED,
            t.reason.load(Ordering::Acquire),
        );
        // SAFETY: the caller keeps `token` live through this call.
        unsafe { sweep(token) };
    }
}

/// Carry a request published on `token` to its whole subtree: give every
/// descendant its reason, then wake every subscriber, so that whoever wakes
/// finds the whole subtree cancelled. A subscriber stays registered, because a
/// later request on another ancestor can change the reason it reads.
///
/// Each token takes its reason from its parent when it is visited. Sweeps from
/// two ancestors may cross, and the last to change a parent then visits its
/// children, so every token ends with its nearest boundary's reason.
///
/// # Safety
/// `token` is live through this call.
#[cold]
unsafe fn sweep(token: *mut HewCancellationToken) {
    let mut sweep = Sweep::default();
    // SAFETY: the caller keeps the swept token live.
    sweep.visit(&unsafe { &(*token).below }.lock());
    while let Some(next) = sweep.pending.pop() {
        // SAFETY: the sweep retained this token when it listed it, and
        // releases that reference once, holding no lock.
        unsafe {
            let below = (*next).below.lock();
            (*next)
                .inherited
                .store((*(*next).parent).reached_reason(), Ordering::Release);
            sweep.visit(&below);
            drop(below);
            hew_cancel_token_release_impl(next);
        }
    }
    for observer in sweep.observers {
        observer.wake();
    }
}

/// What a sweep has found: tokens it retains until it visits them, and
/// subscribers to wake at the end.
#[derive(Default)]
struct Sweep {
    pending: SmallVec<[*mut HewCancellationToken; 8]>,
    observers: SmallVec<[Arc<HewCancelObserver>; 4]>,
}

impl Sweep {
    /// Collect the subscribers and children of a token from its locked list.
    fn visit(&mut self, below: &Below) {
        for observer in &below.observers {
            // SAFETY: a registered observer is live under this lock, and
            // every one came from `Arc::into_raw`.
            self.observers.push(unsafe {
                Arc::increment_strong_count(*observer);
                Arc::from_raw(*observer)
            });
        }
        let mut child = below.first_child;
        // SAFETY: a listed child stays allocated under this lock.
        while let Some(current) = unsafe { child.as_ref() } {
            if current.try_retain() {
                self.pending.push(child);
            }
            // SAFETY: this lock guards the links of the child list.
            child = unsafe { (*current.siblings.get()).next };
        }
    }
}

/// Publish the nearest expired deadline of `token` and its ancestors.
///
/// # Safety
/// `token` is live through this call.
#[cold]
unsafe fn publish_expiry(mut token: *mut HewCancellationToken) {
    // SAFETY: the caller retains the token and each token retains its parent.
    while let Some(current) = unsafe { token.as_ref() } {
        if token_state(current) == HewCancellationState::Active
            && RequestDeadline::from_raw(current.deadline_ns.load(Ordering::Acquire)).expired()
        {
            // SAFETY: expiry publishes through the token's existing cancellation authority.
            unsafe { hew_cancel_token_cancel(token, crate::fault::HEW_FAULT_DEADLINE) };
            return;
        }
        token = current.parent;
    }
}

/// Return whether `token` or any ancestor has requested cancellation.
///
/// Returns `1` when cancellation is requested, otherwise `0`.
///
/// # Safety
///
/// `token` must be a valid pointer returned by [`hew_cancel_token_new_child`]
/// or borrowed from [`hew_task_scope_cancel_token`].
#[no_mangle]
pub unsafe extern "C" fn hew_cancel_token_is_requested(token: *mut HewCancellationToken) -> i32 {
    cabi_guard!(token.is_null(), 0);
    let requested = i32::from(
        // SAFETY: caller guarantees `token` is valid.
        unsafe { cancel_token_reason(token) } != 0,
    );
    if requested != 0 {
        crate::tracing::record_substrate_event(
            crate::tracing::current_actor_id_or_zero(),
            crate::tracing::SPAN_CANCELLATION_COOPERATE_CHECKED,
            requested,
        );
    }
    requested
}

/// Read the reason of the nearest requested cancellation boundary.
///
/// Zero means neither this token nor an ancestor has requested cancellation.
///
/// # Safety
/// `token` is null or a live token retained through this call.
pub(crate) unsafe fn cancel_token_reason(token: *mut HewCancellationToken) -> i32 {
    // SAFETY: the caller retains the optional token throughout this call.
    let Some(current) = (unsafe { token.as_ref() }) else {
        return 0;
    };
    let reason = current.reached_reason();
    if reason != 0 && reason != crate::fault::HEW_FAULT_RACE_LOST {
        return reason;
    }
    // The timer wakes parked work; a safepoint must also observe the same
    // expiry before a ready operation can outrun that callback.
    // SAFETY: as above.
    if !unsafe { token_deadline(token) }.expired() {
        return reason;
    }
    // SAFETY: as above.
    unsafe { publish_expiry(token) };
    match current.reached_reason() {
        // The timer published it first and its sweep is still on its way.
        0 => crate::fault::HEW_FAULT_DEADLINE,
        reason => reason,
    }
}
