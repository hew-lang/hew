//! Cancellation tokens: the runtime's cancellation authority.
//!
//! Tokens form a parent-child tree rooted at the process entry. A scope, a
//! task, an actor call and the root driver each hold one; cancelling a parent
//! is observed by every descendant. The tree carries no thread state, so it is
//! the same authority on every target.

use crate::runtime_sync::AtomicI32;
use crate::runtime_sync::InlineMutex;
use std::sync::atomic::{AtomicI64, AtomicUsize, Ordering};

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
    parent: *mut HewCancellationToken,
    pub(crate) deadline_ns: AtomicI64,
    /// Readiness subscribers; token state remains the cancellation authority.
    observers: InlineMutex<smallvec::SmallVec<[wake::ObserverEntry; 1]>>,
    children_total: AtomicI32,
}

// SAFETY: all mutable token state is atomic. The parent pointer is retained
// for the token lifetime, and released only when this token's ref-count
// reaches zero.
unsafe impl Send for HewCancellationToken {}
// SAFETY: all shared token state is atomic and parent lifetime is retained by
// token ref-counting.
unsafe impl Sync for HewCancellationToken {}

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
        std::sync::atomic::fence(Ordering::Acquire);
        // SAFETY: the last reference keeps its parent link readable.
        let parent = unsafe { (*token).parent };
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
    if !parent.is_null() {
        // SAFETY: caller guarantees `parent` is valid.
        unsafe {
            hew_cancel_token_retain_impl(parent);
            (*parent).children_total.fetch_add(1, Ordering::Relaxed);
        }
    }

    crate::recycle::boxed(
        &TOKENS,
        HewCancellationToken {
            refs: AtomicUsize::new(1),
            state: AtomicI32::new(HewCancellationState::Active as i32),
            reason: AtomicI32::new(0),
            parent,
            deadline_ns: AtomicI64::new(-1),
            observers: InlineMutex::new(smallvec::SmallVec::new()),
            children_total: AtomicI32::new(0),
        },
    )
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
        subscriptions += current.observers.lock().len();
        token = current.parent;
    }
    (tokens, subscriptions, refs)
}

/// Read the minimum explicit scope deadline in this retained ancestry.
pub(crate) unsafe fn token_deadline(
    mut token: *mut HewCancellationToken,
) -> crate::request_deadline::RequestDeadline {
    let mut deadline = crate::request_deadline::RequestDeadline::default();
    // SAFETY: each live token retains its parent until this borrow ends.
    while let Some(current) = unsafe { token.as_ref() } {
        deadline = deadline.earlier(crate::request_deadline::RequestDeadline::from_raw(
            current.deadline_ns.load(Ordering::Acquire),
        ));
        token = current.parent;
    }
    deadline
}

/// The token right above `token`, null for a root.
///
/// # Safety
/// `token` is live through this call.
pub(crate) unsafe fn token_parent(token: *const HewCancellationToken) -> *mut HewCancellationToken {
    // SAFETY: forwarded; the parent never changes.
    unsafe { (*token).parent }
}

/// A reference to a token, or to none.
#[derive(Debug)]
pub(crate) struct RetainedToken(*mut HewCancellationToken);

// SAFETY: a token is shared between threads through its reference count.
unsafe impl Send for RetainedToken {}

impl RetainedToken {
    /// # Safety
    /// `token` is null or live through this call.
    pub(crate) unsafe fn new(token: *mut HewCancellationToken) -> Self {
        // SAFETY: forwarded.
        unsafe { hew_cancel_token_retain_impl(token) };
        Self(token)
    }

    pub(crate) fn get(&self) -> *mut HewCancellationToken {
        self.0
    }

    /// The token, or null if it is cancelled or there is none.
    pub(crate) fn unless_cancelled(&self) -> *mut HewCancellationToken {
        // SAFETY: this holds a reference to a non-null token.
        if !self.0.is_null() && unsafe { cancel_token_is_requested_raw(self.0) } {
            std::ptr::null_mut()
        } else {
            self.0
        }
    }
}

impl Drop for RetainedToken {
    fn drop(&mut self) {
        // SAFETY: this holds the reference that it took.
        unsafe { hew_cancel_token_release_impl(self.0) };
    }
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
        let observers = {
            let mut registered = t.observers.lock();
            std::mem::take(&mut *registered)
                .into_iter()
                .filter_map(|entry| {
                    let observer = entry.observer.upgrade()?;
                    observer.clear_slot(entry.depth);
                    Some(observer)
                })
                .collect::<Vec<_>>()
        };
        for observer in observers {
            observer.wake();
        }
    }
}

// The timer wakes parked work; a safepoint must also observe the same expiry
// before a ready operation can outrun that callback.
unsafe fn poll_token_state(token: *mut HewCancellationToken) -> HewCancellationState {
    // SAFETY: the caller retains this token throughout the observation.
    let current = unsafe { &*token };
    if token_state(current) == HewCancellationState::Active
        && crate::request_deadline::RequestDeadline::from_raw(
            current.deadline_ns.load(Ordering::Acquire),
        )
        .expired()
    {
        // SAFETY: expiry publishes through the token's existing cancellation authority.
        unsafe { hew_cancel_token_cancel(token, crate::fault::HEW_FAULT_DEADLINE) };
    }
    token_state(current)
}

unsafe fn cancel_token_is_requested_raw(mut token: *mut HewCancellationToken) -> bool {
    while !token.is_null() {
        // SAFETY: the caller retains the token and each token retains its parent.
        let current = unsafe { &*token };
        // SAFETY: this token and its ancestry remain retained during the poll.
        if unsafe { poll_token_state(token) }.is_requested() {
            return true;
        }
        token = current.parent;
    }
    false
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
        unsafe { cancel_token_is_requested_raw(token) },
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
pub(crate) unsafe fn cancel_token_reason(mut token: *mut HewCancellationToken) -> i32 {
    let mut race_lost = 0;
    while !token.is_null() {
        // SAFETY: the caller retains the token and each token retains its parent.
        let current = unsafe { &*token };
        // SAFETY: this token and its ancestry remain retained during the poll.
        if unsafe { poll_token_state(token) }.is_requested() {
            let reason = current.reason.load(Ordering::Acquire);
            if reason != crate::fault::HEW_FAULT_RACE_LOST {
                return reason;
            }
            // Losing a race never masks cancellation of an enclosing operation.
            race_lost = reason;
        }
        token = current.parent;
    }
    race_lost
}
