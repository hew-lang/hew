//! Owning storage for checked structured tasks and lexical scopes.

use crate::cancel_token::{
    hew_cancel_token_cancel, hew_cancel_token_new_child, hew_cancel_token_release,
    hew_cancel_token_retain, HewCancellationToken,
};
use std::ptr;
use std::sync::atomic::{AtomicUsize, Ordering};
use std::sync::Mutex;

use crate::util::MutexExt;

#[path = "task_scope_checked.rs"]
pub mod checked;

/// Return the current context's active task scope (null if none).
pub(crate) fn current_task_scope() -> *mut HewTaskScope {
    let ctx = crate::execution_context::require_current_context();
    if ctx.is_null() {
        return ptr::null_mut();
    }
    // SAFETY: a non-null canonical context points to a live context slot owned
    // by the current dispatch/scope boundary.
    unsafe { (*ctx).task_scope }
}

/// Set the current task scope lane, returning the previous value.
///
/// # Safety
///
/// `scope` must be a valid pointer returned by [`checked::hew_checked_scope_new`], or null.
pub unsafe extern "C" fn hew_task_scope_set_current(scope: *mut HewTaskScope) -> *mut HewTaskScope {
    let ctx = crate::execution_context::require_current_context();
    if ctx.is_null() {
        return ptr::null_mut();
    }
    // SAFETY: a non-null canonical context points to a live context slot owned
    // by the current dispatch/scope boundary. Non-null scope is caller-owned and
    // valid per this function's contract.
    unsafe {
        let previous = (*ctx).task_scope;
        (*ctx).task_scope = scope;
        (*ctx).cancel_token = if scope.is_null() {
            ptr::null_mut()
        } else {
            (*scope).cancel_token
        };
        previous
    }
}

/// Scope, source handle and scheduler invocation retain independent references.
pub struct HewTask {
    refs: AtomicUsize,
    checked: Option<Mutex<checked::CheckedTaskState>>,
    scope: *mut HewTaskScope,
    cancel_token: *mut HewCancellationToken,
    prev: *mut HewTask,
    next: *mut HewTask,
}

impl std::fmt::Debug for HewTask {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("HewTask").finish_non_exhaustive()
    }
}

unsafe fn hew_task_new() -> *mut HewTask {
    Box::into_raw(Box::new(HewTask {
        refs: AtomicUsize::new(1),
        checked: None,
        scope: ptr::null_mut(),
        cancel_token: ptr::null_mut(),
        prev: ptr::null_mut(),
        next: ptr::null_mut(),
    }))
}

/// Release an owning task handle after its result has been consumed or drained.
/// # Safety
/// `task` is null or one live owning reference; it cannot be used afterwards.
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_task_free(task: *mut HewTask) {
    if !task.is_null() {
        // SAFETY: this public entry consumes one semantic task-handle edge.
        unsafe {
            checked::release_account(task);
            checked::release_holder(task);
        }
    }
}

unsafe fn release_task_ref(task: *mut HewTask) {
    if task.is_null() {
        return;
    }
    // SAFETY: caller transfers one independently retained task reference.
    if unsafe { &*task }.refs.fetch_sub(1, Ordering::AcqRel) != 1 {
        return;
    }
    // SAFETY: the live task handle retains its checked invocation state.
    if unsafe { &*task }.checked.is_some() {
        // SAFETY: the final reference retains metadata through account release.
        unsafe { checked::release_account(task) };
    }
    // SAFETY: the final reference exclusively owns allocation and token.
    let task = unsafe { Box::from_raw(task) };
    // SAFETY: this task owns its cancellation ancestry.
    unsafe { hew_cancel_token_release(task.cancel_token) };
}

unsafe fn hew_task_scope_spawn(scope: *mut HewTaskScope, task: *mut HewTask) {
    // SAFETY: the caller exclusively owns both pointers before publication.
    unsafe {
        (*task).scope = scope;
        (*task).cancel_token = hew_cancel_token_new_child((*scope).cancel_token);
        let mut children = (*scope).children.lock_or_recover();
        (*task).next = children.head;
        if let Some(head) = children.head.as_mut() {
            head.prev = task;
        }
        children.head = task;
    }
}

/// The children a scope holds until they settle or the scope drains.
#[derive(Debug)]
pub(crate) struct ScopeChildren {
    /// A doubly linked list of the tasks the scope holds a reference to.
    head: *mut HewTask,
    /// A drain owns every listed child; settled children stay listed for it.
    draining: bool,
    /// Faults from results released before the drain, which reports them.
    cleanup_fault: *mut crate::fault::HewFault,
}

// SAFETY: the mutex serializes the list; its tasks are reference-counted.
unsafe impl Send for ScopeChildren {}

impl ScopeChildren {
    /// Remove one listed task, transferring the scope's reference to the caller.
    ///
    /// # Safety
    /// `task` is listed in this scope.
    unsafe fn unlink(&mut self, task: *mut HewTask) {
        // SAFETY: listed tasks are live and their links belong to this list.
        unsafe {
            let (prev, next) = ((*task).prev, (*task).next);
            if prev.is_null() {
                self.head = next;
            } else {
                (*prev).next = next;
            }
            if let Some(next) = next.as_mut() {
                next.prev = prev;
            }
            (*task).prev = ptr::null_mut();
            (*task).next = ptr::null_mut();
        }
    }
}

unsafe fn free_scope_tasks(children: &mut ScopeChildren) {
    let mut task = std::mem::replace(&mut children.head, ptr::null_mut());
    while !task.is_null() {
        // SAFETY: the drained scope owns each linked task reference.
        unsafe {
            let next = (*task).next;
            release_task_ref(task);
            task = next;
        }
    }
}

/// Lexical scope lifetime; the checked drain owns result disposal and faults.
#[derive(Debug)]
pub struct HewTaskScope {
    /// Finished children leave this list from their worker or their last
    /// handle, so the list is shared with those threads.
    children: Mutex<ScopeChildren>,
    pub(crate) cancel_token: *mut HewCancellationToken,
    checked_deadline: *mut crate::coro_sleep::HewCoroSleep,
    pub(crate) actor_turn: crate::lifetime::live_actors::ActorIncarnation,
    pub(crate) rc_owner: Option<std::sync::Arc<crate::rc::RcAllocations>>,
    pub(crate) value_owner: Option<crate::owned_value_budget::ValueOwner>,
    /// The count of open scopes this one is part of, where the actor's own
    /// turn opened it. The actor outlives every scope of its turn.
    turn_scopes: *const std::sync::atomic::AtomicUsize,
    /// Its own code asked it to cancel its tasks, for a cancellation it read
    /// or a failure it drains. A cancellation of an outer scope alone does not
    /// set this.
    cancelled: std::sync::atomic::AtomicBool,
}

impl Drop for HewTaskScope {
    fn drop(&mut self) {
        // SAFETY: a completed checked drain leaves only the scope-owned timer/token.
        unsafe {
            crate::coro_sleep::hew_coro_sleep_free(self.checked_deadline);
            crate::fault::hew_fault_drop(
                self.children
                    .get_mut()
                    .unwrap_or_else(std::sync::PoisonError::into_inner)
                    .cleanup_fault,
            );
            hew_cancel_token_release(self.cancel_token);
        }
    }
}

/// Borrow the cancellation token until the scope's completed drain and close.
/// # Safety
/// `scope` is null or a live checked scope.
#[no_mangle]
pub unsafe extern "C" fn hew_task_scope_cancel_token(
    scope: *mut HewTaskScope,
) -> *mut HewCancellationToken {
    // SAFETY: the caller retains its optional scope for this borrow.
    unsafe { scope.as_ref() }.map_or(ptr::null_mut(), |scope| scope.cancel_token)
}
