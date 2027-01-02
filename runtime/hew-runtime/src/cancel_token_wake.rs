//! Retained wake subscriptions to the existing cancellation-token tree.

use super::{hew_cancel_token_release, hew_cancel_token_retain, HewCancellationToken};
use crate::wake::{HewWaker, OwnedWaker};
use std::sync::atomic::{AtomicUsize, Ordering};
use std::sync::Arc;

/// One subscription to a token. A request on the token or an ancestor sweeps
/// down to it. It retains the token, which in turn retains every ancestor,
/// and one stable readiness target.
#[derive(Debug)]
pub struct HewCancelObserver {
    token: *mut HewCancellationToken,
    waker: OwnedWaker,
    /// This observer's index in the token's list, read and written only under
    /// that token's lock.
    slot: AtomicUsize,
}

// SAFETY: the observer retains its thread-safe token and readiness descriptor;
// its slot is synchronized by the token's lock.
unsafe impl Send for HewCancelObserver {}
// SAFETY: waking and releasing the retained descriptor obey its shared contract.
unsafe impl Sync for HewCancelObserver {}

impl HewCancelObserver {
    pub(super) fn wake(&self) {
        self.waker.wake();
    }
}

impl Drop for HewCancelObserver {
    fn drop(&mut self) {
        // SAFETY: this consumes the reference acquired when observing.
        unsafe { hew_cancel_token_release(self.token) };
    }
}

/// Subscribe a readiness target to cancellation of a token or any ancestor.
/// An already-requested cancellation wakes immediately. Notifications may
/// coalesce; callers inspect the token after every wake.
///
/// # Safety
/// `token` must be null or a live token. `waker` must point to a valid retained
/// descriptor obeying [`HewWaker`]'s contract throughout this call.
pub unsafe extern "C" fn hew_cancel_observe(
    token: *mut HewCancellationToken,
    waker: *const HewWaker,
) -> *mut HewCancelObserver {
    if waker.is_null() {
        return std::ptr::null_mut();
    }
    // SAFETY: the caller keeps both inputs live; these references own their
    // lifetimes after this call returns.
    let retained = unsafe { OwnedWaker::retain(&*waker) };
    // SAFETY: the caller supplies a live token or null.
    unsafe { hew_cancel_token_retain(token) };
    let observer = Arc::into_raw(crate::recycle::arc(
        &OBSERVERS,
        HewCancelObserver {
            token,
            waker: retained,
            slot: AtomicUsize::new(0),
        },
    ));
    // SAFETY: the subscription retains its token.
    let requested = unsafe { token.as_ref() }.is_some_and(|token| {
        let mut below = token.below.lock();
        // SAFETY: the subscription is live and this lock guards its slot.
        unsafe { &(*observer).slot }.store(below.observers.len(), Ordering::Relaxed);
        below.observers.push(observer);
        // The same lock serializes registration with the cancellation sweep.
        // A request that has marked this token is observed here; any other
        // has yet to sweep it and finds the new subscription.
        token.reached_reason() != 0
    });
    if requested {
        // SAFETY: the caller has not received the subscription yet.
        unsafe { (*observer).wake() };
    }
    observer.cast_mut()
}

/// Detach a cancellation subscription and release its retained references.
/// An already-dispatched wake may still run against its own retained target;
/// it can never access coroutine-frame storage.
///
/// # Safety
/// `observer` must be null or an owned observer returned by
/// [`hew_cancel_observe`], released exactly once without concurrent access.
pub unsafe extern "C" fn hew_cancel_unobserve(observer: *mut HewCancelObserver) {
    if observer.is_null() {
        return;
    }
    // SAFETY: caller transfers the sole subscription handle, which stays live
    // until it has left the token's list.
    let observer = unsafe { Arc::from_raw(observer) };
    // SAFETY: the subscription retains its token.
    if let Some(token) = unsafe { observer.token.as_ref() } {
        let mut below = token.below.lock();
        let slot = observer.slot.load(Ordering::Relaxed);
        let removed = below.observers.swap_remove(slot);
        debug_assert_eq!(removed, Arc::as_ptr(&observer));
        if let Some(moved) = below.observers.get(slot) {
            // SAFETY: a registered observer is live under this lock.
            unsafe { &(**moved).slot }.store(slot, Ordering::Relaxed);
        }
    }
    // Off the token's list: a unique observer retires its block.
    crate::recycle::release_arc(&OBSERVERS, observer);
}

/// Whether `observer` has no concurrent cancellation-sweep clones and its
/// cancellation token has not fired.
///
/// # Safety
/// `observer` must be null or a live observer returned by [`hew_cancel_observe`].
#[inline]
pub(crate) unsafe fn cancel_observer_is_exclusive(observer: *const HewCancelObserver) -> bool {
    if observer.is_null() {
        return true;
    }
    // SAFETY: `observer` came from `Arc::into_raw` and remains live until
    // `hew_cancel_unobserve`; `ManuallyDrop` reads `strong_count` without
    // modifying it.
    let borrowed = std::mem::ManuallyDrop::new(unsafe { Arc::from_raw(observer) });
    if Arc::strong_count(&borrowed) != 1 {
        return false;
    }
    // SAFETY: `observer` retains its token until drop.
    unsafe { borrowed.token.as_ref() }.is_none_or(|token| token.reached_reason() == 0)
}

thread_local! {
    /// Retired observer blocks, reused by the next subscription on this thread.
    static OBSERVERS: crate::recycle::ArcCache<HewCancelObserver> =
        const { crate::recycle::ArcCache::new() };
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::cancel_token::{
        ancestry_load, cancel_token_reason, hew_cancel_token_cancel, hew_cancel_token_is_requested,
        hew_cancel_token_move, hew_cancel_token_new_child, token_deadline,
    };
    use crate::fault::{HEW_FAULT_DEADLINE, HEW_FAULT_RACE_LOST};
    use crate::request_deadline::RequestDeadline;
    use crate::wake::blocking::Readiness;

    #[test]
    fn ancestor_cancellation_wakes_descendant_and_detaches_without_retaining_tree() {
        let (ready, waker) = Readiness::new();
        // SAFETY: this test owns the complete token tree and observer handles.
        unsafe {
            let root = hew_cancel_token_new_child(std::ptr::null_mut());
            let child = hew_cancel_token_new_child(root);
            let observer = hew_cancel_observe(child, waker.descriptor());
            hew_cancel_token_release(child);
            hew_cancel_token_cancel(root, 1);
            assert!(ready.take_ready());
            hew_cancel_unobserve(observer);
            assert!((*root).below.lock().observers.is_empty());
            hew_cancel_token_release(root);
        }
        assert_eq!(Arc::strong_count(&ready), 2);
    }

    #[test]
    fn cancellation_wakes_inline_and_spilled_subscriptions_after_detach() {
        for count in [1, 4] {
            let (detached, detached_waker) = Readiness::new();
            // SAFETY: the fixture owns the token and every subscription handle.
            unsafe {
                let token = hew_cancel_token_new_child(std::ptr::null_mut());
                let observer = hew_cancel_observe(token, detached_waker.descriptor());
                hew_cancel_unobserve(observer);
                let subscriptions: Vec<_> = (0..count)
                    .map(|_| {
                        let (ready, waker) = Readiness::new();
                        let observer = hew_cancel_observe(token, waker.descriptor());
                        (ready, waker, observer)
                    })
                    .collect();
                // Detach from the spilled list as well as from its inline form.
                if count > 1 {
                    let observer = hew_cancel_observe(token, detached_waker.descriptor());
                    hew_cancel_unobserve(observer);
                }
                hew_cancel_token_cancel(token, 1);
                assert!(!detached.take_ready());
                for (ready, waker, observer) in subscriptions {
                    assert!(ready.take_ready());
                    hew_cancel_unobserve(observer);
                    drop(waker);
                    assert_eq!(Arc::strong_count(&ready), 1);
                }
                assert!((*token).below.lock().observers.is_empty());
                hew_cancel_token_release(token);
            }
            drop(detached_waker);
            assert_eq!(Arc::strong_count(&detached), 1);
        }
    }

    #[test]
    fn already_cancelled_ancestor_notifies_registration() {
        let (ready, waker) = Readiness::new();
        // SAFETY: every token and observer is locally owned until released.
        unsafe {
            let root = hew_cancel_token_new_child(std::ptr::null_mut());
            let child = hew_cancel_token_new_child(root);
            hew_cancel_token_cancel(root, 1);
            let observer = hew_cancel_observe(child, waker.descriptor());
            assert!(ready.take_ready());
            hew_cancel_unobserve(observer);
            hew_cancel_token_release(child);
            hew_cancel_token_release(root);
        }
    }

    #[test]
    fn detached_wait_is_not_notified_by_later_cancellation() {
        let (ready, waker) = Readiness::new();
        // SAFETY: locally owned token and observer, with a live waker.
        unsafe {
            let token = hew_cancel_token_new_child(std::ptr::null_mut());
            let observer = hew_cancel_observe(token, waker.descriptor());
            hew_cancel_unobserve(observer);
            hew_cancel_token_cancel(token, 1);
            assert!(!ready.take_ready());
            hew_cancel_token_release(token);
        }
        assert_eq!(Arc::strong_count(&ready), 2);
    }

    #[test]
    fn a_shared_token_detaches_in_any_order_and_wakes_the_rest() {
        const COUNT: usize = 500;
        // SAFETY: this test owns the complete token tree and every observer handle.
        unsafe {
            let root = hew_cancel_token_new_child(std::ptr::null_mut());
            let token = hew_cancel_token_new_child(root);
            let entries: Vec<_> = (0..COUNT)
                .map(|_| {
                    let (ready, waker) = Readiness::new();
                    let observer = hew_cancel_observe(token, waker.descriptor());
                    (ready, observer)
                })
                .collect();
            // Detach the even ones in reverse: from the end, middle and front.
            let mut rest = Vec::with_capacity(COUNT / 2);
            for (i, (ready, observer)) in entries.into_iter().enumerate().rev() {
                if i % 2 == 0 {
                    hew_cancel_unobserve(observer);
                    assert!(!ready.take_ready());
                    assert_eq!(Arc::strong_count(&ready), 1);
                } else {
                    rest.push((ready, observer));
                }
            }
            assert_eq!((*token).below.lock().observers.len(), COUNT / 2);
            hew_cancel_token_cancel(root, 1);
            for (ready, observer) in rest {
                assert!(ready.take_ready());
                hew_cancel_unobserve(observer);
                assert_eq!(Arc::strong_count(&ready), 1);
            }
            assert!((*token).below.lock().observers.is_empty());
            hew_cancel_token_release(token);
            assert!((*root).below.lock().first_child.is_null());
            hew_cancel_token_release(root);
        }
    }

    #[test]
    fn children_leave_their_parent_in_any_order() {
        // SAFETY: this test owns every token.
        unsafe {
            let root = hew_cancel_token_new_child(std::ptr::null_mut());
            let children: [_; 4] = std::array::from_fn(|_| hew_cancel_token_new_child(root));
            // The middle, then the front and the end of the list.
            for index in [1, 3, 0] {
                hew_cancel_token_release(children[index]);
            }
            assert_eq!((*root).below.lock().first_child, children[2]);
            hew_cancel_token_cancel(root, 1);
            assert_eq!(hew_cancel_token_is_requested(children[2]), 1);
            hew_cancel_token_release(children[2]);
            assert!((*root).below.lock().first_child.is_null());
            hew_cancel_token_release(root);
        }
    }

    /// The last release of a child waits for its parent's lock to leave the
    /// list. A sweep that holds the lock then must not take the child back.
    #[test]
    fn a_sweep_passes_over_a_child_that_is_being_released() {
        // SAFETY: this test owns both tokens; the child stays allocated until
        // it has left the list, which needs the lock held here.
        unsafe {
            let parent = hew_cancel_token_new_child(std::ptr::null_mut());
            let child = hew_cancel_token_new_child(parent);
            let below = (*parent).below.lock();
            let address = child as usize;
            let release = std::thread::spawn(move || {
                // SAFETY: the test hands this thread the only reference.
                hew_cancel_token_release(address as *mut HewCancellationToken);
            });
            while (*child).refs.load(Ordering::Acquire) != 0 {
                std::thread::yield_now();
            }
            assert_eq!(below.first_child, child);
            let mut sweep = crate::cancel_token::Sweep::default();
            sweep.visit(&below);
            assert!(sweep.pending.is_empty());
            drop(below);
            release.join().unwrap();
            assert!((*parent).below.lock().first_child.is_null());
            hew_cancel_token_release(parent);
        }
    }

    #[test]
    fn a_subscriber_is_not_registered_with_its_ancestors() {
        let (ready, waker) = Readiness::new();
        // SAFETY: this test owns every token and the observer.
        unsafe {
            let root = hew_cancel_token_new_child(std::ptr::null_mut());
            let mut leaf = root;
            for _ in 0..1000 {
                let child = hew_cancel_token_new_child(leaf);
                hew_cancel_token_release(leaf);
                leaf = child;
            }
            let observer = hew_cancel_observe(leaf, waker.descriptor());
            assert_eq!(ancestry_load(leaf).1, 1);
            hew_cancel_token_cancel(root, 1);
            assert!(ready.take_ready());
            hew_cancel_unobserve(observer);
            hew_cancel_token_release(leaf);
        }
    }

    #[test]
    fn each_request_above_a_token_wakes_it_and_the_nearest_reason_wins() {
        let (ready, waker) = Readiness::new();
        // SAFETY: this test owns every token and the observer.
        unsafe {
            let root = hew_cancel_token_new_child(std::ptr::null_mut());
            let middle = hew_cancel_token_new_child(root);
            let leaf = hew_cancel_token_new_child(middle);
            let observer = hew_cancel_observe(leaf, waker.descriptor());
            hew_cancel_token_cancel(middle, HEW_FAULT_RACE_LOST);
            assert!(ready.take_ready());
            assert_eq!(cancel_token_reason(leaf), HEW_FAULT_RACE_LOST);
            // A lost race does not hide the enclosing cancellation.
            hew_cancel_token_cancel(root, 7);
            assert!(ready.take_ready());
            assert_eq!(cancel_token_reason(leaf), 7);
            let late = hew_cancel_token_new_child(leaf);
            assert_eq!(cancel_token_reason(late), 7);
            // A nearer boundary's own reason comes first.
            hew_cancel_token_cancel(leaf, 9);
            assert!(ready.take_ready());
            assert_eq!(cancel_token_reason(late), 9);
            assert_eq!(cancel_token_reason(middle), 7);
            hew_cancel_token_cancel(leaf, 10);
            assert!(!ready.take_ready());
            hew_cancel_unobserve(observer);
            for token in [late, leaf, middle, root] {
                hew_cancel_token_release(token);
            }
        }
    }

    #[test]
    fn a_moved_token_follows_its_new_parent_alone() {
        let (ready, waker) = Readiness::new();
        // SAFETY: this test owns every token and the observer.
        unsafe {
            let first = hew_cancel_token_new_child(std::ptr::null_mut());
            (*first).set_deadline(RequestDeadline::from_raw(0));
            let second = hew_cancel_token_new_child(std::ptr::null_mut());
            let body = hew_cancel_token_new_child(first);
            let own = hew_cancel_token_new_child(body);
            let own_deadline = RequestDeadline::from_raw(i64::MAX - 1);
            (*own).set_deadline(own_deadline);
            let task = hew_cancel_token_new_child(own);
            let sibling = hew_cancel_token_new_child(first);
            let observer = hew_cancel_observe(task, waker.descriptor());
            hew_cancel_token_cancel(first, 7);
            assert!(ready.take_ready());
            assert_eq!(cancel_token_reason(task), 7);

            // Neither the request nor the deadline of the former parent stays.
            hew_cancel_token_move(body, second);
            assert_eq!(cancel_token_reason(task), 0);
            assert_eq!(
                crate::cancel_token::token_deadline(task).raw(),
                own_deadline.raw()
            );
            assert!(!ready.take_ready());
            assert!(crate::cancel_token::descends_from(task, second));
            assert!(!crate::cancel_token::descends_from(task, first));
            assert_eq!(cancel_token_reason(sibling), 7);

            hew_cancel_token_cancel(second, 8);
            assert!(ready.take_ready());
            assert_eq!(cancel_token_reason(task), 8);

            // Under a cancelled parent, the move itself says so.
            hew_cancel_token_move(body, std::ptr::null_mut());
            assert_eq!(cancel_token_reason(task), 0);
            assert!(!ready.take_ready());
            hew_cancel_token_move(body, second);
            assert!(ready.take_ready());
            assert_eq!(cancel_token_reason(task), 8);

            // Its own request stays with it.
            hew_cancel_token_cancel(body, 9);
            hew_cancel_token_move(body, std::ptr::null_mut());
            assert_eq!(cancel_token_reason(task), 9);

            hew_cancel_unobserve(observer);
            for token in [task, own, body, sibling, second, first] {
                hew_cancel_token_release(token);
            }
        }
    }

    #[test]
    fn a_token_moved_below_itself_becomes_a_root() {
        // SAFETY: this test owns every token.
        unsafe {
            let reader = hew_cancel_token_new_child(std::ptr::null_mut());
            let body = hew_cancel_token_new_child(reader);
            let task = hew_cancel_token_new_child(body);
            hew_cancel_token_move(body, task);
            assert!(crate::cancel_token::descends_from(task, body));
            assert!(!crate::cancel_token::descends_from(body, task));
            hew_cancel_token_cancel(reader, 7);
            assert_eq!(cancel_token_reason(task), 0);
            hew_cancel_token_cancel(body, 8);
            assert_eq!(cancel_token_reason(task), 8);
            for token in [task, body, reader] {
                hew_cancel_token_release(token);
            }
        }
    }

    #[test]
    fn a_descendant_poll_publishes_an_ancestors_expiry() {
        let (ready, waker) = Readiness::new();
        // SAFETY: this test owns every token and the observer.
        unsafe {
            let root = hew_cancel_token_new_child(std::ptr::null_mut());
            let scope = hew_cancel_token_new_child(root);
            (*scope).set_deadline(RequestDeadline::from_raw(0));
            let middle = hew_cancel_token_new_child(scope);
            let leaf = hew_cancel_token_new_child(middle);
            let observer = hew_cancel_observe(middle, waker.descriptor());
            assert_eq!(token_deadline(leaf), RequestDeadline::from_raw(0));
            assert_eq!(cancel_token_reason(leaf), HEW_FAULT_DEADLINE);
            assert!(ready.take_ready());
            assert_eq!(cancel_token_reason(scope), HEW_FAULT_DEADLINE);
            assert_eq!(cancel_token_reason(root), 0);
            hew_cancel_unobserve(observer);
            for token in [leaf, middle, scope, root] {
                hew_cancel_token_release(token);
            }
        }
    }
}
