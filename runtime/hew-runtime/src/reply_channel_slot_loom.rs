//! Loom models of a receiver that abandons a call while its handler ends,
//! compiled from the production slot against Loom's primitives.

mod sync {
    pub(super) use loom::cell::UnsafeCell;
    pub(super) use loom::sync::atomic::{AtomicBool, Ordering};
}

#[path = "reply_channel_slot.rs"]
#[allow(dead_code, reason = "the models drive a subset of the slot")]
#[expect(
    clippy::duplicate_mod,
    reason = "the models compile the production slot again against Loom's primitives"
)]
mod slot;

use loom::sync::atomic::{AtomicBool, AtomicUsize, Ordering};
use loom::sync::{Arc, Mutex};
use slot::ReplySlot;
use std::ptr;

/// How the handler ends the request.
#[derive(Clone, Copy, PartialEq)]
enum Ending {
    /// `hew_reply` with a value: deposits without the channel's lock.
    Replies,
    /// A failed, refused or crashed handler: an empty `hew_reply`.
    Fails,
    /// `hew_reply_channel_publish_cancelled`, which never checks for an
    /// earlier cancellation.
    Cancelled,
    /// The checked reply operation: deposits under the channel's lock.
    RepliesChecked,
}

/// The parts of a reply channel that order access to its slot.
struct Channel {
    slot: ReplySlot,
    cancelled: AtomicBool,
    refs: AtomicUsize,
    native: Mutex<()>,
    /// Destructions of the handler's reply value.
    destroyed: AtomicUsize,
}

// SAFETY: the channel shares its slot across threads as production does; Loom
// fails the model on any unordered access to the contents.
unsafe impl Send for Channel {}
// SAFETY: as above.
unsafe impl Sync for Channel {}

impl Channel {
    fn destroy(&self, value: *mut std::ffi::c_void) {
        if !value.is_null() {
            self.destroyed.fetch_add(1, Ordering::Relaxed);
        }
    }

    /// `hew_reply_channel_free`
    fn release(&self) {
        if self.refs.fetch_sub(1, Ordering::AcqRel) == 1 {
            // SAFETY: the last reference owns the slot.
            self.destroy(unsafe { self.slot.value() });
        }
    }

    fn end(&self, ending: Ending) {
        let value = ptr::dangling_mut::<u8>().cast();
        // SAFETY: this thread is the sole sender and publishes once.
        unsafe {
            match ending {
                Ending::RepliesChecked => {
                    let _native = self.native.lock().unwrap();
                    if self.cancelled.load(Ordering::Acquire) {
                        self.destroy(value);
                    } else {
                        self.slot.deposit(value, 1);
                        self.slot.publish();
                    }
                }
                Ending::Replies if self.cancelled.load(Ordering::Acquire) => self.destroy(value),
                Ending::Replies => {
                    self.slot.deposit(value, 1);
                    self.slot.publish();
                }
                Ending::Fails if self.cancelled.load(Ordering::Acquire) => {}
                Ending::Fails => {
                    self.slot.deposit(ptr::null_mut(), 0);
                    self.slot.publish();
                }
                Ending::Cancelled => {
                    self.cancelled.store(true, Ordering::Release);
                    self.slot.deposit(ptr::null_mut(), 0);
                    self.slot.publish();
                }
            }
        }
        self.release();
    }
}

#[cfg(not(target_vendor = "apple"))]
fn spawn_sender(body: impl FnOnce() + Send + 'static) -> loom::thread::JoinHandle<()> {
    loom::thread::spawn(body)
}

/// Loom reports a raced access by panicking in the sender's coroutine, and
/// unwinding that panic overflows the default 32 KiB stack on Apple targets.
/// `stack_size` counts `usize` words, not the bytes Loom documents. Other
/// targets keep the default: a custom size aborts the test binary on FreeBSD.
#[cfg(target_vendor = "apple")]
fn spawn_sender(body: impl FnOnce() + Send + 'static) -> loom::thread::JoinHandle<()> {
    const STACK_BYTES: usize = 1 << 20;
    loom::thread::Builder::new()
        .stack_size(STACK_BYTES / std::mem::size_of::<usize>())
        .spawn(body)
        .unwrap()
}

/// Run `ending` against a receiver that polls once, then abandons the channel
/// through `abandon`. The reply value is destroyed exactly once.
fn abandoned_during(ending: Ending, abandon: fn(&ReplySlot) -> *mut std::ffi::c_void) {
    loom::model(move || {
        let channel = Arc::new(Channel {
            slot: ReplySlot::new(),
            cancelled: AtomicBool::new(false),
            refs: AtomicUsize::new(2),
            native: Mutex::new(()),
            destroyed: AtomicUsize::new(0),
        });
        let sender = {
            let channel = channel.clone();
            spawn_sender(move || channel.end(ending))
        };
        if channel.slot.is_ready() {
            // SAFETY: the sole receiver has seen publication.
            channel.destroy(unsafe { channel.slot.take() }.0);
        }
        // `cancel_take_release`
        let detached = {
            let _native = channel.native.lock().unwrap();
            channel.cancelled.store(true, Ordering::Release);
            abandon(&channel.slot)
        };
        channel.destroy(detached);
        channel.release();
        sender.join().unwrap();
        let carries_value = matches!(ending, Ending::Replies | Ending::RepliesChecked);
        assert_eq!(
            channel.destroyed.load(Ordering::Relaxed),
            usize::from(carries_value)
        );
    });
}

fn production_abandon(slot: &ReplySlot) -> *mut std::ffi::c_void {
    // SAFETY: the model's receiver is the only one.
    unsafe { slot.abandon() }.0
}

#[test]
fn abandoning_during_a_reply_destroys_it_once() {
    abandoned_during(Ending::Replies, production_abandon);
}

#[test]
fn abandoning_during_a_failed_end_leaves_the_slot_to_its_sender() {
    abandoned_during(Ending::Fails, production_abandon);
}

#[test]
fn abandoning_during_a_cancelled_end_leaves_the_slot_to_its_sender() {
    abandoned_during(Ending::Cancelled, production_abandon);
}

#[test]
fn abandoning_during_a_checked_reply_destroys_it_once() {
    abandoned_during(Ending::RepliesChecked, production_abandon);
}

/// The channel's lock alone does not order a receiver against a plain sender.
#[test]
#[should_panic(expected = "Causality violation")]
fn emptying_an_unpublished_slot_races_its_sender() {
    abandoned_during(Ending::Cancelled, |slot| {
        // SAFETY: deliberately not upheld; Loom reports the unordered access.
        unsafe { slot.take() }.0
    });
}
