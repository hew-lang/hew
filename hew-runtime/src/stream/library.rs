//! Sinks whose items a native library takes on a thread of its own.

use std::sync::{Arc, Mutex, Weak};
use std::task::{Context, Poll, Waker};

use super::{channel_sink_ptr, HewSink};
use crate::async_io::{HewAsyncIo, IoValue};
use crate::channel_core::ChannelCore;
use crate::shutdown::HostSource;
use crate::util::MutexExt;
use crate::wake::HewWaker;

/// The read half of a library sink. Its library takes each item's content, and
/// dropping it closes the sink to its senders.
#[derive(Debug)]
pub struct ContentReader {
    core: Arc<ChannelCore>,
    receipt: Option<DeliveryReceipt>,
    /// Closing the stream wakes senders even if delivery has already settled.
    _source: Arc<HostSource>,
}

/// The content ends before its end: a producer crashed, was cancelled, or left
/// an item unsent.
#[derive(Debug)]
pub struct Unfinished;

/// How far a library has come with a sink's content. Finishing the sink waits
/// for it.
#[derive(Debug, Default)]
pub struct Delivery {
    state: Mutex<DeliveryState>,
}

#[derive(Debug, Default)]
struct DeliveryState {
    settled: bool,
    timed_out: bool,
    finishing: Vec<Weak<HewAsyncIo>>,
}

impl Delivery {
    /// Complete `finish` once the library is done with the content.
    pub(crate) fn settle(&self, finish: &Arc<HewAsyncIo>) {
        let timed_out = {
            let mut state = self.state.lock_or_recover();
            if !state.settled {
                state.finishing.push(Arc::downgrade(finish));
                return;
            }
            state.timed_out
        };
        if timed_out {
            finish.complete(Err(crate::async_io::IoFailure::timed_out()));
        } else {
            finish.complete(Ok(IoValue::Count(0)));
        }
    }

    /// Nothing waits for the content any longer.
    pub(crate) fn release(&self) {
        let finishing = {
            let mut state = self.state.lock_or_recover();
            if state.settled {
                return;
            }
            state.settled = true;
            std::mem::take(&mut state.finishing)
        };
        for finish in finishing.iter().filter_map(Weak::upgrade) {
            finish.complete(Ok(IoValue::Count(0)));
        }
    }

    /// Delivery did not start before its deadline; fail waiting and future finishes.
    pub(crate) fn fail_timed_out(&self) {
        let finishing = {
            let mut state = self.state.lock_or_recover();
            if state.settled {
                return;
            }
            state.settled = true;
            state.timed_out = true;
            std::mem::take(&mut state.finishing)
        };
        for finish in finishing.iter().filter_map(Weak::upgrade) {
            finish.complete(Err(crate::async_io::IoFailure::timed_out()));
        }
    }
}

/// Held by the library until it is done with a sink's content: it delivered
/// all of it, or never will. Dropping it lets a finish return.
#[derive(Debug)]
pub struct DeliveryReceipt {
    delivery: Arc<Delivery>,
    /// Keep the source live until this receipt and the reader have woken their waiters.
    _source: Arc<HostSource>,
}

impl DeliveryReceipt {
    /// Report deadline expiry to any waiting or subsequent `finish()`.
    pub fn fail_timed_out(self) {
        self.delivery.fail_timed_out();
    }
}

impl Drop for DeliveryReceipt {
    fn drop(&mut self) {
        self.delivery.release();
    }
}

/// A sink of `capacity` content items and the half that reads them.
#[must_use]
pub fn content_sink(capacity: usize) -> (*mut HewSink, ContentReader) {
    let delivery = Arc::new(Delivery::default());
    let core = Arc::new(ChannelCore::delivering(capacity, Arc::clone(&delivery)));
    let source = Arc::new(HostSource::register());
    let reader = ContentReader {
        core: Arc::clone(&core),
        receipt: Some(DeliveryReceipt {
            delivery,
            _source: Arc::clone(&source),
        }),
        _source: source,
    };
    (channel_sink_ptr(core), reader)
}

impl ContentReader {
    /// The next item; `None` once every sender finished.
    pub fn poll_next(&self, cx: &mut Context<'_>) -> Poll<Option<Result<Vec<u8>, Unfinished>>> {
        let waker = Arc::new(cx.waker().clone());
        let descriptor = HewWaker {
            context: Arc::as_ptr(&waker).cast_mut().cast(),
            wake: wake_task,
            retain: retain_task,
            release: release_task,
        };
        // SAFETY: the descriptor's context is live for this call, and its
        // callbacks count references to the thread-safe task waker it holds.
        match unsafe { self.core.poll_recv_envelope(&descriptor) } {
            (0, _) => Poll::Pending,
            (1, item) => Poll::Ready(item.map(Ok)),
            (2, _) => Poll::Ready(None),
            _ => Poll::Ready(Some(Err(Unfinished))),
        }
    }

    /// Take the receipt out of the reader, which can then go before the
    /// content it read is delivered, but not after.
    #[must_use]
    pub fn take_receipt(&mut self) -> Option<DeliveryReceipt> {
        self.receipt.take()
    }
}

impl Drop for ContentReader {
    fn drop(&mut self) {
        self.core.close_stream();
    }
}

unsafe extern "C" fn wake_task(context: *mut std::ffi::c_void) {
    // SAFETY: the caller holds a reference to the task waker.
    unsafe { &*context.cast::<Waker>() }.wake_by_ref();
}

unsafe extern "C" fn retain_task(context: *mut std::ffi::c_void) {
    // SAFETY: the caller holds a reference to the task waker.
    unsafe { Arc::increment_strong_count(context.cast::<Waker>()) };
}

unsafe extern "C" fn release_task(context: *mut std::ffi::c_void) {
    // SAFETY: the caller gives up its reference to the task waker.
    unsafe { Arc::decrement_strong_count(context.cast::<Waker>()) };
}
