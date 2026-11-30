//! How a shutdown request ends the waits parked on in-memory pipes
//! (HEW-SPEC-2026 §5.9.3).
//!
//! A pipe is listed the first time one of its ends parks and stays listed
//! until it is dropped. A request that takes effect wakes the waits on every
//! listed pipe, in the order they were listed; each then finds its own wait
//! ended. Listing precedes that check, so a wait that parks as the request
//! takes effect is either woken or sees it.

use super::ChannelCore;
use crate::util::MutexExt;
use std::collections::BTreeMap;
use std::sync::atomic::{AtomicU64, Ordering};
use std::sync::{Arc, Mutex, Weak};

const SHARDS: u8 = 16;

static LISTED: [Mutex<BTreeMap<u64, Weak<ChannelCore>>>; SHARDS as usize] =
    [const { Mutex::new(BTreeMap::new()) }; SHARDS as usize];

/// The listing of the last pipe that was listed; zero is none.
static LAST_LISTING: AtomicU64 = AtomicU64::new(0);

fn shard(listing: u64) -> &'static Mutex<BTreeMap<u64, Weak<ChannelCore>>> {
    &LISTED[usize::from(u8::try_from(listing % u64::from(SHARDS)).unwrap_or(0))]
}

/// Wake every wait parked on a pipe; a request has taken effect.
pub(crate) fn wake_parked_waits() {
    let mut listed = BTreeMap::new();
    for shard in &LISTED {
        // Upgrade under the lock, wake and release outside it: dropping the
        // last reference takes this lock.
        listed.extend(
            shard
                .lock_or_recover()
                .iter()
                .filter_map(|(listing, core)| Some((*listing, core.upgrade()?))),
        );
    }
    for core in listed.into_values() {
        core.wake_ends();
    }
}

impl ChannelCore {
    /// A pipe whose waits a shutdown request leaves alone: it carries no
    /// stream of the program's, only a condition an operation waits out.
    #[cfg(windows)]
    pub(crate) fn outliving_close(capacity: usize) -> Self {
        let mut core = Self::new(capacity);
        core.outlives_close = true;
        core
    }

    /// A pipe whose content a native library delivers.
    #[cfg(not(target_arch = "wasm32"))]
    pub(crate) fn delivering(
        capacity: usize,
        delivery: Arc<crate::stream::library::Delivery>,
    ) -> Self {
        let mut core = Self::new(capacity);
        core.delivery = Some(delivery);
        core
    }

    /// How far a native library has come with this pipe's content.
    #[cfg(not(target_arch = "wasm32"))]
    pub(crate) fn delivery(&self) -> Option<&Arc<crate::stream::library::Delivery>> {
        self.delivery.as_ref()
    }

    /// The last sink of content a library delivers goes unfinished: the
    /// content ends after what was accepted of it, before its end.
    #[cfg(not(target_arch = "wasm32"))]
    pub(crate) fn leave_unfinished(&self) {
        if self.delivery.is_some() && self.locked().sink_handles == 1 {
            self.fault_close(0);
        }
    }

    /// Complete `finish` once the library delivered this finished pipe's
    /// content, or will deliver no more of it.
    #[cfg(not(target_arch = "wasm32"))]
    pub(crate) fn settle(&self, finish: &Arc<crate::async_io::HewAsyncIo>) {
        if let Some(delivery) = &self.delivery {
            if self.locked().sink_fault {
                delivery.release();
            }
            delivery.settle(finish);
        }
    }

    /// Whether a shutdown request ended a receive that found no item.
    pub(crate) fn receive_ended(self: &Arc<Self>) -> bool {
        self.wait_ended(|inner| inner.queue.is_empty())
    }

    /// Whether a shutdown request ended a send that found no room.
    pub(crate) fn send_ended(self: &Arc<Self>) -> bool {
        let ended = self
            .wait_ended(|inner| !inner.actor_stream_bound && inner.queue.len() >= inner.capacity);
        // A library delivers a whole; an item that went nowhere breaks it.
        #[cfg(not(target_arch = "wasm32"))]
        if ended && self.delivery.is_some() {
            self.locked().unsent = true;
        }
        ended
    }

    /// Whether a turn's `yield`s feed this pipe. A yield has no outcome to
    /// report an ended wait through: the turn finishes.
    pub(crate) fn carries_a_turns_yields(&self) -> bool {
        self.locked().actor_stream_bound
    }

    pub(crate) fn is_empty(&self) -> bool {
        self.locked().queue.is_empty()
    }

    fn wait_ended(self: &Arc<Self>, parked: impl FnOnce(&super::Inner) -> bool) -> bool {
        if self.outlives_close {
            return false;
        }
        if self.listed.load(Ordering::Acquire) == 0 {
            let listing = LAST_LISTING.fetch_add(1, Ordering::AcqRel) + 1;
            // A wait that finds the pipe listed is in the reach of the sweep.
            let mut listings = shard(listing).lock_or_recover();
            let listed =
                self.listed
                    .compare_exchange(0, listing, Ordering::AcqRel, Ordering::Acquire);
            if listed.is_ok() {
                listings.insert(listing, Arc::downgrade(self));
            }
        }
        crate::program_end::request_took_effect() && parked(&self.locked())
    }

    fn wake_ends(&self) {
        let (consumer, producers) = {
            let mut inner = self.locked();
            (
                inner.native_consumer.take(),
                std::mem::take(&mut inner.native_producers),
            )
        };
        if let Some(consumer) = consumer.and_then(super::NativeRegistration::into_waker) {
            consumer.wake();
        }
        Self::wake_native(producers);
    }

    /// Withdraw a dropped pipe.
    pub(super) fn unlist(&mut self) {
        let listing = *self.listed.get_mut();
        if listing != 0 {
            shard(listing).lock_or_recover().remove(&listing);
        }
    }
}
