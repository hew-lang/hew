//! Timer-list payload ownership. The caller serializes list mutations.
use super::HewTimerCb;
use crate::timer_deadline::Deadline;
use std::ffi::{c_int, c_void};
use std::ptr;

#[path = "timer_index.rs"]
mod index;
pub(crate) use index::Index;
#[cfg(test)]
pub(crate) use index::ENTRY_VISITS;

// Count bucket-list node touches (head insertions and neighbour pointer hops)
// on the calling thread so O(1) tests also catch linear list scans.
#[cfg(test)]
thread_local! {
    pub(crate) static BUCKET_VISITS: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
}

#[derive(Clone, Copy, Debug)]
pub(super) enum Bucket {
    Near(usize),
    Far(usize),
    Overflow,
}

#[cfg(all(kani, hew_protocol_host))]
pub(super) type Live = crate::timer_index::Live<HewTimerEntry>;
#[cfg(not(all(kani, hew_protocol_host)))]
pub(super) type Live = Index<*mut HewTimerEntry>;

/// A single timer entry stored inside the wheel.
mod node {
    use super::{Bucket, Deadline, HewTimerCb};
    use std::ffi::{c_int, c_void};
    use std::ptr;

    #[repr(C)]
    #[derive(Debug)]
    pub struct HewTimerEntry {
        pub(in super::super) deadline_ms: u64,
        pub(in super::super) generation: u64,
        pub(in super::super) cb: Option<HewTimerCb>,
        pub(in super::super) data: *mut c_void,
        pub(in super::super) cancelled: c_int,
        pub(in super::super) fraction_ns: u32,
        pub(in super::super) bucket: Bucket,
        prev: *mut HewTimerEntry,
        next: *mut HewTimerEntry,
    }

    impl HewTimerEntry {
        pub(in super::super) fn new(
            deadline: Deadline,
            generation: u64,
            cb: Option<HewTimerCb>,
            data: *mut c_void,
        ) -> Self {
            Self {
                deadline_ms: deadline.millis,
                generation,
                cb,
                data,
                cancelled: 0,
                fraction_ns: deadline.fraction_ns,
                bucket: Bucket::Overflow,
                prev: ptr::null_mut(),
                next: ptr::null_mut(),
            }
        }

        pub(in super::super) fn deadline(&self) -> Deadline {
            Deadline {
                millis: self.deadline_ms,
                fraction_ns: self.fraction_ns,
            }
        }

        #[inline]
        pub(in super::super) fn prev_entry(&self) -> *mut Self {
            #[cfg(test)]
            super::BUCKET_VISITS.set(super::BUCKET_VISITS.get() + 1);
            self.prev
        }

        #[inline]
        pub(in super::super) fn next_entry(&self) -> *mut Self {
            #[cfg(test)]
            super::BUCKET_VISITS.set(super::BUCKET_VISITS.get() + 1);
            self.next
        }

        #[inline]
        pub(in super::super) fn set_prev(&mut self, prev: *mut Self) {
            self.prev = prev;
        }

        #[inline]
        pub(in super::super) fn set_next(&mut self, next: *mut Self) {
            self.next = next;
        }
    }
}

pub use node::HewTimerEntry;

// SAFETY: Entries are only accessed under the wheel's Mutex.
unsafe impl Send for HewTimerEntry {}

/// Free every entry in a linked list starting at `head`.
pub(super) fn free_entry_list(mut head: *mut HewTimerEntry) {
    while !head.is_null() {
        // SAFETY: each node was Box-allocated and is owned by the wheel.
        unsafe {
            let next = (*head).next_entry();
            drop(Box::from_raw(head));
            head = next;
        }
    }
}

/// Collected timer entry ready to fire outside the lock.
pub(super) struct ExpiredEntry {
    pub(super) cb: Option<HewTimerCb>,
    pub(super) data: *mut c_void,
    pub(super) cancelled: c_int,
    pub(super) raw: *mut HewTimerEntry,
}

// SAFETY: The raw pointer and data pointer are only used on the thread that
// collected them, after the lock is released.
unsafe impl Send for ExpiredEntry {}

/// Link a newly allocated or detached node at the head of its bucket.
pub(super) fn prepend(head: &mut *mut HewTimerEntry, entry: *mut HewTimerEntry, bucket: Bucket) {
    #[cfg(test)]
    BUCKET_VISITS.set(BUCKET_VISITS.get() + 1);
    // SAFETY: the wheel exclusively owns this node and the bucket under lock.
    unsafe {
        (*entry).bucket = bucket;
        (*entry).set_prev(ptr::null_mut());
        (*entry).set_next(*head);
        if !head.is_null() {
            (**head).set_prev(entry);
        }
        *head = entry;
    }
}

/// Recover the wheel's live pointer before touching a potentially stale handle.
pub(super) fn lookup(
    live: &Live,
    entry: *mut HewTimerEntry,
    generation: u64,
) -> Option<*mut HewTimerEntry> {
    let cur = *live.get(entry as usize)?;
    // SAFETY: the index owns this address until collection or removal under lock.
    (cur == entry && unsafe { (*cur).generation } == generation).then_some(cur)
}

fn unlink(head: &mut *mut HewTimerEntry, cur: *mut HewTimerEntry) {
    // SAFETY: cur is linked in this bucket and the wheel lock covers both neighbours.
    unsafe {
        let (prev, next) = ((*cur).prev_entry(), (*cur).next_entry());
        if prev.is_null() {
            *head = next;
        } else {
            (*prev).set_next(next);
        }
        if !next.is_null() {
            (*next).set_prev(prev);
        }
    }
}

/// Collect only due entries. A collected handle must already be stale when
/// the lock is released, even if the callback has not run yet.
pub(super) fn collect_expired_entries_at(
    head: &mut *mut HewTimerEntry,
    now: Deadline,
    expired: &mut Vec<ExpiredEntry>,
    live: &mut Live,
) {
    let mut cur = *head;
    while !cur.is_null() {
        // SAFETY: the bucket belongs to the wheel under its lock.
        unsafe {
            let next = (*cur).next_entry();
            if (*cur).deadline() <= now {
                unlink(head, cur);
                live.remove(cur as usize);
                expired.push(ExpiredEntry {
                    cb: (*cur).cb,
                    data: (*cur).data,
                    cancelled: (*cur).cancelled,
                    raw: cur,
                });
            }
            cur = next;
        }
    }
}

/// Only select a bucket after validating the handle under the wheel lock.
pub(super) fn remove_entry_from_list<'a>(
    head: impl FnOnce(Bucket) -> &'a mut *mut HewTimerEntry,
    live: &mut Live,
    entry: *mut HewTimerEntry,
    generation: u64,
) -> Option<*mut c_void> {
    let cur = lookup(live, entry, generation)?;
    live.remove(cur as usize);
    // SAFETY: lookup returned the wheel's live pointer under its lock.
    unlink(head(unsafe { (*cur).bucket }), cur);
    // SAFETY: the wheel just surrendered its only ownership of this node.
    Some(unsafe { Box::from_raw(cur) }.data)
}

/// Order a complete tick by exact deadline, then by the wheel's unique
/// registration generation. Cascading a bucket can reverse its list, so the
/// wheel calls this outside the lock for ordinary ticks and long gaps alike.
pub(super) fn order_expired_entries(expired: &mut [ExpiredEntry]) {
    expired.sort_unstable_by_key(|entry| {
        // SAFETY: each collected entry is unlinked and exclusively owned
        // until `fire_expired_entries` invokes its callback and frees it.
        let timer = unsafe { &*entry.raw };
        (timer.deadline(), timer.generation)
    });
}

pub(super) fn fire_expired_entries(expired: Vec<ExpiredEntry>) -> c_int {
    let mut total_fired: c_int = 0;
    for e in expired {
        // SAFETY: entry was unlinked from the wheel under the lock and is
        // exclusively owned.  The callback and data pointers are valid per
        // the caller's contract.
        unsafe {
            if e.cancelled == 0 {
                if let Some(cb) = e.cb {
                    cb(e.data);
                    total_fired += 1;
                }
            }
            drop(Box::from_raw(e.raw));
        }
    }

    total_fired
}
