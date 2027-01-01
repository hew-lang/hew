//! A stream retains the ordinary checked generator and its polling invocation.

use super::{HewStream, Item, StreamBacking};
use crate::actor_native::wait_graph::Alternatives;
use crate::coro_state::{self, CoroStatus, HewCoroState};
use crate::generator_checked::{self, HewCheckedGenerator};
use crate::vec::HewValueLayout;
use std::ffi::c_void;
use std::ptr;

#[derive(Debug, PartialEq)]
enum Progress {
    Running,
    /// It published an item that nothing has taken.
    Yielded,
    Done,
}

#[derive(Debug)]
pub(super) struct GeneratorStream {
    pub(super) generator: *mut HewCheckedGenerator,
    layout: HewValueLayout,
    polling: *mut HewCoroState,
    released: bool,
    progress: Progress,
    owner: Option<crate::owned_value_budget::ValueOwner>,
    _code: crate::code_owner::CodeRoot,
}

// SAFETY: source admission proves Send for every captured value; polling is exclusive.
unsafe impl Send for GeneratorStream {}

impl GeneratorStream {
    /// Poll for the item that `parent` waits on, or once for a `try_recv` where
    /// `parent` is null.
    pub(super) unsafe fn poll_native(&mut self, parent: *mut HewCoroState) -> i32 {
        let kind = if parent.is_null() {
            generator_checked::Poll::Try
        } else {
            generator_checked::Poll::Read
        };
        // SAFETY: forwarded.
        unsafe { self.poll_for(parent, kind) }
    }

    /// Poll for a selection, which may give up and leave the body waiting.
    pub(super) unsafe fn poll_select(&mut self, parent: *mut HewCoroState) -> i32 {
        // SAFETY: forwarded.
        unsafe { self.poll_for(parent, generator_checked::Poll::Try) }
    }

    unsafe fn poll_for(&mut self, parent: *mut HewCoroState, kind: generator_checked::Poll) -> i32 {
        if self.progress == Progress::Yielded {
            return 1;
        }
        let tries = parent.is_null();
        let parent = if tries {
            // A `try_recv` runs the body as its reader would, under the reader's
            // deadline, but the stream takes the wake that the reader does not
            // wait for.
            let reader = crate::turn_poll::published_invocation();
            // SAFETY: the exclusive stream loan retains this polling
            // invocation, and a published reader is live while its code runs.
            unsafe {
                if reader.is_null() {
                    coro_state::unbind_consumer(self.polling);
                } else {
                    coro_state::rebind_consumer(self.polling, reader);
                }
                (*self.polling).execution_mut().request_deadline =
                    crate::request_deadline::RequestDeadline::current();
            };
            self.polling
        } else {
            parent
        };
        // The reader goes on without the wait a `try_recv` leaves behind, so
        // that wait must not count as the reader's.
        // SAFETY: the polling invocation is live, and the collection ends with
        // this call.
        let _collecting = tries.then(|| unsafe { Alternatives::begin(parent) });
        // SAFETY: the unique Stream loan retains the generator and polling parent.
        let status = unsafe { generator_checked::poll(self.generator, parent, kind) };
        if status == CoroStatus::Yielded as i32 {
            self.progress = Progress::Yielded;
            1
        } else if status == CoroStatus::Complete as i32 {
            self.progress = Progress::Done;
            2
        } else if status == CoroStatus::Pending as i32 {
            0
        } else {
            3
        }
    }

    /// End a read that its reader's scope cancelled, dropping an item that it
    /// published but didn't take. More polls drain what the body left.
    pub(super) unsafe fn cancel(&mut self, parent: *mut HewCoroState) {
        self.progress = Progress::Done;
        // SAFETY: the unique Stream loan retains the generator and its reader.
        unsafe { generator_checked::hew_checked_generator_poll(self.generator, parent, true) };
    }

    pub(super) unsafe fn take_native(&mut self, out: *mut c_void) -> bool {
        if self.progress != Progress::Yielded {
            return false;
        }
        // SAFETY: the published generator output moves directly into its caller's exact typed slot.
        unsafe { generator_checked::hew_checked_generator_take(self.generator, out) };
        self.progress = Progress::Running;
        true
    }

    pub(super) fn owner(&self) -> Option<crate::owned_value_budget::ValueOwner> {
        self.owner.clone()
    }

    pub(super) unsafe fn visit(
        &mut self,
        visitor: *const hew_cabi::managed::HewManagedStorageVisitor,
    ) -> i32 {
        use hew_cabi::managed::{visit_value, HewManagedWalkKind, DESCEND, SKIP_DESCENDANTS};
        // SAFETY: this provider retains its immutable compiler descriptor and stable Box.
        unsafe {
            let bytes = match crate::owned_value_budget::visit::slot_bytes(&self.layout) {
                Ok(bytes) => bytes,
                Err(status) => return status,
            };
            match crate::owned_value_budget::visit::storage(
                visitor,
                std::ptr::from_ref(self).cast(),
                bytes,
            ) {
                DESCEND => {}
                SKIP_DESCENDANTS => return 0,
                failure => return failure,
            }
            let status = visit_value(&self.layout, (&raw const self.generator).cast(), visitor);
            if status == 0 && (*visitor).kind == HewManagedWalkKind::CommitTransfer {
                self.owner = crate::owned_value_budget::transfer::destination_owner(visitor);
            }
            status
        }
    }

    pub(super) unsafe fn expand_release(
        &mut self,
        pending: &mut Vec<crate::release_walker::ReleaseItem>,
    ) {
        use crate::release_walker::ReleaseItem;
        unsafe fn keep_provider(_pointer: *mut c_void) {}
        // SAFETY: the cursor pins this provider and its descriptor until all children drain.
        let bytes = unsafe { crate::owned_value_budget::visit::slot_bytes(&self.layout) }
            .expect("checked generator stream descriptor");
        pending.push(ReleaseItem::ManagedBacking {
            pointer: std::ptr::from_mut(self).cast(),
            bytes,
            free: keep_provider,
        });
        pending.extend(
            self.owned_values()
                .into_iter()
                .map(|(slot, layout)| ReleaseItem::Value { slot, layout }),
        );
    }
}

impl StreamBacking for GeneratorStream {
    fn select_readiness(&self) -> super::SelectReadiness {
        super::SelectReadiness::Generator
    }

    fn generator(&mut self) -> Option<&mut GeneratorStream> {
        Some(self)
    }

    fn owned_values(&mut self) -> Vec<(*mut c_void, HewValueLayout)> {
        self.released = true;
        vec![((&raw mut self.generator).cast(), self.layout)]
    }

    fn next(&mut self) -> Option<Item> {
        crate::channel_common::abort_elem_witness(
            "generator stream",
            "receives require the checked poll path",
        )
    }

    fn try_next(&mut self, _layout: &HewValueLayout) -> Option<Item> {
        crate::channel_common::abort_elem_witness(
            "generator stream",
            "receives require the checked poll path",
        )
    }

    fn close(&mut self) {
        if !self.released {
            std::process::abort();
        }
    }

    fn is_closed(&self) -> bool {
        self.progress == Progress::Done
    }
}

impl Drop for GeneratorStream {
    fn drop(&mut self) {
        if !self.released {
            std::process::abort();
        }
        // SAFETY: the value cursor finished the generator before freeing this parent.
        unsafe { coro_state::hew_coro_state_free(self.polling) };
    }
}

/// Own an ordinary generator as the backing of a stream, without starting it.
/// # Safety
/// The generator transfers once; its exact immutable value descriptor outlives the stream.
#[no_mangle]
pub unsafe extern "C" fn hew_stream_from_generator(
    generator: *mut HewCheckedGenerator,
    layout: *const HewValueLayout,
    out_status: *mut i32,
) -> *mut HewStream {
    cabi_guard!(out_status.is_null(), ptr::null_mut());
    // SAFETY: the compiler supplies writable status and a retained concrete descriptor.
    unsafe { out_status.write(0) };
    if generator.is_null() || layout.is_null() {
        // SAFETY: out_status verified non-null above.
        unsafe { out_status.write(hew_cabi::managed::UNDESCRIBED) };
        return ptr::null_mut();
    }
    // SAFETY: the generator descriptor lives throughout this construction.
    let width = match unsafe { crate::owned_value_budget::visit::slot_bytes(&*layout) } {
        Ok(width) => width,
        Err(status) => {
            // SAFETY: status belongs to the caller throughout this call.
            unsafe { out_status.write(status) };
            return ptr::null_mut();
        }
    };
    let owner = crate::owned_value_budget::current_owner();
    let Ok(reservation) = owner
        .as_ref()
        .map(|owner| owner.reserve_new(width))
        .transpose()
    else {
        // SAFETY: refusal leaves the original generator untouched for authored cleanup.
        unsafe { out_status.write(hew_cabi::managed::HEAP_EXCEEDED) };
        return ptr::null_mut();
    };
    let (_readiness, waker) = crate::wake::blocking::Readiness::new();
    // SAFETY: this new polling invocation owns a retained readiness target and independent token.
    let polling = unsafe { coro_state::hew_coro_state_new(waker.descriptor(), ptr::null_mut()) };
    let backing = Box::new(GeneratorStream {
        // SAFETY: the caller retains this exact layout during construction.
        _code: unsafe { crate::code_owner::CodeRoot::acquire((*layout).code_owner) },
        generator,
        // SAFETY: the compiler provides the exact static generator descriptor.
        layout: unsafe { *layout },
        polling,
        released: false,
        progress: Progress::Running,
        owner,
    });
    if let Some(reservation) = reservation {
        reservation.commit(&[crate::owned_value_budget::ManagedStorage {
            identity: std::ptr::from_ref(&*backing) as usize,
            bytes: width,
        }]);
    }
    super::into_boxed_stream_ptr(backing)
}
