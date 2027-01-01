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

/// What a `try_recv` learns when the body gave way while it computed: there is
/// an answer to come, so its reader gives way too and asks again.
pub(super) const COMPUTING: i32 = -1;

#[derive(Debug)]
pub(super) struct GeneratorStream {
    pub(super) generator: *mut HewCheckedGenerator,
    layout: HewValueLayout,
    polling: *mut HewCoroState,
    /// Woken by what the body waits for, or at once by a body that gave way.
    readiness: std::sync::Arc<crate::wake::blocking::Readiness>,
    released: bool,
    progress: Progress,
    owner: Option<crate::owned_value_budget::ValueOwner>,
    _code: crate::code_owner::CodeRoot,
}

// SAFETY: source admission proves Send for every captured value; polling is exclusive.
unsafe impl Send for GeneratorStream {}

impl GeneratorStream {
    pub(super) unsafe fn poll_native(&mut self, parent: *mut HewCoroState) -> i32 {
        if self.progress == Progress::Yielded {
            return 1;
        }
        let tries = parent.is_null();
        let parent = if tries {
            // A `try_recv` runs the body as its reader would, under the reader's
            // deadline and cancellation, but the stream takes the wake that the
            // reader does not wait for.
            let reader = crate::actor_native::ensure_direct_actor_invocation();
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
                coro_state::rebind_reader(
                    self.polling,
                    crate::turn_poll::running_token(),
                    crate::turn_poll::cleanup_level(),
                );
            };
            self.readiness.take_ready();
            self.polling
        } else {
            parent
        };
        // The reader goes on without the wait a `try_recv` leaves behind, so
        // that wait must not count as the reader's.
        // SAFETY: the polling invocation is live, and the collection ends with
        // this call.
        let _collecting = tries.then(|| unsafe { Alternatives::begin(parent) });
        let (status, gave_way) = loop {
            // SAFETY: the unique Stream loan retains the generator and polling parent.
            let status = unsafe {
                generator_checked::hew_checked_generator_poll(self.generator, parent, false)
            };
            let gave_way =
                tries && status == CoroStatus::Pending as i32 && self.readiness.take_ready();
            // A deferred reader can't give way with the body.
            if !gave_way || !crate::turn_poll::suppressed() {
                break (status, gave_way);
            }
        };
        if tries {
            // SAFETY: as above; the poll is over, whether or not the body is.
            unsafe { coro_state::leave_reader(self.polling) };
        }
        if status == CoroStatus::Yielded as i32 {
            self.progress = Progress::Yielded;
            1
        } else if status == CoroStatus::Complete as i32 {
            self.progress = Progress::Done;
            2
        } else if status == CoroStatus::Pending as i32 {
            if gave_way {
                COMPUTING
            } else {
                0
            }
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
    let (readiness, waker) = crate::wake::blocking::Readiness::new();
    // SAFETY: this new polling invocation owns a retained readiness target and independent token.
    let polling = unsafe { coro_state::hew_coro_state_new(waker.descriptor(), ptr::null_mut()) };
    let backing = Box::new(GeneratorStream {
        // SAFETY: the caller retains this exact layout during construction.
        _code: unsafe { crate::code_owner::CodeRoot::acquire((*layout).code_owner) },
        generator,
        // SAFETY: the compiler provides the exact static generator descriptor.
        layout: unsafe { *layout },
        polling,
        readiness,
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

#[cfg(test)]
mod tests {
    use super::super::native;
    use super::*;
    use crate::callable::{hew_callable_drop, hew_callable_env_alloc, HewCallableDescriptor};
    use hew_cabi::callable::HewCallableValue;
    use hew_cabi::value::HewTypeOwnershipKind;
    use std::sync::atomic::{AtomicUsize, Ordering};

    static DROPPED: AtomicUsize = AtomicUsize::new(0);

    unsafe extern "C-unwind" fn drop_item(_slot: *mut c_void) {
        DROPPED.fetch_add(1, Ordering::SeqCst);
    }

    const PLAIN: HewValueLayout = HewValueLayout {
        code_owner: ptr::null(),
        managed: ptr::null(),
        release_start: None,
        size: size_of::<i64>(),
        align: align_of::<i64>(),
        ownership_kind: HewTypeOwnershipKind::Plain,
        release_flags: 0,
        clone_fn: None,
        drop_fn: None,
    };
    const ITEM: HewValueLayout = HewValueLayout {
        ownership_kind: HewTypeOwnershipKind::LayoutManaged,
        drop_fn: Some(drop_item),
        ..PLAIN
    };
    const BODY: HewCallableDescriptor = HewCallableDescriptor {
        environment: &PLAIN,
        invoke_borrow: None,
        invoke_once: Some(yield_once),
        invoke_borrow_sync: None,
        invoke_once_sync: None,
        specializations: ptr::null(),
    };

    /// A suspended body: a continuation's two entry points, then its state.
    #[repr(C)]
    struct Frame {
        resume: Option<unsafe extern "C-unwind" fn(*mut c_void)>,
        destroy: Option<unsafe extern "C-unwind" fn(*mut c_void)>,
        state: *mut HewCoroState,
        output: *mut i64,
    }

    unsafe extern "C" fn yield_once(
        environment: *mut c_void,
        _arguments: *const *mut c_void,
        output: *mut c_void,
        _fault: *mut *mut c_void,
        state: *mut c_void,
    ) -> *mut c_void {
        let mut callable = HewCallableValue {
            environment,
            descriptor: &BODY,
        };
        // SAFETY: the generator hands this body its environment, output and state.
        unsafe {
            hew_callable_drop(&raw mut callable);
            output.cast::<i64>().write(1);
            coro_state::hew_coro_state_publish(state.cast(), CoroStatus::Yielded as i32);
        }
        Box::into_raw(Box::new(Frame {
            resume: Some(finish),
            destroy: Some(free_frame),
            state: state.cast(),
            output: output.cast(),
        }))
        .cast()
    }

    unsafe extern "C-unwind" fn finish(frame: *mut c_void) {
        // SAFETY: the generator resumes its one suspended frame.
        unsafe {
            let frame = &mut *frame.cast::<Frame>();
            frame.output.write(0);
            coro_state::hew_coro_state_finish(frame.state, 0);
            frame.resume = None;
        }
    }

    unsafe extern "C-unwind" fn free_frame(frame: *mut c_void) {
        // SAFETY: `yield_once` allocated this frame, which has ended.
        drop(unsafe { Box::from_raw(frame.cast::<Frame>()) });
    }

    /// A deadline can end a read after the body has published its item and
    /// before the reader takes it.
    #[test]
    fn a_read_cancelled_after_its_item_drops_it_and_ends_the_generator() {
        let (readiness, waker) = crate::wake::blocking::Readiness::new();
        // SAFETY: the test owns every handle and frees each one once.
        unsafe {
            let mut body = HewCallableValue {
                environment: hew_callable_env_alloc(&BODY),
                descriptor: &BODY,
            };
            let generator = generator_checked::hew_checked_generator_new(
                &raw mut body,
                &ITEM,
                &PLAIN,
                8,
                ptr::null(),
            );
            let stream = super::super::into_boxed_stream_ptr(Box::new(GeneratorStream {
                _code: crate::code_owner::CodeRoot::acquire(ptr::null()),
                generator,
                layout: ITEM,
                polling: coro_state::hew_coro_state_new(waker.descriptor(), ptr::null_mut()),
                readiness,
                released: false,
                progress: Progress::Running,
                owner: None,
            }));
            let reader = coro_state::hew_coro_state_new(waker.descriptor(), ptr::null_mut());
            let read = || {
                native::hew_stream_read_start_native(
                    stream,
                    waker.descriptor(),
                    &ITEM,
                    reader,
                    ptr::null(),
                )
            };

            let cut = read();
            assert_eq!(native::hew_stream_read_poll_native(cut), 1, "an item");
            native::hew_stream_cancel_native(cut);
            assert_eq!(
                native::hew_stream_cleanup_status_native(cut, waker.descriptor()),
                1
            );
            native::hew_stream_operation_free_native(cut);
            assert_eq!(DROPPED.load(Ordering::SeqCst), 1, "the untaken item");

            let later = read();
            assert_eq!(native::hew_stream_read_poll_native(later), 2, "no item");
            native::hew_stream_operation_free_native(later);

            (*stream).inner.owned_values();
            generator_checked::hew_checked_generator_free(generator);
            drop(Box::from_raw(stream));
            coro_state::hew_coro_state_free(reader);
        }
    }
}
