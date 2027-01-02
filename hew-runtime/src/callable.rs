//! Callable environment allocation and the shared erased clone/drop protocol.
//!
//! Compiler-generated layouts interpret capture initialization masks. These
//! helpers manage outer storage and drive erased invocations without interpreting
//! captures or typed argument ownership. LLVM adapters dispose once-call
//! environments on both outcomes.

use core::{ffi::c_void, ptr};
use std::alloc::Layout;

pub use hew_cabi::callable::{HewCallableDescriptor, HewCallableInvoke, HewCallableValue};
use hew_cabi::value::{HewTypeOwnershipKind, HewValueLayout};

/// One borrowed callback, driven by its native operation's ordinary caller.
/// The operation retains the callable, typed slots and any completed output.
pub(crate) struct BorrowedInvocation {
    active: Option<Box<ActiveInvocation>>,
    completed: Option<crate::coro_state::CoroStatus>,
    cancelled: bool,
    fault: *mut crate::fault::HewFault,
}

struct ActiveInvocation {
    state: crate::coro_state::HewCoroState,
    frame: *mut c_void,
    fault: *mut crate::fault::HewFault,
}

impl BorrowedInvocation {
    /// Visit owned callback locals while its enclosing operation is frozen.
    pub(crate) unsafe fn visit_managed(
        &self,
        visitor: *const hew_cabi::managed::HewManagedStorageVisitor,
    ) -> i32 {
        self.active.as_ref().map_or(0, |active| {
            // SAFETY: the enclosing operation serializes callback execution and teardown.
            unsafe {
                crate::owned_value_budget::frame::hew_managed_visit_invocation(
                    std::ptr::from_ref(&active.state).cast_mut(),
                    visitor,
                )
            }
        })
    }

    pub(crate) fn new() -> Self {
        Self {
            active: None,
            completed: None,
            cancelled: false,
            fault: ptr::null_mut(),
        }
    }

    /// # Safety
    /// The parent is live at first invocation. The callable environment,
    /// argument array, argument slots and result slot remain at stable addresses
    /// until terminal completion. The caller serializes every poll and cancel.
    pub(crate) unsafe fn poll(
        &mut self,
        parent: *const crate::coro_state::HewCoroState,
        callable: &HewCallableValue,
        arguments: *const *mut c_void,
        result: *mut c_void,
    ) -> crate::coro_state::CoroStatus {
        use crate::coro_state::{hew_coro_state_status, CoroStatus};
        if let Some(status) = self.completed {
            return status;
        }
        if let Some(active) = &mut self.active {
            // SAFETY: only a live pending frame can be resumed by this operation.
            unsafe {
                if active.frame.is_null() || crate::cont::hew_cont_done(active.frame) {
                    std::process::abort();
                }
                crate::cont::hew_cont_resume(active.frame);
            }
        } else {
            if self.cancelled {
                self.fault = crate::fault::hew_fault_new(crate::fault::HEW_FAULT_CANCELLED);
                self.completed = Some(CoroStatus::Cancelled);
                return CoroStatus::Cancelled;
            }
            // SAFETY: the operation pins this exact compiler descriptor.
            let descriptor =
                unsafe { callable.descriptor.as_ref() }.unwrap_or_else(|| std::process::abort());
            // The borrowed carrier retains its defining code root until the
            // operation finishes, so the invocation takes no lease of its own.
            if let Some(invoke) = descriptor.invoke_borrow_sync {
                // SAFETY: the operation retains all exact typed slots for this synchronous invocation.
                let status = unsafe {
                    invoke(
                        callable.environment,
                        arguments,
                        result,
                        (&raw mut self.fault).cast(),
                    )
                };
                let status = CoroStatus::from_private_status(status);
                self.record_completion(status);
                return status;
            }
            // SAFETY: the operation supplies the live caller during construction.
            let parent = unsafe { parent.as_ref() }.unwrap_or_else(|| std::process::abort());
            let mut active = Box::new(ActiveInvocation {
                // SAFETY: the parent retains its token and wake target during creation.
                state: unsafe { crate::coro_state::operation_child(parent) },
                frame: ptr::null_mut(),
                fault: ptr::null_mut(),
            });
            // SAFETY: this stable box retains the completion/fault slots, and the
            // native operation retains every borrowed input until the frame dies.
            active.frame = unsafe {
                descriptor
                    .invoke_borrow
                    .unwrap_or_else(|| std::process::abort())(
                    callable.environment,
                    arguments,
                    result,
                    (&raw mut active.fault).cast(),
                    (&raw mut active.state).cast(),
                )
            };
            self.active = Some(active);
        }
        let active = self.active.as_mut().unwrap();
        // SAFETY: the callback returned before this serialized status observation.
        let status = unsafe { hew_coro_state_status(&raw const active.state) };
        if status == CoroStatus::Pending as i32 {
            // SAFETY: a pending invocation must retain its suspended continuation.
            if active.frame.is_null() || unsafe { crate::cont::hew_cont_done(active.frame) } {
                std::process::abort();
            }
            return CoroStatus::Pending;
        }
        let status = match status {
            1 => CoroStatus::Complete,
            2 => CoroStatus::Fault,
            3 => CoroStatus::Cancelled,
            _ => std::process::abort(),
        };
        if !active.frame.is_null() {
            // SAFETY: terminal publication precedes final suspension. Destroy
            // the frame while its invocation context and borrowed slots live.
            unsafe {
                if !crate::cont::hew_cont_done(active.frame) {
                    std::process::abort();
                }
                crate::cont::hew_cont_destroy(active.frame);
            }
        }
        self.fault = std::mem::take(&mut active.fault);
        self.active = None;
        self.record_completion(status);
        status
    }

    fn record_completion(&mut self, status: crate::coro_state::CoroStatus) {
        if (status == crate::coro_state::CoroStatus::Complete) != self.fault.is_null() {
            std::process::abort();
        }
        self.completed = Some(status);
    }

    pub(crate) fn cancel(&mut self) {
        if self.completed.is_some() {
            return;
        }
        self.cancelled = true;
        if let Some(active) = &self.active {
            // SAFETY: the operation serializes cancellation of this privately owned context.
            unsafe { crate::coro_state::hew_coro_state_cancel(&raw const active.state) };
        }
    }

    /// Fault and cancellation transfer one canonical owned fault after teardown.
    pub(crate) fn take_fault(&mut self) -> *mut crate::fault::HewFault {
        assert!(self.completed.is_some());
        std::mem::take(&mut self.fault)
    }
}

impl Drop for BorrowedInvocation {
    fn drop(&mut self) {
        if self.active.is_some() {
            std::process::abort();
        }
        // SAFETY: a terminal, unobserved fault still belongs to this invocation.
        unsafe { crate::fault::hew_fault_drop(self.fault) };
    }
}

/// Read and validate storage metadata without interpreting capture semantics.
///
/// # Safety
/// Non-null descriptor and layout pointers must refer to immutable data that
/// stays valid for `'a`, at most until the carrier's code root is released.
unsafe fn environment_layout<'a>(
    descriptor: *const HewCallableDescriptor,
) -> Option<&'a HewValueLayout> {
    // SAFETY: Pointer validity is the caller's contract; null is rejected.
    let descriptor = unsafe { descriptor.as_ref()? };
    // SAFETY: The descriptor's non-null layout must remain valid.
    let layout = unsafe { descriptor.environment.as_ref()? };
    Layout::from_size_align(layout.size, layout.align).ok()?;
    if layout.size == 0 {
        // A capture, including a ZST, requires a nonzero initialization mask.
        // Null storage is reserved for empty functions with no callbacks.
        if layout.align != 1
            || layout.ownership_kind != HewTypeOwnershipKind::Plain
            || layout.clone_fn.is_some()
            || layout.drop_fn.is_some()
            || layout.release_start.is_some()
        {
            return None;
        }
    } else if layout.ownership_kind != HewTypeOwnershipKind::Plain
        && layout.drop_fn.is_none()
        && layout.release_start.is_none()
    {
        return None;
    }
    Some(layout)
}

/// # Safety
/// `layout` has been checked by `environment_layout`.
unsafe fn allocate_environment(layout: &HewValueLayout) -> *mut c_void {
    if layout.size == 0 {
        return ptr::null_mut();
    }
    // SAFETY: Valid nonzero layout; OOM aborts in the allocator authority.
    let environment = unsafe { crate::mem::hew_alloc(layout.size as u64, layout.align as u64) };
    if environment.is_null() {
        std::process::abort();
    }
    // SAFETY: The new allocation is writable for exactly layout.size bytes.
    unsafe { environment.write_bytes(0, layout.size) };
    environment.cast()
}

/// Allocate zeroed storage for the descriptor's exact environment layout.
///
/// Zero bytes initialize capture masks; they do not initialize capture values.
/// Empty functions return null. Invalid descriptors and allocation failure abort.
///
/// # Safety
/// The descriptor and its layout must be valid immutable data and outlive the
/// allocation. The caller must eventually transfer or drop that allocation.
#[no_mangle]
pub unsafe extern "C" fn hew_callable_env_alloc(
    descriptor: *const HewCallableDescriptor,
) -> *mut c_void {
    // SAFETY: The caller provides descriptor validity.
    let Some(layout) = (unsafe { environment_layout(descriptor) }) else {
        std::process::abort();
    };
    // SAFETY: The layout was checked above.
    unsafe { allocate_environment(layout) }
}

/// Deep-clone a callable, publishing the output carrier only after success.
///
/// A callback failure has already rolled back partial capture copies. Release
/// only outer storage on that path and propagate its status without touching
/// `out`. Missing non-Plain clone glue or invalid carriers return -1.
///
/// # Safety
/// Non-null `src` and `out` must be valid non-overlapping carrier slots; `out`
/// is writable and must not own a live environment when this call succeeds.
/// The source owns its environment, its descriptor remains valid, and callbacks
/// obey the shared value clone/drop protocol without unwinding across C.
#[no_mangle]
pub unsafe extern "C" fn hew_callable_clone(
    src: *const HewCallableValue,
    out: *mut HewCallableValue,
) -> i32 {
    if src.is_null() || out.is_null() || ptr::eq(src, out) {
        return -1;
    }
    // SAFETY: The caller provides a valid source carrier.
    let source = unsafe { &*src };
    // SAFETY: The source descriptor and layout remain valid.
    let Some(layout) = (unsafe { environment_layout(source.descriptor) }) else {
        return -1;
    };
    if (layout.size == 0) != source.environment.is_null()
        || (layout.ownership_kind != HewTypeOwnershipKind::Plain && layout.clone_fn.is_none())
    {
        return -1;
    }
    // SAFETY: Checked layout, fresh independent allocation.
    let environment = unsafe { allocate_environment(layout) };
    if layout.size != 0 {
        // SAFETY: Source and fresh destination match this exact nonzero layout.
        unsafe {
            ptr::copy_nonoverlapping(
                source.environment.cast::<u8>(),
                environment.cast::<u8>(),
                layout.size,
            );
        }
        if let Some(clone) = layout.clone_fn {
            // SAFETY: Destination bytes were copied before semantic cloning.
            let status = unsafe { clone(source.environment, environment) };
            if status != 0 {
                // SAFETY: The thunk rolled back its partial copies. No drop is
                // owed, but this exact outer allocation still belongs to us.
                unsafe {
                    crate::mem::hew_dealloc(
                        environment.cast(),
                        layout.size as u64,
                        layout.align as u64,
                    );
                }
                return status;
            }
        }
    }
    // SAFETY: The output is writable and does not alias the source. Publish
    // the complete independent owner only after every fallible action succeeds.
    unsafe {
        crate::code_owner::CodeRoot::retain_for_carrier(layout.code_owner);
        out.write(HewCallableValue {
            environment,
            descriptor: source.descriptor,
        });
    }
    0
}

/// Clear a carrier, drop initialized captures, and free its outer storage.
///
/// Null pointers and cleared carriers are inert. Invalid live carriers abort.
/// The layout callback releases captures; it must not free the environment.
///
/// # Safety
/// A non-null pointer must name a writable carrier with sole ownership of its
/// environment, or a cleared carrier. Descriptor and callback storage remain
/// valid until cleanup completes, and callbacks cannot unwind across C.
#[no_mangle]
pub unsafe extern "C" fn hew_callable_drop(value: *mut HewCallableValue) {
    // SAFETY: the caller transfers this carrier's unique environment owner.
    let Some((carrier, layout)) = (unsafe { detach_live_carrier(value) }) else {
        return;
    };
    // SAFETY: the carrier and layout were detached above.
    unsafe {
        if completes_directly(layout) {
            release_directly(carrier.environment, layout);
        } else {
            drop_via_walker(carrier.environment, layout);
        }
    }
}

/// Release a callable for a frame, returning the fault a capture's `close`
/// raised, or null. `status_out` receives the status of that fault.
///
/// # Safety
/// As [`hew_callable_drop`]; `status_out` is writable.
#[no_mangle]
pub unsafe extern "C" fn hew_callable_release(
    value: *mut HewCallableValue,
    status_out: *mut i32,
) -> *mut crate::fault::HewFault {
    // SAFETY: the caller transfers this carrier's unique environment owner.
    let Some((carrier, layout)) = (unsafe { detach_live_carrier(value) }) else {
        return ptr::null_mut();
    };
    // SAFETY: the carrier and layout were detached above. Only captures that
    // can raise need a sink.
    unsafe {
        if completes_directly(layout) {
            release_directly(carrier.environment, layout);
            return ptr::null_mut();
        }
        crate::release_walker::hew_release_fault_begin();
        drop_via_walker(carrier.environment, layout);
        crate::release_walker::hew_release_fault_end(status_out)
    }
}

/// Whether releasing the captures runs no user code and cannot raise or wait.
#[inline]
fn completes_directly(layout: &HewValueLayout) -> bool {
    layout.release_start.is_none() && (layout.drop_fn.is_none() || layout.can_direct_drop())
}

/// Release captures, their storage and then the code root.
/// # Safety
/// Both arguments came from `detach_live_carrier`, and `completes_directly`.
#[inline]
unsafe fn release_directly(environment: *mut c_void, layout: &HewValueLayout) {
    // SAFETY: the detached carrier transfers its captures, storage and code.
    unsafe {
        let code = crate::code_owner::CodeRoot::take(layout.code_owner);
        if layout.size != 0 {
            if let Some(drop_fn) = layout.drop_fn {
                drop_fn(environment);
            }
            if let Some(managed) = layout.managed.as_ref() {
                if let Some(owner) = crate::owned_value_budget::current_owner() {
                    owner.release_backing(environment.cast(), managed.slot_bytes);
                }
            }
            crate::mem::hew_dealloc(environment.cast(), layout.size as u64, layout.align as u64);
        }
        drop(code);
    }
}

#[cold]
#[inline(never)]
unsafe fn drop_via_walker(environment: *mut c_void, layout: &HewValueLayout) {
    // SAFETY: the caller transferred a validated detached environment and layout.
    let items = unsafe { release_items_for_detached(environment, layout) };
    // SAFETY: foreign synchronous callers transfer the same carrier ownership
    // as checked callers; the shared driver rejects suspending descriptors.
    unsafe { crate::release_walker::release_sync_items(items.into_iter().flatten()) };
}

/// Transfer a callable environment to its exact consuming release traversal.
/// # Safety
/// `value` is null, cleared, or a uniquely owned carrier with a valid descriptor.
/// Its environment may not be accessed after this call.
#[no_mangle]
pub unsafe extern "C" fn hew_callable_release_begin(
    value: *mut HewCallableValue,
) -> *mut crate::release_walker::HewReleaseCursor {
    use crate::release_walker::HewReleaseCursor;
    let mut pending = Vec::new();
    // SAFETY: the caller transfers this carrier's unique environment owner.
    if let Some((carrier, layout)) = unsafe { detach_live_carrier(value) } {
        // SAFETY: `carrier` and `layout` were validated by `detach_live_carrier`.
        let items = unsafe { release_items_for_detached(carrier.environment, layout) };
        pending.extend(items.into_iter().flatten().rev());
    }
    HewReleaseCursor::new(pending)
}

/// Detach a live carrier and validate its environment layout, returning `None`
/// for null, cleared, or static zero-sized carriers that own nothing.
/// # Safety
/// The caller transfers a null, cleared, or uniquely owned valid carrier, and
/// reads the layout only until it releases the carrier's code root.
#[inline]
unsafe fn detach_live_carrier<'a>(
    value: *mut HewCallableValue,
) -> Option<(HewCallableValue, &'a HewValueLayout)> {
    if value.is_null() {
        return None;
    }
    // SAFETY: detach ownership before any callback may execute.
    let carrier = unsafe {
        value.replace(HewCallableValue {
            environment: ptr::null_mut(),
            descriptor: ptr::null(),
        })
    };
    if carrier.descriptor.is_null() && carrier.environment.is_null() {
        return None;
    }
    // SAFETY: the caller retains this exact immutable descriptor.
    let Some(layout) = (unsafe { environment_layout(carrier.descriptor) }) else {
        std::process::abort();
    };
    if (layout.size == 0) != carrier.environment.is_null() {
        std::process::abort();
    }
    // An empty environment in the static image owns neither storage nor a code
    // lease. Clearing the carrier completes its release.
    if layout.size == 0 && layout.code_owner.is_null() {
        return None;
    }
    Some((carrier, layout))
}

/// Build the release obligations for a validated detached environment in consuming order.
/// # Safety
/// `environment` and `layout` came from `detach_live_carrier`.
unsafe fn release_items_for_detached(
    environment: *mut c_void,
    layout: &HewValueLayout,
) -> [Option<crate::release_walker::ReleaseItem>; 3] {
    use crate::release_walker::ReleaseItem;
    // SAFETY: this detached carrier transfers its retained code root.
    let code = unsafe { crate::code_owner::CodeRoot::take(layout.code_owner) };
    if layout.size != 0 {
        return [
            (layout.drop_fn.is_some() || layout.release_start.is_some()).then_some(
                ReleaseItem::Value {
                    slot: environment,
                    layout: *layout,
                },
            ),
            Some(ReleaseItem::Allocation {
                pointer: environment,
                size: layout.size,
                align: layout.align,
                // SAFETY: this carrier retains its defining layout through release.
                managed_bytes: unsafe { layout.managed.as_ref() }.map(|managed| managed.slot_bytes),
            }),
            Some(ReleaseItem::CodeRoot(code)),
        ];
    }
    [None, None, Some(ReleaseItem::CodeRoot(code))]
}

#[cfg(test)]
mod tests {
    use super::*;
    use core::mem::MaybeUninit;
    use std::sync::atomic::{AtomicUsize, Ordering};

    #[derive(Default)]
    struct Counts {
        clones: AtomicUsize,
        drops: AtomicUsize,
        drop_calls: AtomicUsize,
    }

    struct Capture {
        value: i64,
        counts: *const Counts,
    }

    impl Drop for Capture {
        fn drop(&mut self) {
            // SAFETY: Each test keeps its counters alive until all captures drop.
            unsafe { &*self.counts }
                .drops
                .fetch_add(1, Ordering::SeqCst);
        }
    }

    #[repr(C, align(64))]
    struct Environment {
        mask: u8,
        captures: [*mut Capture; 2],
        counts: *const Counts,
        fail_clone: bool,
    }

    const ENVIRONMENT_LAYOUT: HewValueLayout = HewValueLayout {
        code_owner: core::ptr::null(),
        managed: core::ptr::null(),
        release_start: None,
        size: size_of::<Environment>(),
        align: align_of::<Environment>(),
        ownership_kind: HewTypeOwnershipKind::LayoutManaged,
        release_flags: 0,
        clone_fn: Some(clone_environment),
        drop_fn: Some(drop_environment),
    };

    unsafe extern "C-unwind" fn drop_environment(raw: *mut c_void) {
        // SAFETY: This descriptor is used only with Environment allocations.
        // A zeroed mask has no capture obligations and permits null counters.
        unsafe {
            let environment = &mut *raw.cast::<Environment>();
            if let Some(counts) = environment.counts.as_ref() {
                counts.drop_calls.fetch_add(1, Ordering::SeqCst);
            }
            for index in 0..2 {
                if environment.mask & (1 << index) != 0 {
                    drop(Box::from_raw(environment.captures[index]));
                    environment.mask &= !(1 << index);
                    environment.captures[index] = ptr::null_mut();
                }
            }
        }
    }

    unsafe extern "C" fn clone_environment(from: *const c_void, to: *mut c_void) -> i32 {
        // SAFETY: The helper copied these exact Environment bytes first. Only
        // mask-marked source captures are valid; rollback owns only new copies.
        unsafe {
            let source = &*from.cast::<Environment>();
            let target = &mut *to.cast::<Environment>();
            target.mask = 0;
            target.captures = [ptr::null_mut(); 2];
            for index in 0..2 {
                if source.mask & (1 << index) != 0 {
                    let capture = &*source.captures[index];
                    target.captures[index] = Box::into_raw(Box::new(Capture {
                        value: capture.value,
                        counts: capture.counts,
                    }));
                    target.mask |= 1 << index;
                    (*capture.counts).clones.fetch_add(1, Ordering::SeqCst);
                    if source.fail_clone {
                        drop_environment(to);
                        return 17;
                    }
                }
            }
        }
        0
    }

    unsafe extern "C" fn borrow_value(
        raw: *mut c_void,
        arguments: *const *mut c_void,
        result: *mut c_void,
        fault: *mut *mut c_void,
    ) -> i32 {
        // SAFETY: The direct adapter tests supply the exact environment and
        // one i64 argument/output slot. The first capture is initialized.
        unsafe {
            let environment = &mut *raw.cast::<Environment>();
            let capture = &mut *environment.captures[0];
            capture.value += *(*arguments).cast::<i64>();
            result.cast::<i64>().write(capture.value);
            fault.write(ptr::null_mut());
        }
        0
    }

    unsafe extern "C" fn borrow_invoke(
        raw: *mut c_void,
        arguments: *const *mut c_void,
        result: *mut c_void,
        fault: *mut *mut c_void,
        state: *mut c_void,
    ) -> *mut c_void {
        // SAFETY: test hosting supplies the exact slots and a live invocation.
        unsafe {
            let status = borrow_value(raw, arguments, result, fault);
            crate::coro_state::hew_coro_state_finish(state.cast(), status);
        }
        ptr::null_mut()
    }

    unsafe extern "C" fn once_invoke(
        raw: *mut c_void,
        arguments: *const *mut c_void,
        result: *mut c_void,
        fault: *mut *mut c_void,
        state: *mut c_void,
    ) -> *mut c_void {
        let descriptor = descriptor();
        let mut owner = HewCallableValue {
            environment: raw,
            descriptor: &raw const descriptor,
        };
        // SAFETY: The caller transferred this environment and supplied an i64
        // argument/output. The adapter releases its environment on both exits.
        unsafe {
            let status = if *(*arguments).cast::<i64>() < 0 {
                fault.write(Box::into_raw(Box::new(29_i32)).cast());
                29
            } else {
                borrow_value(raw, arguments, result, fault)
            };
            hew_callable_drop(&raw mut owner);
            crate::coro_state::hew_coro_state_finish(state.cast(), status);
            ptr::null_mut()
        }
    }

    fn descriptor() -> HewCallableDescriptor {
        HewCallableDescriptor {
            environment: &ENVIRONMENT_LAYOUT,
            invoke_borrow: Some(borrow_invoke),
            invoke_once: Some(once_invoke),
            invoke_borrow_sync: None,
            invoke_once_sync: None,
            specializations: core::ptr::null(),
        }
    }

    fn carrier(descriptor: &HewCallableDescriptor, counts: &Counts, mask: u8) -> HewCallableValue {
        // SAFETY: Descriptor matches Environment and outlives the carrier.
        // Tests retain counters until every resulting carrier is released.
        unsafe {
            let raw = hew_callable_env_alloc(descriptor);
            assert_eq!(raw.addr() % align_of::<Environment>(), 0);
            let bytes = std::slice::from_raw_parts(raw.cast::<u8>(), size_of::<Environment>());
            assert!(bytes.iter().all(|byte| *byte == 0));
            let environment = &mut *raw.cast::<Environment>();
            environment.counts = counts;
            for index in 0..2 {
                if mask & (1 << index) != 0 {
                    environment.captures[index] =
                        Box::into_raw(Box::new(Capture { value: 10, counts }));
                    environment.mask |= 1 << index;
                }
            }
            HewCallableValue {
                environment: raw,
                descriptor,
            }
        }
    }

    #[test]
    fn aligned_zeroed_environments_clone_independently_and_drop_once() {
        let counts = Counts::default();
        let descriptor = descriptor();
        let mut source = carrier(&descriptor, &counts, 3);
        let mut output = MaybeUninit::uninit();
        // SAFETY: Valid source, fresh output and the exact adapter slot types.
        unsafe {
            assert_eq!(
                hew_callable_clone(&raw const source, output.as_mut_ptr()),
                0
            );
            let mut copy = output.assume_init();
            assert_ne!(source.environment, copy.environment);
            let copied = &*copy.environment.cast::<Environment>();
            let original = &*source.environment.cast::<Environment>();
            assert_ne!(copied.captures[0], original.captures[0]);
            let mut increment = 7_i64;
            let arguments = [(&raw mut increment).cast()];
            let mut result = 0_i64;
            let mut fault = ptr::null_mut();
            assert_eq!(
                crate::coro_root::hew_coro_run_callable(
                    descriptor.invoke_borrow.unwrap(),
                    copy.environment,
                    arguments.as_ptr(),
                    (&raw mut result).cast(),
                    &raw mut fault
                ),
                0
            );
            assert_eq!(result, 17);
            assert!(fault.is_null());
            assert_eq!((*original.captures[0]).value, 10);
            hew_callable_drop(&raw mut copy);
            assert!(copy.environment.is_null() && copy.descriptor.is_null());
            hew_callable_drop(&raw mut copy);
            hew_callable_drop(&raw mut source);
        }
        assert_eq!(counts.clones.load(Ordering::SeqCst), 2);
        assert_eq!(counts.drops.load(Ordering::SeqCst), 4);
        assert_eq!(counts.drop_calls.load(Ordering::SeqCst), 2);
    }

    #[test]
    fn clone_failure_rolls_back_captures_preserves_output_and_does_not_drop_twice() {
        let counts = Counts::default();
        let descriptor = descriptor();
        let mut source = carrier(&descriptor, &counts, 3);
        let mut output = carrier(&descriptor, &counts, 1);
        let previous = output.environment;
        // SAFETY: The deliberately failing thunk leaves the existing output
        // owner unchanged. Source and output are distinct live environments.
        unsafe {
            (*source.environment.cast::<Environment>()).fail_clone = true;
            assert_eq!(hew_callable_clone(&raw const source, &raw mut output), 17);
            assert_eq!(output.environment, previous);
            assert!(ptr::eq(output.descriptor, &raw const descriptor));
            assert_eq!(counts.clones.load(Ordering::SeqCst), 1);
            assert_eq!(counts.drops.load(Ordering::SeqCst), 1);
            assert_eq!(counts.drop_calls.load(Ordering::SeqCst), 1);
            hew_callable_drop(&raw mut source);
            hew_callable_drop(&raw mut output);
        }
        assert_eq!(counts.drops.load(Ordering::SeqCst), 4);
        assert_eq!(counts.drop_calls.load(Ordering::SeqCst), 3);
    }

    #[test]
    fn release_only_environments_refuse_clone_without_touching_output() {
        let counts = Counts::default();
        let layout = HewValueLayout {
            clone_fn: None,
            ..ENVIRONMENT_LAYOUT
        };
        let mut descriptor = descriptor();
        descriptor.environment = &raw const layout;
        let mut source = carrier(&descriptor, &counts, 1);
        let mut output = HewCallableValue {
            environment: ptr::null_mut(),
            descriptor: ptr::null(),
        };
        // SAFETY: Valid release-only source; cloning must return before publication.
        unsafe {
            assert_eq!(hew_callable_clone(&raw const source, &raw mut output), -1);
            assert!(output.environment.is_null() && output.descriptor.is_null());
            hew_callable_drop(&raw mut source);
        }
        assert_eq!(counts.clones.load(Ordering::SeqCst), 0);
        assert_eq!(counts.drops.load(Ordering::SeqCst), 1);
    }

    #[test]
    fn mask_controls_partial_and_zero_sized_capture_cleanup() {
        let counts = Counts::default();
        let descriptor = descriptor();
        // Mask zero represents a newly allocated environment. Mask two owns
        // only the second field; its first capture bytes remain uninitialized.
        for mask in [0, 2] {
            let mut source = carrier(&descriptor, &counts, mask);
            let mut output = MaybeUninit::uninit();
            // SAFETY: Clone/drop callbacks inspect only initialized captures.
            unsafe {
                assert_eq!(
                    hew_callable_clone(&raw const source, output.as_mut_ptr()),
                    0
                );
                let mut copy = output.assume_init();
                assert_eq!((*copy.environment.cast::<Environment>()).mask, mask);
                hew_callable_drop(&raw mut source);
                hew_callable_drop(&raw mut copy);
            }
        }
        assert_eq!(counts.clones.load(Ordering::SeqCst), 1);
        assert_eq!(counts.drops.load(Ordering::SeqCst), 2);
        // A captured ZST still has a mask byte, independently allocated/copied.
        let layout = HewValueLayout {
            code_owner: core::ptr::null(),
            managed: core::ptr::null(),
            release_start: None,
            size: 1,
            align: 1,
            ownership_kind: HewTypeOwnershipKind::Plain,
            release_flags: 0,
            clone_fn: None,
            drop_fn: None,
        };
        let descriptor = HewCallableDescriptor {
            environment: &raw const layout,
            ..descriptor
        };
        // SAFETY: This layout's only byte is compiler-owned initialization state.
        unsafe {
            let mut source = HewCallableValue {
                environment: hew_callable_env_alloc(&raw const descriptor),
                descriptor: &raw const descriptor,
            };
            assert!(!source.environment.is_null());
            source.environment.cast::<u8>().write(1);
            let mut output = MaybeUninit::uninit();
            assert_eq!(
                hew_callable_clone(&raw const source, output.as_mut_ptr()),
                0
            );
            let mut copy = output.assume_init();
            assert_ne!(source.environment, copy.environment);
            assert_eq!(copy.environment.cast::<u8>().read(), 1);
            source.environment.cast::<u8>().write(0);
            assert_eq!(copy.environment.cast::<u8>().read(), 1);
            hew_callable_drop(&raw mut source);
            hew_callable_drop(&raw mut copy);
        }
    }

    #[test]
    fn empty_function_carrier_is_distinct_from_a_cleared_carrier() {
        use hew_cabi::code::{HewCodeLease, HewCodeLeaseSlot};

        unsafe extern "C" fn retain(context: *const c_void) {
            // SAFETY: the test keeps the counter alive through the final drop.
            unsafe { &*context.cast::<AtomicUsize>() }.fetch_add(1, Ordering::SeqCst);
        }
        unsafe extern "C" fn release(context: *const c_void) {
            // SAFETY: the context is the same live counter supplied to retain.
            unsafe { &*context.cast::<AtomicUsize>() }.fetch_sub(1, Ordering::SeqCst);
        }
        unsafe extern "C" fn invoke(
            environment: *mut c_void,
            _arguments: *const *mut c_void,
            result: *mut c_void,
            fault: *mut *mut c_void,
            state: *mut c_void,
        ) -> *mut c_void {
            assert!(environment.is_null());
            // SAFETY: The test provides writable result and fault slots.
            unsafe {
                result.cast::<i64>().write(42);
                fault.write(ptr::null_mut());
                crate::coro_state::hew_coro_state_finish(state.cast(), 0);
            }
            ptr::null_mut()
        }
        let roots = AtomicUsize::new(0);
        let lease = HewCodeLease {
            context: (&raw const roots).cast(),
            retain,
            release,
            try_retain: None,
        };
        let slot = HewCodeLeaseSlot {
            lease: &raw const lease,
        };
        let layout = HewValueLayout {
            code_owner: &raw const slot,
            managed: core::ptr::null(),
            release_start: None,
            size: 0,
            align: 1,
            ownership_kind: HewTypeOwnershipKind::Plain,
            release_flags: 0,
            clone_fn: None,
            drop_fn: None,
        };
        let descriptor = HewCallableDescriptor {
            environment: &raw const layout,
            invoke_borrow: Some(invoke),
            invoke_once: Some(invoke),
            invoke_borrow_sync: None,
            invoke_once_sync: None,
            specializations: core::ptr::null(),
        };
        // SAFETY: the empty function owns only its defining generation.
        // Both the lease and descriptor remain live through both drops.
        unsafe {
            crate::code_owner::CodeRoot::retain_for_carrier(&raw const slot);
            let mut source = HewCallableValue {
                environment: hew_cabi::callable::hew_callable_env_alloc(&raw const descriptor),
                descriptor: &raw const descriptor,
            };
            assert!(source.environment.is_null());
            let mut output = MaybeUninit::uninit();
            assert_eq!(
                hew_cabi::callable::hew_callable_clone(&raw const source, output.as_mut_ptr()),
                0
            );
            let mut copy = output.assume_init();
            assert!(copy.environment.is_null());
            assert_eq!(roots.load(Ordering::SeqCst), 2);
            assert!(ptr::eq(copy.descriptor, &raw const descriptor));
            let mut result = 0_i64;
            let mut fault = ptr::null_mut();
            assert_eq!(
                crate::coro_root::hew_coro_run_callable(
                    descriptor.invoke_borrow.unwrap(),
                    copy.environment,
                    ptr::null(),
                    (&raw mut result).cast(),
                    &raw mut fault,
                ),
                0
            );
            assert_eq!(result, 42);
            assert!(fault.is_null());
            hew_cabi::callable::hew_callable_drop(&raw mut source);
            assert_eq!(roots.load(Ordering::SeqCst), 1);
            assert_eq!(hew_callable_clone(&raw const source, &raw mut copy), -1);
            assert!(ptr::eq(copy.descriptor, &raw const descriptor));
            hew_callable_drop(&raw mut copy);
            assert_eq!(roots.load(Ordering::SeqCst), 0);
        }
    }

    #[test]
    fn consuming_adapter_disposes_environment_on_success_and_fault() {
        for increment in [5_i64, -1] {
            let counts = Counts::default();
            let descriptor = descriptor();
            let mut owner = carrier(&descriptor, &counts, 1);
            let mut argument = increment;
            let arguments = [(&raw mut argument).cast()];
            let mut result = 91_i64;
            let mut fault = ptr::null_mut();
            let raw = owner.environment;
            owner.environment = ptr::null_mut();
            owner.descriptor = ptr::null();
            // SAFETY: The caller transfers/invalidate its carrier before the
            // once adapter, which owns cleanup regardless of returned status.
            unsafe {
                let status = crate::coro_root::hew_coro_run_callable(
                    descriptor.invoke_once.expect("concrete invocation entry"),
                    raw,
                    arguments.as_ptr(),
                    (&raw mut result).cast(),
                    &raw mut fault,
                );
                if increment < 0 {
                    assert_eq!(status, 29);
                    assert_eq!(result, 91);
                    assert_eq!(*Box::from_raw(fault.cast::<i32>()), 29);
                } else {
                    assert_eq!(status, 0);
                    assert_eq!(result, 15);
                    assert!(fault.is_null());
                }
                hew_callable_drop(&raw mut owner);
            }
            assert_eq!(counts.drops.load(Ordering::SeqCst), 1);
            assert_eq!(counts.drop_calls.load(Ordering::SeqCst), 1);
        }
    }

    #[test]
    fn direct_drop_callable_releases_capture_budget_and_code_root() {
        use crate::owned_value_budget::{with_value_owner, ValueOwner};
        use hew_cabi::code::{HewCodeLease, HewCodeLeaseSlot};
        use hew_cabi::managed::HewManagedValueDescriptor;
        use std::sync::atomic::{AtomicUsize, Ordering};

        unsafe extern "C" fn retain(context: *const c_void) {
            // SAFETY: `context` points to the test's live `AtomicUsize`.
            unsafe { &*context.cast::<AtomicUsize>() }.fetch_add(1, Ordering::SeqCst);
        }
        unsafe extern "C" fn release(context: *const c_void) {
            // SAFETY: `context` points to the test's live `AtomicUsize`.
            unsafe { &*context.cast::<AtomicUsize>() }.fetch_sub(1, Ordering::SeqCst);
        }

        let roots = AtomicUsize::new(0);
        let lease = HewCodeLease {
            context: ptr::from_ref(&roots).cast(),
            try_retain: None,
            retain,
            release,
        };
        let slot = HewCodeLeaseSlot {
            lease: &raw const lease,
        };
        let counts = Counts::default();
        let managed = HewManagedValueDescriptor {
            slot_bytes: size_of::<Environment>() as u64,
            visit: None,
        };
        let layout = HewValueLayout {
            size: size_of::<Environment>(),
            align: align_of::<Environment>(),
            ownership_kind: HewTypeOwnershipKind::LayoutManaged,
            release_flags: HewValueLayout::DIRECT_DROP,
            clone_fn: Some(clone_environment),
            drop_fn: Some(drop_environment),
            release_start: None,
            code_owner: &raw const slot,
            managed: &raw const managed,
        };
        let descriptor = HewCallableDescriptor {
            environment: &raw const layout,
            invoke_borrow: Some(borrow_invoke),
            invoke_once: Some(once_invoke),
            invoke_borrow_sync: None,
            invoke_once_sync: None,
            specializations: ptr::null(),
        };
        let owner = ValueOwner::new(Some(1024));
        with_value_owner(&Some(owner.clone()), || {
            // SAFETY: the descriptor, code lease slot, and test counts outlive the carrier.
            unsafe {
                crate::code_owner::CodeRoot::retain_for_carrier(&raw const slot);
                assert_eq!(roots.load(Ordering::SeqCst), 1);
                let mut value = carrier(&descriptor, &counts, 1);
                let permit = owner
                    .prepare_backing_change(None, size_of::<Environment>() as u64, false)
                    .expect("budget fits environment");
                permit.commit(value.environment as usize);
                assert_eq!(owner.live_bytes(), size_of::<Environment>() as u64);

                hew_callable_drop(&raw mut value);
                assert!(value.environment.is_null());
                assert!(value.descriptor.is_null());
                assert_eq!(counts.drops.load(Ordering::SeqCst), 1);
                assert_eq!(counts.drop_calls.load(Ordering::SeqCst), 1);
                assert_eq!(owner.live_bytes(), 0);
                assert_eq!(roots.load(Ordering::SeqCst), 0);
            }
        });
    }
}
