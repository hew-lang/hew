//! Owned native stream operations. Queue observations are withdrawn on drop;
//! content I/O keeps its source loan until the blocking producer is quiescent.

use std::cell::UnsafeCell;
use std::ffi::c_void;
use std::mem::ManuallyDrop;
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::Arc;

use hew_cabi::vec::HewValueLayout;

use super::{HewSink, HewStream};
use crate::async_io::IoFailure;
use crate::channel_common::{
    drop_elem_envelope, move_elem_envelope, move_elem_layout_witness, receive_elem_envelope,
};
use crate::channel_core::ChannelCore;
use crate::platform;
use crate::wake::{HewWaker, OwnedWaker, WakeTarget};

/// A send keeps the same absolute budget across spurious wakes. Only
/// a writer that actually parks needs to retain a timer.
#[derive(Default)]
pub(super) struct WriteBudget {
    cap: crate::request_deadline::RequestDeadline,
    timer: crate::channel_core::actor_result::WaitDeadline,
}

impl WriteBudget {
    pub(super) fn capture(transport: bool) -> Self {
        Self {
            cap: transport
                .then(crate::request_deadline::RequestDeadline::io_cap)
                .unwrap_or_default(),
            timer: crate::channel_core::actor_result::WaitDeadline::default(),
        }
    }

    pub(super) fn expired(&self) -> bool {
        self.cap.expired()
    }

    pub(super) fn expired_or_arm(&mut self, waker: &OwnedWaker) -> bool {
        self.cap.raw() >= 0 && self.timer.observe_until(waker, self.cap)
    }
}

/// What one stream operation waits on.
///
/// A pipe waits on the shared queue core. Files and sockets use an owned I/O
/// request. WASI file reads complete at submission. A write that began on
/// an already finished sink waits on nothing: the poll reports the closed
/// status and `Drop` releases the element the operation took.
enum Backing {
    Pipe(Arc<ChannelCore>, WriteBudget),
    TypedWrite(Box<crate::channel_core::typed::TypedWrite>),
    TypedRead(Box<crate::channel_core::typed::TypedRead>),
    Io(platform::host_io::StreamAsyncIo),
    Shared(Box<super::sender::SharedWrite>),
    Immediate(platform::host_io::StreamImmediate),
    Generator {
        stream: *mut HewStream,
        parent: *mut crate::coro_state::HewCoroState,
        closing: bool,
    },
    Finished,
}

pub struct HewNativeStream {
    waker: OwnedWaker,
    armed: AtomicBool,
    state: UnsafeCell<ManuallyDrop<StreamState>>,
}

// SAFETY: one creator owns all state access under the native operation's
// exclusive poll/cleanup contract. Notification shares only the immutable
// retained waker and atomic arm; it never reads or destroys operation state.
unsafe impl Send for HewNativeStream {}
// SAFETY: concurrent observers use only the immutable notification header.
// Mutable state is accessible solely through the creator's exclusive loan.
unsafe impl Sync for HewNativeStream {}

impl WakeTarget for HewNativeStream {
    fn owned_waker(&self) -> &OwnedWaker {
        &self.waker
    }

    fn wake(&self) {
        if self.armed.load(Ordering::Acquire) {
            self.waker.wake();
        }
    }
}

impl HewNativeStream {
    unsafe fn new(waker: *const HewWaker, state: StreamState) -> *mut Self {
        Arc::into_raw(Arc::new(Self {
            // SAFETY: the caller lends a live descriptor during construction.
            waker: unsafe { OwnedWaker::retain(&*waker) },
            armed: AtomicBool::new(true),
            state: UnsafeCell::new(ManuallyDrop::new(state)),
        }))
        .cast_mut()
    }

    /// Borrow the creator's existing strong reference without incrementing it.
    /// # Safety
    /// The unique creator reference remains live throughout this borrow.
    unsafe fn borrow(operation: *const Self) -> ManuallyDrop<Arc<Self>> {
        // SAFETY: the raw creator owner came from Arc::into_raw. ManuallyDrop
        // prevents this temporary borrow from consuming its strong reference.
        ManuallyDrop::new(unsafe { Arc::from_raw(operation) })
    }
}

struct StreamState {
    layout: HewValueLayout,
    backing: Backing,
    envelope: Option<Vec<u8>>,
    read_stream: Option<*mut HewStream>,
    io: platform::host_io::StreamIoFields,
    fault: *mut crate::fault::HewFault,
    _code: crate::code_owner::CodeRoot,
}

/// Visit the owning payload of a frozen native stream operation.
/// # Safety
/// The slot contains a retained operation; its containing invocation excludes poll and teardown.
#[no_mangle]
pub unsafe extern "C" fn hew_managed_visit_stream_operation(
    slot: *const c_void,
    visitor: *const hew_cabi::managed::HewManagedStorageVisitor,
) -> i32 {
    use hew_cabi::managed::UNDESCRIBED;
    cabi_guard!(slot.is_null(), 0);
    cabi_guard!(visitor.is_null(), UNDESCRIBED);
    // SAFETY: the compiler supplies the operation's live handle slot.
    unsafe {
        let pointer = slot.cast::<*mut HewNativeStream>().read();
        let Some(header) = pointer.as_ref() else {
            return 0;
        };
        // SAFETY: the invocation excludes all mutable state access; notifications
        // share only the header and cannot access the state.
        let operation = &mut **header.state.get();
        // Queue/read envelopes require their exact typed ownership receipt.
        if operation.envelope.is_some() {
            return UNDESCRIBED;
        }
        let status = operation.io.visit(visitor);
        if status != 0 {
            return status;
        }
        match &mut operation.backing {
            Backing::TypedWrite(write) => write.visit_protocol(visitor),
            Backing::TypedRead(read) => read.visit(visitor),
            Backing::Shared(write) => write.visit_managed(&operation.layout, visitor),
            Backing::Immediate(immediate) => immediate.visit_release(visitor),
            Backing::Io(io) => {
                if operation.io.has_write_content() {
                    0
                } else {
                    io.visit_stream_content(visitor)
                }
            }
            Backing::Pipe(..) => UNDESCRIBED,
            Backing::Generator { .. } | Backing::Finished => 0,
        }
    }
}

impl Drop for StreamState {
    fn drop(&mut self) {
        // SAFETY: an unobserved materialization fault remains uniquely owned here.
        unsafe { crate::fault::hew_fault_drop(self.fault) };
        if let Some(envelope) = self.envelope.take() {
            drop_elem_envelope(Some(&self.layout), envelope, "native stream drop");
        }
        if let Backing::Io(io) = self.backing {
            // SAFETY: this operation owns the creator reference; generated
            // cleanup waits for producer quiescence before releasing borrowed
            // handles.
            unsafe { io.free() };
        }
    }
}

/// Begin one receive without blocking a scheduler worker.
///
/// Complete an immediately ready generator or pipe receive without creating a
/// parked operation. Other backings, pending generators and empty open pipes
/// return pending (0).
/// Returns 1 with an owned element in `out`, 2 at EOF, or 3 with an owned fault.
///
/// # Safety
/// `stream` is exclusively borrowed, `layout` describes its element, `parent`
/// is null or the live invocation of a caller that can suspend, and `out`/`fault_out` are disjoint
/// writable output slots. Pending initializes neither element ownership nor a
/// wake registration.
#[no_mangle]
pub unsafe extern "C" fn hew_stream_read_ready_native(
    stream: *mut HewStream,
    layout: *const HewValueLayout,
    out: *mut c_void,
    fault_out: *mut *mut crate::fault::HewFault,
    parent: *mut crate::coro_state::HewCoroState,
) -> i32 {
    if !fault_out.is_null() {
        // SAFETY: caller supplies writable fault_out when non-null.
        unsafe { *fault_out = std::ptr::null_mut() };
    }
    cabi_guard!(
        stream.is_null() || layout.is_null() || out.is_null() || fault_out.is_null(),
        2
    );
    let through = crate::turn_poll::ParkThrough::open();
    // The parked read that follows a pending answer meets the cancellation.
    if crate::program_end::main_ends_here() {
        return 0;
    }
    // SAFETY: forwarded from the caller, with every operand present.
    let status = unsafe { read_ready(stream, layout, out, fault_out, parent, &through) };
    if status != 0 {
        // The caller checks the cancellation this requests before it uses the
        // result, and releases an element it does not use.
        crate::program_end::main_ends_here();
    }
    status
}

/// # Safety
/// As [`hew_stream_read_ready_native`], where only `parent` may be null.
unsafe fn read_ready(
    stream: *mut HewStream,
    layout: *const HewValueLayout,
    out: *mut c_void,
    fault_out: *mut *mut crate::fault::HewFault,
    parent: *mut crate::coro_state::HewCoroState,
    through: &crate::turn_poll::ParkThrough,
) -> i32 {
    // SAFETY: the caller supplies the same exact witness as a parked receive.
    let layout = unsafe { move_elem_layout_witness(layout, "ready native stream read") };
    // SAFETY: the exclusive loan and output slots survive this call.
    unsafe {
        let source = &mut *stream;
        if source.exhausted() {
            return 2;
        }
        if source.inner.watch_state().is_some() {
            return 0;
        }
        if let Some(generator) = source.inner.generator() {
            // A generator left pending wakes `parent`, which also withdraws
            // the wait its body registered. Without a frame to resume, only
            // the read that waits has such a target.
            if parent.is_null() {
                return 0;
            }
            let status = through.call(|| generator.poll_native(parent));
            return match status {
                1 => {
                    let took = generator.take_native(out);
                    debug_assert!(took);
                    source.received();
                    1
                }
                3 => {
                    crate::generator_checked::hew_checked_generator_take_fault(
                        generator.generator,
                        fault_out,
                    );
                    3
                }
                _ => status,
            };
        }
        let Some(core) = source.channel.as_ref() else {
            return 0;
        };
        if core.is_typed() {
            // Only take the ready path when the caller supplies its own
            // resumable frame, matching the generator invariant so stackful
            // callers stay on the parked lifecycle.
            if parent.is_null() {
                return 0;
            }
            let status = core.try_recv_typed_ready(out, fault_out);
            if status == 1 {
                source.received();
            }
            return status;
        }
        let (status, item) = core.try_recv_native();
        if status == 1 {
            source.received();
            let context = "ready native stream read";
            return match receive_elem_envelope(item, out, layout, context, &mut *fault_out) {
                // A malformed item ends the read, as it does for a parked one.
                0 => 2,
                taken => taken,
            };
        } else if status == 3 {
            *fault_out = Box::into_raw(Box::new(crate::fault::HewFault::with_message(
                crate::internal::types::HEW_TRAP_USER_PANIC,
                core.fault_message(),
            )));
        }
        status
    }
}

/// # Safety
/// The stream is exclusively borrowed until cleanup reports quiescence;
/// layout is static and waker is live during this call. A non-null content
/// descriptor describes the bytes payload of `Result<bytes, IoError>`.
#[no_mangle]
pub unsafe extern "C" fn hew_stream_read_start_native(
    stream: *mut HewStream,
    waker: *const HewWaker,
    layout: *const HewValueLayout,
    parent: *mut crate::coro_state::HewCoroState,
    content: *const crate::vec::HewValueLayout,
) -> *mut HewNativeStream {
    cabi_guard!(
        stream.is_null() || waker.is_null() || layout.is_null(),
        std::ptr::null_mut()
    );
    // SAFETY: compiler-provided live operands satisfy the start contract.
    let layout = unsafe { *move_elem_layout_witness(layout, "native stream read") };
    // SAFETY: the caller lends the live stream exclusively through cleanup.
    let source = unsafe { &mut *stream };
    let transport = !content.is_null() && source.inner.transport();
    let layout = if transport {
        // SAFETY: the compiler supplies the exact inner bytes descriptor.
        unsafe { *move_elem_layout_witness(content, "transport bytes") }
    } else {
        layout
    };
    let (backing, mut io) = if source.exhausted() {
        (Backing::Finished, platform::host_io::StreamIoFields::EMPTY)
    } else if let Some(core) = source.inner.watch_state() {
        // SAFETY: submission borrows this live wake descriptor.
        let waker = Arc::new(unsafe { OwnedWaker::retain(&*waker) });
        (
            Backing::TypedRead(crate::channel_core::typed::TypedRead::watch(
                Arc::clone(core),
                layout,
                waker,
            )),
            platform::host_io::StreamIoFields::EMPTY,
        )
    } else if source.inner.generator().is_some() {
        (
            Backing::Generator {
                stream,
                parent,
                closing: false,
            },
            platform::host_io::StreamIoFields::EMPTY,
        )
    } else {
        match source.channel.clone() {
            Some(core) if core.is_typed() => {
                let mut read = crate::channel_core::typed::TypedRead::new(
                    core,
                    // SAFETY: the caller lends a live descriptor during construction.
                    Arc::new(unsafe { OwnedWaker::retain(&*waker) }),
                );
                read.wait = crate::channel_core::actor::ReadWait::new(parent);
                (
                    Backing::TypedRead(read),
                    platform::host_io::StreamIoFields::EMPTY,
                )
            }
            Some(core) => (
                Backing::Pipe(core, WriteBudget::default()),
                platform::host_io::StreamIoFields::EMPTY,
            ),
            None => {
                // SAFETY: the exclusive source loan and waker survive submission.
                let (io, fields) =
                    unsafe { platform::host_io::start_stream_read(stream, layout, parent, waker) };
                (Backing::Io(io), fields)
            }
        }
    };
    io.transport = transport;
    {
        let state = StreamState {
            // SAFETY: the caller's descriptor owner remains live during construction.
            _code: unsafe { crate::code_owner::CodeRoot::acquire(layout.code_owner) },
            layout,

            backing,
            envelope: None,
            read_stream: Some(stream),
            io,
            fault: std::ptr::null_mut(),
        };
        // SAFETY: the caller lends a live descriptor during header construction.
        unsafe { HewNativeStream::new(waker, state) }
    }
}

/// Complete an immediately ready typed pipe or TCP write without creating a
/// parked operation. Returns 1 when the whole value was taken, or 0 when the
/// caller must go on to [`hew_stream_write_start_native`] with the same `data`.
/// A TCP socket may then have sent the front of the bytes already: `data` holds
/// what remains, so it must not be dropped or sent again as a whole.
///
/// # Safety
/// `sink` is borrowed live, `layout` is its static element witness, `data`
/// holds one owned element matching `layout`, and `parent` is null or the live
/// invocation frame of a resumable caller.
#[no_mangle]
pub unsafe extern "C" fn hew_stream_write_ready_native(
    sink: *mut HewSink,
    data: *mut c_void,
    layout: *const HewValueLayout,
    parent: *const crate::coro_state::HewCoroState,
) -> i32 {
    cabi_guard!(sink.is_null() || layout.is_null(), 0);
    // SAFETY: `layout` was verified non-null above.
    if data.is_null() && unsafe { crate::vec::layout_needs_slot(&*layout) } {
        return 0;
    }
    // The parked write that follows a refusal meets the cancellation.
    if crate::program_end::main_ends_here() {
        return 0;
    }
    // SAFETY: the caller supplies the same static witness as a parked write.
    let layout = unsafe { *move_elem_layout_witness(layout, "ready native stream write") };
    // SAFETY: sink, data and parent remain live across this immediate attempt.
    let sent = unsafe { super::sender::try_write_typed_ready(sink, data, layout, parent) };
    if sent {
        // The caller checks the cancellation this requests after a send.
        crate::program_end::main_ends_here();
    }
    i32::from(sent)
}

/// Begin one write, taking the value before parking on bounded capacity.
///
/// # Safety
/// The sink loan survives through quiescence. Data is one owned element;
/// layout is static and waker is live during this call.
#[no_mangle]
pub unsafe extern "C" fn hew_stream_write_start_native(
    sink: *mut HewSink,
    waker: *const HewWaker,
    data: *mut c_void,
    layout: *const HewValueLayout,
    parent: *const crate::coro_state::HewCoroState,
    park: bool,
    sink_layout: *const HewValueLayout,
    out_status: *mut i32,
) -> *mut HewNativeStream {
    cabi_guard!(out_status.is_null(), std::ptr::null_mut());
    // SAFETY: out_status is writable; clear it before validating other pointers.
    unsafe { out_status.write(0) };
    if sink.is_null() || waker.is_null() || layout.is_null() || sink_layout.is_null() {
        // SAFETY: out_status verified non-null above.
        unsafe { out_status.write(hew_cabi::managed::UNDESCRIBED) };
        return std::ptr::null_mut();
    }
    // SAFETY: `layout` was verified non-null above.
    let needs_data = unsafe { crate::vec::layout_needs_slot(&*layout) };
    if data.is_null() && needs_data {
        // SAFETY: out_status verified non-null above.
        unsafe { out_status.write(hew_cabi::managed::UNDESCRIBED) };
        return std::ptr::null_mut();
    }
    // SAFETY: the source read loan pins the endpoint and its exact descriptor.
    unsafe { super::sender::retain(sink, sink_layout, false) };
    // SAFETY: the installed owner serializes every underlying write through terminal cleanup.
    unsafe {
        match start_underlying(sink, waker, data, layout, parent, park, None) {
            Ok(operation) => operation,
            Err(status) => {
                out_status.write(status);
                std::ptr::null_mut()
            }
        }
    }
}

/// # Safety
/// The caller holds the underlying sender gate, or borrows an installed shared endpoint.
#[allow(
    clippy::too_many_lines,
    reason = "one constructor selects the existing typed, content and legacy operation backings"
)]
pub(super) unsafe fn start_underlying(
    sink: *mut HewSink,
    waker: *const HewWaker,
    data: *mut c_void,
    layout: *const HewValueLayout,
    parent: *const crate::coro_state::HewCoroState,
    park: bool,
    direct: Option<hew_cabi::sink::DirectWriteAttempt>,
) -> Result<*mut HewNativeStream, i32> {
    // SAFETY: the compiler provides a static descriptor and a live owned value.
    let layout = unsafe { *move_elem_layout_witness(layout, "native stream write") };
    // SAFETY: this operation pins the endpoint while inspecting its shared backing.
    let owner = unsafe { super::sender::shared(sink) };
    // SAFETY: an adapter endpoint pins its shared sender through this exclusive loan.
    if let Some(owner) = owner {
        return Ok({
            let state = StreamState {
                // SAFETY: the caller retains this descriptor until the operation owns it.
                _code: unsafe { crate::code_owner::CodeRoot::acquire(layout.code_owner) },
                layout,
                // SAFETY: the caller retains this descriptor during operation construction.

                // SAFETY: the shared endpoint, parent and typed input remain live for construction.
                backing: Backing::Shared(Box::new(unsafe {
                    super::sender::SharedWrite::new(owner, sink, parent, park, data, &layout)?
                })),
                envelope: None,
                read_stream: None,
                io: platform::host_io::StreamIoFields::EMPTY,
                fault: std::ptr::null_mut(),
            };
            // SAFETY: the caller lends a live descriptor during header construction.
            unsafe { HewNativeStream::new(waker, state) }
        });
    }
    // SAFETY: the shared admission gate pins the underlying queue reference.
    let raw = unsafe { (*sink).channel_core_ptr().cast::<ChannelCore>() };
    let core = if raw.is_null() {
        None
    } else {
        // SAFETY: the sink retains this channel Arc while the operation acquires its own reference.
        unsafe { Arc::increment_strong_count(raw) };
        // SAFETY: the preceding increment transferred exactly one channel reference to this operation.
        Some(unsafe { Arc::from_raw(raw) })
    };
    if let Some(core) = core.as_ref().filter(|core| core.is_typed()) {
        // SAFETY: the caller retains the borrowed waker descriptor during construction.
        let receipt_waker = Arc::new(unsafe { OwnedWaker::retain(&*waker) });
        return Ok({
            let state = StreamState {
                // SAFETY: the checked descriptor pins its defining code during root acquisition.
                _code: unsafe { crate::code_owner::CodeRoot::acquire(layout.code_owner) },
                layout,
                // SAFETY: the enclosing operation retains the typed input and parent until admission or cancellation.
                backing: Backing::TypedWrite(unsafe {
                    crate::channel_core::typed::TypedWrite::new(
                        Arc::clone(core),
                        data,
                        layout,
                        parent,
                        Arc::clone(&receipt_waker),
                    )
                }),
                envelope: None,
                read_stream: None,
                io: platform::host_io::StreamIoFields::EMPTY,
                fault: std::ptr::null_mut(),
            };
            // SAFETY: the caller lends a live descriptor during header construction.
            unsafe { HewNativeStream::new(waker, state) }
        });
    }
    if !park {
        // SAFETY: `try_send` clears any leftover probe state before running.
        let _ = unsafe { (*sink).take_direct_write() };
        // SAFETY: legacy content backings perform one nonparking capacity attempt.
        let (immediate, io) =
            unsafe { platform::host_io::try_nonblocking_stream_write(sink, data, layout, parent) }?;
        return Ok({
            let state = StreamState {
                // SAFETY: the caller's descriptor owner remains live during construction.
                _code: unsafe { crate::code_owner::CodeRoot::acquire(layout.code_owner) },
                layout,
                backing: Backing::Immediate(immediate),
                envelope: None,
                read_stream: None,
                io,
                fault: std::ptr::null_mut(),
            };
            // SAFETY: the caller lends a live descriptor during header construction.
            unsafe { HewNativeStream::new(waker, state) }
        });
    }
    // SAFETY: caller holds exclusive sink loan; take probe outcome once for start.
    let direct = direct.unwrap_or_else(|| unsafe { (*sink).take_direct_write() });
    if let Some(started) =
        // SAFETY: caller holds exclusive sink loan and live operands through reactor start.
        unsafe {
            platform::host_io::try_start_sink_reactor_write(
                sink, waker, data, layout, parent, direct,
            )
        }
    {
        let (reactor_io, io) = started?;
        return Ok({
            let state = StreamState {
                // SAFETY: the checked descriptor pins its defining code during root acquisition.
                _code: unsafe { crate::code_owner::CodeRoot::acquire(layout.code_owner) },
                layout,
                backing: Backing::Io(reactor_io),
                envelope: None,
                read_stream: None,
                io,
                fault: std::ptr::null_mut(),
            };
            // SAFETY: the caller lends a live descriptor during header construction.
            unsafe { HewNativeStream::new(waker, state) }
        });
    }
    // SAFETY: the source value transfers exactly once at operation construction.
    let envelope = unsafe { move_elem_envelope(data, &layout, "native stream write") };
    // A finished sink has released its backing, so there is nothing left to
    // inspect for a queue or a transport. Report the closed status the write
    // poll already carries; `Drop` releases the element this operation took.
    // SAFETY: sink is a live exclusive loan.
    if unsafe { (*sink).is_closed() } {
        return Ok({
            let state = StreamState {
                // SAFETY: the caller retains this descriptor until the operation owns it.
                _code: unsafe { crate::code_owner::CodeRoot::acquire(layout.code_owner) },
                layout,
                backing: Backing::Finished,
                envelope: Some(envelope),
                read_stream: None,
                io: platform::host_io::StreamIoFields::EMPTY,
                fault: std::ptr::null_mut(),
            };
            // SAFETY: the caller lends a live descriptor during header construction.
            unsafe { HewNativeStream::new(waker, state) }
        });
    }
    let (backing, envelope) = match core {
        Some(core) => {
            core.stamp_elem_layout(&layout);
            let budget = WriteBudget::capture(core.is_delivery());
            (Backing::Pipe(core, budget), Some(envelope))
        }
        #[cfg(target_arch = "wasm32")]
        None => {
            // SAFETY: sink is a live exclusive loan.
            let written =
                platform::host_io::StreamImmediate::write(unsafe { &mut *sink }, &envelope);
            (Backing::Immediate(written), Some(envelope))
        }
        #[cfg(not(target_arch = "wasm32"))]
        None => platform::host_io::missing_stream_pipe_backing("write"),
    };
    Ok({
        let state = StreamState {
            // SAFETY: the caller's descriptor owner remains live during construction.
            _code: unsafe { crate::code_owner::CodeRoot::acquire(layout.code_owner) },
            layout,
            backing,
            envelope,
            read_stream: None,
            io: platform::host_io::StreamIoFields::EMPTY,
            fault: std::ptr::null_mut(),
        };
        // SAFETY: the caller lends a live descriptor during header construction.
        unsafe { HewNativeStream::new(waker, state) }
    })
}

/// Poll a receive: 0 pending, 1 value, 2 EOF, 3 fault, 4 transport error.
///
/// # Safety
/// Operation is a live exclusive read operation; out is one writable element.
#[no_mangle]
pub unsafe extern "C" fn hew_stream_read_poll_native(operation: *mut HewNativeStream) -> i32 {
    cabi_guard!(operation.is_null(), 2);
    let through = crate::turn_poll::ParkThrough::open();
    // A poll takes the item, which then leaves the pipe with this read. Leave
    // it to other receivers if `main` already ends here.
    if crate::program_end::main_ends_here() {
        return 0;
    }
    // SAFETY: forwarded from the caller.
    crate::program_end::wait_status(unsafe { poll_read(operation, &through) }, 0)
}

/// # Safety
/// As [`hew_stream_read_poll_native`], with a non-null operation.
unsafe fn poll_read(
    operation: *mut HewNativeStream,
    through: &crate::turn_poll::ParkThrough,
) -> i32 {
    // SAFETY: the creator reference remains live throughout this exclusive poll.
    let owner = unsafe { HewNativeStream::borrow(operation) };
    // SAFETY: the caller lends the live exclusive operation.
    let operation = unsafe { &mut **(*operation).state.get() };
    let (status, item) = match &mut operation.backing {
        Backing::TypedRead(read) => {
            let status = read.poll();
            if status == 0 {
                operation.fault = read.wait.cycle();
                if !operation.fault.is_null() {
                    return 3;
                }
            }
            (status, None)
        }
        Backing::Pipe(core, _) => core.poll_recv_observed(&owner),
        Backing::Io(io) => {
            // SAFETY: the operation owns this live async request.
            unsafe { operation.io.poll_io(*io, operation.layout.size) }
        }
        Backing::Shared(_) | Backing::Immediate(_) | Backing::TypedWrite(_) => {
            std::process::abort()
        }
        Backing::Generator { stream, parent, .. } => {
            // SAFETY: the operation retains the exclusive stream and parent loans.
            let status = through.call(|| unsafe {
                (**stream)
                    .inner
                    .generator()
                    .expect("generator backing")
                    .poll_native(*parent)
            });
            (status, None)
        }
        // A read never begins on a finished backing; report end of data.
        Backing::Finished => (2, None),
    };
    if status == 2 && operation.io.transport {
        if let Some(stream) = operation.read_stream.take() {
            // SAFETY: this operation retains its exclusive source loan.
            unsafe { (*stream).remaining = Some(0) };
        }
    }
    if status == 1 {
        if let Some(stream) = operation.read_stream.take() {
            // SAFETY: the operation holds its source loan through cleanup.
            unsafe { (*stream).received() };
        }
        operation.envelope = item;
    }
    status
}

/// The fault a receive or send reports after its poll answered failure (3):
/// the faulted pipe, a managed allocation refusal or a failed write.
///
/// # Safety
/// Operation is a live operation whose last poll reported failure.
#[no_mangle]
pub unsafe extern "C" fn hew_stream_operation_fault_native(
    operation: *mut HewNativeStream,
) -> *mut crate::fault::HewFault {
    cabi_guard!(operation.is_null(), std::ptr::null_mut());
    // SAFETY: the creator exclusively lends state; notifications access only the header.
    let state = unsafe { &mut **(*operation).state.get() };
    // SAFETY: the operation owns its unpublished-result diagnostic.
    if !state.fault.is_null() {
        // SAFETY: the caller retains this live operation throughout the exclusive access.
        return std::mem::replace(&mut state.fault, std::ptr::null_mut());
    }
    // SAFETY: the enclosing stream operation retains this async request.
    if let Backing::Io(io) = &state.backing {
        // SAFETY: the enclosing stream operation retains this async request.
        if let Some(code) = unsafe { io.failure_trap() } {
            return crate::fault::hew_fault_new(code);
        }
    }
    // SAFETY: the caller holds this operation's exclusive poll loan.
    if let Backing::Shared(write) = &mut state.backing {
        // SAFETY: this owned write reported a terminal failure.
        return unsafe { write.take_fault() };
    }
    // SAFETY: the operation exclusively owns this immediate terminal fault.
    if let Backing::Immediate(immediate) = &mut state.backing {
        return immediate.take_fault();
    }
    // SAFETY: the operation owns the unique terminal generator fault transfer.
    if let Backing::Generator { stream, .. } = &state.backing {
        let mut fault = std::ptr::null_mut();
        // SAFETY: the exclusive operation loan pins this terminal generator and its fault slot.
        unsafe {
            let generator = (**stream)
                .inner
                .generator()
                .expect("generator backing")
                .generator;
            crate::generator_checked::hew_checked_generator_take_fault(generator, &raw mut fault);
        }
        return fault;
    }
    let message = match &state.backing {
        Backing::TypedRead(read) => return read.fault(),
        Backing::Pipe(core, _) => core.fault_message(),
        Backing::Io(io) => {
            // SAFETY: the operation owns this live async request.
            unsafe { io.failure_message() }.unwrap_or_else(|| "stream I/O failed".to_string())
        }
        Backing::Shared(_)
        | Backing::Immediate(_)
        | Backing::Generator { .. }
        | Backing::TypedWrite(_) => {
            unreachable!()
        }
        Backing::Finished => "stream operation on a finished stream".to_string(),
    };
    Box::into_raw(Box::new(crate::fault::HewFault::with_message(
        crate::internal::types::HEW_TRAP_USER_PANIC,
        message,
    )))
}

/// Transfer one ready element after the producer is quiescent.
///
/// # Safety
/// Operation has a ready read and out is one writable element slot.
#[no_mangle]
pub unsafe extern "C" fn hew_stream_read_take_native(
    operation: *mut HewNativeStream,
    out: *mut c_void,
) -> i32 {
    cabi_guard!(operation.is_null() || out.is_null(), 2);
    // SAFETY: the caller lends the live exclusive operation.
    let operation = unsafe { &mut **(*operation).state.get() };
    if let Backing::TypedRead(read) = &mut operation.backing {
        // SAFETY: out is writable storage of the operation's exact element descriptor.
        return i32::from(unsafe { read.take(out) });
    }
    if let Backing::Generator { stream, .. } = &mut operation.backing {
        // SAFETY: the operation retains the unique Stream loan and out has its exact yield layout.
        return i32::from(unsafe {
            (**stream)
                .inner
                .generator()
                .expect("generator backing")
                .take_native(out)
        });
    }
    // SAFETY: the temporary content image is decoded into the caller's unpublished slot.
    if let Some(status) = unsafe {
        operation
            .io
            .take_read_content(&operation.layout, out, &mut operation.fault)
    } {
        return status;
    }
    if operation.io.transport {
        let Backing::Io(io) = operation.backing else {
            unreachable!()
        };
        // SAFETY: the request is retained until the take completes.
        let Some(error) = (unsafe { io.take_read_failure() }) else {
            return 0;
        };
        let stream = operation
            .read_stream
            .take()
            .expect("exclusive transport loan");
        // SAFETY: caller retains the exclusive loan and writable result slot.
        unsafe {
            (*stream).remaining = Some(0);
            return super::publish_read_error(&error, out, &mut operation.fault);
        }
    }
    let item = operation.envelope.take();
    // SAFETY: out receives the descriptor's sole owned value.
    unsafe {
        receive_elem_envelope(
            item,
            out,
            &operation.layout,
            "native stream read",
            &mut operation.fault,
        )
    }
}

/// Poll a write: 0 pending, 1 transferred, 2 closed, 3 failure, 4 timed out
/// (a socket write deadline passed; [`hew_stream_write_committed_native`]
/// reports how much of the item reached the OS).
///
/// # Safety
/// Operation is a live exclusive write operation.
#[no_mangle]
pub unsafe extern "C" fn hew_stream_write_poll_native(operation: *mut HewNativeStream) -> i32 {
    cabi_guard!(operation.is_null(), 2);
    // A poll sends the item. Do not send it for a `main` that already ends.
    if crate::program_end::main_ends_here() {
        return 0;
    }
    // SAFETY: forwarded from the caller.
    crate::program_end::wait_status(unsafe { poll_write(operation) }, 0)
}

/// # Safety
/// As [`hew_stream_write_poll_native`], with a non-null operation.
pub(super) unsafe fn poll_write(operation: *mut HewNativeStream) -> i32 {
    // SAFETY: the creator reference remains live throughout this exclusive poll.
    let owner = unsafe { HewNativeStream::borrow(operation) };
    // SAFETY: the caller lends the live exclusive operation.
    let operation = unsafe { &mut **(*operation).state.get() };
    match &mut operation.backing {
        Backing::TypedWrite(write) => write.poll(),
        Backing::Immediate(immediate) => immediate.status(),
        Backing::Shared(write) => {
            // SAFETY: this operation drives the unique pending frame under shared sender admission.
            unsafe { write.poll(&operation.layout, &owner) }
        }
        Backing::Pipe(core, budget) => {
            let Some(envelope) = operation.envelope.take() else {
                return 1;
            };
            if budget.expired() {
                core.withdraw_sender(&owner);
                operation.envelope = Some(envelope);
                return 4;
            }
            let (status, envelope) = core.poll_send_observed(&owner, envelope);
            operation.envelope = envelope;
            if status == 0 && budget.expired_or_arm(&owner.waker) {
                core.withdraw_sender(&owner);
                return 4;
            }
            status
        }
        Backing::Io(io) => {
            // SAFETY: this operation owns the live async request.
            unsafe { io.poll_write() }
        }
        Backing::Generator { .. } | Backing::TypedRead(_) => std::process::abort(),
        Backing::Finished => 2,
    }
}

/// Bytes of the item a timed-out socket write committed to the OS before its
/// deadline; `0` for any other operation. The peer's view of them is unknown.
///
/// # Safety
/// Operation is a live write operation whose last poll answered 4.
#[no_mangle]
pub unsafe extern "C" fn hew_stream_write_committed_native(operation: *mut HewNativeStream) -> i64 {
    cabi_guard!(operation.is_null(), 0);
    // SAFETY: the creator exclusively lends state; notifications access only the header.
    let state = unsafe { &**(*operation).state.get() };
    // SAFETY: the caller lends the live operation.
    match &state.backing {
        // SAFETY: the operation owns this live async request.
        Backing::Io(io) => unsafe { io.timed_out_committed(state.io.committed_offset()) },
        // SAFETY: this retained write reported the timeout being observed.
        Backing::Shared(write) => unsafe { write.committed() },
        _ => 0,
    }
}

/// # Safety
/// Operation is live; cancellation precedes draining a pending operation.
#[no_mangle]
pub unsafe extern "C" fn hew_stream_cancel_native(operation: *mut HewNativeStream) {
    cabi_guard!(operation.is_null());
    // SAFETY: the creator exclusively lends state; notifications access only the header.
    let state = unsafe { &mut **(*operation).state.get() };
    // SAFETY: the caller lends the live exclusive operation.
    match &mut state.backing {
        Backing::TypedWrite(write) => write.cancel(),
        Backing::TypedRead(read) => read.cancel(),
        // SAFETY: this operation owns and exclusively cancels its child write.
        Backing::Shared(write) => unsafe { write.cancel() },
        Backing::Io(io) => {
            // SAFETY: this operation owns the async request.
            unsafe { io.cancel() };
        }
        // A pipe registration is withdrawn by the read slot the await entry
        // parked on, not here.
        Backing::Generator {
            stream,
            parent,
            closing,
        } => {
            *closing = true;
            // SAFETY: the live operation owns both exclusive loans through drain.
            unsafe {
                (**stream)
                    .inner
                    .generator()
                    .expect("generator backing")
                    .cancel(*parent);
            }
        }
        Backing::Pipe(..) | Backing::Immediate(_) | Backing::Finished => {}
    }
}

/// # Safety
/// Operation is live and waker obeys the borrowed descriptor contract.
#[no_mangle]
pub unsafe extern "C" fn hew_stream_cleanup_status_native(
    operation: *mut HewNativeStream,
    waker: *const HewWaker,
) -> i32 {
    cabi_guard!(operation.is_null(), 1);
    // SAFETY: the creator exclusively lends state; notifications access only the header.
    let state = unsafe { &mut **(*operation).state.get() };
    // SAFETY: the caller lends the live exclusive operation.
    match &mut state.backing {
        // SAFETY: the owner retains the source loan and live waker through quiescence.
        Backing::Shared(write) => unsafe { write.cleanup(waker) },
        Backing::Io(io) => {
            // SAFETY: this operation owns the async request.
            unsafe { io.cleanup_status(waker) }
        }
        // Nothing borrowed a handle beyond this call, so the operation is
        // already quiescent.
        Backing::Generator {
            stream,
            parent,
            closing,
        } => {
            if !*closing {
                return 1;
            }
            // SAFETY: producer cancellation uses the existing checked close driver.
            unsafe {
                let generator = (**stream)
                    .inner
                    .generator()
                    .expect("generator backing")
                    .generator;
                let status = crate::generator_checked::close_step(generator, *parent);
                i32::from(status != crate::coro_state::CoroStatus::Pending as i32)
            }
        }
        Backing::Pipe(..)
        | Backing::TypedRead(_)
        | Backing::TypedWrite(_)
        | Backing::Immediate(_)
        | Backing::Finished => {
            let _ = waker;
            1
        }
    }
}

/// # Safety
/// Operation is uniquely owned and its producer cleanup status is ready.
pub unsafe extern "C" fn hew_stream_operation_free_native(operation: *mut HewNativeStream) {
    cabi_guard!(operation.is_null());
    // SAFETY: caller transfers the drained operation's unique creator reference.
    // SAFETY: consume the one creator reference, leaving notification upgrades
    // with access to the immutable header only.
    let owner = unsafe { Arc::from_raw(operation) };
    owner.armed.store(false, Ordering::Release);
    // SAFETY: producer quiescence and the exclusive creator contract end all
    // state access. Destroy semantic owners here, never on a notifier thread.
    unsafe { ManuallyDrop::drop(&mut *owner.state.get()) };
}

/// A typed Pipe receipt borrows the outer sender's slot until queue admission succeeds.
pub(super) unsafe fn borrows_write_input(operation: *const HewNativeStream) -> bool {
    // SAFETY: the creator exclusively lends state; notifications access only the header.
    let state = unsafe { &**(*operation).state.get() };
    // SAFETY: the caller retains this live operation throughout the exclusive access.
    matches!(state.backing, Backing::TypedWrite(_))
}

unsafe fn free_operation(owner: *mut c_void) {
    // SAFETY: the cursor has consumed the detached envelope and owns the creator reference.
    unsafe { hew_stream_operation_free_native(owner.cast()) };
}

/// Consume a quiescent operation, closing an untransferred element before its
/// operation and producer references are released.
/// # Safety
/// `operation` is uniquely owned and its producer cleanup status is ready.
#[no_mangle]
pub unsafe extern "C" fn hew_stream_operation_release_begin(
    operation: *mut HewNativeStream,
) -> *mut crate::release_walker::HewReleaseCursor {
    use crate::release_walker::{HewReleaseCursor, ReleaseItem};
    cabi_guard!(operation.is_null(), std::ptr::null_mut());
    // SAFETY: the quiescent creator exclusively owns mutable state.
    let state = unsafe { &mut **(*operation).state.get() };
    // SAFETY: quiescence excludes producers borrowing the operation's storage.
    let value = state.envelope.take();
    // SAFETY: the operation retains its exact descriptor through this transfer.
    let layout = state.layout;
    // SAFETY: the operation is exclusively owned after producer quiescence.
    let typed_read = if matches!(state.backing, Backing::TypedRead(_)) {
        let Backing::TypedRead(read) = std::mem::replace(&mut state.backing, Backing::Finished)
        else {
            unreachable!()
        };
        read.release_begin()
    } else {
        std::ptr::null_mut()
    };
    let shared = match &mut state.backing {
        // SAFETY: the quiescent child and input transfer once to the returned cursor.
        Backing::Shared(write) => unsafe { write.release_cursor(layout) },
        // SAFETY: quiescence excludes all concurrent access to immediate fault and release state.
        Backing::Immediate(immediate) => unsafe { immediate.release_begin() },
        _ => std::ptr::null_mut(),
    };
    // SAFETY: each fresh cursor transfers its own retained payload account.
    let shared = unsafe { HewReleaseCursor::join([typed_read, shared]) };
    let storage = ReleaseItem::Storage {
        owner: operation.cast(),
        free: free_operation,
    };
    let Some(value) = value else {
        if shared.is_null() {
            // SAFETY: no envelope or child cleanup retains the quiescent operation.
            unsafe { free_operation(operation.cast()) };
        } else {
            // SAFETY: child cleanup owns the operation's final storage release.
            unsafe { HewReleaseCursor::after(shared, storage) };
        }
        return shared;
    };
    let envelope = HewReleaseCursor::envelopes(vec![value], Some(layout), storage);
    // SAFETY: the owner storage remains pinned until its child/input cursors finish.
    unsafe { HewReleaseCursor::join([shared, envelope]) }
}

/// # Safety
/// The exclusive source loan survives this operation and its producer drain.
pub(crate) unsafe fn read_content(
    stream: *mut HewStream,
    deadline: crate::request_deadline::RequestDeadline,
    owner: Option<&crate::owned_value_budget::ValueOwner>,
) -> Result<Option<Vec<u8>>, IoFailure> {
    // SAFETY: the producer owns the exclusive heap-handle loan.
    let stream = unsafe { &mut *stream };
    if std::mem::take(&mut stream.timeout_pending) {
        return Err(IoFailure::read_timeout());
    }
    let _ = crate::stream::take_last_error();
    let started_in_time = !deadline.expired();
    let item = stream.inner.next_for(owner);
    // A synchronous host read cannot be interrupted once it starts. A
    // completed chunk has advanced the file cursor and must be delivered.
    stream.timeout_pending = item.is_some() && started_in_time && deadline.expired();
    match IoFailure::take_recorded() {
        Some(failure) => Err(failure),
        None => Ok(item),
    }
}

#[cfg(not(target_arch = "wasm32"))]
mod native_blocking {
    use std::ffi::c_void;
    use std::sync::Arc;

    use super::HewSink;
    use crate::async_io::{self, HewAsyncIo, IoFailure};
    use crate::wake::HewWaker;

    /// # Safety
    /// The exclusive sink loan survives this operation and its producer drain.
    pub(crate) unsafe fn write_content(sink: *mut HewSink, data: &[u8]) -> Result<(), IoFailure> {
        let _ = crate::stream::take_last_error();
        // SAFETY: the producer owns the exclusive heap-handle loan.
        unsafe { (*sink).write_item(data) };
        match IoFailure::take_recorded() {
            Some(failure) => Err(failure),
            None => Ok(()),
        }
    }

    unsafe extern "C" fn retain_thread(context: *mut c_void) {
        // SAFETY: the synchronous adapter lends a live Arc<Thread> descriptor.
        unsafe { Arc::increment_strong_count(context.cast::<std::thread::Thread>()) };
    }

    unsafe extern "C" fn release_thread(context: *mut c_void) {
        // SAFETY: this consumes one reference retained by the operation.
        unsafe { Arc::decrement_strong_count(context.cast::<std::thread::Thread>()) };
    }

    unsafe extern "C" fn notify_thread(context: *mut c_void) {
        // SAFETY: the operation retains the thread through notification.
        unsafe { &*context.cast::<std::thread::Thread>() }.unpark();
    }

    /// Synchronous C ABI stream entries wait on the same readiness operation.
    /// Native coroutine entries above retain their ordinary suspend/resume path.
    fn wait_tcp(start: impl FnOnce(&HewWaker) -> *const HewAsyncIo) -> *const HewAsyncIo {
        let thread = Arc::new(std::thread::current());
        let waker = HewWaker {
            context: Arc::as_ptr(&thread).cast_mut().cast(),
            wake: notify_thread,
            retain: retain_thread,
            release: release_thread,
        };
        let operation = start(&waker);
        // SAFETY: the start closure transfers its live creator reference; the
        // blocking caller retains the backing until both readiness and quiescence.
        unsafe {
            while async_io::request_status(operation) == 0 {
                std::thread::park();
            }
            while async_io::hew_async_io_cleanup_status(operation, &raw const waker) == 0 {
                std::thread::park();
            }
            async_io::hew_async_io_restore_error(operation);
        }
        operation
    }

    pub(crate) fn blocking_tcp_read(connection: i32) -> Option<Vec<u8>> {
        let operation = wait_tcp(|waker| {
            // SAFETY: the synchronous backing retains its borrowed connection.
            unsafe { async_io::hew_async_tcp_read(connection, waker) }
        });
        // SAFETY: wait_tcp transfers a ready, drained operation reference.
        unsafe {
            let (_, item) = async_io::take_stream_item(operation);
            async_io::hew_async_io_free(operation);
            item
        }
    }

    pub(crate) fn blocking_tcp_write(connection: i32, content: &[u8]) {
        let operation = wait_tcp(|waker| {
            // SAFETY: the synchronous backing retains its borrowed connection.
            unsafe {
                async_io::start_tcp_stream_write(
                    connection,
                    async_io::content::Content::unbounded(content.to_vec()),
                    waker,
                )
            }
        });
        // SAFETY: wait_tcp transfers a ready, drained operation reference.
        unsafe { async_io::hew_async_io_free(operation) };
    }

    #[cfg(test)]
    pub(in super::super) struct TestReactor;

    #[cfg(test)]
    impl TestReactor {
        pub(in super::super) fn new() -> Self {
            // The worker-less runtime test guard does not run scheduler startup,
            // which reopens admission after an earlier runtime's shutdown.
            crate::reactor::reset_listener_admission();
            Self
        }
    }

    #[cfg(test)]
    impl Drop for TestReactor {
        fn drop(&mut self) {
            crate::reactor::reactor_shutdown();
        }
    }
}

#[cfg(all(test, not(target_arch = "wasm32")))]
pub(super) use native_blocking::TestReactor;
#[cfg(not(target_arch = "wasm32"))]
pub(crate) use native_blocking::{blocking_tcp_read, blocking_tcp_write, write_content};

#[cfg(all(test, not(target_arch = "wasm32")))]
#[path = "delivery_tests.rs"]
mod delivery_tests;

#[cfg(test)]
mod tests {
    use super::*;
    use hew_cabi::vec::HewTypeOwnershipKind;
    use std::sync::atomic::AtomicUsize;
    use std::sync::mpsc;
    use std::time::Duration;

    unsafe extern "C" fn retain(context: *mut c_void) {
        // SAFETY: each test descriptor starts with a live Arc sender.
        unsafe { Arc::increment_strong_count(context.cast::<mpsc::Sender<()>>()) };
    }

    unsafe extern "C" fn release(context: *mut c_void) {
        // SAFETY: every release consumes one retained callback reference.
        unsafe { Arc::decrement_strong_count(context.cast::<mpsc::Sender<()>>()) };
    }

    unsafe extern "C" fn notify(context: *mut c_void) {
        // SAFETY: OwnedWaker retains this sender through notification.
        let sender = unsafe { &*context.cast::<mpsc::Sender<()>>() };
        let _ = sender.send(());
    }

    fn waker(sender: &Arc<mpsc::Sender<()>>) -> HewWaker {
        HewWaker {
            context: Arc::as_ptr(sender).cast_mut().cast(),
            wake: notify,
            retain,
            release,
        }
    }

    unsafe extern "C-unwind" fn drop_owned(slot: *mut c_void) {
        // SAFETY: the descriptor describes one owned Box of a shared counter.
        let pointer = unsafe { *slot.cast::<*mut Arc<AtomicUsize>>() };
        // SAFETY: the envelope is this Box's sole owner.
        let counter = unsafe { Box::from_raw(pointer) };
        counter.fetch_add(1, Ordering::SeqCst);
    }

    unsafe extern "C-unwind" fn drop_sink(slot: *mut c_void) {
        // SAFETY: the descriptor describes one owning sink handle.
        unsafe { super::super::hew_sink_close(slot.cast::<*mut HewSink>().read()) };
    }

    pub(super) fn sink_layout() -> HewValueLayout {
        static MANAGED: hew_cabi::managed::HewManagedValueDescriptor =
            hew_cabi::managed::HewManagedValueDescriptor {
                slot_bytes: size_of::<*mut HewSink>() as u64,
                visit: Some(super::super::sender::hew_managed_visit_sink),
            };
        HewValueLayout {
            size: size_of::<*mut HewSink>(),
            align: align_of::<*mut HewSink>(),
            ownership_kind: HewTypeOwnershipKind::LayoutManaged,
            release_flags: 0,
            clone_fn: None,
            drop_fn: Some(drop_sink),
            release_start: None,
            code_owner: std::ptr::null(),
            managed: &raw const MANAGED,
        }
    }

    fn owned_layout() -> HewValueLayout {
        static MANAGED: hew_cabi::managed::HewManagedValueDescriptor =
            hew_cabi::managed::HewManagedValueDescriptor {
                slot_bytes: 8,
                visit: None,
            };
        HewValueLayout {
            code_owner: core::ptr::null(),
            managed: &raw const MANAGED,
            size: size_of::<usize>(),
            align: align_of::<usize>(),
            ownership_kind: HewTypeOwnershipKind::LayoutManaged,
            release_flags: 0,
            clone_fn: None,
            drop_fn: Some(drop_owned),

            release_start: None,
        }
    }

    #[test]
    fn ready_receive_defers_typed_values_to_their_owned_receipt() {
        let (signal, _notifications) = mpsc::channel();
        let signal = Arc::new(signal);
        let wake = waker(&signal);
        let metadata = hew_cabi::managed::HewManagedValueDescriptor {
            slot_bytes: 8,
            visit: None,
        };
        let layout = HewValueLayout {
            size: 8,
            align: 8,
            ownership_kind: hew_cabi::value::HewTypeOwnershipKind::Plain,
            release_flags: 0,
            clone_fn: None,
            drop_fn: None,
            release_start: None,
            code_owner: std::ptr::null(),
            managed: &raw const metadata,
        };
        let mut sink = std::ptr::null_mut();
        // SAFETY: all endpoints, descriptors and borrowed source slots outlive
        // their operation and consuming cleanup. The output receives one owner.
        unsafe {
            let stream = super::super::hew_stream_pipe_native(1, &raw const layout, &raw mut sink);
            let mut value = 71_i64;
            let write = start_underlying(
                sink,
                &raw const wake,
                (&raw mut value).cast(),
                &raw const layout,
                std::ptr::null(),
                true,
                None,
            )
            .unwrap();
            assert_eq!(hew_stream_write_poll_native(write), 1);
            crate::release_walker::hew_release_sync(hew_stream_operation_release_begin(write));
            let mut output = -1_i64;
            let mut fault = std::ptr::null_mut();
            assert_eq!(
                hew_stream_read_ready_native(
                    stream,
                    &raw const layout,
                    (&raw mut output).cast(),
                    &raw mut fault,
                    std::ptr::null_mut(),
                ),
                0
            );
            assert_eq!(output, -1);
            assert!(fault.is_null());
            let read = hew_stream_read_start_native(
                stream,
                &raw const wake,
                &raw const layout,
                std::ptr::null_mut(),
                std::ptr::null(),
            );
            assert_eq!(hew_stream_read_poll_native(read), 1);
            assert_eq!(
                hew_stream_read_take_native(read, (&raw mut output).cast()),
                1
            );
            assert_eq!(output, 71);
            crate::release_walker::hew_release_sync(hew_stream_operation_release_begin(read));
            super::super::hew_sink_close(sink);
            super::super::hew_stream_close(stream);
        }
        assert_eq!(Arc::strong_count(&signal), 1);
    }

    #[test]
    fn owner_release_destroys_state_before_a_racing_notification_finishes() {
        use std::sync::{Barrier, Mutex};

        struct Notification {
            entered: Barrier,
            finish: Barrier,
            calls: AtomicUsize,
        }
        unsafe extern "C" fn retain_notification(context: *mut c_void) {
            // SAFETY: the descriptor borrows one live Arc allocation.
            unsafe { Arc::increment_strong_count(context.cast::<Notification>()) };
        }
        unsafe extern "C" fn release_notification(context: *mut c_void) {
            // SAFETY: each retained descriptor owns one Arc reference.
            unsafe { Arc::decrement_strong_count(context.cast::<Notification>()) };
        }
        unsafe extern "C" fn notify_blocked(context: *mut c_void) {
            // SAFETY: the retained descriptor pins its immutable context.
            let target = unsafe { &*context.cast::<Notification>() };
            if target.calls.fetch_add(1, Ordering::SeqCst) == 0 {
                target.entered.wait();
                target.finish.wait();
            }
        }
        unsafe extern "C-unwind" fn drop_on_owner(slot: *mut c_void) {
            // SAFETY: the envelope uniquely owns this boxed thread recorder.
            let record = unsafe {
                Box::from_raw(*slot.cast::<*mut Arc<Mutex<Vec<std::thread::ThreadId>>>>())
            };
            record.lock().unwrap().push(std::thread::current().id());
        }
        let notification = Arc::new(Notification {
            entered: Barrier::new(2),
            finish: Barrier::new(2),
            calls: AtomicUsize::new(0),
        });
        let wake = HewWaker {
            context: Arc::as_ptr(&notification).cast_mut().cast(),
            wake: notify_blocked,
            retain: retain_notification,
            release: release_notification,
        };
        let drops = Arc::new(Mutex::new(Vec::<std::thread::ThreadId>::new()));
        let pointer = Box::into_raw(Box::new(Arc::clone(&drops)));
        let layout = HewValueLayout {
            drop_fn: Some(drop_on_owner),
            ..owned_layout()
        };
        // SAFETY: the operation takes the boxed owner once; the notifier only
        // borrows its immutable header while the creator destroys state.
        unsafe {
            let operation = HewNativeStream::new(
                &raw const wake,
                StreamState {
                    layout,
                    backing: Backing::Finished,
                    envelope: Some((pointer as usize).to_ne_bytes().to_vec()),
                    read_stream: None,
                    io: platform::host_io::StreamIoFields::EMPTY,
                    fault: std::ptr::null_mut(),
                    _code: crate::code_owner::CodeRoot::acquire(layout.code_owner),
                },
            );
            let weak = {
                let owner = HewNativeStream::borrow(operation);
                Arc::downgrade(&owner)
            };
            let racing = weak.clone();
            let notifier = std::thread::spawn(move || racing.upgrade().unwrap().wake());
            notification.entered.wait();
            hew_stream_operation_free_native(operation);
            assert_eq!(*drops.lock().unwrap(), [std::thread::current().id()]);
            // A notification already holds the header, but the creator's
            // release disarms every subsequent notification through it.
            weak.upgrade().unwrap().wake();
            assert_eq!(notification.calls.load(Ordering::SeqCst), 1);
            notification.finish.wait();
            notifier.join().unwrap();
            assert!(weak.upgrade().is_none());
            assert_eq!(drops.lock().unwrap().len(), 1);
            assert_eq!(Arc::strong_count(&notification), 1);
        }
    }

    #[test]
    fn cancelled_pipe_write_releases_unsent_owner_and_observation() {
        let (signal, notifications) = mpsc::channel();
        let signal = Arc::new(signal);
        let wake = waker(&signal);
        let drops = Arc::new(AtomicUsize::new(0));
        let layout = owned_layout();
        let mut sink = std::ptr::null_mut();
        // SAFETY: every slot/handle remains live until its sole owner is released.
        unsafe {
            let stream = super::super::hew_stream_pipe_native(1, &raw const layout, &raw mut sink);
            let mut first = Box::into_raw(Box::new(Arc::clone(&drops)));
            let first_op = start_underlying(
                sink,
                &raw const wake,
                (&raw mut first).cast(),
                &raw const layout,
                std::ptr::null(),
                true,
                None,
            );
            let first_op = first_op.unwrap();
            assert_eq!(hew_stream_write_poll_native(first_op), 1);
            hew_stream_operation_free_native(first_op);
            let mut second = Box::into_raw(Box::new(Arc::clone(&drops)));
            let second_op = start_underlying(
                sink,
                &raw const wake,
                (&raw mut second).cast(),
                &raw const layout,
                std::ptr::null(),
                true,
                None,
            );
            let second_op = second_op.unwrap();
            assert_eq!(hew_stream_write_poll_native(second_op), 0);
            // Earlier admission may already have signalled the shared test waker.
            while notifications.try_recv().is_ok() {}
            hew_stream_cancel_native(second_op);
            assert_eq!(
                hew_stream_cleanup_status_native(second_op, &raw const wake),
                1
            );
            hew_stream_operation_free_native(second_op);
            // A refused typed admission leaves the source slot owned by its caller.
            drop_owned((&raw mut second).cast());
            assert_eq!(drops.load(Ordering::SeqCst), 1);
            assert_eq!(Arc::strong_count(&signal), 1);
            super::super::hew_stream_close(stream);
            super::super::hew_sink_close(sink);
        }
        assert_eq!(drops.load(Ordering::SeqCst), 2);
        assert!(
            notifications.try_recv().is_err(),
            "abandoned producer must not wake"
        );
    }

    #[test]
    fn shared_sender_wakes_one_writer_and_passes_a_cancelled_turn() {
        for (count, immediate) in [(1, false), (128, false), (128, true)] {
            let (signal, notifications) = mpsc::channel();
            let signal = Arc::new(signal);
            let wake = waker(&signal);
            let drops = Arc::new(AtomicUsize::new(0));
            let layout = owned_layout();
            let sink_layout = sink_layout();
            let mut sink = std::ptr::null_mut();
            // SAFETY: each cloned endpoint, layout and waker outlives its operation.
            // Cleanup precedes disposal, including for unadmitted typed inputs.
            unsafe {
                let stream =
                    super::super::hew_stream_pipe_native(count, &raw const layout, &raw mut sink);
                let (owner, _) = super::super::sender::retain(sink, &raw const sink_layout, false);
                assert!(owner.claim());
                let mut writes = Vec::new();
                for _ in 0..count {
                    let endpoint = super::super::hew_sink_clone(sink, &raw const sink_layout);
                    let mut value = Box::into_raw(Box::new(Arc::clone(&drops)));
                    let operation = hew_stream_write_start_native(
                        endpoint,
                        &raw const wake,
                        (&raw mut value).cast(),
                        &raw const layout,
                        std::ptr::null(),
                        true,
                        &raw const sink_layout,
                        &mut 0,
                    );
                    assert!(!operation.is_null());
                    // A spurious poll must not register the same writer twice.
                    assert_eq!(hew_stream_write_poll_native(operation), 0);
                    assert_eq!(hew_stream_write_poll_native(operation), 0);
                    writes.push((endpoint, operation));
                }
                assert!(notifications.try_recv().is_err());
                owner.release();
                if immediate {
                    assert_eq!(notifications.try_iter().count(), 1);
                    // An immediate writer can win the race with the notified
                    // writer. Its release selects the next waiter, whose
                    // cancellation must pass the wake on even off the head.
                    assert!(owner.claim());
                    assert_eq!(hew_stream_write_poll_native(writes[0].1), 0);
                    owner.release();
                    writes.rotate_left(1);
                }
                for (index, (endpoint, operation)) in writes.into_iter().enumerate() {
                    assert_eq!(notifications.try_iter().count(), 1);
                    if index % 2 == 0 && count > 1 {
                        // Cancellation races the notification before the next poll.
                        hew_stream_cancel_native(operation);
                    } else {
                        assert_eq!(hew_stream_write_poll_native(operation), 1);
                        // The underlying receipt can signal the accepted write.
                        while notifications.try_recv().is_ok() {}
                    }
                    assert_eq!(
                        hew_stream_cleanup_status_native(operation, &raw const wake),
                        1
                    );
                    crate::release_walker::hew_release_sync(hew_stream_operation_release_begin(
                        operation,
                    ));
                    super::super::hew_sink_close(endpoint);
                }
                assert!(notifications.try_recv().is_err());
                drop(owner);
                super::super::hew_sink_close(sink);
                super::super::hew_stream_close(stream);
            }
            assert_eq!(Arc::strong_count(&signal), 1);
            assert_eq!(
                drops.load(Ordering::SeqCst),
                usize::try_from(count).unwrap()
            );
        }
    }

    #[test]
    fn shared_write_cancel_before_admission_releases_its_typed_input() {
        let (signal, _) = mpsc::channel();
        let signal = Arc::new(signal);
        let wake = waker(&signal);
        let drops = Arc::new(AtomicUsize::new(0));
        let layout = owned_layout();
        let sink_layout = sink_layout();
        let mut sink = std::ptr::null_mut();
        // SAFETY: cancellation drains the operation before either endpoint closes.
        unsafe {
            let stream = super::super::hew_stream_pipe_native(1, &raw const layout, &raw mut sink);
            let mut value = Box::into_raw(Box::new(Arc::clone(&drops)));
            let operation = hew_stream_write_start_native(
                sink,
                &raw const wake,
                (&raw mut value).cast(),
                &raw const layout,
                std::ptr::null(),
                true,
                &raw const sink_layout,
                &mut 0,
            );
            hew_stream_cancel_native(operation);
            assert_eq!(
                hew_stream_cleanup_status_native(operation, &raw const wake),
                1
            );
            crate::release_walker::hew_release_sync(hew_stream_operation_release_begin(operation));
            assert_eq!(drops.load(Ordering::SeqCst), 1);
            super::super::hew_sink_close(sink);
            super::super::hew_stream_close(stream);
        }
    }

    /// A stop signal can reach `main` while its send polls. The item then
    /// belongs to the pipe or to the send, and is released once.
    #[test]
    fn a_send_that_a_signal_ends_releases_its_item_once() {
        use crate::program_end::tests::{poll_in_main, BeforePoll};
        let _runtime = crate::runtime_test_guard();
        for sent_first in [true, false] {
            let (signal, _) = mpsc::channel();
            let signal = Arc::new(signal);
            let wake = waker(&signal);
            let drops = Arc::new(AtomicUsize::new(0));
            let layout = owned_layout();
            let sink_layout = sink_layout();
            let mut sink = std::ptr::null_mut();
            poll_in_main(BeforePoll::Signal, |_| {
                // SAFETY: cancellation drains the operation before either
                // endpoint closes.
                unsafe {
                    let stream =
                        super::super::hew_stream_pipe_native(1, &raw const layout, &raw mut sink);
                    let mut value = Box::into_raw(Box::new(Arc::clone(&drops)));
                    let operation = hew_stream_write_start_native(
                        sink,
                        &raw const wake,
                        (&raw mut value).cast(),
                        &raw const layout,
                        std::ptr::null(),
                        true,
                        &raw const sink_layout,
                        &mut 0,
                    );
                    if sent_first {
                        // The signal arrives after the poll has looked for it.
                        assert_eq!(poll_write(operation), 1, "the pipe takes the item");
                    }
                    assert_eq!(hew_stream_write_poll_native(operation), 0);
                    hew_stream_cancel_native(operation);
                    assert_eq!(
                        hew_stream_cleanup_status_native(operation, &raw const wake),
                        1
                    );
                    crate::release_walker::hew_release_sync(hew_stream_operation_release_begin(
                        operation,
                    ));
                    assert_eq!(drops.load(Ordering::SeqCst), usize::from(!sent_first));
                    super::super::hew_sink_close(sink);
                    super::super::hew_stream_close(stream);
                }
            });
            assert_eq!(drops.load(Ordering::SeqCst), 1);
        }
    }

    /// A send into free space does not park either.
    #[test]
    fn a_ready_send_leaves_its_item_with_a_main_that_a_signal_ends() {
        use crate::program_end::tests::{poll_in_main, BeforePoll};
        let _runtime = crate::runtime_test_guard();
        for (event, sent) in [(BeforePoll::Nothing, 1), (BeforePoll::Signal, 0)] {
            let (signal, _) = mpsc::channel();
            let signal = Arc::new(signal);
            let wake = waker(&signal);
            let drops = Arc::new(AtomicUsize::new(0));
            let layout = owned_layout();
            let mut sink = std::ptr::null_mut();
            poll_in_main(event, |token| {
                // SAFETY: the state and both endpoints stay live through the
                // send, and an item that is not sent is released here.
                unsafe {
                    let state = crate::coro_state::hew_coro_state_new(&raw const wake, token);
                    let stream =
                        super::super::hew_stream_pipe_native(1, &raw const layout, &raw mut sink);
                    let value = Box::into_raw(Box::new(Arc::clone(&drops)));
                    let mut slot = value;
                    assert_eq!(
                        hew_stream_write_ready_native(
                            sink,
                            (&raw mut slot).cast(),
                            &raw const layout,
                            state,
                        ),
                        sent,
                        "{event:?}"
                    );
                    super::super::hew_sink_close(sink);
                    super::super::hew_stream_close(stream);
                    assert_eq!(drops.load(Ordering::SeqCst), usize::try_from(sent).unwrap());
                    if sent == 0 {
                        assert_eq!(slot, value);
                        drop(Box::from_raw(value));
                    }
                    crate::coro_state::hew_coro_state_free(state);
                }
            });
        }
    }

    #[test]
    fn shared_write_reserves_its_input_before_consuming_and_refunds_on_cancel() {
        let (signal, _) = mpsc::channel();
        let signal = Arc::new(signal);
        let wake = waker(&signal);
        let drops = Arc::new(AtomicUsize::new(0));
        let managed = hew_cabi::managed::HewManagedValueDescriptor {
            slot_bytes: 8,
            visit: None,
        };
        let layout = HewValueLayout {
            managed: &raw const managed,
            ..owned_layout()
        };
        let sink_layout = sink_layout();
        // SAFETY: all descriptors, slots and endpoints remain live through cancellation.
        unsafe {
            let state =
                crate::coro_state::hew_coro_state_new(&raw const wake, std::ptr::null_mut());
            let owner = crate::owned_value_budget::ValueOwner::new(Some(7));
            (*state).execution_mut().value_owner = Some(owner.clone());
            let mut sink = std::ptr::null_mut();
            let stream = super::super::hew_stream_pipe_native(1, &raw const layout, &raw mut sink);
            let mut value = Box::into_raw(Box::new(Arc::clone(&drops)));
            let original = value;
            let mut status = 0;
            let refused = hew_stream_write_start_native(
                sink,
                &raw const wake,
                (&raw mut value).cast(),
                &raw const layout,
                state,
                true,
                &raw const sink_layout,
                &raw mut status,
            );
            assert!(refused.is_null());
            assert_eq!(status, hew_cabi::managed::HEAP_EXCEEDED);
            assert_eq!(value, original);
            assert_eq!(drops.load(Ordering::SeqCst), 0);
            assert_eq!(owner.live_bytes(), 0);
            let owner = crate::owned_value_budget::ValueOwner::new(Some(8));
            (*state).execution_mut().value_owner = Some(owner.clone());
            let operation = hew_stream_write_start_native(
                sink,
                &raw const wake,
                (&raw mut value).cast(),
                &raw const layout,
                state,
                true,
                &raw const sink_layout,
                &raw mut status,
            );
            assert!(!operation.is_null());
            assert_eq!(status, 0);
            assert_eq!(owner.live_bytes(), 8);
            hew_stream_cancel_native(operation);
            assert_eq!(
                hew_stream_cleanup_status_native(operation, &raw const wake),
                1
            );
            crate::release_walker::hew_release_sync(hew_stream_operation_release_begin(operation));
            assert_eq!(drops.load(Ordering::SeqCst), 1);
            assert_eq!(owner.live_bytes(), 0);
            super::super::hew_sink_close(sink);
            super::super::hew_stream_close(stream);
            crate::coro_state::hew_coro_state_free(state);
        }
    }

    #[derive(Debug)]
    struct GatedContent {
        entered: mpsc::Sender<()>,
        release: mpsc::Receiver<()>,
        closed: Arc<AtomicUsize>,
    }

    impl super::super::StreamBacking for GatedContent {
        fn next(&mut self) -> Option<Vec<u8>> {
            self.entered.send(()).unwrap();
            self.release.recv().unwrap();
            Some(Vec::new())
        }
        fn close(&mut self) {
            self.closed.fetch_add(1, Ordering::SeqCst);
        }
        fn is_closed(&self) -> bool {
            false
        }
    }

    struct ReleaseContent(mpsc::Sender<()>);
    impl Drop for ReleaseContent {
        fn drop(&mut self) {
            let _ = self.0.send(());
        }
    }

    #[test]
    fn pending_content_write_transfers_its_producer_payload_and_refunds_on_completion() {
        let _runtime = crate::runtime_test_guard();
        let (entered, started) = mpsc::channel();
        let (release, released) = mpsc::channel();
        let release = ReleaseContent(release);
        let sink = super::super::into_sink_ptr(
            (entered, released),
            |(entered, released), _data| {
                entered.send(()).unwrap();
                released.recv().unwrap();
            },
            |_| {},
            |_| {},
        );
        let (signal, notifications) = mpsc::channel();
        let signal = Arc::new(signal);
        let wake = waker(&signal);
        let layout = &crate::layout_intrinsics::hew_layout_val_string;
        let managed = hew_cabi::managed::HewManagedValueDescriptor {
            slot_bytes: 0,
            visit: Some(hew_managed_visit_stream_operation),
        };
        let operation_layout = HewValueLayout {
            managed: &raw const managed,
            drop_fn: None,
            ..owned_layout()
        };
        // SAFETY: this test pins the operation and excludes its polls while transfer runs.
        unsafe {
            let state =
                crate::coro_state::hew_coro_state_new(&raw const wake, std::ptr::null_mut());
            let source = crate::owned_value_budget::ValueOwner::new(Some(1024));
            (*state).execution_mut().value_owner = Some(source.clone());
            let mut value = hew_cabi::string::string_from_str("content");
            source
                .acquire_value(layout, (&raw const value).cast())
                .unwrap()
                .commit();
            let operation = start_underlying(
                sink,
                &raw const wake,
                (&raw mut value).cast(),
                layout,
                state,
                true,
                None,
            )
            .unwrap();
            started.recv_timeout(Duration::from_secs(5)).unwrap();
            let capacity = source.live_bytes();
            assert!(capacity >= 8);
            let destination = crate::owned_value_budget::ValueOwner::new(Some(capacity));
            crate::owned_value_budget::transfer::ValueTransfer::prepare(
                Some(source.clone()),
                Some(destination.clone()),
                &raw const operation_layout,
                (&raw const operation).cast(),
            )
            .unwrap()
            .commit()
            .unwrap();
            assert_eq!(source.live_bytes(), 0);
            assert_eq!(destination.live_bytes(), capacity);
            drop(release);
            while hew_stream_cleanup_status_native(operation, &raw const wake) == 0 {
                notifications.recv_timeout(Duration::from_secs(5)).unwrap();
            }
            assert_eq!(destination.live_bytes(), 0);
            hew_stream_operation_free_native(operation);
            super::super::hew_sink_close(sink);
            crate::coro_state::hew_coro_state_free(state);
        }
    }

    #[test]
    fn wasi_read_crossing_the_deadline_preserves_the_chunk_then_times_out() {
        use crate::async_io::{
            file_wasi, hew_async_io_free, take_managed_stream_item, take_read_failure,
        };
        use crate::deterministic::{
            hew_simtime_advance_ms, hew_simtime_disable, hew_simtime_enable,
        };

        #[derive(Debug)]
        struct HostRead;
        impl super::super::StreamBacking for HostRead {
            fn next(&mut self) -> Option<Vec<u8>> {
                hew_simtime_advance_ms(10);
                Some(b"chunk".to_vec())
            }
            fn close(&mut self) {}
            fn is_closed(&self) -> bool {
                false
            }
        }

        let _runtime = crate::runtime_test_guard();
        let stream = super::super::into_stream_ptr(HostRead);
        hew_simtime_enable(0);
        let context = crate::execution_context::TestExecutionContext::install(
            crate::execution_context::HewExecutionContext {
                request_deadline: crate::request_deadline::RequestDeadline::from_raw(10_000_000),
                ..Default::default()
            },
        );
        // SAFETY: the synchronous host read is the sole borrower at each take.
        unsafe {
            let first = file_wasi::start_stream_read(stream, std::ptr::null(), None);
            let (status, chunk) = take_managed_stream_item(first);
            hew_async_io_free(first);
            drop(context);
            let next = file_wasi::start_stream_read(stream, std::ptr::null(), None);
            let error = take_read_failure(&*next);
            hew_async_io_free(next);
            super::super::hew_stream_close(stream);
            hew_simtime_disable();
            assert_eq!(status, 1);
            assert_eq!(&**chunk.unwrap(), b"chunk");
            assert_eq!(
                error.unwrap().kind,
                crate::stream_error::IO_ERROR_KIND_TIMED_OUT
            );
        }
    }

    #[test]
    fn content_read_reserves_output_before_consuming_its_retained_bytes() {
        let _runtime = crate::runtime_test_guard();
        for limit in [6, 12] {
            let stream = super::super::into_stream_ptr(super::super::VecStream {
                items: [b"result".to_vec()].into(),
            });
            let (signal, notifications) = mpsc::channel();
            let signal = Arc::new(signal);
            let wake = waker(&signal);
            let layout = &crate::layout_intrinsics::hew_layout_val_string;
            // SAFETY: this test retains every source, result and invocation until producer drain.
            unsafe {
                let state =
                    crate::coro_state::hew_coro_state_new(&raw const wake, std::ptr::null_mut());
                let owner = crate::owned_value_budget::ValueOwner::new(Some(limit));
                (*state).execution_mut().value_owner = Some(owner.clone());
                let operation = hew_stream_read_start_native(
                    stream,
                    &raw const wake,
                    layout,
                    state,
                    std::ptr::null(),
                );
                loop {
                    let status = hew_stream_read_poll_native(operation);
                    if status == 1 {
                        break;
                    }
                    assert_eq!(status, 0);
                    notifications.recv_timeout(Duration::from_secs(5)).unwrap();
                }
                while hew_stream_cleanup_status_native(operation, &raw const wake) == 0 {
                    notifications.recv_timeout(Duration::from_secs(5)).unwrap();
                }
                assert_eq!(owner.live_bytes(), 6);
                let sentinel = std::ptr::dangling_mut::<hew_cabi::string::HewString>();
                let mut output = sentinel;
                let status = hew_stream_read_take_native(operation, (&raw mut output).cast());
                if limit == 6 {
                    assert_eq!(status, 3);
                    assert_eq!(output, sentinel);
                    assert_eq!(owner.live_bytes(), 6);
                    let fault = hew_stream_operation_fault_native(operation);
                    assert_eq!(
                        (*fault).code(),
                        crate::internal::types::HEW_TRAP_HEAP_EXCEEDED
                    );
                    crate::fault::hew_fault_drop(fault);
                } else {
                    assert_eq!(status, 1);
                    assert_eq!(hew_cabi::string::string_as_bytes(output), b"result");
                    assert_eq!(owner.live_bytes(), 6);
                    crate::owned_value_budget::with_value_owner(&Some(owner.clone()), || {
                        crate::string::hew_string_drop_managed(output);
                    });
                }
                crate::release_walker::hew_release_sync(hew_stream_operation_release_begin(
                    operation,
                ));
                assert_eq!(owner.live_bytes(), 0);
                super::super::hew_stream_close(stream);
                crate::coro_state::hew_coro_state_free(state);
            }
        }
    }

    unsafe extern "C-unwind" fn drop_string(slot: *mut c_void) {
        // SAFETY: this descriptor's slot contains one managed string owner.
        unsafe { hew_cabi::string::string_release(*slot.cast()) };
    }

    #[test]
    fn cancelled_content_read_retains_loan_until_worker_quiescence() {
        let _runtime = crate::runtime_test_guard();
        let (entered, started) = mpsc::channel();
        let (release, released) = mpsc::channel();
        let release = ReleaseContent(release);
        let closed = Arc::new(AtomicUsize::new(0));
        let stream = super::super::into_stream_ptr(GatedContent {
            entered,
            release: released,
            closed: Arc::clone(&closed),
        });
        let (signal, notifications) = mpsc::channel();
        let signal = Arc::new(signal);
        let wake = waker(&signal);
        let layout = HewValueLayout {
            ownership_kind: HewTypeOwnershipKind::String,
            release_flags: 0,
            drop_fn: Some(drop_string),
            ..owned_layout()
        };
        // SAFETY: the exclusive stream loan survives every producer and operation.
        unsafe {
            let operation = hew_stream_read_start_native(
                stream,
                &raw const wake,
                &raw const layout,
                std::ptr::null_mut(),
                std::ptr::null(),
            );
            started.recv_timeout(Duration::from_secs(5)).unwrap();
            assert_eq!(hew_stream_read_poll_native(operation), 0);
            hew_stream_cancel_native(operation);
            assert_eq!(
                hew_stream_cleanup_status_native(operation, &raw const wake),
                0
            );
            assert_eq!(closed.load(Ordering::SeqCst), 0);
            drop(release);
            while hew_stream_cleanup_status_native(operation, &raw const wake) == 0 {
                notifications.recv_timeout(Duration::from_secs(5)).unwrap();
            }
            hew_stream_operation_free_native(operation);
            assert_eq!(closed.load(Ordering::SeqCst), 0);
            drop(Box::from_raw(stream));
        }
        assert_eq!(closed.load(Ordering::SeqCst), 1);
    }

    #[test]
    fn cancelled_tcp_read_preserves_socket_for_the_next_receive() {
        struct OperationOwner(*mut HewNativeStream);
        impl Drop for OperationOwner {
            fn drop(&mut self) {
                // SAFETY: the fixture owns its quiescent creator reference.
                unsafe { hew_stream_operation_free_native(self.0) };
            }
        }

        use std::io::Write;
        let _runtime = crate::runtime_test_guard();
        let listener = std::net::TcpListener::bind("127.0.0.1:0").unwrap();
        let mut peer = std::net::TcpStream::connect(listener.local_addr().unwrap()).unwrap();
        let (socket, _) = listener.accept().unwrap();
        // SAFETY: the fresh stream transfers its sole allocation to this test.
        let mut stream = unsafe {
            Box::from_raw(super::super::into_stream_ptr(
                super::super::TcpStreamBacking::new(socket),
            ))
        };
        // Join readiness work before the stream loan or runtime can be dropped,
        // including when an assertion unwinds this test.
        let _reactor = TestReactor::new();
        let (signal, notifications) = mpsc::channel();
        let signal = Arc::new(signal);
        let wake = waker(&signal);
        let layout = HewValueLayout {
            ownership_kind: HewTypeOwnershipKind::String,
            release_flags: 0,
            drop_fn: Some(drop_string),
            ..owned_layout()
        };
        // SAFETY: every receive exclusively borrows the same live stream until
        // its readiness registration is detached and its producer drains.
        unsafe {
            let abandoned = OperationOwner(hew_stream_read_start_native(
                &raw mut *stream,
                &raw const wake,
                &raw const layout,
                std::ptr::null_mut(),
                std::ptr::null(),
            ));
            assert_eq!(hew_stream_read_poll_native(abandoned.0), 0);
            hew_stream_cancel_native(abandoned.0);
            while hew_stream_cleanup_status_native(abandoned.0, &raw const wake) == 0 {
                notifications.recv_timeout(Duration::from_secs(5)).unwrap();
            }
            drop(abandoned);

            let next = OperationOwner(hew_stream_read_start_native(
                &raw mut *stream,
                &raw const wake,
                &raw const layout,
                std::ptr::null_mut(),
                std::ptr::null(),
            ));
            peer.write_all(&[0]).unwrap();
            loop {
                match hew_stream_read_poll_native(next.0) {
                    0 => {
                        notifications.recv_timeout(Duration::from_secs(5)).unwrap();
                    }
                    1 => break,
                    status => panic!("live socket was invalidated by cancellation: {status}"),
                }
            }
            while hew_stream_cleanup_status_native(next.0, &raw const wake) == 0 {
                notifications.recv_timeout(Duration::from_secs(5)).unwrap();
            }
            let mut output: *mut hew_cabi::string::HewString = std::ptr::null_mut();
            assert_eq!(
                hew_stream_read_take_native(next.0, (&raw mut output).cast()),
                1
            );
            let bytes = hew_cabi::string::string_as_bytes(output).to_vec();
            hew_cabi::string::string_release(output);
            assert_eq!(bytes, &[0]);
        }
    }

    #[test]
    fn ready_receive_reports_eof_when_untyped_pipe_item_fails_decode() {
        // SAFETY: positive capacity creates a valid channel pair.
        let pair = unsafe { super::super::hew_stream_channel(4) };
        let layout = &crate::layout_intrinsics::hew_layout_val_string;
        // SAFETY: fresh channel pair and writable output/fault slots.
        unsafe {
            let sink = super::super::hew_stream_pair_sink(pair);
            let stream = super::super::hew_stream_pair_stream(pair);
            super::super::hew_stream_pair_free(pair);

            let invalid_utf8 = [0xff_u8, 0xfe];
            super::super::hew_sink_write(sink, invalid_utf8.as_ptr().cast(), invalid_utf8.len());

            let sentinel = std::ptr::dangling_mut::<hew_cabi::string::HewString>();
            let mut out = sentinel;
            let mut fault = std::ptr::null_mut();
            let status = hew_stream_read_ready_native(
                stream,
                layout,
                (&raw mut out).cast(),
                &raw mut fault,
                std::ptr::null_mut(),
            );
            assert_eq!(
                status, 2,
                "invalid UTF-8 decode must report EOF (2), not item (1) or pending (0)"
            );
            assert_eq!(out, sentinel, "failed decode must leave output untouched");
            assert!(fault.is_null());

            // Subsequent valid item is still readable cleanly.
            let valid = b"ok";
            super::super::hew_sink_write(sink, valid.as_ptr().cast(), valid.len());
            let mut out: *mut hew_cabi::string::HewString = std::ptr::null_mut();
            let status = hew_stream_read_ready_native(
                stream,
                layout,
                (&raw mut out).cast(),
                &raw mut fault,
                std::ptr::null_mut(),
            );
            assert_eq!(status, 1);
            assert_eq!(hew_cabi::string::string_as_bytes(out), b"ok");
            hew_cabi::string::string_release(out);

            super::super::hew_sink_close(sink);
            super::super::hew_stream_close(stream);
        }
    }

    #[test]
    #[expect(
        clippy::too_many_lines,
        reason = "covers null-parent deferral, FIFO ready roundtrip, full, EOF and fault states in one lifecycle"
    )]
    fn ready_typed_pipe_read_and_write_roundtrip_eof_fault_and_null_parent() {
        let (signal, _notifications) = mpsc::channel();
        let signal = Arc::new(signal);
        let wake = waker(&signal);
        let metadata = hew_cabi::managed::HewManagedValueDescriptor {
            slot_bytes: 8,
            visit: None,
        };
        let layout = HewValueLayout {
            size: 8,
            align: 8,
            ownership_kind: HewTypeOwnershipKind::Plain,
            release_flags: 0,
            clone_fn: None,
            drop_fn: None,
            release_start: None,
            code_owner: std::ptr::null(),
            managed: &raw const metadata,
        };
        let mut sink = std::ptr::null_mut();
        // SAFETY: fresh pipe, frame state, and disjoint element/fault slots.
        unsafe {
            let state =
                crate::coro_state::hew_coro_state_new(&raw const wake, std::ptr::null_mut());
            let stream = super::super::hew_stream_pipe_native(2, &raw const layout, &raw mut sink);

            // Null parent stays on the parked path for both read and write.
            let mut v1 = 10_i64;
            assert_eq!(
                hew_stream_write_ready_native(
                    sink,
                    (&raw mut v1).cast(),
                    &raw const layout,
                    std::ptr::null(),
                ),
                0
            );

            // Ready writes succeed up to capacity, then return 0 when full.
            assert_eq!(
                hew_stream_write_ready_native(sink, (&raw mut v1).cast(), &raw const layout, state),
                1
            );
            let mut v2 = 20_i64;
            assert_eq!(
                hew_stream_write_ready_native(sink, (&raw mut v2).cast(), &raw const layout, state),
                1
            );
            let mut v3 = 30_i64;
            assert_eq!(
                hew_stream_write_ready_native(sink, (&raw mut v3).cast(), &raw const layout, state),
                0
            );

            // Null parent still defers reads even when items are queued.
            let mut out = -1_i64;
            let mut fault = std::ptr::null_mut();
            assert_eq!(
                hew_stream_read_ready_native(
                    stream,
                    &raw const layout,
                    (&raw mut out).cast(),
                    &raw mut fault,
                    std::ptr::null_mut(),
                ),
                0
            );
            assert_eq!(out, -1);

            // Ready reads drain FIFO, then return 0 when open and empty.
            assert_eq!(
                hew_stream_read_ready_native(
                    stream,
                    &raw const layout,
                    (&raw mut out).cast(),
                    &raw mut fault,
                    state,
                ),
                1
            );
            assert_eq!(out, 10);
            assert_eq!(
                hew_stream_read_ready_native(
                    stream,
                    &raw const layout,
                    (&raw mut out).cast(),
                    &raw mut fault,
                    state,
                ),
                1
            );
            assert_eq!(out, 20);
            assert_eq!(
                hew_stream_read_ready_native(
                    stream,
                    &raw const layout,
                    (&raw mut out).cast(),
                    &raw mut fault,
                    state,
                ),
                0
            );

            // Finishing the sink reports EOF (2) on ready read and rejects ready write (0).
            (*sink).finish();
            assert_eq!(
                hew_stream_write_ready_native(sink, (&raw mut v3).cast(), &raw const layout, state),
                0
            );
            assert_eq!(
                hew_stream_read_ready_native(
                    stream,
                    &raw const layout,
                    (&raw mut out).cast(),
                    &raw mut fault,
                    state,
                ),
                2
            );
            assert!(fault.is_null());
            super::super::hew_sink_close(sink);
            super::super::hew_stream_close(stream);

            // Fault-closed typed pipe reports fault (3) with an owned HewFault.
            let mut fault_sink = std::ptr::null_mut();
            let fault_stream =
                super::super::hew_stream_pipe_native(2, &raw const layout, &raw mut fault_sink);
            let core = super::super::clone_sink_channel_core(fault_sink).unwrap();
            core.fault_close(77);
            let mut fault = std::ptr::null_mut();
            assert_eq!(
                hew_stream_read_ready_native(
                    fault_stream,
                    &raw const layout,
                    (&raw mut out).cast(),
                    &raw mut fault,
                    state,
                ),
                3
            );
            assert!(!fault.is_null());
            crate::fault::hew_fault_drop(fault);
            super::super::hew_sink_close(fault_sink);
            super::super::hew_stream_close(fault_stream);
            crate::coro_state::hew_coro_state_free(state);
        }
    }

    #[test]
    fn ready_typed_pipe_exact_budget_reservation_refund_and_refusal() {
        let (signal, _notifications) = mpsc::channel();
        let signal = Arc::new(signal);
        let wake = waker(&signal);
        let metadata = hew_cabi::managed::HewManagedValueDescriptor {
            slot_bytes: 8,
            visit: None,
        };
        let layout = HewValueLayout {
            size: 8,
            align: 8,
            ownership_kind: HewTypeOwnershipKind::Plain,
            release_flags: 0,
            clone_fn: None,
            drop_fn: None,
            release_start: None,
            code_owner: std::ptr::null(),
            managed: &raw const metadata,
        };
        let owner = crate::owned_value_budget::ValueOwner::new(Some(24));
        let mut sink = std::ptr::null_mut();
        // SAFETY: bounded owner pins the pipe and invocation across ready operations.
        unsafe {
            let state =
                crate::coro_state::hew_coro_state_new(&raw const wake, std::ptr::null_mut());
            (*state).execution_mut().value_owner = Some(owner.clone());
            let stream = crate::owned_value_budget::with_value_owner(&Some(owner.clone()), || {
                super::super::hew_stream_pipe_native(4, &raw const layout, &raw mut sink)
            });
            assert_eq!(owner.live_bytes(), 0);

            let mut a = 1_i64;
            let mut b = 2_i64;
            let mut c = 3_i64;
            assert_eq!(
                hew_stream_write_ready_native(sink, (&raw mut a).cast(), &raw const layout, state),
                1
            );
            assert_eq!(owner.live_bytes(), 8);
            assert_eq!(
                hew_stream_write_ready_native(sink, (&raw mut b).cast(), &raw const layout, state),
                1
            );
            assert_eq!(owner.live_bytes(), 16);

            // A write holds its item and the pipe's slot for it at once. The
            // third exceeds the cap: it returns 0 without a change, and the
            // parked path reports the refusal.
            assert_eq!(
                hew_stream_write_ready_native(sink, (&raw mut c).cast(), &raw const layout, state),
                0
            );
            assert_eq!(owner.live_bytes(), 16);

            // Reading both items refunds the exact backing bytes back to 0.
            let mut out = 0_i64;
            let mut fault = std::ptr::null_mut();
            assert_eq!(
                hew_stream_read_ready_native(
                    stream,
                    &raw const layout,
                    (&raw mut out).cast(),
                    &raw mut fault,
                    state,
                ),
                1
            );
            assert_eq!(out, 1);
            assert_eq!(owner.live_bytes(), 8);
            assert_eq!(
                hew_stream_read_ready_native(
                    stream,
                    &raw const layout,
                    (&raw mut out).cast(),
                    &raw mut fault,
                    state,
                ),
                1
            );
            assert_eq!(out, 2);
            assert_eq!(owner.live_bytes(), 0);

            // After refund, another ready write and read succeed cleanly.
            assert_eq!(
                hew_stream_write_ready_native(sink, (&raw mut c).cast(), &raw const layout, state),
                1
            );
            assert_eq!(owner.live_bytes(), 8);
            assert_eq!(
                hew_stream_read_ready_native(
                    stream,
                    &raw const layout,
                    (&raw mut out).cast(),
                    &raw mut fault,
                    state,
                ),
                1
            );
            assert_eq!(out, 3);
            assert_eq!(owner.live_bytes(), 0);

            super::super::hew_sink_close(sink);
            crate::owned_value_budget::with_value_owner(&Some(owner.clone()), || {
                super::super::hew_stream_close(stream);
            });
            assert_eq!(owner.live_bytes(), 0);
            crate::coro_state::hew_coro_state_free(state);
        }
    }

    #[test]
    #[expect(
        clippy::too_many_lines,
        reason = "exercises backpressure wrapping into SharedSender, gate contention on cloned sink, and post-drain ready writes"
    )]
    fn ready_typed_pipe_shared_sender_works_after_backpressure_and_respects_gate_queue() {
        let (signal, _notifications) = mpsc::channel();
        let signal = Arc::new(signal);
        let wake = waker(&signal);
        let metadata = hew_cabi::managed::HewManagedValueDescriptor {
            slot_bytes: 8,
            visit: None,
        };
        let layout = HewValueLayout {
            size: 8,
            align: 8,
            ownership_kind: HewTypeOwnershipKind::Plain,
            release_flags: 0,
            clone_fn: None,
            drop_fn: None,
            release_start: None,
            code_owner: std::ptr::null(),
            managed: &raw const metadata,
        };
        let sink_layout = sink_layout();
        let mut sink = std::ptr::null_mut();
        // SAFETY: fresh pipe, cloned endpoint, and invocation live through cleanup.
        unsafe {
            let state =
                crate::coro_state::hew_coro_state_new(&raw const wake, std::ptr::null_mut());
            let stream = super::super::hew_stream_pipe_native(1, &raw const layout, &raw mut sink);

            // Fill capacity 1, then hit backpressure via hew_stream_write_start_native
            // so `sink` becomes wrapped in `SharedSender`.
            let mut first = 11_i64;
            assert_eq!(
                hew_stream_write_ready_native(
                    sink,
                    (&raw mut first).cast(),
                    &raw const layout,
                    state
                ),
                1
            );
            let mut blocked = 22_i64;
            let mut status = 0_i32;
            let op = hew_stream_write_start_native(
                sink,
                &raw const wake,
                (&raw mut blocked).cast(),
                &raw const layout,
                state,
                true,
                &raw const sink_layout,
                &raw mut status,
            );
            assert!(!op.is_null());
            assert_eq!(status, 0);
            assert_eq!(hew_stream_write_poll_native(op), 0);
            // While `op` holds the WriteGate busy, a ready write on a cloned sink must defer.
            let clone_sink = super::super::sender::hew_sink_clone(sink, &raw const sink_layout);
            let mut third = 33_i64;
            assert_eq!(
                hew_stream_write_ready_native(
                    clone_sink,
                    (&raw mut third).cast(),
                    &raw const layout,
                    state
                ),
                0
            );
            // Drain `first` and let `op` complete and release the gate.
            let mut out = 0_i64;
            let mut fault = std::ptr::null_mut();
            assert_eq!(
                hew_stream_read_ready_native(
                    stream,
                    &raw const layout,
                    (&raw mut out).cast(),
                    &raw mut fault,
                    state,
                ),
                1
            );
            assert_eq!(out, 11);
            assert_eq!(hew_stream_write_poll_native(op), 1);
            assert_eq!(hew_stream_cleanup_status_native(op, &raw const wake), 1);
            crate::release_walker::hew_release_sync(hew_stream_operation_release_begin(op));
            assert_eq!(
                hew_stream_read_ready_native(
                    stream,
                    &raw const layout,
                    (&raw mut out).cast(),
                    &raw mut fault,
                    state,
                ),
                1
            );
            assert_eq!(out, 22);

            // Now `sink` is wrapped in `SharedSender` with an idle gate: ready writes work again!
            assert!(!(*sink).runtime_adapter().is_null());
            assert_eq!(
                hew_stream_write_ready_native(
                    sink,
                    (&raw mut third).cast(),
                    &raw const layout,
                    state
                ),
                1
            );
            assert_eq!(
                hew_stream_read_ready_native(
                    stream,
                    &raw const layout,
                    (&raw mut out).cast(),
                    &raw mut fault,
                    state,
                ),
                1
            );
            assert_eq!(out, 33);

            super::super::hew_sink_close(clone_sink);
            super::super::hew_sink_close(sink);
            super::super::hew_stream_close(stream);
            crate::coro_state::hew_coro_state_free(state);
        }
    }

    #[cfg(not(target_arch = "wasm32"))]
    fn make_bytes_triple(data: &[u8]) -> crate::bytes::BytesTriple {
        let len = u32::try_from(data.len()).expect("test slice fits u32");
        let ptr = crate::bytes::hew_bytes_new(len);
        if !data.is_empty() {
            // SAFETY: `hew_bytes_new(len)` returns a uniquely owned writable buffer of `len` bytes.
            unsafe { std::ptr::copy_nonoverlapping(data.as_ptr(), ptr, data.len()) };
        }
        crate::bytes::BytesTriple {
            ptr,
            len,
            offset: 0,
        }
    }

    #[cfg(not(target_arch = "wasm32"))]
    fn tcp_sink_pair() -> (*mut HewSink, *mut HewStream, std::net::TcpStream) {
        let listener = std::net::TcpListener::bind("127.0.0.1:0").expect("bind loopback");
        let addr = listener.local_addr().expect("local addr");
        let client = std::net::TcpStream::connect(addr).expect("connect loopback");
        let (peer, _) = listener.accept().expect("accept loopback");
        let conn = crate::reactor::register(crate::reactor::IoObject::TcpStream(
            client,
            crate::reactor::SocketTimeouts::none(),
        ));
        // SAFETY: `conn` is a freshly registered live TCP reactor handle.
        let pair = unsafe { super::super::hew_tcp_stream_from_conn(conn) };
        assert!(!pair.is_null());
        // SAFETY: extract each half once and free the pair wrapper.
        unsafe {
            let sink = super::super::hew_stream_pair_sink(pair);
            let stream = super::super::hew_stream_pair_stream(pair);
            super::super::hew_stream_pair_free(pair);
            (sink, stream, peer)
        }
    }

    #[cfg(not(target_arch = "wasm32"))]
    #[test]
    fn direct_tcp_write_completes_on_ready_path_and_counts_bytes() {
        use std::io::Read as _;

        let _runtime = crate::runtime_test_guard();
        crate::reactor::reactor_shutdown();
        crate::reactor::reset_listener_admission();
        let (sink, stream, mut peer) = tcp_sink_pair();
        let before = crate::transport::tcp_counters_snapshot().bytes_written;
        let payload = b"direct-tcp-ready-payload\0ok";
        let mut value = make_bytes_triple(payload);
        let bytes_layout = super::super::sender::BYTES;

        // SAFETY: live unwrapped TCP sink, valid BytesTriple, null stackful parent.
        unsafe {
            assert_eq!(
                hew_stream_write_ready_native(
                    sink,
                    (&raw mut value).cast(),
                    &raw const bytes_layout,
                    std::ptr::null(),
                ),
                1
            );
            super::super::hew_sink_close(sink);
            super::super::hew_stream_close(stream);
        }

        let after = crate::transport::tcp_counters_snapshot().bytes_written;
        assert!(after >= before + payload.len() as u64);

        let mut received = Vec::new();
        peer.read_to_end(&mut received).expect("read peer");
        assert_eq!(received, payload);
    }

    #[cfg(not(target_arch = "wasm32"))]
    fn test_sink_layout() -> HewValueLayout {
        HewValueLayout {
            size: size_of::<*mut HewSink>(),
            align: align_of::<*mut HewSink>(),
            ownership_kind: crate::vec::HewTypeOwnershipKind::LayoutManaged,
            release_flags: 0,
            clone_fn: None,
            drop_fn: Some(drop_sink),
            release_start: None,
            code_owner: std::ptr::null(),
            managed: &hew_cabi::managed::HewManagedValueDescriptor {
                slot_bytes: 8,
                visit: Some(super::super::sender::hew_managed_visit_sink),
            },
        }
    }

    #[cfg(not(target_arch = "wasm32"))]
    #[test]
    fn direct_tcp_write_defers_values_over_64kib_and_hands_off_partial_tail() {
        use std::io::Read as _;

        let _runtime = crate::runtime_test_guard();
        crate::reactor::reactor_shutdown();
        crate::reactor::reset_listener_admission();
        let sink_layout = test_sink_layout();
        let bytes_layout = super::super::sender::BYTES;

        // Values over 64 KiB skip the direct probe completely with zero copies.
        let (sink_big, stream_big, mut peer_big) = tcp_sink_pair();
        let big_payload = vec![b'B'; 128 * 1024];
        let mut big_val = make_bytes_triple(&big_payload);
        // SAFETY: live TCP sink and valid BytesTriple.
        unsafe {
            assert_eq!(
                hew_stream_write_ready_native(
                    sink_big,
                    (&raw mut big_val).cast(),
                    &raw const bytes_layout,
                    std::ptr::null(),
                ),
                0
            );
            assert!((*sink_big).pending_content().is_empty());
            assert_eq!(big_val.len as usize, big_payload.len());
            assert_eq!(big_val.offset, 0);
            crate::bytes::hew_bytes_drop(big_val.ptr);
            super::super::hew_sink_close(sink_big);
            super::super::hew_stream_close(stream_big);
        }
        let mut got_big = Vec::new();
        peer_big.read_to_end(&mut got_big).expect("read peer_big");
        assert!(got_big.is_empty());

        // Fill the loopback send buffer with 64 KiB direct sends until a partial
        // direct send occurs (or WouldBlock), then drain every byte in order.
        let (sink, stream, mut peer) = tcp_sink_pair();
        let chunk_len = 64 * 1024;
        let mut expected = Vec::new();
        let mut staged_val = None;
        for round in 0..512usize {
            let byte = u8::try_from((round * 37 + 11) & 0xff).expect("masked byte");
            let chunk = vec![byte; chunk_len];
            let mut value = make_bytes_triple(&chunk);
            // SAFETY: live TCP sink and valid BytesTriple.
            let done = unsafe {
                hew_stream_write_ready_native(
                    sink,
                    (&raw mut value).cast(),
                    &raw const bytes_layout,
                    std::ptr::null(),
                )
            };
            expected.extend_from_slice(&chunk);
            if done == 0 {
                // SAFETY: caller exclusively borrows `sink`; tail stays in `value`, not sink.
                assert!(unsafe { (*sink).pending_content() }.is_empty());
                assert_eq!(value.offset as usize + value.len as usize, chunk_len);
                staged_val = Some(value);
                break;
            }
        }
        let mut value = staged_val.expect("loopback send buffer should eventually backpressure");
        let (ready, waker) = crate::wake::blocking::Readiness::new();
        let descriptor = std::ptr::from_ref(waker.descriptor());
        let expected_len = expected.len();
        let reader = std::thread::spawn(move || {
            let mut got = Vec::with_capacity(expected_len);
            peer.read_to_end(&mut got).expect("drain peer");
            got
        });
        // SAFETY: live TCP sink, valid BytesTriple, borrowed waker.
        unsafe {
            let mut status = 0_i32;
            let op = hew_stream_write_start_native(
                sink,
                descriptor,
                (&raw mut value).cast(),
                &raw const bytes_layout,
                std::ptr::null(),
                true,
                &raw const sink_layout,
                &raw mut status,
            );
            assert!(!op.is_null() && status == 0);
            loop {
                match hew_stream_write_poll_native(op) {
                    0 => ready.wait(),
                    1 => break,
                    other => panic!("unexpected handoff poll status: {other}"),
                }
            }
            while hew_stream_cleanup_status_native(op, descriptor) == 0 {
                ready.wait();
            }
            crate::release_walker::hew_release_sync(hew_stream_operation_release_begin(op));
            assert!((*sink).pending_content().is_empty());
            super::super::hew_sink_close(sink);
            super::super::hew_stream_close(stream);
        }
        assert_eq!(reader.join().expect("reader thread"), expected);
        crate::reactor::reactor_shutdown();
    }

    #[cfg(not(target_arch = "wasm32"))]
    #[test]
    fn direct_tcp_write_expired_deadline_writes_nothing() {
        use std::io::Read as _;

        let _runtime = crate::runtime_test_guard();
        crate::reactor::reactor_shutdown();
        crate::reactor::reset_listener_admission();
        let bytes_layout = super::super::sender::BYTES;

        let (sink, stream, mut peer) = tcp_sink_pair();
        let mut expired_value = make_bytes_triple(b"must-not-send");
        let (_ready, waker) = crate::wake::blocking::Readiness::new();
        let descriptor = std::ptr::from_ref(waker.descriptor());
        // SAFETY: live sink, valid BytesTriple, and published invocation under an expired deadline.
        unsafe {
            let state = crate::coro_state::hew_coro_state_new(descriptor, std::ptr::null_mut());
            let prev_inv = crate::turn_poll::publish_invocation(state);
            let prev = crate::io_deadline::hew_io_deadline_enter(0);
            assert_eq!(
                hew_stream_write_ready_native(
                    sink,
                    (&raw mut expired_value).cast(),
                    &raw const bytes_layout,
                    std::ptr::null(),
                ),
                0
            );
            assert!((*sink).pending_content().is_empty());
            crate::io_deadline::hew_io_deadline_leave(prev);
            let _ = crate::turn_poll::publish_invocation(prev_inv);
            crate::coro_state::hew_coro_state_free(state);
            crate::bytes::hew_bytes_drop(expired_value.ptr);
            super::super::hew_sink_close(sink);
            super::super::hew_stream_close(stream);
        }
        let mut received = Vec::new();
        peer.read_to_end(&mut received).expect("read peer");
        assert!(received.is_empty());
        crate::reactor::reactor_shutdown();
    }

    #[cfg(not(target_arch = "wasm32"))]
    #[test]
    fn direct_tcp_write_preserves_prefix_and_os_error_for_async_start() {
        use std::time::{Duration, Instant};

        let _runtime = crate::runtime_test_guard();
        crate::reactor::reactor_shutdown();
        crate::reactor::reset_listener_admission();
        let sink_layout = test_sink_layout();
        let bytes_layout = super::super::sender::BYTES;
        let (ready, waker) = crate::wake::blocking::Readiness::new();
        let descriptor = std::ptr::from_ref(waker.descriptor());

        // Recorded partial prefix + shifted tail reports committed >= 4096 on timeout.
        let (sink, stream, _paused_peer) = tcp_sink_pair();
        // SAFETY: live sink, valid BytesTriple, and published invocation under a short deadline.
        unsafe {
            (*sink).record_direct_write(4096, None);
            let mut tail_val = make_bytes_triple(&vec![b'z'; 16 * 1024 * 1024]);
            let state = crate::coro_state::hew_coro_state_new(descriptor, std::ptr::null_mut());
            let prev_inv = crate::turn_poll::publish_invocation(state);
            let prev = crate::io_deadline::hew_io_deadline_enter(60_000_000);
            let mut status = 0_i32;
            let op = hew_stream_write_start_native(
                sink,
                descriptor,
                (&raw mut tail_val).cast(),
                &raw const bytes_layout,
                std::ptr::null(),
                true,
                &raw const sink_layout,
                &raw mut status,
            );
            assert!(!op.is_null() && status == 0);
            let start = Instant::now();
            loop {
                match hew_stream_write_poll_native(op) {
                    0 => {
                        assert!(start.elapsed() < Duration::from_secs(5));
                        ready.wait();
                    }
                    4 => break,
                    other => panic!("expected timeout status 4, got {other}"),
                }
            }
            assert!(hew_stream_write_committed_native(op) >= 4096);
            while hew_stream_cleanup_status_native(op, descriptor) == 0 {
                ready.wait();
            }
            crate::release_walker::hew_release_sync(hew_stream_operation_release_begin(op));
            crate::io_deadline::hew_io_deadline_leave(prev);
            let _ = crate::turn_poll::publish_invocation(prev_inv);
            crate::coro_state::hew_coro_state_free(state);
            super::super::hew_sink_close(sink);
            super::super::hew_stream_close(stream);
        }
        crate::reactor::reactor_shutdown();
    }

    #[cfg(not(target_arch = "wasm32"))]
    #[test]
    fn direct_tcp_write_preserves_os_errors_and_pre_child_deadline_prefix() {
        let _runtime = crate::runtime_test_guard();
        crate::reactor::reactor_shutdown();
        crate::reactor::reset_listener_admission();
        let sink_layout = test_sink_layout();
        let bytes_layout = super::super::sender::BYTES;
        let (ready, waker) = crate::wake::blocking::Readiness::new();
        let descriptor = std::ptr::from_ref(waker.descriptor());
        // SAFETY: live sinks, valid BytesTriple, and borrowed waker descriptor.
        unsafe {
            // Recorded ETIMEDOUT completes as status 4 (WriteTimedOut(0)), and
            // EHOSTUNREACH completes as status 3 (trap fault), not Closed.
            for (errno, expected) in [(libc::ETIMEDOUT, 4), (libc::EHOSTUNREACH, 3)] {
                let (err_sink, err_stream, _err_peer) = tcp_sink_pair();
                (*err_sink).record_direct_write(0, Some(std::io::Error::from_raw_os_error(errno)));
                let mut val = make_bytes_triple(b"hello");
                let mut st = 0_i32;
                let op = hew_stream_write_start_native(
                    err_sink,
                    descriptor,
                    (&raw mut val).cast(),
                    &raw const bytes_layout,
                    std::ptr::null(),
                    true,
                    &raw const sink_layout,
                    &raw mut st,
                );
                assert!(!op.is_null() && st == 0);
                assert_eq!(hew_stream_write_poll_native(op), expected);
                if expected == 4 {
                    assert_eq!(hew_stream_write_committed_native(op), 0);
                } else {
                    let fault = hew_stream_operation_fault_native(op);
                    assert!(!fault.is_null());
                    crate::fault::hew_fault_drop(fault);
                }
                while hew_stream_cleanup_status_native(op, descriptor) == 0 {
                    ready.wait();
                }
                crate::release_walker::hew_release_sync(hew_stream_operation_release_begin(op));
                super::super::hew_sink_close(err_sink);
                super::super::hew_stream_close(err_stream);
            }
            // Expired deadline before first poll reports the direct prefix without a child.
            let (dl_sink, dl_stream, _dl_peer) = tcp_sink_pair();
            (*dl_sink).record_direct_write(3333, None);
            let mut dl_val = make_bytes_triple(b"tail");
            let dl_state = crate::coro_state::hew_coro_state_new(descriptor, std::ptr::null_mut());
            let prev_inv = crate::turn_poll::publish_invocation(dl_state);
            let prev = crate::io_deadline::hew_io_deadline_enter(0);
            let mut st = 0_i32;
            let op = hew_stream_write_start_native(
                dl_sink,
                descriptor,
                (&raw mut dl_val).cast(),
                &raw const bytes_layout,
                std::ptr::null(),
                true,
                &raw const sink_layout,
                &raw mut st,
            );
            assert!(!op.is_null() && st == 0);
            assert_eq!(hew_stream_write_poll_native(op), 4);
            assert_eq!(hew_stream_write_committed_native(op), 3333);
            while hew_stream_cleanup_status_native(op, descriptor) == 0 {
                ready.wait();
            }
            crate::release_walker::hew_release_sync(hew_stream_operation_release_begin(op));
            crate::io_deadline::hew_io_deadline_leave(prev);
            let _ = crate::turn_poll::publish_invocation(prev_inv);
            crate::coro_state::hew_coro_state_free(dl_state);
            super::super::hew_sink_close(dl_sink);
            super::super::hew_stream_close(dl_stream);
        }
        crate::reactor::reactor_shutdown();
    }
}
