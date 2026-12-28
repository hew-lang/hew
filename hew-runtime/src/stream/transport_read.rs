//! One transport result transfers only its active payload. The compiler
//! supplies the bytes witness and constructs both enums using their checked
//! variants. A memory pipe with the same item type transfers the whole value.

use std::ffi::c_void;
use std::task::Poll;

use super::HewStream;
use crate::async_io::IoFailure;
use crate::fault::HewFault;
use crate::owned_value_budget::{current_owner, ManagedStorage};
use crate::stream_error as kind;

/// Read-take ABI. Values 0..=3 retain their ordinary stream meanings.
/// A poll of 4 means a transport failure is waiting to be taken.
#[derive(Debug, Copy, Clone)]
#[repr(i32)]
pub enum TransportPayload {
    Bytes = 5,
    Message,
    NotFound,
    PermissionDenied,
    AlreadyExists,
    TimedOut,
    Unsupported,
    Cancelled,
}

/// # Safety
/// The output has room and alignment for the active Result payload.
pub(super) unsafe fn publish_read_error(
    error: &IoFailure,
    out: *mut c_void,
    fault: &mut *mut HewFault,
) -> i32 {
    let payload = match error.kind {
        kind::IO_ERROR_KIND_NOT_FOUND => TransportPayload::NotFound,
        kind::IO_ERROR_KIND_PERMISSION_DENIED => TransportPayload::PermissionDenied,
        kind::IO_ERROR_KIND_ALREADY_EXISTS => TransportPayload::AlreadyExists,
        kind::IO_ERROR_KIND_TIMED_OUT => TransportPayload::TimedOut,
        kind::IO_ERROR_KIND_UNSUPPORTED => TransportPayload::Unsupported,
        kind::IO_ERROR_KIND_CANCELLED => TransportPayload::Cancelled,
        _ => {
            let bytes = error.message.len() as u64;
            let Ok(reservation) = current_owner()
                .map(|owner| owner.reserve_new(bytes))
                .transpose()
            else {
                *fault =
                    crate::fault::hew_fault_new(crate::internal::types::HEW_TRAP_HEAP_EXCEEDED);
                return 3;
            };
            let message = hew_cabi::string::string_from_str(&error.message);
            if let Some(reservation) = reservation {
                reservation.commit(&[ManagedStorage {
                    identity: message as usize,
                    bytes,
                }]);
            }
            // SAFETY: the caller lends the unpublished string slot.
            unsafe {
                out.cast::<*mut hew_cabi::string::HewString>()
                    .write(message);
            };
            return TransportPayload::Message as i32;
        }
    };
    // SAFETY: each classified error has an i64 errno payload.
    unsafe { out.cast::<i64>().write(i64::from(error.errno)) };
    payload as i32
}

/// # Safety
/// The stream is exclusively borrowed and the output is a fresh Result slot.
pub(super) unsafe fn try_read(
    stream: &mut HewStream,
    layout: &crate::vec::HewValueLayout,
    out: *mut c_void,
    fault: &mut *mut HewFault,
) -> i32 {
    // SAFETY: the stream is exclusively borrowed through this poll.
    let mut result = unsafe { read_now(stream) };
    if result.is_pending() && crate::request_deadline::RequestDeadline::io_cap().expired() {
        result = Poll::Ready(Err(IoFailure::read_timeout()));
    }
    match result {
        Poll::Pending => 0,
        Poll::Ready(Ok(None)) => {
            stream.remaining = Some(0);
            0
        }
        Poll::Ready(Err(error)) => {
            stream.remaining = Some(0);
            // SAFETY: the caller supplies the exclusive result and fault slots.
            unsafe { publish_read_error(&error, out, fault) }
        }
        Poll::Ready(Ok(Some(bytes))) => {
            stream.received();
            let mut fields = crate::platform::host_io::StreamIoFields::EMPTY;
            fields.transport = true;
            let Ok(content) = crate::async_io::content::Content::new(bytes, current_owner()) else {
                *fault =
                    crate::fault::hew_fault_new(crate::internal::types::HEW_TRAP_HEAP_EXCEEDED);
                return 3;
            };
            fields.set_content(content);
            // SAFETY: the descriptor matches the slot's inner bytes payload.
            unsafe { fields.take_read_content(layout, out, fault) }.expect("ready content")
        }
    }
}

unsafe fn read_now(stream: &mut HewStream) -> Poll<Result<Option<Vec<u8>>, IoFailure>> {
    #[cfg(not(target_arch = "wasm32"))]
    match stream.native_read() {
        Some(super::NativeRead::Content(handle)) => return crate::async_io::read_now(handle),
        #[cfg(unix)]
        Some(super::NativeRead::WatchedFile(handle))
            if crate::reactor::lookup(handle).is_some_and(|slot| !slot.watch_ready()) =>
        {
            return Poll::Pending
        }
        _ => {}
    }
    if !stream.try_read_ready() {
        return Poll::Pending;
    }
    let deadline = crate::request_deadline::RequestDeadline::io_cap();
    // SAFETY: the caller lends this file stream exclusively.
    Poll::Ready(unsafe { super::native::read_content(stream, deadline, current_owner().as_ref()) })
}
