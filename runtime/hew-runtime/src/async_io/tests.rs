use super::*;
use std::ffi::c_void;
use std::io::{Read, Write};
use std::ptr;
use std::sync::{Barrier, Condvar, Mutex};
use std::time::{Duration, Instant};

use hew_cabi::string::{string_as_str, string_from_str, string_release, HewString};

#[derive(Default)]
struct ReadySignal {
    notifications: Mutex<usize>,
    ready: Condvar,
}

unsafe extern "C" fn retain(context: *mut c_void) {
    // SAFETY: the test descriptor owns an Arc::into_raw reference to ReadySignal.
    unsafe { Arc::increment_strong_count(context.cast::<ReadySignal>()) };
}

unsafe extern "C" fn release(context: *mut c_void) {
    // SAFETY: one creator/OwnedWaker reference is consumed by each callback.
    unsafe { Arc::decrement_strong_count(context.cast::<ReadySignal>()) };
}

unsafe extern "C" fn notify(context: *mut c_void) {
    // SAFETY: OwnedWaker retains the context through this notification.
    let signal = unsafe { &*context.cast::<ReadySignal>() };
    *signal.notifications.lock().unwrap() += 1;
    signal.ready.notify_all();
}

fn descriptor(signal: &Arc<ReadySignal>) -> HewWaker {
    HewWaker {
        context: Arc::as_ptr(signal).cast_mut().cast(),
        wake: notify,
        retain,
        release,
    }
}

/// Poll `operation` the way its owning task does: a readiness wake only
/// flags the operation, and the status poll runs the syscall on this thread.
unsafe fn drive(operation: *const HewAsyncIo, signal: &ReadySignal) -> i32 {
    let deadline = Instant::now() + Duration::from_secs(10);
    loop {
        let seen = *signal.notifications.lock().unwrap();
        // SAFETY: the caller owns a live operation reference.
        let status = unsafe { hew_async_io_status(operation) };
        if status != AsyncIoStatus::Pending as i32 {
            return status;
        }
        let mut notifications = signal.notifications.lock().unwrap();
        while *notifications == seen {
            let remaining = deadline.saturating_duration_since(Instant::now());
            assert!(!remaining.is_zero(), "operation never completed");
            notifications = signal
                .ready
                .wait_timeout(notifications, remaining)
                .unwrap()
                .0;
        }
    }
}

fn await_ready(signal: &ReadySignal) {
    let deadline = Instant::now() + Duration::from_secs(5);
    let mut notifications = signal.notifications.lock().unwrap();
    while *notifications == 0 {
        let remaining = deadline.saturating_duration_since(Instant::now());
        assert!(!remaining.is_zero(), "operation did not notify readiness");
        notifications = signal
            .ready
            .wait_timeout(notifications, remaining)
            .unwrap()
            .0;
    }
}

#[test]
fn async_file_write_rejects_null_nonempty_bytes_before_pointer_arithmetic() {
    let _runtime = crate::runtime_test_guard();
    let signal = Arc::new(ReadySignal::default());
    let output =
        crate::file_resources::HewWriteFile::new(tempfile::tempfile().expect("temporary file"));
    let malformed = crate::bytes::BytesTriple {
        ptr: ptr::null_mut(),
        offset: 0,
        len: 1,
    };
    // SAFETY: the malformed triple is intentionally passed across the public
    // boundary; the operation must reject the payload without reading it.
    unsafe {
        let operation = file::hew_async_file_write(
            &raw const output,
            &raw const malformed,
            &descriptor(&signal),
        );
        assert_eq!(hew_async_io_status(operation), AsyncIoStatus::Error as i32);
        hew_async_io_free(operation);
    }
}

#[test]
fn resume_restores_owned_errors_and_clears_stale_success_errors() {
    // SAFETY: a null waker is permitted for a manually completed operation.
    let operation = unsafe { HewAsyncIo::new(ptr::null()) };
    let producer = Arc::clone(&operation);
    std::thread::spawn(move || {
        crate::stream_error::set_last_error("unrelated worker error".into());
        producer.complete(Err(IoFailure::from_io(
            "read file",
            &io::Error::new(io::ErrorKind::NotFound, "owned operation failure"),
        )));
    })
    .join()
    .unwrap();
    crate::stream_error::set_last_error("unrelated caller error".into());
    // SAFETY: the Arc retains operation, and the returned error string is owned.
    unsafe {
        assert_eq!(
            hew_async_io_restore_error(Arc::as_ptr(&operation)),
            AsyncIoStatus::Error as i32
        );
        assert_eq!(
            crate::stream_error::hew_stream_last_error_kind(),
            crate::stream_error::IO_ERROR_KIND_NOT_FOUND
        );
        assert_eq!(crate::stream_error::hew_stream_last_errno(), libc::EIO);
        let message = crate::stream_error::hew_stream_last_error();
        assert_eq!(string_as_str(message), "read file: owned operation failure");
        string_release(message);
    }
    // SAFETY: null waker is valid; the Arc owns this pending operation.
    let success = unsafe { HewAsyncIo::new(ptr::null()) };
    crate::stream_error::set_last_error("keep while pending".into());
    // SAFETY: success remains live throughout the status/restore calls.
    unsafe {
        assert_eq!(
            hew_async_io_restore_error(Arc::as_ptr(&success)),
            AsyncIoStatus::Pending as i32
        );
    }
    assert_eq!(
        crate::stream_error::take_last_error().as_deref(),
        Some("keep while pending")
    );
    success.complete(Ok(IoValue::Bytes(Vec::new())));
    crate::stream_error::set_last_error_with_errno("stale".into(), libc::EIO);
    // SAFETY: success remains live and ready.
    unsafe {
        assert_eq!(
            hew_async_io_restore_error(Arc::as_ptr(&success)),
            AsyncIoStatus::Success as i32
        );
    }
    assert!(crate::stream_error::take_last_error().is_none());
    assert_eq!(crate::stream_error::take_last_errno(), 0);
}

#[test]
fn late_accept_after_abandonment_closes_its_connection_without_waking() {
    let _runtime = crate::runtime_test_guard();
    let signal = Arc::new(ReadySignal::default());
    // SAFETY: descriptor's creator Arc lives through operation construction.
    let producer = unsafe { HewAsyncIo::new(&descriptor(&signal)) };
    let creator = Arc::into_raw(Arc::clone(&producer));
    // SAFETY: the creator reference is consumed; producer has an independent ref.
    unsafe { hew_async_io_free(creator) };
    assert_eq!(
        Arc::strong_count(&signal),
        1,
        "cancel detaches the retained waker"
    );
    let (handle, _peer) = crate::transport::tcp_socketpair_conn_for_test();
    producer.complete(Ok(IoValue::Connection(AcceptedConnection(handle))));
    assert!(!crate::transport::tcp_streams_has_handle_for_test(handle));
    assert_eq!(*signal.notifications.lock().unwrap(), 0);
}

#[test]
fn accepted_handle_has_one_owner_before_and_after_take() {
    let _runtime = crate::runtime_test_guard();
    for take in [false, true] {
        let (handle, _peer) = crate::transport::tcp_socketpair_conn_for_test();
        // SAFETY: null waker needs no retained context.
        let operation = unsafe { HewAsyncIo::new(ptr::null()) };
        operation.complete(Ok(IoValue::Connection(AcceptedConnection(handle))));
        let operation = Arc::into_raw(operation);
        let mut result = -1;
        // SAFETY: operation is live, result is writable, and free consumes creator.
        unsafe {
            if take {
                assert_eq!(
                    hew_async_io_take_handle(operation, &raw mut result),
                    AsyncIoStatus::Success as i32
                );
                assert_eq!(result, i64::from(handle));
            }
            hew_async_io_free(operation);
        }
        assert_eq!(
            crate::transport::tcp_streams_has_handle_for_test(handle),
            take
        );
        if take {
            crate::transport::tcp_close_orphan_conn(handle);
        }
    }
}

#[test]
fn completion_and_cancel_race_publishes_at_most_one_result_and_wake() {
    for _ in 0..64 {
        let signal = Arc::new(ReadySignal::default());
        // SAFETY: the descriptor is backed by signal for the full call.
        let operation = unsafe { HewAsyncIo::new(&descriptor(&signal)) };
        let barrier = Arc::new(Barrier::new(2));
        let worker_operation = Arc::clone(&operation);
        let worker_barrier = Arc::clone(&barrier);
        let worker = std::thread::spawn(move || {
            worker_barrier.wait();
            worker_operation.complete(Ok(IoValue::Count(37)));
        });
        barrier.wait();
        let cancelled = operation.cancel();
        worker.join().unwrap();
        let mut count = 99;
        // SAFETY: Arc keeps operation live and count is writable during take.
        let status = unsafe { hew_async_io_take_count(Arc::as_ptr(&operation), &raw mut count) };
        if cancelled {
            assert_eq!(status, AsyncIoStatus::Cancelled as i32);
            assert_eq!(count, 99);
            assert_eq!(*signal.notifications.lock().unwrap(), 0);
        } else {
            assert_eq!(status, AsyncIoStatus::Success as i32);
            assert_eq!(count, 37);
            assert_eq!(*signal.notifications.lock().unwrap(), 1);
        }
        assert_eq!(
            Arc::strong_count(&signal),
            1,
            "terminal path released the waker"
        );
    }
}

type WorkerGate = Arc<(Mutex<bool>, Condvar)>;
type GateJob = (WorkerGate, std::sync::mpsc::Sender<()>);

struct ReleaseWorkers(WorkerGate);

impl Drop for ReleaseWorkers {
    fn drop(&mut self) {
        *self.0 .0.lock().unwrap() = true;
        self.0 .1.notify_all();
    }
}

unsafe extern "C" fn block_worker(context: *mut c_void) {
    // SAFETY: the test transfers one boxed gate job to this sole pool callback.
    let (gate, entered) = *unsafe { Box::from_raw(context.cast::<GateJob>()) };
    entered.send(()).unwrap();
    let mut open = gate.0.lock().unwrap();
    while !*open {
        open = gate.1.wait(open).unwrap();
    }
}

#[test]
fn queued_connection_deadline_wakes_before_producer_admission() {
    use crate::execution_context::{HewExecutionContext, TestExecutionContext};
    let _runtime = crate::runtime_test_guard();
    let pool = crate::blocking_pool::shared_blocking_pool_opt().unwrap();
    let gate: WorkerGate = Arc::new((Mutex::new(false), Condvar::new()));
    let release_workers = ReleaseWorkers(Arc::clone(&gate));
    let (entered, workers) = std::sync::mpsc::channel::<()>();
    for _ in 0..crate::blocking_pool::HEW_BLOCKING_POOL_MAX {
        let job = Box::into_raw(Box::new((Arc::clone(&gate), entered.clone())));
        // SAFETY: each admitted callback owns its gate box; runtime owns pool.
        let status = unsafe {
            crate::blocking_pool::hew_blocking_pool_submit(pool, block_worker, job.cast())
        };
        assert_eq!(status, 0);
    }
    for _ in 0..crate::blocking_pool::HEW_BLOCKING_POOL_MAX {
        workers.recv_timeout(Duration::from_secs(5)).unwrap();
    }
    let listener = std::net::TcpListener::bind("127.0.0.1:0").unwrap();
    listener.set_nonblocking(true).unwrap();
    let signal = Arc::new(ReadySignal::default());
    let address = string_from_str(&listener.local_addr().unwrap().to_string());
    // A deadline no run reaches on its own: a short real one can pass before
    // the job queues, and the connection then times out without a producer.
    let _context = TestExecutionContext::install(HewExecutionContext {
        request_deadline: RequestDeadline::after(3_600_000_000_000),
        ..HewExecutionContext::default()
    });
    // SAFETY: the operation copies address and retains the descriptor before return.
    let operation = unsafe {
        let operation = hew_async_tcp_connect(address, &descriptor(&signal));
        string_release(address);
        operation
    };
    // SAFETY: operation is live; the queued job holds the only producer.
    unsafe {
        assert_eq!(
            hew_async_io_status(operation),
            AsyncIoStatus::Pending as i32
        );
        assert_eq!(hew_async_io_cleanup_status(operation, ptr::null()), 0);
        // Pass the deadline while the job waits behind the blocked workers.
        Arc::increment_strong_count(operation);
        let shared = Arc::from_raw(operation);
        shared.fire_cap_for_test();
    }
    await_ready(&signal);
    let cleanup = Arc::new(ReadySignal::default());
    // SAFETY: operation is live through result inspection and cleanup polling.
    unsafe {
        assert_eq!(
            hew_async_io_restore_error(operation),
            AsyncIoStatus::Error as i32
        );
        assert_eq!(
            crate::stream_error::hew_stream_last_errno(),
            crate::transport::etimedout_errno()
        );
        assert_eq!(
            hew_async_io_cleanup_status(operation, &descriptor(&cleanup)),
            0
        );
    }
    drop(release_workers);
    await_ready(&cleanup);
    assert_eq!(
        listener.accept().unwrap_err().kind(),
        io::ErrorKind::WouldBlock
    );
    // SAFETY: release the sole creator reference after the queued job drained.
    unsafe { hew_async_io_free(operation) };
}

/// A cancelled job can stay in a call that no interrupt reaches, such as a name
/// lookup. Its caller waits for it, so the program hasn't stalled.
#[test]
fn a_cancelled_job_that_its_caller_waits_for_can_wake_the_program() {
    let _runtime = crate::runtime_test_guard();
    let (started, running) = std::sync::mpsc::channel();
    let (finish, finished) = std::sync::mpsc::channel::<()>();
    let signal = Arc::new(ReadySignal::default());
    // SAFETY: submission retains the descriptor; the job owns its inputs.
    let operation = unsafe {
        library::submit_socket_job(&descriptor(&signal), move |_| {
            started.send(()).unwrap();
            let _ = finished.recv();
        })
    };
    running.recv_timeout(Duration::from_secs(5)).unwrap();
    // SAFETY: the operation is live until its free below.
    unsafe {
        assert_eq!(hew_async_io_cancel(operation), 1);
    }
    // The pool doesn't count a job whose caller gave up.
    while crate::shutdown::host_can_wake() {
        std::thread::yield_now();
    }
    let cleanup = Arc::new(ReadySignal::default());
    // SAFETY: as above.
    unsafe {
        assert_eq!(
            hew_async_io_cleanup_status(operation, &descriptor(&cleanup)),
            0
        );
    }
    assert!(crate::shutdown::host_can_wake());
    drop(finish);
    await_ready(&cleanup);
    while crate::shutdown::host_can_wake() {
        std::thread::yield_now();
    }
    // SAFETY: release the sole creator reference after the job drained.
    unsafe { hew_async_io_free(operation) };
}

#[test]
fn unobserved_connected_socket_closes_when_operation_is_abandoned() {
    let _runtime = crate::runtime_test_guard();
    let listener = std::net::TcpListener::bind("127.0.0.1:0").unwrap();
    let address = string_from_str(&listener.local_addr().unwrap().to_string());
    let signal = Arc::new(ReadySignal::default());
    // SAFETY: submission copies address and retains the descriptor.
    let operation = unsafe {
        let operation = hew_async_tcp_connect(address, &descriptor(&signal));
        string_release(address);
        operation
    };
    await_ready(&signal);
    // SAFETY: the operation remains live until free; its untaken result owns socket.
    unsafe {
        assert_eq!(
            hew_async_io_status(operation),
            AsyncIoStatus::Success as i32
        );
        hew_async_io_free(operation);
    }
    let (mut peer, _) = listener.accept().unwrap();
    peer.set_read_timeout(Some(Duration::from_secs(2))).unwrap();
    assert_eq!(peer.read(&mut [0_u8]).unwrap(), 0);
}

struct StopReactor;

impl StopReactor {
    fn start() -> Self {
        // The preceding test's reactor may still be settling a waiter it woke.
        crate::reactor::reactor_shutdown();
        // Each serialized test owns a fresh listener-admission generation.
        // A preceding runtime shutdown may have closed the global gate.
        crate::reactor::reset_listener_admission();
        Self
    }
}

impl Drop for StopReactor {
    fn drop(&mut self) {
        crate::reactor::reactor_shutdown();
    }
}

/// `operation` reports a shutdown request's cancellation: the caller resumes
/// with the failure and decides what it means.
unsafe fn assert_refused_by_shutdown(operation: *const HewAsyncIo) {
    // SAFETY: the caller owns a live operation reference.
    unsafe {
        assert_eq!(hew_async_io_status(operation), AsyncIoStatus::Error as i32);
        assert_eq!(
            hew_async_io_errno(operation),
            crate::stream_error::CANCELLED_ERRNO
        );
        assert_eq!(
            hew_async_io_error_kind(operation),
            crate::stream_error::IO_ERROR_KIND_CANCELLED
        );
    }
}

unsafe fn take_read(operation: *const HewAsyncIo) -> Vec<u8> {
    let mut bytes = BytesTriple {
        ptr: ptr::null_mut(),
        offset: 0,
        len: 0,
    };
    // SAFETY: caller owns operation; the take initializes writable bytes.
    unsafe {
        assert_eq!(
            hew_async_io_take_bytes(operation, &raw mut bytes),
            AsyncIoStatus::Success as i32
        );
        let result = if bytes.len == 0 {
            Vec::new()
        } else {
            std::slice::from_raw_parts(bytes.ptr.add(bytes.offset as usize), bytes.len as usize)
                .to_vec()
        };
        crate::bytes::hew_bytes_drop(bytes.ptr);
        hew_async_io_free(operation);
        result
    }
}

#[test]
fn tcp_read_rearms_after_each_result_and_preserves_eof() {
    let _runtime = crate::runtime_test_guard();
    let _reactor = StopReactor::start();
    let (handle, mut peer) = crate::transport::tcp_socketpair_conn_for_test();
    let payload: Vec<u8> = (0..15_000)
        .map(|index| u8::try_from(index % 251).unwrap())
        .collect();
    let first = Arc::new(ReadySignal::default());
    // SAFETY: handle and waker are live across the pending operation.
    let operation = unsafe { hew_async_tcp_read(handle, &descriptor(&first)) };
    peer.write_all(&payload).unwrap();
    assert_eq!(
        // SAFETY: the operation is live until take_read frees it.
        unsafe { drive(operation, &first) },
        AsyncIoStatus::Success as i32
    );
    // SAFETY: a successful read owns bytes and its operation reference.
    let mut received = unsafe { take_read(operation) };
    while received.len() < payload.len() {
        let signal = Arc::new(ReadySignal::default());
        // SAFETY: handle remains live; the new read retains signal's descriptor.
        let operation = unsafe { hew_async_tcp_read(handle, &descriptor(&signal)) };
        // SAFETY: as above.
        unsafe { drive(operation, &signal) };
        // SAFETY: readiness makes the owned result available to this sole take.
        received.extend(unsafe { take_read(operation) });
    }
    assert_eq!(received, payload);
    peer.shutdown(std::net::Shutdown::Write).unwrap();
    let eof = Arc::new(ReadySignal::default());
    // SAFETY: the local handle remains live after the peer closes its write half.
    let operation = unsafe { hew_async_tcp_read(handle, &descriptor(&eof)) };
    // SAFETY: as above.
    unsafe { drive(operation, &eof) };
    // SAFETY: EOF is a successful empty bytes result, not an error.
    assert!(unsafe { take_read(operation) }.is_empty());
    assert_eq!(crate::transport::hew_tcp_close(handle), 0);
}

#[test]
fn a_tcp_read_delivers_identical_bytes_on_either_side_of_close() {
    for park_before_close in [true, false] {
        let _runtime = crate::runtime_test_guard();
        let _reactor = StopReactor::start();
        let (handle, mut peer) = crate::transport::tcp_socketpair_conn_for_test();
        let signal = Arc::new(ReadySignal::default());
        peer.write_all(b"prefix").unwrap();
        // SAFETY: the handle outlives each owned operation and its take.
        unsafe {
            let first = hew_async_tcp_read(handle, &descriptor(&signal));
            assert_eq!(drive(first, &signal), AsyncIoStatus::Success as i32);
            let mut received = take_read(first);
            if !park_before_close {
                crate::program_end::request(crate::program_end::Origin::Program, None);
            }
            let next = hew_async_tcp_read(handle, &descriptor(&signal));
            assert_eq!(hew_async_io_status(next), AsyncIoStatus::Pending as i32);
            if park_before_close {
                crate::program_end::request(crate::program_end::Origin::Program, None);
            }
            peer.write_all(b"suffix").unwrap();
            peer.shutdown(std::net::Shutdown::Write).unwrap();
            let mut read = next;
            loop {
                assert_eq!(drive(read, &signal), AsyncIoStatus::Success as i32);
                let bytes = take_read(read);
                if bytes.is_empty() {
                    break;
                }
                received.extend(bytes);
                read = hew_async_tcp_read(handle, &descriptor(&signal));
            }
            assert_eq!(received, b"prefixsuffix");
        }
        assert_eq!(crate::transport::hew_tcp_close(handle), 0);
    }
}

#[cfg(unix)]
#[test]
fn tcp_write_owns_its_buffer_and_resumes_without_repeating_a_prefix() {
    let _runtime = crate::runtime_test_guard();
    let _reactor = StopReactor::start();
    let (handle, mut peer) = crate::transport::tcp_socketpair_conn_for_test();
    peer.set_read_timeout(Some(Duration::from_secs(5))).unwrap();
    let payload: Vec<u8> = (0..16 * 1024 * 1024)
        .map(|index| u8::try_from(index % 251).unwrap())
        .collect();
    let signal = Arc::new(ReadySignal::default());
    // SAFETY: the bytes stay live until the operation is freed below.
    let bytes = unsafe {
        crate::bytes::hew_bytes_from_static(payload.as_ptr(), u32::try_from(payload.len()).unwrap())
    };
    // SAFETY: the connection and the borrowed bytes outlive the operation.
    let operation = unsafe { hew_async_tcp_write(handle, &raw const bytes, &descriptor(&signal)) };
    let mut prefix = vec![0; 1024];
    peer.read_exact(&mut prefix).unwrap();
    assert_eq!(
        // SAFETY: operation is live; the unread payload exceeds the socket buffers.
        unsafe { hew_async_io_status(operation) },
        AsyncIoStatus::Pending as i32
    );
    let reader = std::thread::spawn(move || {
        peer.read_to_end(&mut prefix).unwrap();
        prefix
    });
    let mut count = -1;
    // SAFETY: readiness admits one result transfer; free releases the creator.
    unsafe {
        assert_eq!(drive(operation, &signal), AsyncIoStatus::Success as i32);
        assert_eq!(
            hew_async_io_take_count(operation, &raw mut count),
            AsyncIoStatus::Success as i32
        );
        hew_async_io_free(operation);
        crate::bytes::hew_bytes_drop(bytes.ptr);
    }
    assert_eq!(count, i64::try_from(payload.len()).unwrap());
    assert_eq!(crate::transport::hew_tcp_close(handle), 0);
    assert_eq!(reader.join().unwrap(), payload);
}

#[cfg(unix)]
#[test]
fn cancelling_a_partial_tcp_write_leaves_its_connection_usable() {
    let _runtime = crate::runtime_test_guard();
    let _reactor = StopReactor::start();
    let (handle, mut peer) = crate::transport::tcp_socketpair_conn_for_test();
    peer.set_read_timeout(Some(Duration::from_secs(5))).unwrap();
    let payload = vec![0xa5; 16 * 1024 * 1024];
    let signal = Arc::new(ReadySignal::default());
    // SAFETY: the bytes stay live until the operation is freed below.
    let bytes = unsafe {
        crate::bytes::hew_bytes_from_static(payload.as_ptr(), u32::try_from(payload.len()).unwrap())
    };
    // SAFETY: the connection and the borrowed bytes outlive the operation.
    let operation = unsafe { hew_async_tcp_write(handle, &raw const bytes, &descriptor(&signal)) };
    let mut prefix = vec![0; 1024];
    peer.read_exact(&mut prefix).unwrap();
    // SAFETY: cancellation stops further syscalls; free releases the creator.
    unsafe {
        assert_eq!(hew_async_io_cancel(operation), 1);
        // A cancelled operation needs no producer drain.
        assert_eq!(hew_async_io_cleanup_status(operation, ptr::null()), 1);
        let mut count = -1;
        assert_eq!(
            hew_async_io_take_count(operation, &raw mut count),
            AsyncIoStatus::Cancelled as i32
        );
        assert_eq!(count, -1);
        hew_async_io_free(operation);
        crate::bytes::hew_bytes_drop(bytes.ptr);
    }
    let reader = std::thread::spawn(move || {
        peer.read_to_end(&mut prefix).unwrap();
        prefix
    });
    let next = Arc::new(ReadySignal::default());
    let marker = b"after cancelled write";
    // SAFETY: the marker bytes stay live until the operation is freed.
    unsafe {
        let bytes = crate::bytes::hew_bytes_from_static(
            marker.as_ptr(),
            u32::try_from(marker.len()).unwrap(),
        );
        let operation = hew_async_tcp_write(handle, &raw const bytes, &descriptor(&next));
        assert_eq!(drive(operation, &next), AsyncIoStatus::Success as i32);
        hew_async_io_free(operation);
        crate::bytes::hew_bytes_drop(bytes.ptr);
    }
    assert_eq!(crate::transport::hew_tcp_close(handle), 0);
    let received = reader.join().unwrap();
    assert!(received.ends_with(marker));
    let committed = received.len() - marker.len();
    assert!(committed > 0 && committed < payload.len());
    assert!(received[..committed].iter().all(|byte| *byte == 0xa5));
}

#[test]
fn tcp_cancel_detaches_before_rearming_the_same_handle() {
    let _runtime = crate::runtime_test_guard();
    let _reactor = StopReactor::start();
    let (handle, mut peer) = crate::transport::tcp_socketpair_conn_for_test();
    let cancelled = Arc::new(ReadySignal::default());
    // SAFETY: no peer data can complete this read before cancellation.
    unsafe {
        let operation = hew_async_tcp_read(handle, &descriptor(&cancelled));
        assert_eq!(hew_async_io_cancel(operation), 1);
        hew_async_io_free(operation);
    }
    let signal = Arc::new(ReadySignal::default());
    // SAFETY: the original resource remains live and starts a new borrow.
    let operation = unsafe { hew_async_tcp_read(handle, &descriptor(&signal)) };
    peer.write_all(b"after cancellation").unwrap();
    // SAFETY: the operation is live until take_read frees it.
    unsafe { drive(operation, &signal) };
    // SAFETY: the new operation is ready and solely owned by this consumer.
    assert_eq!(unsafe { take_read(operation) }, b"after cancellation");
    assert_eq!(*cancelled.notifications.lock().unwrap(), 0);
    assert_eq!(Arc::strong_count(&cancelled), 1);
    assert_eq!(crate::transport::hew_tcp_close(handle), 0);
}

#[test]
fn listener_jobs_share_shutdown_admission_and_wake_their_caller() {
    let _runtime = crate::runtime_test_guard();
    let _reactor = StopReactor::start();
    let ready = Arc::new(ReadySignal::default());
    let (started_tx, started_rx) = std::sync::mpsc::channel();
    let (release_tx, release_rx) = std::sync::mpsc::channel();
    // SAFETY: the operation retains this descriptor and owns both channels.
    let operation = unsafe {
        library::submit_listener_job(&descriptor(&ready), move |_| {
            started_tx.send(()).unwrap();
            release_rx.recv().unwrap();
            7_i32
        })
    };
    started_rx.recv().unwrap();
    crate::reactor::close_listener_admission();
    release_tx.send(()).unwrap();
    // SAFETY: this test owns each submitted operation through its final free.
    unsafe {
        assert_eq!(drive(operation, &ready), AsyncIoStatus::Error as i32);
        assert_refused_by_shutdown(operation);
        assert!(library::take_library_result::<i32>(operation).is_none());
        hew_async_io_free(operation);

        let refused = library::submit_listener_job::<_, i32>(&descriptor(&ready), |_| {
            panic!("closed admission must not run a new accept");
        });
        assert_refused_by_shutdown(refused);
        hew_async_io_free(refused);

        let socket = library::submit_socket_job(&descriptor(&ready), |_| 42_i32);
        assert_eq!(drive(socket, &ready), AsyncIoStatus::Success as i32);
        assert_eq!(library::take_library_result::<i32>(socket), Some(42));
        hew_async_io_free(socket);
    }
}

#[test]
fn close_allows_an_admitted_connect_job_to_finish() {
    let _runtime = crate::runtime_test_guard();
    let ready = Arc::new(ReadySignal::default());
    let (started, running) = std::sync::mpsc::channel();
    let (release, resume) = std::sync::mpsc::channel();
    // SAFETY: the operation retains its descriptor and owns the job inputs.
    let connect = unsafe {
        library::submit_connect_job(&descriptor(&ready), move |cancel| {
            started.send(()).unwrap();
            resume.recv().unwrap();
            assert!(!cancel.is_cancelled());
            42_i32
        })
    };
    running.recv_timeout(Duration::from_secs(10)).unwrap();
    crate::program_end::request(crate::program_end::Origin::Program, None);
    // SAFETY: this test owns both operations until their final free.
    unsafe {
        assert_eq!(hew_async_io_status(connect), AsyncIoStatus::Pending as i32);
        let refused = library::submit_connect_job::<_, i32>(ptr::null(), |_| unreachable!());
        assert_refused_by_shutdown(refused);
        hew_async_io_free(refused);
        release.send(()).unwrap();
        assert_eq!(drive(connect, &ready), AsyncIoStatus::Success as i32);
        assert_eq!(library::take_library_result::<i32>(connect), Some(42));
        hew_async_io_free(connect);
    }
}

#[test]
fn root_shutdown_refuses_new_native_jobs_before_the_listener_sweep() {
    let _runtime = crate::runtime_test_guard();
    crate::shutdown::close_root_admission_for_test();
    assert!(!crate::reactor::listener_admission_closed());

    // Root ingress closes before listener admission during shutdown. Work
    // submitted in that interval reports its cancellation to its caller.
    // SAFETY: both operations are owned here until their final free.
    unsafe {
        let listener = library::submit_listener_job::<_, i32>(ptr::null(), |_| {
            panic!("shutdown must not run a new listener job");
        });
        assert_refused_by_shutdown(listener);
        hew_async_io_free(listener);

        let connect = library::submit_connect_job::<_, i32>(ptr::null(), |_| {
            panic!("shutdown must refuse a new connection");
        });
        assert_refused_by_shutdown(connect);
        hew_async_io_free(connect);

        // A connection the root already holds is not new work.
        let signal = Arc::new(ReadySignal::default());
        let held = library::submit_socket_job(&descriptor(&signal), |_| 5_i32);
        assert_eq!(drive(held, &signal), AsyncIoStatus::Success as i32);
        hew_async_io_free(held);
    }
}

#[test]
fn shutdown_ends_a_tcp_accept_before_and_after_the_syscall_attempt() {
    let _runtime = crate::runtime_test_guard();
    let _reactor = StopReactor::start();
    let listener = std::net::TcpListener::bind("127.0.0.1:0").unwrap();
    listener.set_nonblocking(true).unwrap();
    assert_eq!(
        listener.accept().unwrap_err().kind(),
        io::ErrorKind::WouldBlock
    );
    let handle = crate::reactor::register(crate::reactor::IoObject::TcpListener(
        crate::reactor::Listener::new(listener),
    ));
    let slot = crate::reactor::lookup(handle).unwrap();
    // SAFETY: this pending operation has no task to wake.
    let operation = unsafe { HewAsyncIo::new(ptr::null()) };

    crate::reactor::close_listener_admission();
    let registration = slot.wait(crate::reactor::Direction::Read, &operation);
    let waiting = slot.has_waiter(crate::reactor::Direction::Read);
    assert!(
        registration
            .is_err_and(|failure| failure.kind == crate::stream_error::IO_ERROR_KIND_CANCELLED),
        "a late accept reports the shutdown that refused it"
    );
    assert!(!waiting, "shutdown left an accept waiter behind its sweep");

    // Admission that closes before the syscall gives the same answer.
    // SAFETY: the listener remains live and no wake target is needed.
    unsafe {
        let early = hew_async_tcp_accept(handle, ptr::null());
        assert_refused_by_shutdown(early);
        hew_async_io_free(early);
    }
    assert_eq!(crate::transport::hew_tcp_listener_close(handle), 0);
}

#[test]
fn shutdown_refuses_waiting_and_new_clients_at_once() {
    let _runtime = crate::runtime_test_guard();
    let listener = std::net::TcpListener::bind("127.0.0.1:0").unwrap();
    let address = listener.local_addr().unwrap();
    let handle = crate::reactor::register(crate::reactor::IoObject::TcpListener(
        crate::reactor::Listener::new(listener),
    ));
    // Connected as far as this client can tell; nobody has accepted it.
    let mut queued = std::net::TcpStream::connect(address).unwrap();
    queued
        .set_read_timeout(Some(Duration::from_secs(10)))
        .unwrap();

    crate::reactor::close_listener_admission();
    // The program still holds the listener, and is only finishing its work.
    let mut byte = [0_u8; 1];
    match queued.read(&mut byte) {
        Ok(count) => assert_eq!(count, 0),
        Err(error) => assert_eq!(error.kind(), io::ErrorKind::ConnectionReset),
    }
    assert_eq!(
        std::net::TcpStream::connect(address).unwrap_err().kind(),
        io::ErrorKind::ConnectionRefused
    );
    assert_eq!(
        crate::transport::tcp_listener_local_port(handle),
        Some(address.port()),
        "a stopped listener still knows its port"
    );
    assert_eq!(crate::transport::hew_tcp_accept(handle), -1);
    assert_eq!(crate::transport::hew_tcp_listener_close(handle), 0);
}

/// Linux reports the stop to an accept inside the system call as an invalid
/// argument; the program still hears that it was told to stop.
#[cfg(target_os = "linux")]
#[test]
fn shutdown_ends_a_blocking_accept_as_a_refusal() {
    let _runtime = crate::runtime_test_guard();
    let listener = std::net::TcpListener::bind("127.0.0.1:0").unwrap();
    let handle = crate::reactor::register(crate::reactor::IoObject::TcpListener(
        crate::reactor::Listener::new(listener),
    ));
    let (thread_tx, thread_rx) = std::sync::mpsc::channel();
    let accepting = std::thread::spawn(move || {
        // SAFETY: reading the calling thread's id has no preconditions.
        thread_tx.send(unsafe { libc::gettid() }).unwrap();
        let accepted = crate::transport::hew_tcp_accept(handle);
        (accepted, crate::stream_error::take_last_errno())
    });
    let thread = thread_rx.recv().unwrap();
    // Close once the thread sleeps in the accept. Where the kernel hides that,
    // Close may come first, with the same answer.
    let syscall = format!("/proc/self/task/{thread}/syscall");
    let accept = format!("{} ", libc::SYS_accept4);
    while std::fs::read_to_string(&syscall).is_ok_and(|call| !call.starts_with(&accept)) {
        std::thread::yield_now();
    }
    crate::reactor::close_listener_admission();
    let (accepted, errno) = accepting.join().unwrap();
    assert_eq!(accepted, -1);
    assert_eq!(errno, crate::stream_error::CANCELLED_ERRNO);
    assert_eq!(crate::transport::hew_tcp_listener_close(handle), 0);
}

#[test]
fn tcp_accept_untaken_result_closes_the_peer_and_taken_result_stays_owned() {
    let _runtime = crate::runtime_test_guard();
    crate::reactor::close_listener_admission();
    let _reactor = StopReactor::start();
    for take in [false, true] {
        let (listener, mut peer) = crate::transport::tcp_listener_with_pending_conn_for_test();
        peer.set_read_timeout(Some(Duration::from_secs(5))).unwrap();
        let signal = Arc::new(ReadySignal::default());
        // SAFETY: listener remains live through readiness and the operation owns
        // its accepted connection until a take transfers that authority.
        let operation = unsafe { hew_async_tcp_accept(listener, &descriptor(&signal)) };
        // SAFETY: the operation is live until freed below.
        unsafe { drive(operation, &signal) };
        // SAFETY: creator reference is live; inspection records the exact socket
        // whose external close/table lifetime the test checks below.
        let accepted = unsafe {
            let state = (*operation).state.lock();
            let State::Ready(Ok(IoValue::Connection(connection))) = &*state else {
                panic!("accept failed: {:?}", state.status());
            };
            connection.0
        };
        let mut handle = -1;
        // SAFETY: output is writable, and free consumes the operation creator.
        unsafe {
            if take {
                assert_eq!(
                    hew_async_io_take_handle(operation, &raw mut handle),
                    AsyncIoStatus::Success as i32
                );
                assert_eq!(handle, i64::from(accepted));
            }
            hew_async_io_free(operation);
        }
        assert_eq!(
            crate::transport::tcp_streams_has_handle_for_test(accepted),
            take
        );
        if take {
            assert_eq!(crate::transport::hew_tcp_close(accepted), 0);
        }
        assert_eq!(peer.read(&mut [0u8; 1]).unwrap(), 0);
        assert_eq!(crate::transport::hew_tcp_listener_close(listener), 0);
    }
}

#[test]
fn tcp_busy_and_invalid_handle_errors_do_not_replace_the_pending_owner() {
    let _runtime = crate::runtime_test_guard();
    let _reactor = StopReactor::start();
    let (handle, mut peer) = crate::transport::tcp_socketpair_conn_for_test();
    let signal = Arc::new(ReadySignal::default());
    // SAFETY: the connection is live; the first operation remains pending.
    let first = unsafe { hew_async_tcp_read(handle, &descriptor(&signal)) };
    let duplicate_ready = Arc::new(ReadySignal::default());
    let invalid_ready = Arc::new(ReadySignal::default());
    // SAFETY: each probe owns its operation and retains its readiness signal.
    // Admission refuses a second reader while the first one waits.
    unsafe {
        let duplicate = hew_async_tcp_read(handle, &descriptor(&duplicate_ready));
        await_ready(&duplicate_ready);
        assert_eq!(hew_async_io_status(duplicate), AsyncIoStatus::Error as i32);
        assert_eq!(hew_async_io_errno(duplicate), libc::EBUSY);
        hew_async_io_free(duplicate);
        let invalid = hew_async_tcp_accept(-1, &descriptor(&invalid_ready));
        await_ready(&invalid_ready);
        assert_eq!(hew_async_io_status(invalid), AsyncIoStatus::Error as i32);
        assert_eq!(hew_async_io_errno(invalid), libc::EBADF);
        hew_async_io_free(invalid);
    }
    peer.write_all(b"original owner").unwrap();
    // SAFETY: the operation is live until take_read frees it.
    unsafe { drive(first, &signal) };
    // SAFETY: admission refusal must leave this first operation intact.
    assert_eq!(unsafe { take_read(first) }, b"original owner");
    assert_eq!(crate::transport::hew_tcp_close(handle), 0);
}

#[test]
fn reactor_shutdown_cancels_and_notifies_a_standalone_read() {
    let _runtime = crate::runtime_test_guard();
    let (handle, _peer) = crate::transport::tcp_socketpair_conn_for_test();
    let signal = Arc::new(ReadySignal::default());
    // SAFETY: no data is sent; shutdown must resolve the pending operation.
    let operation = unsafe { hew_async_tcp_read(handle, &descriptor(&signal)) };
    crate::reactor::reactor_shutdown();
    await_ready(&signal);
    // SAFETY: the creator reference outlives shutdown and is consumed once.
    unsafe {
        assert_eq!(
            hew_async_io_status(operation),
            AsyncIoStatus::Cancelled as i32
        );
        assert_eq!(
            hew_async_io_errno(operation),
            crate::stream_error::CANCELLED_ERRNO
        );
        hew_async_io_free(operation);
    }
    assert_eq!(*signal.notifications.lock().unwrap(), 1);
    assert_eq!(crate::transport::hew_tcp_close(handle), 0);
}

#[test]
fn cleanup_waits_for_the_last_readiness_snapshot_and_discards_late_accept() {
    let _runtime = crate::runtime_test_guard();
    let cleanup = Arc::new(ReadySignal::default());
    // SAFETY: a null readiness descriptor requests polling.
    let operation = unsafe { HewAsyncIo::new(ptr::null()) };
    let registration = IoProducer::new(Arc::clone(&operation));
    let snapshot = registration.clone();
    let operation = Arc::into_raw(operation);
    // SAFETY: the creator remains owned throughout cancellation and cleanup.
    unsafe {
        assert_eq!(hew_async_io_cancel(operation), 1);
        assert_eq!(
            hew_async_io_cleanup_status(operation, &descriptor(&cleanup)),
            0
        );
    }
    drop(registration);
    assert_eq!(*cleanup.notifications.lock().unwrap(), 0);
    let (handle, _peer) = crate::transport::tcp_socketpair_conn_for_test();
    snapshot.complete(Ok(IoValue::Connection(AcceptedConnection(handle))));
    assert!(!crate::transport::tcp_streams_has_handle_for_test(handle));
    drop(snapshot);
    await_ready(&cleanup);
    // SAFETY: cleanup is finished; free consumes the sole creator reference.
    unsafe {
        assert_eq!(hew_async_io_cleanup_status(operation, ptr::null()), 1);
        hew_async_io_free(operation);
    }
    assert_eq!(*cleanup.notifications.lock().unwrap(), 1);
    assert_eq!(Arc::strong_count(&cleanup), 1);
}

#[test]
fn tcp_read_timeout_is_an_io_error_and_releases_the_connection_for_reuse() {
    let _runtime = crate::runtime_test_guard();
    let _reactor = StopReactor::start();
    let (handle, mut peer) = crate::transport::tcp_socketpair_conn_for_test();
    assert_eq!(crate::transport::hew_tcp_set_read_timeout(handle, 50), 0);
    let signal = Arc::new(ReadySignal::default());
    // SAFETY: the connection and each request stay live until freed.
    unsafe {
        let operation = hew_async_tcp_read(handle, &descriptor(&signal));
        assert_eq!(drive(operation, &signal), AsyncIoStatus::Error as i32);
        assert_eq!(
            hew_async_io_restore_error(operation),
            AsyncIoStatus::Error as i32
        );
        assert_eq!(
            crate::stream_error::take_last_errno(),
            crate::transport::etimedout_errno()
        );
        hew_async_io_free(operation);
        assert_eq!(crate::transport::hew_tcp_set_read_timeout(handle, -1), 0);
        let next = Arc::new(ReadySignal::default());
        let operation = hew_async_tcp_read(handle, &descriptor(&next));
        peer.write_all(b"after timeout").unwrap();
        assert_eq!(drive(operation, &next), AsyncIoStatus::Success as i32);
        hew_async_io_free(operation);
    }
    assert_eq!(crate::transport::hew_tcp_close(handle), 0);
}

#[cfg(unix)]
#[test]
fn tcp_write_timeout_reports_partial_progress_as_an_io_error() {
    let _runtime = crate::runtime_test_guard();
    let _reactor = StopReactor::start();
    let (handle, mut peer) = crate::transport::tcp_socketpair_conn_for_test();
    peer.set_read_timeout(Some(Duration::from_secs(5))).unwrap();
    assert_eq!(crate::transport::hew_tcp_set_write_timeout(handle, 250), 0);
    let payload = vec![0x5a; 16 * 1024 * 1024];
    let signal = Arc::new(ReadySignal::default());
    // SAFETY: the bytes stay live until the operation is freed.
    unsafe {
        let bytes = crate::bytes::hew_bytes_from_static(
            payload.as_ptr(),
            u32::try_from(payload.len()).unwrap(),
        );
        let operation = hew_async_tcp_write(handle, &raw const bytes, &descriptor(&signal));
        assert_eq!(drive(operation, &signal), AsyncIoStatus::Error as i32);
        assert_eq!(
            hew_async_io_restore_error(operation),
            AsyncIoStatus::Error as i32
        );
        assert_eq!(
            crate::stream_error::take_last_errno(),
            crate::transport::etimedout_errno()
        );
        hew_async_io_free(operation);
        crate::bytes::hew_bytes_drop(bytes.ptr);
    }
    assert_eq!(crate::transport::hew_tcp_close(handle), 0);
    let mut received = Vec::new();
    peer.read_to_end(&mut received).unwrap();
    assert!(!received.is_empty() && received.len() < payload.len());
    assert!(received.iter().all(|byte| *byte == 0x5a));
}

fn timed_out_for_test() -> IoFailure {
    super::deadline::timed_out("test")
}

/// A write timeout limits the wait for a slow peer, so a write that never
/// waits has none, however long its thread is held up on the way.
#[test]
fn a_write_that_does_not_wait_starts_no_timeout() {
    let _runtime = crate::runtime_test_guard();
    let _reactor = StopReactor::start();
    let (handle, _peer) = crate::transport::tcp_socketpair_conn_for_test();
    assert_eq!(crate::transport::hew_tcp_set_write_timeout(handle, 1), 0);
    let signal = Arc::new(ReadySignal::default());
    // SAFETY: the bytes are static and the operation stays live until freed.
    unsafe {
        let bytes = crate::bytes::hew_bytes_from_static(b"ping".as_ptr(), 4);
        let operation = hew_async_tcp_write(handle, &raw const bytes, &descriptor(&signal));
        assert_eq!(
            hew_async_io_status(operation),
            AsyncIoStatus::Success as i32
        );
        assert!((*operation).native.socket_deadline_ns.lock().is_none());
        hew_async_io_free(operation);
        crate::bytes::hew_bytes_drop(bytes.ptr);
    }
    assert_eq!(crate::transport::hew_tcp_close(handle), 0);
}

/// The peer took bytes in time, but the writer's thread ran late: the timer
/// fires before the writer tries the socket again.
#[test]
fn a_ready_socket_ends_a_write_before_its_late_timer() {
    use std::io::Read;
    let _runtime = crate::runtime_test_guard();
    let _reactor = StopReactor::start();
    let (handle, mut peer) = crate::transport::tcp_socketpair_conn_for_test();
    assert_eq!(
        crate::transport::hew_tcp_set_write_timeout(handle, 60_000),
        0
    );
    let payload = vec![0x5a; 16 * 1024 * 1024];
    let signal = Arc::new(ReadySignal::default());
    let slot = crate::reactor::lookup(handle).unwrap();
    // SAFETY: the bytes stay live until the operation is freed.
    unsafe {
        let bytes = crate::bytes::hew_bytes_from_static(
            payload.as_ptr(),
            u32::try_from(payload.len()).unwrap(),
        );
        let operation = hew_async_tcp_write(handle, &raw const bytes, &descriptor(&signal));
        assert!((*operation).is_pending());
        let mut received = 0;
        let mut chunk = vec![0; 64 * 1024];
        while !crate::reactor::writable(slot.stream().unwrap()) {
            received += peer.read(&mut chunk).unwrap();
        }
        (*operation)
            .native
            .net
            .as_ref()
            .unwrap()
            .clear_ready_for_test();
        (*operation).fire_deadline_for_test(timed_out_for_test);
        assert!((*operation).is_pending());
        // The owner tries again even if no readiness report follows.
        assert!((*operation)
            .native
            .net
            .as_ref()
            .unwrap()
            .is_ready_for_test());
        let reader = std::thread::spawn(move || {
            while received < 16 * 1024 * 1024 {
                received += peer.read(&mut chunk).unwrap();
            }
            peer
        });
        assert_eq!(drive(operation, &signal), AsyncIoStatus::Success as i32);
        drop(reader.join().unwrap());
        hew_async_io_free(operation);
        crate::bytes::hew_bytes_drop(bytes.ptr);
    }
    assert_eq!(crate::transport::hew_tcp_close(handle), 0);
}

/// The caller's later deadline does not stand in for the socket's timeout.
#[test]
fn a_write_under_a_deadline_keeps_its_socket_timeout() {
    use crate::execution_context::{HewExecutionContext, TestExecutionContext};
    let _runtime = crate::runtime_test_guard();
    let _reactor = StopReactor::start();
    let (handle, _peer) = crate::transport::tcp_socketpair_conn_for_test();
    assert_eq!(crate::transport::hew_tcp_set_write_timeout(handle, 100), 0);
    let slot = crate::reactor::lookup(handle).unwrap();
    slot.ensure_nonblocking().unwrap();
    let block = vec![0x5a; 1024 * 1024];
    let mut full = slot.stream().unwrap();
    while std::io::Write::write(&mut full, &block).is_ok() {}
    let _context = TestExecutionContext::install(HewExecutionContext {
        request_deadline: crate::request_deadline::RequestDeadline::from_raw(
            i64::try_from(crate::clock::runtime_now_ns()).unwrap() + 3_600_000_000_000,
        ),
        ..HewExecutionContext::default()
    });
    let signal = Arc::new(ReadySignal::default());
    // SAFETY: the bytes stay live until the operation is freed.
    unsafe {
        let bytes = crate::bytes::hew_bytes_from_static(block.as_ptr(), 1024 * 1024);
        let operation = hew_async_tcp_write(handle, &raw const bytes, &descriptor(&signal));
        assert_eq!(drive(operation, &signal), AsyncIoStatus::Error as i32);
        hew_async_io_free(operation);
        crate::bytes::hew_bytes_drop(bytes.ptr);
    }
    assert_eq!(crate::transport::hew_tcp_close(handle), 0);
}

#[test]
fn ready_bytes_end_a_read_before_its_late_timer() {
    use std::io::Write;
    let _runtime = crate::runtime_test_guard();
    let _reactor = StopReactor::start();
    let (handle, mut peer) = crate::transport::tcp_socketpair_conn_for_test();
    assert_eq!(
        crate::transport::hew_tcp_set_read_timeout(handle, 60_000),
        0
    );
    let slot = crate::reactor::lookup(handle).unwrap();
    // SAFETY: each operation stays live until it is freed.
    unsafe {
        let signal = Arc::new(ReadySignal::default());
        let operation = hew_async_tcp_read(handle, &descriptor(&signal));
        assert!((*operation).is_pending());
        peer.write_all(b"in time").unwrap();
        assert!(crate::reactor::socket_readable(
            slot.stream().unwrap(),
            5_000
        ));
        (*operation).fire_deadline_for_test(timed_out_for_test);
        assert_eq!(drive(operation, &signal), AsyncIoStatus::Success as i32);
        hew_async_io_free(operation);

        let signal = Arc::new(ReadySignal::default());
        let operation = hew_async_tcp_read(handle, &descriptor(&signal));
        assert!((*operation).is_pending());
        (*operation).fire_deadline_for_test(timed_out_for_test);
        assert_eq!(hew_async_io_status(operation), AsyncIoStatus::Error as i32);
        hew_async_io_free(operation);
    }
    assert_eq!(crate::transport::hew_tcp_close(handle), 0);
}

fn assert_waiters_drained() {
    // A readiness callback wakes the owner before removing its waiter count.
    let deadline = Instant::now() + Duration::from_secs(5);
    while crate::reactor::waiter_count() != 0 {
        assert!(Instant::now() < deadline, "reactor retained an I/O waiter");
        std::thread::yield_now();
    }
}

/// Close before or after the readiness notification, before the owner resumes
/// its read. Both close paths report the same error and release the waiter.
#[test]
fn close_while_waiting_completes_the_waiter_with_ecanceled() {
    let _runtime = crate::runtime_test_guard();
    let _reactor = StopReactor::start();
    for ready_before_close in [false, true] {
        let (handle, mut peer) = crate::transport::tcp_socketpair_conn_for_test();
        let signal = Arc::new(ReadySignal::default());
        // SAFETY: the operation is live until freed below.
        unsafe {
            let operation = hew_async_tcp_read(handle, &descriptor(&signal));
            assert_eq!(
                hew_async_io_status(operation),
                AsyncIoStatus::Pending as i32
            );
            if ready_before_close {
                peer.write_all(b"x").unwrap();
                await_ready(&signal);
            }
            assert_eq!(crate::transport::hew_tcp_close(handle), 0);
            await_ready(&signal);
            assert_eq!(drive(operation, &signal), AsyncIoStatus::Error as i32);
            assert_eq!(
                hew_async_io_errno(operation),
                crate::stream_error::CANCELLED_ERRNO
            );
            hew_async_io_free(operation);
        }
        assert_waiters_drained();
    }
}

/// Data already buffered completes the read at submission on the calling
/// thread: no readiness registration and no wake.
#[test]
fn buffered_read_completes_at_submission_without_a_wake() {
    let _runtime = crate::runtime_test_guard();
    let _reactor = StopReactor::start();
    let (handle, mut peer) = crate::transport::tcp_socketpair_conn_for_test();
    peer.write_all(b"ready now").unwrap();
    // Give loopback delivery a moment so the bytes are in the receive buffer.
    let deadline = Instant::now() + Duration::from_secs(5);
    let slot = crate::reactor::lookup(handle).unwrap();
    while slot.stream().unwrap().peek(&mut [0; 1]).unwrap_or(0) == 0 {
        assert!(Instant::now() < deadline, "loopback bytes never arrived");
        std::thread::yield_now();
    }
    drop(slot);
    let signal = Arc::new(ReadySignal::default());
    // SAFETY: the operation is live until take_read frees it.
    let operation = unsafe { hew_async_tcp_read(handle, &descriptor(&signal)) };
    assert_eq!(
        // SAFETY: as above.
        unsafe { hew_async_io_status(operation) },
        AsyncIoStatus::Success as i32
    );
    assert_eq!(crate::reactor::waiter_count(), 0);
    // SAFETY: the result is ready and solely owned here.
    assert_eq!(unsafe { take_read(operation) }, b"ready now");
    assert_eq!(*signal.notifications.lock().unwrap(), 1);
    assert_eq!(crate::transport::hew_tcp_close(handle), 0);
}

/// A readiness report with nothing to read costs one attempt and a re-arm;
/// the operation stays pending and completes when data arrives.
#[test]
fn spurious_readiness_rearms_and_completes_later() {
    let _runtime = crate::runtime_test_guard();
    let _reactor = StopReactor::start();
    let (handle, mut peer) = crate::transport::tcp_socketpair_conn_for_test();
    let signal = Arc::new(ReadySignal::default());
    // SAFETY: the operation is live until take_read frees it.
    let operation = unsafe { hew_async_tcp_read(handle, &descriptor(&signal)) };
    for _ in 0..3 {
        // SAFETY: the creator reference keeps the operation live.
        unsafe { (*operation).signal_ready() };
        assert_eq!(
            // SAFETY: as above.
            unsafe { hew_async_io_status(operation) },
            AsyncIoStatus::Pending as i32
        );
        assert_eq!(crate::reactor::waiter_count(), 1, "the attempt re-armed");
    }
    peer.write_all(b"eventually").unwrap();
    // SAFETY: as above.
    unsafe { drive(operation, &signal) };
    // SAFETY: the result is ready and solely owned here.
    assert_eq!(unsafe { take_read(operation) }, b"eventually");
    assert_eq!(crate::transport::hew_tcp_close(handle), 0);
}

/// One task can wait to read a connection while another writes it.
#[test]
fn a_reader_and_a_writer_share_one_connection() {
    let _runtime = crate::runtime_test_guard();
    let _reactor = StopReactor::start();
    let (handle, mut peer) = crate::transport::tcp_socketpair_conn_for_test();
    let read_signal = Arc::new(ReadySignal::default());
    // SAFETY: the operation is live until take_read frees it.
    let read = unsafe { hew_async_tcp_read(handle, &descriptor(&read_signal)) };
    let write_signal = Arc::new(ReadySignal::default());
    let message = b"from the writer";
    // SAFETY: the bytes stay live until the write is freed.
    unsafe {
        let bytes = crate::bytes::hew_bytes_from_static(
            message.as_ptr(),
            u32::try_from(message.len()).unwrap(),
        );
        let write = hew_async_tcp_write(handle, &raw const bytes, &descriptor(&write_signal));
        assert_eq!(drive(write, &write_signal), AsyncIoStatus::Success as i32);
        hew_async_io_free(write);
        crate::bytes::hew_bytes_drop(bytes.ptr);
    }
    let mut received = [0; 15];
    peer.read_exact(&mut received).unwrap();
    assert_eq!(&received, message);
    peer.write_all(b"to the reader").unwrap();
    // SAFETY: as above.
    unsafe { drive(read, &read_signal) };
    // SAFETY: the result is ready and solely owned here.
    assert_eq!(unsafe { take_read(read) }, b"to the reader");
    assert_eq!(crate::transport::hew_tcp_close(handle), 0);
}

/// Readiness, cancellation and close race on one waiting read. The owner
/// observes the winning outcome and releases every waiter.
#[test]
fn readiness_cancel_and_close_races_leave_no_waiter() {
    let _runtime = crate::runtime_test_guard();
    let _reactor = StopReactor::start();
    for round in 0..200 {
        let (handle, mut peer) = crate::transport::tcp_socketpair_conn_for_test();
        let signal = Arc::new(ReadySignal::default());
        // SAFETY: the operation is live until freed below.
        let operation = unsafe { hew_async_tcp_read(handle, &descriptor(&signal)) };
        let close = round % 2 == 0;
        let barrier = Arc::new(Barrier::new(3));
        let writer = {
            let barrier = Arc::clone(&barrier);
            std::thread::spawn(move || {
                barrier.wait();
                let _ = peer.write_all(b"x");
                peer
            })
        };
        let closer = {
            let barrier = Arc::clone(&barrier);
            std::thread::spawn(move || {
                barrier.wait();
                if close {
                    assert_eq!(crate::transport::hew_tcp_close(handle), 0);
                }
            })
        };
        barrier.wait();
        // SAFETY: this thread holds the creator reference throughout the race.
        let cancelled = round % 3 == 0 && unsafe { hew_async_io_cancel(operation) } == 1;
        let _peer = writer.join().unwrap();
        closer.join().unwrap();
        let expected = if cancelled {
            AsyncIoStatus::Cancelled
        } else if close {
            AsyncIoStatus::Error
        } else {
            AsyncIoStatus::Success
        };
        // SAFETY: the operation remains owned here. take_read also frees it.
        unsafe {
            assert_eq!(drive(operation, &signal), expected as i32, "round {round}");
            if expected == AsyncIoStatus::Success {
                assert_eq!(take_read(operation), b"x");
            } else {
                if expected == AsyncIoStatus::Error {
                    assert_eq!(
                        hew_async_io_errno(operation),
                        crate::stream_error::CANCELLED_ERRNO
                    );
                }
                hew_async_io_free(operation);
            }
        }
        if !close {
            assert_eq!(crate::transport::hew_tcp_close(handle), 0);
        }
        assert_waiters_drained();
    }
}

/// What an offload test thunk's environment holds, laid out like the
/// compiler's: the arguments, then the result.
#[repr(C)]
struct OffloadTestEnv {
    input: *mut HewString,
    probe: *const OffloadProbe,
    result: *mut HewString,
}

#[derive(Default)]
struct OffloadProbe {
    state: Mutex<OffloadCounts>,
    changed: Condvar,
}

#[derive(Default, Clone, Copy, PartialEq, Eq, Debug)]
struct OffloadCounts {
    entered: bool,
    open: bool,
    dns_success: Option<bool>,
    ran: usize,
    arguments_released: usize,
    results_released: usize,
}

impl OffloadProbe {
    fn update(&self, change: impl FnOnce(&mut OffloadCounts)) {
        change(&mut self.state.lock().unwrap());
        self.changed.notify_all();
    }

    fn wait_for(&self, ready: impl Fn(&OffloadCounts) -> bool) -> OffloadCounts {
        let deadline = Instant::now() + Duration::from_secs(5);
        let mut state = self.state.lock().unwrap();
        while !ready(&state) {
            let remaining = deadline.saturating_duration_since(Instant::now());
            assert!(
                !remaining.is_zero(),
                "offload probe never reached {state:?}"
            );
            state = self.changed.wait_timeout(state, remaining).unwrap().0;
        }
        *state
    }
}

#[allow(
    clippy::cast_ptr_alignment,
    reason = "the environment is allocated with OffloadTestEnv's own layout"
)]
unsafe extern "C" fn offload_test_run(env: *mut u8) {
    use crate::parse_error_slot::{
        clear_error, set_error_with_metadata, ErrorMetadata, ErrorSlotKind,
    };
    // SAFETY: the environment owns a probe reference until release.
    let env = unsafe { &mut *env.cast::<OffloadTestEnv>() };
    // SAFETY: as above.
    let probe = unsafe { &*env.probe };
    probe.update(|state| state.entered = true);
    probe.wait_for(|state| state.open);
    // SAFETY: the job owns its input string.
    let input = unsafe { string_as_str(env.input) }.to_string();
    match probe.state.lock().unwrap().dns_success {
        Some(true) => clear_error(ErrorSlotKind::Dns),
        Some(false) => set_error_with_metadata(
            ErrorSlotKind::Dns,
            ErrorMetadata {
                kind: 4,
                errno: 17,
                limit: 0,
            },
            "lookup failed",
        ),
        None => crate::stream_error::set_last_error_with_errno_and_kind(
            format!("offloaded {input}"),
            libc::ENOENT,
            crate::stream_error::IO_ERROR_KIND_NOT_FOUND,
        ),
    }
    env.result = string_from_str(&format!("ran {input}"));
    probe.update(|state| state.ran += 1);
}

#[allow(
    clippy::cast_ptr_alignment,
    reason = "the environment is allocated with OffloadTestEnv's own layout"
)]
unsafe extern "C" fn offload_test_release(env: *mut u8, result: i32) {
    // SAFETY: the runtime passes the environment it owns.
    let env = unsafe { &mut *env.cast::<OffloadTestEnv>() };
    if result != 0 {
        // SAFETY: the result is owned until this release, and the
        // environment's reference keeps the probe until the arguments go.
        unsafe {
            string_release(env.result);
            (*env.probe).update(|state| state.results_released += 1);
        }
        return;
    }
    // SAFETY: submission transfers one strong reference to this environment,
    // and the argument is owned until this release.
    let probe = unsafe {
        string_release(env.input);
        Arc::from_raw(env.probe)
    };
    probe.update(|state| state.arguments_released += 1);
}

#[allow(
    clippy::cast_ptr_alignment,
    reason = "the environment is allocated with OffloadTestEnv's own layout"
)]
fn submit_offload(probe: &Arc<OffloadProbe>, waker: *const HewWaker) -> *const HewAsyncIo {
    let layout = std::alloc::Layout::new::<OffloadTestEnv>();
    // SAFETY: hew_alloc returns storage for this layout; the env owns its input.
    unsafe {
        let env = crate::mem::hew_alloc(layout.size() as u64, layout.align() as u64);
        env.cast::<OffloadTestEnv>().write(OffloadTestEnv {
            input: string_from_str("job"),
            probe: Arc::into_raw(Arc::clone(probe)),
            result: ptr::null_mut(),
        });
        hew_async_offload(
            offload_test_run,
            offload_test_release,
            env,
            layout.size(),
            layout.align(),
            waker,
            1,
        )
    }
}

#[test]
fn offload_result_and_error_slot_reach_the_caller_and_arguments_release_once() {
    let _runtime = crate::runtime_test_guard();
    let probe = Arc::new(OffloadProbe::default());
    probe.update(|state| state.open = true);
    let signal = Arc::new(ReadySignal::default());
    crate::stream_error::set_last_error("caller's stale diagnostic".into());
    let operation = submit_offload(&probe, &descriptor(&signal));
    await_ready(&signal);
    let mut result: *mut HewString = ptr::null_mut();
    // SAFETY: the operation is live; the out slot holds one string pointer.
    unsafe {
        assert_eq!(
            hew_async_io_restore_error(operation),
            AsyncIoStatus::Success as i32
        );
        assert_eq!(
            crate::stream_error::take_last_error_kind(),
            crate::stream_error::IO_ERROR_KIND_NOT_FOUND
        );
        assert_eq!(crate::stream_error::take_last_errno(), libc::ENOENT);
        assert_eq!(
            crate::stream_error::take_last_error().as_deref(),
            Some("offloaded job")
        );
        assert_eq!(
            hew_async_io_take_offload(
                operation,
                (&raw mut result).cast(),
                std::mem::offset_of!(OffloadTestEnv, result),
                std::mem::size_of::<*mut HewString>(),
            ),
            AsyncIoStatus::Success as i32
        );
        assert_eq!(
            hew_async_io_take_offload(operation, ptr::null_mut(), 0, 0),
            AsyncIoStatus::Taken as i32
        );
        hew_async_io_free(operation);
        assert_eq!(string_as_str(result), "ran job");
        string_release(result);
    }
    let counts = probe.wait_for(|state| state.arguments_released == 1);
    assert_eq!((counts.ran, counts.results_released), (1, 0));
}

#[test]
fn offload_restores_only_the_named_slot_on_failure_and_success() {
    use crate::parse_error_slot::{get_error, get_metadata, ErrorMetadata, ErrorSlotKind};
    let _runtime = crate::runtime_test_guard();
    crate::stream_error::set_last_error("missing file".into());
    for success in [false, true] {
        let probe = Arc::new(OffloadProbe::default());
        probe.update(|state| {
            state.open = true;
            state.dns_success = Some(success);
        });
        let signal = Arc::new(ReadySignal::default());
        let operation = submit_offload(&probe, &descriptor(&signal));
        await_ready(&signal);
        // SAFETY: the ready operation is live and released exactly once.
        unsafe {
            assert_eq!(
                hew_async_io_restore_error(operation),
                AsyncIoStatus::Success as i32
            );
            hew_async_io_free(operation);
        }
        if success {
            assert_eq!(get_metadata(ErrorSlotKind::Dns), ErrorMetadata::default());
            assert_eq!(get_error(ErrorSlotKind::Dns), None);
        } else {
            assert_eq!(
                get_metadata(ErrorSlotKind::Dns),
                ErrorMetadata {
                    kind: 4,
                    errno: 17,
                    limit: 0
                }
            );
            assert_eq!(
                get_error(ErrorSlotKind::Dns).as_deref(),
                Some("lookup failed")
            );
        }
    }
    assert_eq!(
        crate::stream_error::take_last_error().as_deref(),
        Some("missing file")
    );
}

#[test]
fn cancelled_running_offload_resumes_at_once_and_the_job_releases_its_result() {
    let _runtime = crate::runtime_test_guard();
    let probe = Arc::new(OffloadProbe::default());
    let signal = Arc::new(ReadySignal::default());
    let operation = submit_offload(&probe, &descriptor(&signal));
    probe.wait_for(|state| state.entered);
    // SAFETY: the creator reference is live until the free below.
    unsafe {
        assert_eq!(hew_async_io_cancel(operation), 1);
        assert_eq!(
            hew_async_io_status(operation),
            AsyncIoStatus::Cancelled as i32
        );
        // Detached cancel: the caller lets go while the call is still running.
        hew_async_io_free(operation);
    }
    assert_eq!(probe.wait_for(|_| true).arguments_released, 0);
    probe.update(|state| state.open = true);
    let counts = probe.wait_for(|state| state.arguments_released == 1);
    assert_eq!((counts.ran, counts.results_released), (1, 1));
    assert_eq!(*signal.notifications.lock().unwrap(), 0);
}

#[test]
fn queued_offload_cancelled_before_it_starts_releases_only_its_arguments() {
    let _runtime = crate::runtime_test_guard();
    let pool = crate::blocking_pool::shared_blocking_pool_opt().unwrap();
    let gate: WorkerGate = Arc::new((Mutex::new(false), Condvar::new()));
    // Even a failed assertion releases workers before the runtime joins them.
    let release_workers = ReleaseWorkers(Arc::clone(&gate));
    let (entered, workers) = std::sync::mpsc::channel::<()>();
    for _ in 0..crate::blocking_pool::HEW_BLOCKING_POOL_MAX {
        let job = Box::into_raw(Box::new((Arc::clone(&gate), entered.clone())));
        assert_eq!(
            // SAFETY: the runtime owns pool and this callback owns its gate box.
            unsafe {
                crate::blocking_pool::hew_blocking_pool_submit(pool, block_worker, job.cast())
            },
            0
        );
    }
    for _ in 0..crate::blocking_pool::HEW_BLOCKING_POOL_MAX {
        workers.recv_timeout(Duration::from_secs(5)).unwrap();
    }
    let probe = Arc::new(OffloadProbe::default());
    probe.update(|state| state.open = true);
    let signal = Arc::new(ReadySignal::default());
    let operation = submit_offload(&probe, &descriptor(&signal));
    // SAFETY: the creator reference is live until the free below.
    unsafe {
        assert_eq!(
            hew_async_io_status(operation),
            AsyncIoStatus::Pending as i32
        );
        assert_eq!(hew_async_io_cancel(operation), 1);
        hew_async_io_free(operation);
    }
    drop(release_workers);
    let counts = probe.wait_for(|state| state.arguments_released == 1);
    assert_eq!((counts.ran, counts.results_released), (0, 0));
    assert_eq!(*signal.notifications.lock().unwrap(), 0);
}

#[test]
fn closed_root_admission_admits_waits_on_held_handles_and_refuses_connects() {
    let _runtime = crate::runtime_test_guard();
    let (handle, mut peer) = crate::transport::tcp_socketpair_conn_for_test();
    crate::shutdown::close_root_admission_for_test();
    let signal = Arc::new(ReadySignal::default());
    // SAFETY: the operation is driven and consumed below.
    let read = unsafe { hew_async_tcp_read(handle, &descriptor(&signal)) };
    // SAFETY: the operation is live.
    let status = unsafe { hew_async_io_status(read) };
    assert_eq!(
        status,
        AsyncIoStatus::Pending as i32,
        "a wait on a held socket stays admitted once root admission closes"
    );
    peer.write_all(b"late").unwrap();
    // SAFETY: the operation is live until take_read frees it.
    unsafe { drive(read, &signal) };
    // SAFETY: completed above and consumed once.
    assert_eq!(unsafe { take_read(read) }, b"late");

    let refused = Arc::new(ReadySignal::default());
    let address = string_from_str("127.0.0.1:9");
    // SAFETY: the address is a live managed string borrowed for the call.
    let connect = unsafe { hew_async_tcp_connect(address, &descriptor(&refused)) };
    // SAFETY: the managed string and operation are owned here.
    unsafe {
        string_release(address);
        assert_eq!(hew_async_io_status(connect), AsyncIoStatus::Error as i32);
        assert_eq!(
            hew_async_io_errno(connect),
            crate::stream_error::CANCELLED_ERRNO
        );
        hew_async_io_free(connect);
    }
    assert_eq!(crate::transport::hew_tcp_close(handle), 0);
}

#[test]
fn a_process_root_wait_is_not_the_programs_actor_work() {
    let _runtime = crate::runtime_test_guard();
    let _reactor = StopReactor::start();
    let (handle, _peer) = crate::transport::tcp_socketpair_conn_for_test();
    let signal = Arc::new(ReadySignal::default());
    // SAFETY: nothing is sent; the operation is freed below.
    let drained = unsafe { hew_async_tcp_read(handle, &descriptor(&signal)) };
    assert!(
        !crate::reactor::drain_is_idle(),
        "a task's parked wait is work"
    );
    // SAFETY: the creator reference is consumed once.
    unsafe { hew_async_io_free(drained) };
    assert!(crate::reactor::drain_is_idle());

    // SAFETY: nothing is sent; the operation is freed below.
    let root = crate::coro_root::as_process_root_for_test(|| unsafe {
        hew_async_tcp_read(handle, &descriptor(&signal))
    });
    // SAFETY: the operation is live.
    let status = unsafe { hew_async_io_status(root) };
    assert_eq!(status, AsyncIoStatus::Pending as i32);
    assert!(
        crate::reactor::drain_is_idle(),
        "the process root's parked wait is its own"
    );
    assert!(
        crate::reactor::has_waiters(),
        "the host can still wake the process root"
    );
    // SAFETY: the creator reference is consumed once.
    unsafe { hew_async_io_free(root) };
    assert!(!crate::reactor::has_waiters());
    assert_eq!(crate::transport::hew_tcp_close(handle), 0);
}

#[test]
fn shutdown_ends_the_process_roots_parked_accept() {
    let _runtime = crate::runtime_test_guard();
    let _reactor = StopReactor::start();
    let listener = std::net::TcpListener::bind("127.0.0.1:0").unwrap();
    let handle = crate::reactor::register(crate::reactor::IoObject::TcpListener(
        crate::reactor::Listener::new(listener),
    ));
    let signal = Arc::new(ReadySignal::default());
    // SAFETY: the listener and descriptor stay live until the operation is freed.
    let operation = crate::coro_root::as_process_root_for_test(|| unsafe {
        hew_async_tcp_accept(handle, &descriptor(&signal))
    });
    assert_eq!(
        // SAFETY: this test owns the creator reference throughout the sweep.
        unsafe { hew_async_io_status(operation) },
        AsyncIoStatus::Pending as i32
    );
    crate::reactor::close_listener_admission();
    assert_eq!(*signal.notifications.lock().unwrap(), 1);
    // SAFETY: release the operation after observing its outcome.
    unsafe {
        assert_refused_by_shutdown(operation);
        hew_async_io_free(operation);
    }
    assert_eq!(crate::transport::hew_tcp_close(handle), 0);
}

unsafe fn start_file_stream_read(
    stream: *mut crate::stream::HewStream,
    signal: &Arc<ReadySignal>,
) -> *const HewAsyncIo {
    // SAFETY: the caller keeps the stream live through the operation's drain.
    unsafe {
        match (*stream).native_read() {
            #[cfg(unix)]
            Some(crate::stream::NativeRead::WatchedFile(handle)) => {
                start_watched_stream_read(handle, stream, &descriptor(signal), None)
            }
            _ => start_stream_read(stream, &descriptor(signal), None),
        }
    }
}

/// The chunk a finished receive took, once its producer has left the stream.
unsafe fn take_chunk(operation: *const HewAsyncIo, signal: &Arc<ReadySignal>) -> Vec<u8> {
    // SAFETY: the caller owns this live operation.
    unsafe {
        assert_eq!(drive(operation, signal), AsyncIoStatus::Success as i32);
        let (status, content) = take_managed_stream_item(operation);
        assert_eq!(status, 1);
        let chunk = content.expect("a chunk").to_vec();
        drain(operation, signal);
        hew_async_io_free(operation);
        chunk
    }
}

/// Wait until no producer holds the operation's loan.
unsafe fn drain(operation: *const HewAsyncIo, signal: &Arc<ReadySignal>) {
    let deadline = Instant::now() + Duration::from_secs(10);
    let mut seen = *signal.notifications.lock().unwrap();
    // SAFETY: the caller owns this live operation.
    while unsafe { hew_async_io_cleanup_status(operation, &descriptor(signal)) } == 0 {
        let remaining = deadline.saturating_duration_since(Instant::now());
        assert!(!remaining.is_zero(), "the producer never left");
        let guard = signal.notifications.lock().unwrap();
        seen = *signal
            .ready
            .wait_timeout_while(guard, remaining, |count| *count == seen)
            .unwrap()
            .0;
    }
}

#[cfg(windows)]
#[test]
fn cancelling_a_file_resource_read_releases_its_pipe_loan() {
    let _runtime = crate::runtime_test_guard();
    let (reader, mut writer) = pipe_ends();
    let resource = crate::file_resources::HewReadFile::new(reader);
    let signal = Arc::new(ReadySignal::default());
    // SAFETY: the read holds its resource until its producer has drained.
    unsafe {
        let operation = file::hew_async_file_read(&raw const resource, &descriptor(&signal));
        let deadline = Instant::now() + Duration::from_secs(10);
        while !(*operation).file_cancel.is_registered() {
            assert!(Instant::now() < deadline, "pipe read was never registered");
            std::thread::yield_now();
        }
        assert_eq!(hew_async_io_cancel(operation), 1);
        drain(operation, &signal);
        hew_async_io_free(operation);
    }
    writer.write_all(b"still open").unwrap();
    drop(writer);
    assert_eq!(resource.read_remaining().unwrap(), b"still open");
}

#[cfg(windows)]
#[test]
fn cancelling_file_cancellation_before_register_file_rejects_without_reading() {
    let (reader, _writer) = pipe_ends();
    let cancel = file::FileCancellation::default();
    let caller = library::SocketCancellation::default();
    assert!(!cancel.cancel());
    assert!(cancel.is_cancelled());
    let err = cancel
        .register_file(&reader, &caller)
        .err()
        .expect("register_file after cancel must fail with Interrupted");
    assert_eq!(err.kind(), std::io::ErrorKind::Interrupted);
    assert!(!cancel.is_registered());
}

/// The two ends of a new pipe.
fn pipe_ends() -> (std::fs::File, std::fs::File) {
    #[cfg(unix)]
    use std::os::fd::OwnedFd as Owned;
    #[cfg(windows)]
    use std::os::windows::io::OwnedHandle as Owned;

    let (reader, writer) = std::io::pipe().unwrap();
    (Owned::from(reader).into(), Owned::from(writer).into())
}

/// The two ends of a new pipe that a path names.
#[cfg(unix)]
fn fifo_ends() -> (std::fs::File, std::fs::File) {
    let directory = tempfile::tempdir().unwrap();
    let path = directory.path().join("fifo");
    let name = std::ffi::CString::new(path.to_str().unwrap()).unwrap();
    // SAFETY: the name is a live C string.
    assert_eq!(unsafe { libc::mkfifo(name.as_ptr(), 0o600) }, 0);
    let mut options = std::fs::OpenOptions::new();
    let _open = options.read(true).write(true).open(&path).unwrap();
    let reader = std::fs::File::open(&path).unwrap();
    (reader, options.read(false).open(&path).unwrap())
}

/// A file reader can abandon a wait. Requests leave existing and later
/// reads pending until the pipe produces bytes or its writer closes.
#[test]
fn a_file_stream_over_a_pipe_parks_its_reader() {
    parks_its_reader(pipe_ends());
    #[cfg(unix)]
    parks_its_reader(fifo_ends());
}

fn parks_its_reader((reader, mut writer): (std::fs::File, std::fs::File)) {
    let _runtime = crate::runtime_test_guard();
    let _reactor = StopReactor::start();
    let stream = crate::stream::file_stream(reader, 16);
    let signal = Arc::new(ReadySignal::default());
    // SAFETY: each operation is drained and freed before the stream closes.
    unsafe {
        let abandoned = start_file_stream_read(stream, &signal);
        assert_eq!(
            hew_async_io_status(abandoned),
            AsyncIoStatus::Pending as i32
        );
        assert_eq!(hew_async_io_cancel(abandoned), 1);
        drain(abandoned, &signal);
        hew_async_io_free(abandoned);

        writer.write_all(&[7; 20]).unwrap();
        let first = start_file_stream_read(stream, &signal);
        assert_eq!(take_chunk(first, &signal), [7; 16]);
        let buffered = start_file_stream_read(stream, &signal);
        assert_eq!(take_chunk(buffered, &signal), [7; 4]);

        let parked = start_file_stream_read(stream, &signal);
        assert_eq!(hew_async_io_status(parked), AsyncIoStatus::Pending as i32);
        crate::program_end::request(crate::program_end::Origin::Program, None);
        assert_eq!(hew_async_io_status(parked), AsyncIoStatus::Pending as i32);
        writer.write_all(b"same").unwrap();
        assert_eq!(take_chunk(parked, &signal), b"same");

        let later = start_file_stream_read(stream, &signal);
        assert_eq!(hew_async_io_status(later), AsyncIoStatus::Pending as i32);
        writer.write_all(b"same").unwrap();
        assert_eq!(take_chunk(later, &signal), b"same");

        let last = start_file_stream_read(stream, &signal);
        assert_eq!(hew_async_io_status(last), AsyncIoStatus::Pending as i32);
        drop(writer);
        assert_eq!(drive(last, &signal), AsyncIoStatus::Success as i32);
        assert_eq!(take_managed_stream_item(last).0, 2, "the stream ends");
        drain(last, &signal);
        hew_async_io_free(last);
        crate::stream::hew_stream_close(stream);
    }
}

#[cfg(unix)]
#[test]
fn fifo_open_writers_finish_after_close_or_release_on_caller_cancellation() {
    let _runtime = crate::runtime_test_guard();
    let directory = tempfile::tempdir().unwrap();
    let path = directory.path().join("writer-first");
    let name = std::ffi::CString::new(path.to_str().unwrap()).unwrap();
    // SAFETY: name lends a live, terminated file name.
    assert_eq!(unsafe { libc::mkfifo(name.as_ptr(), 0o600) }, 0);
    let signal = Arc::new(ReadySignal::default());
    let source_path = string_from_str(path.to_str().unwrap());
    // SAFETY: starts copy their input, and this test owns the operations,
    // their output slots, and each successfully transferred descriptor.
    unsafe {
        use std::os::unix::fs::PermissionsExt as _;
        let wait_for_reader = |operation: *const HewAsyncIo| {
            let deadline = Instant::now() + Duration::from_secs(10);
            let cancel = (*operation).native.socket_cancel.as_ref().unwrap();
            while !cancel.has_interrupt() {
                assert!(
                    Instant::now() < deadline,
                    "writer never reached its FIFO rendezvous"
                );
                std::thread::yield_now();
            }
        };
        // A writer may have no read permission on its FIFO. Cancellation
        // does not need to manufacture an endpoint in the opposite direction.
        std::fs::set_permissions(&path, std::fs::Permissions::from_mode(0o200)).unwrap();
        let cancelled = open::hew_async_file_open_write(source_path, &descriptor(&signal));
        assert_eq!(
            hew_async_io_status(cancelled),
            AsyncIoStatus::Pending as i32
        );
        wait_for_reader(cancelled);
        assert_eq!(hew_async_io_cancel(cancelled), 1);
        drain(cancelled, &signal);
        hew_async_io_free(cancelled);
        let replaced = open::hew_async_file_open_write(source_path, &descriptor(&signal));
        wait_for_reader(replaced);
        let regular = directory.path().join("replacement");
        std::fs::write(&regular, b"unchanged").unwrap();
        std::fs::rename(regular, &path).unwrap();
        assert_eq!(drive(replaced, &signal), AsyncIoStatus::Error as i32);
        hew_async_io_free(replaced);
        assert_eq!(std::fs::read(&path).unwrap(), b"unchanged");
        std::fs::remove_file(&path).unwrap();
        assert_eq!(libc::mkfifo(name.as_ptr(), 0o600), 0);
        let write = open::hew_async_file_open_write(source_path, &descriptor(&signal));
        assert_eq!(hew_async_io_status(write), AsyncIoStatus::Pending as i32);
        wait_for_reader(write);
        crate::program_end::request(crate::program_end::Origin::Program, None);
        let read = open::hew_async_file_open_read(source_path, &descriptor(&signal));
        string_release(source_path);
        let mut reader = ptr::null_mut();
        let mut writer = ptr::null_mut();
        assert_eq!(drive(read, &signal), AsyncIoStatus::Success as i32);
        assert_eq!(drive(write, &signal), AsyncIoStatus::Success as i32);
        assert_eq!(open::hew_async_take_read_file(read, &raw mut reader), 1);
        assert_eq!(open::hew_async_take_write_file(write, &raw mut writer), 1);
        hew_async_io_free(read);
        hew_async_io_free(write);
        (*writer).write(b"complete").unwrap();
        crate::file_resources::hew_file_write_close(writer);
        assert_eq!((*reader).read_remaining().unwrap(), b"complete");
        crate::file_resources::hew_file_read_close(reader);
    }
}

#[cfg(unix)]
#[test]
fn an_empty_fifo_writer_is_a_real_eof_for_a_reader_opened_first() {
    let _runtime = crate::runtime_test_guard();
    let directory = tempfile::tempdir().unwrap();
    let path = directory.path().join("reader-first");
    let name = std::ffi::CString::new(path.to_str().unwrap()).unwrap();
    // SAFETY: name is a live, terminated file name.
    assert_eq!(unsafe { libc::mkfifo(name.as_ptr(), 0o600) }, 0);
    let signal = Arc::new(ReadySignal::default());
    let source_path = string_from_str(path.to_str().unwrap());
    // SAFETY: each operation retains its waker and the test holds the file
    // through the last read. Successful acquisitions transfer one handle each.
    unsafe {
        #[cfg(target_vendor = "apple")]
        {
            // A Darwin FIFO read open rendezvous with no writer can be
            // cancelled before any peer opens. The next acquisition still works.
            let abandoned = open::hew_async_file_open_read(source_path, &descriptor(&signal));
            let deadline = Instant::now() + Duration::from_secs(10);
            while !(*abandoned)
                .native
                .socket_cancel
                .as_ref()
                .unwrap()
                .has_interrupt()
            {
                assert!(Instant::now() < deadline);
                std::thread::yield_now();
            }
            assert_eq!(hew_async_io_cancel(abandoned), 1);
            drain(abandoned, &signal);
            hew_async_io_free(abandoned);
        }
        let read = open::hew_async_file_open_read(source_path, &descriptor(&signal));
        let write = open::hew_async_file_open_write(source_path, &descriptor(&signal));
        string_release(source_path);
        let mut reader = ptr::null_mut();
        let mut writer = ptr::null_mut();
        assert_eq!(drive(read, &signal), AsyncIoStatus::Success as i32);
        assert_eq!(drive(write, &signal), AsyncIoStatus::Success as i32);
        assert_eq!(open::hew_async_take_read_file(read, &raw mut reader), 1);
        assert_eq!(open::hew_async_take_write_file(write, &raw mut writer), 1);
        hew_async_io_free(read);
        hew_async_io_free(write);
        let contents = file::hew_async_file_read(reader, &descriptor(&signal));
        crate::program_end::request(crate::program_end::Origin::Program, None);
        assert_eq!(hew_async_io_status(contents), AsyncIoStatus::Pending as i32);
        crate::file_resources::hew_file_write_close(writer);
        assert_eq!(drive(contents, &signal), AsyncIoStatus::Success as i32);
        drain(contents, &signal);
        assert!(take_read(contents).is_empty());
        crate::file_resources::hew_file_read_close(reader);
    }
}

#[test]
fn transport_deadline_is_distinct_from_eof_and_managed_faults() {
    // SAFETY: each operation retains its creator through the take and has no waker.
    unsafe {
        for (result, expected) in [
            (Ok(IoValue::ManagedStreamItem(None)), 2),
            (Err(IoFailure::managed(hew_cabi::managed::HEAP_EXCEEDED)), 3),
            (Err(deadline::timed_out("stream read")), 4),
        ] {
            let operation = HewAsyncIo::new(ptr::null());
            operation.complete(result);
            let request = Arc::as_ptr(&operation);
            assert_eq!(take_managed_stream_item(request).0, expected);
            if expected == 4 {
                assert_eq!(
                    hew_async_io_error_kind(request),
                    crate::stream_error::IO_ERROR_KIND_TIMED_OUT
                );
            }
        }
    }
}

#[cfg(unix)]
#[test]
fn expired_pipe_read_times_out_when_empty_and_delivers_when_ready() {
    use std::io::Write;
    use std::os::fd::FromRawFd;

    struct ContextGuard(*mut crate::execution_context::HewExecutionContext);
    impl Drop for ContextGuard {
        fn drop(&mut self) {
            let _ = crate::execution_context::set_current_context(self.0);
        }
    }

    let _runtime = crate::runtime_test_guard();
    let signal = Arc::new(ReadySignal::default());

    let mut fds: [libc::c_int; 2] = [0; 2];
    // SAFETY: `fds` points to two writable file descriptor slots.
    assert_eq!(unsafe { libc::pipe(fds.as_mut_ptr()) }, 0);
    // SAFETY: both descriptors were freshly created by `pipe(2)`.
    let (read_end, mut write_end) = unsafe {
        (
            std::fs::File::from_raw_fd(fds[0]),
            std::fs::File::from_raw_fd(fds[1]),
        )
    };
    let stream = crate::stream::file_stream(read_end, 4096);
    // Install an already-expired request deadline on this thread.
    let mut exec_ctx = crate::execution_context::HewExecutionContext {
        request_deadline: crate::request_deadline::RequestDeadline::from_raw(0),
        ..Default::default()
    };
    let _guard = ContextGuard(crate::execution_context::set_current_context(
        &raw mut exec_ctx,
    ));

    // A pipe is read through its reactor watch, except on Apple targets,
    // where kqueue misses a FIFO's end and the read waits on the pool.
    // SAFETY: `stream` and `signal` live through each operation.
    let start_read = || unsafe {
        match (*stream).native_read() {
            Some(crate::stream::NativeRead::WatchedFile(handle)) => {
                net::start_watched_stream_read(handle, stream, &descriptor(&signal), None)
            }
            None => start_stream_read(stream, &descriptor(&signal), None),
            Some(other) => panic!("unexpected pipe read path {other:?}"),
        }
    };

    // 1. Empty pipe with an expired deadline must time out immediately (no deadlock).
    // SAFETY: `stream` and `signal` live through drain and free.
    unsafe {
        let empty_op = start_read();
        assert_eq!(hew_async_io_status(empty_op), AsyncIoStatus::Error as i32);
        assert_eq!(
            hew_async_io_error_kind(empty_op),
            crate::stream_error::IO_ERROR_KIND_TIMED_OUT
        );
        drain(empty_op, &signal);
        hew_async_io_free(empty_op);

        // 2. Ready pipe with queued bytes must deliver its bytes despite expiry.
        write_end.write_all(b"fifo-ok").expect("write pipe");
        let ready_op = start_read();
        // Poll immediately via `take_managed_stream_item` while pool job may still be in flight.
        let mut delivered = None;
        let limit = Instant::now() + Duration::from_secs(5);
        while Instant::now() < limit {
            let (status, payload) = take_managed_stream_item(ready_op);
            if status != 0 {
                assert_eq!(
                    status, 1,
                    "ready pipe bytes must not be replaced by timeout"
                );
                delivered = payload;
                break;
            }
            std::thread::yield_now();
        }
        let bytes = delivered.expect("ready pipe bytes must arrive");
        assert_eq!(&bytes[..], b"fifo-ok");
        drain(ready_op, &signal);
        hew_async_io_free(ready_op);
        crate::stream::hew_stream_close(stream);
    }
    drop(write_end);
}

#[test]
fn ambient_expiry_prevents_offload_and_library_submission() {
    use crate::execution_context::{HewExecutionContext, TestExecutionContext};
    let _runtime = crate::runtime_test_guard();
    let _context = TestExecutionContext::install(HewExecutionContext {
        request_deadline: crate::request_deadline::RequestDeadline::from_raw(0),
        ..HewExecutionContext::default()
    });
    let probe = Arc::new(OffloadProbe::default());
    probe.update(|state| state.open = true);
    let mut submissions = 0;
    // SAFETY: the caller owns and releases both operations and lends null wakers.
    unsafe {
        let library =
            library::start_operation(ptr::null(), library::OperationKind::Socket, |job| {
                submissions += 1;
                job.complete(());
            });
        let offload = submit_offload(&probe, ptr::null());
        for operation in [library, offload] {
            assert_eq!(
                hew_async_io_restore_error(operation),
                AsyncIoStatus::Error as i32
            );
            assert!(!crate::stream_error::hew_stream_last_offload_started());
            let kind = hew_async_io_error_kind(operation);
            hew_async_io_free(operation);
            assert_eq!(kind, crate::stream_error::IO_ERROR_KIND_TIMED_OUT);
        }
    }
    assert_eq!(submissions, 0);
    let counts = *probe.state.lock().unwrap();
    assert_eq!(counts.ran, 0);
    assert_eq!(counts.arguments_released, 1);
    assert_eq!(counts.results_released, 0);
}

#[test]
fn expired_response_receipt_reports_timeout_before_timer_dispatch() {
    use crate::deterministic::{hew_simtime_disable, hew_simtime_enable, hew_simtime_set_ms};
    use crate::execution_context::{HewExecutionContext, TestExecutionContext};
    let _runtime = crate::runtime_test_guard();
    hew_simtime_enable(100);
    let _context = TestExecutionContext::install(HewExecutionContext {
        request_deadline: RequestDeadline::from_raw(10_100_000_000),
        ..HewExecutionContext::default()
    });
    // SAFETY: no wake descriptor is borrowed and the test owns the operation until free.
    unsafe {
        let operation =
            library::start_operation::<()>(ptr::null(), library::OperationKind::Socket, |job| {
                let receipt = Arc::new(Mutex::new(Some(job.clone())));
                let waiting = Arc::downgrade(&receipt);
                hew_simtime_set_ms(10_101);
                job.on_interrupt(move |_| {
                    if let Some(receipt) = waiting.upgrade() {
                        receipt.lock().unwrap().take();
                    }
                });
                assert!(receipt.lock().unwrap().is_none());
            });
        hew_simtime_disable();
        assert_eq!(
            hew_async_io_error_kind(operation),
            crate::stream_error::IO_ERROR_KIND_TIMED_OUT
        );
        hew_async_io_free(operation);
    }
}

#[test]
fn ambient_expiry_does_not_rewrite_a_completed_transfer() {
    use crate::deterministic::{hew_simtime_disable, hew_simtime_enable, hew_simtime_set_ms};
    use crate::execution_context::{HewExecutionContext, TestExecutionContext};
    let _runtime = crate::runtime_test_guard();
    hew_simtime_enable(100);
    let context = TestExecutionContext::install(HewExecutionContext {
        request_deadline: RequestDeadline::from_raw(150_000_000),
        ..HewExecutionContext::default()
    });
    // SAFETY: these manually driven operations have no wake descriptor.
    unsafe {
        let early = HewAsyncIo::new(ptr::null());
        let late = HewAsyncIo::new(ptr::null());
        let accept = HewAsyncIo::new(ptr::null());
        drop(context);
        early.complete(Ok(IoValue::Count(1)));
        hew_simtime_set_ms(150);
        late.complete(Ok(IoValue::Count(2)));
        let (handle, _peer) = crate::transport::tcp_socketpair_conn_for_test();
        accept.complete(Ok(IoValue::Connection(AcceptedConnection(handle))));
        let mut result = -1;
        assert_eq!(
            hew_async_io_take_handle(Arc::as_ptr(&accept), &raw mut result),
            AsyncIoStatus::Success as i32
        );
        assert_eq!(result, i64::from(handle));
        crate::transport::tcp_close_orphan_conn(handle);
        early.complete(Err(IoFailure::timed_out()));
        let mut count = 0;
        assert_eq!(
            hew_async_io_take_count(Arc::as_ptr(&early), &raw mut count),
            AsyncIoStatus::Success as i32
        );
        assert_eq!(count, 1);
        assert_eq!(
            hew_async_io_take_count(Arc::as_ptr(&late), &raw mut count),
            AsyncIoStatus::Success as i32
        );
        assert_eq!(count, 2);
    }
    hew_simtime_disable();
}

#[test]
fn ambient_offload_expiry_reports_started_only_after_worker_claim() {
    let _runtime = crate::runtime_test_guard();
    let probe = Arc::new(OffloadProbe::default());
    let signal = Arc::new(ReadySignal::default());
    let job = submit_offload(&probe, &descriptor(&signal));
    probe.wait_for(|state| state.entered);
    // SAFETY: the creator keeps the operation through publication and release.
    let started = unsafe {
        (*job).complete(Err(IoFailure::timed_out()));
        hew_async_io_restore_error(job);
        hew_async_io_free(job);
        crate::stream_error::hew_stream_last_offload_started()
    };
    probe.update(|state| state.open = true);
    let counts = probe.wait_for(|state| state.arguments_released == 1);
    assert!(started);
    assert_eq!((counts.ran, counts.results_released), (1, 1));
    assert!(!crate::stream_error::hew_stream_last_offload_started());
}

#[cfg(unix)]
#[test]
fn ambient_tcp_timeout_reports_exactly_the_prefix_received_by_the_peer() {
    use crate::execution_context::{HewExecutionContext, TestExecutionContext};
    let _runtime = crate::runtime_test_guard();
    let _reactor = StopReactor::start();
    let (handle, mut peer) = crate::transport::tcp_socketpair_conn_for_test();
    let signal = Arc::new(ReadySignal::default());
    let payload = vec![0xa5; 16 * 1024 * 1024];
    let _context = TestExecutionContext::install(HewExecutionContext {
        request_deadline: RequestDeadline::after(3_600_000_000_000),
        ..HewExecutionContext::default()
    });
    // SAFETY: the test owns the request and keeps the byte loan live until free.
    let committed = unsafe {
        let bytes = crate::bytes::hew_bytes_from_static(
            payload.as_ptr(),
            u32::try_from(payload.len()).unwrap(),
        );
        let write = hew_async_tcp_write(handle, &raw const bytes, &descriptor(&signal));
        assert_eq!(hew_async_io_status(write), AsyncIoStatus::Pending as i32);
        // Advance only this operation's timer, leaving the shared wheel alone.
        Arc::increment_strong_count(write);
        let operation = Arc::from_raw(write);
        operation.fire_cap_for_test();
        // The reactor can still be advancing the write that has just expired.
        // It holds the action and asks for the state, so reading the result
        // must not ask for the action.
        let advancing = operation.native.net.as_ref().unwrap().lock_action();
        assert_eq!(
            hew_async_io_restore_error(write),
            AsyncIoStatus::Error as i32
        );
        let count = crate::stream_error::hew_stream_last_write_committed();
        assert_eq!(write_failure(write), WriteFailure::TimedOut(count));
        drop(advancing);
        drop(operation);
        assert_eq!(
            crate::stream_error::take_last_error_kind(),
            crate::stream_error::IO_ERROR_KIND_TIMED_OUT
        );
        hew_async_io_free(write);
        crate::bytes::hew_bytes_drop(bytes.ptr);
        count
    };
    assert_eq!(crate::transport::hew_tcp_close(handle), 0);
    let mut received = Vec::new();
    peer.read_to_end(&mut received).unwrap();
    assert!(!received.is_empty() && received.len() < payload.len());
    assert_eq!(committed, i64::try_from(received.len()).unwrap());
    assert_eq!(received, &payload[..received.len()]);
}

#[cfg(unix)]
#[test]
fn ambient_empty_tcp_write_respects_immediate_expiry() {
    use crate::execution_context::{HewExecutionContext, TestExecutionContext};
    let _runtime = crate::runtime_test_guard();
    let _reactor = StopReactor::start();
    let (handle, _peer) = crate::transport::tcp_socketpair_conn_for_test();
    let signal = Arc::new(ReadySignal::default());
    let _context = TestExecutionContext::install(HewExecutionContext {
        request_deadline: RequestDeadline::after(0),
        ..HewExecutionContext::default()
    });
    // SAFETY: the test owns the empty bytes triple and operation until free.
    unsafe {
        let bytes = crate::bytes::hew_bytes_from_static(std::ptr::NonNull::dangling().as_ptr(), 0);
        let write = hew_async_tcp_write(handle, &raw const bytes, &descriptor(&signal));
        assert_eq!(
            hew_async_io_restore_error(write),
            AsyncIoStatus::Error as i32
        );
        assert_eq!(write_failure(write), WriteFailure::TimedOut(0));
        assert_eq!(
            crate::stream_error::take_last_error_kind(),
            crate::stream_error::IO_ERROR_KIND_TIMED_OUT
        );
        hew_async_io_free(write);

        let stream_write = start_tcp_stream_write(
            handle,
            super::content::Content::unbounded(Vec::new()),
            &descriptor(&signal),
        );
        assert_eq!(
            hew_async_io_restore_error(stream_write),
            AsyncIoStatus::Error as i32
        );
        assert_eq!(write_failure(stream_write), WriteFailure::TimedOut(0));
        hew_async_io_free(stream_write);
    }
    assert_eq!(crate::transport::hew_tcp_close(handle), 0);
}

#[test]
fn ambient_socket_cancellation_distinguishes_timeout_from_cancel() {
    let listener = std::net::TcpListener::bind("127.0.0.1:0").unwrap();
    let addr = listener.local_addr().unwrap();
    let client = std::net::TcpStream::connect(addr).unwrap();
    let _server = listener.accept().unwrap();

    let timed_out = library::SocketCancellation::with_cap(RequestDeadline::after(0));
    assert!(timed_out.is_timed_out());
    assert!(timed_out.is_cancelled());
    let err = timed_out
        .bind(&client)
        .expect_err("expired bind must fail with TimedOut");
    assert_eq!(err.kind(), std::io::ErrorKind::TimedOut);
}

#[test]
fn tcp_timeouts_are_shared_across_duplicated_handles_without_drift() {
    let listener = std::net::TcpListener::bind("127.0.0.1:0").unwrap();
    let addr = listener.local_addr().unwrap();
    let client = std::net::TcpStream::connect(addr).unwrap();
    let (server, _) = listener.accept().unwrap();
    let h1 = crate::transport::tcp_register_owned_stream(server);

    let s1 = crate::reactor::lookup(h1).expect("primary slot");
    assert_eq!(s1.timeout(crate::reactor::Direction::Read), None);
    assert_eq!(s1.timeout(crate::reactor::Direction::Write), None);

    assert_eq!(crate::transport::hew_tcp_set_read_timeout(h1, 125), 0);
    assert_eq!(crate::transport::hew_tcp_set_write_timeout(h1, 250), 0);
    assert_eq!(
        s1.timeout(crate::reactor::Direction::Read),
        Some(Duration::from_millis(125))
    );
    assert_eq!(
        s1.timeout(crate::reactor::Direction::Write),
        Some(Duration::from_millis(250))
    );

    let crate::transport::CloneOutcome::Cloned(cloned_stream, shared_timeouts) =
        crate::transport::tcp_clone_stream_outcome(h1)
    else {
        panic!("expected cloned stream");
    };
    let h2 =
        crate::transport::tcp_register_owned_stream_with_timeouts(cloned_stream, shared_timeouts);
    let s2 = crate::reactor::lookup(h2).expect("duplicated slot");
    assert_eq!(
        s2.timeout(crate::reactor::Direction::Read),
        Some(Duration::from_millis(125))
    );
    assert_eq!(
        s2.timeout(crate::reactor::Direction::Write),
        Some(Duration::from_millis(250))
    );

    // Updating through one duplicated handle is immediately visible through the
    // other because both slots share one SocketTimeouts authority.
    assert_eq!(crate::transport::hew_tcp_set_read_timeout(h2, 75), 0);
    assert_eq!(crate::transport::hew_tcp_set_write_timeout(h1, -1), 0);
    assert_eq!(
        s1.timeout(crate::reactor::Direction::Read),
        Some(Duration::from_millis(75))
    );
    assert_eq!(s2.timeout(crate::reactor::Direction::Write), None);

    assert_eq!(crate::transport::hew_tcp_close(h2), 0);
    assert_eq!(crate::transport::hew_tcp_close(h1), 0);
    drop(client);
}
