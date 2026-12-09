//! Delivery, abandonment and backpressure of streamed response bodies.
use super::{
    hew_stream_operation_release_begin, hew_stream_write_poll_native, start_underlying,
    HewNativeStream, HewSink,
};
use crate::program_end::{request, Origin};
use crate::wake::blocking::Readiness;
use crate::wake::OwnedWaker;
use hew_cabi::managed::HewManagedValueDescriptor;
use hew_cabi::vec::HewValueLayout;
static METADATA: HewManagedValueDescriptor = HewManagedValueDescriptor {
    slot_bytes: 8,
    visit: None,
};

static I64: HewValueLayout = HewValueLayout {
    size: 8,
    align: 8,
    ownership_kind: hew_cabi::value::HewTypeOwnershipKind::Plain,
    clone_fn: None,
    drop_fn: None,
    release_start: None,
    code_owner: std::ptr::null(),
    managed: &raw const METADATA,
};

/// Begin a send of `value` into `sink`. All three outlive the operation.
fn send(sink: *mut HewSink, waker: &OwnedWaker, value: &mut i64) -> *mut HewNativeStream {
    // SAFETY: the sink, the waker and the value outlive the operation.
    unsafe {
        start_underlying(
            sink,
            waker.descriptor(),
            std::ptr::from_mut(value).cast(),
            &raw const I64,
            std::ptr::null(),
            true,
        )
    }
    .expect("an unbounded account takes the send")
}

fn release(operation: *mut HewNativeStream) {
    // SAFETY: the test transfers its quiescent operation.
    unsafe {
        crate::release_walker::hew_release_sync(hew_stream_operation_release_begin(operation));
    }
}

/// What a library reads from its sink now.
fn read(
    reader: &crate::stream::library::ContentReader,
) -> std::task::Poll<Option<Result<Vec<u8>, ()>>> {
    let mut context = std::task::Context::from_waker(std::task::Waker::noop());
    reader
        .poll_next(&mut context)
        .map(|item| item.map(|item| item.map_err(|_| ())))
}

fn item(value: i64) -> std::task::Poll<Option<Result<Vec<u8>, ()>>> {
    std::task::Poll::Ready(Some(Ok(value.to_ne_bytes().to_vec())))
}

const END: std::task::Poll<Option<Result<Vec<u8>, ()>>> = std::task::Poll::Ready(None);
const UNFINISHED: std::task::Poll<Option<Result<Vec<u8>, ()>>> =
    std::task::Poll::Ready(Some(Err(())));

/// Poll a send of `value`, act while it waits if it does, and poll it again.
fn poll_send(sink: *mut HewSink, value: i64, outcomes: &[i32], act: impl FnOnce()) {
    let (_ready, waker) = Readiness::new();
    let mut value = value;
    let operation = send(sink, &waker, &mut value);
    // SAFETY: this function owns the operation until it is released.
    unsafe {
        assert_eq!(hew_stream_write_poll_native(operation), outcomes[0]);
        if let Some(&outcome) = outcomes.get(1) {
            act();
            assert_eq!(hew_stream_write_poll_native(operation), outcome);
        }
    }
    release(operation);
}

/// A library drains its sink after a request, and once it is gone a send finds
/// the sink closed.
#[test]
fn close_preserves_a_send_parked_on_a_library_sink() {
    let _runtime = crate::runtime_test_guard();
    let (sink, reader) = crate::stream::library::content_sink(1);
    poll_send(sink, 1, &[1], || {});
    poll_send(sink, 2, &[0, 1], || {
        request(Origin::Program, None);
        assert_eq!(read(&reader), item(1));
    });
    assert_eq!(read(&reader), item(2));
    poll_send(sink, 3, &[1], || {});
    drop(reader);
    poll_send(sink, 4, &[2], || {});
    // SAFETY: every operation on the sink has been released.
    unsafe { crate::stream::hew_sink_close(sink) };
}

/// A reader tells content that ended from content left unfinished: by a crash,
/// the accepted prefix reaches the reader before the fault.
#[test]
fn a_librarys_sink_tells_its_end_from_an_unfinished_one() {
    let _runtime = crate::runtime_test_guard();
    let finish = |before: &dyn Fn(*mut HewSink)| {
        let (sink, reader) = crate::stream::library::content_sink(1);
        poll_send(sink, 1, &[1], || {});
        before(sink);
        // SAFETY: the sink is this test's, with no operation in flight.
        unsafe { crate::stream::hew_sink_close(sink) };
        assert_eq!(read(&reader), item(1), "what it accepted comes first");
        read(&reader)
    };
    assert_eq!(finish(&|_| {}), END);
    assert_eq!(
        // SAFETY: the sink owns the pipe its crashed actor faults.
        finish(&|sink| unsafe {
            let core = (*sink).channel_core_ptr();
            (*core.cast::<crate::channel_core::ChannelCore>()).fault_close(7);
        }),
        UNFINISHED
    );
}

/// An ordinary pipe publishes EOF and finishes without a host I/O turn.
#[test]
fn a_plain_pipe_finishes_immediately() {
    let _runtime = crate::runtime_test_guard();
    let core = std::sync::Arc::new(crate::channel_core::ChannelCore::new(1));
    let sink = crate::stream::channel_sink_ptr(core);
    let (ready, waker) = Readiness::new();
    // SAFETY: the sink and waker outlive the operation, and this test owns both handles.
    unsafe {
        let finish = crate::async_io::hew_async_sink_finish(sink, waker.descriptor());
        assert!(ready.take_ready());
        assert_eq!(crate::async_io::hew_async_io_status(finish), 1);
        crate::async_io::hew_async_io_free(finish);
        crate::stream::hew_sink_close(sink);
    }
}

/// A delivery can settle before the reader closes and wakes parked senders.
#[test]
fn a_reader_can_wake_parked_senders_after_delivery_settles() {
    let _runtime = crate::runtime_test_guard();
    let (sink, mut reader) = crate::stream::library::content_sink(1);
    let receipt = reader.take_receipt().expect("the delivery receipt");
    poll_send(sink, 1, &[1], || {});
    poll_send(sink, 2, &[0, 2], || {
        drop(receipt);
        assert!(
            crate::shutdown::host_can_wake(),
            "the reader can still close the sink and wake its sender"
        );
        drop(reader);
    });
    assert!(!crate::shutdown::host_can_wake());
    // SAFETY: every operation on the sink has been released.
    unsafe { crate::stream::hew_sink_close(sink) };
}

/// Finishing a library's sink waits until the library is done with its content.
#[test]
fn a_finish_waits_for_the_library() {
    let _runtime = crate::runtime_test_guard();
    let (sink, mut reader) = crate::stream::library::content_sink(1);
    let receipt = reader.take_receipt();
    let (ready, waker) = Readiness::new();
    // SAFETY: the sink and the waker outlive the finish, which this test owns.
    let finish = unsafe { crate::async_io::hew_async_sink_finish(sink, waker.descriptor()) };
    // SAFETY: as above.
    let status = || unsafe { crate::async_io::hew_async_io_status(finish) };
    assert_eq!(read(&reader), END);
    drop(reader);
    assert_eq!(status(), 0, "reading to the end does not deliver it");
    drop(receipt);
    assert!(ready.take_ready(), "the finish is woken");
    assert_eq!(status(), 1);
    // SAFETY: this test owns both.
    unsafe {
        crate::async_io::hew_async_io_free(finish);
        crate::stream::hew_sink_close(sink);
    }
}
