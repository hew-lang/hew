//! How a shutdown request ends the stream waits parked when it takes effect,
//! and leaves the ones that begin later alone.

use super::{
    hew_stream_operation_release_begin, hew_stream_read_poll_native, hew_stream_read_start_native,
    hew_stream_read_take_native, hew_stream_write_poll_native, start_underlying, HewNativeStream,
    HewSink, HewStream,
};
use crate::program_end::{request, Origin};
use crate::task_scope::checked::{
    hew_checked_task_select_add_stream, hew_checked_task_select_free, hew_checked_task_select_new,
    hew_checked_task_select_poll,
};
use crate::wake::blocking::Readiness;
use crate::wake::OwnedWaker;
use hew_cabi::managed::HewManagedValueDescriptor;
use hew_cabi::vec::HewValueLayout;
use std::sync::Arc;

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

/// Both ends of one pipe, and the latch a parked end wakes.
struct Pipe {
    stream: *mut HewStream,
    sink: *mut HewSink,
    ready: Arc<Readiness>,
    waker: OwnedWaker,
}

impl Pipe {
    /// A pipe with room for one item.
    fn new() -> Self {
        let (ready, waker) = Readiness::new();
        let mut sink = std::ptr::null_mut();
        // SAFETY: the static descriptor outlives both endpoints.
        let stream =
            unsafe { crate::stream::hew_stream_pipe_native(1, &raw const I64, &raw mut sink) };
        Self {
            stream,
            sink,
            ready,
            waker,
        }
    }

    fn receive(&self) -> *mut HewNativeStream {
        // SAFETY: the pipe's stream and waker outlive the operation.
        unsafe {
            hew_stream_read_start_native(
                self.stream,
                self.waker.descriptor(),
                &raw const I64,
                std::ptr::null_mut(),
            )
        }
    }

    /// Begin a send of `value`, which the caller keeps until it is released.
    fn send(&self, value: &mut i64) -> *mut HewNativeStream {
        send(self.sink, &self.waker, value)
    }

    /// Send one item that finds room.
    fn put(&self, mut value: i64) {
        let operation = self.send(&mut value);
        // SAFETY: this test owns the operation.
        unsafe {
            assert_eq!(hew_stream_write_poll_native(operation), 1);
        }
        release(operation);
    }

    /// Receive one item that is there.
    fn take(&self) -> i64 {
        let operation = self.receive();
        let mut value = -1_i64;
        // SAFETY: this test owns the operation and its output slot.
        unsafe {
            assert_eq!(hew_stream_read_poll_native(operation), 1);
            assert_eq!(
                hew_stream_read_take_native(operation, (&raw mut value).cast()),
                1
            );
        }
        release(operation);
        value
    }
}

impl Drop for Pipe {
    fn drop(&mut self) {
        // SAFETY: every operation on the pipe has been released.
        unsafe {
            crate::stream::hew_sink_close(self.sink);
            crate::stream::hew_stream_close(self.stream);
        }
    }
}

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
            (*sink).is_forwarding(),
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

#[test]
fn a_request_ends_the_receive_parked_on_a_pipe() {
    let _runtime = crate::runtime_test_guard();
    let pipe = Pipe::new();
    let parked = pipe.receive();
    // SAFETY: this test owns each operation until it is released.
    unsafe {
        assert_eq!(hew_stream_read_poll_native(parked), 0);
        assert!(!pipe.ready.take_ready());
        request(Origin::Program, None);
        assert!(pipe.ready.take_ready(), "the parked receive is woken");
        assert_eq!(
            hew_stream_read_poll_native(parked),
            2,
            "and ends as at end of stream"
        );
    }
    release(parked);

    let later = pipe.receive();
    // SAFETY: as above.
    unsafe {
        assert_eq!(
            hew_stream_read_poll_native(later),
            0,
            "one that begins later waits as before"
        );
    }
    release(later);
    pipe.put(7);
    assert_eq!(pipe.take(), 7, "and the pipe stays open");
}

#[test]
fn a_request_ends_a_send_parked_on_a_pipe_but_not_a_turns_yield() {
    for yields in [false, true] {
        let _runtime = crate::runtime_test_guard();
        let pipe = Pipe::new();
        let (_turn, turn_waker) = Readiness::new();
        // SAFETY: the waker outlives the invocation, which is freed below.
        let turn = unsafe {
            crate::coro_state::hew_coro_state_new(turn_waker.descriptor(), std::ptr::null_mut())
        };
        if yields {
            // SAFETY: the pipe's stream is live and this test owns the turn.
            let bound = unsafe {
                let core = (*pipe.stream).pipe_core().expect("an in-memory pipe");
                (*turn).bind_actor_stream(Arc::clone(core))
            };
            assert!(bound);
        }
        pipe.put(1);
        let mut second = 2;
        let parked = pipe.send(&mut second);
        // SAFETY: this test owns each operation until it is released.
        unsafe {
            assert_eq!(hew_stream_write_poll_native(parked), 0);
            request(Origin::Program, None);
            assert!(pipe.ready.take_ready());
            let ended = if yields { 0 } else { 5 };
            assert_eq!(hew_stream_write_poll_native(parked), ended);
        }
        assert_eq!(pipe.take(), 1);
        if yields {
            // SAFETY: as above.
            unsafe {
                assert_eq!(hew_stream_write_poll_native(parked), 1);
            }
        }
        release(parked);
        if yields {
            assert_eq!(pipe.take(), 2);
        }
        // SAFETY: no frame ran in this invocation.
        unsafe { crate::coro_state::hew_coro_state_free(turn) };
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
fn a_request_ends_the_send_parked_on_a_librarys_sink() {
    let _runtime = crate::runtime_test_guard();
    let (sink, reader) = crate::stream::library::content_sink(1);
    poll_send(sink, 1, &[1], || {});
    poll_send(sink, 2, &[0, 5], || request(Origin::Program, None));
    assert_eq!(read(&reader), item(1));
    assert!(read(&reader).is_pending());
    poll_send(sink, 3, &[1], || {});
    drop(reader);
    poll_send(sink, 4, &[2], || {});
    // SAFETY: every operation on the sink has been released.
    unsafe { crate::stream::hew_sink_close(sink) };
}

/// A forwarder's send has no outcome to report an end through.
#[test]
fn a_request_leaves_a_forwarders_send_alone() {
    let _runtime = crate::runtime_test_guard();
    let pipe = Pipe::new();
    // SAFETY: the pipe's sink is live.
    unsafe { crate::stream::hew_sink_forward(pipe.sink) };
    poll_send(pipe.sink, 1, &[1], || {});
    poll_send(pipe.sink, 2, &[0, 1], || {
        request(Origin::Program, None);
        assert_eq!(pipe.take(), 1);
    });
    assert_eq!(pipe.take(), 2);
}

/// A reader tells content that ended from content left unfinished: by a crash,
/// by a last send that went nowhere, or by a forwarder that stopped early.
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
    assert_eq!(
        // SAFETY: the sink is live.
        finish(&|sink| unsafe { crate::stream::hew_sink_forward(sink) }),
        UNFINISHED
    );
    assert_eq!(
        finish(&|sink| poll_send(sink, 2, &[0, 5], || request(Origin::Program, None))),
        UNFINISHED
    );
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

/// A selection that a request ends is over with one of its streams. The
/// receive its arm makes ends; a losing stream was never read and waits again.
#[test]
fn a_request_ends_a_selection_with_its_first_stream_alone() {
    let _runtime = crate::runtime_test_guard();
    let (first, second) = (Pipe::new(), Pipe::new());
    let (ready, waker) = Readiness::new();
    // SAFETY: the pipes and waker outlive the selection, and this test owns
    // every operation until it is released.
    unsafe {
        let selection = hew_checked_task_select_new(waker.descriptor());
        hew_checked_task_select_add_stream(selection, first.stream);
        hew_checked_task_select_add_stream(selection, second.stream);
        assert_eq!(hew_checked_task_select_poll(selection), -1);
        request(Origin::Program, None);
        assert!(ready.take_ready(), "the parked selection is woken");
        assert_eq!(hew_checked_task_select_poll(selection), 0);
        hew_checked_task_select_free(selection);
    }
    let polls = |pipe: &Pipe| {
        let operation = pipe.receive();
        // SAFETY: this closure owns the operation.
        let status = unsafe { hew_stream_read_poll_native(operation) };
        release(operation);
        status
    };
    assert_eq!(polls(&first), 2, "the chosen arm's receive ends");
    assert_eq!(polls(&first), 0, "the one after it waits");
    assert_eq!(polls(&second), 0, "a losing stream's receive waits");
    second.put(12);
    assert_eq!(second.take(), 12, "for what its peer still sends");
}

/// An item that is there goes to the ended selection's receive.
#[test]
fn an_item_outranks_the_end_of_its_selection() {
    let _runtime = crate::runtime_test_guard();
    let pipe = Pipe::new();
    let (_ready, waker) = Readiness::new();
    // SAFETY: the pipe and waker outlive the selection.
    unsafe {
        let selection = hew_checked_task_select_new(waker.descriptor());
        hew_checked_task_select_add_stream(selection, pipe.stream);
        assert_eq!(hew_checked_task_select_poll(selection), -1);
        request(Origin::Program, None);
        assert_eq!(hew_checked_task_select_poll(selection), 0);
        hew_checked_task_select_free(selection);
    }
    pipe.put(3);
    assert_eq!(pipe.take(), 3);
    let later = pipe.receive();
    // SAFETY: this test owns the operation.
    let status = unsafe { hew_stream_read_poll_native(later) };
    assert_eq!(status, 0, "the receive that took it consumed the end");
    release(later);
}
