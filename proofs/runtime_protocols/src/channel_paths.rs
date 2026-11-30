//! Order, backpressure, delivery and closure over every way into and out of a
//! content channel: the native poll, the read-slot wait, the non-blocking call
//! and the blocking call of each end. Queues hold two messages, so an order
//! defect shows.
//!
//! A blocking end waits on the channel's condition variable without a timeout,
//! so a lost notification is a Loom deadlock.

use super::{consume, descriptor, envelope, new_core, refused, wake, Audit, Wake};
use crate::channel_core::{ChannelCore, STREAM_AWAIT_READY, STREAM_AWAIT_SUSPEND};
use crate::models::{model, Model};
use crate::read_slot::{hew_read_slot_free, hew_read_slot_new, hew_read_slot_status};
use crate::read_slot::{HewReadSlot, ReadStatus};
use crate::resume::WAKES;
use crate::runtime_sync::AtomicBool;
use crate::wake::OwnedWaker;
use hew_cabi::sink::TrySendResult;
use loom::thread;
use std::sync::atomic::Ordering;
use std::sync::Arc;

/// How a sender enters the channel.
#[derive(Clone, Copy, Debug, PartialEq)]
enum Entry {
    Poll,
    Try,
    Await,
    Blocking,
}
const ENTRIES: [Entry; 4] = [Entry::Poll, Entry::Try, Entry::Await, Entry::Blocking];

/// How a receiver takes a message that is there.
#[derive(Clone, Copy, Debug)]
enum Exit {
    Poll,
    Pop,
    Blocking,
}
const EXITS: [Exit; 3] = [Exit::Poll, Exit::Pop, Exit::Blocking];

/// How a receiver waits for a message or the end.
#[derive(Clone, Copy, Debug)]
enum Reader {
    Poll,
    Observer,
    Slot,
    Blocking,
    Ready,
}
const READERS: [Reader; 5] = [
    Reader::Poll,
    Reader::Observer,
    Reader::Slot,
    Reader::Blocking,
    Reader::Ready,
];

/// How a sender waits for room.
#[derive(Clone, Copy, Debug)]
enum Writer {
    Poll,
    Observer,
    Slot,
    Blocking,
}
const WRITERS: [Writer; 4] = [
    Writer::Poll,
    Writer::Observer,
    Writer::Slot,
    Writer::Blocking,
];

/// A parked coroutine's read slot and the actor that owns it.
struct Parked {
    slot: *mut HewReadSlot,
    actor: Box<crate::actor::HewActor>,
}
impl Parked {
    fn new() -> Self {
        Self {
            slot: hew_read_slot_new(),
            actor: Box::new(crate::actor::HewActor { id: 1 }),
        }
    }
    fn send(&mut self, core: &ChannelCore, message: Vec<u8>) -> i32 {
        unsafe { core.await_send(&mut *self.actor, self.slot, message) }
    }
    fn receive(&mut self, core: &ChannelCore) -> i32 {
        unsafe { core.await_next(&mut *self.actor, self.slot) }
    }
    fn notified(&self) -> bool {
        unsafe { hew_read_slot_status(self.slot) == ReadStatus::Data as i32 }
    }
}
impl Drop for Parked {
    fn drop(&mut self) {
        unsafe { hew_read_slot_free(self.slot) };
    }
}

fn observer(wake: &Arc<Wake>) -> Arc<OwnedWaker> {
    Arc::new(unsafe { OwnedWaker::retain(&descriptor(wake)) })
}

/// Offer message `id` on a channel that nothing else drains. Whether the
/// channel accepted it; a refused message is released here.
fn offer(core: &ChannelCore, entry: Entry, audit: &Audit, id: usize) -> bool {
    let message = envelope(audit, id);
    match entry {
        Entry::Poll => match unsafe { core.poll_send_envelope(&descriptor(&wake()), message) } {
            (1, None) => true,
            (0, Some(returned)) => {
                refused(returned);
                false
            }
            (status, _) => panic!("channel: send answered {status}"),
        },
        Entry::Try => core.try_send(message) == TrySendResult::Accepted,
        Entry::Await => {
            let mut parked = Parked::new();
            let accepted = parked.send(core, message) == STREAM_AWAIT_READY;
            unsafe { core.detach_producer(parked.slot) };
            accepted
        }
        Entry::Blocking => {
            core.blocking_send(message);
            true
        }
    }
}

/// Take the next message, which is there.
fn take(core: &ChannelCore, exit: Exit) -> usize {
    let message = match exit {
        Exit::Poll => unsafe { core.poll_recv_envelope(&descriptor(&wake())) }.1,
        Exit::Pop => core.pop(),
        Exit::Blocking => core.blocking_recv(),
    };
    consume(message.expect("channel: an accepted message was not delivered"))
}

/// Receive at once if a message is there; a blocking receiver waits for it.
fn attempt(core: &ChannelCore, exit: Exit) -> Option<usize> {
    let message = match exit {
        Exit::Poll => unsafe { core.poll_recv_envelope(&descriptor(&wake())) }.1,
        Exit::Pop => core.pop(),
        Exit::Blocking => core.blocking_recv(),
    };
    message.map(consume)
}

/// Every message of `delivered` is delivered in order after `received`, and
/// nothing else is.
fn drain(core: &ChannelCore, received: Vec<usize>, delivered: std::ops::Range<usize>) {
    let rest = std::iter::from_fn(|| core.pop().map(consume));
    let all: Vec<_> = received.into_iter().chain(rest).collect();
    assert_eq!(
        all,
        delivered.collect::<Vec<_>>(),
        "channel: accepted messages were lost, repeated or reordered"
    );
}

/// `core` is gone: each of the first `created` messages was released once, and
/// the first `delivered` of them by a receiver.
fn settled(audit: &Audit, created: usize, delivered: usize) {
    for id in 0..created {
        assert_eq!(
            audit.released[id].load(Ordering::Relaxed),
            1,
            "channel: a message was not released once"
        );
        assert_eq!(
            audit.delivered[id].load(Ordering::Relaxed),
            usize::from(id < delivered),
            "channel: a message was not delivered once"
        );
    }
}

/// A channel of capacity two accepts two messages, refuses a third and
/// delivers the two in order.
fn order(entry: Entry, exit: Exit) {
    let audit = Audit::new();
    let core = new_core(2);
    for id in 0..2 {
        assert!(
            offer(&core, entry, &audit, id),
            "channel: a channel with room refused a message"
        );
    }
    let mut created = 2;
    // A blocking sender waits instead; `blocked_sender` covers it.
    if entry != Entry::Blocking {
        created = 3;
        assert!(
            !offer(&core, entry, &audit, 2),
            "channel: a full channel accepted a message"
        );
    }
    let received = vec![take(&core, exit), take(&core, exit)];
    drain(&core, received, 0..2);
    drop(core);
    settled(&audit, created, 2);
}

/// A receiver beside a sender of two messages receives them in order.
fn order_race(entry: Entry, exit: Exit) {
    let audit = Arc::new(Audit::new());
    let core = Arc::new(new_core(2));
    let (c, a) = (core.clone(), audit.clone());
    let sender = thread::spawn(move || {
        for id in 0..2 {
            assert!(
                offer(&c, entry, &a, id),
                "channel: a channel with room refused a message"
            );
        }
    });
    let received = attempt(&core, exit).into_iter().collect();
    sender.join().unwrap();
    drain(&core, received, 0..2);
    drop(core);
    settled(&audit, 2, 2);
}

/// Two senders of different messages at once on a channel with room for one:
/// it accepts one of them.
fn two_senders(entry: Entry) {
    let audit = Arc::new(Audit::new());
    let core = Arc::new(new_core(2));
    assert!(offer(&core, Entry::Try, &audit, 0));
    let (c, a) = (core.clone(), audit.clone());
    let other = thread::spawn(move || offer(&c, entry, &a, 1));
    let second = offer(&core, entry, &audit, 2);
    let first = other.join().unwrap();
    assert!(
        first != second,
        "channel: room for one message accepted both or neither"
    );
    let accepted = if first { 1 } else { 2 };
    let received: Vec<_> = std::iter::from_fn(|| core.pop().map(consume)).collect();
    assert_eq!(
        received,
        [0, accepted],
        "channel: accepted messages were lost, repeated or reordered"
    );
    drop(core);
    for id in 0..3 {
        assert_eq!(
            audit.released[id].load(Ordering::Relaxed),
            1,
            "channel: a message was not released once"
        );
    }
}

/// A blocking sender on a full channel waits for room, which a receiver gives.
fn blocked_sender(exit: Exit) {
    let audit = Arc::new(Audit::new());
    let core = Arc::new(new_core(2));
    for id in 0..2 {
        assert!(offer(&core, Entry::Try, &audit, id));
    }
    let sent = Arc::new(AtomicBool::new(false));
    let (c, a, s) = (core.clone(), audit.clone(), sent.clone());
    let sender = thread::spawn(move || {
        c.blocking_send(envelope(&a, 2));
        s.store(true, Ordering::Relaxed);
    });
    assert!(
        !sent.load(Ordering::Relaxed),
        "channel: a full channel accepted a message"
    );
    let first = take(&core, exit);
    sender.join().unwrap();
    drain(&core, vec![first], 0..3);
    drop(core);
    settled(&audit, 3, 3);
}

/// Two senders parked on a full channel are promoted in arrival order, one for
/// each message received.
fn promotion(exit: Exit) {
    let audit = Audit::new();
    let core = new_core(2);
    for id in 0..2 {
        assert!(offer(&core, Entry::Try, &audit, id));
    }
    let mut parked = [Parked::new(), Parked::new()];
    for (n, sender) in parked.iter_mut().enumerate() {
        assert_eq!(
            sender.send(&core, envelope(&audit, 2 + n)),
            STREAM_AWAIT_SUSPEND,
            "channel: a full channel accepted a message"
        );
    }
    let before = WAKES.load(Ordering::Relaxed);
    let mut received = Vec::new();
    for promoted in 1..=2 {
        received.push(take(&core, exit));
        assert_eq!(
            [parked[0].notified(), parked[1].notified()],
            [true, promoted == 2],
            "channel: parked senders were not promoted in arrival order"
        );
        assert_eq!(
            WAKES.load(Ordering::Relaxed) - before,
            promoted,
            "channel: a promoted sender was not woken once"
        );
    }
    drain(&core, received, 0..4);
    drop(core);
    settled(&audit, 4, 4);
}

/// A receiver beside senders that park or enter receives in arrival order.
fn promotion_race(exit: Exit) {
    let audit = Arc::new(Audit::new());
    let core = Arc::new(new_core(1));
    assert!(offer(&core, Entry::Try, &audit, 0));
    let (c, a) = (core.clone(), audit.clone());
    let senders = thread::spawn(move || {
        let mut parked = [Parked::new(), Parked::new()];
        let waited = [0, 1].map(|n| parked[n].send(&c, envelope(&a, 1 + n)));
        (Local(parked), waited)
    });
    let received = vec![take(&core, exit)];
    let (Local(parked), waited) = senders.join().unwrap();
    drain(&core, received, 0..3);
    for (sender, waited) in parked.iter().zip(waited) {
        assert!(
            waited == STREAM_AWAIT_READY || sender.notified(),
            "channel: a parked sender was never promoted"
        );
    }
    drop((parked, core));
    settled(&audit, 3, 3);
}

/// Moves a value to the thread that joins its owner.
struct Local<T>(T);
unsafe impl<T> Send for Local<T> {}

/// Wait on `core` as `reader` while another thread sends a message or ends the
/// channel: what the reader then receives, after the notice it was promised.
fn wait(
    core: &ChannelCore,
    reader: Reader,
    reader_wake: &Arc<Wake>,
    other: thread::JoinHandle<()>,
) -> Option<usize> {
    let promised = match reader {
        Reader::Poll => match unsafe { core.poll_recv_envelope(&descriptor(reader_wake)) } {
            (1, message) => {
                other.join().unwrap();
                return message.map(consume);
            }
            (status, _) => {
                other.join().unwrap();
                status != 0 || reader_wake.count.load(Ordering::Relaxed) == 1
            }
        },
        Reader::Observer => {
            let observer = observer(reader_wake);
            let status = core.poll_recv_ready(&observer);
            other.join().unwrap();
            status != 0 || reader_wake.count.load(Ordering::Relaxed) == 1
        }
        Reader::Slot => {
            let before = WAKES.load(Ordering::Relaxed);
            let mut parked = Parked::new();
            let status = parked.receive(core);
            other.join().unwrap();
            status == STREAM_AWAIT_READY
                || (parked.notified() && WAKES.load(Ordering::Relaxed) == before + 1)
        }
        Reader::Blocking => {
            let message = core.blocking_recv().map(consume);
            other.join().unwrap();
            return message;
        }
        Reader::Ready => {
            let ready = core.wait_ready(&std::sync::atomic::AtomicBool::new(false));
            other.join().unwrap();
            ready
        }
    };
    assert!(promised, "channel: a waiting receiver was never notified");
    core.pop().map(consume)
}

/// Every way of sending notifies every kind of waiting receiver.
fn delivery(entry: Entry, reader: Reader) {
    let audit = Arc::new(Audit::new());
    let core = Arc::new(new_core(2));
    let reader_wake = wake();
    let (c, a) = (core.clone(), audit.clone());
    let sender = thread::spawn(move || {
        assert!(
            offer(&c, entry, &a, 0),
            "channel: a channel with room refused a message"
        );
    });
    assert_eq!(
        wait(&core, reader, &reader_wake, sender),
        Some(0),
        "channel: a notified receiver found no message"
    );
    drop(core);
    settled(&audit, 1, 1);
    assert_eq!(
        Arc::strong_count(&reader_wake),
        1,
        "channel: a reader registration leaked"
    );
}

/// The last sink's close notifies every kind of waiting receiver.
fn closed_reader(reader: Reader) {
    let core = Arc::new(new_core(2));
    let reader_wake = wake();
    let c = core.clone();
    let closer = thread::spawn(move || c.close_sink());
    assert_eq!(
        wait(&core, reader, &reader_wake, closer),
        None,
        "channel: an ended channel delivered a message"
    );
    assert_eq!(
        unsafe { core.poll_recv_envelope(&descriptor(&reader_wake)) }.0,
        2,
        "channel: an ended channel did not answer its end"
    );
    drop(core);
    assert_eq!(
        Arc::strong_count(&reader_wake),
        1,
        "channel: a reader registration leaked"
    );
}

/// The stream's close notifies every kind of waiting sender, and neither its
/// message nor an accepted one is delivered.
fn closed_writer(writer: Writer) {
    let audit = Arc::new(Audit::new());
    let core = Arc::new(new_core(2));
    for id in 0..2 {
        assert!(offer(&core, Entry::Try, &audit, id));
    }
    let writer_wake = wake();
    let owned = observer(&writer_wake);
    let mut parked = Parked::new();
    let before = WAKES.load(Ordering::Relaxed);
    let c = core.clone();
    let closer = thread::spawn(move || c.close_stream());
    let message = envelope(&audit, 2);
    let promised = match writer {
        Writer::Poll | Writer::Observer => {
            let (status, returned) = match writer {
                Writer::Poll => unsafe {
                    core.poll_send_envelope(&descriptor(&writer_wake), message)
                },
                _ => core.poll_send_observed(&owned, message),
            };
            closer.join().unwrap();
            let returned = returned.expect("channel: a refused send lost its message");
            refused(returned);
            assert_ne!(status, 1, "channel: a closed channel accepted a message");
            status == 2 || writer_wake.count.load(Ordering::Relaxed) == 1
        }
        Writer::Slot => {
            let status = parked.send(&core, message);
            closer.join().unwrap();
            status == STREAM_AWAIT_READY
                || (parked.notified() && WAKES.load(Ordering::Relaxed) == before + 1)
        }
        Writer::Blocking => {
            core.blocking_send(message);
            closer.join().unwrap();
            true
        }
    };
    assert!(promised, "channel: a waiting sender was never notified");
    assert!(
        core.pop().is_none(),
        "channel: a closed channel delivered a message"
    );
    drop((core, owned, parked));
    settled(&audit, 3, 0);
    assert_eq!(
        Arc::strong_count(&writer_wake),
        1,
        "channel: a writer registration leaked"
    );
}

/// A model of one scenario, explored without a preemption bound.
fn scenario(name: &'static str, check: impl Fn() + Sync + Send + 'static) -> Model<'static> {
    model(name, move || {
        let mut builder = loom::model::Builder::new();
        builder.preemption_bound = None;
        builder.check(check);
    })
}

pub(super) fn models() -> Vec<Model<'static>> {
    let mut models = Vec::new();
    for entry in ENTRIES {
        for exit in EXITS {
            models.push(scenario("order", move || order(entry, exit)));
        }
    }
    for entry in ENTRIES {
        for exit in EXITS {
            models.push(scenario("order_race", move || order_race(entry, exit)));
        }
    }
    for entry in [Entry::Poll, Entry::Try, Entry::Await] {
        models.push(scenario("two_senders", move || two_senders(entry)));
    }
    for exit in EXITS {
        models.push(scenario("blocked_sender", move || blocked_sender(exit)));
    }
    for exit in EXITS {
        models.push(scenario("promotion", move || promotion(exit)));
    }
    for exit in EXITS {
        models.push(scenario("promotion_race", move || promotion_race(exit)));
    }
    for entry in ENTRIES {
        for reader in READERS {
            models.push(scenario("delivery", move || delivery(entry, reader)));
        }
    }
    for reader in READERS {
        models.push(scenario("closed_reader", move || closed_reader(reader)));
    }
    for writer in WRITERS {
        models.push(scenario("closed_writer", move || closed_writer(writer)));
    }
    models
}
