//! Order, backpressure, delivery and closure over every way into and out of a
//! content channel: the native polls, the non-blocking calls and the blocking
//! call of each end. Queues hold two messages, so an
//! order defect shows, and an end comes with messages queued or with two
//! waiters, so a partial one does.
//!
//! A blocking end waits on the channel's condition variable without a timeout,
//! so a lost notification is a Loom deadlock. Each wake, and each release of a
//! message or a registration, re-enters its channel, so one made under the
//! channel's lock is a deadlock too.

use super::{consume, descriptor, envelope, new_core, refused, wake, Audit, Wake};
use crate::channel_core::ChannelCore;
use crate::models::{model, Model};
use crate::runtime_sync::AtomicBool;
use crate::wake::OwnedWaker;
use hew_cabi::sink::TrySendResult;
use loom::thread;
use std::panic::{catch_unwind, AssertUnwindSafe};
use std::sync::atomic::Ordering;
use std::sync::Arc;

/// How a sender enters the channel.
#[derive(Clone, Copy, Debug, PartialEq)]
enum Entry {
    Poll,
    Observed,
    Try,
    Blocking,
}
const ENTRIES: [Entry; 4] = [Entry::Poll, Entry::Observed, Entry::Try, Entry::Blocking];

/// How a receiver takes a message that is there.
#[derive(Clone, Copy, Debug)]
enum Exit {
    Poll,
    Observed,
    Try,
    Pop,
    Blocking,
}
const EXITS: [Exit; 5] = [
    Exit::Poll,
    Exit::Observed,
    Exit::Try,
    Exit::Pop,
    Exit::Blocking,
];

/// How a receiver waits for a message or the end.
#[derive(Clone, Copy, Debug)]
enum Reader {
    Poll,
    Observed,
    Ready,
    Blocking,
    BlockingReady,
}
const READERS: [Reader; 5] = [
    Reader::Poll,
    Reader::Observed,
    Reader::Ready,
    Reader::Blocking,
    Reader::BlockingReady,
];
/// Every two receivers the channel keeps at once: one read slot, one native
/// registration, any number of blocked threads.
const READER_PAIRS: [[Reader; 2]; 9] = [
    [Reader::Poll, Reader::Blocking],
    [Reader::Poll, Reader::BlockingReady],
    [Reader::Observed, Reader::Blocking],
    [Reader::Observed, Reader::BlockingReady],
    [Reader::Ready, Reader::Blocking],
    [Reader::Ready, Reader::BlockingReady],
    [Reader::Blocking, Reader::Blocking],
    [Reader::Blocking, Reader::BlockingReady],
    [Reader::BlockingReady, Reader::BlockingReady],
];

/// How a sender waits for room.
#[derive(Clone, Copy, Debug, PartialEq)]
enum Writer {
    Poll,
    Observed,
    Blocking,
}
const WRITERS: [Writer; 3] = [Writer::Poll, Writer::Observed, Writer::Blocking];

/// How a channel ends: its last sink closes, or a sender's crash faults it, for
/// receivers, and its stream closes for senders.
#[derive(Clone, Copy, Debug, PartialEq)]
enum End {
    LastSink,
    Fault,
    Stream,
}
/// The actor whose crash faults a channel.
const CULPRIT: u64 = 71;

impl End {
    fn close(self, core: &ChannelCore) {
        match self {
            Self::LastSink => core.close_sink(),
            Self::Fault => core.fault_close(CULPRIT),
            Self::Stream => core.close_stream(),
        }
    }
    /// A receiver's poll at a drained channel that ended this way.
    fn answer(self) -> i32 {
        match self {
            Self::LastSink => 2,
            Self::Fault => 3,
            Self::Stream => unreachable!("a closed stream has no receiver"),
        }
    }
}

/// A waiter whose wake re-enters `core`.
fn reentrant(core: &Arc<ChannelCore>) -> Arc<Wake> {
    let wake = wake();
    wake.core.set(Arc::downgrade(core)).unwrap();
    wake
}

fn observer(wake: &Arc<Wake>) -> Arc<OwnedWaker> {
    Arc::new(unsafe { OwnedWaker::retain(&descriptor(wake)) })
}

/// Offer message `id` on an open channel that nothing else drains: whether the
/// channel accepted it. A refused message is released here.
fn offer(core: &ChannelCore, entry: Entry, audit: &Audit, id: usize) -> bool {
    let message = envelope(audit, id);
    match entry {
        Entry::Poll | Entry::Observed => match poll_send(core, entry, message) {
            (1, None) => true,
            (0, Some(returned)) => {
                refused(returned);
                false
            }
            (status, _) => panic!("channel: a send to an open channel answered {status}"),
        },
        Entry::Try => match core.try_send(message) {
            TrySendResult::Accepted => true,
            TrySendResult::Full => false,
            closed => panic!("channel: a send to an open channel answered {closed:?}"),
        },
        Entry::Blocking => {
            core.blocking_send(message);
            true
        }
    }
}

fn poll_send(core: &ChannelCore, entry: Entry, message: Vec<u8>) -> (i32, Option<Vec<u8>>) {
    match entry {
        Entry::Poll => unsafe { core.poll_send_envelope(&descriptor(&wake()), message) },
        _ => core.poll_send_observed(&observer(&wake()), message),
    }
}

/// Offer message `id` on a channel that ended: it waits for nothing and the
/// message is released without being accepted.
fn refuse(core: &ChannelCore, entry: Entry, audit: &Audit, id: usize) {
    let message = envelope(audit, id);
    let told = match entry {
        Entry::Poll | Entry::Observed => {
            let (status, returned) = poll_send(core, entry, message);
            if let Some(returned) = returned {
                refused(returned);
            }
            status == 2
        }
        Entry::Try => core.try_send(message) == TrySendResult::Closed,
        Entry::Blocking => {
            core.blocking_send(message);
            true
        }
    };
    assert!(told, "channel: a sender was not told its channel ended");
    assert_eq!(
        audit.released[id].load(Ordering::Relaxed),
        1,
        "channel: an ended channel accepted a message"
    );
}

/// Take a message, if one is there; a blocking receiver waits for it.
fn receive(core: &ChannelCore, exit: Exit) -> Option<usize> {
    let message = match exit {
        Exit::Poll => unsafe { core.poll_recv_envelope(&descriptor(&wake())) }.1,
        Exit::Observed => core.poll_recv_observed(&observer(&wake())).1,
        Exit::Try => core.try_recv_native().1,
        Exit::Pop => core.pop(),
        Exit::Blocking => core.blocking_recv(),
    };
    message.map(consume)
}

/// Take the next message, which is there.
fn take(core: &ChannelCore, exit: Exit) -> usize {
    receive(core, exit).expect("channel: an accepted message was not delivered")
}

/// Every message of `delivered` is delivered in order after `received`, and
/// nothing else is.
fn drain(core: &ChannelCore, received: Vec<usize>, delivered: std::ops::Range<usize>) {
    let rest = std::iter::from_fn(|| receive(core, Exit::Try));
    let all: Vec<_> = received.into_iter().chain(rest).collect();
    assert_eq!(
        all,
        delivered.collect::<Vec<_>>(),
        "channel: accepted messages were lost, repeated or reordered"
    );
}

/// Each of the first `created` messages was released once, and the first
/// `delivered` of them by a receiver.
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

/// A channel that holds a message keeps no receiver waiting.
fn readable(core: &Arc<ChannelCore>) {
    let wake = reentrant(core);
    assert!(
        core.poll_recv_ready(&observer(&wake)) == 1
            && core.wait_ready(&std::sync::atomic::AtomicBool::new(false)),
        "channel: a receiver waits beside an accepted message"
    );
}

/// A drained channel that ended keeps no receiver waiting, and answers its end.
fn ended(core: &Arc<ChannelCore>, end: End) {
    let wake = reentrant(core);
    let owner = observer(&wake);
    for answer in [
        unsafe { core.poll_recv_envelope(&descriptor(&wake)) }.0,
        core.poll_recv_observed(&owner).0,
        core.try_recv_native().0,
        core.poll_recv_ready(&owner),
    ] {
        assert_eq!(
            answer,
            end.answer(),
            "channel: an ended channel did not answer its end"
        );
    }
    assert!(
        core.wait_ready(&std::sync::atomic::AtomicBool::new(false)),
        "channel: a receiver waits at an ended channel"
    );
    for exit in [Exit::Pop, Exit::Blocking] {
        match catch_unwind(AssertUnwindSafe(|| receive(core, exit))) {
            Ok(message) => assert!(
                end == End::LastSink && message.is_none(),
                "channel: an ended channel delivered a message or hid its fault"
            ),
            Err(fault) => assert!(
                end == End::Fault && fault.downcast_ref() == Some(&core.fault_message()),
                "channel: a closed channel reported a fault"
            ),
        }
    }
    assert!(
        end != End::Fault || core.fault_message().contains(&format!("actor {CULPRIT} ")),
        "channel: a fault lost its cause"
    );
}

/// What a waiter was told once the other end had acted.
struct Told {
    /// What a poll answers: 0 if it had to wait, and was then notified.
    status: i32,
    /// It was answered at once, or notified once.
    told: bool,
    /// The message it received as soon as it was answered.
    message: Option<usize>,
    wake: Option<Arc<Wake>>,
}
type Waiting = Box<dyn FnOnce() -> Told>;

fn registered(status: i32, message: Option<usize>, wake: Arc<Wake>) -> Told {
    let notices = wake.count.load(Ordering::Relaxed);
    Told {
        status,
        told: notices == usize::from(status == 0),
        message,
        wake: Some(wake),
    }
}

fn blocked(status: i32, message: Option<usize>) -> Told {
    Told {
        status,
        told: true,
        message,
        wake: None,
    }
}

/// What a receiver finds that was told there is something to find.
fn found(core: &ChannelCore) -> (i32, Option<usize>) {
    let (status, message) = core.try_recv_native();
    assert_ne!(status, 0, "channel: a receiver was told of nothing");
    (status, message.map(consume))
}

/// Begin to wait as `reader`; blocking ones wait on a thread of their own.
fn begin_receive(core: &Arc<ChannelCore>, reader: Reader) -> Waiting {
    let wake = reentrant(core);
    match reader {
        Reader::Poll => {
            let (status, message) = unsafe { core.poll_recv_envelope(&descriptor(&wake)) };
            let message = message.map(consume);
            Box::new(move || registered(status, message, wake))
        }
        Reader::Observed => {
            let owner = observer(&wake);
            let (status, message) = core.poll_recv_observed(&owner);
            let message = message.map(consume);
            Box::new(move || {
                drop(owner);
                registered(status, message, wake)
            })
        }
        Reader::Ready => {
            let owner = observer(&wake);
            let (status, message) = match core.poll_recv_ready(&owner) {
                0 => (0, None),
                told => {
                    let found = found(core);
                    assert_eq!(told, found.0, "channel: readiness answered something else");
                    found
                }
            };
            Box::new(move || {
                drop(owner);
                registered(status, message, wake)
            })
        }
        Reader::Blocking => {
            let core = core.clone();
            let thread = thread::spawn(move || {
                match catch_unwind(AssertUnwindSafe(|| receive(&core, Exit::Blocking))) {
                    Ok(Some(message)) => (1, Some(message)),
                    Ok(None) => (2, None),
                    // A fault ends a blocking receive with a panic.
                    Err(_) => (3, None),
                }
            });
            Box::new(move || {
                let (status, message) = thread.join().unwrap();
                blocked(status, message)
            })
        }
        Reader::BlockingReady => {
            let core = core.clone();
            let thread = thread::spawn(move || {
                assert!(
                    core.wait_ready(&std::sync::atomic::AtomicBool::new(false)),
                    "channel: a wait was cancelled for nothing"
                );
                found(&core)
            });
            Box::new(move || {
                let (status, message) = thread.join().unwrap();
                blocked(status, message)
            })
        }
    }
}

/// Begin to wait for room to send `message`, which a poll refuses; a blocking
/// sender waits on a thread of its own.
fn begin_send(core: &Arc<ChannelCore>, writer: Writer, message: Vec<u8>) -> Waiting {
    let wake = reentrant(core);
    let native = |(status, returned): (i32, Option<Vec<u8>>)| {
        refused(returned.expect("channel: a refused send lost its message"));
        status
    };
    match writer {
        Writer::Poll => {
            let status = native(unsafe { core.poll_send_envelope(&descriptor(&wake), message) });
            Box::new(move || registered(status, None, wake))
        }
        Writer::Observed => {
            let owner = observer(&wake);
            let status = native(core.poll_send_observed(&owner, message));
            Box::new(move || {
                drop(owner);
                registered(status, None, wake)
            })
        }
        Writer::Blocking => {
            let core = core.clone();
            let thread = thread::spawn(move || core.blocking_send(message));
            Box::new(move || {
                thread.join().unwrap();
                blocked(2, None)
            })
        }
    }
}

/// Everyone who waits is told.
fn all_told(waiting: Vec<Waiting>, lost: &str) -> Vec<Told> {
    let told: Vec<_> = waiting.into_iter().map(|told| told()).collect();
    assert!(told.iter().all(|told| told.told), "{lost}");
    told
}

/// The channel is gone: no waiter's registration outlives it.
fn unregistered(told: &[Told]) {
    for wake in told.iter().filter_map(|told| told.wake.as_ref()) {
        assert_eq!(Arc::strong_count(wake), 1, "channel: a registration leaked");
    }
}

/// A channel whose messages' releases re-enter it.
fn channel(audit: &Audit, capacity: usize) -> Arc<ChannelCore> {
    let core = Arc::new(new_core(capacity));
    audit.core.set(Arc::downgrade(&core)).unwrap();
    core
}

/// A channel of capacity two that holds messages 0 and 1.
fn full(audit: &Audit) -> Arc<ChannelCore> {
    let core = channel(audit, 2);
    fill(&core, audit);
    core
}

fn fill(core: &ChannelCore, audit: &Audit) {
    for id in 0..2 {
        assert!(
            offer(core, Entry::Try, audit, id),
            "channel: a channel with room refused a message"
        );
    }
}

/// A channel of capacity two accepts two messages, refuses a third and
/// delivers the two in order.
fn order(entry: Entry, exit: Exit) {
    let audit = Audit::new();
    let core = channel(&audit, 2);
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
    let core = channel(&audit, 2);
    let (c, a) = (core.clone(), audit.clone());
    let sender = thread::spawn(move || {
        for id in 0..2 {
            assert!(
                offer(&c, entry, &a, id),
                "channel: a channel with room refused a message"
            );
        }
    });
    let received = receive(&core, exit).into_iter().collect();
    sender.join().unwrap();
    drain(&core, received, 0..2);
    drop(core);
    settled(&audit, 2, 2);
}

/// Two senders of different messages at once on a channel with room for one:
/// it accepts one of them.
fn two_senders(entry: Entry) {
    let audit = Arc::new(Audit::new());
    let core = channel(&audit, 2);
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
    let received: Vec<_> = std::iter::from_fn(|| receive(&core, Exit::Try)).collect();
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
    let core = full(&audit);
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

/// A receive tells every poll waiting for room, and the room admits one.
fn room(writers: [Writer; 2], exit: Exit) {
    let audit = Arc::new(Audit::new());
    let core = full(&audit);
    let c = core.clone();
    let receiver = thread::spawn(move || take(&c, exit));
    let waiting = [reentrant(&core), reentrant(&core)];
    let owners = waiting.each_ref().map(observer);
    let send = |n: usize, message| match writers[n] {
        Writer::Poll => unsafe { core.poll_send_envelope(&descriptor(&waiting[n]), message) },
        _ => core.poll_send_observed(&owners[n], message),
    };
    let first = [0, 1].map(|n| send(n, envelope(&audit, 2 + n)));
    let received = receiver.join().unwrap();
    let mut accepted = Vec::new();
    // The room may be gone before a sender asks for it.
    let gone = first.iter().any(|(status, _)| *status == 1);
    for (n, (status, returned)) in first.into_iter().enumerate() {
        let notices = waiting[n].count.load(Ordering::Relaxed);
        assert!(
            (status, notices) == (1, 0) || (status == 0 && (notices == 1 || gone)),
            "channel: a sender waiting for room was never notified"
        );
        let retried = match returned {
            Some(message) => send(n, message),
            None => (status, None),
        };
        match retried {
            (1, None) => accepted.push(2 + n),
            (_, message) => refused(message.expect("channel: a refused send lost its message")),
        }
    }
    let [message] = accepted[..] else {
        panic!("channel: room for one message accepted both or neither")
    };
    let rest: Vec<_> = std::iter::from_fn(|| receive(&core, Exit::Try)).collect();
    assert_eq!(
        (received, rest),
        (0, vec![1, message]),
        "channel: accepted messages were lost, repeated or reordered"
    );
    drop((core, owners));
    for wake in &waiting {
        assert_eq!(Arc::strong_count(wake), 1, "channel: a registration leaked");
    }
    for id in 0..4 {
        assert_eq!(
            audit.released[id].load(Ordering::Relaxed),
            1,
            "channel: a message was not released once"
        );
    }
}

/// Cancelling a blocked readiness wait ends it, and no other wait, without a
/// message or an end.
fn cancelled_wait() {
    let core = channel(&Audit::new(), 2);
    let cancelled = Arc::new(std::sync::atomic::AtomicBool::new(false));
    let (c, flag) = (core.clone(), cancelled.clone());
    let waiter = thread::spawn(move || c.wait_ready(&flag));
    let other = begin_receive(&core, Reader::Blocking);
    core.cancel_wait(&cancelled);
    assert!(
        !waiter.join().unwrap(),
        "channel: a cancelled wait found a message"
    );
    core.close_sink();
    assert_eq!(
        other().status,
        2,
        "channel: an ended channel did not answer its end"
    );
}

/// A channel torn down with messages queued releases each once.
fn abandoned() {
    let audit = Audit::new();
    drop(full(&audit));
    settled(&audit, 2, 0);
}

/// A receiver that waits again is notified once, through its last wait.
fn replaced_receiver(first: Reader, second: Reader) {
    let audit = Audit::new();
    let core = channel(&audit, 2);
    let replaced = begin_receive(&core, first);
    let waiting = begin_receive(&core, second);
    assert!(offer(&core, Entry::Try, &audit, 0));
    assert!(
        !replaced().told,
        "channel: a replaced receiver was notified"
    );
    let told = all_told(
        vec![waiting],
        "channel: a waiting receiver was never notified",
    );
    drain(&core, Vec::new(), 0..1);
    drop(core);
    settled(&audit, 1, 1);
    unregistered(&told);
}

/// A channel of capacity zero has room for one message.
fn least_capacity(entry: Entry, exit: Exit) {
    let audit = Audit::new();
    let core = channel(&audit, 0);
    assert!(
        offer(&core, entry, &audit, 0),
        "channel: a channel with room refused a message"
    );
    assert!(
        !offer(&core, Entry::Try, &audit, 1),
        "channel: a full channel accepted a message"
    );
    let received = vec![take(&core, exit)];
    drain(&core, received, 0..1);
    drop(core);
    settled(&audit, 2, 1);
}

/// Every way of sending notifies every kind of waiting receiver.
fn delivery(entry: Entry, reader: Reader) {
    let audit = Arc::new(Audit::new());
    let core = channel(&audit, 2);
    let (c, a) = (core.clone(), audit.clone());
    let sender = thread::spawn(move || {
        assert!(
            offer(&c, entry, &a, 0),
            "channel: a channel with room refused a message"
        );
    });
    let waiting = vec![begin_receive(&core, reader)];
    sender.join().unwrap();
    let told = all_told(waiting, "channel: a waiting receiver was never notified");
    let found = match told[0].status {
        0 => found(&core),
        status => (status, told[0].message),
    };
    assert_eq!(
        found,
        (1, Some(0)),
        "channel: a receiver was told of no message"
    );
    drop(core);
    settled(&audit, 1, 1);
    unregistered(&told);
}

/// Messages queued when a channel ends are still delivered, in order and before
/// the end, and no receiver waits for either.
fn ended_drain(entry: Entry, exit: Exit, end: End) {
    let audit = Audit::new();
    let core = channel(&audit, 2);
    for id in 0..2 {
        assert!(
            offer(&core, entry, &audit, id),
            "channel: a channel with room refused a message"
        );
    }
    end.close(&core);
    let mut received = Vec::new();
    for _ in 0..2 {
        readable(&core);
        received.push(take(&core, exit));
    }
    ended(&core, end);
    drain(&core, received, 0..2);
    drop(core);
    settled(&audit, 2, 2);
}

/// A channel that ended accepts nothing and keeps no sender waiting, whether it
/// has room or not.
fn refused_send(entry: Entry, end: End, queued: usize) {
    let audit = Audit::new();
    let core = channel(&audit, 2);
    for id in 0..queued {
        assert!(offer(&core, Entry::Try, &audit, id));
    }
    end.close(&core);
    refuse(&core, entry, &audit, queued);
    let delivered = if end == End::Stream { 0 } else { queued };
    drain(&core, Vec::new(), 0..delivered);
    drop(core);
    settled(&audit, queued + 1, delivered);
}

/// Begin to wait as each of `waiters` while `core` ends.
fn beside_close<W>(
    core: &Arc<ChannelCore>,
    end: End,
    waiters: &[W],
    threads: bool,
    begin: impl Fn(usize, &W) -> Waiting,
) -> Vec<Waiting> {
    let c = core.clone();
    // Blocking waiters run beside this thread already.
    let closer = (!threads).then(|| thread::spawn(move || end.close(&c)));
    let waiting = waiters
        .iter()
        .enumerate()
        .map(|(n, w)| begin(n, w))
        .collect();
    match closer {
        Some(closer) => closer.join().unwrap(),
        None => end.close(core),
    }
    waiting
}

/// The last sink's close, or a sender's fault, notifies every receiver that
/// waits.
fn closed_reader(readers: &[Reader], end: End) {
    let core = channel(&Audit::new(), 2);
    let threads = readers
        .iter()
        .all(|reader| matches!(reader, Reader::Blocking | Reader::BlockingReady));
    let waiting = beside_close(&core, end, readers, threads, |_, &reader| {
        begin_receive(&core, reader)
    });
    let told = all_told(waiting, "channel: a waiting receiver was never notified");
    assert!(
        told.iter()
            .all(|told| [0, end.answer()].contains(&told.status)),
        "channel: a receiver was told of another end"
    );
    ended(&core, end);
    drop(core);
    unregistered(&told);
}

/// The stream's close, or another sender's fault, notifies every sender that
/// waits and delivers none of their messages. A closed stream delivers nothing;
/// a faulted channel still delivers what it accepted.
fn closed_writer(writers: [Writer; 2], end: End) {
    let audit = Arc::new(Audit::new());
    let threads = writers == [Writer::Blocking; 2];
    let core = if threads {
        // Two blocking senders' refusals are released outside the lock too;
        // `refused_send` checks that without the cost of their interleavings.
        Arc::new(new_core(2))
    } else {
        channel(&audit, 2)
    };
    fill(&core, &audit);
    let waiting = beside_close(&core, end, &writers, threads, |n, &writer| {
        begin_send(&core, writer, envelope(&audit, 2 + n))
    });
    let told = all_told(waiting, "channel: a waiting sender was never notified");
    assert!(
        told.iter().all(|told| [0, 2].contains(&told.status)),
        "channel: a closed channel accepted a message"
    );
    let delivered = if end == End::Stream { 0 } else { 2 };
    drain(&core, Vec::new(), 0..delivered);
    drop(core);
    settled(&audit, 4, delivered);
    unregistered(&told);
}

/// A model of one scenario, explored without a preemption bound.
fn scenario(name: &'static str, check: impl Fn() + Sync + Send + 'static) -> Model<'static> {
    model(name, move || {
        let mut builder = loom::model::Builder::new();
        builder.preemption_bound = None;
        builder.check(check);
    })
}

/// A fault ends a blocking receive with a panic that the models catch.
fn quiet_faults() {
    let report = std::panic::take_hook();
    std::panic::set_hook(Box::new(move |panic| {
        let fault = panic.payload().downcast_ref::<String>();
        if !fault.is_some_and(|fault| fault.starts_with("pipe faulted")) {
            report(panic);
        }
    }));
}

pub(super) fn models() -> Vec<Model<'static>> {
    quiet_faults();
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
    for entry in ENTRIES {
        // Two blocking senders would wait for room that nobody makes.
        if entry != Entry::Blocking {
            models.push(scenario("two_senders", move || two_senders(entry)));
        }
    }
    for exit in EXITS {
        models.push(scenario("blocked_sender", move || blocked_sender(exit)));
    }
    let polls = [Writer::Poll, Writer::Observed];
    for exit in EXITS {
        for (first, second) in pairs(&polls) {
            models.push(scenario("room", move || room([first, second], exit)));
        }
    }
    models.push(scenario("cancelled_wait", cancelled_wait));
    models.push(scenario("abandoned", abandoned));
    let registered = [Reader::Poll, Reader::Observed, Reader::Ready];
    for (first, second) in pairs(&registered) {
        models.push(scenario("replaced_receiver", move || {
            replaced_receiver(first, second)
        }));
    }
    for entry in ENTRIES {
        for exit in EXITS {
            models.push(scenario("least_capacity", move || {
                least_capacity(entry, exit)
            }));
        }
    }
    for entry in ENTRIES {
        for reader in READERS {
            models.push(scenario("delivery", move || delivery(entry, reader)));
        }
    }
    for end in [End::LastSink, End::Fault] {
        for entry in ENTRIES {
            for exit in EXITS {
                models.push(scenario("ended_drain", move || {
                    ended_drain(entry, exit, end)
                }));
            }
        }
    }
    for end in [End::LastSink, End::Fault, End::Stream] {
        for entry in ENTRIES {
            for queued in [0, 2] {
                models.push(scenario("refused_send", move || {
                    refused_send(entry, end, queued)
                }));
            }
        }
    }
    for end in [End::LastSink, End::Fault] {
        for reader in READERS {
            models.push(scenario("closed_reader", move || {
                closed_reader(&[reader], end)
            }));
        }
        for readers in READER_PAIRS {
            models.push(scenario("closed_reader", move || {
                closed_reader(&readers, end)
            }));
        }
    }
    for end in [End::Stream, End::Fault] {
        for (first, second) in pairs(&WRITERS) {
            models.push(scenario("closed_writer", move || {
                closed_writer([first, second], end)
            }));
        }
    }
    models
}

/// Every ordered pair, each item with itself among them.
fn pairs<T: Copy>(items: &[T]) -> impl Iterator<Item = (T, T)> + '_ {
    items
        .iter()
        .flat_map(|&first| items.iter().map(move |&second| (first, second)))
}
