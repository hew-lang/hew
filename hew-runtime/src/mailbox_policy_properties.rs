//! What a mailbox does with each message, compared with a plain queue: the
//! outcome its declaration gives the sender, the order the actor receives, and
//! the end of every payload. One thread drives it; the races between senders
//! have their own tests.

use super::*;
use proptest::prelude::*;
use std::cell::RefCell;

type Policy = HewOverflowPolicy;

thread_local! {
    /// The ids of the payloads dropped since the last step.
    static DROPPED: RefCell<Vec<u64>> = const { RefCell::new(Vec::new()) };
}

/// A payload is its key, then its id as often as its size asks.
unsafe extern "C" fn drop_payload(payload: *mut c_void) {
    // SAFETY: every payload of this fixture starts with its key and its id.
    let id = unsafe { *payload.cast::<u64>().add(1) };
    DROPPED.with_borrow_mut(|dropped| dropped.push(id));
}

unsafe extern "C" fn drop_raw_payload(_: i32, payload: *mut c_void, _: usize) {
    // SAFETY: forwards the same payload.
    unsafe { drop_payload(payload) };
}

unsafe extern "C" fn same_key(_: i32, left: *const c_void, right: *const c_void) -> i32 {
    // SAFETY: a payload of this fixture is null or starts with its key.
    i32::from(unsafe { left.cast::<u64>().as_ref() == right.cast::<u64>().as_ref() })
}

/// The kind of message that carries no payload.
const EMPTY: i32 = 2;

/// Who sends, and so how the refusal reaches them.
#[derive(Debug, Clone, Copy, PartialEq)]
enum Entry {
    Outcome,
    Send,
    TrySend,
    Native,
    Terminal,
}

#[derive(Debug, Clone, Copy)]
struct Message {
    kind: i32,
    key: u64,
    ask: bool,
    /// Larger than an envelope holds inline.
    large: bool,
}

#[derive(Debug, Clone, Copy)]
enum Step {
    Submit(Entry, Message),
    System(HewSysMsg),
    Receive,
    ReceiveSystem,
    Control(i64, i64, i64),
    Discard,
    Close,
}

#[derive(Debug, Clone, PartialEq)]
struct Queued {
    kind: i32,
    payload: Vec<u64>,
    ask: bool,
    caller: crate::actor_caller::HewCallerStamp,
}

struct Model {
    policy: Policy,
    fallback: Policy,
    matches_keys: bool,
    capacity: i64,
    waiters: i64,
    closed: bool,
    /// The longest the queue has been.
    peak: usize,
    queue: VecDeque<Queued>,
    system: VecDeque<HewSysMsg>,
}

impl Model {
    /// The outcome of a submission, and the payload it loses.
    fn submit(&mut self, entry: Entry, message: Queued) -> (SendOutcome, Option<Queued>) {
        if self.closed {
            return (SendOutcome::Closed, None);
        }
        let full = usize::try_from(self.capacity)
            .is_ok_and(|limit| limit > 0 && self.queue.len() >= limit);
        if !full || entry == Entry::Terminal {
            self.queue.push_back(message);
            return (SendOutcome::Enqueued, None);
        }
        if message.ask {
            return (SendOutcome::WouldWait, None);
        }
        let native = entry == Entry::Native;
        let mut policy = self.policy;
        if policy == Policy::Coalesce {
            let superseded = self.queue.iter_mut().find(|queued| {
                !queued.ask
                    && queued.kind == message.kind
                    && queued.payload.first() == message.payload.first()
            });
            if let Some(slot) = superseded.filter(|_| native && self.matches_keys) {
                return (
                    SendOutcome::Coalesced,
                    Some(std::mem::replace(slot, message)),
                );
            }
            policy = self.fallback;
        }
        match policy {
            Policy::DropNew | Policy::Coalesce => (SendOutcome::Dropped, Some(message)),
            Policy::Fail => (SendOutcome::Failed, None),
            Policy::Block => (SendOutcome::WouldWait, None),
            Policy::DropOld => {
                let Some(oldest) = self.queue.iter().position(|queued| !queued.ask) else {
                    return (SendOutcome::Failed, None);
                };
                let evicted = self.queue.remove(oldest);
                self.queue.push_back(message);
                let outcome = if native {
                    SendOutcome::Enqueued
                } else {
                    SendOutcome::DroppedOld
                };
                (outcome, evicted)
            }
        }
    }

    fn control(&mut self, operation: i64, capacity: i64, waiters: i64) -> i64 {
        let capacity_fits = (1..=i64::from(i32::MAX)).contains(&capacity);
        let waiters_fit = (0..=i64::from(i32::MAX)).contains(&waiters);
        match operation {
            _ if self.closed => return -1,
            _ if self.capacity == 0 => return -2,
            1 | 3 if !capacity_fits => return -3,
            2 | 3 if !waiters_fit => return -4,
            1 => self.capacity = capacity,
            2 => self.waiters = waiters,
            3 => (self.capacity, self.waiters) = (capacity, waiters),
            4 => return self.capacity,
            5 => return self.waiters,
            _ => return -1,
        }
        0
    }
}

fn status(outcome: SendOutcome, closed: HewError) -> i32 {
    match outcome {
        SendOutcome::Enqueued | SendOutcome::DroppedOld => HewError::Ok as i32,
        SendOutcome::Closed => closed as i32,
        _ => HewError::ErrMailboxFull as i32,
    }
}

/// Submit `message` and check the answer. The mailbox takes the payload and
/// the reply channel unless it refuses; the sender then still has both.
///
/// # Safety
/// The caller owns the live mailbox.
unsafe fn submit(
    mb: *mut HewMailbox,
    entry: Entry,
    message: &Queued,
    expected: SendOutcome,
) -> Result<(), TestCaseError> {
    let mut payload = message.payload.clone();
    let size = std::mem::size_of_val(&*payload);
    let data = if payload.is_empty() {
        ptr::null_mut()
    } else {
        payload.as_mut_ptr().cast::<c_void>()
    };
    let kept = matches!(
        expected,
        SendOutcome::Closed | SendOutcome::Failed | SendOutcome::WouldWait
    );
    // SAFETY: the payload outlives each copying call, the envelope passes to
    // the mailbox unless refused, and one reference of the channel likewise.
    unsafe {
        let reply = if message.ask && entry != Entry::Terminal {
            crate::reply_channel::hew_reply_channel_new().cast()
        } else {
            ptr::null_mut()
        };
        if matches!(entry, Entry::Native | Entry::Terminal) {
            let owned = if data.is_null() {
                data
            } else {
                mailbox_malloc(size)
            };
            if !owned.is_null() {
                ptr::copy_nonoverlapping(data.cast::<u8>(), owned.cast::<u8>(), size);
            }
            let envelope = hew_msg_envelope_new(owned, size, Some(drop_payload));
            let outcome = if entry == Entry::Terminal {
                admit_native_terminal(&*mb, message.kind, envelope)
            } else {
                let (kind, caller) = (message.kind, message.caller);
                try_admit_native_request(&*mb, kind, envelope, reply, message.ask, caller)
            };
            prop_assert_eq!(
                std::mem::discriminant(&outcome),
                std::mem::discriminant(&expected)
            );
            if kept {
                prop_assert_eq!((*envelope).payload, owned);
                prop_assert!(DROPPED.with_borrow(Vec::is_empty));
                (*envelope).drop_glue = None;
                hew_msg_envelope_release(envelope);
            }
        } else {
            // A blocking send would wait here for a receiver.
            let waits = matches!(expected, SendOutcome::WouldWait);
            let answer = match entry {
                Entry::Send if !message.ask && !waits => {
                    hew_mailbox_send(mb, message.kind, data, size)
                }
                Entry::Send if !waits => {
                    hew_mailbox_send_with_reply(mb, message.kind, data, size, reply)
                }
                Entry::TrySend if !message.ask => {
                    hew_mailbox_try_send(mb, message.kind, data, size)
                }
                _ => {
                    let (kind, caller) = (message.kind, message.caller);
                    let outcome = if message.ask || waits {
                        send_with_overflow(&*mb, kind, data, size, true, reply, caller)
                    } else {
                        hew_mailbox_send_fire_and_forget(mb, kind, data, size, caller)
                    };
                    prop_assert_eq!(
                        std::mem::discriminant(&outcome),
                        std::mem::discriminant(&expected)
                    );
                    status(outcome, HewError::ErrActorStopped)
                }
            };
            let closed = if entry == Entry::TrySend && !message.ask {
                HewError::ErrClosed
            } else {
                HewError::ErrActorStopped
            };
            prop_assert_eq!(answer, status(expected, closed));
        }
        if kept && !reply.is_null() {
            crate::reply_channel::hew_reply_channel_free(reply.cast());
        }
    }
    Ok(())
}

/// Read and free a received node.
///
/// # Safety
/// The caller owns `node`, or it is null.
unsafe fn take(node: *mut HewMsgNode) -> Option<Queued> {
    // SAFETY: the node is owned here and its payload is whole `u64` words.
    unsafe {
        let received = node.as_ref()?;
        let words = received.data_size / size_of::<u64>();
        let payload = if words == 0 {
            Vec::new()
        } else {
            std::slice::from_raw_parts(received.data.cast::<u64>(), words).to_vec()
        };
        let message = Queued {
            kind: received.msg_type,
            payload,
            ask: received.obligated,
            caller: received.caller,
        };
        hew_msg_node_free(node);
        Some(message)
    }
}

fn ids(messages: &[Queued]) -> Vec<u64> {
    let carried = messages.iter().filter_map(|message| message.payload.get(1));
    let mut ids: Vec<u64> = carried.copied().collect();
    ids.sort_unstable();
    ids
}

fn dropped() -> Vec<u64> {
    let mut ids = DROPPED.take();
    ids.sort_unstable();
    ids
}

fn policies() -> impl Strategy<Value = Policy> {
    prop::sample::select(vec![
        Policy::Block,
        Policy::DropNew,
        Policy::DropOld,
        Policy::Fail,
        Policy::Coalesce,
    ])
}

fn steps() -> impl Strategy<Value = Step> {
    let entry = prop::sample::select(vec![
        Entry::Outcome,
        Entry::Send,
        Entry::TrySend,
        Entry::Native,
        Entry::Native,
        Entry::Native,
        Entry::Terminal,
    ]);
    let message = (
        0..=EMPTY,
        0..2_u64,
        prop::bool::weighted(0.2),
        any::<bool>(),
    )
        .prop_map(|(kind, key, ask, large)| Message {
            kind,
            key,
            ask,
            large,
        });
    let signal = prop::sample::select(vec![HewSysMsg::Exit, HewSysMsg::Down]);
    prop_oneof![
        24 => (entry, message).prop_map(|(entry, message)| Step::Submit(entry, message)),
        3 => signal.prop_map(Step::System),
        8 => Just(Step::Receive),
        1 => Just(Step::ReceiveSystem),
        3 => (0..7_i64, -1..5_i64, -1..3_i64).prop_map(|(op, c, w)| Step::Control(op, c, w)),
        1 => Just(Step::Discard),
        1 => Just(Step::Close),
    ]
}

proptest! {
    #[test]
    fn a_mailbox_keeps_its_declaration(
        policy in policies(),
        fallback in policies(),
        matches_keys in prop::bool::weighted(0.8),
        capacity in 0..4_u32,
        steps in prop::collection::vec(steps(), 1..40),
    ) {
        let mut model = Model {
            policy,
            fallback,
            matches_keys,
            capacity: i64::from(capacity),
            waiters: i64::from(capacity),
            closed: false,
            peak: 0,
            queue: VecDeque::new(),
            system: VecDeque::new(),
        };
        let _ = dropped();
        // SAFETY: this thread is the only user of the mailbox until it is
        // freed, and every payload it carries comes from this fixture.
        unsafe {
            let mb = hew_mailbox_new_with_policy(capacity as usize, policy);
            hew_mailbox_set_message_drop_fn(mb, Some(drop_raw_payload));
            hew_mailbox_set_coalesce_config(mb, matches_keys.then_some(same_key), fallback);
            for (id, step) in (1_u64..).zip(steps) {
                let mut lost = Vec::new();
                match step {
                    Step::Submit(entry, Message { kind, key, ask, large }) => {
                        let payload = if kind == EMPTY {
                            Vec::new()
                        } else {
                            let mut words = vec![id; if large { 12 } else { 2 }];
                            words[0] = key;
                            words
                        };
                        let named = entry == Entry::Native
                            || (entry == Entry::Outcome)
                            || (entry == Entry::TrySend && ask);
                        let message = Queued {
                            kind,
                            payload,
                            ask: ask || entry == Entry::Terminal,
                            caller: if named {
                                crate::actor_caller::HewCallerStamp::actor(id)
                            } else {
                                crate::actor_caller::local_sender()
                            },
                        };
                        let (expected, loses) = model.submit(entry, message.clone());
                        lost.extend(loses);
                        model.peak = model.peak.max(model.queue.len());
                        submit(mb, entry, &message, expected)?;
                    }
                    Step::System(signal) => {
                        hew_mailbox_send_sys(mb, signal.as_i32(), ptr::null_mut(), 0);
                        model.system.push_back(signal);
                    }
                    Step::Receive => {
                        let received = mailbox_try_recv_with_origin(mb);
                        if let Some(signal) = model.system.pop_front() {
                            prop_assert_eq!(received.origin, Origin::Sys(signal));
                            prop_assert!(take(received.node).is_some());
                        } else {
                            let expected = model.queue.pop_front();
                            prop_assert_eq!(received.origin, Origin::User);
                            prop_assert_eq!(&take(received.node), &expected);
                            lost.extend(expected);
                        }
                    }
                    Step::ReceiveSystem => {
                        let received = take(hew_mailbox_try_recv_sys(mb));
                        let expected = model.system.pop_front();
                        prop_assert_eq!(
                            received.map(|signal| signal.kind),
                            expected.map(HewSysMsg::as_i32)
                        );
                    }
                    Step::Control(operation, capacity, waiters) => prop_assert_eq!(
                        (*mb).control(operation, capacity, waiters),
                        model.control(operation, capacity, waiters)
                    ),
                    Step::Discard => {
                        mailbox_discard_queued(mb);
                        lost.extend(model.queue.drain(..));
                    }
                    Step::Close => {
                        mailbox_close(mb);
                        model.closed = true;
                    }
                }
                prop_assert_eq!(dropped(), ids(&lost), "after {:?}", step);
                prop_assert_eq!(hew_mailbox_len(mb), model.queue.len());
                prop_assert_eq!((*mb).high_water_mark.load(Ordering::Relaxed), i64::try_from(model.peak).unwrap());
                prop_assert_eq!(hew_mailbox_sys_len(mb), model.system.len());
                prop_assert_eq!(hew_mailbox_has_user_messages(mb) != 0, !model.queue.is_empty());
                prop_assert_eq!(
                    hew_mailbox_has_messages(mb) != 0,
                    !(model.queue.is_empty() && model.system.is_empty())
                );
                prop_assert_eq!(hew_mailbox_capacity(mb), usize::try_from(model.capacity).unwrap());
                prop_assert_eq!(mailbox_is_closed(mb), model.closed);
            }
            hew_mailbox_free(mb);
        }
        prop_assert_eq!(dropped(), ids(model.queue.make_contiguous()));
    }
}
