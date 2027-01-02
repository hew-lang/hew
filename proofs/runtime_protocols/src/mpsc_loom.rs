//! Two producers and the consumer race on the mailbox's own queue.

use std::sync::Arc;

use loom::{cell::UnsafeCell, thread};

#[path = "../../../runtime/hew-runtime/src/mpsc.rs"]
mod mpsc;

use crate::runtime_sync::AtomicPtr;
use mpsc::{Linked, MpscQueue, TryDequeueResult};

#[repr(C)]
struct Node {
    next: AtomicPtr<Node>,
    message: UnsafeCell<usize>,
}

// SAFETY: the producer writes `message` before it gives the node up, and the
// consumer reads it after it takes the node. Loom refuses any other order.
unsafe impl Sync for Node {}

// SAFETY: `next` is the first field.
unsafe impl Linked for Node {}

fn node() -> Node {
    Node {
        next: AtomicPtr::new(std::ptr::null_mut()),
        message: UnsafeCell::new(0),
    }
}

/// The consumer drains while both producers still push, so it passes the stub
/// back in under them. It must take every node once, each producer's in order,
/// and never the stub.
pub fn mpsc_concurrent_producers() {
    crate::loom_model(Some(2)).check(|| {
        let nodes = Arc::new([[node(), node()], [node(), node()]]);
        let queue = Arc::new(MpscQueue::<Node, 0>::unbound());
        // SAFETY: the `Arc` keeps the queue in place, and no other thread has it.
        unsafe { queue.bind() };
        let producers = [0, 1].map(|producer| {
            let (nodes, queue) = (nodes.clone(), queue.clone());
            thread::spawn(move || {
                for node in &nodes[producer] {
                    // SAFETY: no other thread knows the node yet.
                    node.message.with_mut(|message| unsafe { *message = 7 });
                    // SAFETY: the array outlives the queue's use of the node.
                    unsafe { queue.enqueue(std::ptr::from_ref(node).cast_mut()) };
                }
            })
        });

        let mut consumed = [0; 2];
        let mut finished = 0;
        let take = |consumed: &mut [usize; 2]| {
            // SAFETY: this thread is the only consumer.
            let result = unsafe { queue.try_dequeue_once() };
            if let TryDequeueResult::Node(node) = result {
                let producer = (0..2)
                    .find(|&i| {
                        nodes[i]
                            .get(consumed[i])
                            .is_some_and(|next| std::ptr::eq(node, next))
                    })
                    .expect("the queue duplicated, reordered or invented a node");
                // SAFETY: the queue gave this thread the node.
                let message = nodes[producer][consumed[producer]]
                    .message
                    .with(|message| unsafe { *message });
                assert_eq!(message, 7);
                consumed[producer] += 1;
            }
            result
        };
        take(&mut consumed);
        take(&mut consumed);
        // An answer of empty may not hide a finished push behind an unfinished
        // one, so a drain finds everything sent before it.
        for producer in producers {
            producer.join().unwrap();
            while !matches!(take(&mut consumed), TryDequeueResult::Empty) {
                thread::yield_now();
            }
            finished += 1;
            assert!(
                consumed[..finished].iter().all(|&count| count == 2),
                "the queue lost a node"
            );
        }
    });
}
