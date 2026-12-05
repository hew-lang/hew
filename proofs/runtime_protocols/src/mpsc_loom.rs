//! Drain two competing producers through the production intrusive queue.

use std::sync::Arc;

use loom::thread;

#[path = "../../../hew-runtime/src/mpsc.rs"]
mod mpsc;

use mpsc::{MpscNode, MpscQueue, PopResult};

struct ProducerQueue(MpscQueue);

// SAFETY: workers share only push. The sole consumer recovers exclusive
// ownership after both producers have finished.
unsafe impl Sync for ProducerQueue {}
// SAFETY: moving the queue preserves the addresses of its heap-allocated nodes.
unsafe impl Send for ProducerQueue {}

pub fn mpsc_concurrent_producers() {
    crate::loom_model(Some(2)).check(|| {
        fn produce(queue: &ProducerQueue, nodes: &[MpscNode; 2]) {
            for node in nodes {
                // SAFETY: the shared array keeps each distinct node live through
                // the drain. Push only updates atomic links.
                unsafe { queue.0.push(std::ptr::from_ref(node).cast_mut()) };
            }
        }

        let sequences = Arc::new(std::array::from_fn::<_, 2, _>(|_| {
            std::array::from_fn(|_| MpscNode::new())
        }));
        let queue = Arc::new(ProducerQueue(MpscQueue::new()));
        let worker_queue = Arc::clone(&queue);
        let worker_nodes = Arc::clone(&sequences);
        let worker = thread::spawn(move || produce(&worker_queue, &worker_nodes[1]));
        produce(&queue, &sequences[0]);
        worker.join().unwrap();
        let mut queue = Arc::into_inner(queue).unwrap().0;

        // Each producer's sequence must be a subsequence of the drain.
        // Matching the next pointer also checks node identity and multiplicity.
        let mut consumed = [0; 2];
        for _ in 0..4 {
            // SAFETY: both producers finished and all four nodes remain alive.
            let PopResult::Success(node) = (unsafe { queue.pop() }) else {
                panic!("MPSC drain lost a published node");
            };
            let producer = (0..2)
                .find(|&i| {
                    sequences[i]
                        .get(consumed[i])
                        .is_some_and(|next| std::ptr::eq(node, next))
                })
                .expect("MPSC drain duplicated, reordered or invented a node");
            consumed[producer] += 1;
        }
        // SAFETY: the sole consumer still owns the queue.
        assert_eq!(unsafe { queue.pop() }, PopResult::Empty);
    });
}
