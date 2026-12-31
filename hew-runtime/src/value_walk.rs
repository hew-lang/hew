//! Constant-stack comparison and hashing of recursive values.
//!
//! A type that contains itself through a collection has no depth limit, so
//! generated code for it compares or hashes one value at a time. Each step
//! enters a component on the walk and returns; the driver answers the step
//! once the component has a result. Steps run in the order a nested call
//! would have run them, so authored methods see the same sequence.

use core::ffi::c_void;
use std::ptr;

use crate::hashmap::{
    hew_hashmap_iter_free_layout, hew_hashmap_probe_free, HewLayoutHashMapIter, HewLayoutMapProbe,
};

/// Advance one frame. `answer` is the result of the component this frame
/// entered last. `out` holds the state a hash starts from. The step either
/// enters one more component and returns zero, writes its own result to `out`
/// and returns zero, or returns a nonzero status with its fault in `fault_out`.
pub type HewValueStep = unsafe extern "C-unwind" fn(
    walk: *mut HewValueWalk,
    frame: *mut HewValueFrame,
    answer: u64,
    out: *mut u64,
    fault_out: *mut *mut c_void,
) -> i32;

/// One value, or one pair of values, a walk is in the middle of. The step
/// owns every field after `right`; all of them start as zero.
#[repr(C)]
#[derive(Debug)]
pub struct HewValueFrame {
    pub step: HewValueStep,
    pub left: *const c_void,
    /// Null when hashing.
    pub right: *const c_void,
    /// Where the step continues once its component is answered.
    pub resume: u32,
    /// The next vector element.
    pub index: u64,
    /// The state this value's hash starts from. The driver owns it.
    pub start: u64,
    /// The hash of the components so far.
    pub hash: u64,
    /// The left map's cursor. The frame owns it.
    pub cursor: *mut HewLayoutHashMapIter,
    /// The lookup running in the right map. The frame owns it inline.
    pub probe: HewLayoutMapProbe,
    /// The left map's current value.
    pub entry: *const c_void,
}

impl Drop for HewValueFrame {
    fn drop(&mut self) {
        // SAFETY: `probe` is an inline slot (safe to free when empty/disarmed)
        // and `cursor` is null or uniquely owned by this frame; the component
        // that borrowed the probe's key has finished.
        unsafe {
            hew_hashmap_probe_free(&raw mut self.probe);
            hew_hashmap_iter_free_layout(self.cursor);
        }
    }
}

/// The frames of one comparison or hash, outermost first.
#[derive(Debug)]
pub struct HewValueWalk {
    frames: Vec<HewValueFrame>,
}

/// Compare or hash the component a step is about to wait for. A hash starts
/// from `start`. The step must save its resume point first and return zero
/// straight after.
///
/// # Safety
///
/// `walk` was passed to the running step, which no longer uses its frame.
/// `step` accepts `left` and `right`, which outlive the frame that enters them.
#[no_mangle]
pub unsafe extern "C" fn hew_value_walk_enter(
    walk: *mut HewValueWalk,
    step: HewValueStep,
    left: *const c_void,
    right: *const c_void,
    start: u64,
) {
    // SAFETY: the driver leaves the walk alone while a step runs.
    unsafe { &mut *walk }.frames.push(HewValueFrame {
        step,
        left,
        right,
        resume: 0,
        index: 0,
        start,
        hash: 0,
        cursor: ptr::null_mut(),
        probe: HewLayoutMapProbe::empty(),
        entry: ptr::null(),
    });
}

/// Compare `left` with `right`, or hash `left` from the state in `out`, without
/// nesting a native call for each level. Returns zero with the result in `out`,
/// or the first nonzero status with its fault in `fault_out` and `out` untouched.
///
/// # Safety
///
/// `step` accepts `left` and `right`, which stay valid and unchanged for the
/// whole call. `out` and `fault_out` are writable, and `out` is initialized.
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_value_walk(
    step: HewValueStep,
    left: *const c_void,
    right: *const c_void,
    out: *mut u64,
    fault_out: *mut *mut c_void,
) -> i32 {
    // An authored method in a step may run long enough to give up its worker.
    let through = crate::turn_poll::ParkThrough::open();
    let mut state = HewValueWalk {
        frames: Vec::with_capacity(16),
    };
    let walk = &raw mut state;
    let mut answer = 0;
    // SAFETY: the caller vouches for the outer values and each step for the
    // components it enters. No reference into the walk is held across a step.
    unsafe {
        hew_value_walk_enter(walk, step, left, right, *out);
        loop {
            let depth = (*walk).frames.len();
            let frame = (&raw mut (*walk).frames)
                .as_mut()
                .and_then(|frames| frames.last_mut())
                .map_or(ptr::null_mut(), ptr::from_mut);
            if frame.is_null() {
                *out = answer;
                return 0;
            }
            let mut result = (*frame).start;
            let status =
                through.call(|| ((*frame).step)(walk, frame, answer, &raw mut result, fault_out));
            if status != 0 {
                return status;
            }
            if (*walk).frames.len() == depth {
                (*walk).frames.pop();
                answer = result;
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    struct Node {
        value: u64,
        children: Vec<Node>,
    }

    /// Hash a tree by adding ten times each child's sum, failing on 99.
    unsafe extern "C-unwind" fn weigh(
        walk: *mut HewValueWalk,
        frame: *mut HewValueFrame,
        answer: u64,
        out: *mut u64,
        _fault_out: *mut *mut c_void,
    ) -> i32 {
        // SAFETY: the driver passes a live frame whose left value is a node.
        unsafe {
            let node = &*(*frame).left.cast::<Node>();
            if node.value == 99 {
                return 7;
            }
            (*frame).hash = (*frame).hash.wrapping_add(if (*frame).resume == 0 {
                node.value
            } else {
                answer.wrapping_mul(10)
            });
            let next = usize::try_from((*frame).index).unwrap();
            if let Some(child) = node.children.get(next) {
                (*frame).index += 1;
                (*frame).resume = 1;
                hew_value_walk_enter(walk, weigh, ptr::from_ref(child).cast(), ptr::null(), 0);
            } else {
                *out = (*frame).hash;
            }
            0
        }
    }

    fn run(node: &Node) -> (i32, u64) {
        let mut out = 1234;
        let mut fault = ptr::null_mut();
        // SAFETY: `weigh` reads only the node and its frame.
        let status = unsafe {
            hew_value_walk(
                weigh,
                ptr::from_ref(node).cast(),
                ptr::null(),
                &raw mut out,
                &raw mut fault,
            )
        };
        (status, out)
    }

    fn leaf(value: u64) -> Node {
        Node {
            value,
            children: vec![],
        }
    }

    #[test]
    fn every_component_answers_the_step_that_entered_it() {
        let tree = Node {
            value: 1,
            children: vec![
                Node {
                    value: 2,
                    children: vec![leaf(3), leaf(4)],
                },
                leaf(5),
            ],
        };
        assert_eq!(run(&tree), (0, 1 + 10 * (2 + 30 + 40) + 50));
    }

    #[test]
    fn a_failing_step_ends_the_walk_without_a_result() {
        let tree = Node {
            value: 1,
            children: vec![leaf(2), leaf(99), leaf(3)],
        };
        assert_eq!(run(&tree), (7, 1234));
    }

    #[test]
    fn depth_is_not_limited_by_the_stack() {
        let mut node = leaf(0);
        for _ in 0..200_000 {
            node = Node {
                value: 0,
                children: vec![node],
            };
        }
        assert_eq!(run(&node), (0, 0));
        // Dropping the chain the ordinary way would nest a call per node.
        while let Some(child) = node.children.pop() {
            node = child;
        }
    }
}
