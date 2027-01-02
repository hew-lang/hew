//! Constant-stack traversal of indirect enum nodes.
//!
//! Generated glue describes one node. It hands each child node back to the
//! walk it was given instead of calling itself, so a list of any length is
//! copied or visited without nesting a native frame per node.

use core::ffi::c_void;

/// One step over a node: `node` and `other` are what the glue queued.
/// A nonzero status stops the walk.
pub type HewVariantStep = unsafe extern "C-unwind" fn(
    node: *const c_void,
    other: *mut c_void,
    walk: *mut HewVariantWalk,
) -> i32;

/// The nodes a walk in progress still has to visit.
#[derive(Debug, Default)]
pub struct HewVariantWalk {
    /// The first node a step queues. A list queues no other, so walking one
    /// never allocates.
    next: Option<Entry>,
    pending: Vec<Entry>,
}

type Entry = (HewVariantStep, *const c_void, *mut c_void);

/// Queue a node on `walk`, or, when `walk` is null, run `step` on it and on
/// everything it queues, and return the first nonzero status. Each node comes
/// before the nodes it queued, and those come in the order it queued them,
/// each with everything below it.
///
/// # Safety
///
/// `walk` is null or the walk passed to the running step. `step` accepts
/// `node` and `other`, which stay valid until the outermost walk returns.
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_variant_walk(
    walk: *mut HewVariantWalk,
    step: HewVariantStep,
    node: *const c_void,
    other: *mut c_void,
) -> i32 {
    // SAFETY: only the running step holds its walk, and the walk itself does
    // not touch the queue while a step runs.
    if let Some(walk) = unsafe { walk.as_mut() } {
        if walk.next.is_none() {
            walk.next = Some((step, node, other));
        } else {
            walk.pending.push((step, node, other));
        }
        return 0;
    }
    let mut walk = HewVariantWalk::default();
    let mut next = Some((step, node, other));
    while let Some((step, node, other)) = next {
        let earlier = walk.pending.len();
        // SAFETY: the caller vouches for the first node, and each step for
        // the nodes it queued.
        let status = unsafe { step(node, other, &raw mut walk) };
        if status != 0 {
            return status;
        }
        walk.pending[earlier..].reverse();
        next = walk.next.take().or_else(|| walk.pending.pop());
    }
    0
}

#[cfg(test)]
mod tests {
    use super::*;

    struct Node {
        value: i32,
        next: Option<Box<Node>>,
    }

    /// Sum the values, stopping at a negative one.
    unsafe extern "C-unwind" fn add(
        node: *const c_void,
        total: *mut c_void,
        walk: *mut HewVariantWalk,
    ) -> i32 {
        // SAFETY: the test queues live nodes and one live total.
        unsafe {
            let node = &*node.cast::<Node>();
            if node.value < 0 {
                return node.value;
            }
            *total.cast::<i64>() += i64::from(node.value);
            node.next.as_deref().map_or(0, |next| {
                hew_variant_walk(walk, add, (&raw const *next).cast(), total)
            })
        }
    }

    fn sum(values: impl DoubleEndedIterator<Item = i32>) -> (i32, i64) {
        let mut list = None;
        for value in values.rev() {
            list = Some(Box::new(Node { value, next: list }));
        }
        let mut total = 0_i64;
        let head = list.as_deref().expect("a node");
        // SAFETY: the list and the total outlive the walk.
        let status = unsafe {
            hew_variant_walk(
                core::ptr::null_mut(),
                add,
                (&raw const *head).cast(),
                (&raw mut total).cast(),
            )
        };
        while let Some(mut node) = list {
            list = node.next.take();
        }
        (status, total)
    }

    #[test]
    fn a_long_list_is_walked_without_nesting() {
        assert_eq!(sum((0..200_000).map(|_| 1)), (0, 200_000));
    }

    struct Tree {
        name: u8,
        children: Vec<Tree>,
    }

    unsafe extern "C-unwind" fn record(
        node: *const c_void,
        seen: *mut c_void,
        walk: *mut HewVariantWalk,
    ) -> i32 {
        // SAFETY: the test queues live nodes and one live list of names.
        unsafe {
            let node = &*node.cast::<Tree>();
            (*seen.cast::<Vec<u8>>()).push(node.name);
            for child in &node.children {
                hew_variant_walk(walk, record, (&raw const *child).cast(), seen);
            }
        }
        0
    }

    #[test]
    fn a_tree_is_walked_parent_first_in_field_order() {
        let leaf = |name| Tree {
            name,
            children: Vec::new(),
        };
        let tree = Tree {
            name: b'a',
            children: vec![
                Tree {
                    name: b'b',
                    children: vec![leaf(b'c'), leaf(b'd'), leaf(b'e')],
                },
                leaf(b'f'),
                Tree {
                    name: b'g',
                    children: vec![leaf(b'h')],
                },
            ],
        };
        let mut seen = Vec::<u8>::new();
        // SAFETY: the tree and the names outlive the walk.
        let status = unsafe {
            hew_variant_walk(
                core::ptr::null_mut(),
                record,
                (&raw const tree).cast(),
                (&raw mut seen).cast(),
            )
        };
        assert_eq!((status, seen.as_slice()), (0, b"abcdefgh".as_slice()));
    }

    #[test]
    fn a_refused_node_stops_the_walk() {
        assert_eq!(sum([1, 2, -7, 4].into_iter()), (-7, 3));
    }
}
