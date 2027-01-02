//! Constant-stack rendering of recursive values.
//!
//! Generated code for a type that can contain itself queues the parts of one
//! value, its text and its members in order, and returns. The walk renders
//! each part with everything below it before the next, as nested calls would.

use core::ffi::c_void;

/// Render or queue the parts of `value`. `target` is the string builder, or
/// the walk when the member was queued with `nests`. A nonzero status stops
/// the rendering and leaves its fault in `fault_out`.
pub type HewRenderStep = unsafe extern "C-unwind" fn(
    target: *mut c_void,
    value: *const c_void,
    fault_out: *mut *mut c_void,
) -> i32;

#[derive(Debug, Clone, Copy)]
enum Part {
    Text(*const u8, u32),
    Member {
        step: HewRenderStep,
        value: *const c_void,
        nests: bool,
    },
}

/// The parts still to render, next part last.
#[derive(Debug, Default)]
pub struct HewRenderWalk {
    parts: Vec<Part>,
}

/// Queue compiler text after the parts the running step has queued.
///
/// # Safety
///
/// `walk` was passed to the running step. `data` holds `len` bytes of UTF-8
/// that live as long as the program.
#[no_mangle]
pub unsafe extern "C" fn hew_render_walk_text(walk: *mut HewRenderWalk, data: *const u8, len: u32) {
    // SAFETY: the driver leaves the walk alone while a step runs.
    unsafe { &mut *walk }.parts.push(Part::Text(data, len));
}

/// Queue a member after the parts the running step has queued.
///
/// # Safety
///
/// `walk` was passed to the running step, and `value` stays valid until the
/// walk ends. `step` accepts `value` and the target that `nests` selects.
#[no_mangle]
pub unsafe extern "C" fn hew_render_walk_member(
    walk: *mut HewRenderWalk,
    step: HewRenderStep,
    value: *const c_void,
    nests: bool,
) {
    // SAFETY: the driver leaves the walk alone while a step runs.
    unsafe { &mut *walk }
        .parts
        .push(Part::Member { step, value, nests });
}

/// Render `value` into `builder` without nesting a native call for each level.
/// Returns zero, or the first nonzero status with its fault in `fault_out`.
///
/// # Safety
///
/// `step` queues the parts of `value`, which stays valid and unchanged for the
/// whole call. `builder` is live and `fault_out` writable.
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_render_walk(
    step: HewRenderStep,
    value: *const c_void,
    builder: *mut c_void,
    fault_out: *mut *mut c_void,
) -> i32 {
    // An authored `Display` may run long enough to give up its worker.
    let through = crate::turn_poll::ParkThrough::open();
    let mut state = HewRenderWalk::default();
    let walk = &raw mut state;
    // SAFETY: the caller vouches for the value and each step for the parts it
    // queues. No reference into the walk is held across a step.
    unsafe {
        hew_render_walk_member(walk, step, value, true);
        while let Some(part) = (&mut *walk).parts.pop() {
            match part {
                Part::Text(data, len) => {
                    crate::string::hew_string_builder_append_literal(builder, data, len);
                }
                Part::Member { step, value, nests } => {
                    let waiting = (&*walk).parts.len();
                    let target = if nests { walk.cast() } else { builder };
                    let status = through.call(|| step(target, value, fault_out));
                    if status != 0 {
                        return status;
                    }
                    (&mut *walk).parts[waiting..].reverse();
                }
            }
        }
    }
    0
}

#[cfg(test)]
mod tests {
    use super::*;

    struct Tree {
        id: i32,
        below: Vec<Tree>,
    }

    /// Notes the node in the builder, and faults on a negative one.
    unsafe extern "C-unwind" fn note(
        seen: *mut c_void,
        value: *const c_void,
        _: *mut *mut c_void,
    ) -> i32 {
        // SAFETY: the tests pass a list of nodes and a live tree.
        let (seen, tree) = unsafe { (&mut *seen.cast::<Vec<i32>>(), &*value.cast::<Tree>()) };
        seen.push(tree.id);
        i32::from(tree.id < 0)
    }

    unsafe extern "C-unwind" fn queue(
        walk: *mut c_void,
        value: *const c_void,
        _: *mut *mut c_void,
    ) -> i32 {
        // SAFETY: the walk passes itself and a tree that outlives it.
        unsafe {
            hew_render_walk_member(walk.cast(), note, value, false);
            for tree in &(*value.cast::<Tree>()).below {
                hew_render_walk_member(walk.cast(), queue, (&raw const *tree).cast(), true);
            }
        }
        0
    }

    fn walk(tree: &Tree) -> (i32, Vec<i32>) {
        let mut seen = Vec::new();
        let mut fault = core::ptr::null_mut();
        // SAFETY: the tree and the list outlive the call.
        let status = unsafe {
            hew_render_walk(
                queue,
                (&raw const *tree).cast(),
                (&raw mut seen).cast(),
                &raw mut fault,
            )
        };
        (status, seen)
    }

    fn tree(id: i32, below: Vec<Tree>) -> Tree {
        Tree { id, below }
    }

    #[test]
    fn each_part_renders_whole_before_the_next() {
        let root = tree(
            1,
            vec![
                tree(2, vec![tree(3, vec![]), tree(4, vec![])]),
                tree(5, vec![]),
            ],
        );
        assert_eq!(walk(&root), (0, vec![1, 2, 3, 4, 5]));
    }

    #[test]
    fn a_fault_stops_the_walk() {
        let root = tree(1, vec![tree(2, vec![tree(-3, vec![])]), tree(4, vec![])]);
        assert_eq!(walk(&root), (1, vec![1, 2, -3]));
    }
}
