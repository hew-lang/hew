//! The contents of admitted containers, visited without recursing: a container
//! found inside another waits its turn on the outermost one's list, so a value
//! may nest to any depth.

use core::ffi::c_void;
use hew_cabi::managed::{
    HewManagedStorageVisitor, HewManagedValueVisit, HewManagedWalkKind as Kind, UNDESCRIBED,
};
use hew_cabi::value::HewValueLayout;

/// What is left to visit of one container.
#[derive(Clone, Copy)]
pub(crate) enum Nested {
    Vector {
        vector: *const hew_cabi::vec::HewVec,
        next: usize,
        end: usize,
    },
    Map {
        map: *const crate::hashmap::HewLayoutHashMap,
        next: usize,
    },
    Value {
        layout: *const HewValueLayout,
        slot: *const c_void,
    },
    Slot {
        visit: HewManagedValueVisit,
        slot: *const c_void,
    },
    /// The payload of a counted cell, which `leave` sees again once everything
    /// below it was visited.
    Shared {
        layout: *const HewValueLayout,
        slot: *const c_void,
        leave: Leave,
    },
    Leave(Leave),
}

/// A counted cell whose payload is being visited.
#[derive(Clone, Copy)]
pub(crate) struct Leave {
    /// The walk outside the payload. A copy only retains what is inside it.
    pub(crate) kind: Kind,
    pub(crate) header: *mut crate::rc::HewRcInner,
}

#[derive(Default)]
struct Pending {
    /// The next one to visit is last.
    nested: smallvec::SmallVec<[Nested; 4]>,
    /// Where those found inside the slot now being visited begin.
    slot: usize,
}

/// Put off a slot that follows an unvisited container inside the same value.
/// A value's parts are visited in the order it declares them: a transfer has
/// to withdraw a suspended writer before it freezes the stream written to.
///
/// # Safety
/// The walk retains the slot, which `visit` accepts.
pub(crate) unsafe fn postpone(
    visit: HewManagedValueVisit,
    slot: *const c_void,
    visitor: *const HewManagedStorageVisitor,
) -> bool {
    // SAFETY: a non-null list belongs to the enclosing `descend`, which holds
    // no borrow of it while a slot is visited.
    let Some(pending) = (unsafe { (*visitor).pending.cast::<Pending>().as_mut() }) else {
        return false;
    };
    if pending.nested.len() == pending.slot {
        return false;
    }
    pending.nested.push(Nested::Slot { visit, slot });
    true
}

/// Visit a container's contents now, or when the container they are part of
/// has been read this far.
///
/// # Safety
/// The walk retains the container, its layout and everything below it.
pub(crate) unsafe fn descend(nested: Nested, visitor: *const HewManagedStorageVisitor) -> i32 {
    // SAFETY: a non-null list belongs to the enclosing call below, which holds
    // no borrow of it while a slot is visited.
    unsafe {
        let pending = (*visitor).pending.cast::<Pending>();
        if !pending.is_null() {
            (*pending).nested.push(nested);
            return 0;
        }
        let mut storage = Pending::default();
        storage.nested.push(nested);
        let pending = &raw mut storage;
        let mut visitor = HewManagedStorageVisitor {
            pending: pending.cast(),
            ..*visitor
        };
        while let Some(nested) = (*pending).nested.pop() {
            let status = match nested {
                Nested::Shared {
                    layout,
                    slot,
                    leave,
                } => {
                    (*pending).nested.push(Nested::Leave(leave));
                    if leave.kind == Kind::ClonePlan {
                        visitor.kind = Kind::Retain;
                    }
                    visit(Nested::Value { layout, slot }, pending, &visitor)
                }
                Nested::Leave(leave) => {
                    visitor.kind = leave.kind;
                    crate::rc::leave_managed(leave.header, &raw const visitor);
                    0
                }
                nested => visit(nested, pending, &visitor),
            };
            if status != 0 && !recover(pending, &visitor) {
                return status;
            }
        }
        0
    }
}

/// Give up on what is left of the innermost cell. Each cell a finished
/// transfer entered must still be left, and an aborted one goes on after it.
unsafe fn recover(pending: *mut Pending, visitor: &HewManagedStorageVisitor) -> bool {
    // SAFETY: the walk retains every cell it entered and holds no borrow of
    // the list between two visits.
    unsafe {
        while let Some(nested) = (*pending).nested.pop() {
            if let Nested::Leave(leave) = nested {
                crate::rc::leave_managed(leave.header, visitor);
                if visitor.kind == Kind::AbortTransfer {
                    return true;
                }
            }
        }
    }
    false
}

/// Visit one container's slots until one of them holds another container, then
/// put the rest back beneath it.
unsafe fn visit(nested: Nested, pending: *mut Pending, visitor: &HewManagedStorageVisitor) -> i32 {
    // SAFETY: the walk retains the container; `pending` is not borrowed while
    // a slot is visited.
    unsafe {
        let depth = (*pending).nested.len();
        (*pending).slot = depth;
        let mut rest = None;
        match nested {
            Nested::Vector { vector, next, end } => {
                let value = &*vector;
                let layout = &*value.layout;
                for index in next..end {
                    let slot = value.data.add(index * value.elem_size);
                    let status = visit_slot(layout, slot.cast(), visitor);
                    if status != 0 {
                        return status;
                    }
                    if (*pending).nested.len() != depth {
                        let next = index + 1;
                        rest = (next < end).then_some(Nested::Vector { vector, next, end });
                        break;
                    }
                }
            }
            Nested::Map { map, next } => {
                let value = &*map;
                for index in next..value.cap {
                    let Some((key, entry)) = value.managed_slot(index) else {
                        continue;
                    };
                    for (layout, slot) in
                        [(&value.key_layout.value, key), (&value.val_layout, entry)]
                    {
                        let status = visit_slot(layout, slot, visitor);
                        if status != 0 {
                            return status;
                        }
                    }
                    if (*pending).nested.len() != depth {
                        rest = Some(Nested::Map {
                            map,
                            next: index + 1,
                        });
                        break;
                    }
                }
            }
            Nested::Value { layout, slot } => {
                let status = visit_slot(&*layout, slot, visitor);
                if status != 0 {
                    return status;
                }
            }
            Nested::Slot { visit, slot } => {
                let status = visit(slot, visitor);
                if status != 0 {
                    return status;
                }
            }
            Nested::Shared { .. } | Nested::Leave(_) => {
                unreachable!("the walk enters and leaves a cell itself")
            }
        }
        let nested = &mut (*pending).nested;
        nested[depth..].reverse();
        if let Some(rest) = rest {
            nested.insert(depth, rest);
        }
        0
    }
}

/// Unlike `visit_value`, leaves nested containers on the walk's list.
unsafe fn visit_slot(
    layout: &HewValueLayout,
    slot: *const c_void,
    visitor: &HewManagedStorageVisitor,
) -> i32 {
    // SAFETY: the walk retains the slot and its layout.
    match unsafe { layout.managed.as_ref() } {
        // SAFETY: as above.
        Some(managed) => managed
            .visit
            .map_or(0, |visit| unsafe { visit(slot, visitor) }),
        None => UNDESCRIBED,
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use hew_cabi::managed::{visit_value, HewManagedValueDescriptor, HewManagedWalkKind, DESCEND};
    use hew_cabi::value::HewTypeOwnershipKind;

    struct Link {
        next: Option<Box<Link>>,
        /// The next link is held by a provider, which finishes it itself.
        provider: bool,
    }

    /// The links entered, and those whose provider saw everything below.
    #[derive(Default)]
    struct Seen {
        entered: usize,
        finished: usize,
    }

    static LINK: HewValueLayout = HewValueLayout {
        size: size_of::<Link>(),
        align: align_of::<Link>(),
        ownership_kind: HewTypeOwnershipKind::LayoutManaged,
        release_flags: 0,
        clone_fn: None,
        drop_fn: None,
        release_start: None,
        code_owner: core::ptr::null(),
        managed: &HewManagedValueDescriptor {
            slot_bytes: 8,
            visit: Some(visit_link),
        },
    };

    unsafe extern "C" fn no_storage(_: *mut c_void, _: *const c_void, _: u64) -> i32 {
        DESCEND
    }

    unsafe extern "C" fn visit_link(
        slot: *const c_void,
        visitor: *const HewManagedStorageVisitor,
    ) -> i32 {
        // SAFETY: the test lends one live chain and one exclusive record.
        unsafe {
            let link = &*slot.cast::<Link>();
            let seen = (*visitor).context.cast::<Seen>();
            (*seen).entered += 1;
            let Some(next) = &link.next else { return 0 };
            let slot = core::ptr::from_ref(&**next).cast();
            if link.provider {
                let before = (*seen).entered;
                let status = visit_value(&LINK, slot, visitor);
                assert_eq!((*seen).entered - before, 3);
                (*seen).finished += 1;
                return status;
            }
            let layout = &raw const LINK;
            descend(Nested::Value { layout, slot }, visitor)
        }
    }

    fn chain(length: usize, provider: Option<usize>) -> Link {
        let mut link = Link {
            next: None,
            provider: false,
        };
        for below in 1..length {
            link = Link {
                next: Some(Box::new(link)),
                provider: provider == Some(below),
            };
        }
        link
    }

    fn walk(link: &Link) -> Seen {
        let mut seen = Seen::default();
        let visitor = HewManagedStorageVisitor {
            context: (&raw mut seen).cast(),
            storage: no_storage,
            kind: HewManagedWalkKind::Retain,
            leaf_edges: None,
            pending: core::ptr::null_mut(),
        };
        // SAFETY: the chain matches its layout and outlives the walk.
        let status =
            unsafe { visit_value(&LINK, core::ptr::from_ref(link).cast(), &raw const visitor) };
        assert_eq!(status, 0);
        seen
    }

    #[test]
    fn nesting_uses_no_stack() {
        let mut link = chain(1_000_000, None);
        assert_eq!(walk(&link).entered, 1_000_000);
        while let Some(next) = link.next.take() {
            link = *next;
        }
    }

    #[test]
    fn a_provider_returns_with_everything_below_it_visited() {
        let seen = walk(&chain(8, Some(3)));
        assert_eq!((seen.entered, seen.finished), (8, 1));
    }

    struct Node {
        name: u8,
        /// Not a container: a stream or a generator, say.
        provider: bool,
        parts: Vec<Node>,
    }

    static NODE: HewValueLayout = HewValueLayout {
        size: size_of::<Node>(),
        align: align_of::<Node>(),
        managed: &HewManagedValueDescriptor {
            slot_bytes: 8,
            visit: Some(visit_node),
        },
        ..LINK
    };

    unsafe extern "C" fn visit_node(
        slot: *const c_void,
        visitor: *const HewManagedStorageVisitor,
    ) -> i32 {
        // SAFETY: the test lends a live tree and one exclusive list of names.
        unsafe {
            if postpone(visit_node, slot, visitor) {
                return 0;
            }
            let node = &*slot.cast::<Node>();
            (*(*visitor).context.cast::<Vec<u8>>()).push(node.name);
            for part in &node.parts {
                let slot = core::ptr::from_ref(part).cast();
                let status = if part.provider {
                    visit_node(slot, visitor)
                } else {
                    let layout = &raw const NODE;
                    descend(Nested::Value { layout, slot }, visitor)
                };
                if status != 0 {
                    return status;
                }
            }
            0
        }
    }

    #[test]
    fn the_parts_of_a_value_are_visited_in_order() {
        let node = |name, provider, parts| Node {
            name,
            provider,
            parts,
        };
        let inner = vec![
            node(b'c', false, vec![node(b'd', true, vec![])]),
            node(b'e', true, vec![node(b'f', false, vec![])]),
            node(b'g', false, vec![]),
        ];
        let root = node(
            b'a',
            false,
            vec![
                node(b'b', false, inner),
                node(b'h', true, vec![]),
                node(b'i', false, vec![node(b'j', false, vec![])]),
            ],
        );
        let mut seen = Vec::<u8>::new();
        let visitor = HewManagedStorageVisitor {
            context: (&raw mut seen).cast(),
            storage: no_storage,
            kind: HewManagedWalkKind::PrepareTransfer,
            leaf_edges: None,
            pending: core::ptr::null_mut(),
        };
        let nested = Nested::Value {
            layout: &raw const NODE,
            slot: (&raw const root).cast(),
        };
        // SAFETY: the tree matches its layout and outlives the walk.
        assert_eq!(unsafe { descend(nested, &raw const visitor) }, 0);
        assert_eq!(seen, b"abcdefghij");
    }
}
