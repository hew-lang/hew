//! The contents of admitted containers, visited without recursing: a container
//! found inside another waits its turn on the outermost one's list, so a value
//! may nest to any depth.

use core::ffi::c_void;
use hew_cabi::managed::{HewManagedStorageVisitor, UNDESCRIBED};
use hew_cabi::value::HewValueLayout;

/// What is left to visit of one container.
#[derive(Clone, Copy)]
pub(super) enum Nested {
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
}

type Pending = smallvec::SmallVec<[Nested; 4]>;

/// Visit a container's contents now, or when the container they are part of
/// has been read this far.
///
/// # Safety
/// The walk retains the container, its layout and everything below it.
pub(super) unsafe fn descend(nested: Nested, visitor: *const HewManagedStorageVisitor) -> i32 {
    // SAFETY: a non-null list belongs to the enclosing call below, which holds
    // no borrow of it while a slot is visited.
    unsafe {
        let pending = (*visitor).pending.cast::<Pending>();
        if !pending.is_null() {
            (*pending).push(nested);
            return 0;
        }
        let mut storage = Pending::new();
        storage.push(nested);
        let pending = &raw mut storage;
        let visitor = HewManagedStorageVisitor {
            pending: pending.cast(),
            ..*visitor
        };
        while let Some(nested) = (*pending).pop() {
            let status = visit(nested, pending, &visitor);
            if status != 0 {
                return status;
            }
        }
        0
    }
}

/// Visit one container's slots until one of them holds another container, then
/// put the rest back beneath it.
unsafe fn visit(nested: Nested, pending: *mut Pending, visitor: &HewManagedStorageVisitor) -> i32 {
    // SAFETY: the walk retains the container; `pending` is not borrowed here.
    unsafe {
        let depth = (*pending).len();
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
                    if (*pending).len() != depth {
                        if index + 1 < end {
                            let next = index + 1;
                            (*pending).insert(depth, Nested::Vector { vector, next, end });
                        }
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
                    if (*pending).len() != depth {
                        let next = index + 1;
                        (*pending).insert(depth, Nested::Map { map, next });
                        break;
                    }
                }
            }
            Nested::Value { layout, slot } => return visit_slot(&*layout, slot, visitor),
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
}
