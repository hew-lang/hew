//! A shared carrier points directly at the aligned concrete value. Its
//! allocation starts with a target-width owner count, outside the payload.
use super::{HewTraitObject, HewVtable};
use crate::code_owner::CodeRoot;
use crate::owned_value_budget::{self as budget, current_owner};
use crate::release_walker::{HewReleaseCursor, ReleaseItem};
use hew_cabi::managed::{HEAP_EXCEEDED, UNDESCRIBED};
use hew_cabi::value::HewTypeOwnershipKind;
use std::alloc::Layout;
use std::sync::atomic::{AtomicUsize, Ordering};

fn geometry(size: usize, align: usize) -> (Layout, usize) {
    Layout::new::<AtomicUsize>()
        .extend(Layout::from_size_align(size, align).expect("checked concrete layout"))
        .expect("shared trait object exceeds the address space")
}

/// The allocation base is also the backing identity, including for ZSTs.
pub(crate) fn shared_base(data: *mut u8, table: &HewVtable) -> *mut u8 {
    data.wrapping_sub(geometry(table.size_of, table.align_of).1)
}

#[expect(
    clippy::cast_ptr_alignment,
    reason = "geometry starts each allocation with an aligned AtomicUsize"
)]
fn header(base: *mut u8) -> *mut AtomicUsize {
    base.cast::<AtomicUsize>()
}

impl HewTraitObject {
    unsafe fn owners(&self) -> &AtomicUsize {
        // SAFETY: callers hold a counted carrier. The allocation starts
        // with a naturally aligned atomic even for over-aligned payloads.
        unsafe { &*header(shared_base(self.data, &*self.vtable)) }
    }

    unsafe fn last_owner(&self) -> bool {
        // SAFETY: this carrier pins the entire graph up to the decrement.
        unsafe {
            let count = self.owners();
            let owner = current_owner();
            let release = owner
                .as_ref()
                .filter(|_| count.load(Ordering::Acquire) != 1)
                .map(|owner| budget::prepare_shared_dyn_release(owner, self));
            if count.fetch_sub(1, Ordering::AcqRel) == 1 {
                // Roll back any speculative refund. The release walk owns it.
                return true;
            }
            if let Some(release) = release {
                release.commit();
            }
            false
        }
    }

    unsafe fn free_storage(&self, published: bool) {
        // SAFETY: this unique allocation has no remaining concrete obligation.
        unsafe {
            let table = &*self.vtable;
            let (allocation, _) = geometry(table.size_of, table.align_of);
            let base = shared_base(self.data, table);
            if let Some(owner) = current_owner().filter(|_| published) {
                let width = budget::visit::slot_bytes(&*table.value_layout).expect("charged box");
                owner.release_backing(base.cast(), width);
            }
            crate::mem::hew_dealloc(base, allocation.size() as u64, allocation.align() as u64);
        }
    }

    /// A box of its own holding the payload's Clone, charged to the current
    /// owner. The source is unchanged, and on failure nothing was published.
    unsafe fn fresh_copy(&self) -> Result<Self, i32> {
        // SAFETY: the caller's carrier keeps the immutable source alive until
        // the copy has been published.
        unsafe {
            let table = &*self.vtable;
            let layout = &*table.value_layout;
            if layout.clone_fn.is_none() && layout.ownership_kind != HewTypeOwnershipKind::Plain {
                return Err(UNDESCRIBED);
            }
            let mut permits = if let Some(owner) = current_owner() {
                let width = budget::visit::slot_bytes(layout)?;
                let backing = owner.reserve_new(width).map_err(|_| HEAP_EXCEEDED)?;
                Some((backing, owner.reserve_clone(layout, self.data.cast())?))
            } else {
                None
            };
            let data = hew_dyn_shared_alloc(table.size_of, table.align_of);
            let fresh = Self {
                data,
                vtable: self.vtable,
            };
            std::ptr::copy_nonoverlapping(self.data, data, table.size_of);
            if let Some(clone) = layout.clone_fn {
                let clone = || clone(self.data.cast(), data.cast());
                let status = match &mut permits {
                    Some((_, children)) => children.copying(clone),
                    None => clone(),
                };
                if status != 0 {
                    // Failed clone glue has rolled back the partial value.
                    fresh.free_storage(false);
                    return Err(status);
                }
            }
            if let Some((backing, children)) = permits {
                if let Err(status) = children.commit_copy(layout, data.cast()) {
                    budget::copying::abandon_value(data.cast(), *layout);
                    fresh.free_storage(false);
                    return Err(status);
                }
                backing.commit(&[budget::ManagedStorage {
                    identity: shared_base(data, table) as usize,
                    bytes: budget::visit::slot_bytes(layout).expect("charged box"),
                }]);
            }
            crate::observe::record_dyn_detach(table.size_of);
            Ok(fresh)
        }
    }

    unsafe fn detach(&mut self) -> Result<(), i32> {
        // SAFETY: caller lends an exclusive carrier, which pins the source.
        unsafe {
            if self.owners().load(Ordering::Acquire) == 1 {
                return Ok(());
            }
            let fresh = self.fresh_copy()?;
            // The descriptor lease stays with this carrier. Other workers
            // may have dropped every other interest during the clone.
            if self.last_owner() {
                ((*self.vtable).drop_in_place)(self.data);
                self.free_storage(true);
            }
            *self = fresh;
            Ok(())
        }
    }
}

/// Allocate a counted box for the concrete layout.
/// # Safety
/// The caller initializes the payload and owns its first carrier and code root.
#[no_mangle]
pub unsafe extern "C" fn hew_dyn_shared_alloc(size: usize, align: usize) -> *mut u8 {
    let (allocation, offset) = geometry(size, align);
    // SAFETY: the header guarantees a nonempty allocation with atomic alignment.
    unsafe {
        let base = crate::mem::hew_alloc(allocation.size() as u64, allocation.align() as u64);
        header(base).write(AtomicUsize::new(1));
        base.add(offset)
    }
}

/// Copy a carrier without touching the concrete value.
/// # Safety
/// The source is live and the destination assumes one release obligation.
#[no_mangle]
pub unsafe extern "C" fn hew_dyn_shared_retain(data: *mut u8, vtable: *const HewVtable) {
    let object = HewTraitObject { data, vtable };
    // SAFETY: the source pins both the allocation and the descriptor.
    unsafe {
        if object.owners().fetch_add(1, Ordering::Relaxed) >= isize::MAX as usize {
            std::process::abort();
        }
        CodeRoot::retain_for_carrier((*(*vtable).value_layout).code_owner);
        crate::observe::record_dyn_retain();
    }
}

/// Prepare mutable or consuming dispatch. Failure leaves the slot unchanged.
/// # Safety
/// The caller exclusively lends one initialized shared carrier.
#[no_mangle]
pub unsafe extern "C" fn hew_dyn_shared_detach(slot: *mut HewTraitObject) -> i32 {
    // SAFETY: the caller holds the slot exclusively through publication.
    unsafe { (*slot).detach() }.err().unwrap_or(0)
}

/// Initialize `dest` with a box of its own holding the payload's Clone, for
/// the source's `.clone()`. Failure leaves `dest` uninitialized and the
/// source unchanged.
/// # Safety
/// `source` is a live shared carrier the caller lends; `dest` is writable.
#[no_mangle]
pub unsafe extern "C" fn hew_dyn_shared_clone(
    source: *const HewTraitObject,
    dest: *mut HewTraitObject,
) -> i32 {
    // SAFETY: the lent carrier pins the source and its descriptor.
    unsafe {
        match (*source).fresh_copy() {
            Ok(fresh) => {
                CodeRoot::retain_for_carrier((*(*fresh.vtable).value_layout).code_owner);
                dest.write(fresh);
                0
            }
            Err(status) => status,
        }
    }
}

/// Release the unique storage after a consuming method took its contents.
/// # Safety
/// Dispatch has made this box unique and consumed the concrete value.
///
/// # Panics
/// If dispatch consumed a payload still shared with another carrier.
#[no_mangle]
pub unsafe extern "C" fn hew_dyn_shared_release(data: *mut u8, vtable: *const HewVtable) {
    let object = HewTraitObject { data, vtable };
    // SAFETY: this carrier transfers its root and empty allocation.
    unsafe {
        let _code = CodeRoot::take((*(*vtable).value_layout).code_owner);
        assert_eq!(object.owners().load(Ordering::Acquire), 1);
        object.free_storage(true);
    }
}

/// Drop one synchronous carrier, destroying only the final value.
/// # Safety
/// The caller transfers one live shared carrier with synchronous cleanup.
#[no_mangle]
pub unsafe extern "C" fn hew_dyn_shared_drop(data: *mut u8, vtable: *const HewVtable) {
    let object = HewTraitObject { data, vtable };
    // SAFETY: this carrier retains the descriptor until cleanup finishes.
    unsafe {
        let _code = CodeRoot::take((*(*vtable).value_layout).code_owner);
        if object.last_owner() {
            ((*vtable).drop_in_place)(data);
            object.free_storage(true);
        }
    }
}

/// Transfer the final concrete owner and its allocation to resumable cleanup.
/// # Safety
/// The slot is empty or transfers a shared carrier with its descriptor root.
#[no_mangle]
pub unsafe extern "C" fn hew_dyn_shared_release_begin(
    slot: *mut HewTraitObject,
) -> *mut HewReleaseCursor {
    // SAFETY: this unique slot is cleared before any release callback.
    unsafe {
        if slot.is_null() || (*slot).data.is_null() {
            return std::ptr::null_mut();
        }
        let value = slot.replace(HewTraitObject {
            data: std::ptr::null_mut(),
            vtable: std::ptr::null(),
        });
        let table = &*value.vtable;
        let layout = *table.value_layout;
        let code = CodeRoot::take(layout.code_owner);
        if !value.last_owner() {
            return std::ptr::null_mut();
        }
        let (allocation, _) = geometry(table.size_of, table.align_of);
        HewReleaseCursor::new(vec![
            ReleaseItem::CodeRoot(code),
            ReleaseItem::Allocation {
                pointer: shared_base(value.data, table).cast(),
                size: allocation.size(),
                align: allocation.align(),
                managed_bytes: budget::visit::slot_bytes(&layout).ok(),
            },
            ReleaseItem::Value {
                slot: value.data.cast(),
                layout,
            },
        ])
    }
}
