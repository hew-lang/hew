//! Checked native value publication. Inputs remain intact on a refused reserve;
//! successful constructors transfer their typed obligations after adoption.

use super::copying::{abandon_value, copying};
use super::{current_owner, StorageReservation, ValueOwner};
use crate::coro_state::HewCoroState;
use core::ffi::c_void;
use hew_cabi::managed::UNDESCRIBED;
use hew_cabi::value::HewValueLayout;
use std::alloc::{alloc, dealloc, handle_alloc_error, Layout};

/// One owning-stage input: semantic copies reserve before execution; a moved
/// input's old obligation ends only after result adoption succeeds.
#[repr(C)]
#[derive(Debug)]
pub struct HewManagedInput {
    pub layout: *const HewValueLayout,
    pub slot: *const c_void,
    pub copies: u64,
    pub consume: u8,
}

#[derive(Debug)]
struct Snapshot {
    layout: *const HewValueLayout,
    slot: *mut c_void,
    allocation: Layout,
}
impl Snapshot {
    unsafe fn new(layout: *const HewValueLayout, source: *const c_void) -> Self {
        // SAFETY: the input contract provides the exact native storage geometry.
        let value = unsafe { &*layout };
        let allocation = Layout::from_size_align(value.size.max(1), value.align)
            .expect("verified managed input layout");
        // SAFETY: a raw metadata snapshot never runs clone/drop or owns payloads.
        let slot = unsafe { alloc(allocation) };
        if slot.is_null() {
            handle_alloc_error(allocation);
        }
        // SAFETY: source is live; this temporary borrows the same retained graph.
        unsafe { std::ptr::copy_nonoverlapping(source.cast::<u8>(), slot, value.size) };
        Self {
            layout,
            slot: slot.cast(),
            allocation,
        }
    }
}
impl Drop for Snapshot {
    fn drop(&mut self) {
        // SAFETY: the snapshot owns only this raw bookkeeping allocation.
        unsafe { dealloc(self.slot.cast(), self.allocation) };
    }
}

#[derive(Debug)]
pub struct MaterializationPermit {
    owner: ValueOwner,
    reservation: StorageReservation,
    moved: Vec<Snapshot>,
}

impl MaterializationPermit {
    /// Prepare an exact provider or compiler-owned materialization.
    ///
    /// # Safety
    /// All typed inputs remain live and unchanged until construction commits.
    /// # Errors
    /// Returns a quota or descriptor refusal without consuming input ownership.
    pub unsafe fn prepare(
        owner: ValueOwner,
        fresh_bytes: u64,
        inputs: &[HewManagedInput],
    ) -> Result<Self, i32> {
        let mut copies = Vec::new();
        for input in inputs {
            // SAFETY: descriptors are retained by the executing module.
            let Some(layout) = (unsafe { input.layout.as_ref() }) else {
                return Err(UNDESCRIBED);
            };
            if input.copies != 0 {
                copies.push((layout, input.slot, input.copies));
            }
        }
        // SAFETY: source slots remain unchanged throughout preflight.
        let reservation = unsafe { owner.reserve_materialization(fresh_bytes, &copies) }?;
        let moved = inputs
            .iter()
            .filter(|input| input.consume != 0)
            .map(|input| {
                // SAFETY: this only snapshots metadata held by the live source.
                unsafe { Snapshot::new(input.layout, input.slot) }
            })
            .collect();
        Ok(Self {
            owner,
            reservation,
            moved,
        })
    }

    /// Adopt an unpublished result, then end transferred input obligations.
    ///
    /// # Safety
    /// The result matches layout and retains all moved input payloads.
    /// # Errors
    /// Returns a descriptor refusal if the unpublished result differs from its plan.
    pub unsafe fn commit(self, layout: &HewValueLayout, result: *const c_void) -> Result<(), i32> {
        // SAFETY: forwarded result contract.
        unsafe { self.adopt(|reservation| reservation.commit_value(layout, result)) }
    }

    /// Build the copy this permit was prepared for.
    pub(crate) fn copying<R>(&mut self, copy: impl FnOnce() -> R) -> R {
        self.reservation.copying(copy)
    }

    /// Adopt a finished copy, which may hold more than the source it was
    /// planned from. A refusal leaves the copy uncharged.
    ///
    /// # Safety
    /// The copy matches layout and is still unpublished.
    /// # Errors
    /// Returns a quota refusal when the copy does not fit.
    pub(crate) unsafe fn commit_copy(
        self,
        layout: &HewValueLayout,
        copy: *const c_void,
    ) -> Result<(), i32> {
        // SAFETY: forwarded copy contract.
        unsafe { self.adopt(|reservation| reservation.commit_copy(layout, copy)) }
    }

    unsafe fn adopt(
        self,
        publish: impl FnOnce(StorageReservation) -> Result<(), i32>,
    ) -> Result<(), i32> {
        let Self {
            owner,
            reservation,
            moved,
        } = self;
        publish(reservation)?;
        for input in moved {
            // SAFETY: result adoption retains all payloads transferred from input.
            if unsafe { owner.release_value(&*input.layout, input.slot) }.is_err() {
                std::process::abort();
            }
        }
        Ok(())
    }
}

/// Acquire a privately constructed typed result before source publication.
/// A refused result transfers into an explicitly unaccounted cleanup cursor;
/// the original source arguments keep the operation's authored ownership rules.
///
/// # Safety
/// `slot` contains one unpublished value of `layout`, and `cleanup` is writable.
/// The caller drives returned cleanup and never separately drops that value.
#[no_mangle]
pub unsafe extern "C" fn hew_budget_publish_value(
    layout: *const HewValueLayout,
    slot: *const c_void,
    cleanup: *mut *mut crate::release_walker::HewReleaseCursor,
) -> i32 {
    // SAFETY: this checked boundary owns the empty cleanup output.
    unsafe { cleanup.write(core::ptr::null_mut()) };
    let Some(owner) = current_owner() else {
        return 0;
    };
    // SAFETY: the compiler retains its defining module and unpublished result.
    let layout = unsafe { &*layout };
    // SAFETY: this is the canonical descriptor for the initialized result slot.
    match unsafe { owner.acquire_value(layout, slot) } {
        Ok(acquired) => {
            acquired.commit();
            0
        }
        Err(failure) => {
            // SAFETY: refusal transfers the unacquired result into independent
            // storage before the caller clears its unpublished source slot.
            let cursor =
                unsafe { crate::release_walker::HewReleaseCursor::detached(slot, *layout) };
            if !cursor.is_null() {
                // SAFETY: the cursor is fresh and exclusively owned here.
                unsafe { (*cursor).set_value_owner(None) };
            }
            // SAFETY: the caller receives the sole cleanup cursor.
            unsafe { cleanup.write(cursor) };
            failure
        }
    }
}

/// Copy a value whose recipe runs an authored `clone`, and charge the copy.
/// Returns zero, the status `clone` failed with, or a quota refusal; `output`
/// holds an owner only on zero. The caller arms the fault sink that receives
/// the fault of a failing `clone`.
///
/// # Safety
/// The optional invocation, layout and initialized source slot remain live.
/// `output` is disjoint writable storage for one value of `layout`.
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_value_copy(
    state: *const HewCoroState,
    layout: *const HewValueLayout,
    source: *const c_void,
    output: *mut c_void,
) -> i32 {
    // SAFETY: the caller retains its invocation, descriptor and both slots.
    unsafe {
        let layout = &*layout;
        let mut permit = match copy_permit(state, 0, layout, source, 1) {
            Ok(permit) => permit,
            Err(refused) => return refused,
        };
        let status = copying(&mut permit, || {
            core::ptr::copy_nonoverlapping(source.cast::<u8>(), output.cast(), layout.size);
            layout.clone_fn.map_or(0, |clone| clone(source, output))
        });
        if status != 0 {
            return status;
        }
        if let Some(permit) = permit {
            if let Err(refused) = permit.commit_copy(layout, output) {
                abandon_value(output, *layout);
                return refused;
            }
        }
        0
    }
}

/// Reserve what `copies` copies of one source take, plus `fresh` bytes of new
/// storage around them. An unbounded execution needs no permit.
unsafe fn copy_permit(
    state: *const HewCoroState,
    fresh: u64,
    layout: *const HewValueLayout,
    slot: *const c_void,
    copies: u64,
) -> Result<Option<MaterializationPermit>, i32> {
    let input = HewManagedInput {
        layout,
        slot,
        copies,
        consume: 0,
    };
    // SAFETY: the caller retains its invocation, descriptor and source.
    unsafe {
        invocation_owner(state)
            .map(|owner| MaterializationPermit::prepare(owner, fresh, &[input]))
            .transpose()
    }
}

/// Build an array of `length` elements from a seed whose recipe can refuse a
/// copy, and charge it. Returns zero, the status a copy refused with, or a
/// quota refusal. The seed moves into the array only on zero; until then the
/// caller keeps it and `out` is untouched.
///
/// # Safety
/// The optional invocation and both layouts remain live. `seed` is one owned
/// element of `element_layout`, `length` is not negative, and `out` is
/// writable.
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_array_repeat_checked(
    state: *const HewCoroState,
    array_layout: *const HewValueLayout,
    element_layout: *const HewValueLayout,
    seed: *const c_void,
    length: i64,
    out: *mut *mut hew_cabi::vec::HewVec,
) -> i32 {
    // SAFETY: the caller retains both descriptors, the seed and the output.
    unsafe {
        let element = &*element_layout;
        let slots = u64::try_from(length).unwrap_or(0);
        let fresh = if invocation_owner(state).is_some() {
            match super::visit::slot_bytes(element) {
                Ok(width) => match width.checked_mul(slots) {
                    Some(bytes) => bytes,
                    None => return hew_cabi::managed::HEAP_EXCEEDED,
                },
                Err(refused) => return refused,
            }
        } else {
            0
        };
        let mut permit = match copy_permit(state, fresh, element, seed, slots.saturating_sub(1)) {
            Ok(permit) => permit,
            Err(refused) => return refused,
        };
        let mut array = crate::vec::hew_vec_new_with_elem_layout_capacity(element_layout, length);
        let filled = copying(&mut permit, || {
            (1..length).try_for_each(|_| crate::vec::try_push_owned(&raw mut array, seed))
        });
        // Either way the reservation ends here, before anything is released.
        let charged = match permit {
            Some(permit) => {
                filled.and_then(|()| permit.commit_copy(&*array_layout, (&raw const array).cast()))
            }
            None => filled,
        };
        if let Err(status) = charged {
            crate::vec::abandon_vector(array);
            return status;
        }
        // The seed brings its own charge, and the array has room for it.
        if length > 0 {
            crate::vec::hew_vec_push_owned_move(&raw mut array, seed);
        }
        out.write(array);
        0
    }
}

/// Resolve the explicit invocation first. Null is valid for a synchronous body
/// executing inside the canonical actor context.
///
/// # Safety
/// A non-null invocation is live and cannot be torn down during this borrow.
#[inline]
pub unsafe fn invocation_owner(state: *const HewCoroState) -> Option<ValueOwner> {
    if !super::account::has_live_owners() {
        return None;
    }
    // SAFETY: caller retains the optional invocation.
    unsafe { invocation_owner_slow(state) }
}

#[cold]
#[inline(never)]
unsafe fn invocation_owner_slow(state: *const HewCoroState) -> Option<ValueOwner> {
    // SAFETY: the caller retains the optional invocation.
    unsafe { state.as_ref() }
        .map_or_else(current_owner, |state| state.execution().value_owner.clone())
}

/// Acquire an account edge for an infallible retain of the same backing.
/// The input can be foreign to this actor, so even a shallow copy checks the
/// current account before the compiler publishes its new physical reference.
///
/// # Safety
/// The current invocation, layout and initialized source slot remain live.
/// On success the caller immediately retains that backing and owns its charge.
#[no_mangle]
pub unsafe extern "C" fn hew_budget_acquire_alias(
    state: *const HewCoroState,
    layout: *const HewValueLayout,
    source: *const c_void,
) -> i32 {
    // SAFETY: the caller retains its invocation across the acquisition.
    let Some(owner) = (unsafe { invocation_owner(state) }) else {
        return 0;
    };
    // SAFETY: this is the canonical descriptor for the live source slot.
    match unsafe { owner.acquire_value(&*layout, source) } {
        Ok(acquired) => {
            acquired.commit();
            0
        }
        Err(status) => status,
    }
}

/// Reserve all materialization charges before any input slot is consumed.
/// Unbounded execution returns immediately without inspecting input graphs.
///
/// # Safety
/// Inputs describe live slots, and out is a writable initially empty pointer.
#[no_mangle]
pub unsafe extern "C" fn hew_budget_materialize_begin(
    state: *const HewCoroState,
    fresh_bytes: u64,
    inputs: *const HewManagedInput,
    count: usize,
    out: *mut *mut MaterializationPermit,
) -> i32 {
    // SAFETY: out belongs exclusively to this checked operation.
    unsafe { out.write(core::ptr::null_mut()) };
    // SAFETY: the caller retains its optional invocation through publication.
    let Some(owner) = (unsafe { invocation_owner(state) }) else {
        return 0;
    };
    let inputs = if count == 0 {
        &[][..]
    } else {
        // SAFETY: the compiler passes one exact contiguous input table.
        unsafe { core::slice::from_raw_parts(inputs, count) }
    };
    // SAFETY: source slots remain unchanged until this preflight succeeds.
    let permit = match unsafe { MaterializationPermit::prepare(owner, fresh_bytes, inputs) } {
        Ok(permit) => permit,
        Err(status) => return status,
    };
    // SAFETY: this operation transfers one opaque permit to its generated caller.
    unsafe { out.write(Box::into_raw(Box::new(permit))) };
    0
}

/// Reserve, construct and adopt one string literal as a single checked step.
/// The literal is the materialization's only payload, so this is the same
/// begin/construct/commit plan without its generic input table.
///
/// # Safety
/// `data` is valid UTF-8 for `len` bytes, `layout` describes a string slot, a
/// non-null invocation is retained by the current execution, and `out` is
/// unique writable storage. Nothing is written to `out` on refusal.
#[no_mangle]
pub unsafe extern "C" fn hew_budget_string_literal(
    state: *const HewCoroState,
    data: *const u8,
    len: u32,
    layout: *const HewValueLayout,
    out: *mut *mut hew_cabi::string::HewString,
) -> i32 {
    // SAFETY: the caller retains its optional invocation through publication.
    let owner = unsafe { invocation_owner(state) };
    // Shared text is charged to nobody.
    let Some(owner) = owner.filter(|_| {
        // SAFETY: non-null `data` is readable for `len` bytes per caller contract.
        data.is_null()
            || hew_cabi::string::string_shared(unsafe {
                core::slice::from_raw_parts(data, len as usize)
            })
            .is_none()
    }) else {
        // SAFETY: forwarded literal and output obligations.
        unsafe { crate::string::hew_string_literal_new(data, len, out) };
        return 0;
    };
    // SAFETY: a literal has no typed inputs to keep live.
    let permit = match unsafe { MaterializationPermit::prepare(owner, u64::from(len), &[]) } {
        Ok(permit) => permit,
        Err(status) => return status,
    };
    // SAFETY: forwarded literal and output obligations.
    unsafe { crate::string::hew_string_literal_new(data, len, out) };
    // SAFETY: the unpublished string matches its retained layout.
    match unsafe { permit.commit(&*layout, out.cast_const().cast()) } {
        Ok(()) => 0,
        // The reservation covered the literal's whole payload before it was
        // built; a disagreement is an invalid descriptor, as in commit.
        Err(_) => std::process::abort(),
    }
}

/// Refuse canonical payload arithmetic overflow before executing construction.
///
/// # Safety
/// A non-null invocation is retained by the current execution.
#[no_mangle]
pub unsafe extern "C" fn hew_budget_materialize_overflow(state: *const HewCoroState) -> i32 {
    // SAFETY: caller retains its optional canonical invocation.
    if unsafe { invocation_owner(state) }.is_some() {
        hew_cabi::managed::HEAP_EXCEEDED
    } else {
        0
    }
}

/// Adopt the real result and finish moved input obligations. A failed budget
/// preflight never reaches this boundary; disagreement here is a descriptor bug.
///
/// # Safety
/// Permit is null or uniquely owned; result matches its retained layout.
#[no_mangle]
pub unsafe extern "C" fn hew_budget_materialize_commit(
    permit: *mut MaterializationPermit,
    layout: *const HewValueLayout,
    result: *const c_void,
) -> i32 {
    if permit.is_null() {
        return 0;
    }
    // SAFETY: this call consumes the sole checked permit.
    let permit = *unsafe { Box::from_raw(permit) };
    // SAFETY: result is still unpublished and matches layout.
    match unsafe { permit.commit(&*layout, result) } {
        Ok(()) => 0,
        // The checked plan already reserved every possible new byte before
        // construction consumed an input. A disagreement is an invalid native
        // descriptor, not a recoverable acquisition failure after consumption.
        Err(_) => std::process::abort(),
    }
}

/// Refund a checked operation abandoned before result publication.
///
/// # Safety
/// Permit is null or the unique uncommitted owner returned by begin.
#[no_mangle]
pub unsafe extern "C" fn hew_budget_materialize_abort(permit: *mut MaterializationPermit) {
    if !permit.is_null() {
        // SAFETY: consume exactly one opaque permit and its reservation guard.
        drop(unsafe { Box::from_raw(permit) });
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use hew_cabi::managed::{HewManagedValueDescriptor, HEAP_EXCEEDED};
    use hew_cabi::value::HewTypeOwnershipKind;

    fn vector_layout() -> HewValueLayout {
        static MANAGED: HewManagedValueDescriptor = HewManagedValueDescriptor {
            slot_bytes: 8,
            visit: Some(super::super::visit::hew_managed_visit_vector),
        };
        HewValueLayout {
            size: size_of::<*mut c_void>(),
            align: align_of::<*mut c_void>(),
            ownership_kind: HewTypeOwnershipKind::LayoutManaged,
            release_flags: 0,
            clone_fn: None,
            drop_fn: None,
            release_start: None,
            code_owner: core::ptr::null(),
            managed: &raw const MANAGED,
        }
    }

    #[test]
    fn shared_truncate_reserves_only_the_retained_prefix() {
        use crate::vec::{
            hew_vec_clone_owned, hew_vec_free_owned, hew_vec_new_with_elem_layout,
            hew_vec_push_owned_move, hew_vec_truncate_release,
        };
        // Four eight-byte slots and nine charged bytes of text ("a" is an
        // immortal single-ASCII string). Only two new slots fit.
        for limit in [56, 57] {
            let owner = ValueOwner::new(Some(limit));
            let layout = vector_layout();
            // SAFETY: both handles and their matching account interests remain
            // live until the test explicitly releases them in the same account.
            unsafe {
                let mut v = hew_vec_new_with_elem_layout(
                    &raw const crate::layout_intrinsics::hew_layout_val_string,
                );
                for word in ["a", "bb", "ccc", "dddd"] {
                    let text = hew_cabi::string::string_from_str(word);
                    hew_vec_push_owned_move(&raw mut v, (&raw const text).cast());
                }
                let mut copy = hew_vec_clone_owned(v);
                for value in [v, copy] {
                    owner
                        .acquire_value(&layout, (&raw const value).cast())
                        .unwrap()
                        .commit();
                }
                super::super::with_value_owner(&Some(owner.clone()), || {
                    assert_eq!(owner.live_bytes(), 41);
                    crate::hew_clear_error();
                    crate::release_walker::hew_release_sync(hew_vec_truncate_release(
                        &raw mut copy,
                        2,
                    ));
                    assert_eq!((*v).len, 4);
                    if limit == 57 {
                        assert!(crate::hew_last_error().is_null());
                        assert_ne!(v, copy);
                        assert_eq!((*copy).len, 2);
                        assert_eq!(owner.live_bytes(), 57);
                    } else {
                        assert!(!crate::hew_last_error().is_null());
                        crate::hew_clear_error();
                        assert_eq!(v, copy);
                        assert_eq!(owner.live_bytes(), 41);
                    }
                    hew_vec_free_owned(v);
                    assert_eq!(owner.live_bytes(), if limit == 57 { 18 } else { 41 });
                    hew_vec_free_owned(copy);
                    assert_eq!(owner.live_bytes(), 0);
                });
            }
        }
    }

    #[test]
    fn bounded_transfer_reuses_immutable_string_edges_and_rolls_back_refusal() {
        use crate::owned_value_budget::transfer::ValueTransfer;
        use hew_cabi::managed::HewManagedStorageVisitor;
        use std::sync::atomic::{AtomicUsize, Ordering};
        static VISITS: AtomicUsize = AtomicUsize::new(0);

        unsafe extern "C" fn count_string(
            slot: *const c_void,
            visitor: *const HewManagedStorageVisitor,
        ) -> i32 {
            VISITS.fetch_add(1, Ordering::Relaxed);
            // SAFETY: the vector pins a canonical string slot and the visitor.
            unsafe { super::super::visit::hew_managed_visit_string(slot, visitor) }
        }
        static ELEMENT: HewManagedValueDescriptor = HewManagedValueDescriptor {
            slot_bytes: 8,
            visit: Some(count_string),
        };
        for n in [4_usize, 16] {
            let width = 8 * n as u64 + 3;
            let sender = ValueOwner::new(Some(width));
            let recipient = ValueOwner::new(Some(width));
            let small = ValueOwner::new(Some(width - 1));
            let layout = vector_layout();
            let element = HewValueLayout {
                managed: &raw const ELEMENT,
                ..crate::layout_intrinsics::hew_layout_val_string
            };
            // SAFETY: all transfers pin this vector and its descriptor until
            // completion. Only the accepted recipient releases the value.
            unsafe {
                let mut v = crate::vec::hew_vec_new_with_elem_layout(&raw const element);
                let text = hew_cabi::string::string_from_str("abc");
                for _ in 0..n {
                    crate::vec::hew_vec_push_owned(&raw mut v, (&raw const text).cast());
                }
                hew_cabi::string::string_release(text);
                let slot = (&raw const v).cast();
                sender.acquire_value(&layout, slot).unwrap().commit();
                let transfer = |to: &ValueOwner| {
                    ValueTransfer::prepare(
                        Some(sender.clone()),
                        Some(to.clone()),
                        &raw const layout,
                        slot,
                    )
                };
                assert!(matches!(transfer(&small), Err(HEAP_EXCEEDED)));
                assert_eq!(small.live_bytes(), 0);
                assert_eq!(sender.live_bytes(), width);
                drop(transfer(&recipient).unwrap());
                assert_eq!(recipient.live_bytes(), 0);
                assert_eq!(sender.live_bytes(), width);
                VISITS.store(0, Ordering::Relaxed);
                transfer(&recipient).unwrap().commit().unwrap();
                assert_eq!(VISITS.load(Ordering::Relaxed), n);
                assert_eq!(sender.live_bytes(), 0);
                assert_eq!(recipient.live_bytes(), width);
                recipient.release_value(&layout, slot).unwrap();
                assert_eq!(recipient.live_bytes(), 0);
                crate::vec::hew_vec_free_owned(v);
            }
        }
    }

    #[test]
    fn retried_transfer_discards_an_unfinished_leaf_range() {
        use crate::owned_value_budget::transfer::ValueTransfer;
        let sender = ValueOwner::new(Some(35));
        let recipient = ValueOwner::new(Some(35));
        let layout = vector_layout();
        // SAFETY: the vector stays pinned across both attempts. Each
        // successful acquisition corresponds to a physical reference.
        unsafe {
            let mut vector = crate::vec::hew_vec_new_with_elem_layout(
                &raw const crate::layout_intrinsics::hew_layout_val_string,
            );
            let text = hew_cabi::string::string_from_str("abc");
            crate::vec::hew_vec_push_owned_move(&raw mut vector, (&raw const text).cast());
            let slot = (&raw const vector).cast();
            sender.acquire_value(&layout, slot).unwrap().commit();
            let reserved = recipient.reserve_new(1).unwrap();
            let mut transfer = ValueTransfer::begin(
                Some(sender.clone()),
                Some(recipient.clone()),
                &raw const layout,
                slot,
            );
            assert_eq!(transfer.poll_prepare(), Err(HEAP_EXCEEDED));
            drop(reserved);
            // An unrelated admission of the same backing means the retry
            // will stop at its parent. The sender must still refund the text.
            let alias = crate::vec::hew_vec_clone_owned(vector);
            recipient.acquire_value(&layout, slot).unwrap().commit();
            transfer.acquire().unwrap();
            transfer.commit().unwrap();
            assert_eq!(sender.live_bytes(), 0);
            assert_eq!(recipient.live_bytes(), 35);
            recipient.release_value(&layout, slot).unwrap();
            crate::vec::hew_vec_free_owned(alias);
            recipient.release_value(&layout, slot).unwrap();
            crate::vec::hew_vec_free_owned(vector);
            assert_eq!(recipient.live_bytes(), 0);
        }
    }

    #[test]
    fn moved_input_stays_owned_until_the_private_result_is_adopted() {
        let owner = ValueOwner::new(Some(14));
        let text_layout = &crate::layout_intrinsics::hew_layout_val_string;
        // SAFETY: real string/vector values match their retained descriptors.
        unsafe {
            let text = hew_cabi::string::string_from_str("retain");
            owner
                .acquire_value(text_layout, (&raw const text).cast())
                .unwrap()
                .commit();
            let input = HewManagedInput {
                layout: text_layout,
                slot: (&raw const text).cast(),
                copies: 0,
                consume: 1,
            };
            let permit = MaterializationPermit::prepare(owner.clone(), 8, &[input]).unwrap();
            assert_eq!(owner.live_bytes(), 6);
            let mut value = crate::vec::hew_vec_new_with_elem_layout_capacity(text_layout, 1);
            crate::vec::hew_vec_push_owned_move(
                &raw mut value,
                (&raw const text).cast_mut().cast(),
            );
            permit
                .commit(&vector_layout(), (&raw const value).cast())
                .unwrap();
            assert_eq!(owner.live_bytes(), 14);
            owner
                .release_value(&vector_layout(), (&raw const value).cast())
                .unwrap();
            assert_eq!(owner.live_bytes(), 0);
            crate::vec::hew_vec_free_owned(value);
        }
    }

    #[test]
    fn refused_private_capacity_preserves_the_original_input_and_charge() {
        let owner = ValueOwner::new(Some(13));
        let layout = &crate::layout_intrinsics::hew_layout_val_string;
        // SAFETY: this live string remains exclusively owned by the test.
        unsafe {
            let text = hew_cabi::string::string_from_str("retain");
            owner
                .acquire_value(layout, (&raw const text).cast())
                .unwrap()
                .commit();
            let input = HewManagedInput {
                layout,
                slot: (&raw const text).cast(),
                copies: 0,
                consume: 1,
            };
            assert!(matches!(
                MaterializationPermit::prepare(owner.clone(), 8, &[input]),
                Err(HEAP_EXCEEDED)
            ));
            assert_eq!(owner.live_bytes(), 6);
            owner
                .release_value(layout, (&raw const text).cast())
                .unwrap();
            hew_cabi::string::string_release(text);
        }
    }

    #[test]
    fn shallow_copies_share_one_charge_and_refuse_an_unaccounted_backing() {
        let owner = ValueOwner::new(Some(6));
        let layout = &crate::layout_intrinsics::hew_layout_val_string;
        let text = hew_cabi::string::string_from_str("shared");
        let foreign = hew_cabi::string::string_from_str("xy");
        let immortal = hew_cabi::string::string_from_str("x");
        super::super::with_value_owner(&Some(owner.clone()), || {
            // SAFETY: both source handles stay live; each successful account
            // acquisition is paired with a physical retain and a managed drop.
            unsafe {
                let acquire = |value: &*mut hew_cabi::string::HewString| {
                    hew_budget_acquire_alias(
                        core::ptr::null(),
                        layout,
                        core::ptr::from_ref(value).cast(),
                    )
                };
                assert_eq!(acquire(&text), 0);
                let first = crate::string::hew_string_clone(text);
                assert_eq!(acquire(&text), 0);
                let second = crate::string::hew_string_clone(text);
                assert_eq!(acquire(&foreign), HEAP_EXCEEDED);
                assert_eq!(acquire(&immortal), 0);
                let third = crate::string::hew_string_clone(immortal);
                assert_eq!(owner.live_bytes(), 6);
                crate::string::hew_string_drop_managed(third);
                crate::string::hew_string_drop_managed(first);
                assert_eq!(owner.live_bytes(), 6);
                crate::string::hew_string_drop_managed(second);
                assert_eq!(owner.live_bytes(), 0);
            }
        });
        // SAFETY: both original, uncharged source handles remain live.
        unsafe {
            hew_cabi::string::string_release(text);
            hew_cabi::string::string_release(foreign);
            hew_cabi::string::string_release(immortal);
        }
    }

    #[test]
    fn checked_string_literal_charges_its_payload_or_refuses_unbuilt() {
        let owner = ValueOwner::new(Some(6));
        let layout = &crate::layout_intrinsics::hew_layout_val_string;
        let mut out: *mut hew_cabi::string::HewString = core::ptr::null_mut();
        super::super::with_value_owner(&Some(owner.clone()), || {
            // SAFETY: literal bytes, string layout and output slot are valid.
            unsafe {
                assert_eq!(
                    hew_budget_string_literal(
                        core::ptr::null(),
                        b"budget".as_ptr(),
                        6,
                        layout,
                        &raw mut out
                    ),
                    0
                );
                assert_eq!(owner.live_bytes(), 6);
                let mut refused: *mut hew_cabi::string::HewString = core::ptr::null_mut();
                assert_eq!(
                    hew_budget_string_literal(
                        core::ptr::null(),
                        b"xy".as_ptr(),
                        2,
                        layout,
                        &raw mut refused
                    ),
                    HEAP_EXCEEDED
                );
                assert!(refused.is_null());
                let mut ascii: *mut hew_cabi::string::HewString = core::ptr::null_mut();
                assert_eq!(
                    hew_budget_string_literal(
                        core::ptr::null(),
                        b"x".as_ptr(),
                        1,
                        layout,
                        &raw mut ascii
                    ),
                    0
                );
                assert!(hew_cabi::string::string_is_immortal(ascii));
                assert_eq!(owner.live_bytes(), 6);
                crate::string::hew_string_drop_managed(ascii);
                crate::string::hew_string_drop_managed(out);
            }
        });
        assert_eq!(owner.live_bytes(), 0);
    }

    const REFUSED: i32 = 77;

    /// Models an authored `clone`: "bad" refuses, anything else gains a byte.
    unsafe extern "C" fn clone_longer(source: *const c_void, output: *mut c_void) -> i32 {
        // SAFETY: both slots hold one string carrier of this layout.
        unsafe {
            let text = hew_cabi::string::string_as_str(*source.cast());
            if text == "bad" {
                return REFUSED;
            }
            output
                .cast::<*mut hew_cabi::string::HewString>()
                .write(hew_cabi::string::string_from_str(&format!("{text}+")));
        }
        0
    }

    unsafe extern "C-unwind" fn drop_text(slot: *mut c_void) {
        // SAFETY: the caller owns the initialized string carrier in the slot.
        unsafe {
            crate::string::hew_string_drop_managed(
                slot.cast::<*mut hew_cabi::string::HewString>().read(),
            );
        }
    }

    fn authored_text_layout() -> HewValueLayout {
        let mut layout = crate::layout_intrinsics::hew_layout_val_string;
        layout.clone_fn = Some(clone_longer);
        layout.drop_fn = Some(drop_text);
        layout
    }

    #[test]
    fn a_copy_is_charged_for_what_its_clone_built_or_not_at_all() {
        let layout = authored_text_layout();
        // The source takes four bytes and its copy five.
        for (text, limit, status, live) in [
            ("text", 9, 0, 9),
            ("text", 8, HEAP_EXCEEDED, 4),
            ("bad", 9, REFUSED, 3),
        ] {
            let owner = ValueOwner::new(Some(limit));
            super::super::with_value_owner(&Some(owner.clone()), || {
                // SAFETY: the source stays owned here, and a copy is released
                // only when the call reports that it made one.
                unsafe {
                    let source = hew_cabi::string::string_from_str(text);
                    owner
                        .acquire_value(&layout, (&raw const source).cast())
                        .unwrap()
                        .commit();
                    let mut copy: *mut hew_cabi::string::HewString = core::ptr::null_mut();
                    assert_eq!(
                        hew_value_copy(
                            core::ptr::null(),
                            &raw const layout,
                            (&raw const source).cast(),
                            (&raw mut copy).cast(),
                        ),
                        status
                    );
                    assert_eq!(owner.live_bytes(), live);
                    if status == 0 {
                        crate::string::hew_string_drop_managed(copy);
                    }
                    crate::string::hew_string_drop_managed(source);
                }
            });
            assert_eq!(owner.live_bytes(), 0);
        }
    }

    #[test]
    fn a_refused_repeat_releases_its_elements_and_leaves_the_seed() {
        let element = authored_text_layout();
        let array_layout = vector_layout();
        // Three slots, the seed's four bytes and two five-byte copies.
        for (text, limit, status) in [
            ("text", 38, 0),
            ("text", 37, HEAP_EXCEEDED),
            ("bad", 38, REFUSED),
        ] {
            let owner = ValueOwner::new(Some(limit));
            super::super::with_value_owner(&Some(owner.clone()), || {
                // SAFETY: the seed moves into the array only on success, and
                // each owner is released exactly once.
                unsafe {
                    let seed = hew_cabi::string::string_from_str(text);
                    owner
                        .acquire_value(&element, (&raw const seed).cast())
                        .unwrap()
                        .commit();
                    let mut array = core::ptr::null_mut();
                    assert_eq!(
                        hew_array_repeat_checked(
                            core::ptr::null(),
                            &raw const array_layout,
                            &raw const element,
                            (&raw const seed).cast(),
                            3,
                            &raw mut array,
                        ),
                        status
                    );
                    if status == 0 {
                        assert_eq!((*array).len, 3);
                        assert_eq!(owner.live_bytes(), limit);
                        crate::vec::hew_vec_free_owned(array);
                    } else {
                        assert!(array.is_null());
                        assert_eq!(owner.live_bytes(), text.len() as u64);
                        crate::string::hew_string_drop_managed(seed);
                    }
                }
            });
            assert_eq!(owner.live_bytes(), 0);
        }
    }

    #[test]
    fn unpublished_result_refusal_cleans_without_inheriting_the_bounded_owner() {
        unsafe extern "C-unwind" fn drop_string(slot: *mut c_void) {
            // SAFETY: the cursor owns this initialized string carrier.
            unsafe {
                crate::string::hew_string_drop_managed(
                    slot.cast::<*mut hew_cabi::string::HewString>().read(),
                );
            };
        }
        let owner = ValueOwner::new(Some(6));
        let mut layout = crate::layout_intrinsics::hew_layout_val_string;
        layout.drop_fn = Some(drop_string);
        // SAFETY: each fresh string is published or transferred into one cursor.
        unsafe {
            let retained = hew_cabi::string::string_from_str("keep");
            owner
                .acquire_value(&layout, (&raw const retained).cast())
                .unwrap()
                .commit();
            let refused = hew_cabi::string::string_from_str("too large");
            let mut cleanup = core::ptr::null_mut();
            super::super::with_value_owner(&Some(owner.clone()), || {
                assert_eq!(
                    hew_budget_publish_value(
                        &raw const layout,
                        (&raw const refused).cast(),
                        &raw mut cleanup
                    ),
                    HEAP_EXCEEDED
                );
                assert!(!cleanup.is_null());
                crate::release_walker::hew_release_sync(cleanup);
            });
            assert_eq!(owner.live_bytes(), 4);
            let accepted = hew_cabi::string::string_from_str("xy");
            super::super::with_value_owner(&Some(owner.clone()), || {
                assert_eq!(
                    hew_budget_publish_value(
                        &raw const layout,
                        (&raw const accepted).cast(),
                        &raw mut cleanup
                    ),
                    0
                );
                assert!(cleanup.is_null());
                assert_eq!(owner.live_bytes(), 6);
                crate::string::hew_string_drop_managed(accepted);
                crate::string::hew_string_drop_managed(retained);
            });
            assert_eq!(owner.live_bytes(), 0);
        }
    }
}
