//! In-place edits, which reserve a whole replacement tree before any owner
//! changes.

use super::{unboxed, DataValue, HewDataValue};
use hew_cabi::managed::HEAP_EXCEEDED;
use hew_cabi::string::{string_as_str, HewString};
use hew_codec::data_value::{PushPlan, SetPlan};
use hew_runtime::owned_value_budget::{
    current_owner, with_value_owner, BackingChange, ManagedStorage, ValueOwner,
};

enum EditPlan {
    Object(SetPlan),
    Array(PushPlan),
}

impl EditPlan {
    fn new(destination: &DataValue, key: Option<&str>, child: &DataValue) -> Option<Self> {
        match (destination, key) {
            (DataValue::Object(fields), Some(key)) => {
                Some(Self::Object(fields.plan_set(key, child)))
            }
            (DataValue::Array(items), None) => items.plan_push(child).map(Self::Array),
            _ => unreachable!("the receiver's kind was checked"),
        }
    }

    fn planned_payload(&self) -> Option<u64> {
        match self {
            Self::Object(plan) => plan.planned_payload(),
            Self::Array(plan) => plan.planned_payload(),
        }
    }
}

fn storage(value: *const HewDataValue, tree: &DataValue) -> Result<ManagedStorage, i32> {
    Ok(ManagedStorage {
        identity: value as usize,
        bytes: tree.payload_bytes(false).ok_or(HEAP_EXCEEDED)?,
    })
}

fn admit(
    owner: &ValueOwner,
    destination: ManagedStorage,
    child: ManagedStorage,
    plan: &EditPlan,
) -> Result<Option<BackingChange>, i32> {
    crate::managed_tree::replacement(
        Some(owner),
        &[(destination, true), (child, true)],
        plan.planned_payload(),
    )
}

/// Move `child` into `destination`. A refused budget changes nothing and leaves
/// `child` with the caller; every other call consumes it.
///
/// # Safety
/// `destination` is null or exclusively borrowed, `child` is null or one
/// unique owner, and `status` is writable.
unsafe fn edit(
    destination: *mut HewDataValue,
    key: Option<&str>,
    child: *mut HewDataValue,
    status: *mut i32,
) {
    // SAFETY: the caller supplies a writable status slot.
    unsafe { status.write(0) };
    // SAFETY: the caller supplies null or a live child, borrowed until commit.
    let Some(child_tree) = (unsafe { child.as_ref() }).map(|child| &child.inner) else {
        return;
    };
    // SAFETY: the caller supplies null or a live receiver, borrowed until commit.
    let receiver = unsafe { destination.as_ref() }
        .map(|value| &value.inner)
        .filter(|tree| {
            matches!(
                (tree, key),
                (DataValue::Object(_), Some(_)) | (DataValue::Array(_), None)
            )
        });
    let Some(receiver) = receiver else {
        // SAFETY: the call still consumes its owned child.
        unsafe { hew_data_free_managed(child) };
        return;
    };
    let planned = EditPlan::new(receiver, key, child_tree)
        .ok_or(HEAP_EXCEEDED)
        .and_then(|plan| {
            let permit = match current_owner() {
                Some(owner) => admit(
                    &owner,
                    storage(destination, receiver)?,
                    storage(child, child_tree)?,
                    &plan,
                )?,
                None => None,
            };
            Ok((plan, permit))
        });
    let (plan, permit) = match planned {
        Ok(planned) => planned,
        Err(failure) => {
            // SAFETY: refusal leaves the receiver and the owned child intact.
            unsafe { status.write(failure) };
            return;
        }
    };
    // SAFETY: admission commits the transfer of this unique owner.
    let child = unsafe { unboxed(child) };
    // SAFETY: the caller exclusively borrows the receiver.
    match (&mut unsafe { &mut *destination }.inner, key, plan) {
        (DataValue::Object(fields), Some(key), EditPlan::Object(plan)) => {
            fields.apply_set(plan, key, child);
        }
        (DataValue::Array(items), None, EditPlan::Array(plan)) => items.apply_push(plan, child),
        _ => unreachable!("the plan was made for this receiver"),
    }
    if let Some(permit) = permit {
        permit.commit(destination as usize);
    }
}

/// Set an object's field to `child`. A receiver of another kind is unchanged.
///
/// # Safety
/// `object` is null or exclusively borrowed, `key` is a live managed string,
/// `child` is null or a unique owner, and `status` is writable. The call takes
/// `child` unless it writes a nonzero status.
#[no_mangle]
pub unsafe extern "C" fn hew_data_object_set_checked(
    object: *mut HewDataValue,
    key: *const HewString,
    child: *mut HewDataValue,
    status: *mut i32,
) {
    // SAFETY: the caller meets `edit`'s contract and lends the key.
    unsafe { edit(object, Some(string_as_str(key)), child, status) };
}

/// Append `child` to an array. A receiver of another kind is unchanged.
///
/// # Safety
/// `array` is null or exclusively borrowed, `child` is null or a unique owner,
/// and `status` is writable. The call takes `child` unless it writes a nonzero
/// status.
#[no_mangle]
pub unsafe extern "C" fn hew_data_array_push_checked(
    array: *mut HewDataValue,
    child: *mut HewDataValue,
    status: *mut i32,
) {
    // SAFETY: the caller meets `edit`'s contract.
    unsafe { edit(array, None, child, status) };
}

/// End a value's charge to the calling actor, then free it.
///
/// # Safety
/// `val` is null or a live owner in the current account.
///
/// # Panics
/// Aborts when the account never charged the value.
#[no_mangle]
pub unsafe extern "C" fn hew_data_free_managed(val: *mut HewDataValue) {
    // SAFETY: the caller retains the handle until it is released below.
    if let (Some(value), Some(owner)) = (unsafe { val.as_ref() }, current_owner()) {
        owner.release(&[storage(val, &value.inner).expect("a live value was charged")]);
    }
    with_value_owner(&None, || {
        // SAFETY: accounting has ended; this frees the physical owner.
        unsafe { super::hew_data_free(val) };
    });
}
