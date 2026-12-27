//! Managed heap DAG traversal for [`hew_codec::json_value::JsonValue`].

use core::ffi::c_void;
use hew_cabi::managed::{
    HewManagedStorageVisitor, HewManagedWalkKind, DESCEND, HEAP_EXCEEDED, SKIP_DESCENDANTS,
    UNDESCRIBED,
};
pub(super) use hew_codec::json_value::{
    parse as parse_json, to_string as stringify_json, JsonArray, JsonObject, JsonStr, JsonValue,
    INLINE_STR_CAP,
};

unsafe fn emit_backing(
    visitor: &HewManagedStorageVisitor,
    identity: *const c_void,
    bytes: u64,
) -> Result<bool, i32> {
    // SAFETY: the caller retains visitor and its context for this synchronous walk.
    match unsafe { (visitor.storage)(visitor.context, identity, bytes) } {
        DESCEND => Ok(true),
        SKIP_DESCENDANTS => Ok(false),
        failure => Err(failure),
    }
}

unsafe fn visit_str_backing(visitor: &HewManagedStorageVisitor, text: &JsonStr) -> Result<(), i32> {
    if let Some((identity, bytes)) = text.heap_storage() {
        // SAFETY: visitor and context are live; identity is an opaque backing key.
        let _ = unsafe { emit_backing(visitor, core::ptr::without_provenance(identity), bytes) }?;
    }
    Ok(())
}

/// Visit the shared backing(s) owned by a [`JsonValue`] node (excluding any
/// outer `HewJsonValue` handle box).
///
/// # Safety
/// `visitor` and its context must remain live throughout this synchronous call.
pub(super) unsafe fn visit_node_backings(
    visitor: &HewManagedStorageVisitor,
    node: &JsonValue,
) -> Result<(), i32> {
    match node {
        JsonValue::Null | JsonValue::Bool(_) | JsonValue::Number(_) => Ok(()),
        JsonValue::String(s) => {
            // SAFETY: visitor and context remain live.
            unsafe { visit_str_backing(visitor, s) }
        }
        JsonValue::Array(arr) => {
            if let Some(identity) = arr.backing_identity() {
                let bytes = arr.shallow_bytes().ok_or(HEAP_EXCEEDED)?;
                // SAFETY: visitor and context remain live; identity is an opaque backing key.
                if unsafe { emit_backing(visitor, core::ptr::without_provenance(identity), bytes) }?
                {
                    for elem in arr.as_slice() {
                        // SAFETY: visitor and context remain live.
                        unsafe { visit_node_backings(visitor, elem) }?;
                    }
                }
            }
            Ok(())
        }
        JsonValue::Object(obj) => {
            if let Some(identity) = obj.backing_identity() {
                let bytes = obj.shallow_bytes().ok_or(HEAP_EXCEEDED)?;
                // SAFETY: visitor and context remain live; identity is an opaque backing key.
                if unsafe { emit_backing(visitor, core::ptr::without_provenance(identity), bytes) }?
                {
                    for (k, v) in obj.iter() {
                        // SAFETY: visitor and context remain live.
                        unsafe { visit_str_backing(visitor, k) }?;
                        // SAFETY: visitor and context remain live.
                        unsafe { visit_node_backings(visitor, v) }?;
                    }
                }
            }
            Ok(())
        }
    }
}

/// Visit one `HewJsonValue` handle and its shared-subtree backing graph.
///
/// # Safety
/// `visitor` (if non-null) and its context must remain live throughout this call.
pub(super) unsafe fn visit_json_handle(
    handle_ptr: *const c_void,
    node: &JsonValue,
    visitor: *const HewManagedStorageVisitor,
) -> i32 {
    // SAFETY: caller supplies a valid visitor or null.
    let Some(visitor) = (unsafe { visitor.as_ref() }) else {
        return UNDESCRIBED;
    };
    let Some(handle_bytes) = node.handle_self_bytes() else {
        return HEAP_EXCEEDED;
    };
    // A semantic copy allocates a fresh handle box (`null` identity in
    // `ClonePlan`) while retaining the existing shared inner backing identities.
    let handle_identity = if visitor.kind == HewManagedWalkKind::ClonePlan {
        core::ptr::null()
    } else {
        handle_ptr
    };
    // SAFETY: visitor and context remain live.
    match unsafe { emit_backing(visitor, handle_identity, handle_bytes) } {
        Ok(true) => {
            // SAFETY: visitor and context remain live throughout subtree traversal.
            match unsafe { visit_node_backings(visitor, node) } {
                Ok(()) => 0,
                Err(status) => status,
            }
        }
        Ok(false) => 0,
        Err(status) => status,
    }
}
