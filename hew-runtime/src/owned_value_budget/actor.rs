//! Construction adopts initialized state before any actor hook executes.

use super::transfer::ValueTransfer;
use super::{Acquisition, ManagedStorage};
use crate::coro_state::HewCoroState;
use crate::util::MutexExt;
use core::ffi::c_void;
use hew_cabi::managed::{
    visit_value, HewManagedFrameOperation, HewManagedStorageVisitor, HewManagedValueDescriptor,
};
use hew_cabi::value::{HewTypeOwnershipKind, HewValueLayout};

/// Everything a spawn hands to the new actor: the fields it sets, and the
/// arguments that `init` will consume. They move as one value, so a refusal
/// leaves all of them with the spawner.
#[derive(Debug)]
struct Inputs {
    state: HewManagedFrameOperation,
    arguments: *const HewManagedFrameOperation,
    count: usize,
}

unsafe extern "C" fn visit_inputs(
    slot: *const c_void,
    visitor: *const HewManagedStorageVisitor,
) -> i32 {
    // SAFETY: `ConstructionBudget` pins these inputs, and its constructor the
    // rows they name, until the transfer ends.
    unsafe {
        let inputs = &*slot.cast::<Inputs>();
        let arguments = if inputs.count == 0 {
            &[][..]
        } else {
            core::slice::from_raw_parts(inputs.arguments, inputs.count)
        };
        for input in core::iter::once(&inputs.state).chain(arguments) {
            let status = visit_value(&*input.layout, input.slot, visitor);
            if status != 0 {
                return status;
            }
        }
    }
    0
}

static INPUTS: HewManagedValueDescriptor = HewManagedValueDescriptor {
    slot_bytes: 0,
    visit: Some(visit_inputs),
};

const INPUTS_LAYOUT: HewValueLayout = HewValueLayout {
    size: size_of::<Inputs>(),
    align: align_of::<Inputs>(),
    ownership_kind: HewTypeOwnershipKind::LayoutManaged,
    clone_fn: None,
    drop_fn: None,
    release_start: None,
    code_owner: core::ptr::null(),
    managed: &raw const INPUTS,
};

#[derive(Debug)]
pub(crate) struct ConstructionBudget {
    // The transfer ends before the inputs that it walks.
    transfer: ValueTransfer,
    backing: Option<Acquisition>,
    _inputs: Option<Box<Inputs>>,
}
// SAFETY: construction pins state; the budget mutex serializes preparation.
unsafe impl Send for ConstructionBudget {}

/// Report that `actor` can't hold what it was given.
fn heap_exceeded(actor: u64) -> *mut crate::fault::HewFault {
    crate::tracing::record_substrate_event(
        actor,
        crate::tracing::SPAN_MAX_HEAP_EXCEEDED,
        crate::internal::types::HEW_TRAP_HEAP_EXCEEDED,
    );
    crate::fault::hew_fault_new(crate::internal::types::HEW_TRAP_HEAP_EXCEEDED)
}

/// Poll the handoff of the initial state and of the arguments for `init`
/// before init/start can execute. Returns 0 pending, 1 ready, 2 refused with an
/// owned checked fault. A refused spawn still owns its arguments.
/// # Safety
/// The constructor uniquely owns its invocation and keeps the actor reserved.
/// `arguments` names `count` initialized values. The rows and the values stay
/// live and unchanged until the result is not pending.
#[no_mangle]
/// # Panics
/// Panics if a reserved native actor lacks required construction metadata.
pub unsafe extern "C" fn hew_actor_prepare_managed_state(
    token: crate::lifetime::local_handles::HewLocalPidId,
    construction: *mut HewCoroState,
    arguments: *const HewManagedFrameOperation,
    count: usize,
    fault: *mut *mut crate::fault::HewFault,
) -> i32 {
    let Some(pin) = crate::lifetime::live_actors::pin_actor(token) else {
        return 2;
    };
    // SAFETY: reservation and registry guard pin state and its descriptor.
    unsafe {
        let actor = pin.actor();
        let native = actor.native.as_ref().expect("native actor");
        let cleanup = &native.cleanup;
        if cleanup.state_source_owner.lock_or_recover().is_none() {
            return 1;
        }
        let mut pending = native.construction_budget.lock_or_recover();
        if pending.is_none() {
            let layout_pointer = cleanup
                .state_layout
                .load(std::sync::atomic::Ordering::Acquire);
            let layout = &*layout_pointer;
            let bytes = (*layout.managed).slot_bytes;
            let backing = if let Some(owner) = &cleanup.value_owner {
                if let Ok(guard) = owner.acquire(&[ManagedStorage {
                    identity: actor.state as usize,
                    bytes,
                }]) {
                    Some(guard)
                } else {
                    drop(pending);
                    *fault = heap_exceeded(actor.id);
                    return 2;
                }
            } else {
                None
            };
            let source = cleanup
                .state_source_owner
                .lock_or_recover()
                .as_ref()
                .unwrap()
                .clone();
            // The state alone needs no wrapper, and most actors start without
            // arguments.
            let inputs = (count != 0).then(|| {
                Box::new(Inputs {
                    state: HewManagedFrameOperation {
                        layout: layout_pointer,
                        slot: actor.state,
                    },
                    arguments,
                    count,
                })
            });
            let inputs_layout = INPUTS_LAYOUT;
            let (layout, slot) = inputs.as_deref().map_or(
                (layout_pointer.cast_const(), actor.state.cast_const()),
                |inputs| (&raw const inputs_layout, (&raw const *inputs).cast()),
            );
            let mut transfer =
                ValueTransfer::begin(source, cleanup.value_owner.clone(), layout, slot);
            transfer.set_destination_actor(pin.as_ptr());
            transfer.set_waker(crate::wake::OwnedWaker::retain(
                &*crate::coro_state::hew_coro_state_waker(construction),
            ));
            *pending = Some(ConstructionBudget {
                transfer,
                backing,
                _inputs: inputs,
            });
        }
        match pending.as_mut().unwrap().transfer.poll_prepare() {
            Ok(false) => 0,
            Ok(true) => {
                let prepared = pending.take().unwrap();
                if prepared.transfer.commit().is_err() {
                    // The spawner's account can't describe what it gives, and
                    // nothing has moved yet.
                    *fault = heap_exceeded(actor.id);
                    return 2;
                }
                if let Some(backing) = prepared.backing {
                    backing.commit();
                    cleanup
                        .state_backing_charged
                        .store(true, std::sync::atomic::Ordering::Release);
                }
                cleanup.state_source_owner.lock_or_recover().take();
                (*construction)
                    .execution_mut()
                    .value_owner
                    .clone_from(&cleanup.value_owner);
                1
            }
            Err(_) => {
                pending.take();
                drop(pending);
                *fault = heap_exceeded(actor.id);
                2
            }
        }
    }
}
