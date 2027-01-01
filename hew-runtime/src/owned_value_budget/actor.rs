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

/// Everything a spawn hands over: the fields it sets in the state of a new
/// actor, and the arguments that `init` or a supervisor will consume. They move
/// as one value, so a refusal leaves all of them with the spawner.
#[derive(Debug)]
struct Inputs {
    state: Option<HewManagedFrameOperation>,
    arguments: *const HewManagedFrameOperation,
    count: usize,
    cells: Option<crate::rc::HeldCells>,
}

unsafe extern "C" fn visit_inputs(
    slot: *const c_void,
    visitor: *const HewManagedStorageVisitor,
) -> i32 {
    // SAFETY: the transfer's owner pins these inputs, and the constructor the
    // rows they name, until the transfer ends.
    unsafe {
        let inputs = &*slot.cast::<Inputs>();
        let arguments = if inputs.count == 0 {
            &[][..]
        } else {
            core::slice::from_raw_parts(inputs.arguments, inputs.count)
        };
        for input in inputs.state.iter().chain(arguments) {
            let status = visit_value(&*input.layout, input.slot, visitor);
            if status != 0 {
                return status;
            }
        }
        inputs
            .cells
            .as_ref()
            .map_or(0, |cells| cells.visit(visitor))
    }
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
            // arguments or cells.
            let cells = (!cleanup.rc.is_empty()).then(|| cleanup.rc.hold_all());
            let inputs = (count != 0 || cells.is_some()).then(|| {
                Box::new(Inputs {
                    state: Some(HewManagedFrameOperation {
                        layout: layout_pointer,
                        slot: actor.state,
                    }),
                    arguments,
                    count,
                    cells,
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

/// The arguments of a supervisor or of a member of its `children` set, on
/// their way out of the starter's account.
#[derive(Debug)]
pub struct HewSupervisorHandoff {
    // The transfer ends before the inputs that it walks.
    transfer: ValueTransfer,
    _inputs: Box<Inputs>,
}

/// Take what a supervisor will keep out of the account of the code that starts
/// it. The supervisor outlives that code, hands its arguments to every
/// incarnation of a child, and releases them on any thread, so they belong to
/// no actor: [`crate::supervisor`] reads and releases them outside every
/// account, and each child takes its own copy into its own account.
///
/// Returns 0 while a value is busy and 1 when the arguments have left.
/// # Safety
/// `state` is the live invocation that owns the `count` initialized values of
/// `arguments`. The rows and the values stay live and unchanged, and `pending`
/// keeps what this call stores in it, until the result is 1. `pending` is null
/// at the first call.
/// # Panics
/// Panics if a value does not describe its storage, or its account does not
/// hold it: either is a fault in its layout.
#[no_mangle]
pub unsafe extern "C" fn hew_supervisor_handoff_poll(
    state: *const HewCoroState,
    arguments: *const HewManagedFrameOperation,
    count: usize,
    pending: *mut *mut HewSupervisorHandoff,
) -> i32 {
    // SAFETY: forwarded from the caller.
    unsafe {
        if (*pending).is_null() {
            let source = super::materialize::invocation_owner(state);
            if source.is_none() || count == 0 {
                return 1;
            }
            let inputs = Box::new(Inputs {
                state: None,
                arguments,
                count,
                cells: None,
            });
            let inputs_layout = INPUTS_LAYOUT;
            let mut transfer = ValueTransfer::begin(
                source,
                None,
                &raw const inputs_layout,
                (&raw const *inputs).cast(),
            );
            transfer.set_waker(crate::wake::OwnedWaker::retain(
                &*crate::coro_state::hew_coro_state_waker(state),
            ));
            pending.write(Box::into_raw(Box::new(HewSupervisorHandoff {
                transfer,
                _inputs: inputs,
            })));
        }
        match (**pending).transfer.poll_prepare() {
            Ok(false) => 0,
            Ok(true) => {
                let handoff = *Box::from_raw(pending.replace(core::ptr::null_mut()));
                handoff
                    .transfer
                    .commit()
                    .expect("a supervisor's arguments were charged to the code that starts it");
                1
            }
            Err(status) => panic!("a supervisor's arguments have no account ({status})"),
        }
    }
}
