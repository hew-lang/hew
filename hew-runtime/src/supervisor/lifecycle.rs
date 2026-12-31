//! Supervisor creation, start and stop.
#[allow(
    clippy::wildcard_imports,
    reason = "supervision shares one private contract"
)]
use super::*;
use crate::lifetime::local_handles::{self, HewLocalPidId};
use crate::supervision::{Event, Request, RoleIx};

/// Make a supervisor with no children yet, in the role `berth` names or as a
/// top-level one. Its tree knows it from here on.
pub(super) fn new_supervisor(
    strategy: c_int,
    max_restarts: u64,
    window_ns: u64,
    berth: Option<Berth>,
) -> *mut HewSupervisor {
    let restarts = match strategy {
        STRATEGY_ONE_FOR_ONE => crate::supervision::Strategy::OneForOne,
        STRATEGY_ONE_FOR_ALL => crate::supervision::Strategy::OneForAll,
        STRATEGY_REST_FOR_ONE => crate::supervision::Strategy::RestForOne,
        _ => {
            set_last_error("unknown supervisor strategy");
            return ptr::null_mut();
        }
    };
    let Some(handles) = local_handles::current_handles() else {
        set_last_error("supervisor construction requires a local handle authority");
        return ptr::null_mut();
    };
    let runtime_id = crate::platform::executor::current_runtime_id_or_default();
    let publication = match local_handles::begin_supervisor_publication_in(&handles) {
        Ok(publication) => publication,
        Err(error) => {
            set_last_error(format!("supervisor handle admission failed: {error:?}"));
            return ptr::null_mut();
        }
    };
    let Some(token) = local_handles::reserve_token() else {
        set_last_error("supervisor handle registration failed: no token is left");
        return ptr::null_mut();
    };
    let node = tree::node_id(token);
    let tree = berth
        .as_ref()
        .map_or_else(Tree::new, |berth| Arc::clone(berth.tree()));
    let book = Arc::new(RoleBook::new(Arc::clone(&tree), node));
    let completion = Arc::<crate::actor_native::NativeActorCompletion>::default();
    let parent = berth.as_ref().map(|berth| (berth.node(), berth.role));
    let ancestor = berth.as_ref().and_then(Berth::control);
    if let (Some(berth), Some(ancestor)) = (&berth, &ancestor) {
        ancestor.book().carry_on(berth.slot, &book);
    }
    if let Some(berth) = berth {
        let _ = completion.seat.set(Box::new(berth.seat(token)));
    }
    let raw = Box::into_raw(Box::new(HewSupervisor {
        handles: std::ptr::from_ref(&*handles),
        local_pid_id: token,
        type_name: None,
        actor_name: None,
        strategy,
        window_ns,
        constructing: AtomicBool::new(true),
        cancelled: AtomicBool::new(false),
        builder: Builder::default(),
        self_actor: AtomicPtr::new(ptr::null_mut()),
        roster: Mutex::new(SupervisorRoster::default()),
        completion: Arc::clone(&completion),
        book: Arc::clone(&book),
    })); // ALLOCATOR-PAIRING: GlobalAlloc
    if let Err(error) = publication.register_supervisor(runtime_id, token, raw, book, completion) {
        set_last_error(format!("supervisor handle registration failed: {error:?}"));
        // SAFETY: registration rolled back without publishing this pointer.
        drop(unsafe { Box::from_raw(raw) });
        return ptr::null_mut();
    }
    if let (Some(control), Some(ancestor)) =
        (local_handles::current_supervisor_control(token), ancestor)
    {
        control.inherit_stops(ancestor);
    }
    tree.report(Event::Created {
        node,
        parent,
        strategy: restarts,
        intensity: max_restarts,
        window: window_ns,
    });
    raw
}

/// Start the supervisor: its own actor builds the replacements its restarts
/// need.
///
/// # Safety
///
/// `sup` must be a live supervisor whose initial children are all in place.
pub(super) unsafe fn start_supervisor(sup: *mut HewSupervisor) -> bool {
    // SAFETY: forwarded from this function's contract.
    let supervisor = unsafe { &*sup };
    // A stop can begin as soon as construction is over; it waits for this.
    let Some(_pin) = local_handles::pin_current_supervisor(supervisor.local_pid_id) else {
        return false;
    };
    // The supervisor's own actor has no application handlers: it registers
    // only the system entry point, so a message a program sends to its handle
    // is freed unread.
    // SAFETY: it spawns with no state and no dispatch.
    let self_actor = unsafe { actor::hew_actor_spawn(ptr::null_mut(), 0, None) };
    if self_actor.is_null() {
        return false;
    }
    // SAFETY: no sender has the fresh actor's address yet. The zero size marks
    // the state, the supervisor itself, as not the actor's own.
    unsafe {
        actor::hew_actor_set_sys_dispatch(self_actor, Some(builder::supervisor_sys_dispatch));
        (*self_actor).state = sup.cast::<c_void>();
        // Construction is the only writer, and a child that names its
        // supervisor in a report reads `self_actor` first.
        (*sup).actor_name = (*sup)
            .type_name
            .clone()
            .map(|name| crate::actor_names::SupervisorName::register((*self_actor).id, name));
        (*sup).set_self_actor(self_actor);
    }
    {
        // A stop decided while this supervisor was constructing left it to
        // the construction, which finds it here or starts first.
        let _roster = supervisor.roster.lock_or_recover();
        if supervisor.cancelled.load(Ordering::Acquire) {
            return false;
        }
        supervisor.constructing.store(false, Ordering::Release);
    }
    if supervisor.place().is_none() {
        // SAFETY: the live supervisor stays valid until it is unregistered.
        unsafe { roots::hew_shutdown_register_supervisor(sup) };
    }
    supervisor.book.tree.report(Event::Started {
        node: supervisor.book.node,
    });
    true
}

/// Carry out the end its tree decided for the supervisor `token`, or raise it.
pub(super) fn end_node(token: HewLocalPidId, request: Request, failed: bool) {
    use crate::actor_native::EndCause;
    let Some(control) = local_handles::current_supervisor_control(token) else {
        return;
    };
    let completion = control.completion();
    if !completion.is_finished() {
        completion.begin(match (failed, request) {
            (true, _) => EndCause::Crash,
            (false, Request::Stop) => EndCause::Stop,
            (false, Request::Terminate) => EndCause::Terminate,
        });
    }
    if let Some(seat) = completion.seat.get().filter(|_| request == Request::Stop) {
        control.bound_stop(seat.stop_ns);
    }
    let pin = control.try_pin();
    if let Some(pin) = &pin {
        // SAFETY: the pin keeps the supervisor live.
        let sup = unsafe { &*pin.supervisor() };
        let roster = sup.roster.lock_or_recover();
        if sup.constructing.load(Ordering::Acquire) {
            // Its construction owns it, and rolls back what it has started.
            sup.cancelled.store(true, Ordering::Release);
            drop(roster);
            control.cancel_construction(crate::fault::HEW_FAULT_CANCELLED);
            return;
        }
        drop(roster);
        // A construction that failed stops what it started gracefully.
        if request == Request::Terminate && !control.rolled_back() {
            control.request_terminate();
        }
    } else if request == Request::Terminate {
        control.request_terminate();
    }
    drop(pin);
    drop(control);
    stop_local_supervisor(token);
}

/// Publish the claimed supervisor's teardown and return: it runs as
/// scheduled work, and whatever waits for the stop waits on the tree's
/// completion.
///
/// # Safety
///
/// The caller holds `sup`'s unique teardown claim; the pointer must not be
/// used after this call.
pub(crate) unsafe fn finish_claimed_supervisor(
    sup: *mut HewSupervisor,
    root_unregistered: bool,
    teardown: crate::lifetime::local_handles::SupervisorTeardownLease,
) {
    if !root_unregistered {
        // Unregister before handing the raw pointer on, so shutdown cannot
        // race this exact-once teardown owner.
        // SAFETY: `sup` is live and was registered when started.
        unsafe { roots::hew_shutdown_unregister_supervisor(sup) };
    }
    run_supervisor_teardown_hook_for_test();
    // SAFETY: teardown ownership is uniquely claimed by the caller.
    unsafe { teardown::publish_teardown(sup, teardown) };
}

/// Stop `sup` according to the outcome of its teardown claim.
///
/// The caller claims before cancelling: cancellation can complete a pending
/// restart construction as declined, and the declined restart starts a
/// token-owned root's own stop; claiming first leaves that stop nothing to win.
///
/// Returns false when the tree was handed back to runtime cleanup before, so
/// this stop leaves it there.
///
/// # Safety
///
/// `sup` must have been live when `claim` was taken. Only a won claim lets
/// this function touch it.
pub(crate) unsafe fn stop_supervisor_with_teardown_authority(
    sup: *mut HewSupervisor,
    teardown: crate::lifetime::local_handles::SupervisorTeardownLease,
    claim: crate::lifetime::local_handles::TeardownClaim,
) -> bool {
    use crate::lifetime::local_handles::TeardownClaim;
    match claim {
        TeardownClaim::Won => {}
        // A live owner may free the allocation at any moment; leave it alone.
        TeardownClaim::Held => return true,
        TeardownClaim::HandedBack => {
            // The owner gave the live top-level allocation back to canonical
            // cleanup and keeps its claim; the caller may have taken it from
            // the root set to get here. Restore the root, or nothing reclaims
            // it and the final actor sweep frees the self actor's borrowed
            // state as its own. Registration only records the pointer.
            // SAFETY: canonical cleanup owns the live allocation until it
            // consumes the restored root.
            unsafe { roots::hew_shutdown_register_supervisor(sup) };
            return false;
        }
    }
    request_supervisor_shutdown(sup);
    // Retire the public route before the teardown handoff, while leaving pin
    // reclamation to the owner after its constructor cleanup has completed.
    // SAFETY: the claimed teardown owner retains this parent through closure.
    if unsafe { begin_supervisor_access_close(sup) }.is_none() {
        // SAFETY: closure failed without consuming this claimed allocation.
        unsafe { return_supervisor_to_runtime_cleanup(sup) };
        return true;
    }
    // SAFETY: teardown ownership was claimed above and remains unique.
    unsafe { finish_claimed_supervisor(sup, false, teardown) };
    true
}

/// The top-level supervisor `book` belongs to has ended with its whole tree.
pub(crate) fn release_root(book: &RoleBook) -> Orders {
    book.tree.apply(Event::Released { node: book.node })
}

/// Ask for the end of a supervisor through its tree, which decides when it
/// takes effect (spec 5.3).
fn request_supervisor(token: HewLocalPidId, request: Request) {
    if let Some((owner, slot)) =
        local_handles::current_actor_role_owner_slot(token).filter(|(_, slot)| slot.nested)
    {
        role::role_request(owner, slot, request);
        return;
    }
    if let Some(control) = local_handles::current_supervisor_control(token) {
        control.book().tree.report(Event::RequestNode {
            node: tree::node_id(token),
            request,
        });
    }
}

/// Stop the supervisor and all its children.
///
/// # Safety
///
/// `sup` must be a live supervisor. The
/// pointer must not be used after this call.
#[no_mangle]
pub unsafe extern "C" fn hew_supervisor_stop(sup: *mut HewSupervisor) {
    cabi_guard!(sup.is_null());
    // SAFETY: the public raw-pointer contract guarantees a live supervisor.
    request_supervisor(unsafe { (*sup).local_pid_id }, Request::Stop);
}

/// Return the stable direct identity for one supervisor allocation.
///
/// # Safety
///
/// `sup` must be a live supervisor.
#[no_mangle]
pub unsafe extern "C" fn hew_supervisor_direct_id(
    sup: *mut HewSupervisor,
) -> crate::lifetime::local_handles::HewLocalPidId {
    if sup.is_null() {
        return crate::lifetime::local_handles::HewLocalPidId::INVALID;
    }
    // SAFETY: guaranteed by the caller.
    unsafe { (*sup).local_pid_id }
}

/// Request a graceful supervisor stop without waiting for whole-tree release.
#[no_mangle]
pub extern "C" fn hew_supervisor_stop_native(token: HewLocalPidId) {
    request_supervisor(token, Request::Stop);
}

/// Escalate a supervisor stop to forceful teardown without waiting.
#[no_mangle]
pub extern "C" fn hew_supervisor_terminate_native(token: HewLocalPidId) {
    request_supervisor(token, Request::Terminate);
}

/// Tear down the supervisor `token`, whose end has been decided.
pub(crate) fn stop_local_supervisor(token: HewLocalPidId) {
    let Some(pin) = local_handles::pin_current_supervisor(token) else {
        return;
    };
    let Some(teardown) = local_handles::begin_current_supervisor_teardown() else {
        return;
    };
    let sup = pin.supervisor();
    let control = pin.control();
    request_supervisor_shutdown(sup);
    // Close the direct route while this pin still protects the allocation.
    if local_handles::close_current_supervisor(&control) {
        run_supervisor_close_hook_for_test();
    }
    if claim_supervisor_teardown(sup) != local_handles::TeardownClaim::Won {
        return;
    }
    // SAFETY: the pin keeps the allocation live.
    let top_level = unsafe { (*sup).place() }.is_none();
    if top_level {
        // Runtime cleanup can no longer select this root for a competing
        // destructor.
        // SAFETY: as above.
        unsafe { roots::hew_shutdown_unregister_supervisor(sup) };
    }
    drop(pin);
    // Reclamation removes the registry's final control reference, which
    // runtime cleanup checks once the teardown lease is relinquished.
    drop(control);
    // SAFETY: this claimed the teardown while pinned and took the supervisor
    // out of the cleanup roots.
    unsafe { finish_claimed_supervisor(sup, true, teardown) };
}

// ── Failure reporting ───────────────────────────────────────────────────

/// A supervisor's display label: its type name and id.
pub(super) fn supervisor_label(sup: *const HewSupervisor) -> String {
    // SAFETY: callers keep the supervisor live for this read.
    let sup = unsafe { &*sup };
    let type_name = sup.type_name.as_deref().unwrap_or("supervisor");
    // SAFETY: the self actor belongs to the live supervisor.
    match unsafe { sup.self_actor().as_ref() } {
        Some(actor) => format!("{type_name}#{}", crate::pid::hew_pid_serial(actor.id)),
        None => type_name.to_owned(),
    }
}

/// Whether the actor type declared for a child slot is `#[background]`.
pub(crate) fn child_is_background(sup: *mut HewSupervisor, slot: u32) -> bool {
    let Ok(index) = usize::try_from(slot) else {
        return false;
    };
    // SAFETY: the caller's pin keeps the supervisor live; the roster is held
    // only to read the slot's dispatch.
    let roster = unsafe { &(*sup).roster }.lock_or_recover();
    roster
        .child_specs
        .get(index)
        .and_then(|spec| spec.dispatch)
        .is_some_and(|dispatch| crate::actor_names::is_background(dispatch as usize))
}

/// How the crash of the child in `slot` is named.
pub(super) fn role_label(sup: *mut HewSupervisor, slot: Slot) -> crate::exit_status::RoleLabel {
    let (path, background) = if slot.nested {
        let name = format!("supervisor[{}]", slot.index);
        (path_below(sup, name), false)
    } else {
        let index = i32::try_from(slot.index).unwrap_or(-1);
        (role_path(sup, index), child_is_background(sup, slot.index))
    };
    crate::exit_status::RoleLabel { path, background }
}

/// How `role` of the live supervisor `sup` is named.
pub(super) fn label_of(
    sup: *mut HewSupervisor,
    role: crate::supervision::RoleIx,
) -> Option<crate::exit_status::RoleLabel> {
    let slot = {
        // SAFETY: the caller keeps the supervisor live.
        let roster = unsafe { &(*sup).roster }.lock_or_recover();
        let actor = roster.child_specs.iter().position(|c| c.identity == role.0);
        let nested = || roster.nested.iter().position(|n| n.spec.identity == role.0);
        match actor {
            Some(index) => Slot::actor(u32::try_from(index).ok()?),
            None => Slot::nested(u32::try_from(nested()?).ok()?),
        }
    };
    Some(role_label(sup, slot))
}

/// A supervisor's identity, which no later supervisor takes, unlike its
/// address.
pub(crate) fn supervisor_identity(
    sup: *mut HewSupervisor,
) -> crate::lifetime::local_handles::HewLocalPidId {
    // SAFETY: the running child's supervisor is live while it runs, and the
    // identity is fixed at construction.
    unsafe { (*sup).local_pid_id }
}

/// The role path of a supervised child, outermost supervisor first:
/// `App#1/Workers#3/worker`.
pub(crate) fn role_path(sup: *mut HewSupervisor, child_index: i32) -> String {
    let child = usize::try_from(child_index).ok().and_then(|index| {
        // SAFETY: the running child's supervisor is live while it runs; the
        // roster is held only for short bookkeeping, never across a turn.
        let roster = unsafe { &(*sup).roster }.lock_or_recover();
        let spec = roster.child_specs.get(index)?;
        Some(child_name(spec.name, &format!("child[{index}]")))
    });
    path_below(
        sup,
        child.unwrap_or_else(|| format!("child[{child_index}]")),
    )
}

/// `path` below `sup` and every supervisor above it.
fn path_below(sup: *mut HewSupervisor, mut path: String) -> String {
    let mut current = sup;
    while !current.is_null() {
        path = format!("{}/{path}", supervisor_label(current));
        // SAFETY: a live supervisor's parent outlives it.
        current = unsafe { (*current).place() }.map_or(ptr::null_mut(), Seat::supervisor);
    }
    path
}

/// Report that `sup` exhausted its restart intensity on `role`: one line, the
/// give-up counter, and the unrecovered crash when nothing above it can
/// restart the subtree.
pub(super) fn report_giveup(sup: &HewSupervisor, role: RoleIx, restarts: u64) {
    let root = sup.place().is_none();
    let child = {
        let roster = sup.roster.lock_or_recover();
        roster
            .child_specs
            .iter()
            .position(|spec| spec.identity == role.0)
            .map(|index| child_name(roster.child_specs[index].name, &format!("child[{index}]")))
            .or_else(|| {
                let index = roster
                    .nested
                    .iter()
                    .position(|nested| nested.spec.identity == role.0)?;
                Some(format!("supervisor[{index}]"))
            })
            .unwrap_or_else(|| String::from("child"))
    };
    let outcome = if root { "stopping" } else { "escalating" };
    let window = if sup.window_ns.is_multiple_of(1_000_000_000) {
        format!("{}s", sup.window_ns / 1_000_000_000)
    } else {
        format!("{}ns", sup.window_ns)
    };
    crate::output::write(
        crate::output::Stream::Err,
        format!(
            "hew: supervisor {} [{}] giving up on child {child}: restart intensity {restarts} in {window} exceeded; {outcome}\n",
            supervisor_label(sup),
            supervisor_strategy_name(sup.strategy),
        )
        .as_bytes(),
    );
    crate::observe::record_supervisor_giveup();
    if root {
        crate::crash::note_unrecovered_crash();
    }
}
