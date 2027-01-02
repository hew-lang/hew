//! Actor spawn machinery: opts, state adoption, and the `hew_actor_spawn*` C ABI.
#[allow(
    clippy::wildcard_imports,
    reason = "submodule split from a single large file; re-exports its parent scope"
)]
use super::*;
use crate::util::MutexExt;

/// Actor spawn options for [`hew_actor_spawn_opts`].
#[repr(C)]
#[derive(Debug)]
pub struct HewActorOpts {
    /// Pointer to initial state (deep-copied).
    pub init_state: *mut c_void,
    /// Size of `init_state` in bytes.
    pub state_size: usize,
    /// Dispatch function.
    pub dispatch: Option<HewDispatchFn>,
    /// Mailbox capacity (`-1` or `0` = unbounded).
    pub mailbox_capacity: i32,
    /// Overflow policy (see [`HewOverflowPolicy`]).
    pub overflow: i32,
    /// Optional coalesce key function.
    pub coalesce_match_fn: Option<mailbox::HewCoalesceMatchFn>,
    /// Fallback policy used when coalescing finds no key match.
    pub coalesce_fallback: i32,
    /// Messages per activation (`0` = default).
    pub budget: i32,
    /// Non-zero when the checker determined this actor participates in an
    /// actor-ref cycle. Not yet consumed by the runtime.
    pub cycle_capable: i32,
    /// Typed destructor for queued message payloads evicted before dispatch.
    pub message_drop_fn: Option<unsafe extern "C" fn(i32, *mut c_void, usize)>,
}

fn parse_overflow_policy(policy: i32) -> HewOverflowPolicy {
    match policy {
        x if x == HewOverflowPolicy::Block as i32 => HewOverflowPolicy::Block,
        x if x == HewOverflowPolicy::DropOld as i32 => HewOverflowPolicy::DropOld,
        x if x == HewOverflowPolicy::Fail as i32 => HewOverflowPolicy::Fail,
        x if x == HewOverflowPolicy::Coalesce as i32 => HewOverflowPolicy::Coalesce,
        _ => HewOverflowPolicy::DropNew,
    }
}

// ── Spawn ───────────────────────────────────────────────────────────────
// All spawn functions use native mailbox/scheduler and are not available on WASM.
// WASM actors are created through the bridge module instead.

fn actor_state_malloc(size: usize) -> *mut c_void {
    #[cfg(all(test, not(target_arch = "wasm32")))]
    {
        if should_fail_actor_state_alloc() {
            return ptr::null_mut();
        }
    }

    // SAFETY: `size` is forwarded to libc unchanged.
    crate::mem::buf_try_alloc(size)
}

/// Deep-copy `src` into a new sized-block buffer.
///
/// Returns null if `src` is null, `size` is 0, or allocation fails.
/// On allocation failure, sets `hew_last_error` with the details.
///
/// # Safety
///
/// `src` must point to at least `size` readable bytes.
pub(crate) unsafe fn deep_copy_state(src: *mut c_void, size: usize) -> *mut c_void {
    if src.is_null() || size == 0 {
        return ptr::null_mut();
    }
    // SAFETY: Caller guarantees `src` is readable for `size` bytes.
    unsafe {
        let dst = actor_state_malloc(size);
        if dst.is_null() {
            crate::set_last_error(format!(
                "OOM: failed to allocate {size} bytes for actor state copy"
            ));
            return ptr::null_mut();
        }
        ptr::copy_nonoverlapping(src.cast::<u8>(), dst.cast::<u8>(), size);
        dst
    }
}

/// A native crash hook borrows retained inputs through its release continuation.
pub type HewNativeCrashFn = hew_cabi::value::HewValueReleaseStart;

/// Configuration shared by the public actor spawn functions.
struct ActorSpawnConfig {
    initial_state: HewActorState,
    native: Option<crate::actor_native::NativeActor>,
    native_state_release: Option<hew_cabi::value::HewValueReleaseStart>,
    rejected_state_release: *mut *mut crate::release_walker::HewReleaseCursor,
    /// The generated `#[on(stop)]` sequence, installed before publication so
    /// no stop request can observe an actor without its hooks.
    terminate_fn: Option<unsafe extern "C-unwind" fn(*mut c_void)>,
    state_drop_fn: Option<unsafe extern "C" fn(*mut c_void)>,
    state_clone_fn: Option<HewStateCloneFn>,
    state: *mut c_void,
    state_size: usize,
    dispatch: Option<HewDispatchFn>,
    sys_dispatch: Option<HewSysDispatchFn>,
    mailbox: *mut c_void,
    budget: i32,
    coalesce_match_fn: Option<mailbox::HewCoalesceMatchFn>,
    /// Checker-derived cycle capability; not yet consumed.
    #[allow(
        dead_code,
        reason = "receiver-side ABI bit is staged for the Machine Lane B cycle-detection consumer"
    )]
    cycle_capable: bool,
    /// When true, `spawn_actor_internal` adopts `state` as a pre-built
    /// `malloc`-compatible clone (set by [`hew_actor_spawn_opts_adopt`]) and
    /// skips the second `deep_copy_state` that would create `init_state`.
    /// The actor's `init_state` slot is left null: the supervisor's spec
    /// holds the source-of-truth clone template, and direct-spawn restart
    /// paths must re-allocate via `state_clone_fn` rather than reading
    /// `actor.init_state`. Required to avoid byte-aliasing the cloned
    /// wrapper's owned fields with a sibling `init_state` byte-copy.
    adopt: bool,
}

unsafe fn free_spawn_mailbox(mailbox: *mut c_void) {
    let mb = mailbox.cast::<HewMailbox>();
    if !mb.is_null() {
        // SAFETY: `mb` came from the native mailbox constructors used by spawn.
        unsafe { mailbox::hew_mailbox_free(mb) };
    }
}

/// Release spawn-owned inputs when actor construction fails before tracking.
///
/// # Safety
///
/// - `config.state` and `init_state` must be allocations owned by the spawn path,
///   or null.
/// - `config.mailbox` must be a mailbox pointer transferred to the spawn path, or null.
unsafe fn cleanup_failed_spawn(config: &ActorSpawnConfig, init_state: *mut c_void) {
    // SAFETY: caller guarantees these pointers are owned by the in-progress spawn.
    unsafe {
        if let Some(start) = config.native_state_release {
            if config.rejected_state_release.is_null() {
                if !config.state.is_null() {
                    if let Some(drop) = config.state_drop_fn {
                        drop(config.state);
                    }
                }
                crate::mem::buf_free(config.state);
            } else {
                config.rejected_state_release.write(
                    crate::release_walker::HewReleaseCursor::payload(
                        config.state,
                        config.state_size,
                        start,
                        true,
                    ),
                );
            }
        } else {
            if !config.state.is_null() {
                if let Some(drop) = config.state_drop_fn {
                    drop(config.state);
                }
            }
            crate::mem::buf_free(config.state);
        }
        if !init_state.is_null() {
            crate::mem::buf_free(init_state);
        }
        free_spawn_mailbox(config.mailbox);
    }
}

unsafe fn release_rejected_native_state(
    state: *mut c_void,
    size: usize,
    state_drop: unsafe extern "C" fn(*mut c_void),
    state_release: Option<hew_cabi::value::HewValueReleaseStart>,
    rejected_state_release: *mut *mut crate::release_walker::HewReleaseCursor,
    fault: *mut *mut crate::fault::HewFault,
    fault_code: i32,
) {
    // SAFETY: caller transfers rejected state ownership and writable optional out-pointers.
    unsafe {
        if let Some(start) = state_release {
            if !rejected_state_release.is_null() {
                rejected_state_release.write(crate::release_walker::HewReleaseCursor::payload(
                    state, size, start, true,
                ));
            } else if !state.is_null() {
                state_drop(state);
                crate::mem::buf_free(state);
            }
        } else if !state.is_null() {
            state_drop(state);
            crate::mem::buf_free(state);
        }
        if !fault.is_null() {
            *fault = crate::fault::hew_fault_new(fault_code);
        }
    }
}

/// A reserved actor identity and the packed, location-transparent `id` its
/// serial makes (see [`HewActor::spawn_serial`]).
#[derive(Clone, Copy)]
struct SpawnIdentity {
    id: u64,
    reservation: live_actors::Reservation,
}

/// Reserve the next spawn identity, or `None` when no serial or identity slot
/// is left. The caller turns the `None` into a failed spawn and returns any
/// reservation it does not publish.
fn next_spawn_actor_identity() -> Option<SpawnIdentity> {
    let reservation = live_actors::reserve_identity()?;
    Some(SpawnIdentity {
        id: crate::pid::next_actor_id(reservation.serial)
            .expect("identity serials fit the packed id"),
        reservation,
    })
}

fn build_spawned_actor(
    config: ActorSpawnConfig,
    identity: SpawnIdentity,
    init_state: *mut c_void,
) -> Box<HewActor> {
    Box::new(HewActor {
        sched_link_next: AtomicPtr::new(ptr::null_mut()),
        id: identity.id,
        state: config.state,
        state_size: config.state_size,
        dispatch: config.dispatch,
        mailbox: config.mailbox,
        actor_state: AtomicI32::new(config.initial_state as i32),
        budget: AtomicI32::new(config.budget),
        init_state,
        init_state_size: config.state_size,
        coalesce_match_fn: config.coalesce_match_fn,
        terminate_fn: config.terminate_fn,
        state_drop_fn: config.state_drop_fn,
        state_clone_fn: config.state_clone_fn,
        terminate_called: AtomicBool::new(false),
        terminate_finished: AtomicBool::new(false),
        dispatch_active: AtomicBool::new(false),
        error_code: AtomicI32::new(0),
        supervisor: ptr::null_mut(),
        supervisor_child_index: -1,
        priority: AtomicI32::new(HEW_PRIORITY_NORMAL),
        idle_count: AtomicI32::new(0),
        hibernation_threshold: AtomicI32::new(0),
        hibernating: AtomicI32::new(0),
        prof_messages_processed: AtomicU64::new(0),
        prof_processing_time_ns: AtomicU64::new(0),
        suspended_cont: AtomicPtr::new(ptr::null_mut()),
        cont_tag: AtomicI32::new(crate::internal::types::ContTag::Empty as i32),
        pending_wake: AtomicBool::new(false),
        suspended_reply_channel: AtomicPtr::new(std::ptr::null_mut()),
        suspended_cancel_token: AtomicPtr::new(std::ptr::null_mut()),
        // Stamp the spawning runtime's id. Native resolves the runtime this
        // spawn runs under (TLS-first via `rt_current`); single-runtime
        // programs always resolve `RuntimeId::DEFAULT`. The wasm cooperative
        // runtime is single-runtime by construction and has no `rt_current`,
        // so it stamps `DEFAULT` directly.
        runtime_id: owning_runtime_id(),
        runtime: crate::platform::executor::RuntimeHandle::current(),
        send_pin_count: AtomicU32::new(0),
        local_pid_id: crate::lifetime::local_handles::HewLocalPidId::INVALID,
        sys_dispatch: config.sys_dispatch,
        state_drop_consumed: AtomicBool::new(false),
        parked_ask_channel: AtomicPtr::new(std::ptr::null_mut()),
        checked_invocation: AtomicPtr::new(std::ptr::null_mut()),
        external_trap: crate::actor::ExternalTrap::new(),
        native: config.native,
        parse_errors: crate::parse_error_slot::ActorParseErrors::new(),
        state_lock: ActorStateLock::new(),
    })
}

/// Publish the reserved identity and liveness of a fully built actor, or
/// return the reservation when publication is refused.
unsafe fn finalize_spawned_actor(raw: *mut HewActor, identity: SpawnIdentity) -> bool {
    let actors = crate::platform::executor::current_live_actors();
    // SAFETY: caller guarantees `raw` is initialized with `runtime`.
    let runtime = unsafe { (*raw).runtime };
    // SAFETY: `runtime` points to the live owning runtime for the duration of spawn.
    let published = unsafe {
        crate::platform::executor::with_actor_runtime_handles(runtime, |handles| {
            let Some(handles) = handles else {
                crate::set_last_error("hew_actor_spawn: runtime handle authority unavailable");
                return false;
            };
            let publication = match handles.begin_publication() {
                Ok(publication) => publication,
                Err(error) => {
                    crate::set_last_error(format!(
                        "hew_actor_spawn: local handle publication failed: {error:?}"
                    ));
                    return false;
                }
            };
            // The lease is fresh, so this registration is its first.
            let token = publication
                .register_actor(
                    &actors,
                    identity.reservation,
                    identity.id,
                    (*raw).native_completion().cloned(),
                )
                .expect("a fresh publication lease registers one actor");
            // Initialize the complete semantic identity before publishing liveness.
            // SAFETY: raw is owned by this unpublished spawn and fully initialized.
            (*raw).local_pid_id = token;
            // A cancellation or rollback can admit a parked sender while
            // the receiver is idle, even before its first capacity poll.
            let mailbox = &*(*raw).mailbox.cast::<HewMailbox>();
            mailbox.bind_wait_receiver(live_actors::ActorIncarnation::of(raw));
            #[cfg(all(test, not(target_arch = "wasm32")))]
            run_spawn_publication_hook();
            // The reserved slot belongs to this spawn, so tracking cannot collide.
            // SAFETY: caller guarantees raw is valid and fully initialized.
            let tracked = live_actors::track_actor(raw);
            debug_assert!(tracked, "a reserved identity tracks its own actor");
            true
        })
    };
    if !published {
        actors.release_reservation(identity.reservation);
        return false;
    }
    crate::tracing::hew_trace_lifecycle(identity.id, crate::tracing::SPAN_SPAWN);
    true
}

/// Shared implementation for all native actor spawn functions.
///
/// # Safety
///
/// - `config.state` must be a deep-copied allocation (or null for zero-sized state).
/// - `config.mailbox` must be a valid mailbox pointer (already configured).
unsafe fn spawn_actor_internal(config: ActorSpawnConfig) -> *mut HewActor {
    // Adopt-state path (set by hew_actor_spawn_opts_adopt): `config.state` is
    // already an independently-owned deep clone (state_clone_fn output); skip
    // the second `deep_copy_state` and leave `init_state` null so the spec's
    // clone-template is the sole source-of-truth for future restarts. Avoids
    // byte-aliasing the cloned wrapper's owned fields with a sibling
    // `init_state` byte-copy.
    let init_state = if config.adopt {
        ptr::null_mut()
    } else {
        // SAFETY: Caller already deep-copied state; make a second copy for restart.
        unsafe { deep_copy_state(config.state, config.state_size) }
    };

    // OOM on the restart-state copy: free resources the caller transferred
    // ownership of and propagate the failure as null. Skipped on the adopt
    // path because we never allocated `init_state`.
    if !config.adopt && !config.state.is_null() && config.state_size > 0 && init_state.is_null() {
        // SAFETY: `config` still owns the transferred state/mailbox on this failure path.
        unsafe { cleanup_failed_spawn(&config, ptr::null_mut()) };
        return ptr::null_mut();
    }

    let Some(identity) = next_spawn_actor_identity() else {
        crate::set_last_error("hew_actor_spawn: actor identity space exhausted");
        // SAFETY: `config` still owns the transferred state/mailbox on this failure path.
        unsafe { cleanup_failed_spawn(&config, init_state) };
        return ptr::null_mut();
    };
    let rejected_state_release = config.rejected_state_release;
    let state_release = config.native_state_release;
    // SAFETY: the caller transfers a valid, still unpublished mailbox.
    unsafe { &*config.mailbox.cast::<mailbox::HewMailbox>() }
        .owner_type
        .store(
            config.dispatch.map_or(0, |dispatch| dispatch as usize),
            Ordering::Relaxed,
        );
    let actor = build_spawned_actor(config, identity, init_state);
    let raw = Box::into_raw(actor);
    // The single site that mints an actor box. Counted here, at the allocation
    // itself, so the balance in `actor_balance` is over the boxes the runtime
    // actually handed out (see that module for why exit status alone cannot
    // see a leaked actor).
    crate::actor_balance::record_actor_box_alloc();
    // SAFETY: `raw` comes from `Box::into_raw` and has not yet been tracked.
    if !unsafe { finalize_spawned_actor(raw, identity) } {
        // SAFETY: registration failed after liveness was rolled back; no caller
        // or scheduler can observe `raw`.
        unsafe {
            if !rejected_state_release.is_null() {
                if let Some(start) = state_release {
                    rejected_state_release.write(crate::release_walker::HewReleaseCursor::payload(
                        (*raw).state,
                        (*raw).state_size,
                        start,
                        true,
                    ));
                    (*raw).state = ptr::null_mut();
                    (*raw).state_drop_consumed.store(true, Ordering::Release);
                }
            }
            free_actor_resources(raw);
        };
        return ptr::null_mut();
    }
    raw
}

/// Spawn a new actor with an unbounded mailbox.
///
/// The initial state is deep-copied. The returned pointer must be freed
/// with [`hew_actor_free`]. Returns null on allocation failure
/// (details via [`hew_last_error`]).
///
/// # Safety
///
/// - `state` must point to at least `state_size` readable bytes, or be
///   null when `state_size` is 0.
/// - `dispatch` will be called from worker threads with the actor's
///   state pointer.
#[no_mangle]
pub unsafe extern "C" fn hew_actor_spawn(
    state: *mut c_void,
    state_size: usize,
    dispatch: Option<HewDispatchFn>,
) -> *mut HewActor {
    // SAFETY: Caller guarantees `state` validity.
    let actor_state = unsafe { deep_copy_state(state, state_size) };
    if !state.is_null() && state_size > 0 && actor_state.is_null() {
        return ptr::null_mut();
    }

    // SAFETY: hew_mailbox_new returns a valid pointer or null on OOM.
    let mailbox = unsafe { mailbox::hew_mailbox_new() };
    if mailbox.is_null() {
        if !actor_state.is_null() {
            // SAFETY: `actor_state` was allocated above by `deep_copy_state`.
            unsafe { crate::mem::buf_free(actor_state) };
        }
        return ptr::null_mut();
    }
    // SAFETY: mailbox pointer is valid.
    unsafe {
        mailbox::hew_mailbox_set_coalesce_config(mailbox, None, HewOverflowPolicy::DropOld);
    }

    // SAFETY: actor_state is a fresh deep-copy; mailbox is valid.
    unsafe {
        spawn_actor_internal(ActorSpawnConfig {
            initial_state: HewActorState::Idle,
            native: None,
            native_state_release: None,
            rejected_state_release: ptr::null_mut(),
            terminate_fn: None,
            state_drop_fn: None,
            state_clone_fn: None,
            state: actor_state,
            state_size,
            dispatch,
            sys_dispatch: None,
            mailbox: mailbox.cast(),
            budget: HEW_MSG_BUDGET,
            coalesce_match_fn: None,
            cycle_capable: false,
            adopt: false,
        })
    }
}

/// Spawn a new actor from a [`HewActorOpts`] struct.
///
/// Uses a bounded mailbox if `opts.mailbox_capacity > 0`.
///
/// # Safety
///
/// - `opts` must be a valid pointer to a [`HewActorOpts`].
/// - Same state/dispatch requirements as [`hew_actor_spawn`].
#[must_use]
pub unsafe extern "C" fn hew_actor_spawn_opts(opts: *const HewActorOpts) -> *mut HewActor {
    if opts.is_null() {
        return ptr::null_mut();
    }
    // SAFETY: Caller guarantees `opts` is valid.
    let opts = unsafe { &*opts };

    // SAFETY: Caller guarantees state validity.
    let actor_state = unsafe { deep_copy_state(opts.init_state, opts.state_size) };
    if !opts.init_state.is_null() && opts.state_size > 0 && actor_state.is_null() {
        return ptr::null_mut();
    }

    let mailbox = if opts.mailbox_capacity > 0 {
        let capacity = usize::try_from(opts.mailbox_capacity).unwrap_or(usize::MAX);
        let policy = parse_overflow_policy(opts.overflow);
        // SAFETY: Returns a valid pointer or null on OOM.
        unsafe { mailbox::hew_mailbox_new_with_policy(capacity, policy) }
    } else {
        // SAFETY: Returns a valid pointer or null on OOM.
        unsafe { mailbox::hew_mailbox_new() }
    };
    if mailbox.is_null() {
        if !actor_state.is_null() {
            // SAFETY: `actor_state` was allocated above by `deep_copy_state`.
            unsafe { crate::mem::buf_free(actor_state) };
        }
        return ptr::null_mut();
    }
    let coalesce_fallback = parse_overflow_policy(opts.coalesce_fallback);
    // SAFETY: mailbox pointer is valid.
    unsafe {
        mailbox::hew_mailbox_set_coalesce_config(
            mailbox,
            opts.coalesce_match_fn,
            coalesce_fallback,
        );
        mailbox::hew_mailbox_set_message_drop_fn(mailbox, opts.message_drop_fn);
    }

    let budget = if opts.budget > 0 {
        opts.budget
    } else {
        HEW_MSG_BUDGET
    };

    // SAFETY: actor_state is a fresh deep-copy; mailbox is valid.
    unsafe {
        spawn_actor_internal(ActorSpawnConfig {
            initial_state: HewActorState::Idle,
            native: None,
            native_state_release: None,
            rejected_state_release: ptr::null_mut(),
            terminate_fn: None,
            state_drop_fn: None,
            state_clone_fn: None,
            state: actor_state,
            state_size: opts.state_size,
            dispatch: opts.dispatch,
            sys_dispatch: None,
            mailbox: mailbox.cast(),
            budget,
            coalesce_match_fn: opts.coalesce_match_fn,
            cycle_capable: opts.cycle_capable != 0,
            adopt: false,
        })
    }
}

/// Spawn a new actor that adopts a pre-built deep-clone of its initial state.
///
/// Companion to [`hew_actor_spawn_opts`] for supervisor-restart and other
/// clone-aware spawn paths. The caller passes a freshly heap-allocated state
/// wrapper (`cloned_state`) — typically the return value of the actor's
/// codegen-emitted [`HewStateCloneFn`] — and this function consumes ownership
/// of that allocation, wiring it directly into the new actor's `state` slot
/// **without** an additional `deep_copy_state` (which would byte-alias the
/// cloned wrapper's owned fields) and **without**
/// allocating an `init_state` byte-copy alongside it.
///
/// `opts.init_state` is ignored on this path; the runtime reads only the
/// scalar opts (`state_size`, `dispatch`, mailbox/overflow/coalesce/budget,
/// cycle bit) and the adopted `cloned_state`.
///
/// **Ownership / failure**: on success, the returned actor owns
/// `cloned_state` (released via `state_drop_fn` + `buf_free` at teardown).
/// On failure (null return), this function performs a `buf_free` of
/// `cloned_state`. The caller's `state_drop_fn` is **not** invoked on the
/// failure path, so any owned heap fields inside the wrapper are leaked. The
/// supervisor restart path tolerates this because spawn failure here implies
/// system-wide OOM and the supervisor escalates.
///
/// Chosen over an `adopt_state: bool` field on `HewActorOpts` because the
/// LLVM codegen at `hew-codegen-rs/src/llvm.rs` builds the opts struct as a
/// fixed-shape 10-field literal — appending an `adopt_state` bit would read
/// uninitialized stack pad from codegen-emitted callers and spuriously
/// consume their borrowed `init_state` pointer (UAF). A separate ABI entry
/// is forward-compatible without touching codegen.
///
/// # Safety
///
/// - `opts` must be a valid pointer to a [`HewActorOpts`].
/// - `cloned_state` must be either null (when `state_size == 0`) or a
///   `malloc`-compatible heap allocation of exactly `opts.state_size` bytes
///   whose owned fields are independent deep clones (the
///   [`HewStateCloneFn`] contract).
/// - After this call returns, the caller MUST NOT free or otherwise touch
///   `cloned_state`; ownership has transferred.
pub unsafe extern "C" fn hew_actor_spawn_opts_adopt(
    opts: *const HewActorOpts,
    cloned_state: *mut c_void,
) -> *mut HewActor {
    if opts.is_null() {
        // Caller still owns `cloned_state`; we have no way to release it
        // safely (no state_drop_fn in scope), so we must not free it here.
        // Returning null with the pointer retained matches the precondition.
        return ptr::null_mut();
    }
    // SAFETY: Caller guarantees `opts` is valid.
    let opts = unsafe { &*opts };

    let mailbox = if opts.mailbox_capacity > 0 {
        let capacity = usize::try_from(opts.mailbox_capacity).unwrap_or(usize::MAX);
        let policy = parse_overflow_policy(opts.overflow);
        // SAFETY: Returns a valid pointer or null on OOM.
        unsafe { mailbox::hew_mailbox_new_with_policy(capacity, policy) }
    } else {
        // SAFETY: Returns a valid pointer or null on OOM.
        unsafe { mailbox::hew_mailbox_new() }
    };
    if mailbox.is_null() {
        if !cloned_state.is_null() {
            // SAFETY: matches this function's documented null-return ownership contract.
            unsafe { crate::mem::buf_free(cloned_state) };
        }
        return ptr::null_mut();
    }
    let coalesce_fallback = parse_overflow_policy(opts.coalesce_fallback);
    // SAFETY: mailbox pointer is valid.
    unsafe {
        mailbox::hew_mailbox_set_coalesce_config(
            mailbox,
            opts.coalesce_match_fn,
            coalesce_fallback,
        );
        mailbox::hew_mailbox_set_message_drop_fn(mailbox, opts.message_drop_fn);
    }

    let budget = if opts.budget > 0 {
        opts.budget
    } else {
        HEW_MSG_BUDGET
    };

    // SAFETY: cloned_state ownership has been transferred to us; mailbox is valid.
    unsafe {
        spawn_actor_internal(ActorSpawnConfig {
            initial_state: HewActorState::Idle,
            native: None,
            native_state_release: None,
            rejected_state_release: ptr::null_mut(),
            terminate_fn: None,
            state_drop_fn: None,
            state_clone_fn: None,
            state: cloned_state,
            state_size: opts.state_size,
            dispatch: opts.dispatch,
            sys_dispatch: None,
            mailbox: mailbox.cast(),
            budget,
            coalesce_match_fn: opts.coalesce_match_fn,
            cycle_capable: opts.cycle_capable != 0,
            adopt: true,
        })
    }
}

/// One compiler-selected periodic handler, shared by direct and supervised spawn.
#[repr(C)]
#[derive(Debug, Clone, Copy)]
pub struct HewNativePeriodicHandler {
    pub message: i32,
    pub interval_ns: u64,
}

/// Reserve actor identity and cleanup before init and start run.
///
/// # Panics
/// Panics if the native actor allocation loses its required completion owner.
///
/// # Safety
/// State is a unique malloc allocation of `size` bytes, with initialized
/// fields described by `state_drop` and `state_clone`. Callbacks and dispatch
/// remain valid for the actor's lifetime. The function consumes state on every
/// outcome. `stop_release` is null or the generated `#[on(stop)]` sequence,
/// which terminal cleanup runs once on the live state after a cooperative
/// stop, suspending as its hooks do, before the state is released. `fault`
/// is a writable, initially null fault slot. `construction` is the live, unique
/// constructor invocation and remains live until publication or rollback.
#[no_mangle]
#[allow(
    clippy::too_many_arguments,
    clippy::too_many_lines,
    reason = "private generated actor ABI publishes one complete state contract"
)]
pub unsafe extern "C" fn hew_actor_construct_native(
    state: *mut c_void,
    size: usize,
    dispatch: HewDispatchFn,
    state_drop: unsafe extern "C" fn(*mut c_void),
    state_clone: HewStateCloneFn,
    stop_release: Option<hew_cabi::value::HewValueReleaseStart>,
    capacity: i32,
    waiters: i32,
    overflow: i32,
    max_heap_bytes: u64,
    sys_dispatch: Option<HewSysDispatchFn>,
    native_crash: Option<HewNativeCrashFn>,
    fault: *mut *mut crate::fault::HewFault,
    coalesce_match: Option<mailbox::HewCoalesceMatchFn>,
    coalesce_fallback: i32,
    state_release: Option<hew_cabi::value::HewValueReleaseStart>,
    rejected_state_release: *mut *mut crate::release_walker::HewReleaseCursor,
    construction: *mut crate::coro_state::HewCoroState,
    has_heap_limit: u32,
    state_layout: *const hew_cabi::value::HewValueLayout,
) -> crate::lifetime::local_handles::HewLocalPidId {
    // SAFETY: generated code supplies an empty cursor output.
    if !rejected_state_release.is_null() {
        // SAFETY: generated code supplies a writable optional cursor output.
        unsafe { rejected_state_release.write(ptr::null_mut()) };
    }
    if construction.is_null() || capacity < 0 || waiters < 0 {
        // SAFETY: construction is invalid; release caller-owned state and fail closed.
        unsafe {
            release_rejected_native_state(
                state,
                size,
                state_drop,
                state_release,
                rejected_state_release,
                fault,
                crate::internal::types::HEW_TRAP_ACTOR_SEND_FAILED,
            );
        }
        return crate::lifetime::local_handles::HewLocalPidId::INVALID;
    }
    let ingress = crate::platform::executor::admit_external_work();
    if ingress.is_err() && !crate::program_end::main_can_spawn() {
        // SAFETY: publication was refused; the caller drains transferred state.
        unsafe {
            release_rejected_native_state(
                state,
                size,
                state_drop,
                state_release,
                rejected_state_release,
                fault,
                crate::internal::types::HEW_TRAP_ACTOR_SEND_FAILED,
            );
        }
        return crate::lifetime::local_handles::HewLocalPidId::INVALID;
    }
    // SAFETY: constructors return an owned native mailbox or null on OOM.
    let mailbox = unsafe {
        if capacity > 0 {
            mailbox::hew_mailbox_new_with_policy(
                usize::try_from(capacity).unwrap_or(usize::MAX),
                parse_overflow_policy(overflow),
            )
        } else {
            mailbox::hew_mailbox_new()
        }
    };
    if mailbox.is_null() {
        // SAFETY: mailbox allocation failed; release caller-owned state and fail closed.
        unsafe {
            release_rejected_native_state(
                state,
                size,
                state_drop,
                state_release,
                rejected_state_release,
                fault,
                crate::internal::types::HewError::ErrOom as i32,
            );
        }
        return crate::lifetime::local_handles::HewLocalPidId::INVALID;
    }
    // SAFETY: this actor has not been published yet.
    unsafe { (*mailbox).set_waiters(u32::try_from(waiters).expect("validated waiter bound")) };
    // Configure coalescing before the actor is published: no sender can reach
    // this mailbox yet, so the key matcher is in place for the first send.
    if coalesce_match.is_some() {
        // SAFETY: the constructor above returned a live mailbox.
        unsafe {
            mailbox::hew_mailbox_set_coalesce_config(
                mailbox,
                coalesce_match,
                parse_overflow_policy(coalesce_fallback),
            );
        }
    }
    let mut native = crate::actor_native::NativeActor::with_crash(native_crash);
    native.background = crate::actor_names::is_background(dispatch as usize);
    native.starts_in_background = in_background().unwrap_or(native.background);
    // SAFETY: generated code retains the source descriptor during construction;
    // acquire its independent actor owner before any scheduler publication.
    native.cleanup.code = unsafe { state_layout.as_ref() }.map(|layout| {
        // SAFETY: the constructing invocation retains the defining generation.
        unsafe { crate::code_owner::CodeRoot::acquire(layout.code_owner) }
    });
    if let Some(owner) =
        // SAFETY: construction remains live through publication.
        unsafe { construction.as_ref() }.and_then(|state| state.execution().rc_owner.clone())
    {
        native.cleanup.rc = owner;
    }
    native.cleanup.value_owner = crate::owned_value_budget::ValueOwner::for_actor(
        (has_heap_limit != 0).then_some(max_heap_bytes),
    );
    native
        .cleanup
        .state_layout
        .store(state_layout.cast_mut(), Ordering::Relaxed);
    // SAFETY: construction retains its invocation context through admission.
    *native.cleanup.state_source_owner.lock_or_recover() =
        Some(unsafe { crate::owned_value_budget::materialize::invocation_owner(construction) });
    native.cleanup.set_state_release(state_release);
    native.cleanup.set_stop_release(stop_release);
    // SAFETY: ownership and callbacks are supplied atomically before publication.
    let actor = unsafe {
        spawn_actor_internal(ActorSpawnConfig {
            initial_state: HewActorState::Constructing,
            native: Some(native),
            native_state_release: state_release,
            rejected_state_release,
            terminate_fn: None,
            state_drop_fn: Some(state_drop),
            state_clone_fn: Some(state_clone),
            state,
            state_size: size,
            dispatch: Some(dispatch),
            sys_dispatch,
            mailbox: mailbox.cast(),
            budget: HEW_MSG_BUDGET,
            coalesce_match_fn: coalesce_match,
            cycle_capable: false,
            adopt: true,
        })
    };
    if actor.is_null() {
        if !fault.is_null() {
            // SAFETY: the caller provides a writable empty fault slot.
            unsafe {
                *fault =
                    crate::fault::hew_fault_new(crate::internal::types::HewError::ErrOom as i32);
            };
        }
        crate::lifetime::local_handles::HewLocalPidId::INVALID
    } else {
        let raw_actor = actor;
        // SAFETY: construction owns its context and the new actor cannot dispatch.
        unsafe {
            let actor = &*raw_actor;
            // Compiled programs hold the actor only through handle values, so
            // the runtime frees it after its terminal cleanup unless a
            // supervisor adopts it first.
            live_actors::mark_runtime_owned(actor);
            if let Some(owner) = actor
                .native
                .as_ref()
                .and_then(|native| native.cleanup.value_owner.as_ref())
            {
                owner.bind_incarnation(raw_actor);
            }
            let construction = &mut *construction;
            let execution = construction.execution_mut();
            execution.actor_turn = live_actors::ActorIncarnation::of(raw_actor);
            if let Some(construction) = execution.construction() {
                construction.begin(execution.actor_turn);
            }
            if let Some(native) = actor.native.as_ref() {
                *native.construction.lock_or_recover() =
                    Some(crate::coro_state::RetainedCancellation::new(construction));
                if mailbox::mailbox_is_closed(actor.mailbox.cast()) {
                    native.cancel_construction(crate::fault::HEW_FAULT_CANCELLED);
                }
            }
            crate::lifetime::local_handles::hew_actor_handle_retain(actor.local_pid_id)
        }
    }
}

/// Publish a successfully initialized actor and enable its queued messages.
/// # Safety
/// The construction invocation still uniquely owns the actor's initialized state.
#[no_mangle]
pub unsafe extern "C" fn hew_actor_publish_native(
    token: crate::lifetime::local_handles::HewLocalPidId,
    periodic: *const HewNativePeriodicHandler,
    periodic_count: usize,
    construction: *mut crate::coro_state::HewCoroState,
    fault: *mut *mut crate::fault::HewFault,
) -> i32 {
    unsafe fn write_publish_fault(fault: *mut *mut crate::fault::HewFault, code: i32) {
        if !fault.is_null() {
            // SAFETY: caller supplies a writable fault output slot.
            unsafe { *fault = crate::fault::hew_fault_new(code) };
        }
    }

    if !fault.is_null() {
        // SAFETY: caller supplies a writable fault output slot; clear before failing or returning 0.
        unsafe { *fault = ptr::null_mut() };
    }
    if construction.is_null() {
        // SAFETY: caller-provided optional fault slot was checked above.
        unsafe { write_publish_fault(fault, crate::internal::types::HEW_TRAP_ACTOR_SEND_FAILED) };
        return 1;
    }
    let Some(pin) = live_actors::pin_actor(token) else {
        // SAFETY: caller-provided optional fault slot was checked above.
        unsafe {
            write_publish_fault(
                fault,
                crate::internal::types::HewError::ErrActorStopped as i32,
            );
        }
        return 1;
    };
    // The pin holds the actor; its constructor is the sole state owner.
    let raw = pin.as_ptr();
    let actor = pin.actor();
    let Some(native) = actor.native.as_ref() else {
        // SAFETY: caller-provided optional fault slot was checked above.
        unsafe {
            write_publish_fault(
                fault,
                crate::internal::types::HewError::ErrActorStopped as i32,
            );
        }
        return 1;
    };
    let mut registration = native.construction.lock_or_recover();
    // SAFETY: construction retains its context and the actor retains its mailbox.
    let cancelled = unsafe {
        crate::coro_state::cancel_requested(construction)
            || mailbox::mailbox_is_closed(actor.mailbox.cast())
    };
    if cancelled {
        if !fault.is_null() {
            // SAFETY: the constructor retains its live invocation and the
            // caller supplies a writable fault slot.
            unsafe {
                let code = crate::coro_state::hew_coro_state_cancel_code(construction);
                *fault = crate::fault::hew_fault_from_cancellation(construction, code);
            }
        }
        return 1;
    }
    let handlers = if periodic_count == 0 {
        &[]
    } else if periodic.is_null() {
        // SAFETY: caller-provided optional fault slot was checked above.
        unsafe {
            write_publish_fault(fault, crate::internal::types::HEW_TRAP_ACTOR_SEND_FAILED);
        }
        return 1;
    } else {
        // SAFETY: generated code provides this static descriptor slice.
        unsafe { std::slice::from_raw_parts(periodic, periodic_count) }
    };
    // SAFETY: the actor is pinned and undispatchable until publication.
    if !unsafe { crate::timer_periodic::start_actor_periodic(raw, handlers) } {
        // SAFETY: caller-provided optional fault slot was checked above.
        unsafe {
            write_publish_fault(fault, crate::internal::types::HewError::ErrOom as i32);
        }
        return 1;
    }
    // SAFETY: successful construction transfers the exact Rc list to the actor.
    unsafe {
        let execution = (*construction).execution_mut();
        execution.rc_owner = None;
        if let Some(construction) = execution.construction() {
            construction.end();
        }
    }
    // SAFETY: the constructor retains its live invocation.
    let hold = unsafe { &*construction }
        .execution()
        .adoption_hold()
        .cloned();
    registration.take();
    if let Some(hold) = hold {
        drop(registration);
        // A supervised child takes no turn its supervisor could not rule
        // on: the start that adopts it enables its queued messages.
        hold.hold(actor.local_pid_id);
        return 0;
    }
    actor
        .actor_state
        .swap(HewActorState::Idle as i32, Ordering::AcqRel);
    drop(registration);
    // SAFETY: the pin retains the actor and its mailbox.
    unsafe { wake_published(raw, actor) };
    0
}

/// Schedule the work a newly `Idle` actor received while it was constructed.
///
/// # Safety
/// `raw` is the live actor `actor` borrows.
unsafe fn wake_published(raw: *mut HewActor, actor: &HewActor) {
    // Producers that linked work during construction could not wake it.
    // Publish Idle before checking both lanes, then share their wake CAS;
    // a later producer either wins that CAS or finds its work scheduled.
    // SAFETY: the caller retains the actor and its mailbox.
    let pending = unsafe {
        mailbox::hew_mailbox_has_messages(actor.mailbox.cast()) != 0
            || mailbox::mailbox_is_closed(actor.mailbox.cast())
    };
    if pending || actor.external_trap.code().is_some() {
        // SAFETY: the caller pins the actor through its wake handoff.
        unsafe { finish_mailbox_enqueue(raw, actor) };
    }
}

/// The first turn of the actor a supervised child's body returns, held until
/// the supervisor has adopted the child or given it up. A child that ran
/// before its supervisor held it could end with no roster to report to, and
/// its start could not then say that it had run.
///
/// The body publishes the child last and returns. An actor it spawns for the
/// child's arguments is published earlier and cannot be told from the child
/// then, so it is held too, but only while nothing can wait on it: the hold
/// lets go of what it has when the body begins another construction, and
/// whenever the body's turn waits.
#[derive(Debug, Default)]
pub(crate) struct AdoptionHold {
    /// The role the body makes a child for, unless it starts a set member.
    role: Option<crate::supervisor::Berth>,
    /// The supervisor makes the child to answer a restart.
    replaces: bool,
    /// What [`in_background`] says of the turn that waits for the body, or
    /// `None` for a replacement, which no turn waits for.
    in_background: Option<bool>,
    held: std::sync::Mutex<Vec<crate::lifetime::local_handles::HewLocalPidId>>,
}

impl AdoptionHold {
    pub(crate) fn new(role: Option<crate::supervisor::Berth>, replaces: bool) -> Self {
        Self {
            role,
            replaces,
            in_background: if replaces { None } else { in_background() },
            held: std::sync::Mutex::default(),
        }
    }

    fn hold(&self, actor: crate::lifetime::local_handles::HewLocalPidId) {
        let actor = crate::lifetime::local_handles::hew_actor_handle_retain(actor);
        self.held.lock_or_recover().push(actor);
    }

    /// Enable the first turn of every held actor. The supervisor has adopted
    /// the child or is about to stop it, or the body is waiting.
    pub(crate) fn release(&self) {
        let held = std::mem::take(&mut *self.held.lock_or_recover());
        for token in held {
            if let Some(pin) = live_actors::pin_actor(token) {
                let actor = pin.actor();
                if actor
                    .actor_state
                    .compare_exchange(
                        HewActorState::Constructing as i32,
                        HewActorState::Idle as i32,
                        Ordering::AcqRel,
                        Ordering::Acquire,
                    )
                    .is_ok()
                {
                    // SAFETY: the pin retains the published actor and its mailbox.
                    unsafe { wake_published(pin.as_ptr(), actor) };
                }
            }
            crate::lifetime::local_handles::hew_actor_handle_release(token);
        }
    }
}

impl Drop for AdoptionHold {
    fn drop(&mut self) {
        self.release();
    }
}

thread_local! {
    /// The holds of the child bodies the running turn is inside, innermost
    /// last.
    static ADOPTING: std::cell::RefCell<Vec<std::sync::Arc<AdoptionHold>>> =
        const { std::cell::RefCell::new(Vec::new()) };
}

/// Whether only the turn of a `#[background]` actor waits for the running
/// code. An actor's construction holds up the turn that starts it, with
/// whatever its `init` forks. `None` in a replacement's body before its actor
/// exists: that actor's own declaration decides.
pub(crate) fn in_background() -> Option<bool> {
    if !crate::actor_names::has_background() {
        return Some(false);
    }
    let owner = crate::fault::owning_actor();
    if owner.is_none() {
        return ADOPTING.with_borrow(|holds| match holds.last() {
            Some(body) => body.in_background,
            None => Some(false),
        });
    }
    let pin = live_actors::pin_incarnation(owner);
    Some(pin.is_some_and(|pin| {
        let actor = pin.actor();
        actor.native.as_ref().is_some_and(|native| {
            let state = actor.actor_state.load(Ordering::Acquire);
            if state == HewActorState::Constructing as i32 {
                native.starts_in_background
            } else {
                native.background
            }
        })
    }))
}

/// Names a child body's hold on the running turn while the body runs.
pub(crate) struct Adopting(());

impl AdoptionHold {
    /// Enter a child's body, which runs until the guard drops.
    pub(crate) fn enter(self: &std::sync::Arc<Self>) -> Adopting {
        ADOPTING.with_borrow_mut(|holds| holds.push(std::sync::Arc::clone(self)));
        Adopting(())
    }

    /// The running turn is about to wait. Whatever its child bodies hold was
    /// published for a child's arguments, and the wait may be for it.
    pub(crate) fn release_for_wait() {
        ADOPTING.with_borrow(|holds| {
            for hold in holds {
                hold.release();
            }
        });
    }

    /// The role the running child body makes a child for.
    pub(crate) fn role_under_construction() -> Option<crate::supervisor::Berth> {
        ADOPTING.with_borrow(|holds| holds.last()?.role.clone())
    }

    /// The innermost role under construction inside a replacement's body.
    pub(crate) fn role_under_replacement() -> Option<crate::supervisor::Berth> {
        ADOPTING.with_borrow(|holds| {
            let replacement = holds.iter().rposition(|hold| hold.replaces)?;
            let mut inside = holds[replacement..].iter().rev();
            inside.find_map(|hold| hold.role.clone())
        })
    }

    /// Take the running turn's holds off the thread it parks on.
    pub(crate) fn take_for_park() -> Vec<std::sync::Arc<Self>> {
        ADOPTING.take()
    }

    /// Give a resumed turn its holds back.
    pub(crate) fn restore_after_park(holds: Vec<std::sync::Arc<Self>>) {
        ADOPTING.set(holds);
    }
}

impl Drop for Adopting {
    fn drop(&mut self) {
        ADOPTING.with_borrow_mut(Vec::pop);
    }
}

/// Return failed construction to the actor's ordinary terminal cleanup owner.
/// `fault` holds what failed it, which the constructor keeps and raises. A
/// failure is a crash to whoever links to or monitors the actor (spec 9.1.2);
/// a cancelled construction is not.
/// # Safety
/// Init/start have finished and no frame still borrows the actor's state.
/// `fault` is null or a readable slot holding null or a live fault.
#[no_mangle]
pub unsafe extern "C" fn hew_actor_abort_construction(
    token: crate::lifetime::local_handles::HewLocalPidId,
    construction: *mut crate::coro_state::HewCoroState,
    fault: *const *mut crate::fault::HewFault,
) {
    cabi_guard!(construction.is_null());
    let Some(pin) = live_actors::pin_actor(token) else {
        return;
    };
    // The pin holds the exclusively constructed actor.
    let raw = pin.as_ptr();
    let actor = pin.actor();
    let Some(native) = actor.native.as_ref() else {
        return;
    };
    native.construction.lock_or_recover().take();
    native.construction_budget.lock_or_recover().take();
    native.cleanup.set_stop_release(None);
    // SAFETY: the constructor lends its slot and keeps the fault it holds.
    let failure = unsafe { fault.as_ref().and_then(|fault| fault.as_ref()) }
        .and_then(crate::fault::HewFault::failure_code);
    if let Some(code) = failure {
        native.defer_terminal_notification(crate::actor::TerminalNotification::failed_start(
            live_actors::ActorIncarnation::from_parts(actor.id, actor.local_pid_id),
            code,
        ));
    }
    // SAFETY: construction relinquishes its Rc list and self identity before joining cleanup.
    unsafe {
        // Preserve crash disclosure for resources in the unpublished state.
        // The constructor keeps the diagnostic. Cancellation is a clean drop.
        if let Some(owner) = crate::coro_state::cleanup_fault_owner(construction) {
            crate::fault::note_actor_crash(owner);
        }
        let execution = (*construction).execution_mut();
        execution.rc_owner = None;
        execution.actor_turn = live_actors::ActorIncarnation::NONE;
        if let Some(construction) = execution.construction() {
            construction.end();
        }
        mailbox::mailbox_close_for_termination(actor.mailbox.cast());
    }
    crate::timer_periodic::cancel_all_timers_for_actor(raw);
    // Timer cancellation joins every winning fault handoff. The constructor
    // already owns its failure; rollback must not run a crash hook on it.
    actor.external_trap.discard();
    if let Some(native) = &actor.native {
        native.tell_refused();
    }
    actor
        .actor_state
        .store(HewActorState::Runnable as i32, Ordering::Release);
    crate::resume::sched_enqueue(raw);
}

/// Transfer one native message envelope through a stable actor incarnation.
///
/// # Safety
/// `envelope` is uniquely owned and transfers only on successful admission.
pub(crate) unsafe fn try_submit_native_envelope(
    token: crate::lifetime::local_handles::HewLocalPidId,
    message: i32,
    envelope: *mut crate::mailbox::HewMsgEnvelope,
    caller: crate::actor_caller::HewCallerStamp,
) -> crate::mailbox::SendOutcome {
    // SAFETY: sends have no reply reference; the envelope transfers on admission.
    unsafe {
        try_submit_native_request(
            token,
            message,
            envelope,
            std::ptr::null_mut(),
            false,
            caller,
            None,
        )
    }
}

/// Submit an envelope and optional reply sender reference to the exact target.
///
/// # Safety
/// Both unpublished references transfer only on successful admission.
pub(crate) unsafe fn try_submit_native_request(
    token: crate::lifetime::local_handles::HewLocalPidId,
    message: i32,
    envelope: *mut crate::mailbox::HewMsgEnvelope,
    reply: *mut c_void,
    obligated: bool,
    caller: crate::actor_caller::HewCallerStamp,
    capacity: Option<&mut mailbox::CapacityRegistration>,
) -> crate::mailbox::SendOutcome {
    // SAFETY: forwards the uniquely owned request and its optional reply.
    unsafe {
        submit_native_request(
            token, message, envelope, reply, obligated, false, caller, capacity, None,
        )
    }
}

/// Submit an envelope and capture the pinned target's [`ActorIncarnation`] in
/// the same pin so callers do not re-resolve `token` for wait-graph tracking.
///
/// # Safety
/// Both unpublished references transfer only on successful admission.
#[allow(
    clippy::too_many_arguments,
    reason = "forwards the admission contract plus target capture slot"
)]
pub(crate) unsafe fn try_submit_native_request_capturing_target(
    token: crate::lifetime::local_handles::HewLocalPidId,
    message: i32,
    envelope: *mut crate::mailbox::HewMsgEnvelope,
    reply: *mut c_void,
    obligated: bool,
    caller: crate::actor_caller::HewCallerStamp,
    capacity: Option<&mut mailbox::CapacityRegistration>,
    target_out: &mut Option<live_actors::ActorIncarnation>,
) -> crate::mailbox::SendOutcome {
    // SAFETY: forwards the uniquely owned request and its optional reply.
    unsafe {
        submit_native_request(
            token,
            message,
            envelope,
            reply,
            obligated,
            false,
            caller,
            capacity,
            Some(target_out),
        )
    }
}

pub(crate) unsafe fn submit_native_terminal(
    token: crate::lifetime::local_handles::HewLocalPidId,
    message: i32,
    envelope: *mut crate::mailbox::HewMsgEnvelope,
) -> crate::mailbox::SendOutcome {
    // SAFETY: the caller uniquely owns this terminal event envelope.
    unsafe {
        submit_native_request(
            token,
            message,
            envelope,
            std::ptr::null_mut(),
            true,
            true,
            crate::actor_caller::local_sender(),
            None,
            None,
        )
    }
}

#[allow(
    clippy::too_many_arguments,
    reason = "the admission boundary carries the checked request and its wake contract"
)]
unsafe fn submit_native_request(
    token: crate::lifetime::local_handles::HewLocalPidId,
    message: i32,
    envelope: *mut crate::mailbox::HewMsgEnvelope,
    reply: *mut c_void,
    obligated: bool,
    terminal: bool,
    caller: crate::actor_caller::HewCallerStamp,
    mut capacity: Option<&mut mailbox::CapacityRegistration>,
    target_out: Option<&mut Option<live_actors::ActorIncarnation>>,
) -> crate::mailbox::SendOutcome {
    // A synchronous submission has no call operation to attach its grant.
    // Preserve that authority in the queued envelope just like a waiting call.
    // SAFETY: the sender owns this envelope until admission succeeds.
    let Some(envelope_ref) = (unsafe { envelope.as_mut() }) else {
        return mailbox::SendOutcome::Oom;
    };
    let message = if reply.is_null() && envelope_ref.request.is_none() {
        let (admission, mapped) =
            crate::platform::host_io::RemoteAdmissionSlot::NONE.through_target(token, message);
        if admission.is_some() {
            envelope_ref.request = Some(std::sync::Arc::new(
                crate::request_state::RequestState::new(
                    crate::request_deadline::RequestDeadline::default(),
                    admission,
                ),
            ));
        }
        mapped
    } else {
        message
    };
    // Attachment termination is completion of work already admitted by its
    // owner. Ordinary root/external sends must finish publication before drain.
    // A target that is already gone is refused as closed even while the
    // program shuts down: what the target is says more than why the sender's
    // node stops admitting work.
    let ingress = (!terminal).then(crate::platform::executor::admit_external_work);
    let refused = matches!(ingress, Some(Err(())));
    crate::lifetime::local_handles::with_current_actor(token, |actor| {
        // SAFETY: this guard pins the exact actor incarnation and its mailbox.
        let a = unsafe { &*actor };
        // SAFETY: the actor pin retains the mailbox until publication finishes.
        let mailbox = unsafe { &*a.mailbox.cast::<HewMailbox>() };
        if let Some(slot) = target_out {
            // SAFETY: `actor` is live and pinned for this closure.
            *slot = Some(unsafe { live_actors::ActorIncarnation::of(actor) });
        }
        if actor_send_is_terminal(a) {
            return mailbox::SendOutcome::Closed;
        }
        if refused {
            return if role_is_gone(token) {
                mailbox::SendOutcome::Closed
            } else {
                mailbox::SendOutcome::ShuttingDown
            };
        }
        if let Some(entry) = capacity.as_deref_mut() {
            entry.subscribe(mailbox);
        }
        // Reserve receiver cleanup before queue publication or policy disposal.
        // SAFETY: the send pin retains this receiver and the envelope is unpublished.
        if !unsafe { crate::cow_envelope::bind_receiver(envelope, a) } {
            return mailbox::SendOutcome::Closed;
        }
        // SAFETY: the send pin and receiver binding cover publication.
        let outcome = unsafe {
            admit_bound_native_request(
                actor, message, envelope, reply, obligated, terminal, caller, capacity,
            )
        };

        if matches!(
            outcome,
            mailbox::SendOutcome::Failed
                | mailbox::SendOutcome::WouldWait
                | mailbox::SendOutcome::TransferPending
                | mailbox::SendOutcome::Closed
                | mailbox::SendOutcome::Oom
        ) {
            // SAFETY: refusal preserved the unpublished envelope with its caller.
            unsafe { crate::cow_envelope::unbind_receiver(envelope, a) };
        }

        outcome
    })
    .unwrap_or(mailbox::SendOutcome::Closed)
}

/// Whether `token` names a supervised role its supervisor ruled gone: a call
/// to it is refused as `Dead` even while the program shuts down.
fn role_is_gone(token: crate::lifetime::local_handles::HewLocalPidId) -> bool {
    crate::lifetime::local_handles::current_actor_role_owner_slot(token).is_some()
        && matches!(
            crate::supervisor::actor_role_ruling(token).0,
            crate::supervisor::Ruling::Gone(_)
        )
}

/// Admit a timer's already-bound payload through the ordinary mailbox rules.
/// # Safety
/// The caller pins this actor. Enqueue, discard and replacement consume the
/// receiver-bound envelope. Pending and refused attempts leave it with the timer.
pub(crate) unsafe fn submit_bound_native_envelope(
    actor: *mut HewActor,
    message: i32,
    envelope: *mut crate::mailbox::HewMsgEnvelope,
    caller: crate::actor_caller::HewCallerStamp,
) -> crate::mailbox::SendOutcome {
    // SAFETY: the timer's incarnation pin and cleanup registration remain live.
    unsafe {
        admit_bound_native_request(
            actor,
            message,
            envelope,
            ptr::null_mut(),
            false,
            false,
            caller,
            None,
        )
    }
}

#[expect(
    clippy::too_many_lines,
    clippy::too_many_arguments,
    reason = "the ownership transaction stays between reservation and publication"
)]
unsafe fn admit_bound_native_request(
    actor: *mut HewActor,
    message: i32,
    envelope: *mut crate::mailbox::HewMsgEnvelope,
    reply: *mut c_void,
    obligated: bool,
    terminal: bool,
    caller: crate::actor_caller::HewCallerStamp,
    registration: Option<&mut mailbox::CapacityRegistration>,
) -> crate::mailbox::SendOutcome {
    // SAFETY: the caller retains this exact actor allocation.
    let a = unsafe { &*actor };
    if actor_send_is_terminal(a) {
        return mailbox::SendOutcome::Closed;
    }
    // EXIT(drop-fault-injection): the deterministic harness asks us to lose
    // this message. The receiver never consumes it, so this path releases
    // the envelope itself, and the loss reports as a loss rather than as
    // delivery - the same seam the copy-mode send carries.
    if crate::deterministic::check_drop_fault(a.id) {
        // SAFETY: the caller transferred one refcount on `envelope`.
        unsafe { crate::mailbox::hew_msg_envelope_release(envelope) };
        // SAFETY: an unadmitted ask still owns one sender-side reference.
        unsafe { crate::mailbox::retire_orphaned_ask_sender_ref(reply) };
        return mailbox::SendOutcome::Dropped;
    }
    // Providers quiesce without holding queue/ledger locks. The source keeps
    // the unpublished envelope while waiting, including on a restarted role.
    // SAFETY: the send pin retains this incarnation and the producer owns its envelope.
    let frozen = unsafe {
        let layout = (*envelope).layout;
        if layout.is_null() {
            Ok(true)
        } else {
            let identity = crate::lifetime::live_actors::ActorIncarnation::of(actor);
            if (*envelope)
                .transfer
                .as_ref()
                .is_some_and(|transfer| transfer.target != identity)
            {
                (*envelope).transfer.take();
            }
            let destination = a
                .native
                .as_ref()
                .and_then(|native| native.cleanup.value_owner.clone());
            if (*envelope).transfer.is_none()
                && !crate::owned_value_budget::transfer::is_inert(
                    (*envelope).value_owner.as_ref(),
                    destination.as_ref(),
                    layout,
                )
            {
                let mut value = crate::owned_value_budget::transfer::ValueTransfer::begin(
                    (*envelope).value_owner.clone(),
                    destination,
                    &raw const crate::cow_envelope::ENVELOPE_LAYOUT,
                    envelope.cast(),
                );
                value.set_destination_actor(actor);
                if let Some(waker) = (*envelope).transfer_waker.clone() {
                    value.set_waker(waker);
                }
                (*envelope).transfer = Some(Box::new(crate::cow_envelope::EnvelopeTransfer {
                    target: identity,
                    value,
                }));
            }
            // An inert transfer has no graph to freeze or commit.
            match (*envelope).transfer.as_mut() {
                Some(transfer) => transfer.value.poll_freeze(),
                None => Ok(true),
            }
        }
    };
    if matches!(frozen, Ok(false)) {
        return mailbox::SendOutcome::TransferPending;
    }
    // The policy decides whether this admission accepts before recipient quota
    // is consulted. Reservation pins a coalesced/evicted victim without loss.
    // SAFETY: this exact mailbox and both unpublished request references remain pinned.
    let reservation = match unsafe {
        mailbox::reserve_registered_request(
            &*a.mailbox.cast(),
            message,
            envelope,
            reply,
            obligated,
            terminal,
            caller,
            registration,
        )
    } {
        Ok(reservation) => reservation,
        Err(outcome) => {
            if !matches!(outcome, mailbox::SendOutcome::Dropped) {
                // SAFETY: refusal preserves the original unpublished envelope.
                unsafe {
                    (*envelope).transfer.take();
                }
            }
            return outcome;
        }
    };
    // SAFETY: accepted capacity pins this envelope while its providers stay frozen.
    let acquired = frozen.and_then(|_| unsafe {
        (*envelope)
            .transfer
            .as_mut()
            .map_or(Ok(()), |transfer| transfer.value.acquire())
    });
    if acquired.is_err() {
        drop(reservation);
        // SAFETY: no ownership committed. A checked one-way sender keeps
        // the unaccepted request. A completion caller gets the recipient's
        // supervised fault through its reply channel instead.
        unsafe {
            (*envelope).transfer.take();
            crate::tracing::record_substrate_event(
                a.id,
                crate::tracing::SPAN_MAX_HEAP_EXCEEDED,
                crate::internal::types::HEW_TRAP_HEAP_EXCEEDED,
            );
            if !trap_live_actor(actor, crate::internal::types::HEW_TRAP_HEAP_EXCEEDED) {
                // The actor stopped first, as it would for a later request.
                return mailbox::SendOutcome::Closed;
            }
            if reply.is_null() && (*envelope).request.is_some() {
                return mailbox::SendOutcome::Oom;
            }
            if !reply.is_null() {
                match &a.native {
                    Some(native) => native.answer_refused(reply.cast()),
                    // Its crash was published before the trap returned.
                    None => crate::reply_channel::publish_crash_fallback_with_failure(
                        reply.cast(),
                        None,
                    ),
                }
            }
            crate::mailbox::hew_msg_envelope_release(envelope);
        }
        return mailbox::SendOutcome::Enqueued;
    }
    // SAFETY: the accepted unpublished root is frozen through whole-graph commit and resume.
    unsafe {
        if let Some(transfer) = (*envelope).transfer.take() {
            transfer
                .value
                .commit()
                .unwrap_or_else(|_| std::process::abort());
            (*envelope).value_owner = a
                .native
                .as_ref()
                .and_then(|native| native.cleanup.value_owner.clone());
        }
        (*envelope).transfer_waker = None;
    }
    // No receiver can access the borrowed root before graph-wide commit/resume.
    // SAFETY: ownership has committed and the caller still pins this mailbox.
    let outcome = unsafe { reservation.publish() };
    if matches!(
        outcome,
        mailbox::SendOutcome::Enqueued | mailbox::SendOutcome::Coalesced
    ) {
        // SAFETY: a message reached the live, pinned actor's mailbox.
        unsafe { schedule_actor_after_enqueue(actor, a, message) };
    }
    outcome
}

/// Spawn a new actor with a bounded mailbox.
///
/// # Safety
///
/// Same requirements as [`hew_actor_spawn`].
#[cfg(not(target_arch = "wasm32"))]
pub unsafe extern "C" fn hew_actor_spawn_bounded(
    state: *mut c_void,
    state_size: usize,
    dispatch: Option<HewDispatchFn>,
    capacity: i32,
) -> *mut HewActor {
    // SAFETY: Caller guarantees `state` validity.
    let actor_state = unsafe { deep_copy_state(state, state_size) };
    if !state.is_null() && state_size > 0 && actor_state.is_null() {
        return ptr::null_mut();
    }

    // SAFETY: Returns a valid pointer or null on OOM.
    let mailbox = unsafe { mailbox::hew_mailbox_new_bounded(capacity) };
    if mailbox.is_null() {
        if !actor_state.is_null() {
            // SAFETY: `actor_state` was allocated above by `deep_copy_state`.
            unsafe { crate::mem::buf_free(actor_state) };
        }
        return ptr::null_mut();
    }
    // SAFETY: mailbox pointer is valid.
    unsafe {
        mailbox::hew_mailbox_set_coalesce_config(mailbox, None, HewOverflowPolicy::DropOld);
    }

    // SAFETY: actor_state is a fresh deep-copy; mailbox is valid.
    unsafe {
        spawn_actor_internal(ActorSpawnConfig {
            initial_state: HewActorState::Idle,
            native: None,
            native_state_release: None,
            rejected_state_release: ptr::null_mut(),
            terminate_fn: None,
            state_drop_fn: None,
            state_clone_fn: None,
            state: actor_state,
            state_size,
            dispatch,
            sys_dispatch: None,
            mailbox: mailbox.cast(),
            budget: HEW_MSG_BUDGET,
            coalesce_match_fn: None,
            cycle_capable: false,
            adopt: false,
        })
    }
}
