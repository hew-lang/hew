//! Builds the replacements a restart asks for, one at a time, on the
//! supervisor's own actor.
#[allow(
    clippy::wildcard_imports,
    reason = "supervision shares one private contract"
)]
use super::*;
use crate::exit_status::open_supervised_fault;
use crate::lifetime::local_handles::{HewLocalPidId, SupervisorControl};
use crate::supervision::{Built, Event, FaultId, RecoveryId, RoleIx};
use std::collections::VecDeque;

/// One replacement a restart waits for.
type Wanted = (RecoveryId, RoleIx);

/// What a role's spec says about building it.
struct Plan {
    slot: Slot,
    spawn: HewNativeChildSpawnFn,
    config: *const c_void,
    stop_ns: i64,
    /// Keeps a set member's own `config` while its `init` runs.
    replay: Option<Arc<member::MemberConfig>>,
}

struct Active {
    berth: Berth,
    invocation: Box<native::NativeInvocation>,
    _replay: Option<Arc<member::MemberConfig>>,
}

#[derive(Default)]
struct State {
    queue: VecDeque<Wanted>,
    /// The one being built, also while a turn holds its invocation.
    current: Option<Wanted>,
    active: Option<Box<Active>>,
}

/// The replacements a supervisor was asked to build.
pub(super) struct Builder {
    state: Mutex<State>,
    readiness: Arc<ConstructionReadiness>,
    /// A look at the queue is on its way to the supervisor's actor.
    signalled: AtomicBool,
}

// SAFETY: the self actor's turn, or the teardown that waited for its last
// turn, alone runs the invocation; everyone else only names builds.
unsafe impl Send for Builder {}
// SAFETY: as above.
unsafe impl Sync for Builder {}

impl Default for Builder {
    fn default() -> Self {
        Self {
            state: Mutex::default(),
            readiness: Arc::new(ConstructionReadiness {
                ready: Mutex::new(false),
                changed: Condvar::new(),
            }),
            signalled: AtomicBool::new(false),
        }
    }
}

impl Builder {
    pub(super) fn push(&self, recovery: RecoveryId, role: RoleIx) {
        self.state
            .lock_or_recover()
            .queue
            .push_back((recovery, role));
    }

    /// Whether a replacement is being built or waits for its turn.
    #[cfg(any(target_arch = "wasm32", feature = "stall-dump"))]
    pub(super) fn is_busy(&self) -> bool {
        let state = self.state.lock_or_recover();
        state.current.is_some() || !state.queue.is_empty()
    }

    /// Nothing waits for `role` in `recovery` any more: it leaves the queue,
    /// or its `init` is cancelled, also while a worker runs it. The tree has
    /// already forgotten the build, so a turn that has yet to register its
    /// invocation finds that out from the tree and cancels it itself.
    pub(super) fn cancel(&self, control: &SupervisorControl, recovery: RecoveryId, role: RoleIx) {
        let wanted = (recovery, role);
        let cancellation = {
            let mut state = self.state.lock_or_recover();
            state.queue.retain(|queued| *queued != wanted);
            // The build stays current until its invocation has unregistered,
            // so what is registered is its own.
            (state.current == Some(wanted))
                .then(|| control.construction().clone())
                .flatten()
        };
        if let Some(cancellation) = cancellation {
            cancellation.cancel(crate::fault::HEW_FAULT_CANCELLED);
        }
    }

    /// Whether the construction under way was woken since it last ran.
    pub(super) fn is_ready(&self) -> bool {
        self.readiness.is_ready()
    }

    #[cfg(not(target_arch = "wasm32"))]
    pub(super) fn wait_ready(&self) {
        self.readiness.wait();
    }
}

/// Ask the supervisor's actor to look at its builds. At most one look is
/// queued. A supervisor that takes no pin has closed, and its teardown
/// finishes what it was building. A signal the mailbox refuses goes again at
/// the program's next idle edge.
pub(super) fn signal(supervisor: HewLocalPidId) {
    let Some(pin) = crate::lifetime::local_handles::pin_current_supervisor(supervisor) else {
        return;
    };
    // SAFETY: the pin keeps the supervisor live.
    let sup = unsafe { &*pin.supervisor() };
    let self_actor = sup.self_actor();
    if self_actor.is_null() || sup.builder.signalled.swap(true, Ordering::AcqRel) {
        return;
    }
    #[cfg(test)]
    let refused = REFUSE_BUILD_SIGNALS.with(|left| {
        let refuse = left.get() > 0;
        left.set(left.get().saturating_sub(1));
        refuse
    });
    #[cfg(not(test))]
    let refused = false;
    // SAFETY: the pin retains the target; the signal carries no payload.
    let sent = !refused
        && unsafe {
            actor::send_system_message(self_actor, HewSysMsg::Construct, ptr::null_mut(), 0)
        };
    stall_note!(
        "{} build signal sent: {sent}",
        lifecycle::supervisor_label(sup)
    );
    if !sent {
        sup.builder.signalled.store(false, Ordering::Release);
        if crate::driver::active() || crate::platform::executor::actor_progress_available() {
            crate::program_end::park_until_edge(
                Arc::new(SignalRetry(supervisor)),
                crate::program_end::EdgeSample::take(),
            );
        }
    }
}

#[cfg(test)]
thread_local! {
    /// How many of this thread's next build signals the mailbox refuses, as
    /// it does when the message cannot be allocated.
    pub(crate) static REFUSE_BUILD_SIGNALS: std::cell::Cell<u32> =
        const { std::cell::Cell::new(0) };
}

struct SignalRetry(HewLocalPidId);

impl crate::program_end::EdgeWaiter for SignalRetry {
    fn wake(self: Arc<Self>) {
        signal(self.0);
    }

    #[cfg(feature = "stall-dump")]
    fn describe(&self) -> String {
        String::from("a refused build signal")
    }
}

/// Wakes the supervisor's actor, or the teardown that took over from it.
fn waker(
    supervisor: HewLocalPidId,
    readiness: Arc<ConstructionReadiness>,
) -> crate::wake::OwnedWaker {
    struct Target {
        supervisor: HewLocalPidId,
        readiness: Arc<ConstructionReadiness>,
    }
    unsafe extern "C" fn wake(context: *mut c_void) {
        // SAFETY: every descriptor holder retains this target allocation.
        let target = unsafe { &*context.cast::<Target>() };
        target.readiness.raise();
        crate::program_end::idle_edge();
        signal(target.supervisor);
    }
    unsafe extern "C" fn retain(context: *mut c_void) {
        // SAFETY: the descriptor contract requires a live Arc reference.
        unsafe { Arc::increment_strong_count(context.cast::<Target>()) };
    }
    unsafe extern "C" fn release(context: *mut c_void) {
        // SAFETY: consumes exactly one reference acquired by retain.
        unsafe { Arc::decrement_strong_count(context.cast::<Target>()) };
    }
    let target = Arc::new(Target {
        supervisor,
        readiness,
    });
    let descriptor = crate::wake::HewWaker {
        context: Arc::as_ptr(&target).cast_mut().cast(),
        wake,
        retain,
        release,
    };
    // SAFETY: `target` keeps the allocation live during retain.
    unsafe { crate::wake::OwnedWaker::retain(&descriptor) }
}

/// The self actor's whole protocol: take its builds as far as they go.
pub(super) unsafe extern "C-unwind" fn supervisor_sys_dispatch(
    _context: *mut crate::execution_context::HewExecutionContext,
    state: *mut c_void,
    message: i32,
    _data: *mut c_void,
    _size: usize,
) -> *mut c_void {
    if state.is_null() || HewSysMsg::from_raw(message) != Some(HewSysMsg::Construct) {
        return ptr::null_mut();
    }
    // SAFETY: the self actor's state is its supervisor, whose teardown waits
    // for this turn.
    let sup = unsafe { &*state.cast::<HewSupervisor>() };
    sup.builder.signalled.store(false, Ordering::Release);
    turn(sup);
    ptr::null_mut()
}

/// Build until a replacement's `init` waits or nothing is wanted. False while
/// one waits.
///
/// The caller is the self actor's turn, or a teardown after its last one.
pub(super) fn turn(sup: &HewSupervisor) -> bool {
    loop {
        sup.builder.readiness.clear();
        let resumed = sup.builder.state.lock_or_recover().active.take();
        let mut active = match resumed {
            Some(active) => active,
            None => match begin(sup) {
                Begun::Building(active) => active,
                Begun::Refused => continue,
                Begun::Idle => return true,
            },
        };
        // SAFETY: this turn alone holds the invocation and the supervisor
        // keeps its config.
        let Some(built) = (unsafe { active.invocation.poll(None) }) else {
            sup.builder.state.lock_or_recover().active = Some(active);
            return false;
        };
        let wanted = sup.builder.state.lock_or_recover().current.take();
        let wanted = wanted.expect("a build is current until it has finished");
        finish(sup, wanted, *active, built);
    }
}

enum Begun {
    Building(Box<Active>),
    /// Its declaration is retired or no longer wanted; the tree knows.
    Refused,
    Idle,
}

fn begin(sup: &HewSupervisor) -> Begun {
    let wanted = {
        let mut state = sup.builder.state.lock_or_recover();
        let Some(wanted) = state.queue.pop_front() else {
            return Begun::Idle;
        };
        state.current = Some(wanted);
        wanted
    };
    let (recovery, role) = wanted;
    if !sup.book.tree.read(|forest| forest.builds(recovery, role)) {
        sup.builder.state.lock_or_recover().current = None;
        return Begun::Refused;
    }
    let Some(plan) = sup.plan(role) else {
        sup.builder.state.lock_or_recover().current = None;
        sup.book.tree.report(Event::Built {
            recovery,
            node: sup.book.node,
            role,
            built: Built::Nothing,
        });
        return Begun::Refused;
    };
    let waker = waker(sup.local_pid_id, Arc::clone(&sup.builder.readiness));
    let berth = sup.berth(role, plan.slot, plan.stop_ns);
    // SAFETY: the supervisor outlives the invocation, which its teardown
    // drains, and `replay` keeps a member's own config.
    let invocation = unsafe {
        native::NativeInvocation::new(
            ptr::from_ref(sup).cast_mut(),
            plan.spawn,
            plan.config,
            &waker,
            ptr::null_mut(),
            native::Starts::Replacement(berth.clone()),
        )
    };
    if !sup.book.tree.read(|forest| forest.builds(recovery, role)) {
        invocation.cancel(crate::fault::HEW_FAULT_CANCELLED);
    }
    Begun::Building(Box::new(Active {
        berth,
        invocation,
        _replay: plan.replay,
    }))
}

fn finish(
    sup: &HewSupervisor,
    (recovery, role): Wanted,
    active: Active,
    built: Result<HewLocalPidId, *mut crate::fault::HewFault>,
) {
    let Active {
        berth,
        invocation,
        _replay: replay,
    } = active;
    match built {
        Ok(token) => {
            let orders = declaration::install(sup, berth, token, |occupant| Event::Built {
                recovery,
                node: sup.book.node,
                role,
                built: Built::Up(occupant),
            });
            #[cfg(test)]
            super::order_hooks::hit(
                super::order_hooks::Point::Replaced,
                ptr::from_ref(sup) as usize,
            );
            invocation.release_member();
            orders.carry_out();
        }
        Err(fault) => {
            // SAFETY: the invocation handed over its owned fault, and the
            // supervisor keeps the code it points into.
            let fault = unsafe { Box::from_raw(fault) };
            // A cancelled construction did not fail. One that failed on its
            // own is a crash of the role (spec 5.5), which nothing else tells,
            // even when a stop had overtaken it.
            let failed = fault.code() != crate::fault::HEW_FAULT_CANCELLED
                || sup.book.tree.read(|forest| forest.builds(recovery, role));
            let built = if failed {
                let mut label = lifecycle::role_label(ptr::from_ref(sup).cast_mut(), berth.slot);
                let node = sup.book.node;
                label.background = sup
                    .book
                    .tree
                    .read(|forest| forest.is_background(node, role));
                fault.report_role_crash(&label.path);
                let record = open_supervised_fault(label);
                Built::Faulted(FaultId::new(record.as_raw()))
            } else {
                Built::Nothing
            };
            drop(fault);
            sup.book.tree.report(Event::Built {
                recovery,
                node: sup.book.node,
                role,
                built,
            });
        }
    }
    drop(replay);
}

impl HewSupervisor {
    fn plan(&self, role: RoleIx) -> Option<Plan> {
        let roster = self.roster.lock_or_recover();
        let slot = self.book.slot_of(role)?;
        let index = slot.index as usize;
        if !slot.nested {
            let spec = &roster.child_specs[index];
            return (!spec.spent).then_some(Plan {
                slot,
                spawn: spec.native_spawn?,
                config: spec.config.cast_const(),
                stop_ns: spec.stop_ns,
                replay: spec.replay.clone(),
            });
        }
        let nested = &roster.nested[index];
        (!nested.spec.spent).then_some(Plan {
            slot,
            spawn: nested.spec.spawn,
            config: nested.spec.config,
            stop_ns: nested.spec.stop_ns,
            replay: None,
        })
    }
}
