//! Proven dependencies of strict local actor turns.
//!
//! A turn waits through its handler and through every task it forked. Each of
//! those continuations registers the wait it parks on in its own slot, and a
//! readiness wake withdraws that registration before it makes the continuation
//! runnable, so a satisfied wait cannot take part in a later false cycle. A
//! turn is stuck once all its continuations are pending here: one parked on a
//! timer, a channel or any other source outside the graph registers nothing.
//! A wait cycle is a set of stuck turns whose dependencies all lie in it.
//!
//! The last step that closes a cycle finds it. A continuation that pends on an
//! actor is that step itself and faults. One that pends on tasks of its own
//! turn, or a task that ends, instead resumes a wait of its turn on an actor,
//! and that wait's next poll faults.

use crate::actor_caller::Delivery;
use crate::coro_state::{HewCoroState, InvocationContext};
use crate::lifetime::{live_actors, local_handles};
use crate::turn_poll::{current_selection, set_current_selection};
use crate::util::MutexExt;
use crate::wake::{HewWaker, OwnedWaker};
use live_actors::ActorIncarnation;
use std::ptr::{self, NonNull};
use std::sync::atomic::{AtomicBool, AtomicU64, AtomicUsize, Ordering};
use std::sync::{Arc, Mutex};

/// The primitives the wait graph is built from; the Loom models compile the
/// same slot and turn against Loom's.
mod sync {
    pub(super) use std::hint::spin_loop;
    pub(super) use std::sync::atomic::{
        fence, AtomicBool, AtomicI32, AtomicPtr, AtomicU64, AtomicU8, AtomicUsize, Ordering,
    };
    pub(super) use std::sync::{Mutex, MutexGuard};
}

#[path = "actor_native_wait_graph_join.rs"]
pub(crate) mod join;
#[path = "actor_native_wait_graph_slot.rs"]
mod slot;
#[path = "actor_native_wait_graph_turn.rs"]
mod turn;
// WASI builds have no node transport, so no probe ever arrives there.
#[cfg_attr(target_arch = "wasm32", allow(dead_code))]
#[path = "actor_native_wait_graph_remote.rs"]
pub(crate) mod remote;
use slot::Wait;
pub use turn::TaskWait;
use turn::{refuted, ClosedSet, Continuation, Report, Turns};
pub(crate) use turn::{ActorTurn, DispatchKind};

/// Resumes a task's executor, which holds the task's wait record itself.
pub(crate) type TaskRoot = std::sync::Weak<crate::task_scope::checked::TaskExecution>;

/// The operation of a wait that finishes mandatory cleanup: it takes part in
/// cycles, but another member reports them.
const MANDATORY_CLEANUP: i32 = 4;

/// Serializes confirming a closed set, so two actors closing the same cycle
/// simultaneously do not both fault.
static CYCLE_CHECK_LOCK: Mutex<()> = Mutex::new(());

/// The turns of the process's live actors.
struct LiveTurns;

impl Turns for LiveTurns {
    #[inline]
    fn with_turn<R>(&self, actor: ActorIncarnation, f: impl FnOnce(&ActorTurn) -> R) -> Option<R> {
        live_actors::with_live_incarnation(actor, |pin| f(pin.actor().turn()))
    }
}

/// Run `f` against `actor`'s turn, without a registry lookup when this thread
/// polls that turn's handler.
#[inline]
fn with_turn<R>(actor: ActorIncarnation, f: impl FnOnce(&ActorTurn) -> R) -> Option<R> {
    if let Current::Handler { actor: own, owner } = Current::get() {
        if own == actor {
            // SAFETY: the active execution context pins its actor.
            return Some(f(unsafe { owner.as_ref().turn() }));
        }
    }
    LiveTurns.with_turn(actor, f)
}

/// The continuation this thread is polling, pinned by its execution context.
#[derive(Clone, Copy, Debug)]
enum Current {
    Handler {
        actor: ActorIncarnation,
        owner: NonNull<crate::actor::HewActor>,
    },
    Task(NonNull<TaskWait>),
    /// No actor turn: the process root, or a supervisor starting a child.
    Outside,
}

impl Current {
    #[inline]
    fn get() -> Self {
        // SAFETY: an installed context stays live, and pins its actor or its
        // task's executor, until this thread replaces it.
        unsafe {
            let Some(context) = crate::execution_context::current_context().as_ref() else {
                return Self::Outside;
            };
            if let Some(task) = NonNull::new(context.task_wait.cast_mut()) {
                return if task.as_ref().in_turn() {
                    Self::Task(task)
                } else {
                    Self::Outside
                };
            }
            match NonNull::new(context.actor) {
                Some(owner) => Self::Handler {
                    actor: ActorIncarnation::of(context.actor),
                    owner,
                },
                None => Self::Outside,
            }
        }
    }

    /// Whether some actor turn may wait on the operations `execution` polls.
    #[inline]
    fn registers(execution: &InvocationContext) -> bool {
        // A producer's inner invocations keep the turn they were made in.
        !execution.actor_turn.is_none()
            || execution.construction().is_some()
            || !matches!(Self::get(), Self::Outside)
    }

    fn is_task(self, other: &Arc<TaskWait>) -> bool {
        matches!(self, Self::Task(task) if ptr::eq(task.as_ptr(), Arc::as_ptr(other)))
    }

    fn same(self, other: Self) -> bool {
        match (self, other) {
            (Self::Handler { actor, .. }, Self::Handler { actor: other, .. }) => actor == other,
            (Self::Task(task), Self::Task(other)) => task == other,
            _ => false,
        }
    }

    fn retain(self) -> Option<Continuation> {
        match self {
            Self::Handler { actor, .. } => Some(Continuation::Handler(actor)),
            // SAFETY: the running executor holds one reference to the record
            // its context names.
            Self::Task(task) => Some(Continuation::Task(unsafe {
                Arc::increment_strong_count(task.as_ptr().cast_const());
                Arc::from_raw(task.as_ptr().cast_const())
            })),
            Self::Outside => None,
        }
    }

    /// Publish a wait, replacing the continuation's last one.
    #[inline]
    fn install(self, wait: &Wait<'_>) -> u64 {
        // SAFETY: this thread's context pins both for the poll it runs.
        unsafe {
            match self {
                Self::Handler { owner, .. } => owner.as_ref().turn().handler.install(wait),
                Self::Task(task) => task.as_ref().slot.install(wait),
                Self::Outside => 0,
            }
        }
    }

    #[inline]
    fn prepare(self, seq: u64) {
        // SAFETY: as for `install`.
        unsafe {
            match self {
                Self::Handler { owner, .. } => owner.as_ref().turn().handler.prepare(seq),
                Self::Task(task) => task.as_ref().slot.prepare(seq),
                Self::Outside => {}
            }
        }
    }

    /// Confirm the wait as pending. Returns the actor whose turn may now be
    /// stuck, unless a wake disarmed the wait first or a task still runs.
    #[inline]
    fn try_mark_pending(self, seq: u64) -> Option<ActorIncarnation> {
        // SAFETY: as for `install`.
        unsafe {
            match self {
                Self::Handler { actor, owner } => {
                    let owner = owner.as_ref();
                    let pending = mark_actor_pending(owner, seq, super::crash_cuts_wait(owner));
                    pending.then_some(actor)
                }
                Self::Task(task) => task.as_ref().try_mark_pending(seq),
                Self::Outside => None,
            }
        }
    }
}

/// Confirm the wait of `actor`'s own slot as pending, unless a wake disarmed
/// it or a crash asked for by another thread cuts it short.
#[inline]
fn mark_actor_pending(actor: &crate::actor::HewActor, seq: u64, cut_by_crash: bool) -> bool {
    let handler = &actor.turn().handler;
    if !handler.try_mark_pending_as(seq, cut_by_crash) {
        return false;
    }
    // The request first fills the slot, then withdraws the wait. One that
    // found no wait yet left it to this check.
    if cut_by_crash && actor.external_trap.code().is_some() {
        handler.withdraw_for_crash();
        return false;
    }
    true
}

/// One actor's construction, which runs on the continuation that spawns it.
/// That continuation waits on the actor until it is constructed, and the
/// actor's own turn waits on whatever its construction parks on.
#[derive(Debug)]
pub(crate) struct Construction {
    /// The actor being constructed; zero until it exists.
    actor: AtomicU64,
    /// The token that locates `actor`, published by its store.
    token: AtomicUsize,
    ended: AtomicBool,
    constructing: OwnedWaker,
    outer: Option<Arc<Construction>>,
}

impl Construction {
    pub(crate) fn new(constructing: &OwnedWaker, outer: Option<&Arc<Self>>) -> Arc<Self> {
        Arc::new(Self {
            actor: AtomicU64::new(0),
            token: AtomicUsize::new(0),
            ended: AtomicBool::new(false),
            constructing: constructing.clone(),
            outer: outer.cloned(),
        })
    }

    /// A wake target that withdraws the constructed actor's wait before it
    /// wakes the constructing continuation.
    pub(crate) fn waker(this: &Arc<Self>) -> OwnedWaker {
        unsafe extern "C" fn wake(context: *mut std::ffi::c_void) {
            // SAFETY: the descriptor's owner retains this construction.
            let construction = unsafe { &*context.cast::<Construction>() };
            if let Some(actor) = construction.actor() {
                ready(actor);
            }
            construction.constructing.wake();
        }
        unsafe extern "C" fn retain(context: *mut std::ffi::c_void) {
            // SAFETY: the descriptor's owner keeps a reference during retain.
            unsafe { Arc::increment_strong_count(context.cast::<Construction>()) };
        }
        unsafe extern "C" fn release(context: *mut std::ffi::c_void) {
            // SAFETY: consumes exactly one reference acquired by retention.
            unsafe { Arc::decrement_strong_count(context.cast::<Construction>()) };
        }
        let descriptor = HewWaker {
            context: Arc::as_ptr(this).cast_mut().cast(),
            wake,
            retain,
            release,
        };
        // SAFETY: the callbacks own exactly the references they count.
        unsafe { OwnedWaker::retain(&descriptor) }
    }

    pub(crate) fn begin(&self, actor: ActorIncarnation) {
        self.token
            .store(actor.token().as_usize(), Ordering::Relaxed);
        self.actor.store(actor.actor_id(), Ordering::Release);
    }

    pub(crate) fn end(&self) {
        self.ended.store(true, Ordering::Release);
        self.actor.store(0, Ordering::Release);
    }

    fn actor(&self) -> Option<ActorIncarnation> {
        let actor = self.actor.load(Ordering::Acquire);
        (actor != 0).then(|| {
            let token = self.token.load(Ordering::Relaxed);
            ActorIncarnation::from_parts(actor, local_handles::HewLocalPidId::from_usize(token))
        })
    }

    /// The actors `execution` is constructing, innermost first. An invocation
    /// can outlive the construction that created it.
    fn actors(execution: &InvocationContext) -> Vec<ActorIncarnation> {
        let mut actors = Vec::new();
        let mut next = execution.construction();
        while let Some(construction) = next {
            if construction.ended.load(Ordering::Acquire) {
                return Vec::new();
            }
            actors.extend(construction.actor());
            next = construction.outer.as_ref();
        }
        actors
    }
}

/// A registration that is not simply one continuation's own.
#[derive(Debug)]
enum Binding {
    Constructing(Constructing),
    /// A selection polled this wait inside one of its arms, and registered it
    /// among its own alternatives.
    Alternative,
}

/// The wait of an operation that runs while actors are being constructed.
#[derive(Debug)]
struct Constructing {
    /// The continuation that runs the constructions, in an actor's turn.
    continuation: Option<Continuation>,
    seq: u64,
    /// The actors, innermost first, and the sequences of their registrations.
    actors: Vec<(ActorIncarnation, u64)>,
}

#[derive(Debug)]
pub struct HewActorWaitEdge {
    /// Inline first target avoids a heap `Vec` on single-target asks and waits.
    primary_target: Option<ActorIncarnation>,
    /// Additional targets for multi-arm `select` registrations.
    extra_targets: Box<[ActorIncarnation]>,
    operation: i32,
    /// The handler or task that polled it last, and its registration there.
    /// Only one of these and `binding` is set.
    handler: ActorIncarnation,
    task: Option<Arc<TaskWait>>,
    seq: u64,
    binding: Option<Box<Binding>>,
    diagnostic: Option<Box<str>>,
    /// The primary target is a remote wait this edge registered.
    owns_remote: bool,
}

/// The waits that operations inside a selection's arm leave pending. They park
/// the selecting continuation among the selection's alternatives.
#[derive(Debug)]
pub(crate) struct Alternatives(NonNull<Arm>);

/// One arm of a selection that the running turn polls.
#[derive(Debug)]
pub(crate) struct Arm {
    selecting: Current,
    outer: *mut Arm,
    parked: Option<Vec<ActorIncarnation>>,
}

impl Drop for Alternatives {
    fn drop(&mut self) {
        // SAFETY: `begin` allocated the arm, which only its turn reads
        // until it is withdrawn here.
        let arm = unsafe { Box::from_raw(self.0.as_ptr()) };
        set_current_selection(arm.outer);
    }
}

impl Alternatives {
    /// Start collecting the waits of an arm that `state`'s invocation polls.
    ///
    /// # Safety
    /// `state` is live, and this thread drops the collection before the poll
    /// returns.
    pub(crate) unsafe fn begin(state: *const HewCoroState) -> Option<Self> {
        // SAFETY: the caller retains its state for this call.
        if !Current::registers(unsafe { &*state }.execution()) {
            return None;
        }
        let selecting = Current::get();
        let arm = NonNull::from(Box::leak(Box::new(Arm {
            selecting,
            outer: current_selection(),
            parked: None,
        })));
        set_current_selection(arm.as_ptr());
        Some(Self(arm))
    }

    /// The actors the arm waits on, and tasks of the turn. `None` when it
    /// waits outside the graph.
    pub(crate) fn end(self) -> Option<Vec<ActorIncarnation>> {
        // SAFETY: the arm's poll has returned, and the arm is still allocated.
        unsafe { (*self.0.as_ptr()).parked.take() }
    }

    /// Whether this thread polls inside an arm of a selection.
    pub(crate) fn collecting() -> bool {
        Self::collect(Current::get())
    }

    /// Whether `current` is polling an arm of the innermost selection.
    #[inline]
    fn collect(current: Current) -> bool {
        let selecting = current_selection();
        // SAFETY: a selection on this thread's stack published itself for the
        // duration of its arm's poll.
        !selecting.is_null() && unsafe { &*selecting }.selecting.same(current)
    }

    /// Only a wait being collected parks here.
    pub(crate) fn park(targets: impl IntoIterator<Item = ActorIncarnation>) {
        // SAFETY: the collecting arm's poll is on this thread's stack and does
        // not touch its record until that poll returns.
        unsafe {
            (*current_selection())
                .parked
                .get_or_insert_default()
                .extend(targets);
        }
    }
}

impl Constructing {
    /// Publish a wait of the operation `execution` polls and arm it. The
    /// innermost actor under construction waits on its targets, each of the
    /// others on the one whose construction it awaits, and the constructing
    /// continuation on the outermost.
    fn prepare(current: Current, execution: &InvocationContext, wait: &Wait<'_>) -> Self {
        let mut wait = *wait;
        let mut actors = Vec::new();
        for actor in Construction::actors(execution) {
            let seq = LiveTurns.with_turn(actor, |turn| {
                let seq = turn.handler.install(&wait);
                turn.handler.prepare(seq);
                seq
            });
            actors.extend(seq.map(|seq| (actor, seq)));
            wait = Wait {
                primary: Some(actor),
                extra: &[],
                waker: wait.waker,
                shielded: wait.shielded || wait.primary.is_none(),
            };
        }
        let seq = current.install(&wait);
        current.prepare(seq);
        Self {
            continuation: current.retain(),
            seq,
            actors,
        }
    }

    /// Confirm the wait as pending, like [`Current::try_mark_pending`].
    fn try_mark_pending(&self, current: Current) -> Option<ActorIncarnation> {
        let constructing = current.try_mark_pending(self.seq);
        for (actor, seq) in &self.actors {
            let _ = live_actors::with_live_incarnation(*actor, |pin| {
                let actor = pin.actor();
                let cut = actor
                    .native
                    .as_ref()
                    .is_some_and(super::NativeActor::is_constructing);
                mark_actor_pending(actor, *seq, cut)
            });
        }
        self.actors
            .first()
            .map(|(innermost, _)| *innermost)
            .or(constructing)
    }

    /// The continuation whose wait a report claims.
    fn own(&self) -> Option<Continuation> {
        match self.actors.first() {
            Some((innermost, _)) => Some(Continuation::Handler(*innermost)),
            None => self.continuation.clone(),
        }
    }
}

impl Constructing {
    fn retire(self) {
        match self.continuation {
            Some(Continuation::Handler(actor)) => {
                let _ = with_turn(actor, |turn| turn.handler.retire(self.seq));
            }
            Some(Continuation::Task(task)) => task.retire(self.seq),
            None => {}
        }
        for (actor, seq) in self.actors {
            let _ = LiveTurns.with_turn(actor, |turn| turn.handler.retire(seq));
        }
    }
}

impl HewActorWaitEdge {
    #[inline]
    fn alloc(
        primary_target: Option<ActorIncarnation>,
        extra_targets: Box<[ActorIncarnation]>,
        operation: i32,
    ) -> *mut Self {
        let cached = crate::turn_poll::take_cached_wait_edge();
        if !cached.is_null() {
            // SAFETY: the turn's idle cached edge is exclusively owned here and
            // has `extra_targets` / `task` / `binding` / `diagnostic` cleared.
            unsafe {
                (*cached).primary_target = primary_target;
                (*cached).extra_targets = extra_targets;
                (*cached).operation = operation;
                (*cached).handler = ActorIncarnation::NONE;
                (*cached).seq = 0;
                (*cached).owns_remote = false;
            }
            return cached;
        }
        crate::recycle::boxed(
            &EDGES,
            Self {
                primary_target,
                extra_targets,
                operation,
                handler: ActorIncarnation::NONE,
                task: None,
                seq: 0,
                binding: None,
                diagnostic: None,
                owns_remote: false,
            },
        )
    }

    fn targets(&self) -> impl Iterator<Item = ActorIncarnation> + '_ {
        self.primary_target
            .into_iter()
            .chain(self.extra_targets.iter().copied())
    }

    pub(crate) fn waits_on(&self, targets: &[ActorIncarnation]) -> bool {
        self.targets().eq(targets.iter().copied())
    }

    #[inline]
    fn wait<'a>(&'a self, execution: &'a InvocationContext) -> Wait<'a> {
        Wait {
            primary: self.primary_target,
            extra: &self.extra_targets,
            waker: execution.resumed_by_operation.then(|| execution.waker()),
            shielded: self.operation == MANDATORY_CLEANUP,
        }
    }

    /// Register with the continuation that polls this operation now, and arm
    /// the registration: a generator suspended in its wait can change
    /// consumers.
    #[inline]
    fn prepare(&mut self, execution: &InvocationContext) {
        let current = Current::get();
        match current {
            Current::Handler { actor, owner } if current_selection().is_null() => {
                // SAFETY: this thread's context pins the actor it polls.
                let handler = unsafe { &owner.as_ref().turn().handler };
                if self.handler == actor {
                    handler.prepare(self.seq);
                } else {
                    self.register(actor, handler, current, execution);
                }
            }
            Current::Outside
                if self.handler.is_none()
                    && self.task.is_none()
                    && self.binding.is_none()
                    && execution.construction().is_none() => {}
            _ => self.bind(current, execution),
        }
    }

    #[inline(never)]
    fn register(
        &mut self,
        actor: ActorIncarnation,
        handler: &slot::WaitSlot,
        current: Current,
        execution: &InvocationContext,
    ) {
        if self.binding.is_some()
            || self.task.is_some()
            || !self.handler.is_none()
            || execution.construction().is_some()
        {
            self.bind(current, execution);
            return;
        }
        self.seq = handler.install_prepared(&self.wait(execution));
        self.handler = actor;
    }

    #[cold]
    #[inline(never)]
    fn bind(&mut self, current: Current, execution: &InvocationContext) {
        if Alternatives::collect(current) {
            self.retire();
            self.binding = Some(Box::new(Binding::Alternative));
            return;
        }
        if let Some(task) = &self.task {
            if execution.construction().is_none() && current.is_task(task) {
                current.prepare(self.seq);
                return;
            }
        }
        self.retire();
        if execution.construction().is_some() {
            let wait = Constructing::prepare(current, execution, &self.wait(execution));
            self.binding = Some(Box::new(Binding::Constructing(wait)));
            return;
        }
        self.seq = current.install(&self.wait(execution));
        current.prepare(self.seq);
        match current.retain() {
            Some(Continuation::Handler(actor)) => self.handler = actor,
            Some(Continuation::Task(task)) => self.task = Some(task),
            None => {}
        }
    }

    /// Withdraw the registration, wherever the last poll left it.
    #[cold]
    fn retire(&mut self) {
        let handler = std::mem::replace(&mut self.handler, ActorIncarnation::NONE);
        if !handler.is_none() {
            let _ = with_turn(handler, |turn| turn.handler.retire(self.seq));
        }
        if let Some(task) = self.task.take() {
            task.retire(self.seq);
        }
        match self.binding.take().map(|binding| *binding) {
            Some(Binding::Constructing(wait)) => wait.retire(),
            Some(Binding::Alternative) | None => {}
        }
    }

    #[inline]
    fn pending(&mut self) -> i32 {
        if self.owns_remote && self.binding.is_none() {
            if let Some(diagnostic) = self.primary_target.and_then(remote::cycle) {
                self.diagnostic = Some(diagnostic);
                return 1;
            }
        }
        let current = Current::get();
        let actor = match self.binding.as_deref() {
            None => current.try_mark_pending(self.seq),
            Some(Binding::Constructing(wait)) => wait.try_mark_pending(current),
            Some(Binding::Alternative) => {
                Alternatives::park(self.targets());
                None
            }
        };
        let Some(actor) = actor else {
            return 0;
        };
        // A target whose handler is not parked refutes the usual case before
        // any walk. A retired one never blocks: waits on it fail.
        let blocked = |target| {
            LiveTurns
                .with_turn(target, ActorTurn::blocked)
                .unwrap_or_else(|| remote::is_remote(target))
        };
        if !self.targets().all(blocked) {
            return 0;
        }
        self.detect(actor)
    }

    #[cold]
    #[inline(never)]
    fn detect(&mut self, actor: ActorIncarnation) -> i32 {
        if self.primary_target.is_none() || self.operation == MANDATORY_CLEANUP {
            // Neither a selection of the turn's own tasks nor cleanup faults.
            report_closed(actor);
            return 0;
        }
        if ClosedSet::from(actor, &LiveTurns).is_none() {
            remote::start(actor);
            return 0;
        }
        let _confirming = CYCLE_CHECK_LOCK.lock_or_recover();
        self.confirm(actor, &LiveTurns)
    }

    /// Whether this wait, whose continuation runs this check and parks on it
    /// otherwise, belongs to a wait cycle through `actor`'s turn.
    fn confirm(&mut self, actor: ActorIncarnation, turns: &impl Turns) -> i32 {
        let own = match (self.binding.as_deref(), &self.task) {
            (None, None) => Some(Continuation::Handler(self.handler)),
            (None, Some(task)) => Some(Continuation::Task(task.clone())),
            (Some(Binding::Constructing(wait)), _) => wait.own(),
            (Some(Binding::Alternative), _) => None,
        };
        let Some(set) = ClosedSet::from(actor, turns) else {
            return 0;
        };
        if own.is_none() || !set.confirm(turns, own.as_ref()) {
            return 0;
        }
        let operation = match self.operation {
            0 => "ask",
            1 => "mailbox wait",
            2 => "actor termination wait",
            5 => "stream read",
            _ => "select",
        };
        let path = set
            .path(self.primary_target)
            .iter()
            .map(|actor| crate::pid::hew_pid_serial(actor.actor_id()).to_string())
            .collect::<Vec<_>>()
            .join(" -> ");
        self.diagnostic =
            Some(format!("local actor wait cycle at {operation}: {path}").into_boxed_str());
        1
    }
}

/// The continuation a wait in ordinary code belongs to. Its wake withdraws
/// that continuation's pending wait before the code runs again, as an actor's
/// or a task's own waker does, so no cycle check reads a woken wait as stuck.
#[derive(Debug)]
pub(crate) enum Waiter {
    Handler(ActorIncarnation),
    Task(Arc<TaskWait>),
    Outside,
}

impl Waiter {
    /// The continuation this thread polls now.
    pub(crate) fn current() -> Self {
        match Current::get().retain() {
            Some(Continuation::Handler(actor)) => Self::Handler(actor),
            Some(Continuation::Task(task)) => Self::Task(task),
            None => Self::Outside,
        }
    }

    /// Whether this thread polls this continuation now.
    pub(crate) fn is_current(&self) -> bool {
        match (self, Current::get()) {
            (Self::Handler(actor), Current::Handler { actor: current, .. }) => *actor == current,
            (Self::Task(task), current) => current.is_task(task),
            (Self::Outside, Current::Outside) => true,
            _ => false,
        }
    }

    /// Withdraw the continuation's wait before its wake resumes it.
    pub(crate) fn ready(&self) {
        match self {
            Self::Handler(actor) => ready(*actor),
            Self::Task(task) => task.wake(),
            Self::Outside => {}
        }
    }
}

/// Whether a stackful wait under `parent` runs directly inside a native actor
/// handler turn whose [`crate::turn_wait::TurnRecord`] wakes it on a cycle
/// report, so its single-edge wait slot needs no extra waker registration.
///
/// # Safety
/// `parent` is null or live through this call.
#[inline]
pub(crate) unsafe fn can_use_handler_cycle_wake(parent: *const HewCoroState) -> bool {
    let Current::Handler { owner, .. } = Current::get() else {
        return false;
    };
    // SAFETY: `Current::get()` pins `owner` through this turn's context.
    if unsafe { owner.as_ref() }.native.is_none() {
        return false;
    }
    // SAFETY: `parent` is null or live for this call.
    unsafe { parent.as_ref() }.is_some_and(|parent| {
        let exec = parent.execution();
        !exec.resumed_by_operation && exec.construction().is_none()
    })
}

/// Resume a handler turn reported as part of a wait cycle, waking both any
/// suspended coroutine frame and any stackful wait parked in an ordinary
/// function on that turn.
pub(super) fn report_handler(actor: ActorIncarnation) {
    super::wake_turn(actor);
    let _ = live_actors::with_live_incarnation(actor, |pin| {
        if let Some(native) = pin.actor().native.as_ref() {
            native.turn.wake_for_cycle_report();
        }
    });
}

/// Invalidate before readiness makes the actor runnable. The operation arms
/// its candidate again before the next poll, then confirms only a pending poll.
#[inline]
pub(crate) fn ready(actor: ActorIncarnation) {
    let _ = LiveTurns.with_turn(actor, |turn| turn.handler.disarm());
}

/// Withdraw the wait that a crash another thread asked for cuts short. A
/// caller refused by this actor's budget waits for that crash and is no part
/// of a cycle.
pub(crate) fn withdraw_for_crash(actor: &crate::actor::HewActor) {
    actor.turn().handler.withdraw_for_crash();
}

/// A step that cannot fault may have left `actor`'s turn stuck. Resume a wait
/// of the cycle that closed, if it did: that wait's next poll checks again and
/// faults.
pub(crate) fn report_closed(actor: ActorIncarnation) {
    if refuted(actor, &LiveTurns) || ClosedSet::from(actor, &LiveTurns).is_none() {
        // The step may instead have left the turn waiting on another node.
        remote::start(actor);
        return;
    }
    let report = {
        let _confirming = CYCLE_CHECK_LOCK.lock_or_recover();
        match ClosedSet::from(actor, &LiveTurns) {
            Some(set) if set.confirm(&LiveTurns, None) => set.reportable(&LiveTurns),
            _ => return,
        }
    };
    match report {
        Some(Report::Handler(actor)) => report_handler(actor),
        Some(Report::Task(task)) => {
            if let Some(execution) = task.root.get().and_then(TaskRoot::upgrade) {
                execution.notify();
            }
        }
        Some(Report::Operation(waker)) => waker.wake(),
        None => {}
    }
}

/// The wait record of a task, joined to the turn of `actor` if it is live.
pub(crate) fn fork(actor: ActorIncarnation) -> Arc<TaskWait> {
    let task = Arc::<TaskWait>::default();
    if let Some(turn) = with_turn(actor, |turn| turn.share_tasks(actor)) {
        task.join(&turn);
    }
    task
}

/// Move a frozen task to the turn of the actor that took over its frame, or
/// out of every turn when none did.
pub(crate) fn rehome(task: &Arc<TaskWait>, actor: ActorIncarnation) {
    let turn = with_turn(actor, |turn| turn.share_tasks(actor));
    if let Some(left) = task.rehome(turn.as_ref()) {
        report_closed(left);
    }
}

/// The wait record of the task this thread polls, in or outside a turn.
pub(crate) fn polled_task() -> Option<Arc<TaskWait>> {
    // SAFETY: an installed context stays live until this thread replaces it,
    // and the executor it names holds one reference to its wait record.
    unsafe {
        let task = crate::execution_context::current_context()
            .as_ref()?
            .task_wait;
        if task.is_null() {
            return None;
        }
        Arc::increment_strong_count(task);
        Some(Arc::from_raw(task))
    }
}

/// Withdraw an ended task from its turn, after its observers were woken.
pub(crate) fn finish(task: &TaskWait) {
    if let Some(left) = task.leave() {
        report_closed(left);
    }
}

/// Arm a wait on tasks of the current turn before the operation checks them.
///
/// # Safety
/// `state` is the live state of the invocation that waits.
#[no_mangle]
pub unsafe extern "C" fn hew_actor_turn_wait_prepare(state: *const HewCoroState) -> u64 {
    // SAFETY: the caller holds its invocation state throughout this call.
    let execution = unsafe { &*state }.execution();
    let current = Current::get();
    if Alternatives::collect(current) {
        return 0;
    }
    if execution.construction().is_some() {
        return Constructing::prepare(current, execution, &Wait::default()).seq;
    }
    let seq = current.install(&Wait::default());
    current.prepare(seq);
    seq
}

/// Confirm a wait on tasks of the current turn as pending. It can be the step
/// that closes a cycle, but never faults itself.
///
/// # Safety
/// `state` is the live state of the invocation that prepared `seq` in this
/// poll.
#[no_mangle]
pub unsafe extern "C" fn hew_actor_turn_wait_pending(state: *const HewCoroState, seq: u64) {
    // SAFETY: the caller holds its invocation state throughout this call.
    let execution = unsafe { &*state }.execution();
    let current = Current::get();
    if Alternatives::collect(current) {
        Alternatives::park([]);
        return;
    }
    let actor = if execution.construction().is_some() {
        // Only the polling continuation registers for the actors it
        // constructs: their current registrations are the ones it prepared.
        let current_seq = |actor| {
            let seq = LiveTurns.with_turn(actor, |turn| turn.handler.current())?;
            Some((actor, seq))
        };
        Constructing {
            continuation: None,
            seq,
            actors: Construction::actors(execution)
                .into_iter()
                .filter_map(current_seq)
                .collect(),
        }
        .try_mark_pending(current)
    } else {
        current.try_mark_pending(seq)
    };
    if let Some(actor) = actor {
        report_closed(actor);
    }
}

/// Whether some actor turn may wait on the operations of `state`'s invocation.
///
/// # Safety
/// `state` is live.
pub(crate) unsafe fn polled_in_turn(state: *const HewCoroState) -> bool {
    // SAFETY: the caller retains its state for this call.
    Current::registers(unsafe { &*state }.execution())
}

/// Create a wait on every one of `targets` as an alternative. Without targets
/// it waits on tasks of its own turn alone.
pub(crate) fn select_alternatives(targets: Vec<ActorIncarnation>) -> *mut HewActorWaitEdge {
    let mut targets = targets.into_iter();
    HewActorWaitEdge::alloc(targets.next(), targets.collect(), 3)
}

/// Create a wait on `target`, also outside every actor turn: a generator's
/// body can start an operation there that an actor waits on later.
#[inline]
pub(crate) fn new_edge(target: Option<ActorIncarnation>, operation: i32) -> *mut HewActorWaitEdge {
    match target.filter(|target| !target.is_none()) {
        Some(target) => HewActorWaitEdge::alloc(Some(target), Box::default(), operation),
        None => ptr::null_mut(),
    }
}

/// Create a dependency on the target incarnation already captured by a
/// local actor call during submission, avoiding a redundant handle and
/// live-actor registry lookup.
///
/// # Safety
/// `call` remains live through this call.
#[no_mangle]
pub unsafe extern "C" fn hew_actor_wait_edge_new_for_call(
    call: *const crate::actor_call_native::HewActorCall,
    operation: i32,
) -> *mut HewActorWaitEdge {
    // SAFETY: the caller exclusively owns this live call operation.
    let Some(call) = (unsafe { call.as_ref() }) else {
        return ptr::null_mut();
    };
    if call.target.is_some() {
        return new_edge(call.target, operation);
    }
    let Some(escape) = call.remote_escape() else {
        return ptr::null_mut();
    };
    let edge = HewActorWaitEdge::alloc(Some(remote::register(escape)), Box::default(), operation);
    // SAFETY: the edge was just allocated and is not yet shared.
    unsafe { (*edge).owns_remote = true };
    edge
}

/// Create a dependency on the incarnation selected by a terminal observer.
/// A role's owner token is a supervisor, so resolving that token independently
/// cannot prove an actor wait cycle and can select a different child after a
/// restart.
///
/// # Safety
/// `wait` remains live through this call.
#[no_mangle]
pub unsafe extern "C" fn hew_actor_wait_edge_new_for_wait(
    wait: *const crate::actor_native::HewNativeActorWait,
    operation: i32,
) -> *mut HewActorWaitEdge {
    // SAFETY: the caller retains this wait until the edge is created.
    let wait = unsafe { &*wait };
    wait.rolls_back.set(operation == MANDATORY_CLEANUP);
    new_edge(Some(wait.target), operation)
}

/// Arm before checking the operation predicate, closing registration/wake races.
///
/// # Safety
/// `edge` is null or one live operation-owned edge; `state` is the live state
/// of the invocation polling that operation.
#[no_mangle]
pub unsafe extern "C" fn hew_actor_wait_edge_prepare(
    edge: *mut HewActorWaitEdge,
    state: *const HewCoroState,
) {
    // SAFETY: the operation exclusively drives its edge under a live state.
    unsafe {
        if let Some(edge) = edge.as_mut() {
            edge.prepare((*state).execution());
        }
    }
}

/// Confirm a pending predicate and return 1 only when it closes a local cycle.
/// Wakes and confirmations synchronize through the slot's `SeqCst` state so
/// neither can resurrect a wake that happened between predicate inspection and
/// this confirmation, and two actors closing a cycle concurrently cannot both
/// miss each other's pending state.
///
/// # Safety
/// `edge` is null or a live edge prepared before the last pending poll.
#[no_mangle]
pub unsafe extern "C" fn hew_actor_wait_edge_pending(edge: *mut HewActorWaitEdge) -> i32 {
    // SAFETY: the operation exclusively drives its edge.
    unsafe { edge.as_mut() }.map_or(0, HewActorWaitEdge::pending)
}

/// Materialize the diagnosed cycle as an ordinary owned logical fault.
///
/// # Safety
/// `edge` is live and its pending confirmation reported a cycle.
///
/// # Panics
/// Panics when the edge reported no cycle.
#[no_mangle]
pub unsafe extern "C" fn hew_actor_wait_edge_fault(
    edge: *const HewActorWaitEdge,
) -> *mut crate::fault::HewFault {
    // SAFETY: the operation retains the diagnosed edge until this copy returns.
    let edge = unsafe { &*edge };
    Box::into_raw(Box::new(crate::fault::HewFault::with_message(
        crate::internal::types::HEW_TRAP_ACTOR_WAIT_CYCLE,
        edge.diagnostic
            .as_deref()
            .expect("confirmed actor cycle")
            .to_owned(),
    )))
}

/// Release the registration before the enclosing invocation can finish.
///
/// # Safety
/// The pointer is null or the unique edge pointer returned at construction.
#[no_mangle]
pub unsafe extern "C" fn hew_actor_wait_edge_free(edge: *mut HewActorWaitEdge) {
    if edge.is_null() {
        return;
    }
    // SAFETY: this call consumes the operation's unique boxed edge.
    unsafe {
        if (*edge).owns_remote {
            remote::unregister((*edge).primary_target.unwrap_or(ActorIncarnation::NONE));
        }
        let handler = (*edge).handler;
        if !handler.is_none() {
            let _ = with_turn(handler, |turn| turn.handler.retire((*edge).seq));
        } else if (*edge).task.is_some() || (*edge).binding.is_some() {
            (*edge).retire();
        }
        let edge_ref = &*edge;
        if edge_ref.extra_targets.is_empty()
            && edge_ref.task.is_none()
            && edge_ref.binding.is_none()
            && edge_ref.diagnostic.is_none()
        {
            let displaced = crate::turn_poll::put_cached_wait_edge(edge);
            if !displaced.is_null() {
                crate::recycle::free_boxed(&EDGES, displaced);
            }
            return;
        }
        crate::recycle::free_boxed(&EDGES, edge);
    }
}

/// Free a turn's idle cached wait edge when the turn settles.
pub(crate) fn clear_cached_wait_edge() {
    let edge = crate::turn_poll::take_cached_wait_edge();
    if !edge.is_null() {
        // SAFETY: the turn owns this idle cached edge exclusively.
        unsafe { drop_cached_wait_edge(edge) };
    }
}

/// Release an idle cached wait edge held by a dropped parked turn.
///
/// # Safety
/// `edge` is a live idle `HewActorWaitEdge` previously stored in `TurnHot`.
pub(crate) unsafe fn drop_cached_wait_edge(edge: *mut HewActorWaitEdge) {
    // SAFETY: `edge` was allocated via `recycle::boxed(&EDGES, ...)` and is idle.
    unsafe { crate::recycle::free_boxed(&EDGES, edge) };
}

thread_local! {
    /// Retired wait-edge blocks, reused by the next edge made on this thread.
    static EDGES: crate::recycle::BoxCache<HewActorWaitEdge> =
        const { crate::recycle::BoxCache::new() };
}

// Neither Miri nor TSan can follow Loom's stack switching.
#[cfg(all(test, not(miri), not(hew_tsan), not(target_arch = "wasm32")))]
#[path = "actor_native_wait_graph_loom.rs"]
mod loom_models;

/// The slot's own protocol, without live actors, on every target.
#[cfg(test)]
mod slot_tests {
    use super::slot::WaitSlot;
    use super::*;

    fn target(id: u64) -> ActorIncarnation {
        ActorIncarnation::from_parts(id, local_handles::HewLocalPidId::for_actor_address(id))
    }

    fn on(id: u64) -> Wait<'static> {
        Wait {
            primary: Some(target(id)),
            ..Wait::default()
        }
    }

    #[test]
    fn a_wake_or_a_re_pend_ends_the_pending_period_a_walk_read() {
        let slot = WaitSlot::default();
        assert!(slot.snapshot_if_pending().is_none(), "never installed");
        let first = slot.install(&on(10));
        assert!(
            slot.snapshot_if_pending().is_none(),
            "installed, not pending"
        );
        assert!(!slot.try_mark_pending(first), "a disarmed slot cannot pend");
        slot.prepare(first);
        assert!(slot.try_mark_pending(first));
        let node = slot.snapshot_if_pending().expect("pending");
        assert_eq!(node.seq, first);
        assert_eq!(node.primary_target, Some(target(10)));
        assert!(node.can_fault());
        assert!(slot.pending_since(&node));
        // A wake that loses its race re-pends the same registration.
        assert!(slot.disarm());
        assert!(!slot.disarm(), "an idle slot reports no interrupted wait");
        slot.prepare(first);
        assert!(slot.try_mark_pending(first));
        assert!(!slot.pending_since(&node), "the re-pend began a new period");
        assert!(!slot.claim_pending(&node), "a stale read claims nothing");
        let again = slot.snapshot_if_pending().expect("pending again");
        assert!(slot.claim_pending(&again));
        assert!(!slot.is_pending());
        assert!(!slot.retire(first), "the claim ended the pending period");
        assert!(slot.snapshot_if_pending().is_none());
    }

    #[test]
    fn a_newer_registration_replaces_an_older_one() {
        let slot = WaitSlot::default();
        let extra = [target(30)];
        let select = Wait {
            extra: &extra,
            ..on(10)
        };
        let older = slot.install(&select);
        let newer = slot.install(&on(20));
        assert!(newer > older);
        slot.prepare(older);
        assert!(
            !slot.try_mark_pending(older),
            "the older registration is gone"
        );
        slot.prepare(newer);
        assert!(slot.try_mark_pending(newer));
        assert!(!slot.retire(older));
        let node = slot.snapshot_if_pending().expect("the newer wait survives");
        assert_eq!(node.targets(), [target(20)]);
        assert!(slot.retire(newer), "a destroyed wait was still pending");
        let select = slot.install(&select);
        slot.prepare(select);
        assert!(slot.try_mark_pending(select));
        let node = slot.snapshot_if_pending().expect("pending select");
        assert_eq!(node.targets(), [target(10), target(30)]);
        assert!(slot.retire(select));
        let cleanup = slot.install(&Wait {
            shielded: true,
            ..on(10)
        });
        slot.prepare(cleanup);
        assert!(slot.try_mark_pending(cleanup));
        let node = slot.snapshot_if_pending().expect("pending cleanup");
        assert!(!node.can_fault());
        assert_eq!(node.targets(), [target(10)]);
    }
}

#[cfg(all(test, not(target_arch = "wasm32")))]
#[path = "actor_native_wait_graph_tests.rs"]
mod tests;

/// Whether a selection is polling its arms on this thread.
pub(crate) fn selecting() -> bool {
    !current_selection().is_null()
}

/// One reader owns the obligation to release a producer's turn. The slot
/// is separate from the producer's execution wait, since it gates subsequent
/// messages even while the body can still yield more items.
#[derive(Debug)]
pub(crate) struct StreamRelease(ActorIncarnation, u64);

impl StreamRelease {
    pub(crate) fn install(producer: ActorIncarnation, reader: ActorIncarnation) -> Option<Self> {
        if producer.is_none() || reader.is_none() {
            return None;
        }
        with_turn(producer, |turn| {
            let slot = &turn.stream_release;
            let seq = slot.install(&Wait {
                primary: Some(reader),
                shielded: true,
                ..Wait::default()
            });
            slot.prepare(seq);
            slot.try_mark_pending(seq);
            Self(producer, seq)
        })
    }
}

impl Drop for StreamRelease {
    fn drop(&mut self) {
        let _ = with_turn(self.0, |turn| turn.stream_release.retire(self.1));
    }
}
