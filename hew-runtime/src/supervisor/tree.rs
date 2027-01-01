//! One supervisor tree's shared supervision state, and the only way to it.
//!
//! Every supervisor of a tree holds the same [`Tree`]. It keeps the
//! [`Forest`], which decides everything about crashes, restarts and stops
//! (`supervision`), behind one lock. A report applies one event under that
//! lock and returns [`Orders`]: the readers to wake and the commands to carry
//! out once every lock is released.
//!
//! Lock order: roster, then role book, then tree, then local handles or
//! mailbox, then timer registry. A reader that joins a role's stored facts with its ruling holds
//! the book across both, as does a writer that changes both.

use std::collections::{BTreeMap, HashMap, VecDeque};
use std::ffi::c_void;
use std::sync::atomic::{AtomicBool, AtomicUsize, Ordering};
use std::sync::{Arc, Mutex, OnceLock, Weak};

use crate::lifetime::live_actors::ActorPin;
use crate::lifetime::local_handles::{pin_current_supervisor, HewLocalPidId, SupervisorPin};
use crate::supervision::{
    Admission, ArmingId, Command, Declared, Event, FaultId, Forest, NodeId, Request, RoleIx, Ruling,
};
use crate::timer_wheel::HewTimerHandle;
use crate::util::MutexExt as _;

/// The supervisor incarnation `token` names, as its tree knows it.
pub(crate) fn node_id(token: HewLocalPidId) -> NodeId {
    NodeId(actor_id(token))
}

/// The token of the supervisor or actor known as `id`.
pub(crate) fn token_of(id: u64) -> HewLocalPidId {
    HewLocalPidId::from_usize(usize::try_from(id).expect("a token is one target word"))
}

/// The actor incarnation `token` names, as its tree knows it.
pub(crate) fn actor_id(token: HewLocalPidId) -> u64 {
    token.as_usize() as u64
}

/// One supervisor tree.
#[derive(Debug, Default)]
pub(crate) struct Tree {
    /// Its place among all trees.
    number: u64,
    forest: Mutex<Forest>,
    /// Role observers of the whole tree, woken after every event.
    pub(super) wakers: crate::wake::ReadinessRegistrations,
    /// A supervisor of the tree has begun to end. Until then no send needs to
    /// ask who is leaving. Never cleared: an ended subtree can be replaced,
    /// and senders then ask the state.
    ending: AtomicBool,
    /// The restart delays on the process wheel. Taken before the state.
    delays: Mutex<HashMap<ArmingId, Armed>>,
    /// The `restarted` waits on roles of the tree.
    awaited: Mutex<Vec<AwaitedRole>>,
    /// What was decided and has yet to be reported, in that order. Filled
    /// under the state's lock.
    reports: Mutex<VecDeque<Report>>,
    /// Held while reports are written, so that they appear in that order
    /// whichever thread writes them. Taken before a roster; no writer waits
    /// for a reader of stderr or of traces.
    reporting: Mutex<()>,
}

/// A decision that traces and stderr tell of.
#[derive(Debug)]
pub(super) struct Report {
    /// Its teardown waits for the pin, so another thread that ends it cannot
    /// finish before the report is made.
    pub(super) supervisor: SupervisorPin,
    pub(super) decision: Command,
    /// The trace the decision belongs to, which only its own thread knows.
    pub(super) trace: Option<crate::tracing::HewTraceContext>,
}

/// A delay's entry on the process wheel.
#[derive(Debug)]
struct Armed(HewTimerHandle);

// SAFETY: the handle only names the entry for its removal, which the wheel's
// generation check makes safe from any thread.
unsafe impl Send for Armed {}

/// Every tree that still has a supervisor, the oldest first, and whether
/// restarts are over. A tree leaves as it is dropped.
struct Trees {
    live: BTreeMap<u64, Weak<Tree>>,
    made: u64,
    cut: bool,
}

static TREES: Mutex<Trees> = Mutex::new(Trees {
    live: BTreeMap::new(),
    made: 0,
    cut: false,
});

/// Set before the first tree is listed. The program's exit reaches supervision
/// only through it, so a program without a supervisor doesn't link any.
static WRITE_REPORTS: OnceLock<fn()> = OnceLock::new();

impl Tree {
    /// A tree for a new top-level supervisor.
    pub(crate) fn new() -> Arc<Self> {
        WRITE_REPORTS.get_or_init(|| write_every_report);
        let mut trees = TREES.lock_or_recover();
        trees.made += 1;
        let mut tree = Self::default();
        tree.number = trees.made;
        let tree = Arc::new(tree);
        if trees.cut {
            let nothing_yet = tree.forest.lock_or_recover().apply(Event::Cut, 0);
            debug_assert!(nothing_yet.is_empty());
        }
        trees.live.insert(tree.number, Arc::downgrade(&tree));
        drop(trees);
        tree
    }

    /// Apply `event`. The caller may hold a roster and a book; it carries out
    /// the orders once it holds neither.
    pub(super) fn apply(self: &Arc<Self>, event: Event) -> Orders {
        self.change(|forest, now| {
            let background = forest.is_background_event(&event);
            ((), forest.apply(event, now), background)
        })
        .1
    }

    /// Admit a set member the program started (see [`Forest::admit`]).
    pub(super) fn admit(
        self: &Arc<Self>,
        node: NodeId,
        role: RoleIx,
        declared: Declared,
        actor: u64,
    ) -> (Admission, Orders) {
        self.change(|forest, now| {
            let background = declared.background;
            let admission = forest.admit(node, role, declared, actor, now);
            (admission, Vec::new(), background)
        })
    }

    /// Make a `change`, which answers what it decided and whether it is about
    /// `#[background]` children alone.
    fn change<T>(
        self: &Arc<Self>,
        change: impl FnOnce(&mut Forest, u64) -> (T, Vec<Command>, bool),
    ) -> (T, Orders) {
        let mut forest = self.forest.lock_or_recover();
        let (answer, commands, background) = change(&mut forest, crate::clock::runtime_now_ns());
        let mut closed = Vec::new();
        for command in &commands {
            match command {
                Command::EndNode { .. } => self.ending.store(true, Ordering::SeqCst),
                // An actor stops admitting before a reader can see the ruling
                // its end brings.
                Command::EndActor { actor, request, .. }
                | Command::DiscardActor { actor, request } => {
                    closed.extend(shut(*actor, *request));
                }
                _ => {}
            }
        }
        // Nothing that this event leads to has closed the supervisor yet.
        let reports: Vec<_> = commands.iter().filter_map(report_of).collect();
        if !reports.is_empty() {
            self.reports.lock_or_recover().extend(reports);
        }
        // Counted before a reader can see the new state.
        let background = background
            && commands
                .iter()
                .all(|command| forest.is_background_command(command));
        let under_way = UnderWay::begin(!background);
        drop(forest);
        let orders = Orders {
            tree: Arc::clone(self),
            commands,
            closed,
            under_way,
        };
        (answer, orders)
    }

    /// Apply `event` and carry out what follows. No supervision lock is held.
    pub(crate) fn report(self: &Arc<Self>, event: Event) {
        self.apply(event).carry_out();
    }

    /// Write every report that is due. On return the caller's own are written,
    /// by this thread or another. No supervision lock is held but a teardown's
    /// own, which no other thread waits for.
    pub(super) fn write_reports(&self) {
        let mut written = Vec::new();
        let turn = self.reporting.lock_or_recover();
        loop {
            let next = self.reports.lock_or_recover().pop_front();
            let Some(report) = next else { break };
            super::executor::write(&report);
            written.push(report);
        }
        // The last pin's release can run a teardown here, which reports too.
        drop(turn);
        drop(written);
    }

    /// Look at the state under its lock.
    pub(crate) fn read<T>(&self, read: impl FnOnce(&Forest) -> T) -> T {
        read(&self.forest.lock_or_recover())
    }

    /// Whether nothing holds the state at this moment.
    #[cfg(test)]
    pub(super) fn is_unlocked(&self) -> bool {
        self.forest.try_lock().is_ok()
    }

    pub(super) fn ruling(&self, node: NodeId, role: RoleIx) -> Ruling {
        self.read(|forest| forest.ruling(node, role))
    }

    /// The outermost supervisor at or above `node` that is ending.
    pub(crate) fn outermost_ending(&self, node: NodeId) -> Option<NodeId> {
        if !self.ending.load(Ordering::SeqCst) {
            return None;
        }
        self.read(|forest| forest.outermost_ending(node))
    }

    /// Whether `node` or a supervisor above it is ending.
    pub(crate) fn is_ending(&self, node: NodeId) -> bool {
        self.ending.load(Ordering::SeqCst) && self.read(|forest| forest.is_ending(node))
    }

    /// Wake whatever waits for a change in the tree.
    pub(super) fn changed(&self) {
        self.wakers.notify();
        crate::program_end::idle_edge();
    }

    pub(crate) fn register<T: crate::wake::WakeTarget + 'static>(&self, waker: &Arc<T>) {
        self.wakers.register(waker);
    }

    /// Put a restart delay on the process wheel, unless it was disarmed
    /// before this ran. A wheel that cannot hold it lets it pass at once.
    pub(super) fn arm(self: &Arc<Self>, node: NodeId, arming: ArmingId, delay_ns: u64) {
        let mut delays = self.delays.lock_or_recover();
        if !self.read(|forest| forest.awaits(node, arming)) {
            return;
        }
        let wheel = crate::timer_periodic::global_wheel();
        let armed = if wheel.is_null() {
            None
        } else {
            let delay = Box::into_raw(Box::new(Delay {
                tree: Arc::downgrade(self),
                node,
                arming,
            }));
            let at_ns = crate::clock::runtime_now_ns().saturating_add(delay_ns);
            // SAFETY: the process wheel lives for the process; the callback or
            // `disarm` takes the box back.
            let handle = unsafe {
                crate::timer_wheel::timer_wheel_schedule_precise_handle(
                    wheel,
                    crate::timer_deadline::Deadline::from_nanos(at_ns),
                    delay_elapsed,
                    delay.cast(),
                )
            };
            if handle.entry.is_null() {
                // SAFETY: the wheel refused the box, so it is still ours.
                drop(unsafe { Box::from_raw(delay) });
                None
            } else {
                Some(handle)
            }
        };
        if let Some(handle) = armed {
            delays.insert(arming, Armed(handle));
            return;
        }
        drop(delays);
        self.report(Event::DelayElapsed { node, arming });
    }

    /// Whether a restart delay is on the wheel.
    pub(super) fn has_armed(&self) -> bool {
        !self.delays.lock_or_recover().is_empty()
    }

    /// Whether a restart delay can end a `restarted` wait.
    fn awaits_delay(&self) -> bool {
        if !self.has_armed() {
            return false;
        }
        let roles = self.awaited.lock_or_recover().clone();
        roles.into_iter().any(|(owner, slot)| {
            super::role::role_view(owner, slot, None)
                .is_some_and(|view| self.read(|forest| forest.waits_on_delay(&view.address)))
        })
    }

    /// End every restart delay on the wheel now, as if its time had come.
    #[cfg(test)]
    pub(super) fn end_delays(self: &Arc<Self>, node: NodeId) {
        let armed: Vec<_> = self.delays.lock_or_recover().keys().copied().collect();
        for arming in armed {
            self.disarm(arming);
            self.report(Event::DelayElapsed { node, arming });
        }
    }

    /// Take a restart delay off the wheel. One that has fired, or was never
    /// put on it, needs nothing.
    pub(super) fn disarm(&self, arming: ArmingId) {
        let Some(Armed(handle)) = self.delays.lock_or_recover().remove(&arming) else {
            return;
        };
        // SAFETY: the generation check makes a fired entry a miss, and a hit
        // hands the box back.
        unsafe {
            let delay = crate::timer_wheel::hew_timer_wheel_remove(
                crate::timer_periodic::global_wheel(),
                handle.entry,
                handle.generation,
            );
            if !delay.is_null() {
                drop(Box::from_raw(delay.cast::<Delay>()));
            }
        }
    }

    /// Forget a set member's role, whose slot another member uses next.
    pub(super) fn retire(&self, node: NodeId, role: RoleIx) {
        self.forest.lock_or_recover().retire(node, role);
    }
}

impl Drop for Tree {
    fn drop(&mut self) {
        TREES.lock_or_recover().live.remove(&self.number);
    }
}

/// A restart delay on the process wheel.
struct Delay {
    tree: Weak<Tree>,
    node: NodeId,
    arming: ArmingId,
}

unsafe extern "C" fn delay_elapsed(data: *mut c_void) {
    // SAFETY: the wheel hands back the box `arm` gave it, once.
    let delay = unsafe { Box::from_raw(data.cast::<Delay>()) };
    if let Some(tree) = delay.tree.upgrade() {
        tree.delays.lock_or_recover().remove(&delay.arming);
        tree.report(Event::DelayElapsed {
            node: delay.node,
            arming: delay.arming,
        });
    }
}

/// The report `command` asks for.
fn report_of(command: &Command) -> Option<Report> {
    let (Command::Arm { node, .. }
    | Command::Restarting { node, .. }
    | Command::Exhausted { node, .. }
    | Command::Escalated { node, .. }) = *command
    else {
        return None;
    };
    Some(Report {
        supervisor: pin_current_supervisor(token_of(node.0))?,
        decision: command.clone(),
        trace: crate::tracing::supervisor_context(),
    })
}

/// How many orders are yet to be carried out, and how many there ever were.
#[derive(Debug)]
struct Count {
    under_way: AtomicUsize,
    issued: AtomicUsize,
}

impl Count {
    const fn new() -> Self {
        Self {
            under_way: AtomicUsize::new(0),
            issued: AtomicUsize::new(0),
        }
    }
}

static ALL: Count = Count::new();
/// Those about more than `#[background]` children, whose restarts hold no
/// program open.
static FOREGROUND: Count = Count::new();

fn count(foreground_only: bool) -> &'static Count {
    if foreground_only {
        &FOREGROUND
    } else {
        &ALL
    }
}

/// Orders that are yet to be carried out. Until then a tree's state can name a
/// step that no turn, timer or message stands for, so they are work of their
/// own: a delay that is over and whose build nobody was asked for, or a
/// supervisor that gave up and whose stop has yet to begin.
#[derive(Debug)]
pub(super) struct UnderWay {
    foreground: bool,
}

impl UnderWay {
    fn begin(foreground: bool) -> Self {
        let ticket = Self { foreground };
        for count in ticket.counts() {
            count.under_way.fetch_add(1, Ordering::SeqCst);
            count.issued.fetch_add(1, Ordering::SeqCst);
        }
        ticket
    }

    fn counts(&self) -> impl Iterator<Item = &'static Count> {
        [&ALL]
            .into_iter()
            .chain(self.foreground.then_some(&FOREGROUND))
    }
}

impl Drop for UnderWay {
    fn drop(&mut self) {
        for count in self.counts() {
            count.under_way.fetch_sub(1, Ordering::SeqCst);
        }
    }
}

/// Whether what some tree decided is yet to be carried out: anything, or what
/// is about more than `#[background]` children.
pub(crate) fn orders_under_way(foreground_only: bool) -> bool {
    count(foreground_only).under_way.load(Ordering::SeqCst) != 0
}

/// Grows with every change of a tree, or with those about more than
/// `#[background]` children.
pub(crate) fn orders_issued(foreground_only: bool) -> usize {
    count(foreground_only).issued.load(Ordering::SeqCst)
}

/// What an event leaves to do once every supervision lock is released.
#[must_use = "a report's commands are carried out after its locks are dropped"]
pub(crate) struct Orders {
    tree: Arc<Tree>,
    commands: Vec<Command>,
    /// Each actor whose admission closed stays until its end is requested.
    closed: Vec<ActorPin>,
    under_way: UnderWay,
}

impl Orders {
    /// End the actor in `seat` as `request` asks, after everything else. Its
    /// mailbox learns at once whether that cuts it, before it can run.
    pub(super) fn end_actor(&mut self, seat: &super::Seat, request: Request) {
        self.closed.extend(shut(actor_id(seat.token), request));
        self.commands.push(Command::EndActor {
            node: seat.node(),
            role: seat.role,
            actor: actor_id(seat.token),
            request,
        });
    }

    /// Carry out what `later` left to do after this.
    pub(super) fn append(&mut self, later: Self) {
        self.commands.extend(later.commands);
        self.closed.extend(later.closed);
        if later.under_way.foreground {
            self.under_way = later.under_way;
        }
    }

    pub(crate) fn carry_out(self) {
        super::executor::carry_out(&self.tree, self.commands, self.under_way);
    }
}

/// The supervisor an actor is a child of, as the actor's mailbox knows it.
#[derive(Debug)]
pub(crate) struct Membership {
    pub(super) tree: Arc<Tree>,
    pub(super) node: NodeId,
}

impl Membership {
    /// Whether `caller` can still send to this actor: until a supervisor above
    /// it ends, anyone; then a timer and the members of the outermost one.
    pub(crate) fn admits(&self, caller: crate::actor_caller::HewCallerStamp) -> bool {
        // A timer asks nothing of the tree.
        caller.is_timer()
            || self.tree.outermost_ending(self.node).is_none_or(|owner| {
                super::role::running_member(caller, |member| {
                    Arc::ptr_eq(&member.tree, &self.tree)
                        && self.tree.read(|forest| forest.is_below(member.node, owner))
                })
            })
    }
}

/// Refuse later sends to `actor`, whose end was decided.
fn shut(actor: u64, request: Request) -> Option<ActorPin> {
    let pin = crate::lifetime::live_actors::pin_actor(token_of(actor))?;
    let cause = super::executor::end_cause(&pin, request);
    // SAFETY: the pin keeps the incarnation live.
    unsafe { crate::actor::shut_for_end(pin.as_ptr(), cause) };
    Some(pin)
}

fn trees() -> Vec<Arc<Tree>> {
    TREES
        .lock_or_recover()
        .live
        .values()
        .filter_map(Weak::upgrade)
        .collect()
}

/// A role as an actor handle names it: its supervisor and the slot there.
type AwaitedRole = (crate::lifetime::local_handles::HewLocalPidId, super::Slot);

/// A `restarted` wait on a role of the tree, which a restart delay can end.
#[derive(Debug)]
pub(super) struct Awaited {
    tree: Arc<Tree>,
    role: AwaitedRole,
}

impl Awaited {
    pub(super) fn new(tree: &Arc<Tree>, role: AwaitedRole) -> Self {
        tree.awaited.lock_or_recover().push(role);
        let tree = Arc::clone(tree);
        Self { tree, role }
    }
}

impl Drop for Awaited {
    fn drop(&mut self) {
        let mut roles = self.tree.awaited.lock_or_recover();
        if let Some(at) = roles.iter().position(|role| *role == self.role) {
            roles.swap_remove(at);
        }
    }
}

/// Whether the restart delays wake nothing by themselves. After a shutdown
/// request one is there only for other work, and of that it can end only a
/// `restarted` wait (HEW-SPEC-2026 §5.9.3).
pub(crate) fn delays_yield() -> bool {
    crate::program_end::is_requested() && !trees().iter().any(|tree| tree.awaits_delay())
}

/// Whether `callback` ends a restart delay.
pub(crate) fn ends_a_delay(callback: crate::timer_wheel::HewTimerCb) -> bool {
    std::ptr::fn_addr_eq(callback, delay_elapsed as crate::timer_wheel::HewTimerCb)
}

/// Write what every supervisor has decided so far, for an ending of the process
/// that doesn't wait for the threads that decided it.
pub(crate) fn write_reports() {
    if let Some(write) = WRITE_REPORTS.get() {
        write();
    }
}

fn write_every_report() {
    for tree in trees() {
        tree.write_reports();
    }
}

/// A shutdown request or a termination signal arrived: constructions stop, and
/// a stop held behind one goes ahead (spec 5.3).
pub(crate) fn program_end() {
    for tree in trees() {
        tree.report(Event::ProgramEnd);
    }
}

/// No restart runs from here on, in any tree. What this ends, and whatever
/// waits for a role, hears of it once the result is carried out: work that is
/// cancelled along with the restarts is cancelled before that, or it could
/// find the role gone and run on.
pub(crate) fn cut_restarts() -> CutRestarts {
    TREES.lock_or_recover().cut = true;
    CutRestarts(trees().iter().map(|tree| tree.apply(Event::Cut)).collect())
}

/// The restarts [`cut_restarts`] gave up, which has yet to be told.
#[must_use = "what waits for a restart hears of its end when this is carried out"]
pub(crate) struct CutRestarts(Vec<Orders>);

impl CutRestarts {
    pub(crate) fn carry_out(self) {
        for orders in self.0 {
            orders.carry_out();
        }
    }
}

/// The deadline found nothing to cut, so the program still restarts what
/// crashes.
pub(crate) fn resume_restarts() {
    TREES.lock_or_recover().cut = false;
    for tree in trees() {
        tree.report(Event::CutNothing);
    }
}

/// A new runtime starts without the trees of the one before it.
pub(crate) fn reset() {
    let mut trees = TREES.lock_or_recover();
    trees.live.clear();
    trees.cut = false;
}

/// The crashes a restart under way answers, in every tree, with whether that
/// restart waits out a delay.
pub(crate) fn restarting_faults() -> Vec<(FaultId, bool)> {
    trees()
        .iter()
        .flat_map(|tree| tree.read(|forest| forest.restarting_faults().collect::<Vec<_>>()))
        .collect()
}

/// The roles that a restart has yet to bring back, except `#[background]` ones
/// and those an ordinary crash stands for. One that waits out its delay counts
/// if `delays` do.
pub(crate) fn foreground_returns(delays: bool) -> Vec<crate::exit_status::RoleLabel> {
    trees()
        .iter()
        .flat_map(|tree| tree.read(|forest| forest.foreground_returns(delays)))
        .filter_map(|(node, role)| {
            let pin = pin_current_supervisor(token_of(node.0))?;
            super::lifecycle::label_of(pin.supervisor(), role)
        })
        .collect()
}

/// Whether work of the program waits for the end of a supervised `actor`.
pub(crate) fn work_awaits_end(actor: &crate::actor::HewActor) -> bool {
    let completion = actor.native_completion();
    let seat = completion.and_then(|completion| completion.seat.get());
    seat.is_some_and(|seat| {
        let (node, role) = (seat.node(), seat.role);
        seat.tree()
            .read(|forest| forest.work_awaits_end(node, role))
    })
}

/// Whether a restart is under way in any tree that is `wanted`, by whether it
/// waits out a delay.
pub(crate) fn any_restart(wanted: impl Fn(bool) -> bool) -> bool {
    trees()
        .iter()
        .any(|tree| tree.read(|forest| forest.restarts().any(&wanted)))
}
