//! The dependency set of one actor turn, and the walk that proves a closed
//! set of stuck turns.
//!
//! A turn's continuations are its handler and the tasks it forked. Each waits
//! through its own [`WaitSlot`]; the turn is stuck once every one of them is
//! pending there, and its dependencies are the targets of all of them. Like
//! the slot, this file compiles against Loom's primitives for the models.

use super::slot::{PendingNode, WaitSlot};
use super::sync::{
    AtomicBool, AtomicI32, AtomicPtr, AtomicU64, AtomicU8, AtomicUsize, Mutex, MutexGuard, Ordering,
};
use super::{OwnedWaker, TaskRoot};
use crate::lifetime::live_actors::ActorIncarnation;
use rustc_hash::FxHashSet;
use std::ptr;
use std::sync::{Arc, OnceLock, PoisonError, Weak};

/// One forked task's wait, retained by its executor and by its turn.
#[derive(Debug, Default)]
pub struct TaskWait {
    pub(crate) delivery: super::Delivery,
    pub(crate) slot: WaitSlot,
    /// The turn owns its members. A late wake may retain this record past
    /// turn retirement, so the back reference must not keep the set alive.
    /// The lock makes leaving the pending period and counting it one step.
    membership: Mutex<Weak<TurnTasks>>,
    joined: AtomicBool,
    /// Its place among the members of its turn, guarded by their lock.
    index: AtomicUsize,
    /// Resumes the task, for a report that must reach its wait.
    pub(crate) root: OnceLock<TaskRoot>,
    /// Whether the task is parked or blocked on an ordinary-function wait.
    /// Only the signal that holds the task's record sets or clears it.
    stackful: AtomicBool,
}

/// The live tasks of one actor's turn.
#[derive(Debug)]
pub(crate) struct TurnTasks {
    owner: ActorIncarnation,
    /// Live tasks that are not pending in the graph.
    unparked: AtomicUsize,
    members: Mutex<Members>,
}

#[derive(Debug, Default)]
struct Members {
    /// Counts changes to the set, so a walk can tell that it did not change.
    version: u64,
    tasks: Vec<Arc<TaskWait>>,
}

/// A handler can span several activations, including time spent runnable
/// after a yield. Its origin stays the same until the handler finishes.
#[derive(Clone, Copy, Debug)]
#[repr(u8)]
pub(crate) enum DispatchKind {
    Idle = 0,
    Ordinary,
    Periodic,
    /// The handler delivered its result. Only the worker's epilogue remains.
    Replied,
}

/// One actor's turn, stored inside [`crate::actor::HewActor`].
#[derive(Debug, Default)]
pub(crate) struct ActorTurn {
    dispatch: AtomicU8,
    /// When the turn began its message, on the runtime clock; zero while
    /// nothing reads turn times.
    began_ns: AtomicU64,
    /// The message type of the turn's message, kept while its handler parks.
    message: AtomicI32,
    pub(crate) edge: crate::edges::OpenEdge,
    pub(crate) handler: WaitSlot,
    /// While the reader holds an item, a new handler cannot start even
    /// if the current stream producer finishes computing.
    pub(crate) stream_release: WaitSlot,
    /// Null until a turn of this actor first forks a task.
    tasks: AtomicPtr<TurnTasks>,
}

#[cfg_attr(feature = "std-locks", track_caller)]
fn lock<T>(mutex: &Mutex<T>) -> MutexGuard<'_, T> {
    mutex.lock().unwrap_or_else(PoisonError::into_inner)
}

impl TurnTasks {
    fn new(owner: ActorIncarnation) -> Self {
        Self {
            owner,
            unparked: AtomicUsize::new(0),
            members: Mutex::new(Members::default()),
        }
    }

    /// Whether every live task is pending in the graph.
    fn all_parked(&self) -> bool {
        self.unparked.load(Ordering::SeqCst) == 0
    }

    fn version(&self) -> u64 {
        lock(&self.members).version
    }

    fn insert(&self, task: Arc<TaskWait>) {
        let mut members = lock(&self.members);
        members.version += 1;
        task.index.store(members.tasks.len(), Ordering::Relaxed);
        members.tasks.push(task);
    }

    fn remove(&self, task: &TaskWait) {
        let mut members = lock(&self.members);
        members.version += 1;
        let index = task.index.load(Ordering::Relaxed);
        let removed = members.tasks.swap_remove(index);
        if let Some(moved) = members.tasks.get(index) {
            moved.index.store(index, Ordering::Relaxed);
        }
        drop(members);
        drop(removed);
    }
}

impl TaskWait {
    /// Count the task as waiting in an ordinary function, or as running.
    pub(crate) fn set_stackful_wait(&self, waiting: bool) {
        self.stackful.store(waiting, Ordering::Release);
    }

    /// Whether the task is parked or blocked in an ordinary function.
    pub(crate) fn stackful_waiting(&self) -> bool {
        self.stackful.load(Ordering::Acquire)
    }

    /// Join `turn` as a running task.
    pub(crate) fn join(self: &Arc<Self>, turn: &Arc<TurnTasks>) {
        let mut membership = lock(&self.membership);
        turn.unparked.fetch_add(1, Ordering::SeqCst);
        turn.insert(Arc::clone(self));
        *membership = Arc::downgrade(turn);
        self.joined.store(true, Ordering::Relaxed);
    }

    /// Whether the task is part of an actor's turn, for its own executor.
    #[inline]
    pub(crate) fn in_turn(&self) -> bool {
        self.joined.load(Ordering::Relaxed)
    }

    /// Confirm `reg_seq` as pending. The actor whose turn it was the last
    /// task to park, unless a wake disarmed it first or another task runs on.
    pub(crate) fn try_mark_pending(&self, reg_seq: u64) -> Option<ActorIncarnation> {
        let membership = lock(&self.membership);
        let turn = membership.upgrade()?;
        let last = self.slot.try_mark_pending(reg_seq)
            && turn.unparked.fetch_sub(1, Ordering::SeqCst) == 1;
        last.then_some(turn.owner)
    }

    /// Withdraw the wait before readiness makes the task runnable.
    pub(crate) fn wake(&self) {
        let membership = lock(&self.membership);
        Self::unpark(&membership, self.slot.disarm());
    }

    pub(crate) fn retire(&self, reg_seq: u64) {
        let membership = lock(&self.membership);
        Self::unpark(&membership, self.slot.retire(reg_seq));
    }

    fn claim_pending(&self, node: &PendingNode) -> bool {
        let membership = lock(&self.membership);
        let claimed = self.slot.claim_pending(node);
        Self::unpark(&membership, claimed);
        claimed
    }

    fn unpark(membership: &Weak<TurnTasks>, was_pending: bool) {
        if was_pending {
            if let Some(turn) = membership.upgrade() {
                turn.unparked.fetch_add(1, Ordering::SeqCst);
            }
        }
    }

    /// Leave the turn of a task that is not pending. The actor whose turn has
    /// only parked tasks left.
    pub(crate) fn leave(&self) -> Option<ActorIncarnation> {
        let mut membership = lock(&self.membership);
        let turn = std::mem::take(&mut *membership).upgrade()?;
        turn.remove(self);
        let last = turn.unparked.fetch_sub(1, Ordering::SeqCst) == 1;
        last.then_some(turn.owner)
    }

    /// Move a task that no one runs to the turn that took over its frame, or
    /// out of every turn. The actor whose turn it left with only parked tasks.
    pub(crate) fn rehome(
        self: &Arc<Self>,
        next: Option<&Arc<TurnTasks>>,
    ) -> Option<ActorIncarnation> {
        let mut membership = lock(&self.membership);
        let pending = self.slot.is_pending();
        if let (Some(next), false) = (next, pending) {
            next.unparked.fetch_add(1, Ordering::SeqCst);
        }
        let previous = membership.upgrade();
        if let Some(previous) = &previous {
            previous.remove(self);
        }
        if let Some(next) = next {
            next.insert(Arc::clone(self));
        }
        self.joined.store(next.is_some(), Ordering::Relaxed);
        *membership = next.map_or_else(Weak::new, Arc::downgrade);
        let previous = previous?;
        let last = if pending {
            previous.all_parked()
        } else {
            previous.unparked.fetch_sub(1, Ordering::SeqCst) == 1
        };
        last.then_some(previous.owner)
    }
}

impl ActorTurn {
    pub(crate) fn set_dispatch(&self, kind: DispatchKind) {
        self.dispatch.store(kind as u8, Ordering::Release);
    }

    pub(crate) fn set_began_ns(&self, began_ns: u64) {
        self.began_ns.store(began_ns, Ordering::Relaxed);
    }

    pub(crate) fn set_message(&self, message: i32) {
        self.message.store(message, Ordering::Relaxed);
    }

    /// The message type of the turn in progress or parked.
    pub(crate) fn message(&self) -> i32 {
        self.message.load(Ordering::Relaxed)
    }

    /// When the message in progress began, if one is and turns are timed.
    pub(crate) fn began_ns(&self) -> Option<u64> {
        if !matches!(
            self.dispatch(),
            DispatchKind::Ordinary | DispatchKind::Periodic
        ) {
            return None;
        }
        Some(self.began_ns.load(Ordering::Relaxed)).filter(|began| *began != 0)
    }

    /// The actors that the turn's handler and tasks wait for, each once.
    /// Unlike the stuck-turn walk, this reads each wait on its own: some of
    /// them may end meanwhile.
    pub(crate) fn waiting_for(&self) -> Vec<ActorIncarnation> {
        let tasks = self
            .tasks()
            .map(|tasks| lock(&tasks.members).tasks.clone())
            .unwrap_or_default();
        let slots = [&self.stream_release, &self.handler]
            .into_iter()
            .chain(tasks.iter().map(|task| &task.slot));
        let mut targets = Vec::new();
        for node in slots.filter_map(WaitSlot::snapshot_if_pending) {
            for target in (0..).map_while(|index| node.target(index)) {
                if !targets.contains(&target) {
                    targets.push(target);
                }
            }
        }
        targets
    }

    pub(crate) fn dispatch(&self) -> DispatchKind {
        match self.dispatch.load(Ordering::Acquire) {
            kind if kind == DispatchKind::Idle as u8 => DispatchKind::Idle,
            kind if kind == DispatchKind::Ordinary as u8 => DispatchKind::Ordinary,
            kind if kind == DispatchKind::Periodic as u8 => DispatchKind::Periodic,
            kind if kind == DispatchKind::Replied as u8 => DispatchKind::Replied,
            _ => unreachable!("invalid actor dispatch kind"),
        }
    }

    fn tasks(&self) -> Option<&TurnTasks> {
        // SAFETY: a published pointer holds this turn's own reference until
        // the turn is dropped.
        unsafe { self.tasks.load(Ordering::Acquire).as_ref() }
    }

    /// Pin the task set while a new member joins this turn.
    pub(crate) fn share_tasks(&self, owner: ActorIncarnation) -> Arc<TurnTasks> {
        let mut shared = self.tasks.load(Ordering::Acquire);
        if shared.is_null() {
            let fresh = Arc::into_raw(Arc::new(TurnTasks::new(owner))).cast_mut();
            match self.tasks.compare_exchange(
                ptr::null_mut(),
                fresh,
                Ordering::AcqRel,
                Ordering::Acquire,
            ) {
                Ok(_) => shared = fresh,
                Err(winner) => {
                    // SAFETY: the losing allocation was never published.
                    drop(unsafe { Arc::from_raw(fresh.cast_const()) });
                    shared = winner;
                }
            }
        }
        // SAFETY: the published reference lives as long as this turn; the
        // caller's is one more.
        unsafe {
            Arc::increment_strong_count(shared.cast_const());
            Arc::from_raw(shared.cast_const())
        }
    }

    /// Read a stuck turn, or `None` when some continuation of it is not
    /// pending in the graph.
    fn read(&self, actor: ActorIncarnation) -> Option<TurnRead> {
        if let Some(handler) = self.stream_release.snapshot_if_pending() {
            return Some(TurnRead {
                actor,
                handler,
                release: true,
                version: 0,
                tasks: Vec::new(),
                target: 0,
            });
        }
        self.read_handler(actor)
    }

    fn read_handler(&self, actor: ActorIncarnation) -> Option<TurnRead> {
        let handler = self.handler.snapshot_if_pending()?;
        let version = match self.tasks() {
            None => 0,
            // Read before any member, so an unchanged version covers them all.
            Some(tasks) => {
                let version = tasks.version();
                if !tasks.all_parked() {
                    return None;
                }
                version
            }
        };
        Some(TurnRead {
            actor,
            version,
            handler,
            release: false,
            tasks: Vec::new(),
            target: 0,
        })
    }

    pub(crate) fn blocked(&self) -> bool {
        self.handler.is_pending() || self.stream_release.is_pending()
    }

    /// The first dependency of a turn that may be stuck, which refutes most
    /// walks before they start.
    fn first_dependency(&self) -> Option<ActorIncarnation> {
        if let Some(node) = self.stream_release.snapshot_if_pending() {
            return node.target(0);
        }
        let handler = self.handler.snapshot_if_pending()?;
        let of_task = || {
            let members = lock(&self.tasks()?.members);
            members
                .tasks
                .iter()
                .find_map(|task| task.slot.snapshot_if_pending()?.target(0))
        };
        if self.tasks().is_some_and(|tasks| !tasks.all_parked()) {
            return None;
        }
        handler.target(0).or_else(of_task)
    }

    fn member(&self, index: usize) -> Option<Arc<TaskWait>> {
        lock(&self.tasks()?.members).tasks.get(index).cloned()
    }

    /// Whether the turn has stayed stuck since `read`, apart from `own`.
    fn stuck_since(&self, read: &TurnRead, own: Option<&Continuation>) -> bool {
        if read.release {
            return self.stream_release.pending_since(&read.handler);
        }
        let own_handler = matches!(own, Some(Continuation::Handler(actor)) if *actor == read.actor);
        let own_task = |task: &Arc<TaskWait>| matches!(own, Some(Continuation::Task(own)) if Arc::ptr_eq(task, own));
        (own_handler || self.handler.pending_since(&read.handler))
            && read
                .tasks
                .iter()
                .all(|(task, node)| own_task(task) || task.slot.pending_since(node))
            && self.tasks().map_or(0, TurnTasks::version) == read.version
    }
}

impl Drop for ActorTurn {
    fn drop(&mut self) {
        let tasks = self.tasks.load(Ordering::Acquire);
        if !tasks.is_null() {
            // SAFETY: the turn owns the reference it published.
            drop(unsafe { Arc::from_raw(tasks.cast_const()) });
        }
    }
}

/// One continuation of an actor turn.
#[derive(Clone, Debug)]
pub(crate) enum Continuation {
    Handler(ActorIncarnation),
    Task(Arc<TaskWait>),
}

/// Where a walk finds the turn of a live actor.
pub(crate) trait Turns {
    /// `None` when `actor` is no longer live: it answers nothing, and waits on
    /// it fail rather than block.
    fn with_turn<R>(&self, actor: ActorIncarnation, f: impl FnOnce(&ActorTurn) -> R) -> Option<R>;
}

/// One stuck turn as a walk read it, one continuation at a time.
#[derive(Debug)]
struct TurnRead {
    actor: ActorIncarnation,
    version: u64,
    handler: PendingNode,
    release: bool,
    tasks: Vec<(Arc<TaskWait>, PendingNode)>,
    /// The next target to visit of the continuation read last.
    target: usize,
}

impl TurnRead {
    /// The turn's next dependency, reading one more member only when the
    /// continuations read so far have no more. `Err` when the turn is seen not
    /// to be stuck.
    fn next_dependency(&mut self, turns: &impl Turns) -> Result<Option<ActorIncarnation>, ()> {
        loop {
            let node = self.tasks.last().map_or(&self.handler, |(_, node)| node);
            if let Some(target) = node.target(self.target) {
                self.target += 1;
                return Ok(Some(target));
            }
            if self.release {
                return Ok(None);
            }
            let member = turns
                .with_turn(self.actor, |turn| turn.member(self.tasks.len()))
                .ok_or(())?;
            let Some(task) = member else {
                return Ok(None);
            };
            let node = task.slot.snapshot_if_pending().ok_or(())?;
            self.tasks.push((task, node));
            self.target = 0;
        }
    }

    /// The first dependency of the turn, for the reported path.
    fn first_dependency(&self) -> Option<ActorIncarnation> {
        std::iter::once(&self.handler)
            .chain(self.tasks.iter().map(|(_, node)| node))
            .find_map(|node| node.target(0))
    }
}

/// Whether some continuation of `actor`'s turn, or of its first dependency,
/// still runs, so that no walk from it can close.
pub(crate) fn refuted(actor: ActorIncarnation, turns: &impl Turns) -> bool {
    let dependency = turns
        .with_turn(actor, ActorTurn::first_dependency)
        .flatten();
    !dependency.is_some_and(|target| turns.with_turn(target, ActorTurn::blocked).unwrap_or(false))
}

/// A set of turns, each read as stuck, whose dependencies all lie in it.
#[derive(Debug)]
pub(crate) struct ClosedSet {
    turns: Vec<TurnRead>,
}

impl ClosedSet {
    /// The stuck turns reachable from `start`, or `None` as soon as one of
    /// them is seen not to be stuck: a turn escapes when any of its
    /// dependencies can.
    pub(crate) fn from(start: ActorIncarnation, turns: &impl Turns) -> Option<Self> {
        let (set, escapes) = Self::walk(start, turns, |_| false)?;
        escapes.is_empty().then_some(set)
    }

    /// The stuck turns reachable from `start` when every one of them waits,
    /// apart from waits inside the set, on one wait `is_remote` names: an
    /// actor of another node. `None` when a turn is not stuck, when the set
    /// waits on no remote actor, or when it waits on two: either could reply.
    pub(crate) fn with_escape(
        start: ActorIncarnation,
        turns: &impl Turns,
        is_remote: impl Fn(ActorIncarnation) -> bool,
    ) -> Option<(Self, ActorIncarnation)> {
        let (set, escapes) = Self::walk(start, turns, is_remote)?;
        match escapes.as_slice() {
            [only] => Some((set, *only)),
            _ => None,
        }
    }

    fn walk(
        start: ActorIncarnation,
        turns: &impl Turns,
        is_remote: impl Fn(ActorIncarnation) -> bool,
    ) -> Option<(Self, Vec<ActorIncarnation>)> {
        let read = |actor| turns.with_turn(actor, |turn| turn.read(actor)).flatten();
        let mut reads = vec![turns
            .with_turn(start, |turn| turn.read_handler(start))
            .flatten()?];
        let mut seen = SeenTurns::new(start);
        let mut open = vec![0];
        let mut depends = false;
        let mut escapes = Vec::new();
        while let Some(&current) = open.last() {
            match reads[current].next_dependency(turns) {
                Err(()) => return None,
                Ok(None) => {
                    open.pop();
                }
                Ok(Some(target)) => {
                    depends = true;
                    if !seen.insert(target) {
                        continue;
                    }
                    if is_remote(target) {
                        escapes.push(target);
                    } else {
                        reads.push(read(target)?);
                        open.push(reads.len() - 1);
                    }
                }
            }
        }
        // Waits on the turn's own tasks alone name no actor to report.
        depends.then_some((Self { turns: reads }, escapes))
    }

    /// Whether `actor`'s turn belongs to the set.
    pub(crate) fn contains(&self, actor: ActorIncarnation) -> bool {
        self.turns.iter().any(|read| read.actor == actor)
    }

    /// Whether all turns of the set were stuck at one instant. Each is read
    /// before any is checked here, so one that stayed stuck in between was
    /// stuck with all the others. `own`, if given, is the continuation running
    /// this check; claiming its registration proves the same of it.
    pub(crate) fn confirm(&self, turns: &impl Turns, own: Option<&Continuation>) -> bool {
        self.turns.iter().all(|read| {
            turns
                .with_turn(read.actor, |turn| turn.stuck_since(read, own))
                .unwrap_or(false)
        }) && own.is_none_or(|own| self.claim(turns, own))
    }

    /// `own` runs a continuation of the first turn.
    fn claim(&self, turns: &impl Turns, own: &Continuation) -> bool {
        let read = &self.turns[0];
        match own {
            Continuation::Handler(actor) => turns
                .with_turn(*actor, |turn| turn.handler.claim_pending(&read.handler))
                .unwrap_or(false),
            Continuation::Task(task) => read
                .tasks
                .iter()
                .find(|(member, _)| Arc::ptr_eq(member, task))
                .is_some_and(|(_, node)| task.claim_pending(node)),
        }
    }

    /// The actors on a path from the set's first turn, by way of `first` or
    /// its first dependency, to the first actor met twice.
    pub(crate) fn path(&self, first: Option<ActorIncarnation>) -> Vec<ActorIncarnation> {
        let mut path = vec![self.turns[0].actor];
        let mut next = first.or_else(|| self.turns[0].first_dependency());
        while let Some(actor) = next {
            let repeated = path.contains(&actor);
            path.push(actor);
            if repeated {
                break;
            }
            next = self
                .turns
                .iter()
                .find(|read| read.actor == actor)
                .and_then(TurnRead::first_dependency);
        }
        path
    }

    /// The wait of the set on `target`, for a report that faults it.
    pub(crate) fn report_waiting_on(
        &self,
        target: ActorIncarnation,
        turns: &impl Turns,
    ) -> Option<Report> {
        let waits_on =
            |node: &PendingNode| (0..).map_while(|i| node.target(i)).any(|t| t == target);
        self.turns.iter().find_map(|read| {
            if waits_on(&read.handler) && read.handler.can_fault() {
                let waker = turns.with_turn(read.actor, |turn| turn.handler.waker(&read.handler));
                return Some(match waker.flatten() {
                    Some(waker) => Report::Operation(waker),
                    None => Report::Handler(read.actor),
                });
            }
            let (task, node) = read
                .tasks
                .iter()
                .find(|(_, node)| waits_on(node) && node.can_fault())?;
            Some(match task.slot.waker(node) {
                Some(waker) => Report::Operation(waker),
                None => Report::Task(task.clone()),
            })
        })
    }

    /// A wait of the set that a report may fault, the first turn's first.
    pub(crate) fn reportable(&self, turns: &impl Turns) -> Option<Report> {
        self.turns.iter().find_map(|read| {
            if read.handler.can_fault() {
                let waker = turns.with_turn(read.actor, |turn| turn.handler.waker(&read.handler));
                return Some(match waker.flatten() {
                    Some(waker) => Report::Operation(waker),
                    None => Report::Handler(read.actor),
                });
            }
            let (task, node) = read.tasks.iter().find(|(_, node)| node.can_fault())?;
            Some(match task.slot.waker(node) {
                Some(waker) => Report::Operation(waker),
                None => Report::Task(task.clone()),
            })
        })
    }
}

/// Visited turns in one cycle walk: keeps a two-actor single-edge cycle inline
/// and allocates an [`FxHashSet`] only when a walk reaches three or more turns.
struct SeenTurns {
    first: ActorIncarnation,
    second: Option<ActorIncarnation>,
    rest: Option<FxHashSet<ActorIncarnation>>,
}

impl SeenTurns {
    fn new(first: ActorIncarnation) -> Self {
        Self {
            first,
            second: None,
            rest: None,
        }
    }

    fn insert(&mut self, actor: ActorIncarnation) -> bool {
        if actor == self.first {
            return false;
        }
        match self.second {
            None => {
                self.second = Some(actor);
                true
            }
            Some(second) if second == actor => false,
            Some(_) => self
                .rest
                .get_or_insert_with(FxHashSet::default)
                .insert(actor),
        }
    }
}

/// What to resume so that a wait's next poll reports a cycle.
#[derive(Debug)]
pub(crate) enum Report {
    Handler(ActorIncarnation),
    Task(Arc<TaskWait>),
    /// The wait's own operation, in a producer that only its wake resumes.
    Operation(OwnedWaker),
}
