//! Sticky Close readiness, shared by Hew waits and protocol admission.

use super::queued_messages;
use crate::actor_native::wait_graph::{join, TaskWait};
use crate::lifetime::live_actors::ActorIncarnation;
use crate::util::MutexExt;
use std::collections::{BTreeMap, BTreeSet};
use std::sync::Mutex;
use std::sync::MutexGuard;

#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Debug)]
pub(crate) enum Owner {
    Library,
    Main,
    Task(usize),
    Actor(u64),
}

impl Owner {
    pub(crate) fn current() -> Self {
        if let Some(task) = crate::task_scope::checked::TaskExecution::current_task() {
            return Self::Task(task);
        }
        if crate::coro_root::current_context_is_process_root() {
            return Self::Main;
        }
        // SAFETY: the execution context belongs to this poll.
        let context = unsafe { crate::execution_context::current_context().as_ref() };
        match context {
            Some(context) if !context.actor.is_null() => Self::Actor(context.actor_id),
            _ => Self::Library,
        }
    }
}

/// Whose work a wait for Close is.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Waiter {
    /// An open handle, not running code.
    Handle,
    /// Code that only a `#[background]` actor's turn waits for.
    Background,
    Ordinary,
}

/// A wait for Close.
struct Wait {
    owner: Owner,
    waiter: Waiter,
    wake: Box<dyn Fn() + Send + Sync>,
}

impl Waiter {
    fn current() -> Self {
        if crate::actor::in_background() == Some(true) {
            Self::Background
        } else {
            Self::Ordinary
        }
    }
}

pub(crate) struct Observers {
    closed: bool,
    next: u64,
    pub(crate) joins: BTreeMap<u64, join::Join>,
    pub(crate) calls: BTreeMap<u64, std::sync::Arc<join::Pending>>,
    pub(crate) holds: BTreeMap<u64, (ActorIncarnation, Owner, bool)>,
    waits: BTreeMap<u64, Wait>,
}

pub(crate) fn observers() -> MutexGuard<'static, Observers> {
    static OBSERVERS: Mutex<Observers> = Mutex::new(Observers {
        closed: false,
        next: 0,
        waits: BTreeMap::new(),
        joins: BTreeMap::new(),
        calls: BTreeMap::new(),
        holds: BTreeMap::new(),
    });
    OBSERVERS.lock_or_recover()
}

#[cfg(not(target_arch = "wasm32"))]
pub(super) fn reset() {
    let stale = {
        let mut observers = observers();
        observers.closed = false;
        observers.joins.clear();
        observers.holds.clear();
        (
            std::mem::take(&mut observers.calls),
            std::mem::take(&mut observers.waits),
        )
    };
    drop(stale);
}

impl Observers {
    pub(crate) fn next_id(&mut self) -> u64 {
        let id = self.next;
        self.next += 1;
        id
    }
    /// Follow waits made exclusively on task completions. Each live child
    /// still counts its own work independently. A select with a stream,
    /// actor call or timer can make independent progress and has no join here.
    fn passive(&self) -> BTreeSet<Owner> {
        let mut passive: BTreeSet<_> = self
            .waits
            .values()
            .map(|wait| wait.owner)
            .filter(|owner| matches!(owner, Owner::Actor(_) | Owner::Task(_)))
            .collect();
        if !passive.is_empty() {
            loop {
                let before = passive.len();
                for join::Join {
                    owner, children, ..
                } in self.joins.values()
                {
                    if children
                        .iter()
                        .any(|child| passive.contains(&Owner::Task(*child)))
                    {
                        passive.insert(*owner);
                    }
                }
                if before == passive.len() {
                    break;
                }
            }
        }
        passive
    }

    /// Whether ordinary code waits for Close and runs on after it.
    pub(super) fn has_waiters(&self) -> bool {
        self.waits
            .values()
            .any(|wait| wait.waiter == Waiter::Ordinary)
    }
}

/// A registration for a protocol that stops admitting work at Close.
#[derive(Debug)]
pub struct CloseObserver(Option<u64>);

impl CloseObserver {
    /// Call `wake` at Close, or immediately when admission has closed. The
    /// callback may run concurrently with release and must not block.
    #[cfg(not(target_arch = "wasm32"))]
    #[must_use]
    pub fn new(wake: impl Fn() + Send + Sync + 'static) -> Self {
        Self::insert(Owner::Library, Waiter::Handle, wake)
    }

    /// The wait of the running code.
    pub(super) fn of_code(wake: impl Fn() + Send + Sync + 'static) -> Self {
        Self::insert(Owner::current(), Waiter::current(), wake)
    }

    fn insert(owner: Owner, waiter: Waiter, wake: impl Fn() + Send + Sync + 'static) -> Self {
        let mut observers = observers();
        if observers.closed {
            drop(observers);
            wake();
            return Self(None);
        }
        let id = observers.next;
        observers.next += 1;
        let wait = Wait {
            owner,
            waiter,
            wake: Box::new(wake),
        };
        observers.waits.insert(id, wait);
        Self(Some(id))
    }
}

impl Drop for CloseObserver {
    fn drop(&mut self) {
        if let Some(id) = self.0 {
            let removed = observers().waits.remove(&id);
            drop(removed);
            super::idle_edge();
        }
    }
}

pub(super) fn close_observers() {
    let notifications = {
        let mut observers = observers();
        observers.closed = true;
        std::mem::take(&mut observers.waits)
    };
    for wait in notifications.into_values() {
        (wait.wake)();
    }
}

pub(crate) fn observer_only_turn(actor: &crate::actor::HewActor) -> bool {
    queued_messages(actor) == 0 && observers().passive().contains(&Owner::Actor(actor.id))
}

/// Whether one of `tasks` does more than wait for Close.
pub(super) fn any_works(tasks: &[std::sync::Arc<TaskWait>]) -> bool {
    // A task dropped here may take the observers' lock.
    let running: Vec<_> = tasks
        .iter()
        .filter_map(|task| task.root.get()?.upgrade())
        .collect();
    let passive = observers().passive();
    running
        .iter()
        .any(|task| !passive.contains(&Owner::Task(task.identity())))
}

pub(crate) fn observing_tasks() -> usize {
    observers()
        .passive()
        .iter()
        .filter(|owner| matches!(owner, Owner::Task(_)))
        .count()
}

/// Whether code of the program waits for Close.
pub(super) fn code_waits_for_close() -> bool {
    let observers = observers();
    let mut waits = observers.waits.values();
    waits.any(|wait| wait.waiter != Waiter::Handle)
}

/// A parked invocation whose only readiness sources are its retained tasks.
/// The addresses serve as identities and are never dereferenced by the census.
#[derive(Debug)]
pub(crate) struct TaskJoin(u64);

impl TaskJoin {
    pub(crate) fn new(
        tasks: impl Iterator<Item = *mut crate::task_scope::HewTask>,
    ) -> Option<Self> {
        Self::register(tasks, false)
    }

    pub(crate) fn drain(
        tasks: impl Iterator<Item = *mut crate::task_scope::HewTask>,
    ) -> Option<Self> {
        Self::register(tasks, true)
    }

    fn register(
        tasks: impl Iterator<Item = *mut crate::task_scope::HewTask>,
        all: bool,
    ) -> Option<Self> {
        let owner = Owner::current();
        if owner == Owner::Library {
            return None;
        }
        let tasks: Vec<_> = tasks.map(|task| task as usize).collect();
        if tasks.is_empty() {
            return None;
        }
        let mut observers = observers();
        let id = observers.next_id();
        observers.joins.insert(
            id,
            join::Join {
                owner,
                children: tasks,
                all,
            },
        );
        drop(observers);
        join::report_cycle(false);
        Some(Self(id))
    }
}

impl Drop for TaskJoin {
    fn drop(&mut self) {
        observers().joins.remove(&self.0);
    }
}
