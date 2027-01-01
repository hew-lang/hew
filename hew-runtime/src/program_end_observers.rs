//! Sticky Close readiness, shared by Hew waits and protocol admission.

use super::queued_messages;
use crate::actor_native::wait_graph::join;
#[cfg(not(target_arch = "wasm32"))]
use crate::actor_native::wait_graph::TaskRoot;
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

type Notification = Box<dyn Fn() + Send + Sync>;

/// Active waiting root/task calls in the wait graph, kept in ascending
/// monotonic id order so iteration always reports the oldest waiting call
/// first without per-wait B-tree node allocations or hashing.
pub(crate) struct PendingCalls(Vec<(u64, std::sync::Arc<join::Pending>)>);

impl PendingCalls {
    pub(crate) const fn new() -> Self {
        Self(Vec::new())
    }

    #[inline]
    pub(crate) fn insert(&mut self, id: u64, pending: std::sync::Arc<join::Pending>) {
        if self.0.last().is_none_or(|(last_id, _)| *last_id < id) {
            self.0.push((id, pending));
        } else {
            match self.0.binary_search_by_key(&id, |(entry_id, _)| *entry_id) {
                Ok(pos) => self.0[pos].1 = pending,
                Err(pos) => self.0.insert(pos, (id, pending)),
            }
        }
    }

    #[inline]
    pub(crate) fn remove(&mut self, id: u64) -> Option<std::sync::Arc<join::Pending>> {
        if self.0.last().is_some_and(|(last_id, _)| *last_id == id) {
            return self.0.pop().map(|(_, pending)| pending);
        }
        let pos = self.0.iter().position(|(entry_id, _)| *entry_id == id)?;
        Some(self.0.remove(pos).1)
    }

    pub(crate) fn values(&self) -> impl Iterator<Item = &std::sync::Arc<join::Pending>> {
        self.0.iter().map(|(_, pending)| pending)
    }

    #[cfg(not(target_arch = "wasm32"))]
    fn take(&mut self) -> Self {
        Self(std::mem::take(&mut self.0))
    }
}

pub(crate) struct Observers {
    closed: bool,
    next: u64,
    pub(crate) joins: BTreeMap<u64, join::Join>,
    pub(crate) calls: PendingCalls,
    pub(crate) holds: BTreeMap<u64, (ActorIncarnation, Owner, bool)>,
    /// Tasks that wait for a set to take in the member they started.
    #[cfg(not(target_arch = "wasm32"))]
    pub(crate) starts: BTreeMap<u64, (Owner, TaskRoot)>,
    waits: BTreeMap<u64, (Owner, Notification)>,
}

pub(crate) fn observers() -> MutexGuard<'static, Observers> {
    static OBSERVERS: Mutex<Observers> = Mutex::new(Observers {
        closed: false,
        next: 0,
        waits: BTreeMap::new(),
        joins: BTreeMap::new(),
        calls: PendingCalls::new(),
        holds: BTreeMap::new(),
        #[cfg(not(target_arch = "wasm32"))]
        starts: BTreeMap::new(),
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
        observers.starts.clear();
        (observers.calls.take(), std::mem::take(&mut observers.waits))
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
            .filter_map(|(owner, _)| {
                matches!(owner, Owner::Actor(_) | Owner::Task(_)).then_some(*owner)
            })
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

    pub(super) fn has_waiters(&self) -> bool {
        !self.waits.is_empty()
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
        Self::register(Owner::Library, wake)
    }

    pub(super) fn register(owner: Owner, wake: impl Fn() + Send + Sync + 'static) -> Self {
        let mut observers = observers();
        if observers.closed {
            drop(observers);
            wake();
            return Self(None);
        }
        let id = observers.next;
        observers.next += 1;
        observers.waits.insert(id, (owner, Box::new(wake)));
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
    for (_, wake) in notifications.into_values() {
        wake();
    }
}

pub(crate) fn observer_only_turn(actor: &crate::actor::HewActor) -> bool {
    queued_messages(actor) == 0 && observers().passive().contains(&Owner::Actor(actor.id))
}

#[cfg(not(target_arch = "wasm32"))]
pub(crate) fn passive_tasks() -> usize {
    let stdin_readers = if super::signal_releases_stdin() {
        crate::reactor::tasks_waiting_for_stdin()
    } else {
        Vec::new()
    };
    let graph = observers();
    let mut passive = graph.passive();
    graph.add_parked_tasks(&mut passive);
    passive.extend(stdin_readers);
    passive
        .iter()
        .filter(|owner| matches!(owner, Owner::Task(_)))
        .count()
}

pub(crate) fn observing_tasks() -> usize {
    observers()
        .passive()
        .iter()
        .filter(|owner| matches!(owner, Owner::Task(_)))
        .count()
}

/// A signal can wake the root directly, or through the task or actor it awaits.
#[cfg(not(target_arch = "wasm32"))]
pub(crate) fn awaits_external_request() -> bool {
    observers()
        .waits
        .values()
        .any(|(owner, _)| *owner != Owner::Library)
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
                #[cfg(not(target_arch = "wasm32"))]
                task: join::current_task(),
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
