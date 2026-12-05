//! Sticky Close readiness, shared by Hew waits and protocol admission.

use super::queued_messages;
use crate::util::MutexExt;
use std::collections::{BTreeMap, BTreeSet};
use std::sync::Mutex;
use std::sync::MutexGuard;

#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub(super) enum Owner {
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

pub(super) struct Observers {
    closed: bool,
    next: u64,
    joins: BTreeMap<u64, (Owner, Vec<usize>)>,
    waits: BTreeMap<u64, (Owner, Notification)>,
}

pub(super) fn observers() -> MutexGuard<'static, Observers> {
    static OBSERVERS: Mutex<Observers> = Mutex::new(Observers {
        closed: false,
        next: 0,
        waits: BTreeMap::new(),
        joins: BTreeMap::new(),
    });
    OBSERVERS.lock_or_recover()
}

#[cfg(not(target_arch = "wasm32"))]
pub(super) fn reset() {
    let stale = {
        let mut observers = observers();
        observers.closed = false;
        observers.joins.clear();
        std::mem::take(&mut observers.waits)
    };
    drop(stale);
}

impl Observers {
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
                for (owner, children) in self.joins.values() {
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
        let owner = Owner::current();
        if !matches!(owner, Owner::Actor(_) | Owner::Task(_)) {
            return None;
        }
        let tasks: Vec<_> = tasks.map(|task| task as usize).collect();
        if tasks.is_empty() {
            return None;
        }
        let mut observers = observers();
        let id = observers.next;
        observers.next += 1;
        observers.joins.insert(id, (owner, tasks));
        Some(Self(id))
    }
}

impl Drop for TaskJoin {
    fn drop(&mut self) {
        observers().joins.remove(&self.0);
    }
}
