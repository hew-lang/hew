//! Waits through the process root and the tasks it joins. A root has no
//! mailbox to crash. Withdraw the queued request and let its own caller
//! read the cycle as a trapped completion instead.
#[cfg(not(target_arch = "wasm32"))]
use super::TaskRoot;
use super::{ActorIncarnation, Current, OwnedWaker};
use crate::failure_snapshot::FailureSnapshot;
use crate::program_end::observer::{observers, Owner};
use crate::reply_channel::HewReplyChannel;
use std::collections::BTreeSet;
use std::mem::ManuallyDrop;
use std::sync::{Arc, OnceLock};

pub(crate) struct Join {
    pub(crate) owner: Owner,
    pub(crate) children: Vec<usize>,
    pub(crate) all: bool,
    #[cfg(not(target_arch = "wasm32"))]
    pub(crate) task: Option<TaskRoot>,
}

#[cfg(not(target_arch = "wasm32"))]
pub(crate) fn current_task() -> Option<TaskRoot> {
    // SAFETY: the running task pins its wait record until the poll returns.
    let wait = unsafe {
        crate::execution_context::current_context()
            .as_ref()?
            .task_wait
            .as_ref()?
    };
    wait.root.get().cloned()
}

pub(crate) fn root_owner() -> Option<Owner> {
    if !matches!(Current::get(), Current::Outside) {
        return None;
    }
    match Owner::current() {
        owner @ (Owner::Main | Owner::Task(_)) => Some(owner),
        Owner::Library | Owner::Actor(_) => None,
    }
}

#[derive(Debug)]
pub(crate) struct Pending {
    id: u64,
    owner: Owner,
    target: ActorIncarnation,
    /// The call's reply channel, which carries its dispatch claim. It is read
    /// only through the graph's entry, which the call removes before it
    /// releases the channel.
    channel: *mut HewReplyChannel,
    wake: OwnedWaker,
    #[cfg(not(target_arch = "wasm32"))]
    task: Option<TaskRoot>,
    failure: OnceLock<Arc<FailureSnapshot>>,
}

// SAFETY: the dispatch claim behind `channel` is atomic, and the graph's lock
// orders every read of it before the call that retains the channel leaves.
unsafe impl Send for Pending {}
// SAFETY: see the `Send` implementation above.
unsafe impl Sync for Pending {}

/// A waiting root call's place in the graph. A strong reference belongs to the
/// operation until it is taken or cancelled.
#[derive(Debug)]
pub(crate) struct Call(ManuallyDrop<Arc<Pending>>);

thread_local! {
    /// Retired entries, reused by the next root call that waits on this thread.
    static PENDING: crate::recycle::ArcCache<Pending> =
        const { crate::recycle::ArcCache::new() };
}

impl Call {
    /// Enter a waiting root call in the graph.
    ///
    /// # Safety
    /// The caller retains `channel` until this value drops.
    pub(crate) unsafe fn register(
        owner: Owner,
        target: ActorIncarnation,
        channel: *mut HewReplyChannel,
        wake: OwnedWaker,
    ) -> Self {
        #[cfg(not(target_arch = "wasm32"))]
        let task = current_task();
        let mut graph = observers();
        let id = graph.next_id();
        let pending = crate::recycle::arc(
            &PENDING,
            Pending {
                id,
                owner,
                target,
                channel,
                wake,
                #[cfg(not(target_arch = "wasm32"))]
                task,
                failure: OnceLock::new(),
            },
        );
        graph.calls.insert(id, pending.clone());
        let wake = if graph.holds.is_empty() {
            None
        } else {
            graph.claim_cycle(false)
        };
        drop(graph);
        if let Some(wake) = wake {
            wake.wake();
        }
        Self(ManuallyDrop::new(pending))
    }

    pub(crate) fn failure(&self) -> Option<Arc<FailureSnapshot>> {
        self.0.failure.get().cloned()
    }
}

impl Drop for Call {
    fn drop(&mut self) {
        let listed = observers().calls.remove(self.0.id);
        drop(listed);
        // SAFETY: this is the only take, and the field is not used again.
        let pending = unsafe { ManuallyDrop::take(&mut self.0) };
        crate::recycle::release_arc(&PENDING, pending);
    }
}

#[derive(Debug)]
pub(crate) struct Hold(u64);

impl Hold {
    pub(crate) fn install(target: ActorIncarnation, reader: Owner, pipe: bool) -> Self {
        let mut graph = observers();
        let id = graph.next_id();
        graph.holds.insert(id, (target, reader, pipe));
        Self(id)
    }
}

impl Drop for Hold {
    fn drop(&mut self) {
        observers().holds.remove(&self.0);
    }
}

/// A task's wait for a set to take in the member it started. The set does so
/// once its supervisor's restart is over, which is the program's own work.
#[cfg(not(target_arch = "wasm32"))]
#[derive(Debug)]
pub(crate) struct StartWait(u64);

#[cfg(not(target_arch = "wasm32"))]
impl StartWait {
    /// Enter the running task's wait. `None` outside a task: a turn that waits
    /// is not at work, so it needs no entry.
    pub(crate) fn enter() -> Option<Self> {
        let task = current_task()?;
        let owner = Owner::current();
        let mut graph = observers();
        let id = graph.next_id();
        graph.starts.insert(id, (owner, task));
        Some(Self(id))
    }
}

#[cfg(not(target_arch = "wasm32"))]
impl Drop for StartWait {
    fn drop(&mut self) {
        let listed = observers().starts.remove(&self.0);
        drop(listed);
    }
}

/// The join census is shared with shutdown. A scope drain needs every
/// child to finish. A selection of several tasks may take any ready arm.
impl crate::program_end::observer::Observers {
    fn joined_tasks(&self, start: Owner, target: Owner) -> Option<usize> {
        let depth = usize::from(matches!(start, Owner::Task(_)));
        if start == target {
            return Some(depth);
        }
        let mut pending = vec![(start, depth)];
        let mut seen = BTreeSet::new();
        while let Some((owner, depth)) = pending.pop() {
            if !seen.insert(owner) {
                continue;
            }
            for join in self.joins.values().filter(|join| join.owner == owner) {
                if !join.all && join.children.len() != 1 {
                    continue;
                }
                for child in &join.children {
                    let child = Owner::Task(*child);
                    if child == target {
                        return Some(depth + 1);
                    }
                    pending.push((child, depth + 1));
                }
            }
        }
        None
    }

    /// Only the actor-stream reader has an exclusive release obligation.
    /// A normal pipe may have other writers, so consider its gate only at
    /// verified global quiescence and through an actual task join.
    pub(crate) fn claim_cycle(&self, idle: bool) -> Option<OwnedWaker> {
        for (actor, owner, pipe) in self.holds.values() {
            if *pipe && !idle {
                continue;
            }
            for call in self.calls.values() {
                if call.target != *actor || (*pipe && call.owner == *owner) {
                    continue;
                }
                let Some(joined) = self.joined_tasks(*owner, call.owner) else {
                    continue;
                };
                // Until quiescence a sibling outside this path could still
                // release a reader captured by a fork.
                if (!idle && joined < crate::task_scope::checked::TaskExecution::live_count())
                    // SAFETY: a listed call retains its channel, and it leaves
                    // the graph under the lock this borrow holds.
                    || !unsafe { crate::reply_channel::withdraw_native_request(call.channel) }
                {
                    continue;
                }
                let message = format!(
                    "local actor wait cycle at ask: 0 -> {} -> 0",
                    actor.actor_id()
                );
                let failure = FailureSnapshot::without_detail(
                    crate::internal::types::HEW_TRAP_ACTOR_WAIT_CYCLE,
                    &message,
                    None,
                );
                let _ = call.failure.set(Arc::new(failure));
                return Some(call.wake.clone());
            }
        }
        None
    }

    #[cfg(not(target_arch = "wasm32"))]
    pub(crate) fn add_parked_tasks(&self, passive: &mut BTreeSet<Owner>) {
        for (owner, root) in self
            .calls
            .values()
            .map(|call| (call.owner, &call.task))
            .chain(self.joins.values().map(|join| (join.owner, &join.task)))
            .map(|(owner, root)| (owner, root.as_ref()))
            .chain(
                self.starts
                    .values()
                    .map(|(owner, root)| (*owner, Some(root))),
            )
        {
            if root
                .and_then(TaskRoot::upgrade)
                .is_some_and(|task| task.parked())
            {
                passive.insert(owner);
            }
        }
    }
}

/// All graph and channel locks must have been released before a wake.
pub(crate) fn report_cycle(idle: bool) -> bool {
    let wake = observers().claim_cycle(idle);
    if let Some(wake) = wake {
        wake.wake();
        return true;
    }
    false
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::program_end::observer::PendingCalls;
    use crate::wake::blocking::Readiness;

    #[test]
    fn pending_calls_reports_oldest_waiting_call_first() {
        let (_ready, waker) = Readiness::new();
        let make = |id: u64| {
            Arc::new(Pending {
                id,
                owner: Owner::Main,
                target: ActorIncarnation::NONE,
                channel: std::ptr::null_mut(),
                wake: waker.clone(),
                #[cfg(not(target_arch = "wasm32"))]
                task: None,
                failure: OnceLock::new(),
            })
        };

        let mut calls = PendingCalls::new();
        assert_eq!(calls.values().count(), 0);

        calls.insert(30, make(30));
        assert_eq!(calls.values().map(|p| p.id).collect::<Vec<_>>(), vec![30]);

        calls.insert(10, make(10));
        calls.insert(20, make(20));
        calls.insert(5, make(5));
        assert_eq!(
            calls.values().map(|p| p.id).collect::<Vec<_>>(),
            vec![5, 10, 20, 30]
        );

        assert_eq!(calls.remove(10).unwrap().id, 10);
        assert_eq!(
            calls.values().map(|p| p.id).collect::<Vec<_>>(),
            vec![5, 20, 30]
        );

        for id in [5, 20, 30] {
            assert_eq!(calls.remove(id).unwrap().id, id);
        }
        assert_eq!(calls.values().count(), 0);
    }
}
