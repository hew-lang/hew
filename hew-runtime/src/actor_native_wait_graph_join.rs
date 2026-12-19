//! Waits through the process root and the tasks it joins. A root has no
//! mailbox to crash. Withdraw the queued request and let its own caller
//! read the cycle as a trapped completion instead.
#[cfg(not(target_arch = "wasm32"))]
use super::TaskRoot;
use super::{ActorIncarnation, Current, OwnedWaker};
use crate::failure_snapshot::FailureSnapshot;
use crate::program_end::observer::{observers, Owner};
use crate::request_state::RequestState;
use std::collections::BTreeSet;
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
    owner: Owner,
    target: ActorIncarnation,
    request: Arc<RequestState>,
    wake: OwnedWaker,
    #[cfg(not(target_arch = "wasm32"))]
    task: Option<TaskRoot>,
    failure: OnceLock<Arc<FailureSnapshot>>,
}

/// A strong reference belongs to the operation until it is taken or cancelled.
#[derive(Debug)]
pub(crate) struct Call {
    id: u64,
    pending: Arc<Pending>,
}

impl Call {
    pub(crate) fn register(
        owner: Owner,
        target: ActorIncarnation,
        request: Arc<RequestState>,
        wake: OwnedWaker,
    ) -> Self {
        let pending = Arc::new(Pending {
            owner,
            target,
            request,
            wake,
            #[cfg(not(target_arch = "wasm32"))]
            task: current_task(),
            failure: OnceLock::new(),
        });
        let mut graph = observers();
        let id = graph.next_id();
        graph.calls.insert(id, pending.clone());
        drop(graph);
        report_cycle(false);
        Self { id, pending }
    }

    pub(crate) fn failure(&self) -> Option<Arc<FailureSnapshot>> {
        self.pending.failure.get().cloned()
    }
}

impl Drop for Call {
    fn drop(&mut self) {
        observers().calls.remove(&self.id);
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
                    || !call.request.try_withdraw()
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
        {
            if root
                .as_ref()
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
