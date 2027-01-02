//! Waits through the process root and the tasks it joins. A root has no
//! mailbox to crash. Withdraw the queued request and let its own caller
//! read the cycle as a trapped completion instead.
use super::{ActorIncarnation, Current, OwnedWaker};
use crate::failure_snapshot::FailureSnapshot;
use crate::program_end::observer::{observers, Observers, Owner};
use crate::reply_channel::HewReplyChannel;
use crate::util::{thread_shard, CachePadded, MutexExt};
use std::collections::{BTreeMap, BTreeSet};
use std::mem::ManuallyDrop;
use std::sync::atomic::{AtomicUsize, Ordering};
use std::sync::{Arc, Mutex, MutexGuard, OnceLock};

pub(crate) struct Join {
    pub(crate) owner: Owner,
    pub(crate) children: Vec<usize>,
    pub(crate) all: bool,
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
    shard: usize,
    id: u64,
    owner: Owner,
    target: ActorIncarnation,
    /// The call's reply channel, which carries its dispatch claim. It is read
    /// only through the entry in [`SHARDS`], which the call removes before it
    /// releases the channel.
    channel: *mut HewReplyChannel,
    wake: OwnedWaker,
    failure: OnceLock<Arc<FailureSnapshot>>,
}

// SAFETY: the dispatch claim behind `channel` is atomic, and its shard's lock
// orders every read of it before the call that retains the channel leaves.
unsafe impl Send for Pending {}
// SAFETY: see the `Send` implementation above.
unsafe impl Sync for Pending {}

/// The root calls and task joins that wait, as one group of threads entered
/// them.
struct Shard {
    next: u64,
    calls: BTreeMap<u64, Arc<Pending>>,
    joins: BTreeMap<u64, Join>,
}

/// Every waiting root call and task join. Each thread enters its own in one
/// shard, so those of a busy program don't meet at a lock.
static SHARDS: [CachePadded<Mutex<Shard>>; 16] = [const {
    CachePadded(Mutex::new(Shard {
        next: 0,
        calls: BTreeMap::new(),
        joins: BTreeMap::new(),
    }))
}; 16];

/// How many holds the graph lists. It changes under the graph's lock.
///
/// A cycle needs a hold, so a call or join that finds none has nothing to
/// report. It reads this after it is listed, and a hold counts itself before
/// its own report visits the shards. Whichever takes the shard's lock second
/// sees the other. A task that ends reads it after it leaves the live tasks.
static HOLDS: AtomicUsize = AtomicUsize::new(0);

/// Look for a cycle that a new join or the end of a task may have closed.
pub(crate) fn report_closed_by_task() {
    if HOLDS.load(Ordering::SeqCst) != 0 {
        report_cycle(false);
    }
}

/// Every waiting call and join at one moment. The graph's lock is taken
/// before these.
pub(crate) struct Waits(Vec<MutexGuard<'static, Shard>>);

impl Waits {
    pub(crate) fn lock(_graph: &Observers) -> Self {
        Self(SHARDS.iter().map(|shard| shard.lock_or_recover()).collect())
    }

    fn calls(&self) -> impl Iterator<Item = &Arc<Pending>> {
        self.0.iter().flat_map(|shard| shard.calls.values())
    }

    pub(crate) fn joins(&self) -> impl Iterator<Item = &Join> {
        self.0.iter().flat_map(|shard| shard.joins.values())
    }
}

/// Forget the holds, calls and joins of a program that has ended.
#[cfg(not(target_arch = "wasm32"))]
pub(crate) fn clear(graph: &mut Observers) -> Vec<Arc<Pending>> {
    graph.holds.clear();
    HOLDS.store(0, Ordering::SeqCst);
    let mut calls = Vec::new();
    for shard in &SHARDS {
        let mut shard = shard.lock_or_recover();
        shard.joins.clear();
        calls.extend(std::mem::take(&mut shard.calls).into_values());
    }
    calls
}

/// A listed join, by its shard and its place there.
#[derive(Debug)]
pub(crate) struct Listed(usize, u64);

impl Listed {
    pub(crate) fn new(join: Join) -> Self {
        let place = thread_shard(SHARDS.len());
        let mut shard = SHARDS[place].lock_or_recover();
        let id = shard.next;
        shard.next += 1;
        shard.joins.insert(id, join);
        drop(shard);
        report_closed_by_task();
        Self(place, id)
    }
}

impl Drop for Listed {
    fn drop(&mut self) {
        let join = SHARDS[self.0].lock_or_recover().joins.remove(&self.1);
        drop(join);
    }
}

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
        let place = thread_shard(SHARDS.len());
        let mut shard = SHARDS[place].lock_or_recover();
        let id = shard.next;
        shard.next += 1;
        let pending = crate::recycle::arc(
            &PENDING,
            Pending {
                shard: place,
                id,
                owner,
                target,
                channel,
                wake,
                failure: OnceLock::new(),
            },
        );
        shard.calls.insert(id, pending.clone());
        drop(shard);
        // A new call only closes a cycle through the actor it calls.
        if HOLDS.load(Ordering::SeqCst) != 0 {
            let graph = observers();
            let wake = if graph.holds.values().any(|(held, ..)| *held == target) {
                graph.claim_cycle(false)
            } else {
                None
            };
            drop(graph);
            if let Some(wake) = wake {
                wake.wake();
            }
        }
        Self(ManuallyDrop::new(pending))
    }

    pub(crate) fn failure(&self) -> Option<Arc<FailureSnapshot>> {
        self.0.failure.get().cloned()
    }
}

impl Drop for Call {
    fn drop(&mut self) {
        let mut shard = SHARDS[self.0.shard].lock_or_recover();
        let listed = shard.calls.remove(&self.0.id);
        drop(shard);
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
        HOLDS.store(graph.holds.len(), Ordering::SeqCst);
        Self(id)
    }
}

impl Drop for Hold {
    fn drop(&mut self) {
        let mut graph = observers();
        graph.holds.remove(&self.0);
        HOLDS.store(graph.holds.len(), Ordering::SeqCst);
    }
}

/// The join census is shared with shutdown. A scope drain needs every
/// child to finish. A selection of several tasks may take any ready arm.
impl Waits {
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
            for join in self.joins().filter(|join| join.owner == owner) {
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
}

impl Observers {
    /// Only the actor-stream reader has an exclusive release obligation.
    /// A normal pipe may have other writers, so consider its gate only at
    /// verified global quiescence and through an actual task join.
    pub(crate) fn claim_cycle(&self, idle: bool) -> Option<OwnedWaker> {
        if self.holds.is_empty() {
            return None;
        }
        let waits = Waits::lock(self);
        for (actor, owner, pipe) in self.holds.values() {
            if *pipe && !idle {
                continue;
            }
            for call in waits.calls() {
                if call.target != *actor || (*pipe && call.owner == *owner) {
                    continue;
                }
                let Some(joined) = waits.joined_tasks(*owner, call.owner) else {
                    continue;
                };
                // Until quiescence a sibling outside this path could still
                // release a reader captured by a fork.
                if (!idle && joined < crate::task_scope::checked::TaskExecution::live_count())
                    // SAFETY: a listed call retains its channel, and it leaves
                    // its shard under the lock this borrow holds.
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
