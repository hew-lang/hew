//! The actors of one process joined with their supervisors, crashes, waits
//! and rates.

use std::collections::{BTreeMap, BTreeSet, VecDeque};
use std::hash::{DefaultHasher, Hash, Hasher};

use hew_observe_protocol::{
    actor_serial, ActorActivity, ActorIdentity, ActorInfo, ActorOrigin, CrashEntry, SupervisorRow,
};

/// Samples kept for each actor's queue.
const KEPT_SAMPLES: usize = 60;

/// One incarnation of an actor.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct ActorKey {
    pub id: u64,
    pub serial: Option<u64>,
}

impl From<&ActorIdentity> for ActorKey {
    fn from(identity: &ActorIdentity) -> Self {
        Self {
            id: identity.actor_id,
            serial: identity.spawn_serial,
        }
    }
}

/// `Type#serial`, as programs, crash reports and traces name an actor.
#[must_use]
pub fn actor_name(identity: &ActorIdentity) -> String {
    format!(
        "{}#{}",
        identity.actor_type.as_deref().unwrap_or("Actor"),
        actor_serial(identity.actor_id)
    )
}

/// What an actor is doing, from its turn where the producer reports one and
/// from its scheduler state otherwise.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub enum Phase {
    Crashed,
    Stopping,
    Waiting,
    Sleeping,
    Running,
    Ready,
    Idle,
    Stopped,
    Unknown,
}

impl Phase {
    fn of(info: &ActorInfo) -> Self {
        match info
            .activity
            .as_ref()
            .map(|activity| activity.kind.as_str())
        {
            Some("running") => return Self::Running,
            Some("runnable") => return Self::Ready,
            Some("stopping") => return Self::Stopping,
            Some("waiting") if wait(info) == Some("sleep") => return Self::Sleeping,
            Some("waiting") => return Self::Waiting,
            _ => {}
        }
        match info.state.as_str() {
            "idle" => Self::Idle,
            "runnable" => Self::Ready,
            "running" => Self::Running,
            "suspended" => Self::Waiting,
            "stopping" => Self::Stopping,
            "crashing" | "crashed" => Self::Crashed,
            "stopped" => Self::Stopped,
            _ => Self::Unknown,
        }
    }

    #[must_use]
    pub const fn label(self) -> &'static str {
        match self {
            Self::Crashed => "crashed",
            Self::Stopping => "stopping",
            Self::Waiting => "waiting",
            Self::Sleeping => "sleeping",
            Self::Running => "running",
            Self::Ready => "ready",
            Self::Idle => "idle",
            Self::Stopped => "stopped",
            Self::Unknown => "unknown",
        }
    }
}

fn wait(info: &ActorInfo) -> Option<&str> {
    info.activity.as_ref()?.wait.as_deref()
}

/// One actor, or a crashed one that nothing replaced.
#[derive(Debug, Clone)]
pub struct Actor {
    pub key: ActorKey,
    pub name: String,
    pub info: ActorInfo,
    pub phase: Phase,
    /// The name its supervisor gives it.
    pub role: Option<String>,
    pub restarts: Option<u64>,
    /// Messages handled each second since the previous sample.
    pub rate: Option<f64>,
    /// Queue growth in messages each second since the previous sample.
    pub queue_rate: Option<f64>,
    /// Mean turn time since the previous sample, or since the actor began.
    pub turn_ns: Option<u64>,
    pub queue: VecDeque<u64>,
    /// Crashes of this actor and of those it replaced, oldest first.
    pub crashes: Vec<CrashEntry>,
    /// The actors it waits for, as indexes into [`System::actors`].
    pub waits_for: Vec<usize>,
    /// The actors that wait for it.
    pub waited_by: Vec<usize>,
}

impl Actor {
    /// Whether only a crash is known of it: the program no longer lists it.
    #[must_use]
    pub fn is_gone(&self) -> bool {
        self.info
            .origin
            .as_ref()
            .is_some_and(|origin| origin.producer_instance_id.is_empty())
    }

    #[must_use]
    pub fn activity(&self) -> Option<&ActorActivity> {
        self.info.activity.as_ref()
    }

    /// The handler of its turn, without its type.
    #[must_use]
    pub fn handler(&self) -> Option<&str> {
        let handler = self.activity()?.handler.as_deref()?;
        Some(handler.rsplit('.').next().unwrap_or(handler))
    }

    #[must_use]
    pub fn wait(&self) -> Option<&str> {
        wait(&self.info)
    }

    #[must_use]
    pub fn queued(&self) -> u64 {
        self.info.mbox_depth.max(0).cast_unsigned()
    }

    /// How many messages its mailbox holds, unless it is unbounded.
    #[must_use]
    pub fn capacity(&self) -> Option<u64> {
        let capacity = self.info.mailbox.as_ref()?.capacity;
        u64::try_from(capacity)
            .ok()
            .filter(|capacity| *capacity > 0)
    }
}

/// A line of the supervision tree.
#[derive(Debug, Clone)]
pub enum Node {
    Supervisor {
        depth: usize,
        name: String,
        strategy: String,
        actor: Option<ActorKey>,
    },
    /// A role whose actor is down: a restart is pending or was given up.
    Vacant {
        depth: usize,
        role: String,
        state: String,
        restarts: Option<u64>,
        crashes: Vec<CrashEntry>,
    },
    Actor {
        depth: usize,
        index: usize,
    },
}

/// Actors that wait for each other in a ring.
pub type Cycle = Vec<usize>;

/// A line of the waits drawn as trees: each waiter below what it waits for.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct WaitStep {
    /// Index in [`System::actors`].
    pub index: usize,
    pub place: WaitPlace,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum WaitPlace {
    /// One of the `of` actors that wait for each other.
    Ring { at: usize, of: usize },
    Tree {
        /// Whether the tree hangs from an actor of the ring above it.
        behind_ring: bool,
        /// For each level down to this one, whether more siblings follow.
        more: Vec<bool>,
    },
}

#[derive(Debug, Clone, Default)]
pub struct System {
    pub actors: Vec<Actor>,
    /// The supervision tree, then the actors outside it.
    pub tree: Vec<Node>,
    pub cycles: Vec<Cycle>,
}

struct Placement {
    name: String,
    role: Option<String>,
    restarts: Option<u64>,
}

/// The supervisor and role in a crash's `Shop#4/payments`.
fn crash_role(crash: &CrashEntry) -> Option<(&str, u64, &str)> {
    let (supervisors, role) = crash.supervisor.as_deref()?.rsplit_once('/')?;
    let supervisor = supervisors.rsplit('/').next()?;
    let (name, serial) = supervisor.rsplit_once('#')?;
    Some((name, serial.parse().ok()?, role))
}

/// Where a role is, whichever incarnations of the supervisors below the root
/// hold it: the root's serial, the types of the supervisors below it, the role.
type RolePath<'a> = (u64, Vec<&'a str>, &'a str);

/// The place of a crash's `Shop#4/Billing#3/payments`. A supervisor that is
/// still being rebuilt has no serial: `Shop#4/Billing/payments`.
fn crash_path(crash: &CrashEntry) -> Option<RolePath<'_>> {
    let mut supervisors = crash.supervisor.as_deref()?.split('/');
    let role = supervisors.next_back()?;
    let (_, root) = supervisors.next()?.rsplit_once('#')?;
    let below = supervisors
        .map(|name| name.rsplit_once('#').map_or(name, |(name, _)| name))
        .collect();
    Some((root.parse().ok()?, below, role))
}

/// The roles that the program's supervisors have now.
#[derive(Default)]
struct Roles<'a> {
    /// Who holds each role, by its supervisor's serial and its name.
    holders: BTreeMap<(u64, &'a str), Option<ActorKey>>,
    /// The role at each place, or none where several share it.
    places: BTreeMap<RolePath<'a>, Option<(u64, &'a str)>>,
}

impl<'a> Roles<'a> {
    fn read(rows: &'a [SupervisorRow]) -> Self {
        let mut roles = Self::default();
        let mut above: Vec<(u16, u64, Option<&str>)> = Vec::new();
        for row in rows {
            let Some(details) = &row.details else {
                continue;
            };
            let actor = details.actor.as_ref();
            above.retain(|(depth, ..)| *depth < row.depth);
            if details.kind == "supervisor" {
                let serial = actor.map_or(0, |actor| actor_serial(actor.actor_id));
                let name = actor.and_then(|actor| actor.actor_type.as_deref());
                above.push((row.depth, serial, name));
                continue;
            }
            let (Some(owner), Some(role)) = (&details.owner, details.role.as_deref()) else {
                continue;
            };
            let held = (actor_serial(owner.actor_id), role);
            roles.holders.insert(held, actor.map(Into::into));
            let Some(((_, root, _), below)) = above.split_first() else {
                continue;
            };
            if let Some(below) = below.iter().map(|(.., name)| *name).collect() {
                roles
                    .places
                    .entry((*root, below, role))
                    .and_modify(|shared| *shared = None)
                    .or_insert(Some(held));
            }
        }
        roles
    }

    /// The role a crash belongs to: the one it names, else the one in its place
    /// since a supervisor on the way was replaced.
    fn of<'b>(&'b self, crash: &'b CrashEntry) -> Option<(u64, &'b str)> {
        let named = crash_role(crash)
            .and_then(|(_, supervisor, role)| self.holders.get_key_value(&(supervisor, role)));
        match named {
            Some((held, _)) => Some(*held),
            None => *self.places.get(&crash_path(crash)?)?,
        }
    }
}

impl System {
    /// Join one reading with the previous one, `elapsed_s` seconds older.
    #[must_use]
    pub fn read(
        infos: Vec<ActorInfo>,
        rows: &[SupervisorRow],
        crashes: &[CrashEntry],
        previous: &Self,
        elapsed_s: f64,
    ) -> Self {
        // The producer lists the newest first; actors keep them oldest first.
        let mut crashes = crashes.to_vec();
        crashes.sort_by(|a, b| a.time_s.total_cmp(&b.time_s));
        let crashes = crashes.as_slice();
        let earlier: BTreeMap<ActorKey, &Actor> = previous
            .actors
            .iter()
            .map(|actor| (actor.key, actor))
            .collect();
        let mut actors: Vec<Actor> = infos
            .into_iter()
            .map(|info| Self::sample(info, &earlier, elapsed_s))
            .collect();
        actors.sort_by_key(|actor| actor_serial(actor.key.id));

        let mut index: BTreeMap<ActorKey, usize> = actors
            .iter()
            .enumerate()
            .map(|(index, actor)| (actor.key, index))
            .collect();
        let roles = Roles::read(rows);
        Self::assign_crashes(&mut actors, &mut index, &roles, crashes);
        let placed = rows.iter().filter_map(|row| {
            let details = row.details.as_ref()?;
            let actor = details.actor.as_ref()?;
            details.owner.as_ref()?;
            let placement = Placement {
                name: actor_name(actor),
                role: Some(details.role.clone()?),
                restarts: details.restarts,
            };
            Some((ActorKey::from(actor), placement))
        });
        for (key, placement) in placed {
            if let Some(&index) = index.get(&key) {
                actors[index].name = placement.name;
                actors[index].role = placement.role;
                actors[index].restarts = placement.restarts;
            }
        }
        let edges: Vec<(usize, usize)> = actors
            .iter()
            .enumerate()
            .flat_map(|(from, actor)| {
                let targets = actor.activity().map(|activity| &activity.waiting_for);
                targets
                    .into_iter()
                    .flatten()
                    .filter_map(|target| index.get(&target.into()))
                    .map(move |&to| (from, to))
                    .collect::<Vec<_>>()
            })
            .collect();
        for (from, to) in edges {
            actors[from].waits_for.push(to);
            actors[to].waited_by.push(from);
        }
        let mut system = Self {
            tree: Vec::new(),
            cycles: find_cycles(&actors),
            actors,
        };
        system.tree = system.build_tree(rows, crashes, &roles, &index);
        // The runtime gives a supervisor's own actor no type.
        for node in &system.tree {
            if let Node::Supervisor { name, actor, .. } = node {
                if let Some(&at) = actor.as_ref().and_then(|key| index.get(key)) {
                    system.actors[at].name.clone_from(name);
                }
            }
        }
        system
    }

    #[expect(
        clippy::cast_precision_loss,
        reason = "a displayed rate needs no more than f64 holds"
    )]
    fn sample(info: ActorInfo, earlier: &BTreeMap<ActorKey, &Actor>, elapsed_s: f64) -> Actor {
        let identity = info.origin.as_ref().map_or_else(
            || ActorIdentity {
                actor_id: info.id,
                spawn_serial: None,
                actor_type: Some(info.type_label().to_owned()),
            },
            |origin| origin.identity.clone(),
        );
        let key = ActorKey::from(&identity);
        let previous = earlier.get(&key);
        let queued = info.mbox_depth.max(0).cast_unsigned();
        let mut queue = previous.map_or_else(VecDeque::new, |actor| actor.queue.clone());
        if queue.len() == KEPT_SAMPLES {
            queue.pop_front();
        }
        queue.push_back(queued);
        let since = previous.filter(|_| elapsed_s > 0.0);
        let handled = since.map(|actor| info.msgs.saturating_sub(actor.info.msgs));
        let turn_ns = match (since, handled) {
            (Some(actor), Some(handled)) if handled > 0 => {
                Some(info.time_ns.saturating_sub(actor.info.time_ns) / handled)
            }
            (Some(actor), _) => actor.turn_ns,
            (None, _) => info.time_ns.checked_div(info.msgs),
        };
        Actor {
            key,
            name: actor_name(&identity),
            phase: Phase::of(&info),
            role: None,
            restarts: None,
            rate: handled.map(|handled| handled as f64 / elapsed_s),
            queue_rate: since.map(|actor| (queued as f64 - actor.queued() as f64) / elapsed_s),
            turn_ns,
            queue,
            crashes: Vec::new(),
            waits_for: Vec::new(),
            waited_by: Vec::new(),
            info,
        }
    }

    /// Give each crash to the actor that holds its role now, else to the
    /// actor itself, which joins the list if it is gone.
    fn assign_crashes(
        actors: &mut Vec<Actor>,
        index: &mut BTreeMap<ActorKey, usize>,
        roles: &Roles,
        crashes: &[CrashEntry],
    ) {
        // The latest actor gone from each place that no supervisor has now.
        let mut gone: BTreeMap<RolePath, usize> = BTreeMap::new();
        for crash in crashes {
            let path = crash_path(crash);
            let mut own = ActorKey {
                id: crash.actor_id,
                serial: crash.spawn_serial,
            };
            let mut at = None;
            if let Some(role) = roles.of(crash) {
                match roles.holders[&role] {
                    Some(holder) => own = holder,
                    // The vacant role shows the crash.
                    None => continue,
                }
            } else if crash.actor_id == 0 {
                // It failed in its `init`, before it was an actor.
                at = path.as_ref().and_then(|path| gone.get(path)).copied();
                let mut place = DefaultHasher::new();
                path.hash(&mut place);
                own.serial = Some(place.finish());
            }
            let at = at.unwrap_or_else(|| {
                *index.entry(own).or_insert_with(|| {
                    actors.push(Self::gone(own, crash));
                    actors.len() - 1
                })
            });
            if let Some(path) = path {
                gone.insert(path, at);
            }
            actors[at].crashes.push(crash.clone());
        }
    }

    fn gone(key: ActorKey, crash: &CrashEntry) -> Actor {
        let identity = ActorIdentity {
            actor_id: key.id,
            spawn_serial: key.serial,
            actor_type: crash.actor_type.clone(),
        };
        let info = ActorInfo {
            id: key.id,
            pid: key.id,
            actor_type: crash.actor_type.clone().unwrap_or_default(),
            state: "crashed".to_owned(),
            origin: Some(ActorOrigin {
                producer_instance_id: String::new(),
                identity,
            }),
            ..ActorInfo::default()
        };
        let mut actor = Self::sample(info, &BTreeMap::new(), 0.0);
        if let (0, Some(role)) = (key.id, &crash.supervisor) {
            actor.name.clone_from(role);
        }
        actor
    }

    fn build_tree(
        &self,
        rows: &[SupervisorRow],
        crashes: &[CrashEntry],
        roles: &Roles,
        index: &BTreeMap<ActorKey, usize>,
    ) -> Vec<Node> {
        let names: BTreeMap<u64, &str> = crashes
            .iter()
            .filter_map(crash_role)
            .map(|(name, serial, _)| (serial, name))
            .collect();
        let mut listed = BTreeSet::new();
        let mut tree = Vec::new();
        for row in rows {
            let depth = usize::from(row.depth);
            let Some(details) = &row.details else {
                continue;
            };
            let key = details.actor.as_ref().map(ActorKey::from);
            if details.kind == "supervisor" {
                listed.extend(key);
                let serial = key.map_or(0, |key| actor_serial(key.id));
                let name = details
                    .actor
                    .as_ref()
                    .and_then(|actor| actor.actor_type.as_deref())
                    .or_else(|| names.get(&serial).copied())
                    .unwrap_or("supervisor");
                tree.push(Node::Supervisor {
                    depth,
                    name: format!("{name}#{serial}"),
                    strategy: details.strategy.clone(),
                    actor: key,
                });
            } else if let Some(&index) = key.and_then(|key| index.get(&key)) {
                listed.extend(key);
                tree.push(Node::Actor { depth, index });
            } else {
                let role = details.role.clone().unwrap_or_else(|| row.label.clone());
                let owner = details
                    .owner
                    .as_ref()
                    .map(|owner| (actor_serial(owner.actor_id), role.as_str()));
                let own = |crash: &&CrashEntry| owner.is_some() && roles.of(crash) == owner;
                tree.push(Node::Vacant {
                    depth,
                    crashes: crashes.iter().filter(own).cloned().collect(),
                    role: role.clone(),
                    state: row.state.to_lowercase(),
                    restarts: details.restarts,
                });
            }
        }
        tree.extend(
            self.actors
                .iter()
                .enumerate()
                .filter(|(_, actor)| !listed.contains(&actor.key))
                .map(|(index, _)| Node::Actor { depth: 0, index }),
        );
        tree
    }

    /// The actors that others wait for and that wait for no one themselves:
    /// each is where a chain of waits ends.
    #[must_use]
    pub fn wait_roots(&self) -> Vec<usize> {
        (0..self.actors.len())
            .filter(|&index| {
                let actor = &self.actors[index];
                !actor.waited_by.is_empty() && actor.waits_for.is_empty()
            })
            .collect()
    }

    /// Every ring of waits with the actors behind it, then every other chain.
    #[must_use]
    pub fn waits(&self) -> Vec<WaitStep> {
        let mut steps = Vec::new();
        for ring in &self.cycles {
            for (at, &index) in ring.iter().enumerate() {
                let place = WaitPlace::Ring { at, of: ring.len() };
                steps.push(WaitStep { index, place });
            }
            for &index in ring {
                for &waiter in &self.actors[index].waited_by {
                    if !ring.contains(&waiter) {
                        self.wait_tree(waiter, ring, true, &mut steps);
                    }
                }
            }
        }
        for root in self.wait_roots() {
            self.wait_tree(root, &[], false, &mut steps);
        }
        steps
    }

    /// `root` and every actor behind it, depth first.
    fn wait_tree(&self, root: usize, skip: &[usize], behind_ring: bool, out: &mut Vec<WaitStep>) {
        struct Walk<'a> {
            system: &'a System,
            seen: Vec<usize>,
            behind_ring: bool,
        }
        impl Walk<'_> {
            fn visit(&mut self, index: usize, more: &mut Vec<bool>, out: &mut Vec<WaitStep>) {
                self.seen.push(index);
                out.push(WaitStep {
                    index,
                    place: WaitPlace::Tree {
                        behind_ring: self.behind_ring,
                        more: more.clone(),
                    },
                });
                let waiters = &self.system.actors[index].waited_by;
                for (nth, &waiter) in waiters.iter().enumerate() {
                    if self.seen.contains(&waiter) {
                        continue;
                    }
                    let follows = waiters[nth + 1..]
                        .iter()
                        .any(|later| !self.seen.contains(later));
                    more.push(follows);
                    self.visit(waiter, more, out);
                    more.pop();
                }
            }
        }
        let mut walk = Walk {
            system: self,
            seen: skip.to_vec(),
            behind_ring,
        };
        walk.visit(root, &mut Vec::new(), out);
    }

    /// The actors that cannot go on until `index` does, near ones first.
    #[must_use]
    pub fn behind(&self, index: usize) -> Vec<usize> {
        let mut seen = BTreeSet::from([index]);
        let mut found = Vec::new();
        let mut next = VecDeque::from([index]);
        while let Some(at) = next.pop_front() {
            for &waiter in &self.actors[at].waited_by {
                if seen.insert(waiter) {
                    found.push(waiter);
                    next.push_back(waiter);
                }
            }
        }
        found
    }

    #[must_use]
    pub fn count(&self, phase: Phase) -> usize {
        self.actors
            .iter()
            .filter(|actor| actor.phase == phase)
            .count()
    }
}

/// Every ring of waits, found by following each actor's first wait: a turn
/// that waits for several actors is not stuck until all of them are.
fn find_cycles(actors: &[Actor]) -> Vec<Cycle> {
    let mut done = vec![false; actors.len()];
    let mut cycles = Vec::new();
    for start in 0..actors.len() {
        let mut path = Vec::new();
        let mut at = Some(start);
        while let Some(index) = at.filter(|&index| !done[index]) {
            done[index] = true;
            path.push(index);
            at = match actors[index].waits_for.as_slice() {
                [only] => Some(*only),
                _ => None,
            };
        }
        if let Some(from) = at.and_then(|end| path.iter().position(|&index| index == end)) {
            cycles.push(path.split_off(from));
        }
    }
    cycles
}

#[cfg(test)]
mod tests {
    use super::*;
    use hew_observe_protocol::SupervisorDetails;

    fn identity(serial: u64, name: &str) -> ActorIdentity {
        ActorIdentity {
            actor_id: (3 << 48) | serial,
            spawn_serial: Some(serial),
            actor_type: Some(name.to_owned()),
        }
    }

    fn info(serial: u64, name: &str, waiting_for: &[ActorIdentity]) -> ActorInfo {
        let identity = identity(serial, name);
        ActorInfo {
            id: identity.actor_id,
            actor_type: name.to_owned(),
            state: "running".to_owned(),
            origin: Some(ActorOrigin {
                producer_instance_id: "0".repeat(32),
                identity,
            }),
            activity: (!waiting_for.is_empty()).then(|| ActorActivity {
                kind: "waiting".to_owned(),
                wait: Some("reply".to_owned()),
                waiting_for: waiting_for.to_vec(),
                ..ActorActivity::default()
            }),
            ..ActorInfo::default()
        }
    }

    fn read(infos: Vec<ActorInfo>) -> System {
        System::read(infos, &[], &[], &System::default(), 0.0)
    }

    fn names(system: &System, indexes: &[usize]) -> Vec<String> {
        indexes
            .iter()
            .map(|&index| system.actors[index].name.clone())
            .collect()
    }

    #[test]
    fn a_chain_of_waits_ends_at_the_actor_that_waits_for_no_one() {
        let system = read(vec![
            info(1, "Db", &[]),
            info(2, "Api", &[identity(1, "Db")]),
            info(3, "Web", &[identity(2, "Api")]),
            info(4, "Idle", &[]),
        ]);
        assert_eq!(names(&system, &system.wait_roots()), ["Db#1"]);
        assert_eq!(names(&system, &system.behind(0)), ["Api#2", "Web#3"]);
        assert!(system.cycles.is_empty());
    }

    #[test]
    fn a_ring_of_waits_is_one_cycle_without_its_followers() {
        let system = read(vec![
            info(1, "Outside", &[identity(2, "Left")]),
            info(2, "Left", &[identity(3, "Right")]),
            info(3, "Right", &[identity(2, "Left")]),
        ]);
        assert_eq!(system.cycles.len(), 1);
        assert_eq!(names(&system, &system.cycles[0]), ["Left#2", "Right#3"]);
        assert!(system.wait_roots().is_empty());
    }

    #[test]
    fn a_wait_for_any_of_several_actors_closes_no_cycle() {
        let system = read(vec![
            info(1, "Left", &[identity(2, "Right"), identity(3, "Free")]),
            info(2, "Right", &[identity(1, "Left")]),
            info(3, "Free", &[]),
        ]);
        assert!(system.cycles.is_empty());
    }

    #[test]
    fn rates_come_from_the_time_between_samples() {
        let sample = |msgs, time_ns, mbox_depth| ActorInfo {
            msgs,
            time_ns,
            mbox_depth,
            ..info(1, "Mailer", &[])
        };
        let first = read(vec![sample(10, 1_000, 4)]);
        assert_eq!(first.actors[0].rate, None);
        assert_eq!(first.actors[0].turn_ns, Some(100));
        let second = System::read(vec![sample(30, 9_000, 10)], &[], &[], &first, 2.0);
        assert_eq!(second.actors[0].rate, Some(10.0));
        assert_eq!(second.actors[0].queue_rate, Some(3.0));
        assert_eq!(second.actors[0].turn_ns, Some(400));
        assert_eq!(second.actors[0].queue, [4, 10]);
    }

    fn row(
        depth: u16,
        kind: &str,
        role: Option<&str>,
        actor: Option<ActorIdentity>,
    ) -> SupervisorRow {
        SupervisorRow {
            depth,
            label: role.unwrap_or("supervisor").to_owned(),
            state: "Idle".to_owned(),
            details: Some(SupervisorDetails {
                kind: kind.to_owned(),
                actor,
                owner: role.map(|_| identity(4, "Shop")),
                role: role.map(str::to_owned),
                strategy: "one_for_one".to_owned(),
                restarts: role.map(|_| 1),
                ..SupervisorDetails::default()
            }),
        }
    }

    fn crash(serial: u64, name: &str, supervisor: Option<&str>) -> CrashEntry {
        CrashEntry {
            actor_id: (3 << 48) | serial,
            spawn_serial: Some(serial),
            actor_type: Some(name.to_owned()),
            supervisor: supervisor.map(str::to_owned),
            ..CrashEntry::default()
        }
    }

    #[test]
    fn an_actor_keeps_its_crashes_oldest_first() {
        let at = |time_s| CrashEntry {
            time_s,
            ..crash(9, "Payments", None)
        };
        let system = System::read(
            vec![info(9, "Payments", &[])],
            &[],
            &[at(3.0), at(2.0), at(1.0)],
            &System::default(),
            0.0,
        );
        let times: Vec<f64> = system.actors[0].crashes.iter().map(|c| c.time_s).collect();
        assert_eq!(times, [1.0, 2.0, 3.0]);
    }

    #[test]
    fn a_crash_belongs_to_the_actor_that_holds_its_role() {
        let mut supervisor = row(0, "supervisor", None, Some(identity(4, "Shop")));
        if let Some(actor) = supervisor.details.as_mut().and_then(|d| d.actor.as_mut()) {
            actor.actor_type = None;
        }
        let rows = [
            supervisor,
            row(1, "actor", Some("payments"), Some(identity(9, "Payments"))),
            row(1, "actor", Some("mailer"), None),
        ];
        let crashes = [
            crash(2, "Payments", Some("Shop#4/payments")),
            crash(3, "Mailer", Some("Shop#4/mailer")),
            crash(7, "Loose", None),
        ];
        let system = System::read(
            vec![info(9, "Payments", &[]), info(4, "", &[])],
            &rows,
            &crashes,
            &System::default(),
            0.0,
        );
        assert_eq!(system.actors[0].name, "Shop#4");
        assert_eq!(system.actors[1].name, "Payments#9");
        assert_eq!(system.actors[1].crashes.len(), 1);
        assert_eq!(system.actors[2].name, "Loose#7");
        assert_eq!(system.actors[2].phase, Phase::Crashed);
        let shown: Vec<String> = system
            .tree
            .iter()
            .map(|node| match node {
                Node::Supervisor { name, .. } => name.clone(),
                Node::Vacant { role, .. } => format!("{role} vacant"),
                Node::Actor { index, .. } => system.actors[*index].name.clone(),
            })
            .collect();
        assert_eq!(shown, ["Shop#4", "Payments#9", "mailer vacant", "Loose#7"]);
    }

    /// A replacement that failed in its `init` has no identity.
    fn init_crash(supervisor: &str) -> CrashEntry {
        CrashEntry {
            actor_id: 0,
            spawn_serial: Some(0),
            time_s: 1.0,
            ..crash(0, "", Some(supervisor))
        }
    }

    #[test]
    fn a_crash_stays_with_its_role_when_a_supervisor_above_is_replaced() {
        let mut worker = row(2, "actor", Some("worker"), Some(identity(15, "Worker")));
        worker.details.as_mut().unwrap().owner = Some(identity(16, "Inner"));
        let rows = [
            row(0, "supervisor", None, Some(identity(4, "Shop"))),
            row(1, "supervisor", None, Some(identity(16, "Inner"))),
            worker,
        ];
        let crashes = [
            crash(7, "Worker", Some("Shop#4/Inner#8/worker")),
            init_crash("Shop#4/Inner/worker"),
        ];
        let read = |rows: &[SupervisorRow]| {
            let infos = vec![info(15, "Worker", &[])];
            System::read(infos, rows, &crashes, &System::default(), 0.0)
        };
        let system = read(&rows);
        assert_eq!(system.actors.len(), 1);
        assert_eq!(system.actors[0].crashes.len(), 2);

        // Two supervisors of one type share the place, so it names neither.
        let mut twin = rows[2].clone();
        twin.details.as_mut().unwrap().owner = Some(identity(17, "Inner"));
        twin.details.as_mut().unwrap().actor = None;
        let other = row(1, "supervisor", None, Some(identity(17, "Inner")));
        let system = read(&[&rows[..], &[other, twin]].concat());
        assert!(system.actors[0].crashes.is_empty());
        assert_eq!(names(&system, &[1]), ["Worker#7"]);
        assert_eq!(system.actors[1].crashes.len(), 2);
    }

    #[test]
    fn failed_replacements_of_ended_supervisors_are_listed_by_role() {
        let crashes = [
            init_crash("Shop#4/payments"),
            init_crash("Shop#4/mailer"),
            init_crash("Shop#4/payments"),
        ];
        let system = System::read(Vec::new(), &[], &crashes, &System::default(), 0.0);
        assert_eq!(
            names(&system, &[0, 1]),
            ["Shop#4/payments", "Shop#4/mailer"]
        );
        assert_eq!(system.actors[0].crashes.len(), 2);
        assert_ne!(system.actors[0].key, system.actors[1].key);
    }
}
