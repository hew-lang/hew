//! The message paths between actor types, from the runtime's own counts.

use std::collections::{BTreeMap, BTreeSet, VecDeque};
use std::time::Duration;

use hew_observe_protocol::MessageEdge;

/// Rates and recent percentiles look back this far.
const WINDOW: Duration = Duration::from_secs(10);

/// What sends along a path.
#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord)]
pub enum Sender {
    /// Code outside any actor, such as `main`.
    Main,
    Timer,
    /// Another node.
    Peer,
    Actor(String),
}

impl Sender {
    fn of(edge: &MessageEdge) -> Self {
        match edge.from_kind.as_str() {
            "timer" => Self::Timer,
            "peer" => Self::Peer,
            "actor" => Self::Actor(edge.from_type.clone().unwrap_or_else(|| "?".to_owned())),
            _ => Self::Main,
        }
    }

    #[must_use]
    pub fn name(&self) -> &str {
        match self {
            Self::Main => "main",
            Self::Timer => "timer",
            Self::Peer => "remote",
            Self::Actor(name) => name,
        }
    }
}

/// Durations by the longest that each bucket holds.
#[derive(Debug, Clone, Default)]
pub struct Durations {
    buckets: BTreeMap<u64, u64>,
    max_ns: u64,
}

impl Durations {
    fn read(durations: &hew_observe_protocol::Durations) -> Self {
        Self {
            buckets: durations
                .buckets
                .iter()
                .map(|bucket| (bucket.up_to_ns, bucket.count))
                .collect(),
            max_ns: durations.max_ns,
        }
    }

    fn add(&mut self, other: &Self) {
        for (&up_to, &count) in &other.buckets {
            *self.buckets.entry(up_to).or_default() += count;
        }
        self.max_ns = self.max_ns.max(other.max_ns);
    }

    /// Those counted after `before` was read.
    fn since(&self, before: &Self) -> Self {
        let buckets: BTreeMap<u64, u64> = self
            .buckets
            .iter()
            .map(|(up_to, count)| {
                let earlier = before.buckets.get(up_to).copied().unwrap_or(0);
                (*up_to, count.saturating_sub(earlier))
            })
            .filter(|(_, count)| *count > 0)
            .collect();
        // Only the whole run's maximum is counted exactly.
        let longest = buckets.keys().next_back().copied().unwrap_or(0);
        Self {
            max_ns: self.max_ns.min(longest),
            buckets,
        }
    }

    #[must_use]
    pub fn count(&self) -> u64 {
        self.buckets.values().sum()
    }

    #[must_use]
    pub fn max_ns(&self) -> Option<u64> {
        (!self.buckets.is_empty()).then_some(self.max_ns)
    }

    /// The duration that `percent` of these stay within, at most a quarter
    /// too high.
    #[must_use]
    pub fn percentile(&self, percent: u64) -> Option<u64> {
        let rank = (u128::from(self.count()) * u128::from(percent)).div_ceil(100);
        let mut below = 0;
        self.buckets
            .iter()
            .find(|(_, count)| {
                below += u128::from(**count);
                below >= rank
            })
            .map(|(up_to, _)| (*up_to).min(self.max_ns))
    }

    /// Each bucket's longest duration in nanoseconds and its count, shortest
    /// first.
    pub fn buckets(&self) -> impl Iterator<Item = (u64, u64)> + '_ {
        self.buckets.iter().map(|(&up_to, &count)| (up_to, count))
    }

    /// Counts by power of two from the shortest to the longest in use.
    #[must_use]
    pub fn shape(&self) -> Vec<u64> {
        let power = |ns: u64| ns.checked_ilog2().unwrap_or(0) as usize;
        let Some(first) = self.buckets.keys().next().map(|ns| power(*ns)) else {
            return Vec::new();
        };
        let mut shape = Vec::new();
        for (up_to, count) in &self.buckets {
            let at = power(*up_to) - first;
            shape.resize(at + 1, 0);
            shape[at] += count;
        }
        shape
    }
}

/// What one path or one of its handlers carried.
#[derive(Debug, Clone, Default)]
pub struct Flow {
    pub started: u64,
    pub handled: u64,
    pub failed: u64,
    /// Messages started each second over the last readings.
    pub rate: Option<f64>,
    /// From the send to the start of the turn.
    pub queued: Durations,
    /// From the start of the turn to its end.
    pub handling: Durations,
    /// The durations are those of the last readings, not of the whole run.
    pub recent: bool,
}

impl Flow {
    fn read(edge: &MessageEdge) -> Self {
        Self {
            started: edge.started,
            handled: edge.handled,
            failed: edge.failed,
            rate: None,
            queued: Durations::read(&edge.queued),
            handling: Durations::read(&edge.handling),
            recent: false,
        }
    }

    fn add(&mut self, other: &Self) {
        self.started += other.started;
        self.handled += other.handled;
        self.failed += other.failed;
        self.queued.add(&other.queued);
        self.handling.add(&other.handling);
    }

    /// Turns that have begun and not ended.
    #[must_use]
    pub fn in_progress(&self) -> u64 {
        self.started
            .saturating_sub(self.handled.saturating_add(self.failed))
    }

    /// This flow at the end of a window that began `elapsed` ago with
    /// `before`. An idle flow keeps the durations of the whole run.
    fn over(mut self, before: Option<&Self>, elapsed: Duration) -> Self {
        let none = Self::default();
        let before = before.unwrap_or(&none);
        if elapsed.is_zero() {
            return self;
        }
        #[expect(
            clippy::cast_precision_loss,
            reason = "a displayed rate needs no more than f64 holds"
        )]
        let started = self.started.saturating_sub(before.started) as f64;
        self.rate = Some(started / elapsed.as_secs_f64());
        let handling = self.handling.since(&before.handling);
        if handling.count() > 0 {
            self.queued = self.queued.since(&before.queued);
            self.handling = handling;
            self.recent = true;
        }
        self
    }
}

/// The messages of one kind of sender to one type of actor.
#[derive(Debug, Clone)]
pub struct Path {
    pub from: Sender,
    pub to: String,
    pub flow: Flow,
    /// The same by handler, busiest first.
    pub handlers: Vec<(String, Flow)>,
}

/// A line of the map drawn as a tree.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Step {
    /// A sender that no shown path leads to.
    Source(Sender),
    Path {
        /// Index in [`SystemMap::paths`].
        index: usize,
        /// For each level down to this one, whether more siblings follow.
        more: Vec<bool>,
        /// The receiver's own paths are drawn elsewhere.
        again: bool,
    },
}

#[derive(Debug, Clone, Default)]
pub struct SystemMap {
    /// Busiest first.
    pub paths: Vec<Path>,
}

impl SystemMap {
    #[must_use]
    pub fn tree(&self) -> Vec<Step> {
        let received: BTreeSet<&str> = self.paths.iter().map(|path| path.to.as_str()).collect();
        let sources: BTreeSet<&Sender> = self.paths.iter().map(|path| &path.from).collect();
        let (mut roots, rest): (Vec<&Sender>, Vec<&Sender>) = sources.into_iter().partition(
            |end| !matches!(end, Sender::Actor(name) if received.contains(name.as_str())),
        );
        // What is left once every root is drawn sends only within a ring.
        roots.extend(rest);
        let mut drawn = BTreeSet::new();
        let mut steps = Vec::new();
        for root in roots {
            if drawn.insert(root.clone()) {
                steps.push(Step::Source(root.clone()));
                self.walk(root, &mut Vec::new(), &mut drawn, &mut steps);
            }
        }
        steps
    }

    fn walk(
        &self,
        from: &Sender,
        more: &mut Vec<bool>,
        drawn: &mut BTreeSet<Sender>,
        steps: &mut Vec<Step>,
    ) {
        let mut paths = self
            .paths
            .iter()
            .enumerate()
            .filter(|(_, path)| path.from == *from)
            .peekable();
        while let Some((index, path)) = paths.next() {
            more.push(paths.peek().is_some());
            let to = Sender::Actor(path.to.clone());
            let sends = self.paths.iter().any(|other| other.from == to);
            let again = sends && !drawn.insert(to.clone());
            steps.push(Step::Path {
                index,
                more: more.clone(),
                again,
            });
            if sends && !again {
                self.walk(&to, more, drawn, steps);
            }
            more.pop();
        }
    }
}

type Counts = BTreeMap<(Sender, String, String), Flow>;

/// The last readings of one process.
#[derive(Debug, Default)]
pub struct MapHistory {
    readings: VecDeque<(Duration, Counts)>,
}

impl MapHistory {
    /// Add what was read `at`, a time since any fixed start.
    pub fn read(&mut self, at: Duration, edges: &[MessageEdge]) -> SystemMap {
        let mut counts = Counts::new();
        for edge in edges {
            let handler = edge.handler.as_deref().map_or_else(
                || format!("#{}", edge.msg_type),
                |name| name.rsplit('.').next().unwrap_or(name).to_owned(),
            );
            counts
                .entry((Sender::of(edge), edge.to_type.clone(), handler))
                .or_default()
                .add(&Flow::read(edge));
        }
        while self
            .readings
            .get(1)
            .is_some_and(|(then, _)| at.saturating_sub(*then) >= WINDOW)
        {
            self.readings.pop_front();
        }
        let none = Counts::new();
        let (then, before) = self
            .readings
            .front()
            .map_or((at, &none), |(then, counts)| (*then, counts));
        let map = summarize(&counts, before, at.saturating_sub(then));
        self.readings.push_back((at, counts));
        map
    }
}

fn summarize(counts: &Counts, before: &Counts, elapsed: Duration) -> SystemMap {
    type Group = (Flow, Option<Flow>, Vec<(String, Flow)>);
    let mut groups: BTreeMap<(&Sender, &str), Group> = BTreeMap::new();
    for (key, flow) in counts {
        let earlier = before.get(key);
        let (total, total_before, handlers) = groups.entry((&key.0, &key.1)).or_default();
        total.add(flow);
        if let Some(earlier) = earlier {
            total_before.get_or_insert_default().add(earlier);
        }
        handlers.push((key.2.clone(), flow.clone().over(earlier, elapsed)));
    }
    let mut paths: Vec<Path> = groups
        .into_iter()
        .map(|((from, to), (flow, before, mut handlers))| {
            handlers.sort_by_key(|(_, flow)| std::cmp::Reverse(flow.started));
            Path {
                from: from.clone(),
                to: to.to_owned(),
                flow: flow.over(before.as_ref(), elapsed),
                handlers,
            }
        })
        .collect();
    paths.sort_by_key(|path| std::cmp::Reverse(path.flow.started));
    SystemMap { paths }
}

#[cfg(test)]
mod tests {
    use super::*;
    use hew_observe_protocol::{DurationBucket, Durations as Wire};

    fn edge(from: &str, to: &str, handler: &str, took: &[(u64, u64)]) -> MessageEdge {
        let durations = Wire {
            total_ns: 0,
            max_ns: took.last().map_or(0, |(up_to, _)| *up_to),
            buckets: took
                .iter()
                .map(|&(up_to_ns, count)| DurationBucket { up_to_ns, count })
                .collect(),
        };
        let messages = took.iter().map(|(_, count)| count).sum();
        let kind = if from == "main" { "task" } else { "actor" };
        MessageEdge {
            from_kind: kind.to_owned(),
            from_type: (kind == "actor").then(|| from.to_owned()),
            to_type: to.to_owned(),
            handler: Some(format!("{to}.{handler}")),
            started: messages,
            handled: messages,
            queued: durations.clone(),
            handling: durations,
            ..MessageEdge::default()
        }
    }

    fn drawn(map: &SystemMap) -> Vec<String> {
        map.tree()
            .iter()
            .map(|step| match step {
                Step::Source(end) => end.name().to_owned(),
                Step::Path { index, more, again } => format!(
                    "{}{}{}",
                    "-".repeat(more.len()),
                    map.paths[*index].to,
                    if *again { "*" } else { "" }
                ),
            })
            .collect()
    }

    #[test]
    fn a_window_holds_only_what_came_after_it_began() {
        let mut history = MapHistory::default();
        let slow = [(1_000, 90), (1_000_000, 10)];
        let first = history.read(Duration::ZERO, &[edge("main", "Db", "get", &slow)]);
        assert_eq!(first.paths[0].flow.rate, None);
        assert_eq!(first.paths[0].flow.handling.percentile(50), Some(1_000));
        assert_eq!(first.paths[0].flow.handling.percentile(99), Some(1_000_000));

        let later = [(1_000, 190), (1_000_000, 10)];
        let edges = [edge("main", "Db", "get", &later)];
        let next = history.read(Duration::from_secs(2), &edges);
        let flow = &next.paths[0].flow;
        assert_eq!((flow.rate, flow.recent), (Some(50.0), true));
        assert_eq!(flow.handling.percentile(99), Some(1_000));
        assert_eq!(flow.started, 200);

        let mut idle = SystemMap::default();
        for second in 3..20 {
            idle = history.read(Duration::from_secs(second), &edges);
        }
        let flow = &idle.paths[0].flow;
        assert_eq!((flow.rate, flow.recent), (Some(0.0), false));
        assert_eq!(flow.handling.percentile(99), Some(1_000_000));
    }

    #[test]
    fn a_path_sums_its_handlers_and_counts_turns_in_progress() {
        let mut stuck = edge("main", "Db", "put", &[(4, 1)]);
        stuck.started = 3;
        stuck.failed = 1;
        let edges = [edge("main", "Db", "get", &[(4, 5)]), stuck];
        let map = MapHistory::default().read(Duration::ZERO, &edges);
        let [path] = map.paths.as_slice() else {
            panic!("one path in {map:?}");
        };
        assert_eq!((path.flow.started, path.flow.in_progress()), (8, 1));
        let handlers: Vec<&str> = path
            .handlers
            .iter()
            .map(|(name, _)| name.as_str())
            .collect();
        assert_eq!(handlers, ["get", "put"]);
    }

    #[test]
    fn the_tree_draws_a_shared_receiver_once_and_starts_in_every_ring() {
        let one = [(4, 1)];
        let two = [(4, 2)];
        let edges = [
            edge("main", "Web", "get", &two),
            edge("main", "Admin", "get", &one),
            edge("Web", "Db", "get", &one),
            edge("Admin", "Db", "get", &one),
            edge("Db", "Disk", "read", &one),
            edge("Ping", "Pong", "hit", &one),
            edge("Pong", "Ping", "hit", &one),
        ];
        let map = MapHistory::default().read(Duration::ZERO, &edges);
        assert_eq!(
            drawn(&map),
            ["main", "-Web", "--Db", "---Disk", "-Admin", "--Db*", "Ping", "-Pong", "--Ping*"]
        );
    }

    #[test]
    fn a_shape_has_one_step_for_each_power_of_two() {
        let durations = Durations::read(&edge("main", "A", "a", &[(5, 1), (7, 2), (39, 4)]).queued);
        assert_eq!(durations.shape(), [3, 0, 0, 4]);
    }
}
