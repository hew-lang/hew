//! Locks taken in both orders, across every program of a `races` run.
//!
//! A deadlock needs two threads to ask for each other's lock at the same
//! moment, so a run almost never shows one. It does show each order on its own,
//! usually in different programs. The recorder in `tools/race-std/std.patch`
//! writes down the locks a thread holds as it asks for another; here the orders
//! of all programs join in one graph, where a cycle is a possible deadlock.

use std::collections::{BTreeMap, BTreeSet};
use std::fmt::Write as _;
use std::path::Path;

use serde::Deserialize;

use crate::Result;

/// The orders known to be harmless, each with its reason.
const KNOWN_PATH: &str = "tools/race-std/known.toml";

#[derive(Debug, Deserialize)]
#[serde(deny_unknown_fields)]
struct Known {
    order: Vec<KnownOrder>,
}

#[derive(Debug, Deserialize)]
#[serde(deny_unknown_fields)]
struct KnownOrder {
    held: String,
    then: String,
    reason: String,
}

/// Check a directory of recordings, one file for each program.
pub(crate) fn run(args: &[String]) -> Result<()> {
    let [directory] = args else {
        return Err("lock-order requires a directory of recordings".into());
    };
    check(&crate::workspace_root()?, Path::new(directory))
}

/// Fail when no program left its locks in `directory`, for a run whose
/// recordings another one joins.
pub(crate) fn recorded(directory: &Path) -> Result<()> {
    Recorded::some(directory).map(drop)
}

/// Fail when the programs, taken together, lock in both orders somewhere.
pub(crate) fn check(root: &Path, directory: &Path) -> Result<()> {
    let recorded = Recorded::some(directory)?;
    let faults = recorded.faults(root)?;
    for fault in &faults {
        println!("LOCK-ORDER {fault}");
    }
    if faults.is_empty() {
        println!("lock order: PASS");
        Ok(())
    } else {
        Err(format!(
            "{} lock order fault(s); see {KNOWN_PATH} for how to record a harmless order",
            faults.len(),
        ))
    }
}

/// A type and the place that locks it, as the recorder wrote them.
type Place = (String, String);

#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
enum Fact {
    /// Asked for a lock while holding another.
    Order,
    /// Read a lock again while already reading it.
    Reread,
    /// Slept on a condition variable while holding another lock.
    Wait,
}

#[derive(Default)]
struct Recorded {
    /// Every pair of places, with one program that showed it.
    pairs: BTreeMap<(Fact, Place, Place), String>,
    /// The places that lock one `static`, by program and address.
    statics: Vec<BTreeSet<Place>>,
}

impl Recorded {
    /// Read `directory`, which must hold something.
    fn some(directory: &Path) -> Result<Self> {
        let recorded = Self::read(directory)?;
        if recorded.pairs.is_empty() && recorded.statics.is_empty() {
            return Err(
                "environment failure: no program recorded its lock order; the runtime needs the \
                 std that `make core-races-build` patches"
                    .into(),
            );
        }
        Ok(recorded)
    }

    /// Read what the programs in `directory` wrote, one file each.
    fn read(directory: &Path) -> Result<Self> {
        let failed = |error| format!("read the lock order in {}: {error}", directory.display());
        let mut recorded = Self::default();
        for entry in std::fs::read_dir(directory).map_err(failed)? {
            let entry = entry.map_err(failed)?;
            let text = std::fs::read_to_string(entry.path()).map_err(failed)?;
            recorded.add(&entry.file_name().to_string_lossy(), &text);
        }
        Ok(recorded)
    }

    /// A program ended by a signal can leave its last line short: it is passed
    /// over.
    fn add(&mut self, program: &str, text: &str) {
        let mut statics: BTreeMap<&str, BTreeSet<Place>> = BTreeMap::new();
        for line in text.lines() {
            let fields: Vec<_> = line.split('\t').collect();
            match fields[..] {
                ["S", address, kind, site] => {
                    statics
                        .entry(address)
                        .or_default()
                        .insert((kind.into(), site.into()));
                }
                [fact @ ("O" | "R" | "W"), held, from, then, site] => {
                    let fact = match fact {
                        "O" => Fact::Order,
                        "R" => Fact::Reread,
                        _ => Fact::Wait,
                    };
                    self.pairs
                        .entry((fact, (held.into(), from.into()), (then.into(), site.into())))
                        .or_insert_with(|| program.to_string());
                }
                _ => {}
            }
        }
        self.statics.extend(statics.into_values());
    }

    /// The name of each place's lock. Places that lock one `static` share a
    /// name; otherwise all locks of one type do, and a type that says nothing
    /// about its use, such as `Option<u64>`, counts once per file.
    fn names(&self) -> BTreeMap<Place, String> {
        let mut groups: Vec<BTreeSet<Place>> = Vec::new();
        for places in &self.statics {
            let mut joined = places.clone();
            groups.retain(|group| {
                let apart = group.is_disjoint(&joined);
                if !apart {
                    joined.extend(group.iter().cloned());
                }
                apart
            });
            groups.push(joined);
        }
        let mut names = BTreeMap::new();
        for group in groups {
            let first = group.first().expect("a static is locked somewhere");
            let name = format!("static {} at {}", short(&first.0), first.1);
            names.extend(group.into_iter().map(|place| (place, name.clone())));
        }
        for (_, held, then) in self.pairs.keys() {
            for place in [held, then] {
                names.entry(place.clone()).or_insert_with(|| {
                    let kind = short(&place.0);
                    if place.0.contains("hew_") {
                        kind
                    } else {
                        format!("{kind} in {}", file(&place.1))
                    }
                });
            }
        }
        names
    }

    /// What could stop the program for good, one line each, or nothing.
    fn faults(&self, root: &Path) -> Result<Vec<String>> {
        let path = root.join(KNOWN_PATH);
        let known = std::fs::read_to_string(&path)
            .map_err(|error| error.to_string())
            .and_then(|text| toml::from_str(&text).map_err(|error| error.to_string()))
            .map_err(|error| format!("read {}: {error}", path.display()))?;
        self.faults_except(&known)
    }

    fn faults_except(&self, known: &Known) -> Result<Vec<String>> {
        let names = self.names();
        let mut faults = Vec::new();
        let mut graph: BTreeMap<&str, BTreeMap<&str, String>> = BTreeMap::new();
        for ((fact, held, then), program) in &self.pairs {
            let (first, second) = (names[held].as_str(), names[then].as_str());
            // Only an order: a second read or a wait is a fault of its own.
            let is_known = |order: &KnownOrder| {
                (order.held.as_str(), order.then.as_str()) == (unplaced(first), unplaced(second))
            };
            if *fact == Fact::Order && known.order.iter().any(is_known) {
                continue;
            }
            let shown = format!(
                "{first} ({}), then {second} ({}), in {program}",
                held.1, then.1
            );
            match fact {
                Fact::Order if first != second => {
                    graph
                        .entry(first)
                        .or_default()
                        .entry(second)
                        .or_insert(shown);
                }
                Fact::Order => faults.push(format!("two locks of one kind held at once: {shown}")),
                Fact::Reread => faults.push(format!(
                    "a lock read again by its reader, which a waiting writer stops: {shown}"
                )),
                Fact::Wait => faults.push(format!("a wait that keeps another lock: {shown}")),
            }
        }
        for order in &known.order {
            if order.reason.trim().is_empty() {
                return Err(format!(
                    "{KNOWN_PATH}: `{}` then `{}` gives no reason",
                    order.held, order.then
                ));
            }
        }
        faults.extend(cycles(&graph));
        Ok(faults)
    }
}

/// The shortest cycle through each lock that has one, each cycle once.
fn cycles(graph: &BTreeMap<&str, BTreeMap<&str, String>>) -> Vec<String> {
    let mut seen = BTreeSet::new();
    let mut found = Vec::new();
    for &start in graph.keys() {
        let mut from: BTreeMap<&str, &str> = BTreeMap::new();
        let mut reached = vec![start];
        let mut next = 0;
        while next < reached.len() && !from.contains_key(start) {
            let lock = reached[next];
            next += 1;
            for &then in graph.get(lock).into_iter().flat_map(BTreeMap::keys) {
                if let std::collections::btree_map::Entry::Vacant(entry) = from.entry(then) {
                    entry.insert(lock);
                    reached.push(then);
                }
            }
        }
        if !from.contains_key(start) {
            continue;
        }
        let mut steps = Vec::new();
        let mut lock = start;
        loop {
            let before = from[lock];
            steps.push(graph[before][lock].as_str());
            lock = before;
            if lock == start {
                break;
            }
        }
        steps.reverse();
        let mut members = steps.clone();
        members.sort_unstable();
        if seen.insert(members) {
            let mut fault = String::from("locks taken in a circle:");
            for step in steps {
                let _ = write!(fault, "\n    {step}");
            }
            found.push(fault);
        }
    }
    found
}

/// A type without the paths of its parts. Hew's own keep theirs, since several
/// modules have a `State`.
fn short(kind: &str) -> String {
    let mut name = String::new();
    let mut part = String::new();
    for next in kind.chars().chain([' ']) {
        if next.is_alphanumeric() || matches!(next, '_' | ':') {
            part.push(next);
        } else {
            let own = part.starts_with("hew_");
            let start = part.rfind(':').filter(|_| !own).map_or(0, |at| at + 1);
            name.push_str(&part[start..]);
            name.push(next);
            part.clear();
        }
    }
    name.trim_end().to_string()
}

fn file(site: &str) -> &str {
    site.rsplit_once(':').map_or(site, |(file, _)| file)
}

/// A `static`'s name without its line, which a change to the file would move.
fn unplaced(name: &str) -> &str {
    if name.starts_with("static ") {
        file(name)
    } else {
        name
    }
}

#[cfg(test)]
mod tests {
    use super::{Known, KnownOrder, Recorded};

    fn faults(programs: &[(&str, &str)], known: Vec<KnownOrder>) -> Vec<String> {
        let mut recorded = Recorded::default();
        for (program, text) in programs {
            recorded.add(program, text);
        }
        recorded.faults_except(&Known { order: known }).unwrap()
    }

    const FORWARD: &str = "O\thew_runtime::a::Action\ta.rs:1\thew_runtime::b::State\tb.rs:2\n";
    const BACK: &str = "O\thew_runtime::b::State\tb.rs:9\thew_runtime::a::Action\ta.rs:7\n";

    #[test]
    fn opposite_orders_in_two_programs_are_a_fault() {
        assert!(faults(&[("one", FORWARD)], vec![]).is_empty());
        let found = faults(&[("one", FORWARD), ("two", BACK)], vec![]);
        assert_eq!(
            found,
            ["locks taken in a circle:\n    \
              hew_runtime::a::Action (a.rs:1), then hew_runtime::b::State (b.rs:2), in one\n    \
              hew_runtime::b::State (b.rs:9), then hew_runtime::a::Action (a.rs:7), in two"]
        );
    }

    #[test]
    fn a_known_order_leaves_the_graph() {
        let known = KnownOrder {
            held: "hew_runtime::b::State".into(),
            then: "hew_runtime::a::Action".into(),
            reason: "the action is new".into(),
        };
        assert!(faults(&[("one", FORWARD), ("two", BACK)], vec![known]).is_empty());
    }

    #[test]
    fn a_known_order_excuses_neither_a_second_read_nor_a_wait() {
        let known = || {
            vec![KnownOrder {
                held: "u8 in a.rs".into(),
                then: "u8 in a.rs".into(),
                reason: "in the order of their index".into(),
            }]
        };
        let line = "\tu8\ta.rs:1\tu8\ta.rs:2\n";
        assert!(faults(&[("one", &format!("O{line}"))], known()).is_empty());
        for fact in ["R", "W"] {
            assert_eq!(
                faults(&[("one", &format!("{fact}{line}"))], known()).len(),
                1
            );
        }
    }

    #[test]
    fn types_that_share_a_last_name_are_two_locks() {
        let text = "O\thew_runtime::a::State\ta.rs:1\tOption<hew_runtime::b::State>\tb.rs:1\n\
                    O\tOption<hew_runtime::b::State>\tb.rs:1\thew_runtime::c::State\tc.rs:1\n";
        assert!(faults(&[("one", text)], vec![]).is_empty());
    }

    #[test]
    fn places_that_lock_one_static_are_one_lock() {
        // Two statics of one type in one file: only the first is in both orders.
        let statics = "S\t10\t()\ts.rs:1\nS\t10\t()\ts.rs:2\nS\t20\t()\ts.rs:3\n";
        let one = format!("{statics}O\t()\ts.rs:1\tu8\tn.rs:1\n");
        let same = "O\tu8\tn.rs:1\t()\ts.rs:2\n";
        let other = "O\tu8\tn.rs:1\t()\ts.rs:3\n";
        assert_eq!(faults(&[("one", &one), ("two", same)], vec![]).len(), 1);
        assert!(faults(&[("one", &one), ("two", other)], vec![]).is_empty());
    }

    #[test]
    fn a_circle_of_three_is_shown_once() {
        let text =
            "O\tu8\ta.rs:1\tu8\tb.rs:1\nO\tu8\tb.rs:1\tu8\tc.rs:1\nO\tu8\tc.rs:1\tu8\ta.rs:1\n";
        let found = faults(&[("one", text)], vec![]);
        assert_eq!(found.len(), 1);
        assert_eq!(found[0].lines().count(), 4);
    }

    #[test]
    fn a_nested_pair_a_second_read_and_a_wait_are_faults() {
        let text = "O\tu8\ta.rs:1\tu8\ta.rs:2\nR\tu16\ta.rs:3\tu16\ta.rs:4\n\
                    W\tu8\ta.rs:1\tu32\ta.rs:5\nO\tu8\ttorn";
        assert_eq!(faults(&[("one", text)], vec![]).len(), 3);
    }
}
