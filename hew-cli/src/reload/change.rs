//! Deciding whether a new version can take over a running program.

use std::collections::BTreeMap;

use hew_codegen_rs::physical::{KeyFunctions, ReloadKind, ReloadRedirect, ReloadSlot};

use super::outline::{self, Name, Outline};

/// One version whose code is part of the running program.
#[derive(Debug)]
pub(super) struct Version {
    pub(super) outline: Outline,
    pub(super) slots: Vec<ReloadSlot>,
    /// The wire schema of each metadata key it reads.
    pub(super) metadata: BTreeMap<u64, u64>,
    /// What hashes and compares each type of key its maps and sets have.
    pub(super) keys: BTreeMap<String, KeyFunctions>,
}

/// The versions loaded into one run of the program, oldest first.
#[derive(Debug, Default)]
pub(super) struct History(Vec<Version>);

/// What a new version does to the running program.
#[derive(Debug, PartialEq, Eq)]
pub(super) enum Change {
    /// The code is the same: only comments or layout were edited.
    Nothing,
    /// The program's data no longer fits the code. Each reason is a clause.
    Restart(Vec<String>),
    Replace(Replacement),
}

#[derive(Debug, PartialEq, Eq)]
pub(super) struct Replacement {
    pub(super) redirects: Vec<ReloadRedirect>,
    /// Display names of what was added or edited.
    pub(super) changed: Vec<String>,
    /// Edits that only a restart brings in.
    pub(super) waiting: Vec<String>,
    /// Edited or outdated bodies with a loop, which may be running it now.
    pub(super) loops: Vec<String>,
}

impl History {
    pub(super) fn started(version: Version) -> Self {
        Self(vec![version])
    }

    pub(super) fn generation(&self) -> u32 {
        u32::try_from(self.0.len()).unwrap_or(u32::MAX)
    }

    pub(super) fn push(&mut self, version: Version) {
        self.0.push(version);
    }

    fn current(&self) -> &Version {
        self.0.last().expect("a started program has a version")
    }

    /// The order each actor's handlers must keep: messages address a handler
    /// by position, and senders of any version share one mailbox.
    pub(super) fn handler_order(&self) -> BTreeMap<String, Vec<String>> {
        let mut order: BTreeMap<String, Vec<String>> = BTreeMap::new();
        for slot in self.0.iter().flat_map(|version| &version.slots) {
            let ReloadKind::Actor { handlers, .. } = &slot.kind else {
                continue;
            };
            let known = order.entry(slot.declaration.clone()).or_default();
            for handler in handlers {
                if !known.contains(&handler.name) {
                    known.push(handler.name.clone());
                }
            }
        }
        order
    }

    pub(super) fn compare(&self, next: &Version) -> Change {
        // `main` runs once, in the version the program started as.
        let started = &self.0[0].outline;
        let current = &self.current().outline;
        let main = |outline: &Outline| {
            let mut bodies = outline.functions.get(&Name::main()).into_iter().flatten();
            bodies.next().cloned().unwrap_or_default()
        };
        let main_changed = started.differs(&next.outline, &main(started), &main(&next.outline));
        let changed = current.changes(&next.outline);
        if changed.is_empty() {
            return if main_changed && main(current) != main(&next.outline) {
                Change::Restart(vec!["main has already started".to_owned()])
            } else {
                Change::Nothing
            };
        }
        let mut reasons = Vec::new();
        let mut redirects = Vec::new();
        let mut waiting = Vec::new();
        let mut loops = Vec::new();
        let metadata = self.0.iter().flat_map(|version| &version.metadata);
        if metadata
            .into_iter()
            .any(|(key, schema)| next.metadata.get(key).is_some_and(|next| next != schema))
        {
            reasons.push("a metadata key now carries another type".to_owned());
        }
        for name in self.0.iter().flat_map(|version| moved_keys(version, next)) {
            push_new(
                &mut reasons,
                format!("{name}, which maps and sets find keys by, changed"),
            );
        }
        let mut outdated = Vec::new();
        for (index, slot) in next.slots.iter().enumerate() {
            let replacement = number(index);
            for (generation, version) in self.0.iter().enumerate() {
                let Some(row) = version
                    .slots
                    .iter()
                    .position(|earlier| earlier.key == slot.key)
                else {
                    continue;
                };
                let earlier = &version.slots[row];
                let fits = match (&earlier.kind, &slot.kind) {
                    (ReloadKind::Actor { .. }, ReloadKind::Actor { .. }) => {
                        let found = actor_reasons((version, earlier), (next, slot));
                        let fits = found.is_empty();
                        for reason in found {
                            push_new(&mut reasons, reason);
                        }
                        fits
                    }
                    _ => earlier.signature == slot.signature,
                };
                if fits {
                    redirects.push(ReloadRedirect {
                        generation: number(generation),
                        slot: number(row),
                        replacement,
                    });
                } else {
                    outdated.push((generation, earlier));
                }
            }
        }
        self.keep_outdated(next, outdated, &mut waiting, &mut loops);
        if !reasons.is_empty() {
            return Change::Restart(reasons);
        }
        // An outdated call says more about a `main` written as before.
        if main_changed && (waiting.is_empty() || main(started) != main(&next.outline)) {
            waiting.push("main".to_owned());
        }
        for (name, supervisor) in &started.supervisors {
            if next
                .outline
                .supervisors
                .get(name)
                .is_some_and(|text| started.differs(&next.outline, supervisor, text))
            {
                push_new(&mut waiting, name.to_string());
            }
        }
        for name in current.started_differently(&next.outline) {
            push_new(&mut waiting, format!("how {name} starts"));
        }
        for (name, body) in current.bodies() {
            if name != "main"
                && Outline::may_loop(body)
                && (changed.contains(&name) || current.differs(&next.outline, body, body))
            {
                push_new(&mut loops, name);
            }
        }
        Change::Replace(Replacement {
            redirects,
            changed,
            waiting,
            loops,
        })
    }

    /// Name what keeps calling earlier functions that `next` does not replace:
    /// the `outdated` ones, by generation, and those with no successor.
    fn keep_outdated<'a>(
        &'a self,
        next: &Version,
        mut outdated: Vec<(usize, &'a ReloadSlot)>,
        waiting: &mut Vec<String>,
        loops: &mut Vec<String>,
    ) {
        for (generation, version) in self.0.iter().enumerate() {
            let left = version.slots.iter().filter(|slot| {
                slot.kind == ReloadKind::Function && left_behind(version, slot, next)
            });
            outdated.extend(left.map(|slot| (generation, slot)));
        }
        for (generation, slot) in outdated {
            for caller in callers(&self.0[generation].outline, &slot.name) {
                if caller != "main" {
                    push_new(loops, caller);
                } else if generation == 0 {
                    push_new(waiting, format!("main's call to {}", slot.name));
                }
            }
        }
    }
}

fn number(index: usize) -> u32 {
    u32::try_from(index).unwrap_or(u32::MAX)
}

/// The bodies that name `function` and may be running for as long as the
/// program does: `main`, and any with a loop.
fn callers(outline: &Outline, function: &str) -> Vec<String> {
    outline
        .bodies()
        .filter(|(name, body)| {
            name != function
                && (name == "main" || Outline::may_loop(body))
                && outline::words(body).iter().any(|word| word == function)
        })
        .map(|(name, _)| name)
        .collect()
}

/// Whether the function at `slot` was edited or removed in a way that leaves
/// no body to take its place, as when it becomes generic.
fn left_behind(version: &Version, slot: &ReloadSlot, next: &Version) -> bool {
    let is_generic = |slot: &ReloadSlot| slot.key != slot.declaration;
    let replaced = next.slots.iter().any(|next| {
        next.key == slot.key
            || (next.declaration == slot.declaration && is_generic(next) && is_generic(slot))
    });
    !replaced && version.outline.bodies_of(&slot.name) != next.outline.bodies_of(&slot.name)
}

fn push_new(names: &mut Vec<String>, name: String) {
    if !names.contains(&name) {
        names.push(name);
    }
}

/// The functions `next` changes that decide where a map or set of `version`
/// keeps its keys. A key stays where the earlier code put it, so other code
/// would not find it.
fn moved_keys(version: &Version, next: &Version) -> Vec<String> {
    let mut names = Vec::new();
    for (ty, functions) in &version.keys {
        if let Some(after) = next.keys.get(ty) {
            for path in functions.methods.symmetric_difference(&after.methods) {
                push_new(&mut names, outline::spoken(path));
            }
        }
        for path in &functions.reached {
            if version.outline.code(path) != next.outline.code(path) {
                push_new(&mut names, outline::spoken(path));
            }
        }
    }
    names
}

/// Why actors of one version cannot run the next version's code.
fn actor_reasons(
    (version, slot): (&Version, &ReloadSlot),
    (next, next_slot): (&Version, &ReloadSlot),
) -> Vec<String> {
    let name = &slot.name;
    let (
        ReloadKind::Actor { state, handlers },
        ReloadKind::Actor {
            state: next_state,
            handlers: next_handlers,
        },
    ) = (&slot.kind, &next_slot.kind)
    else {
        return vec![format!("{name} is no longer an actor")];
    };
    let mut reasons = Vec::new();
    // The state type lists its fields by position.
    let names = version.outline.actor_fields(&slot.declaration);
    if state != next_state
        || names.is_none()
        || names != next.outline.actor_fields(&next_slot.declaration)
    {
        reasons.push(format!("the data {name} holds changed"));
    }
    for handler in handlers {
        let label = format!("{name}.{}", handler.name);
        let Some(replacement) = next_handlers.iter().find(|next| next.name == handler.name) else {
            reasons.push(format!("{label} was removed"));
            continue;
        };
        if replacement.signature != handler.signature {
            reasons.push(format!("the message or reply of {label} changed"));
        } else if replacement.message_id != handler.message_id {
            reasons.push(format!("{label} is addressed differently"));
        }
    }
    reasons
}

#[cfg(test)]
mod tests {
    use hew_codegen_rs::physical::ReloadHandler;

    use super::*;

    fn function(key: &str, signature: &str) -> ReloadSlot {
        ReloadSlot {
            key: key.into(),
            declaration: key.into(),
            name: key.into(),
            signature: signature.into(),
            kind: ReloadKind::Function,
        }
    }

    fn actor(handlers: &[&str]) -> ReloadSlot {
        ReloadSlot {
            key: "actor A".into(),
            declaration: "A".into(),
            name: "A".into(),
            signature: String::new(),
            kind: ReloadKind::Actor {
                state: "A.State".into(),
                handlers: handlers
                    .iter()
                    .enumerate()
                    .map(|(index, name)| ReloadHandler {
                        name: (*name).into(),
                        message_id: u32::try_from(index).unwrap(),
                        signature: "-> i64".into(),
                    })
                    .collect(),
            },
        }
    }

    fn version(source: &str, slots: Vec<ReloadSlot>) -> Version {
        let parsed = hew_parser::parse(source);
        assert!(parsed.errors.is_empty(), "{:?}", parsed.errors);
        Version {
            outline: Outline::of(&parsed.program),
            slots,
            metadata: BTreeMap::new(),
            keys: BTreeMap::new(),
        }
    }

    fn replacement(change: Change) -> Replacement {
        match change {
            Change::Replace(replacement) => replacement,
            other => panic!("not a replacement: {other:?}"),
        }
    }

    #[test]
    fn a_replacement_takes_the_slots_of_every_earlier_version() {
        let slots = || vec![function("f", "-> i64"), function("g", "-> i64")];
        let mut history = History::started(version("fn f() -> i64 { 1 }", slots()));
        let mut reversed = slots();
        reversed.reverse();
        history.push(version("fn f() -> i64 { 2 }", reversed));
        let next = version("fn f() -> i64 { 3 }", vec![function("f", "-> i64")]);
        let replacement = replacement(history.compare(&next));
        assert_eq!(replacement.changed, ["f"]);
        assert_eq!(
            replacement.redirects,
            [
                ReloadRedirect {
                    generation: 0,
                    slot: 0,
                    replacement: 0
                },
                ReloadRedirect {
                    generation: 1,
                    slot: 1,
                    replacement: 0
                },
            ]
        );
    }

    #[test]
    fn a_function_whose_type_changed_keeps_its_earlier_callers() {
        let slots = |digest: &str| vec![function("f", digest)];
        let history = History::started(version(
            "type P { x: i64; y: i64; } fn f(p: P) {} fn main() { f(P { x: 1, y: 2 }); }",
            slots("P 1"),
        ));
        let next = version(
            "type P { y: i64; x: i64; } fn f(p: P) {} fn main() { f(P { x: 1, y: 2 }); }",
            slots("P 2"),
        );
        let replacement = replacement(history.compare(&next));
        assert_eq!(replacement.redirects, []);
        assert_eq!(replacement.waiting, ["main's call to f"]);
    }

    #[test]
    fn a_function_without_a_successor_keeps_its_earlier_callers() {
        let history = History::started(version(
            "fn f(n: i64) {} fn g() {} fn main() { f(1); g(); }",
            vec![function("f", "i64"), function("g", "")],
        ));
        let generic = ReloadSlot {
            key: "f[i64]".into(),
            ..function("f", "i64")
        };
        let next = version(
            "fn f<T>(n: T) {} fn g() {} fn main() { f(1); g(); }",
            vec![generic],
        );
        let replacement = replacement(history.compare(&next));
        assert_eq!(replacement.waiting, ["main's call to f"]);
    }

    #[test]
    fn a_metadata_key_keeps_its_type() {
        let keyed = |source: &str, schema| Version {
            metadata: BTreeMap::from([(7, schema)]),
            ..version(source, Vec::new())
        };
        let mut history = History::started(keyed("fn f() {}", 1));
        history.push(version("fn g() {}", Vec::new()));
        let same = history.compare(&keyed("fn h() {}", 1));
        assert!(matches!(same, Change::Replace(_)), "{same:?}");
        let other = history.compare(&keyed("fn h() {}", 2));
        assert!(matches!(other, Change::Restart(_)), "{other:?}");
    }

    #[test]
    fn handlers_keep_their_position_and_cannot_disappear() {
        let source = "actor A { receive fn a() -> i64 { 1 } receive fn b() -> i64 { 1 } }";
        let edited = "actor A { receive fn a() -> i64 { 2 } receive fn b() -> i64 { 1 } }";
        let mut history = History::started(version(source, vec![actor(&["b"])]));
        history.push(version(source, vec![actor(&["b", "a"])]));
        assert_eq!(history.handler_order()["A"], ["b", "a"]);

        let moved = history.compare(&version(edited, vec![actor(&["a", "b"])]));
        assert!(matches!(moved, Change::Restart(_)), "{moved:?}");
        let removed = history.compare(&version(edited, vec![actor(&["b"])]));
        assert_eq!(removed, Change::Restart(vec!["A.a was removed".into()]));
    }

    #[test]
    fn an_edit_to_main_alone_waits_for_a_restart() {
        let history = History::started(version("fn main() { println(1); }", Vec::new()));
        let next = version("fn main() { println(2); }", Vec::new());
        assert!(matches!(history.compare(&next), Change::Restart(_)));
        let same = version("fn main() {\n    println(1);\n}", Vec::new());
        assert_eq!(history.compare(&same), Change::Nothing);
    }

    #[test]
    fn what_a_restart_brings_in_is_named_until_there_is_one() {
        let slots = |ty: &str| vec![function("f", ty)];
        let started = "fn f() -> i64 { 1 } fn main() { loop { println(f()); } }";
        let called = "fn f(n: i64) -> i64 { n } fn main() { loop { println(f(1)); } }";
        let edited = "fn f(n: i64) -> i64 { n + 1 } fn main() { loop { println(f(1)); } }";
        let mut history = History::started(version(started, slots("")));
        let first = version(called, slots("i64"));
        assert_eq!(
            replacement(history.compare(&first)).waiting,
            ["main's call to f", "main"]
        );
        history.push(first);
        assert_eq!(
            replacement(history.compare(&version(edited, slots("i64")))).waiting,
            ["main's call to f", "main"]
        );
        let back = version(started, slots(""));
        assert_eq!(replacement(history.compare(&back)).waiting, [""; 0]);
    }

    #[test]
    fn a_loop_that_may_be_running_is_named() {
        let source = |page: &str, call: &str| {
            format!(
                "fn page{page} fn serve() {{ loop {{ println({call}); }} }} \
                 fn main() {{ serve(); }}"
            )
        };
        let slots = |ty: &str| vec![function("page", ty), function("serve", "")];
        let mut history =
            History::started(version(&source("() -> i64 { 1 }", "page()"), slots("")));
        let first = version(&source("(n: i64) -> i64 { n }", "page(1)"), slots("i64"));
        assert_eq!(replacement(history.compare(&first)).loops, ["serve"]);
        history.push(first);
        let second = version(&source("(n: i64) -> i64 { 7 }", "page(1)"), slots("i64"));
        assert_eq!(replacement(history.compare(&second)).loops, ["serve"]);
    }

    #[test]
    fn actors_of_one_name_are_told_apart() {
        let order = History::started(version(
            "",
            vec![
                ReloadSlot {
                    declaration: "one.A".into(),
                    ..actor(&["a", "b"])
                },
                ReloadSlot {
                    declaration: "two.A".into(),
                    ..actor(&["b", "a"])
                },
            ],
        ))
        .handler_order();
        assert_eq!(order["one.A"], ["a", "b"]);
        assert_eq!(order["two.A"], ["b", "a"]);
    }
}
