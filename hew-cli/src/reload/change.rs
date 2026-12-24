//! Deciding whether a new version can take over a running program.

use std::collections::BTreeMap;

use hew_codegen_rs::physical::{ReloadKind, ReloadRedirect, ReloadSlot};

use super::outline::{self, Name, Outline};

/// One version whose code is part of the running program.
#[derive(Debug)]
pub(super) struct Version {
    pub(super) outline: Outline,
    pub(super) slots: Vec<ReloadSlot>,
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
            let bodies = outline.functions.get(&Name::main()).into_iter().flatten();
            bodies.cloned().collect::<String>()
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
                    _ => {
                        earlier.signature == slot.signature
                            && version.outline.shape(&earlier.signature)
                                == next.outline.shape(&slot.signature)
                    }
                };
                if fits {
                    redirects.push(ReloadRedirect {
                        generation: number(generation),
                        slot: number(row),
                        replacement,
                    });
                } else {
                    for caller in callers(&version.outline, &slot.name) {
                        if caller != "main" {
                            push_new(&mut loops, caller);
                        } else if generation == 0 {
                            push_new(&mut waiting, format!("main's call to {}", slot.name));
                        }
                    }
                }
            }
        }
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

fn push_new(names: &mut Vec<String>, name: String) {
    if !names.contains(&name) {
        names.push(name);
    }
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
    let fields = |version: &Version, slot: &ReloadSlot| {
        let actor = version.outline.actor(&slot.declaration)?;
        Some((actor.fields.clone(), version.outline.shape(&actor.fields)))
    };
    let (before, after) = (fields(version, slot), fields(next, next_slot));
    let mut reasons = Vec::new();
    if state != next_state || before.is_none() || before != after {
        reasons.push(format!("the fields of {name} changed"));
    }
    for handler in handlers {
        let label = format!("{name}.{}", handler.name);
        let Some(replacement) = next_handlers.iter().find(|next| next.name == handler.name) else {
            reasons.push(format!("{label} was removed"));
            continue;
        };
        if replacement.signature != handler.signature
            || version.outline.shape(&handler.signature)
                != next.outline.shape(&replacement.signature)
        {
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
        let slots = vec![function("f", "P Pointer")];
        let history = History::started(version(
            "type P { x: i64; y: i64; } fn f(p: P) {} fn main() { f(P { x: 1, y: 2 }); }",
            slots.clone(),
        ));
        let next = version(
            "type P { y: i64; x: i64; } fn f(p: P) {} fn main() { f(P { x: 1, y: 2 }); }",
            slots,
        );
        let replacement = replacement(history.compare(&next));
        assert_eq!(replacement.redirects, []);
        assert_eq!(replacement.waiting, ["main's call to f"]);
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
