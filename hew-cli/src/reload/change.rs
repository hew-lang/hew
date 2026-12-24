//! Deciding whether a new version can take over a running program.

use std::collections::BTreeMap;

use hew_codegen_rs::physical::{ReloadKind, ReloadRedirect, ReloadSlot};

use super::outline::{self, Outline};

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
    /// Edits that code already running cannot pick up.
    pub(super) waiting: Vec<String>,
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
            let known = order.entry(actor_name(&slot.key)).or_default();
            for handler in handlers {
                if !known.contains(&handler.name) {
                    known.push(handler.name.clone());
                }
            }
        }
        order
    }

    pub(super) fn compare(&self, next: &Version) -> Change {
        let changed = changed_names(&self.current().outline, &next.outline);
        if changed.is_empty() {
            return Change::Nothing;
        }
        let mut reasons = Vec::new();
        let mut redirects = Vec::new();
        let mut waiting = Vec::new();
        for (index, slot) in next.slots.iter().enumerate() {
            let replacement = u32::try_from(index).unwrap_or(u32::MAX);
            let earlier = self.0.iter().enumerate().flat_map(|(generation, version)| {
                version
                    .slots
                    .iter()
                    .enumerate()
                    .filter(|(_, earlier)| earlier.key == slot.key)
                    .map(move |(row, earlier)| (generation, row, version, earlier))
            });
            for (generation, row, version, earlier) in earlier {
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
                let name = function_name(&slot.key);
                if !fits && generation + 1 == self.0.len() && main_names(version, name) {
                    push_new(&mut waiting, format!("main's call to {name}"));
                }
                if fits {
                    redirects.push(ReloadRedirect {
                        generation: u32::try_from(generation).unwrap_or(u32::MAX),
                        slot: u32::try_from(row).unwrap_or(u32::MAX),
                        replacement,
                    });
                }
            }
        }
        if !reasons.is_empty() {
            return Change::Restart(reasons);
        }
        let current = &self.current().outline;
        if current.functions.get("main") != next.outline.functions.get("main") {
            waiting.push("main".to_owned());
        }
        for (name, supervisor) in &current.supervisors {
            if next.outline.supervisors.get(name) != Some(supervisor) {
                waiting.push(name.clone());
            }
        }
        for (name, actor) in &current.actors {
            if next
                .outline
                .actors
                .get(name)
                .is_some_and(|next| next.construction != actor.construction)
            {
                waiting.push(format!("how {name} starts"));
            }
        }
        // `main` is running, and its part is listed as waiting.
        let changed: Vec<_> = changed.into_iter().filter(|name| name != "main").collect();
        if changed.is_empty() {
            return Change::Restart(vec!["main has already started".to_owned()]);
        }
        Change::Replace(Replacement {
            redirects,
            changed,
            waiting,
        })
    }
}

/// `app.page[i64]` is an instance of `page`.
fn function_name(key: &str) -> &str {
    key.split(['[', ' '])
        .next()
        .and_then(|path| path.rsplit(['.', ':']).next())
        .unwrap_or(key)
}

/// Whether `main`, which keeps running the code it started with, names
/// `function`.
fn main_names(version: &Version, function: &str) -> bool {
    version.outline.functions.get("main").is_some_and(|bodies| {
        bodies
            .iter()
            .any(|body| outline::words(body).iter().any(|word| word == function))
    })
}

fn push_new(names: &mut Vec<String>, name: String) {
    if !names.contains(&name) {
        names.push(name);
    }
}

/// `actor app.Counter<i64>` is an instance of `Counter`.
fn actor_name(key: &str) -> String {
    let path = key.trim_start_matches("actor ");
    let path = path.split(['<', '[']).next().unwrap_or(path);
    path.rsplit(['.', ':']).next().unwrap_or(path).to_owned()
}

/// Why actors of one version cannot run the next version's code.
fn actor_reasons(
    (version, slot): (&Version, &ReloadSlot),
    (next, next_slot): (&Version, &ReloadSlot),
) -> Vec<String> {
    let name = actor_name(&slot.key);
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
    let fields = |version: &Version| {
        version
            .outline
            .actors
            .get(&name)
            .map(|actor| (actor.fields.clone(), version.outline.shape(&actor.fields)))
    };
    let mut reasons = Vec::new();
    if state != next_state || fields(version) != fields(next) {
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

fn changed_names(before: &Outline, after: &Outline) -> Vec<String> {
    let mut names = Vec::new();
    for (name, function) in &after.functions {
        if before.functions.get(name) != Some(function) {
            names.push(name.clone());
        }
    }
    for (name, actor) in &after.actors {
        let Some(earlier) = before.actors.get(name) else {
            names.push(name.clone());
            continue;
        };
        let count = names.len();
        for (handler, written) in &actor.handlers {
            if !earlier
                .handlers
                .iter()
                .any(|(name, earlier)| name == handler && earlier == written)
            {
                names.push(format!("{name}.{handler}"));
            }
        }
        if count == names.len()
            && (earlier.fields != actor.fields
                || earlier.construction != actor.construction
                || earlier.handlers.len() != actor.handlers.len())
        {
            names.push(name.clone());
        }
    }
    for (name, supervisor) in &after.supervisors {
        if before.supervisors.get(name) != Some(supervisor) {
            names.push(name.clone());
        }
    }
    names.extend(before.changed_types(after));
    names.extend(
        before
            .functions
            .keys()
            .filter(|name| !after.functions.contains_key(*name))
            .chain(
                before
                    .actors
                    .keys()
                    .filter(|name| !after.actors.contains_key(*name)),
            )
            .map(|name| format!("{name} (removed)")),
    );
    names
}

#[cfg(test)]
mod tests {
    use hew_codegen_rs::physical::ReloadHandler;

    use super::*;

    fn function(key: &str, signature: &str) -> ReloadSlot {
        ReloadSlot {
            key: key.into(),
            signature: signature.into(),
            kind: ReloadKind::Function,
        }
    }

    fn actor(handlers: &[&str]) -> ReloadSlot {
        ReloadSlot {
            key: "actor app.A".into(),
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
        let slots = || vec![function("app.f", "-> i64"), function("app.g", "-> i64")];
        let mut history = History::started(version("fn f() -> i64 { 1 }", slots()));
        let mut reversed = slots();
        reversed.reverse();
        history.push(version("fn f() -> i64 { 2 }", reversed));
        let next = version("fn f() -> i64 { 3 }", vec![function("app.f", "-> i64")]);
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
        let slots = vec![function("app.f", "P Pointer")];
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
    fn an_actor_is_named_by_its_declaration() {
        assert_eq!(actor_name("actor app.Counter<i64>"), "Counter");
        assert_eq!(actor_name("actor Counter"), "Counter");
        assert_eq!(function_name("app.page[i64]"), "page");
    }
}
