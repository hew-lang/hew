//! What `hew explain` says about each keyword and contextual word.
//!
//! The words come from the lexer's and the parser's tables. The explanations
//! come from the published guides' own sections, so a keyword reads the same in
//! the terminal as online.

use hew_parser::contextual::CONTEXTUAL_WORDS;

static GUIDE: &str = include_str!("../../../../docs/hew-language-guide.md");

/// The topic guides published with the standard library reference.
static CONCURRENCY: &str = include_str!("../../../../docs/language/concurrency.hew");
static CONTROL_FLOW: &str = include_str!("../../../../docs/language/control_flow.hew");
static FUNCTIONS: &str = include_str!("../../../../docs/language/functions.hew");
static MODULES: &str = include_str!("../../../../docs/language/modules.hew");
static SUPERVISION: &str = include_str!("../../../../docs/language/supervision.hew");

/// The passage that teaches a word, named by its heading.
#[derive(Clone, Copy, Debug)]
enum Section {
    /// In the language guide.
    Guide(&'static str),
    /// In a topic guide, whose text is the module documentation of a Hew file.
    Topic(&'static str, &'static str),
    Nowhere,
}

use Section::{Guide, Nowhere, Topic};

impl Section {
    fn text(self) -> Option<String> {
        match self {
            Self::Guide(title) => section(GUIDE, title),
            Self::Topic(source, title) => {
                let prose: String = source
                    .lines()
                    .filter_map(|line| line.strip_prefix("//!"))
                    .flat_map(|line| [line.strip_prefix(' ').unwrap_or(line), "\n"])
                    .collect();
                section(&prose, title)
            }
            Self::Nowhere => None,
        }
    }
}

/// A summary for each reserved word, and the guide section that teaches it.
const RESERVED: &[(&str, &str, Section)] = &[
    (
        "actor",
        "Declares an actor: private state and the handlers that serve its mailbox.",
        Guide("Actor declaration with state fields"),
    ),
    (
        "after",
        "The timeout arm of a `select`.",
        Guide("Deadlines for calls and I/O"),
    ),
    (
        "as",
        "Converts a number to another numeric type, or renames an import.",
        Guide("Numeric conversion via `as`"),
    ),
    (
        "await",
        "Waits for a forked task and takes its result.",
        Topic(CONCURRENCY, "Structured concurrency"),
    ),
    (
        "break",
        "Leaves the nearest loop, or the loop with the given label.",
        Guide("loop + break (statement form)"),
    ),
    (
        "child",
        "Declares one supervised actor inside a `supervisor`.",
        Topic(SUPERVISION, "Supervision"),
    ),
    (
        "const",
        "Declares a compile-time constant.",
        Guide("`pub const` — module-level constants"),
    ),
    (
        "continue",
        "Starts the next iteration of the nearest loop, or of the loop with the given label.",
        Guide("break and continue in while loops"),
    ),
    (
        "defer",
        "Runs an expression or block when the enclosing scope ends.",
        Topic(CONTROL_FLOW, "Cleanup"),
    ),
    (
        "deprecated",
        "Marks a wire field that peers should stop using.",
        Guide("`#[wire]` — network-serializable schema types"),
    ),
    (
        "dyn",
        "Names a trait object type, whose methods dispatch at run time.",
        Guide("Choosing ownership for a trait object"),
    ),
    (
        "else",
        "The branch taken when an `if` condition or `let` pattern does not match.",
        Guide("if/else as an expression"),
    ),
    (
        "entry",
        "A block that runs when a machine enters a state.",
        Guide("Declaring a machine: events, states, transitions"),
    ),
    (
        "enum",
        "Declares a type with a fixed set of variants.",
        Guide("Enum with unit, tuple, and record variants"),
    ),
    (
        "event",
        "The event that triggered the current machine transition.",
        Guide("Transition bodies: `state` and `event`"),
    ),
    (
        "exit",
        "A block that runs when a machine leaves a state.",
        Guide("Declaring a machine: events, states, transitions"),
    ),
    (
        "extern",
        "Declares functions implemented outside Hew.",
        Topic(MODULES, "Foreign functions and unsafe code"),
    ),
    ("false", "The false `bool` literal.", Nowhere),
    (
        "fn",
        "Declares a function or method, and spells a function type.",
        Guide("fn declaration with params and return type"),
    ),
    (
        "for",
        "Runs a block for each item of a range, collection or iterator.",
        Guide("for x in collection"),
    ),
    (
        "fork",
        "Starts a task that runs beside the current code, inside a `scope`.",
        Topic(CONCURRENCY, "Structured concurrency"),
    ),
    (
        "gen",
        "Declares a generator, a function that yields a series of values.",
        Topic(FUNCTIONS, "Generators"),
    ),
    (
        "if",
        "Runs a branch when a condition holds; also an expression.",
        Guide("if/else as an expression"),
    ),
    (
        "impl",
        "Adds methods to a type, or implements a trait for it.",
        Guide("Trait declaration + impl + dot-call"),
    ),
    (
        "import",
        "Brings another module's public names into this file.",
        Guide("Importing your own modules"),
    ),
    (
        "in",
        "Separates the pattern from the source in a `for` loop.",
        Guide("for x in collection"),
    ),
    (
        "indirect",
        "Lets an enum contain itself by storing its payload on the heap.",
        Guide("Self-referential recursive enum (indirect)"),
    ),
    (
        "init",
        "The block that sets an actor's fields when it is spawned.",
        Guide("Fields initialized by init"),
    ),
    (
        "is",
        "Tests whether two handles name the same identity.",
        Nowhere,
    ),
    (
        "let",
        "Binds a name to a value that does not change.",
        Guide("var for mutable, let for immutable"),
    ),
    (
        "loop",
        "Repeats a block until a `break`.",
        Guide("loop + break (statement form)"),
    ),
    (
        "machine",
        "Declares a state machine: its events, states and transitions.",
        Guide("Declaring a machine: events, states, transitions"),
    ),
    (
        "macro",
        "Declares a macro that expands to Hew code.",
        Guide("Declarative macros"),
    ),
    (
        "match",
        "Chooses a branch by pattern; every case must be covered.",
        Guide("match on enum variants binding payloads"),
    ),
    (
        "move",
        "Marks a closure or lambda actor that takes what it captures.",
        Nowhere,
    ),
    (
        "mut",
        "Part of the foreign pointer type `*mut T`. Hew bindings use `var`.",
        Guide("var for mutable, let for immutable"),
    ),
    (
        "on",
        "Introduces a machine transition for an event.",
        Guide("Declaring a machine: events, states, transitions"),
    ),
    (
        "one_for_all",
        "Supervisor strategy: one crash restarts every child.",
        Topic(SUPERVISION, "Supervision"),
    ),
    (
        "one_for_one",
        "Supervisor strategy: only the crashed child restarts.",
        Topic(SUPERVISION, "Supervision"),
    ),
    (
        "optional",
        "Marks a wire field that a message may leave out.",
        Guide("`#[wire]` — network-serializable schema types"),
    ),
    (
        "package",
        "Makes an item visible throughout its own package.",
        Topic(MODULES, "Visibility"),
    ),
    (
        "permanent",
        "Child restart policy: always restart.",
        Topic(SUPERVISION, "Supervision"),
    ),
    (
        "pub",
        "Makes an item visible outside its module.",
        Topic(MODULES, "Visibility"),
    ),
    (
        "race",
        "Reserved. It has no meaning in current Hew; use `select`.",
        Guide("First completion and first success"),
    ),
    (
        "receive",
        "Declares a handler that an actor runs for each message.",
        Guide("Actor declaration with state fields"),
    ),
    (
        "reserved",
        "Keeps a removed wire field's number from being used again.",
        Guide("`#[wire]` — network-serializable schema types"),
    ),
    (
        "rest_for_one",
        "Supervisor strategy: a crash restarts that child and those declared after it.",
        Topic(SUPERVISION, "Supervision"),
    ),
    (
        "restart",
        "Sets when a supervised child restarts.",
        Topic(SUPERVISION, "Supervision"),
    ),
    (
        "return",
        "Leaves the current function with a value.",
        Guide("Unit return and bare early return"),
    ),
    (
        "scope",
        "Runs forked tasks and waits for all of them before it ends.",
        Topic(CONCURRENCY, "Structured concurrency"),
    ),
    (
        "select",
        "Waits for the first of several operations to finish.",
        Guide("First completion and first success"),
    ),
    (
        "simple_one_for_one",
        "Reserved. It has no meaning in current Hew; use a `children` set.",
        Topic(SUPERVISION, "Supervision"),
    ),
    (
        "spawn",
        "Starts an actor and returns its handle.",
        Guide("Actor declaration with state fields"),
    ),
    (
        "state",
        "Declares a machine state; in a transition body, the current state.",
        Guide("Transition bodies: `state` and `event`"),
    ),
    (
        "strategy",
        "Chooses which children a supervisor restarts after a crash.",
        Topic(SUPERVISION, "Supervision"),
    ),
    (
        "supervisor",
        "Declares an actor that starts children and restarts them after a crash.",
        Topic(SUPERVISION, "Supervision"),
    ),
    (
        "temporary",
        "Child restart policy: never restart.",
        Topic(SUPERVISION, "Supervision"),
    ),
    (
        "trait",
        "Declares methods that several types can implement.",
        Guide("Trait declaration + impl + dot-call"),
    ),
    (
        "transient",
        "Child restart policy: restart only after a failure.",
        Topic(SUPERVISION, "Supervision"),
    ),
    ("true", "The true `bool` literal.", Nowhere),
    (
        "type",
        "Declares a record type or a type alias.",
        Guide("Record declaration, construction, field access"),
    ),
    (
        "unsafe",
        "Marks code that calls foreign functions or uses raw pointers.",
        Topic(MODULES, "Foreign functions and unsafe code"),
    ),
    (
        "var",
        "Binds a name to a value that can change.",
        Guide("var for mutable, let for immutable"),
    ),
    (
        "when",
        "A guard on a machine transition.",
        Guide("Transition heads: the source is a pattern, the target is a state name"),
    ),
    (
        "where",
        "Lists the traits that a generic item's parameters must implement.",
        Guide("Multi-bound and where-clause functions"),
    ),
    (
        "while",
        "Repeats a block as long as a condition holds.",
        Guide("while loop"),
    ),
    (
        "with",
        "Reserved. It has no meaning in current Hew.",
        Nowhere,
    ),
    (
        "yield",
        "Produces the next value of a generator.",
        Topic(FUNCTIONS, "Generators"),
    ),
];

/// One word of the language.
#[derive(Clone, Copy, Debug)]
pub struct Keyword {
    pub word: &'static str,
    pub summary: &'static str,
    /// Whether the word is always a keyword, or only in some positions.
    pub reserved: bool,
    section: Section,
}

impl Keyword {
    /// The guide passage that teaches this word, heading included.
    pub fn guide(&self) -> Option<String> {
        self.section.text()
    }
}

/// Every keyword, then every word that is one only in some positions.
pub fn all() -> impl Iterator<Item = Keyword> {
    let reserved = RESERVED.iter().map(|&(word, summary, section)| Keyword {
        word,
        summary,
        reserved: true,
        section,
    });
    let contextual = CONTEXTUAL_WORDS.iter().map(|entry| Keyword {
        word: entry.word,
        summary: entry.description,
        reserved: false,
        section: Nowhere,
    });
    reserved.chain(contextual)
}

/// The part of `text` from the heading `title` to the next heading of the same
/// or a higher level.
fn section(text: &str, title: &str) -> Option<String> {
    let mut start = None;
    let mut level = 0;
    let mut offset = 0;
    let mut in_code = false;
    for line in text.split_inclusive('\n') {
        let here = offset;
        offset += line.len();
        if line.trim_start().starts_with("```") {
            in_code = !in_code;
        }
        let depth = line.bytes().take_while(|byte| *byte == b'#').count();
        if in_code || depth == 0 || !line[depth..].starts_with(' ') {
            continue;
        }
        match start {
            Some(start) if depth <= level => return Some(text[start..here].trim_end().to_string()),
            None if line[depth..].trim() == title => {
                start = Some(here);
                level = depth;
            }
            _ => {}
        }
    }
    start.map(|start| text[start..].trim_end().to_string())
}

#[cfg(test)]
mod tests {
    use super::*;
    use hew_lexer::KEYWORDS;

    #[test]
    fn every_reserved_word_is_explained_and_every_section_exists() {
        for (word, _) in KEYWORDS {
            assert!(
                RESERVED.iter().any(|(candidate, _, _)| candidate == word),
                "`{word}` has no explanation"
            );
        }
        let mut previous = "";
        for (word, summary, section) in RESERVED {
            assert!(*word > previous, "`{word}` is out of order");
            previous = word;
            assert!(
                KEYWORDS.iter().any(|(candidate, _)| candidate == word),
                "`{word}` is not a keyword"
            );
            assert!(summary.ends_with('.'), "`{word}` needs a sentence");
            assert!(
                matches!(section, Nowhere) || section.text().is_some(),
                "`{word}`: no such heading: {section:?}"
            );
        }
    }

    #[test]
    fn a_section_ends_at_the_next_heading_and_ignores_comments_in_code() {
        let text = "## A\n\none\n\n```sh\n# not a heading\n```\n\n### Deeper\n\n## B\n";
        assert_eq!(
            section(text, "A").as_deref(),
            Some("## A\n\none\n\n```sh\n# not a heading\n```\n\n### Deeper")
        );
        assert_eq!(section(text, "C"), None);
    }
}
