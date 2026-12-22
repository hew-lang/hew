//! The contextual words the parser reads as syntax.
//!
//! A contextual word is lexed as an ordinary identifier. The parser gives it
//! meaning only at the sites that consume it through
//! `Parser::advance_contextual_keyword`, which records the span so editors
//! promote exactly those occurrences. This table is the one list of those
//! words; `cargo xtask syntax-data` exports it to `docs/syntax-data.json`.

/// Where a contextual word is safe to colour without parsing.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ContextualPosition {
    /// Distinctive enough that colouring every spelling is acceptable to an
    /// editor with no parser.
    Anywhere,
    /// An everyday name that is syntax only at its clause position. An editor
    /// with no parser must not colour it by spelling.
    Structural,
    /// A plain value word (an overflow policy) that reads as a constant.
    Constant,
    /// A wire field qualifier, written beside the field's other attributes.
    WireField,
}

impl ContextualPosition {
    /// The key this position carries in `docs/syntax-data.json`.
    #[must_use]
    pub const fn key(self) -> &'static str {
        match self {
            Self::Anywhere => "anywhere",
            Self::Structural => "structural",
            Self::Constant => "constant",
            Self::WireField => "wire_field",
        }
    }
}

#[derive(Debug, Clone, Copy)]
pub struct ContextualWord {
    pub word: &'static str,
    pub position: ContextualPosition,
    /// Whether the word is written inside `fn[...]` as a callable qualifier.
    pub callable_qualifier: bool,
    pub description: &'static str,
}

/// Every contextual word, in alphabetical order.
pub const CONTEXTUAL_WORDS: &[ContextualWord] = &[
    ContextualWord {
        word: "always",
        callable_qualifier: false,
        position: ContextualPosition::Anywhere,
        description: "Machine eventless transition trigger (contextual before a transition source).",
    },
    ContextualWord {
        word: "backoff",
        callable_qualifier: false,
        position: ContextualPosition::Anywhere,
        description: "Supervisor and supervisor-child restart-delay clause (backoff: <std.restart.Backoff>)",
    },
    ContextualWord {
        word: "block",
        callable_qualifier: false,
        position: ContextualPosition::Constant,
        description: "Overflow policy: block sender",
    },
    ContextualWord {
        word: "capacity",
        callable_qualifier: false,
        position: ContextualPosition::Structural,
        description: "Limit the number of queued messages in a mailbox.",
    },
    ContextualWord {
        word: "children",
        callable_qualifier: false,
        position: ContextualPosition::Structural,
        description: "Supervisor children set declaration",
    },
    ContextualWord {
        word: "clone",
        callable_qualifier: true,
        position: ContextualPosition::Anywhere,
        description: "Prefix clone operator (clone <operand>) and independent-copy capability in fn[clone]; an ordinary identifier otherwise (x.clone(), fn clone(...)).",
    },
    ContextualWord {
        word: "coalesce",
        callable_qualifier: false,
        position: ContextualPosition::Anywhere,
        description: "Mailbox overflow policy",
    },
    ContextualWord {
        word: "completion",
        callable_qualifier: false,
        position: ContextualPosition::Anywhere,
        description: "Machine completion transition trigger (contextual after on).",
    },
    ContextualWord {
        word: "consume",
        callable_qualifier: false,
        position: ContextualPosition::Structural,
        description: "By-move parameter modifier in declarations (fn f(consume x: T)), callable types (fn(consume T)) and lambdas (|consume x: T| x); an ordinary identifier otherwise (fn f(consume: T), x.consume()).",
    },
    ContextualWord {
        word: "count",
        callable_qualifier: false,
        position: ContextualPosition::Structural,
        description: "Initial size of a children set (children ws: Worker { .. } count: N)",
    },
    ContextualWord {
        word: "default",
        callable_qualifier: false,
        position: ContextualPosition::Structural,
        description: "Machine fallback transition marker (contextual inside a machine body)",
    },
    ContextualWord {
        word: "drop_new",
        callable_qualifier: false,
        position: ContextualPosition::Constant,
        description: "Overflow policy: discard incoming submission and report Delivery.Discarded",
    },
    ContextualWord {
        word: "drop_old",
        callable_qualifier: false,
        position: ContextualPosition::Constant,
        description: "Overflow policy: evict oldest non-obligated queued submission and accept the new one",
    },
    ContextualWord {
        word: "emit",
        callable_qualifier: false,
        position: ContextualPosition::Anywhere,
        description: "Machine event emission marker (contextual before an event name)",
    },
    ContextualWord {
        word: "emits",
        callable_qualifier: false,
        position: ContextualPosition::Anywhere,
        description: "Machine Mealy-output manifest block header (contextual inside machine body)",
    },
    ContextualWord {
        word: "err",
        callable_qualifier: false,
        position: ContextualPosition::Structural,
        description: "Failure-only deferred cleanup: defer err { .. }; an ordinary identifier elsewhere.",
    },
    ContextualWord {
        word: "error",
        callable_qualifier: false,
        position: ContextualPosition::Structural,
        description: "Explicit error return: return error expression; an ordinary identifier elsewhere.",
    },
    ContextualWord {
        word: "events",
        callable_qualifier: false,
        position: ContextualPosition::Structural,
        description: "Machine input-event vocabulary block header (contextual inside machine body)",
    },
    ContextualWord {
        word: "expr",
        callable_qualifier: false,
        position: ContextualPosition::Structural,
        description: "Macro rule expansion category: (pattern) => expr { template }; an ordinary identifier elsewhere.",
    },
    ContextualWord {
        word: "fail",
        callable_qualifier: false,
        position: ContextualPosition::Constant,
        description: "Overflow policy: reject the send with Full",
    },
    ContextualWord {
        word: "fails",
        callable_qualifier: false,
        position: ContextualPosition::Anywhere,
        description: "Function return clause: -> Success fails Error; the call returns Result<Success, Error>.",
    },
    ContextualWord {
        word: "fallback",
        callable_qualifier: false,
        position: ContextualPosition::Anywhere,
        description: "Mailbox overflow fallback",
    },
    ContextualWord {
        word: "final",
        callable_qualifier: false,
        position: ContextualPosition::Structural,
        description: "Machine final-state declaration modifier (contextual before state).",
    },
    ContextualWord {
        word: "from",
        callable_qualifier: false,
        position: ContextualPosition::Structural,
        description: "Select-arm source clause: pattern from source => body; an ordinary identifier elsewhere.",
    },
    ContextualWord {
        word: "handle",
        callable_qualifier: false,
        position: ContextualPosition::Structural,
        description: "Expression-local Result recovery: operand handle error { block }; an ordinary identifier elsewhere.",
    },
    ContextualWord {
        word: "history",
        callable_qualifier: false,
        position: ContextualPosition::Structural,
        description: "Machine shallow-history destination modifier (contextual after the target state).",
    },
    ContextualWord {
        word: "initial",
        callable_qualifier: false,
        position: ContextualPosition::Structural,
        description: "Machine initial child declaration or constructor (contextual inside a compound or region).",
    },
    ContextualWord {
        word: "intensity",
        callable_qualifier: false,
        position: ContextualPosition::Anywhere,
        description: "Supervisor restart-budget field (intensity: N within <duration>)",
    },
    ContextualWord {
        word: "interface",
        callable_qualifier: false,
        position: ContextualPosition::Structural,
        description: "Actor service interface declaration at item position.",
    },
    ContextualWord {
        word: "items",
        callable_qualifier: false,
        position: ContextualPosition::Structural,
        description: "Macro rule expansion category: (pattern) => items { template }; an ordinary identifier elsewhere.",
    },
    ContextualWord {
        word: "mailbox",
        callable_qualifier: false,
        position: ContextualPosition::Anywhere,
        description: "Actor mailbox configuration block",
    },
    ContextualWord {
        word: "max",
        callable_qualifier: false,
        position: ContextualPosition::Structural,
        description: "Maximum number of members of a children set",
    },
    ContextualWord {
        word: "method",
        callable_qualifier: false,
        position: ContextualPosition::Structural,
        description: "Macro attribute-fragment kind: $name: method; an ordinary identifier elsewhere.",
    },
    ContextualWord {
        word: "nowait",
        callable_qualifier: true,
        position: ContextualPosition::Structural,
        description: "Non-waiting callable qualifier inside a written function type.",
    },
    ContextualWord {
        word: "once",
        callable_qualifier: true,
        position: ContextualPosition::Structural,
        description: "Consuming invocation capability inside written function type qualifiers: fn[once](...) -> T.",
    },
    ContextualWord {
        word: "overflow",
        callable_qualifier: false,
        position: ContextualPosition::Anywhere,
        description: "Mailbox overflow policy",
    },
    ContextualWord {
        word: "parallel",
        callable_qualifier: false,
        position: ContextualPosition::Anywhere,
        description: "Machine parallel-state declaration modifier (contextual before state).",
    },
    ContextualWord {
        word: "private",
        callable_qualifier: false,
        position: ContextualPosition::Structural,
        description: "Module-private record field modifier: private name: T; an ordinary identifier elsewhere.",
    },
    ContextualWord {
        word: "reenter",
        callable_qualifier: false,
        position: ContextualPosition::Anywhere,
        description: "Machine transition self-re-entry modifier (contextual after target state name)",
    },
    ContextualWord {
        word: "region",
        callable_qualifier: false,
        position: ContextualPosition::Structural,
        description: "Machine region declaration (contextual inside a parallel state).",
    },
    ContextualWord {
        word: "repeated",
        callable_qualifier: false,
        position: ContextualPosition::WireField,
        description: "Wire field qualifier",
    },
    ContextualWord {
        word: "send",
        callable_qualifier: true,
        position: ContextualPosition::Structural,
        description: "Sendable callable qualifier inside a written function type.",
    },
    ContextualWord {
        word: "since",
        callable_qualifier: false,
        position: ContextualPosition::Structural,
        description: "Wire field version modifier: since N.",
    },
    ContextualWord {
        word: "stop",
        callable_qualifier: false,
        position: ContextualPosition::Structural,
        description: "Supervisor child graceful-stop deadline clause",
    },
    ContextualWord {
        word: "suspends",
        callable_qualifier: true,
        position: ContextualPosition::Anywhere,
        description: "Suspending invocation effect inside written function type qualifiers: fn[suspends](...) -> T; an ordinary identifier elsewhere.",
    },
    ContextualWord {
        word: "unbounded",
        callable_qualifier: false,
        position: ContextualPosition::Structural,
        description: "Remove the mailbox bound in an actor declaration.",
    },
    ContextualWord {
        word: "waiters",
        callable_qualifier: false,
        position: ContextualPosition::Structural,
        description: "Limit the number of callers waiting for mailbox admission.",
    },
    ContextualWord {
        word: "wired_to",
        callable_qualifier: false,
        position: ContextualPosition::Anywhere,
        description: "Supervisor child sibling-wiring clause",
    },
    ContextualWord {
        word: "within",
        callable_qualifier: false,
        position: ContextualPosition::Anywhere,
        description: "Scope deadline (scope within duration { ... }) and supervisor intensity window separator",
    },
];
