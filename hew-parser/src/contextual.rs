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
    /// Syntax only inside `#[...]`.
    Attribute,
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
            Self::Attribute => "attribute",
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
        description: "Supervisor pool arity clause (pool ws: Worker { .. } count: N)",
    },
    ContextualWord {
        word: "default",
        callable_qualifier: false,
        position: ContextualPosition::Anywhere,
        description: "Machine fallback transition marker (contextual inside a machine body)",
    },
    ContextualWord {
        word: "drop_new",
        callable_qualifier: false,
        position: ContextualPosition::Constant,
        description: "Overflow policy: discard incoming work and return MessageLost",
    },
    ContextualWord {
        word: "drop_old",
        callable_qualifier: false,
        position: ContextualPosition::Constant,
        description: "Overflow policy: evict queued work and return MessageLost",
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
        position: ContextualPosition::Anywhere,
        description: "Explicit error return: return error expression; an ordinary identifier elsewhere.",
    },
    ContextualWord {
        word: "events",
        callable_qualifier: false,
        position: ContextualPosition::Anywhere,
        description: "Machine input-event vocabulary block header (contextual inside machine body)",
    },
    ContextualWord {
        word: "export",
        callable_qualifier: false,
        position: ContextualPosition::Attribute,
        description: "FFI export attribute",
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
        position: ContextualPosition::Anywhere,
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
        position: ContextualPosition::Anywhere,
        description: "Expression-local Result recovery: operand handle error { block }; an ordinary identifier elsewhere.",
    },
    ContextualWord {
        word: "history",
        callable_qualifier: false,
        position: ContextualPosition::Anywhere,
        description: "Machine shallow-history destination modifier (contextual after the target state).",
    },
    ContextualWord {
        word: "initial",
        callable_qualifier: false,
        position: ContextualPosition::Anywhere,
        description: "Machine initial child declaration or constructor (contextual inside a compound or region).",
    },
    ContextualWord {
        word: "intensity",
        callable_qualifier: false,
        position: ContextualPosition::Anywhere,
        description: "Supervisor restart-budget field (intensity: N within <duration>)",
    },
    ContextualWord {
        word: "json",
        callable_qualifier: false,
        position: ContextualPosition::Attribute,
        description: "Wire serialization format",
    },
    ContextualWord {
        word: "linear",
        callable_qualifier: false,
        position: ContextualPosition::Attribute,
        description: "Type-decl ownership attribute — must be consumed exactly once",
    },
    ContextualWord {
        word: "mailbox",
        callable_qualifier: false,
        position: ContextualPosition::Anywhere,
        description: "Actor mailbox configuration block",
    },
    ContextualWord {
        word: "method",
        callable_qualifier: false,
        position: ContextualPosition::Structural,
        description: "Macro attribute-fragment kind: $name: method; an ordinary identifier elsewhere.",
    },
    ContextualWord {
        word: "once",
        callable_qualifier: true,
        position: ContextualPosition::Structural,
        description: "Consuming invocation capability inside written function type qualifiers: fn[once](...) -> T.",
    },
    ContextualWord {
        word: "opaque",
        callable_qualifier: false,
        position: ContextualPosition::Attribute,
        description: "Type-decl attribute — pointer-width opaque runtime handle (empty-body struct only)",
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
        word: "pool",
        callable_qualifier: false,
        position: ContextualPosition::Anywhere,
        description: "Supervisor child-pool declaration marker (contextual inside a supervisor body)",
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
        position: ContextualPosition::Anywhere,
        description: "Machine region declaration (contextual inside a parallel state).",
    },
    ContextualWord {
        word: "repeated",
        callable_qualifier: false,
        position: ContextualPosition::WireField,
        description: "Wire field qualifier",
    },
    ContextualWord {
        word: "resource",
        callable_qualifier: false,
        position: ContextualPosition::Attribute,
        description: "Type-decl ownership attribute — move-only, non-duplicable value",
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
        position: ContextualPosition::Anywhere,
        description: "Supervisor child graceful-stop deadline clause",
    },
    ContextualWord {
        word: "suspends",
        callable_qualifier: true,
        position: ContextualPosition::Anywhere,
        description: "Suspending invocation effect inside written function type qualifiers: fn[suspends](...) -> T; an ordinary identifier elsewhere.",
    },
    ContextualWord {
        word: "wire",
        callable_qualifier: false,
        position: ContextualPosition::Attribute,
        description: "Type-decl attribute — marks a type/enum for wire (CBOR/JSON) serialization",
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
    ContextualWord {
        word: "yaml",
        callable_qualifier: false,
        position: ContextualPosition::Attribute,
        description: "Wire serialization format",
    },
];
