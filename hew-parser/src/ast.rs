//! Abstract syntax tree types for the Hew language.

use serde::{Deserialize, Serialize};

use crate::chain::{Chain, Spine};

pub use hew_lexer::{sym, Symbol, SyntaxContext};

/// Source span with byte offsets.
pub type Span = std::ops::Range<usize>;

/// A value with an associated source span.
pub type Spanned<T> = (T, Span);

/// How invocation may access an owned callable's environment.
#[derive(
    Debug, Clone, Copy, Default, PartialEq, Eq, PartialOrd, Ord, Hash, Serialize, Deserialize,
)]
pub enum CallableCallMode {
    #[default]
    Read,
    Var,
    Once,
}

/// Whether a callable parameter borrows its argument or takes ownership.
#[derive(
    Debug, Clone, Copy, Default, PartialEq, Eq, PartialOrd, Ord, Hash, Serialize, Deserialize,
)]
pub enum ParameterOwnership {
    #[default]
    Borrow,
    Consume,
}

impl ParameterOwnership {
    #[must_use]
    pub const fn from_consume(consume: bool) -> Self {
        if consume {
            Self::Consume
        } else {
            Self::Borrow
        }
    }
}

/// A callable parameter's type and ownership contract travel together.
#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord, Hash, Serialize, Deserialize)]
pub struct CallableParameter<T> {
    pub ty: T,
    pub ownership: ParameterOwnership,
}

impl<T> CallableParameter<T> {
    #[must_use]
    pub const fn borrowed(ty: T) -> Self {
        Self {
            ty,
            ownership: ParameterOwnership::Borrow,
        }
    }

    pub fn map<U>(&self, map: impl FnOnce(&T) -> U) -> CallableParameter<U> {
        CallableParameter {
            ty: map(&self.ty),
            ownership: self.ownership,
        }
    }
}

/// Callable guarantees preserved when its concrete environment is erased.
#[derive(
    Debug, Clone, Copy, Default, PartialEq, Eq, PartialOrd, Ord, Hash, Serialize, Deserialize,
)]
pub struct CallableCapabilities {
    pub call: CallableCallMode,
    /// Independent value duplication, not necessarily bitwise `Copy`.
    pub clone: bool,
    /// Invocation may suspend the caller: `fn[suspends](...) -> T`. A written
    /// callable type never suspends unless it says so; a closure literal or
    /// named function infers the effect from its body instead.
    pub suspends: bool,
}

impl CallableCapabilities {
    /// A plain function item has no captured state and can be duplicated.
    pub const FUNCTION_ITEM: Self = Self {
        call: CallableCallMode::Read,
        clone: true,
        suspends: false,
    };
}

impl std::fmt::Display for CallableCapabilities {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        if *self == Self::default() {
            return Ok(());
        }
        let mut qualifiers = Vec::new();
        match self.call {
            CallableCallMode::Read => {}
            CallableCallMode::Var => qualifiers.push("var"),
            CallableCallMode::Once => qualifiers.push("once"),
        }
        if self.clone {
            qualifiers.push("clone");
        }
        if self.suspends {
            qualifiers.push("suspends");
        }
        write!(f, "[{}]", qualifiers.join(", "))
    }
}

/// An identifier as written: its interned spelling and the hygiene context
/// that wrote it. Source identifiers carry [`SyntaxContext::ROOT`].
#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash, Serialize, Deserialize)]
pub struct Ident {
    pub name: Symbol,
    pub ctx: SyntaxContext,
}

impl Ident {
    /// A source-context identifier spelled `spelling`.
    #[must_use]
    pub fn new(spelling: &str) -> Self {
        Self::from_symbol(Symbol::intern(spelling))
    }

    /// A source-context identifier for an already interned spelling.
    #[must_use]
    pub fn from_symbol(name: Symbol) -> Self {
        Self {
            name,
            ctx: SyntaxContext::ROOT,
        }
    }
}

/// Prints the spelling, with the context only when it is not the source
/// context, so AST dumps read like source.
impl std::fmt::Debug for Ident {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        std::fmt::Debug::fmt(&self.name, f)?;
        if self.ctx != SyntaxContext::ROOT {
            write!(f, "#{:?}", self.ctx)?;
        }
        Ok(())
    }
}

impl std::fmt::Display for Ident {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        std::fmt::Display::fmt(&self.name, f)
    }
}

/// A dotted syntactic path whose segments have not yet been resolved.
///
/// The parser keeps every qualified spelling as segments; which prefix names
/// a module, a type or a variant is a resolution fact, never re-derived from a
/// joined string. Each segment keeps its own span for tooling.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct Path {
    pub segments: Vec<Spanned<Ident>>,
}

impl Path {
    /// A one-segment path.
    #[must_use]
    pub fn single(ident: Ident, span: Span) -> Self {
        Self {
            segments: vec![(ident, span)],
        }
    }

    /// A path the compiler writes rather than parses: source-context
    /// segments with empty spans.
    #[must_use]
    pub fn from_spellings(spellings: &[&str]) -> Self {
        Self {
            segments: spellings
                .iter()
                .map(|spelling| (Ident::new(spelling), 0..0))
                .collect(),
        }
    }

    /// The path spelled by an `Ident`/`FieldAccess` chain, or `None` when the
    /// expression is anything else.
    #[must_use]
    pub fn from_chain(expr: &Spanned<Expr>) -> Option<Self> {
        crate::stack::ensure_sufficient_stack(|| Self::from_chain_inner(expr))
    }

    #[must_use]
    fn from_chain_inner(expr: &Spanned<Expr>) -> Option<Self> {
        match &expr.0 {
            Expr::Ident(ident) => Some(Self::single(*ident, expr.1.clone())),
            Expr::FieldAccess { object, field } => {
                let mut path = Self::from_chain(object)?;
                path.segments.push(field.clone());
                Some(path)
            }
            _ => None,
        }
    }

    /// The final segment; `None` only for the empty path of a file import.
    #[must_use]
    pub fn last(&self) -> Option<Ident> {
        self.segments.last().map(|(ident, _)| *ident)
    }

    /// The identifier when the path has exactly one segment.
    #[must_use]
    pub fn as_single(&self) -> Option<Ident> {
        match self.segments.as_slice() {
            [(ident, _)] => Some(*ident),
            _ => None,
        }
    }
}

/// Joins the segments with `.` for diagnostics and formatting.
impl std::fmt::Display for Path {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        for (index, (segment, _)) in self.segments.iter().enumerate() {
            if index > 0 {
                f.write_str(".")?;
            }
            std::fmt::Display::fmt(segment, f)?;
        }
        Ok(())
    }
}

#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub struct ContextVariantExpr {
    pub name: Ident,
    /// The written variant name, without the leading `.`; empty when
    /// synthesized.
    #[serde(default)]
    pub name_span: Span,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub record: Option<Box<ContextVariantRecord>>,
}

#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub struct ContextVariantRecord {
    pub fields: Vec<(Ident, Spanned<Expr>)>,
    /// Written labels, in `fields` order.
    #[serde(skip)]
    pub field_labels: Vec<FieldLabel>,
    pub base: Option<Box<Spanned<Expr>>>,
}

/// The written label of one named field initializer.
///
/// The parser desugars the shorthand `name` to `name: name`, so every later
/// stage sees the explicit form; `shorthand` records the spelling for the
/// stages that care (the formatter, the shorthand diagnostic, editor rename).
/// A shorthand label shares its token with the value `Expr::Ident`, so the
/// checker publishes the label's field identity apart from the value's
/// binding (`TypeCheckOutput::shorthand_field_labels`).
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct FieldLabel {
    /// The label's source token. For a shorthand field this is also the
    /// value's span.
    pub span: Span,
    /// True when the source wrote `name` rather than `name: expr`.
    pub shorthand: bool,
}

impl FieldLabel {
    /// A label written as `name: expr`, or synthesized by a desugaring.
    #[must_use]
    pub fn explicit(span: Span) -> Self {
        Self {
            span,
            shorthand: false,
        }
    }
}

/// One item in a bracket literal: an ordinary element or a `..operand`
/// spread that splices the operand's elements at that position.
#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub enum ArrayElement {
    /// A single element value.
    Value(Spanned<Expr>),
    /// `..operand` — the operand's elements, in order, at this position.
    /// The span is the operand's, so a diagnostic points at what was spread.
    Spread(Spanned<Expr>),
}

impl ArrayElement {
    /// The element's operand expression, whichever kind it is.
    #[must_use]
    pub fn expr(&self) -> &Spanned<Expr> {
        match self {
            Self::Value(expr) | Self::Spread(expr) => expr,
        }
    }

    /// The element's operand expression, for in-place rewrites.
    pub fn expr_mut(&mut self) -> &mut Spanned<Expr> {
        match self {
            Self::Value(expr) | Self::Spread(expr) => expr,
        }
    }

    /// Whether this item splices a collection rather than contributing one value.
    #[must_use]
    pub fn is_spread(&self) -> bool {
        matches!(self, Self::Spread(_))
    }
}

// ── Program ──────────────────────────────────────────────────────────

#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub struct Program {
    pub items: Vec<Spanned<Item>>,
    pub module_doc: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub module_graph: Option<crate::module::ModuleGraph>,
    #[serde(
        default,
        skip_serializing_if = "crate::macro_syntax::ExpansionMap::is_empty"
    )]
    pub expansions: crate::macro_syntax::ExpansionMap,
}

// ── Attributes ───────────────────────────────────────────────────────

/// A single attribute argument — either positional or key-value.
#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub enum AttributeArg {
    /// Unresolved macro attribute arguments, retaining syntax contexts.
    Tokens(crate::macro_syntax::MacroCall),
    /// Positional argument, e.g. `camelCase` in `#[json(camelCase)]`.
    Positional(String),
    /// Key-value argument, e.g. `since = 1` in `#[wire(since = 1)]`.
    KeyValue { key: String, value: String },
    /// Duration argument in nanoseconds, e.g. `5s` in `#[every(5s)]`.
    Duration(i64),
}

impl AttributeArg {
    /// Get the value as a string regardless of whether it's positional or key-value.
    /// Returns `""` for duration arguments (use [`as_duration_ns`] instead).
    #[must_use]
    pub fn as_str(&self) -> &str {
        match self {
            AttributeArg::Positional(s) => s,
            AttributeArg::KeyValue { value, .. } => value,
            AttributeArg::Duration(_) | AttributeArg::Tokens(_) => "",
        }
    }

    /// If this argument is a duration literal, return the value in nanoseconds.
    #[must_use]
    pub fn as_duration_ns(&self) -> Option<i64> {
        match self {
            AttributeArg::Duration(ns) => Some(*ns),
            _ => None,
        }
    }
}

/// An attribute annotation like `#[test]` or `#[should_panic]`.
#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub struct Attribute {
    /// Attribute name, e.g. `"test"`, `"ignore"`, `"should_panic"`.
    pub name: String,
    /// Optional parenthesised arguments, e.g. `#[json(camelCase)]` or `#[wire(since = 1)]`.
    pub args: Vec<AttributeArg>,
    /// Source span of the attribute (from `#` through `]`).
    pub span: Span,
}

// ── Items (top-level declarations) ───────────────────────────────────

#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub enum Item {
    Macro(crate::macro_syntax::MacroDecl),
    MacroCall(crate::macro_syntax::MacroCall),
    Import(ImportDecl),
    Const(ConstDecl),
    TypeDecl(TypeDecl),
    TypeAlias(TypeAliasDecl),
    Trait(TraitDecl),
    Impl(ImplDecl),
    Function(FnDecl),
    ExternBlock(ExternBlock),
    Actor(ActorDecl),
    Supervisor(SupervisorDecl),
    Machine(MachineDecl),
    Record(RecordDecl),
}

// ── Expressions ──────────────────────────────────────────────────────

/// A part of an interpolated (f-string / template literal) string.
#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub enum StringPart {
    /// Literal text segment.
    Literal(String),
    /// Expression to be evaluated and converted to string.
    Expr(Spanned<Expr>),
    /// Expression requesting explicit structural/debug rendering (`{expr:?}`).
    StructuralExpr(Spanned<Expr>),
}

/// A function call argument — either positional or named (`name: expr`).
#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub enum CallArg {
    /// A positional argument: just an expression.
    Positional(Spanned<Expr>),
    /// A named argument: `name: expr`, with the label's own source span.
    Named {
        name: Spanned<Ident>,
        value: Spanned<Expr>,
    },
}

impl CallArg {
    /// Extract the expression and span, ignoring whether it's named or positional.
    #[must_use]
    pub fn expr(&self) -> &Spanned<Expr> {
        match self {
            CallArg::Positional(e) => e,
            CallArg::Named { value, .. } => value,
        }
    }

    /// Extract the expression and span mutably, ignoring whether it's named or positional.
    pub fn expr_mut(&mut self) -> &mut Spanned<Expr> {
        match self {
            CallArg::Positional(e) => e,
            CallArg::Named { value, .. } => value,
        }
    }

    /// The label of a named argument, at the span it was written.
    #[must_use]
    pub fn label(&self) -> Option<&Spanned<Ident>> {
        match self {
            CallArg::Positional(_) => None,
            CallArg::Named { name, .. } => Some(name),
        }
    }

    /// Get the name if this is a named argument.
    #[must_use]
    pub fn name(&self) -> Option<Ident> {
        self.label().map(|(name, _)| *name)
    }
}

#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub enum Expr {
    /// A left-associative run of binary operators at one precedence level:
    /// `first op1 right1 op2 right2 …` evaluates as
    /// `((first op1 right1) op2 right2) …`. A plain `a + b` is one step.
    /// Range operators are never chained.
    Binary {
        first: Box<Spanned<Expr>>,
        steps: Vec<BinaryStep>,
    },
    Unary {
        op: UnaryOp,
        operand: Box<Spanned<Expr>>,
    },
    /// Explicit duplication prefix: `clone <operand>`.
    ///
    /// The canonical surface for producing an independent owned copy of a
    /// value. `clone` is a contextual prefix, not a reserved word — it is
    /// still usable as a method name (`x.clone()`) and a free/impl function
    /// name (`fn clone(s: string) -> string`). The parser only reads it as
    /// this prefix when it sits in operator position immediately followed by
    /// an operand token (see `token_begins_clone_operand`).
    ///
    /// The operand is read non-consumingly; the result is an owned value that
    /// drops normally. The checker resolves cloneability via the same method
    /// resolution that backs `<operand>.clone()`, and HIR lowering reuses the
    /// `.clone()` lowering path, so `clone x` and `x.clone()` share one
    /// substrate. Types without a clone path fail closed with the existing
    /// clone diagnostic rather than silently aliasing.
    Clone(Box<Spanned<Expr>>),
    Literal(Literal),
    Ident(Ident),
    MacroInvocation {
        name: Ident,
        args: Vec<Spanned<Expr>>,
    },
    MacroCall(Box<crate::macro_syntax::MacroCall>),
    /// Expected-type contextual variant spelling, `.Variant`.
    ///
    /// This is deliberately not represented as a bare identifier: the
    /// checker must be able to distinguish contextual lookup from lexical
    /// lookup.
    ContextVariant(ContextVariantExpr),
    /// Direct generic application attached to a path/member segment.
    GenericApplySuffix {
        target: Chain<Spanned<Expr>>,
        type_args: Vec<Spanned<TypeExpr>>,
    },
    /// Record initializer attached to a non-string path form such as a
    /// qualified associated path.
    RecordInitSuffix {
        target: Chain<Spanned<Expr>>,
        fields: Vec<(Ident, Spanned<Expr>)>,
        base: Option<Box<Spanned<Expr>>>,
    },
    /// Fully-qualified associated item, `<T as module.Trait>.Item`.
    QualifiedAssoc(Box<QualifiedAssocExpr>),
    Tuple(Vec<Spanned<Expr>>),
    Array(Vec<ArrayElement>),
    ArrayRepeat {
        value: Box<Spanned<Expr>>,
        count: Box<Spanned<Expr>>,
    },
    MapLiteral {
        entries: Vec<(Spanned<Expr>, Spanned<Expr>)>,
    },
    Block(Block),
    If {
        condition: Box<Spanned<Expr>>,
        then_block: Box<Spanned<Expr>>,
        else_block: Option<Box<Spanned<Expr>>>,
    },
    IfLet {
        conditions: Vec<ConditionItem>,
        body: Block,
        /// The `else` arm, if written. Like `If::else_block` this is an
        /// expression, so `if let` chains with `else if` and `else if let`
        /// exactly as `if` does; a plain `else { .. }` arrives as
        /// [`Expr::Block`].
        else_body: Option<Box<Spanned<Expr>>>,
    },
    Match {
        scrutinee: Box<Spanned<Expr>>,
        arms: Vec<MatchArm>,
    },
    Lambda {
        is_move: bool,
        type_params: Option<Vec<TypeParam>>,
        params: Vec<LambdaParam>,
        return_type: Option<Spanned<TypeExpr>>,
        body: Box<Spanned<Expr>>,
    },
    Spawn {
        target: Box<Spanned<Expr>>,
        /// Explicit type arguments: `spawn Foo<T> { .. }`.
        ///
        /// Empty when the user writes `spawn Foo { .. }` without a type-argument
        /// list. Generic actors require a non-empty list; the checker emits
        /// `MissingActorTypeArgs` when a generic actor is spawned without them.
        #[serde(default, skip_serializing_if = "Vec::is_empty")]
        type_args: Vec<Spanned<TypeExpr>>,
        args: Vec<(Ident, Spanned<Expr>)>,
        /// Written argument labels, in `args` order.
        #[serde(skip)]
        arg_labels: Vec<FieldLabel>,
    },
    SpawnLambdaActor {
        is_move: bool,
        params: Vec<LambdaParam>,
        return_type: Option<Spanned<TypeExpr>>,
        body: Box<Spanned<Expr>>,
    },
    /// A smaller lexical lifetime boundary for child tasks: `scope { ... }`.
    Scope {
        body: Block,
    },
    /// Start a child and produce its handle: `fork work(input)`.
    ForkChild {
        expr: Box<Spanned<Expr>>,
    },
    /// Start a child whose result is the block's result: `fork { ... }`.
    ForkBlock {
        body: Block,
    },
    /// A value-producing lexical child scope: `scope within duration { ... }`.
    ScopeDeadline {
        duration: Box<Spanned<Expr>>,
        body: Block,
    },
    InterpolatedString(Vec<StringPart>),
    Call {
        function: Chain<Spanned<Expr>>,
        type_args: Option<Vec<Spanned<TypeExpr>>>,
        args: Vec<CallArg>,
        is_tail_call: bool,
    },
    MethodCall {
        receiver: Chain<Spanned<Expr>>,
        method: Spanned<Ident>,
        args: Vec<CallArg>,
    },
    StructInit {
        path: Path,
        fields: Vec<(Ident, Spanned<Expr>)>,
        /// Written labels, in `fields` order.
        #[serde(skip)]
        field_labels: Vec<FieldLabel>,
        /// Explicit type arguments supplied at the struct literal site,
        /// e.g. `Wrapper<String> { value: "hello" }`.
        /// Absent when the user omits them and inference fills the gap.
        #[serde(default, skip_serializing_if = "Option::is_none")]
        type_args: Option<Vec<Spanned<TypeExpr>>>,
        /// Functional-update base expression: `R { x: 5, ..base }`.
        /// When `Some`, the base is required to have the same record type as
        /// the literal; unspecified fields are filled from the base value.
        #[serde(default, skip_serializing_if = "Option::is_none")]
        base: Option<Box<Spanned<Expr>>>,
    },
    Select {
        arms: Vec<SelectArm>,
        timeout: Option<Box<TimeoutClause>>,
    },
    /// First completed child result, published after all losing children drain.
    Race(Vec<Spanned<Expr>>),
    UnsafeBlock(Box<Block>),
    Yield(Option<Box<Spanned<Expr>>>),
    /// `return [expr]` in expression position — a divergent (`!`-typed) early
    /// exit usable anywhere an expression is expected (match arms, `let`
    /// initialisers, `&&`/`||` operands, `if`-as-expression branches), not just
    /// at statement position. The operand is the value returned from the
    /// enclosing function; `None` means `return` with no value (unit return).
    ///
    /// Mirrors `Stmt::Return`'s value-or-`None` shape but with no trailing `;`:
    /// in expression position the operand ends where the surrounding expression
    /// ends (before a `,`/`}`/`)`/`;` or any token that cannot begin an
    /// expression). The checker synthesizes `Ty::Never`; HIR lowers it to
    /// `HirExprKind::Return` (sibling of `HirExprKind::Break`).
    Return(Option<Box<Spanned<Expr>>>),
    /// Explicit failure return from the current `fails` function.
    ReturnError(Box<Spanned<Expr>>),
    FieldAccess {
        object: Chain<Spanned<Expr>>,
        field: Spanned<Ident>,
    },
    Index {
        object: Chain<Spanned<Expr>>,
        index: Box<Spanned<Expr>>,
    },
    Cast {
        expr: Chain<Spanned<Expr>>,
        ty: Spanned<TypeExpr>,
    },
    PostfixTry(Chain<Spanned<Expr>>),
    /// `receiver?.body`. A run `a?.b?.c` nests to the right: the body of each
    /// link is the next optional chain, so both edges can be as deep as the
    /// source is long.
    OptionalChain {
        receiver: Chain<Spanned<Expr>>,
        body: Chain<Spanned<Expr>>,
    },
    ChainValue,
    /// Evaluate the right operand only when the left Option is absent.
    Coalesce {
        left: Chain<Spanned<Expr>>,
        /// `a ?? b ?? c` is `a ?? (b ?? c)`: a run nests through `right`.
        /// Both operands are chain edges, like an optional chain's.
        right: Chain<Spanned<Expr>>,
    },
    /// Recover one Result expression. The error binder exists only in the
    /// ordinary lexical handler block, not in the operand or continuation;
    /// `None` is the wildcard `_`, which binds nothing.
    Handle {
        operand: Box<Spanned<Expr>>,
        error: Spanned<Option<Ident>>,
        body: Box<Spanned<Expr>>,
    },
    Range {
        start: Option<Box<Spanned<Expr>>>,
        end: Option<Box<Spanned<Expr>>>,
        inclusive: bool,
    },
    Await(Box<Spanned<Expr>>),

    /// Regex literal, e.g. `re"pattern"`.
    RegexLiteral(String),

    /// Byte string literal, e.g. `b"hello"`.
    ByteStringLiteral(Vec<u8>),
    /// Byte array literal, e.g. `bytes [0x48, 0x65]`.
    ByteArrayLiteral(Vec<u8>),

    /// Identity comparison: `lhs is rhs`.
    ///
    /// Parsed at equality precedence (same as `==`/`!=`). The checker (slice D-2)
    /// enforces that both operands carry identity (machines, actors, heap-backed
    /// collections, user named types) and rejects scalars, `String`, and records.
    /// Parser admits any expression on either side.
    Is {
        lhs: Box<Spanned<Expr>>,
        rhs: Box<Spanned<Expr>>,
    },

    /// `emit EventName { field: expr, ... }` — fire a machine event from a
    /// transition body, `entry`, or `exit` block. Legality (must appear inside
    /// a machine context) is checked at HIR lowering, not parsing.
    MachineEmit {
        event_name: Ident,
        fields: Vec<(Ident, Spanned<Expr>)>,
        /// Written labels, in `fields` order.
        #[serde(skip)]
        field_labels: Vec<FieldLabel>,
    },

    /// Lazy generator block expression: `gen { yield ...; }`.
    ///
    /// The checker infers its yield and return types; lowering carries the
    /// body and its captures into the generator representation.
    GenBlock {
        body: Block,
    },
}

impl Spine for Spanned<Expr> {
    fn detach(&mut self) -> Option<Chain<Self>> {
        match &mut self.0 {
            Expr::Call { function: edge, .. }
            | Expr::MethodCall { receiver: edge, .. }
            | Expr::FieldAccess { object: edge, .. }
            | Expr::Index { object: edge, .. }
            | Expr::Cast { expr: edge, .. }
            | Expr::PostfixTry(edge)
            | Expr::GenericApplySuffix { target: edge, .. }
            | Expr::RecordInitSuffix { target: edge, .. } => edge.take(),
            Expr::OptionalChain {
                receiver: left,
                body: right,
            }
            | Expr::Coalesce { left, right } => right.take().or_else(|| left.take()),
            _ => None,
        }
    }
}

/// One operand of an `if` / `while` pattern condition (§12.5).
///
/// A `let` operand binds its pattern for the operands to its right and for the
/// then block; nothing it binds is visible in the `else` arm. An expression
/// operand is an ordinary boolean test. Operands are joined with `&&`,
/// evaluated left to right, and stop at the first that fails. `||` cannot join
/// a `let` operand.
#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub enum ConditionItem {
    Let {
        pattern: Spanned<Pattern>,
        expr: Spanned<Expr>,
    },
    Expr(Spanned<Expr>),
}

impl ConditionItem {
    /// Source span of the whole operand.
    #[must_use]
    pub fn span(&self) -> Span {
        match self {
            Self::Let { pattern, expr } => pattern.1.start..expr.1.end,
            Self::Expr(expr) => expr.1.clone(),
        }
    }

    /// The operand's expression: a `let` operand's scrutinee, or the boolean
    /// test itself.
    #[must_use]
    pub fn expr(&self) -> &Spanned<Expr> {
        match self {
            Self::Let { expr, .. } | Self::Expr(expr) => expr,
        }
    }
}

/// Every expression evaluated by a condition, in evaluation order. Walkers that
/// only care about the expressions (`break` scanning, capture analysis, init
/// tracking) use this instead of destructuring each operand.
pub fn condition_exprs(conditions: &[ConditionItem]) -> impl Iterator<Item = &Spanned<Expr>> {
    conditions.iter().map(ConditionItem::expr)
}

/// Mutable twin of [`condition_exprs`], for the passes that rewrite expressions
/// in place (tail-call marking).
pub fn condition_exprs_mut(
    conditions: &mut [ConditionItem],
) -> impl Iterator<Item = &mut Spanned<Expr>> {
    conditions.iter_mut().map(|item| match item {
        ConditionItem::Let { expr, .. } | ConditionItem::Expr(expr) => expr,
    })
}

// ── Statements ───────────────────────────────────────────────────────

#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub enum Stmt {
    Let {
        pattern: Spanned<Pattern>,
        ty: Option<Spanned<TypeExpr>>,
        value: Option<Spanned<Expr>>,
        /// `let Pat = expr else { <diverging block> };` — the let-else
        /// fallback. `None` for an ordinary `let`. When `Some`, a refutable
        /// pattern is admitted: the Ok-path binders escape into the enclosing
        /// scope and the else block runs (and must diverge) on a failed match.
        /// The block is carried structurally through the checker because the
        /// divergence obligation is enforced in the type checker — it cannot be
        /// desugared away in the parser.
        else_block: Option<Block>,
    },
    Var {
        name: Ident,
        /// The written binding name, separate from the whole statement span.
        #[serde(skip)]
        name_span: Span,
        ty: Option<Spanned<TypeExpr>>,
        value: Option<Spanned<Expr>>,
    },
    Assign {
        target: Spanned<Expr>,
        op: Option<CompoundAssignOp>,
        value: Spanned<Expr>,
    },
    If {
        condition: Spanned<Expr>,
        then_block: Block,
        else_block: Option<ElseBlock>,
    },
    IfLet {
        conditions: Vec<ConditionItem>,
        body: Block,
        /// The `else` arm, if written. Like `If::else_block` this is an
        /// expression, so `if let` chains with `else if` and `else if let`
        /// exactly as `if` does; a plain `else { .. }` arrives as
        /// [`Expr::Block`].
        else_body: Option<Box<Spanned<Expr>>>,
    },
    Match {
        scrutinee: Spanned<Expr>,
        arms: Vec<MatchArm>,
    },
    Loop {
        label: Option<Ident>,
        body: Block,
    },
    For {
        label: Option<Ident>,
        pattern: Spanned<Pattern>,
        iterable: Spanned<Expr>,
        body: Block,
    },
    While {
        label: Option<Ident>,
        /// Written keyword and condition extent, including grouping punctuation.
        /// Absent for synthetic or deserialized syntax.
        #[serde(skip)]
        header_span: Option<Span>,
        condition: Spanned<Expr>,
        body: Block,
    },
    WhileLet {
        label: Option<Ident>,
        conditions: Vec<ConditionItem>,
        body: Block,
    },
    Break {
        label: Option<Ident>,
    },
    Continue {
        label: Option<Ident>,
    },
    Return(Option<Spanned<Expr>>),
    Defer {
        body: Box<Spanned<Expr>>,
        failure_only: bool,
    },
    Expression(Spanned<Expr>),
}

// ── Type expressions ─────────────────────────────────────────────────

#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub enum TypeExpr {
    /// A function return clause `T fails E`, represented semantically by Result.
    Fallible {
        success: Box<Spanned<TypeExpr>>,
        error: Box<Spanned<TypeExpr>>,
    },
    Named {
        path: Path,
        type_args: Option<Vec<Spanned<TypeExpr>>>,
    },
    /// Fully-qualified associated type, `<T as module.Trait>.Item`.
    QualifiedAssocPath(Box<QualifiedAssocPath>),
    Result {
        ok: Box<Spanned<TypeExpr>>,
        err: Box<Spanned<TypeExpr>>,
    },
    Option(Box<Spanned<TypeExpr>>),
    Tuple(Vec<Spanned<TypeExpr>>),
    Array {
        element: Box<Spanned<TypeExpr>>,
        size: u64,
    },
    Slice(Box<Spanned<TypeExpr>>),
    Function {
        capabilities: CallableCapabilities,
        #[serde(default, skip_serializing_if = "Option::is_none")]
        type_params: Option<Vec<TypeParam>>,
        params: Vec<CallableParameter<Spanned<TypeExpr>>>,
        return_type: Box<Spanned<TypeExpr>>,
    },
    /// An anonymous actor's handle type, `actor(M) -> R`, mirroring `fn(M) -> R`.
    /// Several parameters describe one tuple message, as an anonymous actor's
    /// body takes one message per turn.
    ActorFn {
        params: Vec<Spanned<TypeExpr>>,
        return_type: Box<Spanned<TypeExpr>>,
    },
    Pointer {
        is_mutable: bool,
        pointee: Box<Spanned<TypeExpr>>,
    },
    /// Immutable non-owning foreign boundary view: `&T`.
    ///
    /// This syntax is admitted only within an `extern` function signature.
    /// It remains distinct from a raw pointer and carries no ownership.
    Borrow(Box<Spanned<TypeExpr>>),
    TraitObject(Vec<TraitBound>),
    Infer,
}

#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub struct QualifiedAssocPath {
    pub base: Box<Spanned<TypeExpr>>,
    pub trait_path: Path,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub trait_args: Option<Vec<Spanned<TypeExpr>>>,
    pub members: Vec<Ident>,
}

pub type QualifiedAssocExpr = QualifiedAssocPath;

impl QualifiedAssocPath {
    pub fn type_exprs(&self) -> impl Iterator<Item = &Spanned<TypeExpr>> {
        std::iter::once(self.base.as_ref()).chain(self.trait_args.iter().flatten())
    }

    #[must_use]
    pub fn render_with(&self, render_type: impl Fn(&TypeExpr) -> String) -> String {
        let args = self.trait_args.as_ref().map_or_else(String::new, |args| {
            let args = args
                .iter()
                .map(|(ty, _)| render_type(ty))
                .collect::<Vec<_>>();
            format!("<{}>", args.join(", "))
        });
        let members = self
            .members
            .iter()
            .map(ToString::to_string)
            .collect::<Vec<_>>();
        format!(
            "<{} as {}{args}>.{}",
            render_type(&self.base.0),
            self.trait_path,
            members.join(".")
        )
    }
}

// ── Patterns ─────────────────────────────────────────────────────────

#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub enum Pattern {
    Wildcard,
    Literal(Literal),
    Identifier(Ident),
    /// A nominal pattern: `Some(x)`, `Point { x, .. }`, `ma.Shape.Circle(r)`.
    /// A one-segment path always carries a payload; a bare name is
    /// [`Pattern::Identifier`].
    NominalPath {
        path: Path,
        payload: Option<NominalPatternPayload>,
    },
    /// Expected-type contextual variant spelling, `.Variant`.
    ContextVariant(ContextVariantPattern),
    /// Shorthand record destructure: `{ a, b }` with no type name.
    ///
    /// The checker infers the record type from the expected/scrutinee type and
    /// delegates to the same field-binding path as a record `NominalPath`.  Only
    /// valid in `let` positions against an irrefutable (product) type.
    RecordShorthand {
        fields: Vec<PatternField>,
        rest: Option<Span>,
    },
    Tuple(Vec<Spanned<Pattern>>),
    /// An integer or character range, `1..=5`, `'a'..='z'` or `0..10`. Both
    /// bounds are literals; the exclusive form leaves out `end`.
    Range {
        start: Spanned<Literal>,
        end: Spanned<Literal>,
        inclusive: bool,
    },
    /// Two or more alternatives in source order, `a | b | c`. A flat list, so
    /// a long alternation is one level of nesting rather than one per `|`.
    Or(Vec<Spanned<Pattern>>),
    /// A regex literal pattern in a match arm: `re"^Bearer\s+(.+)$"`.
    ///
    /// `pattern` is the normalised regex string (delimiter escapes decoded,
    /// regex backslashes preserved verbatim — see `normalize_regex_literal`).
    /// Named groups retain their source occurrences for lexical binding and editor navigation.
    Regex {
        pattern: String,
        captures: Vec<RegexCapture>,
    },
}

#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub struct RegexCapture {
    pub name: Ident,
    pub span: Span,
    /// Engine group index, including intervening unnamed groups. Group zero is the match.
    pub index: u32,
    /// Every matching path through the written pattern participates in this group.
    pub required: bool,
}

#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub enum NominalPatternPayload {
    Tuple(Vec<Spanned<Pattern>>),
    Record {
        fields: Vec<PatternField>,
        rest: Option<Span>,
    },
}

#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub struct ContextVariantPattern {
    pub name: Ident,
    /// The written variant name, without the leading `.`; empty when
    /// synthesized.
    #[serde(default)]
    pub name_span: Span,
    pub payload: Option<NominalPatternPayload>,
}

// ── Supporting types ─────────────────────────────────────────────────

#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub struct Block {
    pub stmts: Vec<Spanned<Stmt>>,
    pub trailing_expr: Option<Box<Spanned<Expr>>>,
}

/// One step of an [`Expr::Binary`] chain.
#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub struct BinaryStep {
    pub op: BinaryOp,
    pub right: Spanned<Expr>,
    /// The span of the value this step produces: from the chain's first
    /// operand through this step's right operand. Side tables keyed by the
    /// span of an intermediate result use it.
    pub span: Span,
}

impl Expr {
    /// The operands of a binary chain, in evaluation order.
    pub fn binary_operands<'a>(
        first: &'a Spanned<Expr>,
        steps: &'a [BinaryStep],
    ) -> impl Iterator<Item = &'a Spanned<Expr>> {
        std::iter::once(first).chain(steps.iter().map(|step| &step.right))
    }

    /// The operands of a binary chain, mutably, in evaluation order.
    pub fn binary_operands_mut<'a>(
        first: &'a mut Spanned<Expr>,
        steps: &'a mut [BinaryStep],
    ) -> impl Iterator<Item = &'a mut Spanned<Expr>> {
        std::iter::once(first).chain(steps.iter_mut().map(|step| &mut step.right))
    }

    /// `(left, op, right)` when this is a one-step binary expression.
    #[must_use]
    pub fn as_binary_pair(&self) -> Option<(&Spanned<Expr>, BinaryOp, &Spanned<Expr>)> {
        match self {
            Expr::Binary { first, steps } => match steps.as_slice() {
                [step] => Some((first, step.op, &step.right)),
                _ => None,
            },
            _ => None,
        }
    }

    /// The last step of a binary chain as `(left span, op, right)`, where the
    /// left span is that of the prefix the last operator applies to.
    #[must_use]
    pub fn binary_last(&self) -> Option<(&Span, BinaryOp, &Spanned<Expr>)> {
        match self {
            Expr::Binary { first, steps } => {
                let (last, init) = steps.split_last()?;
                let left = init.last().map_or(&first.1, |step| &step.span);
                Some((left, last.op, &last.right))
            }
            _ => None,
        }
    }

    /// A one-step binary expression.
    #[must_use]
    pub fn binary(left: Spanned<Expr>, op: BinaryOp, right: Spanned<Expr>, span: Span) -> Expr {
        Expr::Binary {
            first: Box::new(left),
            steps: vec![BinaryStep { op, right, span }],
        }
    }

    /// The operator of the last step of a binary chain: the operator that
    /// produces the chain's value.
    #[must_use]
    pub fn binary_last_op(&self) -> Option<BinaryOp> {
        match self {
            Expr::Binary { steps, .. } => steps.last().map(|step| step.op),
            _ => None,
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize)]
pub enum BinaryOp {
    Add,
    Subtract,
    Multiply,
    Divide,
    Modulo,
    Equal,
    NotEqual,
    Less,
    LessEqual,
    Greater,
    GreaterEqual,
    And,
    Or,
    BitAnd,
    BitOr,
    BitXor,
    Shl,
    Shr,
    Range,
    RangeInclusive,
    /// Two's-complement wrapping add. Parser sugar for `&+`. Lowers to
    /// `Instr::IntAdd` (plain add, no overflow trap). Integer operands only;
    /// string concat and duration arithmetic are not allowed.
    WrappingAdd,
    /// Two's-complement wrapping subtract. Parser sugar for `&-`. Lowers to
    /// `Instr::IntSub` (plain sub, no overflow trap).
    WrappingSub,
    /// Two's-complement wrapping multiply. Parser sugar for `&*`. Lowers to
    /// `Instr::IntMul` (plain mul, no overflow trap).
    WrappingMul,
}

impl std::fmt::Display for BinaryOp {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::Add => write!(f, "+"),
            Self::Subtract => write!(f, "-"),
            Self::Multiply => write!(f, "*"),
            Self::Divide => write!(f, "/"),
            Self::Modulo => write!(f, "%"),
            Self::Equal => write!(f, "=="),
            Self::NotEqual => write!(f, "!="),
            Self::Less => write!(f, "<"),
            Self::LessEqual => write!(f, "<="),
            Self::Greater => write!(f, ">"),
            Self::GreaterEqual => write!(f, ">="),
            Self::And => write!(f, "&&"),
            Self::Or => write!(f, "||"),
            Self::BitAnd => write!(f, "&"),
            Self::BitOr => write!(f, "|"),
            Self::BitXor => write!(f, "^"),
            Self::Shl => write!(f, "<<"),
            Self::Shr => write!(f, ">>"),
            Self::Range => write!(f, ".."),
            Self::RangeInclusive => write!(f, "..="),
            Self::WrappingAdd => write!(f, "&+"),
            Self::WrappingSub => write!(f, "&-"),
            Self::WrappingMul => write!(f, "&*"),
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize)]
pub enum UnaryOp {
    Not,
    Negate,
    BitNot,
    /// Raw pointer dereference (`*expr`).
    ///
    /// The parser recognizes this only far enough to reject it
    /// deterministically in the type checker. Outside
    /// `unsafe { ... }` the diagnostic is `UnsafeOperationRequiresBlock`;
    /// inside `unsafe { ... }` the operation is rejected as "not lowered"
    /// before HIR. No HIR/MIR/codegen path is reached.
    RawDeref,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize)]
pub enum CompoundAssignOp {
    Add,
    Subtract,
    Multiply,
    Divide,
    Modulo,
    BitAnd,
    BitOr,
    BitXor,
    Shl,
    Shr,
}

impl CompoundAssignOp {
    /// The binary operator `x op= v` applies: it stores `x op v` in `x`.
    #[must_use]
    pub fn binary(self) -> BinaryOp {
        match self {
            Self::Add => BinaryOp::Add,
            Self::Subtract => BinaryOp::Subtract,
            Self::Multiply => BinaryOp::Multiply,
            Self::Divide => BinaryOp::Divide,
            Self::Modulo => BinaryOp::Modulo,
            Self::BitAnd => BinaryOp::BitAnd,
            Self::BitOr => BinaryOp::BitOr,
            Self::BitXor => BinaryOp::BitXor,
            Self::Shl => BinaryOp::Shl,
            Self::Shr => BinaryOp::Shr,
        }
    }
}

/// Radix of an integer literal for faithful round-trip formatting.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize)]
pub enum IntRadix {
    Decimal,
    Hex,
    Octal,
    Binary,
}

#[derive(Debug, Clone, PartialEq)]
pub enum Literal {
    Integer {
        /// Exact mathematical value of the literal. `i128` is an evaluation
        /// carrier, not a Hew source type: it contains every value of every
        /// Hew integer type, including `i64::MIN` and `u64::MAX`. The checker
        /// owns range admission against the contextual type.
        value: i128,
        radix: IntRadix,
    },
    Float(f64),
    String(String),
    Bool(bool),
    Char(char),
    /// Duration literal in nanoseconds (e.g. `100ns` → 100, `5s` → `5_000_000_000`).
    Duration(i64),
}

// Custom Serialize/Deserialize for Literal so that Integer { value, radix }
// serializes as just the value on the wire; radix is presentation metadata used
// only by the Rust-side formatter. Integer payloads are decimal strings for
// every integer literal (D421): the `hew-wasm` `parse_source` JSON is read by
// JavaScript, which cannot represent `u64::MAX` exactly as a number. One
// schema, no number-or-string threshold for consumers to guess at.
impl serde::Serialize for Literal {
    fn serialize<S: serde::Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
        #[derive(serde::Serialize)]
        enum LiteralWire<'a> {
            Integer(String),
            Float(f64),
            String(&'a str),
            Bool(bool),
            Char(char),
            Duration(i64),
        }
        match self {
            Literal::Integer { value, .. } => LiteralWire::Integer(value.to_string()),
            Literal::Float(v) => LiteralWire::Float(*v),
            Literal::String(s) => LiteralWire::String(s),
            Literal::Bool(b) => LiteralWire::Bool(*b),
            Literal::Char(c) => LiteralWire::Char(*c),
            Literal::Duration(d) => LiteralWire::Duration(*d),
        }
        .serialize(serializer)
    }
}

impl<'de> serde::Deserialize<'de> for Literal {
    fn deserialize<D: serde::Deserializer<'de>>(deserializer: D) -> Result<Self, D::Error> {
        #[derive(serde::Deserialize)]
        enum LiteralWire {
            Integer(String),
            Float(f64),
            String(String),
            Bool(bool),
            Char(char),
            Duration(i64),
        }
        let wire = LiteralWire::deserialize(deserializer)?;
        Ok(match wire {
            LiteralWire::Integer(v) => Literal::Integer {
                value: v.parse::<i128>().map_err(serde::de::Error::custom)?,
                radix: IntRadix::Decimal,
            },
            LiteralWire::Float(v) => Literal::Float(v),
            LiteralWire::String(s) => Literal::String(s),
            LiteralWire::Bool(b) => Literal::Bool(b),
            LiteralWire::Char(c) => Literal::Char(c),
            LiteralWire::Duration(d) => Literal::Duration(d),
        })
    }
}

#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub struct MatchArm {
    /// Site for a comma needed before appending another arm; absent when the
    /// authored body already has a separator or closes with a brace.
    #[serde(skip)]
    pub append_separator: Option<usize>,
    pub pattern: Spanned<Pattern>,
    pub guard: Option<Spanned<Expr>>,
    pub body: Spanned<Expr>,
}

#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub struct SelectArm {
    pub binding: Spanned<Pattern>,
    pub source: Spanned<Expr>,
    pub body: Spanned<Expr>,
}

#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub struct TimeoutClause {
    pub duration: Box<Spanned<Expr>>,
    pub body: Box<Spanned<Expr>>,
}

#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub struct LambdaParam {
    pub name: Ident,
    /// Omitted ownership is inferred from the expected callable signature.
    pub ownership: Option<ParameterOwnership>,
    pub ty: Option<Spanned<TypeExpr>>,
    /// Span of the parameter name.
    pub name_span: Span,
}

#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub struct PatternField {
    pub name: Ident,
    /// Source token of the field label and shorthand binding.
    #[serde(skip)]
    pub name_span: Span,
    pub pattern: Option<Spanned<Pattern>>,
}

#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub struct ElseBlock {
    pub is_if: bool,
    pub if_stmt: Option<Box<Spanned<Stmt>>>,
    pub block: Option<Block>,
}

#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub struct Param {
    /// Evaluated in the declaring scope, separately for every omitted argument.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub default: Option<Spanned<Expr>>,
    /// Declaration-owned helper introduced by normalization.
    #[serde(skip)]
    pub default_provider: Option<(Ident, Vec<Spanned<TypeExpr>>, bool)>,
    pub name: Ident,
    /// Source span of the parameter name, including an implicit `self`.
    #[serde(skip)]
    pub name_span: Span,
    pub ty: Spanned<TypeExpr>,
    pub is_mutable: bool,
    /// `true` when this value parameter was declared with the `consume`
    /// modifier (`fn sink(consume c: Conn)`), pinning by-move ownership: the
    /// caller's binding is consumed at the call site and the callee owns the
    /// value (auto-dropped at callee scope-exit unless moved out). Only
    /// meaningful for affine `#[resource]`/`#[linear]`-typed params; `CoW` value
    /// types are unaffected. The modifier is the explicit override of the
    /// inferred borrow/consume disposition — MANDATORY where the body is not
    /// visible to inference (extern fns, trait method signatures,
    /// cross-module `pub` fns), optional elsewhere.
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    pub is_consume: bool,
    /// `true` when this parameter is the method receiver, written with the
    /// `self` token (`self`, `var self` or `consume self`). The parser is the
    /// only authority: a first parameter typed `Self` without the token is an
    /// ordinary parameter of an associated function.
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    pub is_receiver: bool,
}

#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub struct TypeParam {
    pub name: Ident,
    /// Where the name is written; empty for a synthesized parameter.
    #[serde(default)]
    pub span: Span,
    pub bounds: Vec<TraitBound>,
}

/// Const-parameter element type. Phase 0 (R269=A) admits `usize` only;
/// other widths are deferred to a follow-on widening change.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize)]
pub enum ConstParamTy {
    /// `const N: usize` — the only width supported in Phase 0.
    Usize,
}

/// Const-generic parameter on a machine declaration:
/// `machine M<const N: usize>` or `machine M<const N: usize = 16>`.
///
/// Default values are evaluated by the constexpr sub-engine
/// (`hew-types/src/check/const_eval.rs`) at parse-time and stored
/// here as a resolved `u64`. R270=A permits defaults.
///
/// Const parameters live alongside `TypeParam`s on `MachineDecl`; this
/// is purely additive — existing `type_params` consumers see no change.
#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub struct ConstParam {
    pub name: Ident,
    pub ty: ConstParamTy,
    /// Optional `= 16` default. `None` when the parameter has no default.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub default: Option<u64>,
}

#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub struct AssocTypeBinding {
    pub name: Ident,
    pub ty: Spanned<TypeExpr>,
}

#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub struct TraitBound {
    pub path: Path,
    pub type_args: Option<Vec<Spanned<TypeExpr>>>,
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub assoc_type_bindings: Vec<AssocTypeBinding>,
}

#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub struct WhereClause {
    pub predicates: Vec<WherePredicate>,
}

#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub struct WherePredicate {
    pub ty: Spanned<TypeExpr>,
    pub bounds: Vec<TraitBound>,
}

// ── Visibility ───────────────────────────────────────────────────────

/// Item visibility level.
///
/// Three tiers (D18 — standalone keyword design):
/// - `fn foo()`          → `Private`  (no keyword; module-private)
/// - `package fn foo()`  → `Package`  (visible within the package)
/// - `pub fn foo()`      → `Pub`      (globally public)
///
/// Enforcement of `Package` vs `Pub` is deferred to a future edition; both
/// currently resolve identically at all call sites that inspect `is_pub()`.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize, Default)]
pub enum Visibility {
    /// Not visible outside the defining module.
    #[default]
    Private,
    /// Fully public.
    Pub,
    /// Visible within the same package.
    Package,
}

impl Visibility {
    /// Returns `true` when the item has any public visibility (`pub` or `package`).
    ///
    /// `Package` and `Pub` are treated identically here — enforcement of the
    /// package boundary is deferred to a future edition.  Code written with
    /// `package` visibility today will keep compiling after the restriction is
    /// applied, because callers within the package are unaffected.
    #[must_use]
    pub fn is_pub(self) -> bool {
        self != Self::Private
    }
}

// ── Item-level types ─────────────────────────────────────────────────

/// Compiler-owned provenance of an ordinary normalized declaration.
/// Source syntax and serialized ASTs cannot request generated semantics.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub enum DeclarationOrigin {
    #[default]
    Authored,
    /// An ordinary helper whose body is the declaration's default expression.
    DefaultArgument {
        body_start: usize,
        body_end: usize,
    },
    MachineState,
    /// Event union owned by a machine's declaration occurrence.
    MachineEventType {
        machine_start: usize,
        machine_end: usize,
        machine_ordinal: usize,
    },
    MachineStep,
    MachineReport,
    MachineCompanion,
}

#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub struct FnDecl {
    #[serde(skip)]
    pub origin: DeclarationOrigin,
    pub attributes: Vec<Attribute>,
    pub is_generator: bool,
    #[serde(default)]
    pub visibility: Visibility,
    pub name: Ident,
    pub type_params: Option<Vec<TypeParam>>,
    pub params: Vec<Param>,
    pub return_type: Option<Spanned<TypeExpr>>,
    pub where_clause: Option<WhereClause>,
    pub body: Block,
    pub doc_comment: Option<String>,
    /// Byte span covering the function-name token, populated by the parser.
    /// Used by the debug-info pipeline to emit the correct `DW_AT_decl_line`
    /// for impl methods instead of inheriting the enclosing impl-block span.
    #[serde(default)]
    pub decl_span: Span,
    /// Byte span from the `fn` keyword through the byte after the closing `}`.
    #[serde(default)]
    pub fn_span: Span,
    /// Intrinsic key from `#[intrinsic("name")]`, if present.
    ///
    /// When `Some`, this function is a compiler-intrinsic declaration: the body
    /// is a stub (empty block or semicolon) and the named intrinsic key is the
    /// dispatch authority used by HIR/MIR/codegen. The checker validates the key
    /// against the known intrinsic catalog at registration time so the stdlib
    /// intrinsic surface remains typed, opt-in, and fail-closed.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub intrinsic: Option<String>,
    /// `true` when this method declares a `consume self` receiver — the
    /// terminal single-consume surface (`fn build(consume self) -> T`, a
    /// `#[linear]` type's consuming method). The receiver is moved into the call
    /// and a later use of the binding surfaces `UseAfterMove`; the checker
    /// registers the method into its consume-receiver set so the move-checker
    /// marks the receiver consumed. Only meaningful on inherent-impl methods.
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    pub consumes_self: bool,
}

#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub struct ImportDecl {
    pub path: Path,
    pub spec: Option<ImportSpec>,
    /// Whether a brace selection ended with a comma.
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    pub selection_trailing_comma: bool,
    /// Whole-module alias from `import path.to.mod as alias;`. Legal only for
    /// the whole-module form (`spec` is `None`); aliasing a brace selection
    /// (`import m.{ A } as f`) is a parse error. When
    /// present, `alias` is the qualifier a bare reference reaches the module's
    /// names through (`alias.Thing`), replacing the last path segment.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub module_alias: Option<Ident>,
    pub file_path: Option<String>,
    /// Resolved items from the imported file (populated by `resolve_file_imports`).
    /// Used by the type checker to register user module items under the module namespace.
    /// Shared imports retain the same immutable module body rather than cloning
    /// their transitive dependency graph into a tree at every import edge.
    #[serde(skip)]
    pub resolved_items: Option<std::sync::Arc<Vec<Spanned<Item>>>>,
    /// Per-item source path for `resolved_items` (same length/order when present).
    #[serde(skip)]
    pub resolved_item_source_paths: Vec<std::path::PathBuf>,
    /// Source file paths for the resolved module (populated by `resolve_file_imports`).
    /// Multiple paths indicate a directory module with peer files.
    #[serde(skip)]
    pub resolved_source_paths: Vec<std::path::PathBuf>,
}

impl ImportDecl {
    /// The local qualifier for a module-path import or an aliased file.
    #[must_use]
    pub fn module_binding(&self) -> Option<Ident> {
        self.module_alias.or_else(|| self.path.last())
    }

    /// Whether this is a quoted file import that binds the file's public
    /// items unqualified (`import "lib.hew";`). An aliased file import
    /// (`import "lib.hew" as lib;`) binds only the module, like a whole-module
    /// path import.
    #[must_use]
    pub fn publishes_file_items(&self) -> bool {
        self.file_path.is_some() && self.module_alias.is_none()
    }
}

#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub struct ImportName {
    pub name: Ident,
    pub alias: Option<Ident>,
}

#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub enum ImportSpec {
    Names(Vec<ImportName>),
}

impl ImportName {
    /// A plain `self` in a selection names the module, not an exported item.
    #[must_use]
    pub fn is_module_marker(&self) -> bool {
        self.alias.is_none() && self.name.name.as_str() == "self"
    }
}

impl ImportSpec {
    /// Whether the selection makes its module qualifier explicit.
    #[must_use]
    pub fn has_module_marker(&self) -> bool {
        let Self::Names(names) = self;
        names.iter().any(ImportName::is_module_marker)
    }

    /// Selected declarations only. The module qualifier has its own binding.
    pub fn items(&self) -> impl Iterator<Item = &ImportName> {
        let Self::Names(names) = self;
        names.iter().filter(|name| !name.is_module_marker())
    }
}

#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub struct ConstDecl {
    #[serde(default)]
    pub visibility: Visibility,
    pub name: Ident,
    pub ty: Spanned<TypeExpr>,
    pub value: Spanned<Expr>,
    pub doc_comment: Option<String>,
}

/// Ownership discipline marker placed on a type via `#[resource]` or `#[linear]`.
///
/// - `Resource`: type holds an external resource; the runtime implicitly calls
///   `fn close(consume self) -> Result<(), E>` on scope exit.
/// - `Linear`: single-owner type with no implicit drop; every consuming method
///   declared on the type exhausts it; all live bindings must be consumed on
///   every exit path.
/// - `None`: ordinary type — no ownership discipline enforced.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default, Serialize, Deserialize)]
pub enum ResourceMarker {
    #[default]
    None,
    Resource,
    Linear,
}

#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub struct TypeDecl {
    #[serde(skip)]
    pub origin: DeclarationOrigin,
    #[serde(default)]
    pub visibility: Visibility,
    pub kind: TypeDeclKind,
    pub name: Ident,
    pub type_params: Option<Vec<TypeParam>>,
    pub where_clause: Option<WhereClause>,
    pub body: Vec<TypeBodyItem>,
    pub doc_comment: Option<String>,
    /// Wire protocol metadata — present when the type has `#[wire]` attribute.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub wire: Option<WireMetadata>,
    /// When true, this enum is heap-allocated behind a pointer, enabling recursive types.
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    pub is_indirect: bool,
    /// Ownership discipline marker from `#[resource]` or `#[linear]`.
    #[serde(default, skip_serializing_if = "ResourceMarker::is_none")]
    pub resource_marker: ResourceMarker,
    /// When true, this type is an opaque pointer-width runtime handle
    /// (`#[opaque]`): empty body, surface-inaccessible (no field access, no
    /// direct construction), lowers to LLVM `ptr`, ABI-round-trips runtime
    /// `*mut T`. Orthogonal to `resource_marker` (representation vs ownership).
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    pub is_opaque: bool,
    /// C-compatible field layout explicitly requested by `#[repr(C)]`.
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    pub repr_c: bool,
    /// Lang-item key from `#[lang_item("key")]`, if present.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub lang_item: Option<String>,
    /// Text-key case from `#[serial(case = "..")]`, applied to every field
    /// and variant name that has no explicit key.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub serial_case: Option<NamingCase>,
}

impl ResourceMarker {
    /// Returns `true` when the marker is `None` (used for serde skip).
    #[must_use]
    pub fn is_none(&self) -> bool {
        *self == Self::None
    }
}

#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub struct TypeAliasDecl {
    #[serde(default)]
    pub visibility: Visibility,
    pub name: Ident,
    pub type_params: Option<Vec<TypeParam>>,
    pub ty: Spanned<TypeExpr>,
    pub doc_comment: Option<String>,
}

/// A `record` named-field declaration.
///
/// Records are pure data carriers: they hold named, typed fields and support
/// generic type parameters and where-clauses. Methods belong in `impl` blocks;
/// variants belong to enum declarations.
#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub struct RecordDecl {
    #[serde(default)]
    pub visibility: Visibility,
    pub name: Ident,
    pub type_params: Option<Vec<TypeParam>>,
    pub where_clause: Option<WhereClause>,
    pub kind: RecordKind,
    pub doc_comment: Option<String>,
    pub span: Span,
}

/// The body of a `record` declaration.
///
/// - `Named` form: `record Point { x: int, y: int }` — at least one field required.
/// - `Tuple` form: `record Pair(int, int);` — at least one positional field required;
///   terminates with `;` like a type alias.
#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub enum RecordKind {
    Named(Vec<RecordField>),
    Tuple(Vec<Spanned<TypeExpr>>),
}

/// A single field in a named-form `record` body.
#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub struct RecordField {
    pub name: Ident,
    pub ty: Spanned<TypeExpr>,
    pub doc_comment: Option<String>,
    #[serde(skip)]
    pub span: Span,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize)]
pub enum TypeDeclKind {
    Struct,
    Enum,
}

/// Wire protocol metadata attached to a type or machine via `#[wire]`.
#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub struct WireMetadata {
    pub field_meta: Vec<WireFieldMeta>,
    /// `reserved @N, @M;` clauses in source order.
    pub reserved: Vec<WireReserved>,
    /// Schema version from `#[wire(version = N)]`.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub version: Option<u32>,
    /// Minimum version that can decode this schema, from `#[wire(min_version = N)]`.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub min_version: Option<u32>,
}

/// One `reserved @N, @M;` clause of a wire type body. The span places the
/// clause among the fields so the formatter reprints it where it was written.
#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub struct WireReserved {
    pub numbers: Vec<u32>,
    #[serde(default)]
    pub span: Span,
}

/// Per-field wire protocol metadata (auto-assigned or explicit field numbers, modifiers).
#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
#[expect(
    clippy::struct_excessive_bools,
    reason = "wire field modifiers and authored spelling are independent flags"
)]
pub struct WireFieldMeta {
    pub field_name: String,
    pub field_number: u32,
    /// Whether the source explicitly wrote this field number.
    #[serde(default)]
    pub field_number_explicit: bool,
    pub is_optional: bool,
    pub is_deprecated: bool,
    pub is_repeated: bool,
    /// Schema version that introduced this field, from `since N` modifier.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub since: Option<u32>,
}

#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub enum TypeBodyItem {
    Field {
        /// Exact source occurrence of the contextual module-private modifier.
        #[serde(default, skip_serializing_if = "Option::is_none")]
        private_span: Option<Span>,
        name: Ident,
        ty: Spanned<TypeExpr>,
        #[serde(default, skip_serializing_if = "Vec::is_empty")]
        attributes: Vec<Attribute>,
        #[serde(default)]
        doc_comment: Option<String>,
        /// Source byte range of this field (after any doc comments), used by
        /// the formatter to flush inline comments before each field.
        /// Set to `0..0` for synthetically constructed fields (e.g., wire
        /// decls) that have no source position.
        #[serde(skip)]
        span: Span,
    },
    Variant(VariantDecl),
}

#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub struct VariantDecl {
    /// Internal fields initialized by compiler-authored constructor plans.
    #[serde(skip)]
    pub implicit_fields: Vec<ImplicitVariantField>,
    pub name: Ident,
    pub kind: VariantKind,
    /// The stable `@N` tag of a `#[wire]` enum variant.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub tag: Option<u32>,
    /// Whether the source explicitly wrote this tag, rather than inferring it.
    #[serde(default)]
    pub tag_explicit: bool,
    #[serde(default)]
    pub doc_comment: Option<String>,
    /// Source byte range of this variant (after any doc comments), used by
    /// the formatter to flush inline comments before each variant.
    /// Set to `0..0` for synthetically constructed variants.
    #[serde(skip)]
    pub span: Span,
}

/// An internal physical payload slot whose omitted value is checker-authored.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ImplicitVariantField {
    pub field_index: usize,
    pub initialization: ImplicitVariantFieldInitialization,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ImplicitVariantFieldInitialization {
    EmptyOption,
}

#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub enum VariantKind {
    Unit,
    Tuple(Vec<Spanned<TypeExpr>>),
    Struct(Vec<(Ident, Spanned<TypeExpr>)>),
}

#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub struct TraitDecl {
    #[serde(default)]
    pub visibility: Visibility,
    pub name: Ident,
    pub type_params: Option<Vec<TypeParam>>,
    pub super_traits: Option<Vec<TraitBound>>,
    pub items: Vec<TraitItem>,
    pub doc_comment: Option<String>,
    /// Lang-item key from `#[lang_item("key")]`, if present.
    ///
    /// Tags this trait as a compiler-recognised "lang item" — e.g.
    /// `#[lang_item("display")]` marks the trait the f-string lowering
    /// pass dispatches through. The checker populates a side registry
    /// (`(key → trait name)`) from these tags; HIR lowering looks up
    /// the trait/method names through the registry instead of hardcoding
    /// the literal `"Display"` / `"fmt"` symbols.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub lang_item: Option<String>,
}

#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub enum TraitItem {
    Method(TraitMethod),
    AssociatedType {
        name: Ident,
        bounds: Vec<TraitBound>,
        default: Option<Spanned<TypeExpr>>,
        #[serde(default)]
        span: Span,
    },
}

#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub struct TraitMethod {
    /// Source attributes attached to the method declaration.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub attributes: Vec<Attribute>,
    pub name: Ident,
    pub type_params: Option<Vec<TypeParam>>,
    pub params: Vec<Param>,
    pub return_type: Option<Spanned<TypeExpr>>,
    pub where_clause: Option<WhereClause>,
    pub body: Option<Block>,
    /// Byte span from the `fn` keyword through the byte after the closing `}` or `;`.
    #[serde(default)]
    pub span: Span,
    #[serde(default)]
    pub doc_comment: Option<String>,
    /// Lang-item key from `#[lang_item("key")]`, if present.
    ///
    /// Tags this method as a compiler-recognised "lang item" — e.g.
    /// `#[lang_item("display_fmt")]` marks the method the f-string
    /// lowering pass dispatches through.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub lang_item: Option<String>,
    /// Whether the declaration takes ownership of its receiver.
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    pub consumes_self: bool,
    /// `fn[suspends] name(..)`: a call through this method may suspend the
    /// caller. A trait method declaration is a written boundary (A421): an
    /// unmarked method never suspends, so an implementation whose body
    /// suspends cannot fill it behind `dyn`.
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    pub suspends: bool,
}

#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub struct ImplDecl {
    pub type_params: Option<Vec<TypeParam>>,
    pub trait_bound: Option<TraitBound>,
    pub target_type: Spanned<TypeExpr>,
    pub where_clause: Option<WhereClause>,
    #[serde(default)]
    pub type_aliases: Vec<ImplTypeAlias>,
    pub methods: Vec<FnDecl>,
    #[serde(default)]
    pub doc_comment: Option<String>,
}

#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub struct ImplTypeAlias {
    pub name: Ident,
    pub ty: Spanned<TypeExpr>,
    /// Byte span from the `type` keyword through the `;`.
    #[serde(default)]
    pub span: Span,
}

/// A field's `#[serial(..)]` options, as the parser validated them.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct SerialField {
    /// `key = ".."`: the field's text key in every text format.
    pub key: Option<String>,
    /// `skip`: never encoded; decodes as `None`.
    pub skip: bool,
}

impl SerialField {
    #[must_use]
    pub fn of(attributes: &[Attribute]) -> Self {
        let mut options = Self::default();
        for attr in attributes.iter().filter(|attr| attr.name == "serial") {
            for arg in &attr.args {
                match arg {
                    AttributeArg::KeyValue { key, value } if key == "key" => {
                        options.key = Some(value.clone());
                    }
                    AttributeArg::Positional(word) if word == "skip" => options.skip = true,
                    _ => {}
                }
            }
        }
        options
    }
}

/// Naming case for the text keys of a type's fields and variants.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize)]
pub enum NamingCase {
    CamelCase,
    PascalCase,
    SnakeCase,
    ScreamingSnake,
    KebabCase,
}

impl NamingCase {
    pub const ALL: [Self; 5] = [
        Self::CamelCase,
        Self::PascalCase,
        Self::SnakeCase,
        Self::ScreamingSnake,
        Self::KebabCase,
    ];

    /// Parse the canonical spelling in `#[serial(case = "..")]`.
    #[must_use]
    pub fn parse(s: &str) -> Option<Self> {
        Self::ALL.into_iter().find(|case| case.as_str() == s)
    }

    /// Parse a retired `#[json(..)]`/`#[yaml(..)]` argument, short aliases
    /// included, so the refused attribute still names a case.
    #[must_use]
    pub fn parse_legacy(s: &str) -> Option<Self> {
        Self::parse(s).or(match s {
            "camel" => Some(Self::CamelCase),
            "pascal" => Some(Self::PascalCase),
            "snake" => Some(Self::SnakeCase),
            "screaming_snake" => Some(Self::ScreamingSnake),
            "kebab" => Some(Self::KebabCase),
            _ => None,
        })
    }

    /// Canonical attribute string for this naming case.
    #[must_use]
    pub fn as_str(self) -> &'static str {
        match self {
            Self::CamelCase => "camelCase",
            Self::PascalCase => "PascalCase",
            Self::SnakeCase => "snake_case",
            Self::ScreamingSnake => "SCREAMING_SNAKE",
            Self::KebabCase => "kebab-case",
        }
    }
}

#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub struct ExternBlock {
    pub abi: String,
    pub functions: Vec<ExternFnDecl>,
}

#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub struct ExternFnDecl {
    /// Outer attributes attached to this extern fn declaration, e.g.
    /// `#[extern_symbol("hew_vec_push_{T}")]`. The parser captures the raw
    /// attribute payload; semantic validation of the template grammar and
    /// downstream `FnSig` / MIR ingest live in later compiler stages.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub attributes: Vec<Attribute>,
    pub name: Ident,
    pub params: Vec<Param>,
    pub return_type: Option<Spanned<TypeExpr>>,
    pub is_variadic: bool,
    /// Source byte range covering this declaration. Spans from the `fn`
    /// keyword (after any doc-comment trivia) through the position
    /// immediately after the trailing `;`. The formatter uses this to
    /// flush inline comments around each extern fn. Defaults to `0..0`
    /// for synthetic decls (e.g. wire enrichment, test fixtures).
    #[serde(skip)]
    pub span: Span,
}

impl ExternFnDecl {
    /// `#[offload]`: a call parks its task and runs on the blocking pool.
    #[must_use]
    pub fn is_offload(&self) -> bool {
        self.attributes.iter().any(|attr| attr.name == "offload")
    }
}

#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
#[expect(
    clippy::struct_excessive_bools,
    reason = "the declaration keyword and actor attributes preserve separate source choices"
)]
pub struct ActorDecl {
    /// An interface declares receive signatures without actor state or bodies.
    #[serde(default)]
    pub is_interface: bool,
    /// Declared wire owner of an interface, independent of its import location.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub wire_owner: Option<String>,
    #[serde(default)]
    pub visibility: Visibility,
    pub name: Ident,
    /// Optional generic type parameters declared as `actor Name<T, U> { ... }`
    /// or `actor Name<T: Trait> { ... }`.
    ///
    /// Matches the `MachineDecl` shape; bound enforcement is handled by the
    /// type-checker via `enforce_actor_instantiation_bounds`. Where-clause
    /// syntax on actors is deferred (actors have no matching `where_clause`
    /// field today); inline bounds suffice for v0.5.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub type_params: Vec<TypeParam>,
    pub super_traits: Option<Vec<TraitBound>>,
    pub init: Option<ActorInit>,
    pub fields: Vec<FieldDecl>,
    pub receive_fns: Vec<ReceiveFnDecl>,
    pub methods: Vec<FnDecl>,
    pub mailbox_capacity: Option<u32>,
    pub overflow_policy: Option<OverflowPolicy>,
    /// Byte span of the `mailbox` clause, when the actor declares one.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub mailbox_span: Option<Span>,
    pub is_isolated: bool,
    /// Reject transitive ambient acquisition inside this actor.
    #[serde(default)]
    pub is_confined: bool,
    /// `#[background]`: the actor's turns, waits and timers are not work, and
    /// it is terminated when the program is done.
    #[serde(default)]
    pub is_background: bool,
    pub doc_comment: Option<String>,
    /// Owned managed-payload budget in bytes from `#[max_heap(N)]`.
    ///
    /// `None` = no `#[max_heap]` annotation (unbounded). `Some(N)` = a budget
    /// of `N` bytes; `Some(0)` admits no managed payload.
    ///
    /// Parse-time byte conversion: bare integer = bytes; `N kb` = N × 1024;
    /// `N mb` = N × 1024²; `N b` = N. `gb` and larger are rejected in v0.5.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub max_heap_bytes: Option<u64>,
}

/// Mailbox overflow policy.
#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub enum OverflowPolicy {
    DropNew,
    DropOld,
    Block,
    Fail,
    Coalesce {
        key_field: Ident,
        fallback: Option<OverflowFallback>,
    },
}

/// Fallback policy for coalesce when no matching key is found.
#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub enum OverflowFallback {
    DropNew,
    DropOld,
    Block,
    Fail,
}

#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub struct ActorInit {
    pub params: Vec<Param>,
    pub body: Block,
    /// Byte span from the `init` keyword through the closing `}`.
    #[serde(default)]
    pub span: Span,
}

#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub struct FieldDecl {
    pub name: Ident,
    /// The name token's span.
    #[serde(skip)]
    pub name_span: Span,
    pub ty: Spanned<TypeExpr>,
    /// `true` when declared with `var` (mutable actor field); `false` for `let`.
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    pub is_mutable: bool,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub default: Option<Spanned<Expr>>,
    #[serde(default)]
    pub doc_comment: Option<String>,
    /// Byte span from the field's first token through its separator.
    #[serde(default)]
    pub span: Span,
}

#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub struct ReceiveFnDecl {
    pub is_generator: bool,
    pub name: Ident,
    pub type_params: Option<Vec<TypeParam>>,
    pub params: Vec<Param>,
    pub return_type: Option<Spanned<TypeExpr>>,
    pub where_clause: Option<WhereClause>,
    pub body: Block,
    pub span: Span,
    /// Attributes such as `#[every(5s)]` for periodic scheduling.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub attributes: Vec<Attribute>,
    #[serde(default)]
    pub doc_comment: Option<String>,
}

#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub struct SupervisorDecl {
    #[serde(default)]
    pub visibility: Visibility,
    pub name: Ident,
    #[serde(default)]
    pub type_params: Vec<TypeParam>,
    /// Construction-time config parameters, written `supervisor App(config: T)`.
    /// In scope throughout the body (the child init-arg exprs reference them, so
    /// a child's init value can derive from runtime config). Empty when the
    /// declaration omits the `(...)` clause. Mirrors the actor `init(params)` /
    /// `spawn Actor { args }` shape — the dynamic-data source for the v0.6
    /// init-closure restart model.
    #[serde(default)]
    pub params: Vec<Param>,
    pub strategy: Option<SupervisorStrategy>,
    /// Restart-budget contract, written `intensity: N within <duration>`.
    /// Fuses the legacy `max_restarts:` + `window:` fields into one typed
    /// field so a budget can never be half-specified. `None` when the
    /// declaration omits the clause — runtime defaults apply at codegen.
    pub intensity: Option<Intensity>,
    /// An ordinary `std.restart.Backoff` value, evaluated once at construction.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub backoff: Option<Spanned<Expr>>,
    pub children: Vec<ChildSpec>,
    #[serde(default)]
    pub methods: Vec<FnDecl>,
}

/// A supervisor restart-budget contract: at most `restarts` restarts are
/// permitted inside the rolling `window`.  Written `intensity: N within <D>`.
#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub struct Intensity {
    /// Maximum number of restarts permitted inside the window.
    pub restarts: i64,
    /// Window duration, retained as the raw `Token::Duration` source string
    /// (e.g. `"60s"`, `"5m"`).  Duration unit interpretation stays in codegen
    /// so the lexer remains the single source of truth for duration units.
    pub window: String,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize)]
pub enum SupervisorStrategy {
    OneForOne,
    OneForAll,
    RestForOne,
    /// Dynamic pool strategy: children spawned and terminated at runtime.
    /// Use with `pool name: Type` declarations.
    SimpleOneForOne,
}

#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub struct ChildSpec {
    pub name: Ident,
    pub actor_type: Path,
    #[serde(default)]
    pub type_args: Vec<Spanned<TypeExpr>>,
    /// Keyed init values for this child's actor, e.g. `child w: Worker { id: 7 }`.
    /// Mirrors `Spawn.args` at the AST level: each entry is `(key, expr)`.
    pub args: Vec<(Ident, Spanned<Expr>)>,
    /// Written key labels, in `args` order.
    #[serde(skip)]
    pub arg_labels: Vec<FieldLabel>,
    #[serde(default)]
    pub restart: Option<RestartPolicy>,
    /// Declarative sibling wiring: init-param name → sibling child name, in
    /// source order. Populated by `wired_to: { key: sibling, ... }` clauses.
    /// The checker validates that each key matches a sibling name and the ref
    /// type is compatible.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub wired_to: Option<Vec<(String, String)>>,
    /// The suffix clauses in the order written. Clauses are order-independent,
    /// so this is layout only: the formatter reprints them in this order.
    #[serde(skip)]
    pub clause_order: Vec<ChildClause>,
    /// True when declared with `pool name: Type` instead of `child name: Type`.
    /// Indicates a dynamic pool (`simple_one_for_one` strategy child).
    #[serde(default)]
    pub is_pool: bool,
    /// Per-child bound on its stop hook, written `stop: <duration>` or
    /// `stop: none`. Without the clause the hook may take as long as it needs,
    /// as with `stop: none`.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub stop: Option<StopBound>,
    /// Per-child restart delay, written `backoff: <std.restart.Backoff>`.
    /// Replaces the supervisor's `backoff:` for this child; `None` inherits it.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub backoff: Option<Spanned<Expr>>,
    /// Pool arity, written as the per-child clause `count: <expr>` after the
    /// key braces (`pool ws: Worker { value: 7 } count: 2;`). Arity
    /// lives in the child's clause namespace, never among the keys,
    /// so an actor that declares a field named `count` pools like any other.
    /// Required on a `pool` child (`hew-types` reports
    /// `E_SUPERVISOR_POOL_COUNT_MISSING` when it is absent) and refused by the
    /// parser on a `child` declaration.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub count: Option<Spanned<Expr>>,
    /// Byte span of the whole child declaration, from the `child`/`pool`
    /// keyword through the clause's terminating `;`/`,`. HIR lowering mints a
    /// real `SiteId` registered against this span so MIR diagnostics that have
    /// no specific argument expression to point at (a missing required field)
    /// still carry a caret at the child declaration rather than a sentinel.
    #[serde(default)]
    pub span: Span,
}

/// A supervised child's `stop:` bound.
#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub enum StopBound {
    /// `stop: <duration>`: a stop still running when the bound passes is
    /// terminated.
    Within(Spanned<Expr>),
    /// `stop: none`: the stop hook may take as long as it needs. The word is
    /// contextual and kept as the identifier it is: where `none` names a
    /// binding or constant in scope, such as a supervisor parameter, that
    /// value is the bound, as with `Within`.
    Unbounded(Spanned<Expr>),
}

impl StopBound {
    /// The clause's expression: the duration, or the word `none`.
    #[must_use]
    pub fn expr(&self) -> &Spanned<Expr> {
        match self {
            Self::Within(expr) | Self::Unbounded(expr) => expr,
        }
    }

    /// The clause's expression, mutably.
    pub fn expr_mut(&mut self) -> &mut Spanned<Expr> {
        match self {
            Self::Within(expr) | Self::Unbounded(expr) => expr,
        }
    }
}

/// One supervisor-child suffix clause, recorded for layout.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ChildClause {
    Count,
    Restart,
    Backoff,
    Stop,
    WiredTo,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize)]
pub enum RestartPolicy {
    Permanent,
    Transient,
    Temporary,
}

// ── Machine declarations ─────────────────────────────────────────────

#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub struct MachineDecl {
    #[serde(default)]
    pub visibility: Visibility,
    /// Schema metadata inherited by the machine's generated wire declarations.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub wire: Option<WireMetadata>,
    pub name: Ident,
    /// Context of the implicit `state` and `event` bindings inside the body.
    pub body_context: SyntaxContext,
    /// Optional generic type parameters declared as `machine Name<T, U> { ... }`
    /// or `machine Name<T: Trait> { ... }`.
    ///
    /// Trait bounds are parsed and stored verbatim. Bound enforcement is
    /// handled by downstream passes (type-checker / HIR); the parser only
    /// accepts the syntax. Variance markers, defaults, and
    /// machine-over-machine generics are not yet supported (see
    /// `docs/specs/HEW-SPEC-2026.md` §3.11.8).
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub type_params: Vec<TypeParam>,
    /// Const-generic parameters declared on the machine, e.g.
    /// `machine M<const N: usize>` or `machine M<T, const N: usize = 16>`.
    ///
    /// Stored in a separate vector from `type_params` (purely additive —
    /// no existing `type_params` consumer needs to change) and admits
    /// `usize` only in Phase 0 (R269=A). Per the source-position
    /// convention enforced by `parse_machine_generic_params`, all type
    /// parameters appear before any const parameters in `<...>`.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub const_params: Vec<ConstParam>,
    /// Optional `where T: Trait, U: Trait + Trait, …` clause appearing
    /// between the `<…>` type-parameter list and the opening `{` of the
    /// machine body. Inline bounds on `type_params` and where-clause
    /// predicates are stored separately so downstream lowering can
    /// preserve per-entry provenance (inline vs where-clause source
    /// span); the type checker folds both forms into a single
    /// per-machine bound table consulted at instantiation sites.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub where_clause: Option<WhereClause>,
    pub states: Vec<MachineState>,
    pub events: Vec<MachineEvent>,
    /// Independent typed output vocabulary constructed by `emit` and returned
    /// in the step report. Outputs never feed the input transition relation.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub emits: Vec<MachineEvent>,
    pub transitions: Vec<MachineTransition>,
    #[serde(default)]
    pub has_default: bool, // `default { self }` — unhandled events stay in current state
    /// Authored compound declarations and direct child edges. Semantic checking
    /// resolves hierarchy, initial descent and transition boundaries before
    /// generating ordinary declarations. Source tools retain this nested view.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub composite_groups: Vec<CompositeGroup>,
}

impl MachineDecl {
    /// Authored rules, including rules scoped to compound states.
    pub fn authored_transitions(&self) -> impl Iterator<Item = &MachineTransition> {
        self.transitions
            .iter()
            .chain(self.composite_groups.iter().flat_map(|group| {
                group.parent_transitions.iter().chain(
                    group
                        .regions
                        .iter()
                        .flat_map(|region| &region.parent_transitions),
                )
            }))
    }

    /// Authored hooks and the declaration whose payload they bind.
    pub fn state_hooks(&self) -> impl Iterator<Item = (Ident, &Block)> {
        self.states
            .iter()
            .map(|state| (state.name, state.entry.as_ref(), state.exit.as_ref()))
            .chain(
                self.composite_groups
                    .iter()
                    .map(|group| (group.name, group.entry.as_ref(), group.exit.as_ref())),
            )
            .flat_map(|(name, entry, exit)| {
                [entry, exit]
                    .into_iter()
                    .flatten()
                    .map(move |hook| (name, hook))
            })
    }

    /// Source declaration path, without the machine prefix.
    #[must_use]
    pub fn state_path(&self, name: Ident) -> Vec<Ident> {
        let mut path = vec![name];
        let mut current = name;
        for _ in 0..=self.composite_groups.len() * 2 {
            if let Some(parent) = self
                .composite_groups
                .iter()
                .find(|group| group.members.contains(&current))
            {
                current = parent.name;
                path.push(current);
                continue;
            }
            if let Some((parent, region)) = self.composite_groups.iter().find_map(|group| {
                group
                    .regions
                    .iter()
                    .find(|region| region.members.contains(&current))
                    .map(|region| (group, region))
            }) {
                path.push(region.name);
                current = parent.name;
                path.push(current);
                continue;
            }
            break;
        }
        path.reverse();
        path
    }
}

/// One authored compound state. Members name direct leaf or compound children.
#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub struct CompositeGroup {
    /// Composite (grouping) name. Not a live state — only its members are.
    pub name: Ident,
    /// Direct child declarations, in source order.
    pub members: Vec<Ident>,
    /// The substate marked `initial` for an exclusive composite. A parallel
    /// composite instead stores one initial child on each region.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub initial: Option<Ident>,
    /// Explicit pure constructor for fresh descent into an exclusive child.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub initial_value: Option<Spanned<Expr>>,
    /// Regions make this composite a parallel configuration. Each region
    /// stores its own typed active child; no combined-state variants are
    /// generated.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub regions: Vec<MachineRegion>,
    /// Compound entry hook, evaluated before entering its descendants.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub entry: Option<Block>,
    /// Compound exit hook, evaluated after exiting its descendants.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub exit: Option<Block>,
    /// Compound-owned fields inherited by every descendant leaf.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub fields: Vec<(Ident, Spanned<TypeExpr>)>,
    /// Parent-level transitions authored inside the composite block, retained
    /// verbatim (source `_` = any descendant leaf).
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub parent_transitions: Vec<MachineTransition>,
    /// Byte span of the whole `state Name { … }` block.
    #[serde(default)]
    pub span: Span,
}

/// One independently active branch of a parallel composite state.
#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub struct MachineRegion {
    pub name: Ident,
    /// Direct child declarations, in source order.
    pub members: Vec<Ident>,
    /// The direct child entered when this region is initialized.
    pub initial: Ident,
    /// An explicit pure initial constructor, evaluated on fresh descent.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub initial_value: Option<Spanned<Expr>>,
    /// Region-level transitions are retained with their source scope.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub parent_transitions: Vec<MachineTransition>,
    #[serde(default)]
    pub span: Span,
}

#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub struct MachineState {
    pub name: Ident,
    /// A final leaf contributes completion to its containing compound.
    #[serde(default)]
    pub is_final: bool,
    pub fields: Vec<(Ident, Spanned<TypeExpr>)>,
    /// Optional `entry { ... }` lifecycle block executed when entering this state.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub entry: Option<Block>,
    /// Optional `exit { ... }` lifecycle block executed when leaving this state.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub exit: Option<Block>,
    /// Byte span of the declaration; empty for a synthesized state.
    #[serde(default)]
    pub span: Span,
}

#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub struct MachineEvent {
    pub name: Ident,
    pub fields: Vec<(Ident, Spanned<TypeExpr>)>,
    /// Byte span of the declaration inside its `events`/`emits` header.
    #[serde(default)]
    pub span: Span,
}

/// Authored syntax used for a machine transition body.
///
/// Transition lowering stores every form in `MachineTransition::body`, and
/// event-head bindings can wrap an expression form in a block. Retaining the
/// source form prevents consumers such as the formatter from mistaking an
/// explicit block for payload shorthand after that desugaring.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq, Serialize, Deserialize)]
pub enum MachineTransitionBodyForm {
    Implicit,
    PayloadShorthand,
    #[default]
    Block,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize)]
pub enum MachineTrigger {
    Event(Ident),
    Completion,
    Always,
}

impl MachineTrigger {
    #[must_use]
    pub const fn event_name(self) -> Option<Ident> {
        match self {
            Self::Event(name) => Some(name),
            Self::Completion | Self::Always => None,
        }
    }
}

impl std::fmt::Display for MachineTrigger {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::Event(name) => name.fmt(f),
            Self::Completion => f.write_str("completion"),
            Self::Always => f.write_str("always"),
        }
    }
}

#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub struct MachineTransition {
    pub trigger: MachineTrigger,
    pub source_state: Ident,
    pub target_state: Ident,
    /// Authored qualified paths, retained for hierarchy checking and tools.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub source_path: Vec<Ident>,
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub target_path: Vec<Ident>,
    /// The span of the event name an event trigger was written with; empty
    /// for `completion` and `always`.
    #[serde(default)]
    pub event_span: Span,
    /// The span of each written source state segment: one per
    /// `source_path` segment when qualified, else one for `source_state`.
    /// Empty for the `_` wildcard.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub source_spans: Vec<Span>,
    /// The span of each written target state segment, as `source_spans`
    /// describes; a contextual target's span excludes its `.`.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub target_spans: Vec<Span>,
    /// True when the target state was authored in the contextual form
    /// (`=> .Variant`) rather than bare (`=> Variant`). `target_state` holds
    /// the final path component either way, so the authored spelling would otherwise
    /// be lost and the formatter would have to guess it from the body
    /// expression — which is not the authority for it and is wrong for every
    /// non-implicit body form. Source states have no contextual form (see
    /// `StatePatternPosition`), so one flag covers the head.
    ///
    /// Additive and serde-defaulted, like `body_form` / `reenter` /
    /// qualified paths: bare targets keep the field out of the wire
    /// form entirely.
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    pub target_is_contextual: bool,
    /// Event-payload field names bound in the transition head
    /// (`on E { a, b }: …`), each with its span in the head. They alias the
    /// event's fields for the whole rule, so the guard and the body can use
    /// the bare names instead of `event.field`; machine normalization binds
    /// them. `guard` and `body` hold the authored expressions. Empty when the
    /// rule used no head binding.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub event_bindings: Vec<Spanned<Ident>>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub guard: Option<Spanned<Expr>>,
    pub body: Spanned<Expr>,
    /// Surface form authored after the transition head. The expression in
    /// `body` alone cannot preserve this distinction after parser desugaring.
    #[serde(default)]
    pub body_form: MachineTransitionBodyForm,
    /// When true, a self-transition (`source == target`) explicitly opts in to
    /// Mealy re-entry semantics: the source `exit` block and target `entry` block
    /// both run even though the state does not change.  Written as the `reenter`
    /// contextual keyword after the target state name (`=> Tgt reenter`). Without
    /// it, a non-empty self-transition body is a compile error (HIR enforces the
    /// Moore-style rule that self-loops must be annotated or empty).
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    pub reenter: bool,
    /// Restore the target compound's saved immediate child configuration.
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    pub history: bool,
    /// Byte span from `on` through the rule's end; shared by the per-member
    /// rules a composite's parent rule expands to.
    #[serde(default)]
    pub span: Span,
}
