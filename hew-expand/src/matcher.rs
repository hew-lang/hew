use rustc_hash::FxHashMap as HashMap;
use std::sync::Arc;

use hew_parser::ast::{Pattern as SyntaxPattern, Symbol};
use hew_parser::macro_syntax::{Delimiter, Fragment, FragmentKind, TokenTree};
use hew_parser::parser::Parser;

use crate::tokens::{delimiters, source, spelling};
use crate::ExpansionError;

#[derive(Debug, Clone)]
pub struct Capture {
    pub syntax: Arc<Fragment>,
    pub tokens: Arc<[TokenTree]>,
}

#[derive(Debug, Clone, Default)]
pub struct Captures {
    pub(crate) function: Option<hew_parser::macro_syntax::FunctionInput>,
    pub(crate) values: HashMap<Symbol, Vec<Capture>>,
    pub(crate) repetitions: HashMap<usize, usize>,
}

#[derive(Debug, Default)]
struct MatchState {
    captures: Vec<(Symbol, Capture)>,
    repetitions: Vec<(usize, usize)>,
}

#[derive(Debug, Clone, Copy)]
struct Checkpoint {
    captures: usize,
    repetitions: usize,
}

impl MatchState {
    fn checkpoint(&self) -> Checkpoint {
        Checkpoint {
            captures: self.captures.len(),
            repetitions: self.repetitions.len(),
        }
    }

    fn rewind(&mut self, checkpoint: Checkpoint) {
        self.captures.truncate(checkpoint.captures);
        self.repetitions.truncate(checkpoint.repetitions);
    }

    fn finish(self) -> Captures {
        let mut result = Captures::default();
        for (name, capture) in self.captures {
            result.values.entry(name).or_default().push(capture);
        }
        result.repetitions.extend(self.repetitions);
        result
    }
}

impl Captures {
    #[must_use]
    pub fn get(&self, name: Symbol) -> &[Capture] {
        self.values.get(&name).map_or(&[], Vec::as_slice)
    }
}

#[derive(Debug, Clone, Copy)]
pub(crate) struct CaptureSpec {
    pub kind: FragmentKind,
    pub repetition: Option<usize>,
}

#[derive(Debug, Clone, Copy)]
pub(crate) enum RepeatKind {
    ZeroOrMore,
    OneOrMore,
    Optional,
}

impl RepeatKind {
    pub(crate) fn from_spelling(spelling: &str) -> Option<Self> {
        match spelling {
            "*" => Some(Self::ZeroOrMore),
            "+" => Some(Self::OneOrMore),
            "?" => Some(Self::Optional),
            _ => None,
        }
    }

    pub(crate) fn permits(self, count: usize) -> bool {
        match self {
            Self::ZeroOrMore => true,
            Self::OneOrMore => count > 0,
            Self::Optional => count <= 1,
        }
    }
}

#[derive(Debug, Clone)]
enum Element {
    Token(String),
    Group(Delimiter, Vec<Self>),
    Capture(Symbol, FragmentKind),
    Repeat {
        id: usize,
        body: Vec<Self>,
        separator: Option<String>,
        kind: RepeatKind,
    },
}

#[derive(Debug, Clone)]
pub struct Pattern {
    pub(crate) attribute: Option<hew_parser::macro_syntax::AttributePattern>,
    elements: Vec<Element>,
    pub(crate) captures: HashMap<Symbol, CaptureSpec>,
    repetitions: usize,
}

impl Pattern {
    /// Validate and compile a parenthesized macro pattern.
    ///
    /// # Errors
    ///
    /// Returns an error for invalid captures, follow sets or repetitions.
    pub fn compile(tree: &TokenTree) -> Result<Self, ExpansionError> {
        let TokenTree::Group {
            delimiter: Delimiter::Parenthesis,
            children,
            ..
        } = tree
        else {
            return Err(error(tree, "a macro pattern must use parentheses"));
        };
        let mut pattern = Self {
            attribute: None,
            elements: Vec::new(),
            captures: HashMap::default(),
            repetitions: 0,
        };
        pattern.elements = pattern.compile_sequence(children, None, &[Some(")")])?;
        Ok(pattern)
    }

    #[must_use]
    pub fn matches(&self, tree: &TokenTree) -> Option<Captures> {
        let TokenTree::Group {
            delimiter: Delimiter::Parenthesis,
            children,
            ..
        } = tree
        else {
            return None;
        };
        let (text, offset, contexts, fragments) = source(children);
        let mut parser =
            Parser::with_contexts(&text, offset, Arc::new(contexts)).with_fragments(fragments);
        let mut state = MatchState::default();
        let end = match_sequence(&self.elements, children, 0, &mut state, &mut parser)?;
        (end == children.len()).then(|| state.finish())
    }

    pub(crate) fn placeholders(&self) -> Captures {
        let mut captures = Captures {
            function: self.attribute.as_ref().map(crate::attributes::placeholder),
            ..Captures::default()
        };
        for (&name, spec) in &self.captures {
            let text = match spec.kind {
                FragmentKind::Ident => format!("__capture_{name}"),
                FragmentKind::Expr | FragmentKind::Literal => "0".into(),
                FragmentKind::Ty => "i32".into(),
                FragmentKind::Pat => "_".into(),
                FragmentKind::Block => "{}".into(),
            };
            let parsed = hew_parser::parse_fragment(&text, 0, Arc::default(), spec.kind);
            captures.values.insert(
                name,
                vec![Capture {
                    syntax: Arc::new(parsed.fragment.expect("placeholder is valid syntax")),
                    tokens: Arc::from([TokenTree::Token {
                        spelling: text.clone(),
                        span: 0..text.len(),
                        context: hew_parser::ast::SyntaxContext::ROOT,
                        leading: String::new(),
                    }]),
                }],
            );
            if let Some(group) = spec.repetition {
                captures.repetitions.insert(group, 1);
            }
        }
        captures
    }

    #[allow(clippy::too_many_lines, reason = "one cursor-driven pattern grammar")]
    fn compile_sequence(
        &mut self,
        trees: &[TokenTree],
        repetition: Option<usize>,
        closing: &[Option<&str>],
    ) -> Result<Vec<Element>, ExpansionError> {
        let mut elements = Vec::new();
        let mut cursor = 0;
        while let Some(tree) = trees.get(cursor) {
            if spelling(tree) != Some("$") {
                elements.push(match tree {
                    TokenTree::Fragment { .. } => {
                        return Err(error(
                            tree,
                            "a macro pattern cannot inspect a parsed capture",
                        ));
                    }
                    TokenTree::Token { spelling, .. }
                    | TokenTree::Interpolated { spelling, .. } => Element::Token(spelling.clone()),
                    TokenTree::Group {
                        delimiter,
                        children,
                        ..
                    } => Element::Group(
                        *delimiter,
                        self.compile_sequence(
                            children,
                            repetition,
                            &[Some(delimiters(*delimiter).1)],
                        )?,
                    ),
                });
                cursor += 1;
                continue;
            }
            let next = trees
                .get(cursor + 1)
                .ok_or_else(|| error(tree, "expected a capture after `$`"))?;
            if let TokenTree::Group {
                delimiter: Delimiter::Parenthesis,
                children,
                ..
            } = next
            {
                if repetition.is_some() {
                    return Err(error(next, "nested macro repetitions are not supported"));
                }
                let (separator, kind, consumed) = repetition_suffix(&trees[cursor + 2..], next)?;
                let id = self.repetitions;
                self.repetitions += 1;
                let mut follow = first_tokens(&trees[cursor + 2 + consumed..], closing);
                match (&separator, kind) {
                    (Some(separator), _) => follow.push(Some(separator)),
                    (None, RepeatKind::Optional) => {}
                    (None, _) => follow.extend(first_tokens(children, &[])),
                }
                let body = self.compile_sequence(children, Some(id), &follow)?;
                if body.is_empty() {
                    return Err(error(next, "a repeated macro pattern must consume input"));
                }
                elements.push(Element::Repeat {
                    id,
                    body,
                    separator,
                    kind,
                });
                cursor += 2 + consumed;
                continue;
            }
            let name = capture_name(next)?;
            if trees.get(cursor + 2).and_then(spelling) != Some(":") {
                return Err(error(
                    next,
                    "a pattern capture needs a fragment kind: `$name:expr`",
                ));
            }
            let kind_tree = trees
                .get(cursor + 3)
                .ok_or_else(|| error(next, "expected a fragment kind"))?;
            let kind = match spelling(kind_tree) {
                Some("ident") => FragmentKind::Ident,
                Some("expr") => FragmentKind::Expr,
                Some("ty") => FragmentKind::Ty,
                Some("pat") => FragmentKind::Pat,
                Some("block") => FragmentKind::Block,
                Some("literal") => FragmentKind::Literal,
                _ => {
                    return Err(error(
                        kind_tree,
                        "expected `ident`, `expr`, `ty`, `pat`, `block` or `literal`",
                    ))
                }
            };
            let follow = first_tokens(&trees[cursor + 4..], closing);
            if !follow.iter().all(|token| valid_follow(kind, *token)) {
                return Err(error(
                    kind_tree,
                    "this token cannot follow the captured fragment",
                ));
            }
            if self
                .captures
                .insert(name, CaptureSpec { kind, repetition })
                .is_some()
            {
                return Err(error(
                    next,
                    "a capture name may occur only once in a macro pattern",
                ));
            }
            elements.push(Element::Capture(name, kind));
            cursor += 4;
        }
        Ok(elements)
    }
}

/// The tokens that can come first in input matching `trees`, then `closing`.
/// `None` stands for a capture or a group, whose first token is not fixed.
fn first_tokens<'a>(trees: &'a [TokenTree], closing: &[Option<&'a str>]) -> Vec<Option<&'a str>> {
    let Some(tree) = trees.first() else {
        return closing.to_vec();
    };
    if spelling(tree) == Some("$") {
        let Some(
            group @ TokenTree::Group {
                delimiter: Delimiter::Parenthesis,
                children,
                ..
            },
        ) = trees.get(1)
        else {
            return vec![None];
        };
        let mut first = first_tokens(children, &[]);
        // A malformed suffix is reported where the repetition is compiled.
        if let Ok((_, kind, consumed)) = repetition_suffix(&trees[2..], group) {
            if !matches!(kind, RepeatKind::OneOrMore) {
                first.extend(first_tokens(&trees[2 + consumed..], closing));
            }
        }
        return first;
    }
    vec![spelling(tree)]
}

fn valid_follow(kind: FragmentKind, follow: Option<&str>) -> bool {
    match kind {
        FragmentKind::Expr => matches!(follow, Some("," | ";" | ")" | "]" | "}")),
        FragmentKind::Ty => matches!(follow, Some("," | ";" | ")" | "]" | "}" | "=")),
        FragmentKind::Pat => matches!(follow, Some("=>" | "," | "|" | "if" | ")" | "]" | "}")),
        FragmentKind::Ident | FragmentKind::Block | FragmentKind::Literal => true,
    }
}

pub(crate) fn capture_name(tree: &TokenTree) -> Result<Symbol, ExpansionError> {
    let Some(name) = spelling(tree) else {
        return Err(error(tree, "expected a capture name"));
    };
    let mut chars = name.chars();
    if !chars
        .next()
        .is_some_and(|c| c.is_ascii_alphabetic() || c == '_')
        || !chars.all(|c| c.is_ascii_alphanumeric() || c == '_')
    {
        return Err(error(tree, "expected a capture name"));
    }
    Ok(Symbol::intern(name))
}

pub(crate) fn repetition_suffix(
    trees: &[TokenTree],
    group: &TokenTree,
) -> Result<(Option<String>, RepeatKind, usize), ExpansionError> {
    if let Some(kind) = trees
        .first()
        .and_then(spelling)
        .and_then(RepeatKind::from_spelling)
    {
        return Ok((None, kind, 1));
    }
    let separator = trees.first().and_then(spelling);
    let kind = trees
        .get(1)
        .and_then(spelling)
        .and_then(RepeatKind::from_spelling);
    match (separator, kind) {
        (Some(separator @ ("," | ";")), Some(kind)) if !matches!(kind, RepeatKind::Optional) => {
            Ok((Some(separator.to_string()), kind, 2))
        }
        _ => Err(error(
            group,
            "a repetition needs `*`, `+` or `?`, with an optional comma or semicolon separator",
        )),
    }
}

fn match_sequence(
    elements: &[Element],
    input: &[TokenTree],
    cursor: usize,
    state: &mut MatchState,
    parser: &mut Parser<'_>,
) -> Option<usize> {
    let checkpoint = state.checkpoint();
    let result = match_sequence_inner(elements, input, cursor, state, parser);
    if result.is_none() {
        state.rewind(checkpoint);
    }
    result
}

#[allow(
    clippy::too_many_lines,
    reason = "backtracking shares one capture checkpoint state"
)]
fn match_sequence_inner(
    mut elements: &[Element],
    input: &[TokenTree],
    mut cursor: usize,
    state: &mut MatchState,
    parser: &mut Parser<'_>,
) -> Option<usize> {
    while let Some((first, rest)) = elements.split_first() {
        match first {
            Element::Token(expected) => {
                if input.get(cursor).and_then(spelling) != Some(expected.as_str()) {
                    return None;
                }
                cursor += 1;
            }
            Element::Group(expected, body) => {
                let TokenTree::Group {
                    delimiter,
                    children,
                    ..
                } = input.get(cursor)?
                else {
                    return None;
                };
                if delimiter != expected
                    || match_sequence(body, children, 0, state, parser)? != children.len()
                {
                    return None;
                }
                cursor += 1;
            }
            Element::Capture(name, kind) => {
                let remaining = input.get(cursor..)?;
                let (consumed, capture) = parse_capture(*kind, remaining, parser)?;
                let prefixes = match rest.first() {
                    Some(Element::Token(follow)) if *kind == FragmentKind::Pat && follow == "|" => {
                        pattern_prefixes(&capture, remaining)
                    }
                    _ => Vec::new(),
                };
                if prefixes.is_empty() {
                    state.captures.push((*name, capture));
                    cursor += consumed;
                } else {
                    let checkpoint = state.checkpoint();
                    state.captures.push((*name, capture.clone()));
                    if let Some(end) = match_sequence(rest, input, cursor + consumed, state, parser)
                    {
                        return Some(end);
                    }
                    state.rewind(checkpoint);
                    for (consumed, taken) in prefixes {
                        let checkpoint = state.checkpoint();
                        let Fragment::Pat((SyntaxPattern::Or(alternatives), span)) =
                            capture.syntax.as_ref()
                        else {
                            unreachable!("pattern prefixes come from an or-pattern");
                        };
                        let pattern = if taken == 1 {
                            alternatives[0].clone()
                        } else {
                            (
                                SyntaxPattern::Or(alternatives[..taken].to_vec()),
                                span.start..alternatives[taken - 1].1.end,
                            )
                        };
                        state.captures.push((
                            *name,
                            Capture {
                                syntax: Arc::new(Fragment::Pat(pattern)),
                                tokens: Arc::from(&remaining[..consumed]),
                            },
                        ));
                        if let Some(end) =
                            match_sequence(rest, input, cursor + consumed, state, parser)
                        {
                            return Some(end);
                        }
                        state.rewind(checkpoint);
                    }
                    return None;
                }
            }
            Element::Repeat {
                id,
                body,
                separator,
                kind,
            } => {
                let mut states = vec![(cursor, state.checkpoint())];
                loop {
                    let (mut next, _) = *states.last()?;
                    if states.len() > 1 {
                        if matches!(kind, RepeatKind::Optional) {
                            break;
                        }
                        if let Some(separator) = separator {
                            if input.get(next).and_then(spelling) != Some(separator.as_str()) {
                                break;
                            }
                            next += 1;
                        }
                    }
                    let Some(end) = match_sequence(body, input, next, state, parser) else {
                        break;
                    };
                    if end == next {
                        break;
                    }
                    states.push((end, state.checkpoint()));
                }
                for (count, (end, checkpoint)) in states.into_iter().enumerate().rev() {
                    state.rewind(checkpoint);
                    if kind.permits(count) {
                        state.repetitions.push((*id, count));
                        if let Some(end) = match_sequence(rest, input, end, state, parser) {
                            return Some(end);
                        }
                    }
                }
                return None;
            }
        }
        elements = rest;
    }
    Some(cursor)
}

fn parse_capture(
    kind: FragmentKind,
    trees: &[TokenTree],
    parser: &mut Parser<'_>,
) -> Option<(usize, Capture)> {
    if let TokenTree::Fragment { syntax, .. } = trees.first()? {
        if syntax.kind() != kind {
            return None;
        }
        return Some((
            1,
            Capture {
                syntax: Arc::new((**syntax).clone()),
                tokens: Arc::from(&trees[..1]),
            },
        ));
    }
    let start = trees.first()?.span().start;
    let parsed = parser.parse_fragment_at(start, kind);
    if !parsed.errors.is_empty() {
        return None;
    }
    let syntax = parsed.fragment?;
    let end = start + parsed.consumed;
    let count = trees.partition_point(|tree| tree.span().end <= end);
    if count == 0 || trees[count - 1].span().end != end {
        return None;
    }
    Some((
        count,
        Capture {
            syntax: Arc::new(syntax),
            tokens: Arc::from(&trees[..count]),
        },
    ))
}

/// Shorter readings of a captured or-pattern, longest first: each leading run
/// of its alternatives, so a following literal `|` in the rule can match.
fn pattern_prefixes(capture: &Capture, trees: &[TokenTree]) -> Vec<(usize, usize)> {
    let Fragment::Pat((SyntaxPattern::Or(alternatives), _)) = capture.syntax.as_ref() else {
        return Vec::new();
    };
    let mut prefixes = Vec::new();
    for taken in (1..alternatives.len()).rev() {
        let end = alternatives[taken - 1].1.end;
        let count = trees.partition_point(|tree| tree.span().end <= end);
        if count > 0 && trees.get(count).and_then(spelling) == Some("|") {
            // Clone only the prefixes actually tried by the matcher, after
            // its full captured pattern has failed.
            prefixes.push((count, taken));
        }
    }
    prefixes
}

fn error(tree: &TokenTree, message: &str) -> ExpansionError {
    ExpansionError {
        message: message.to_string(),
        span: tree.span().clone(),
    }
}

#[cfg(test)]
mod tests {
    use super::Pattern;
    use hew_parser::ast::Item;

    fn compiles(pattern: &str) -> bool {
        let parsed = hew_parser::parse(&format!("macro m {{ {pattern} => expr {{ 0 }} }}"));
        assert!(parsed.errors.is_empty(), "{pattern}: {:?}", parsed.errors);
        let Item::Macro(decl) = &parsed.program.items[0].0 else {
            panic!("{pattern} is not a macro");
        };
        Pattern::compile(&decl.rules[0].pattern).is_ok()
    }

    /// What can come after a capture may be the start of the next repetition,
    /// its separator, or what stands behind it.
    #[test]
    fn follow_tokens_are_checked_through_repetitions() {
        for accepted in [
            "($value:expr)",
            "($($value:expr),*)",
            "($($value:expr);* ; $name:ident)",
            "($value:expr $(, $more:expr)?)",
            "($value:expr $(, $more:expr)* ; $last:expr)",
            "($($name:ident)*)",
            "([$($value:expr),+] $name:ident)",
        ] {
            assert!(compiles(accepted), "{accepted}");
        }
        for refused in [
            "($value:expr $name:ident)",
            "($($value:expr)*)",
            "($($value:expr),* $name:ident)",
            "($value:expr $(plus $more:expr)?)",
            "($value:expr $(, $more:expr)* plus)",
            "($($value:expr)? $name:ident)",
        ] {
            assert!(!compiles(refused), "{refused}");
        }
    }
}
