//! Identifiers, and the ones the checker does not explain.
//!
//! Code the checker rejects, and a few places it does not look at, hold
//! identifiers with no published identity. A query reports the ones that could
//! be uses of what it was asked about, and a rename refuses over them.

use rustc_hash::FxHashSet as HashSet;

use hew_analysis::OffsetSpan;
use hew_lexer::Token;
use hew_parser::ast::Item;
use hew_parser::parser::Parser;

use super::DocumentState;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum TokenRole {
    Identifier,
    /// A word such as `state` or `event`, which is a keyword in some places
    /// and a name everywhere else.
    ContextualKeyword,
    Dot,
    Colon,
    /// `fn`, before the name a function declares.
    Fn,
    Other,
}

impl TokenRole {
    pub(super) fn can_name(self) -> bool {
        matches!(self, Self::Identifier | Self::ContextualKeyword)
    }
}

/// Every token of a source file, those inside f-string interpolations
/// included.
pub(super) fn tokens(source: &str) -> Vec<(TokenRole, OffsetSpan)> {
    hew_lexer::lex_with_interpolations(source)
        .into_iter()
        .filter_map(|(token, span)| {
            let role = match token {
                Token::DocComment(_) => return None,
                Token::Identifier(_) => TokenRole::Identifier,
                Token::Dot => TokenRole::Dot,
                Token::Colon => TokenRole::Colon,
                Token::Fn => TokenRole::Fn,
                word if Parser::is_ident_token(&word) => TokenRole::ContextualKeyword,
                _ => TokenRole::Other,
            };
            Some((
                role,
                OffsetSpan {
                    start: span.start,
                    end: span.end,
                },
            ))
        })
        .collect()
}

/// The identifier that a resolved segment names: the last of the dotted chain
/// it starts with.
pub(super) fn reference_leaf(
    tokens: &[(TokenRole, OffsetSpan)],
    span: OffsetSpan,
) -> Option<OffsetSpan> {
    let start = tokens.partition_point(|(_, token)| token.end <= span.start);
    let mut tokens = tokens[start..]
        .iter()
        .take_while(|(_, token)| token.start < span.end);
    let (first_role, first) = tokens.next()?;
    if !first_role.can_name() || first.start < span.start || first.end > span.end {
        return None;
    }
    let mut leaf = *first;
    while let Some((role, _)) = tokens.next() {
        // `state Idle` declares `Idle`.
        if leaf == *first && *first_role == TokenRole::ContextualKeyword && role.can_name() {
            return None;
        }
        if *role != TokenRole::Dot {
            break;
        }
        let (role, token) = tokens.next()?;
        if !role.can_name() || token.end > span.end {
            return None;
        }
        leaf = *token;
    }
    Some(leaf)
}

/// A parameter that calls or `spawn` can name.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum Parameter {
    /// Of an actor's `init` or a supervisor, so that `wired_to` can fill it.
    OfConstructor,
    Other,
}

impl Parameter {
    /// The parameter whose name is at `span`.
    pub(super) fn at(parsed: &hew_parser::ParseResult, span: OffsetSpan) -> Option<Self> {
        if hew_analysis::identity::is_constructor_parameter(parsed, span) {
            Some(Self::OfConstructor)
        } else {
            hew_analysis::identity::is_callable_parameter(parsed, span).then_some(Self::Other)
        }
    }
}

/// Where an unexplained identifier is written.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum Place {
    /// `x.name`
    Member,
    /// `name: ...`
    Label,
    /// `f(name: ...)`
    ArgumentLabel,
    /// `wired_to: { name: ... }`
    WiredKey,
    Other,
}

impl Place {
    /// Whether an identifier here can name an item or a member. Of those, a
    /// wired key names only a `state_field`.
    pub(super) fn can_name_item(self, state_field: bool) -> bool {
        self != Place::WiredKey || state_field
    }

    /// Whether an identifier here can name a local. `parameter` is set when
    /// other items can name that local, and `beside` when the identifier is in
    /// the item that declares it.
    pub(super) fn can_name_local(self, parameter: Option<Parameter>, beside: bool) -> bool {
        match self {
            Place::ArgumentLabel => parameter.is_some(),
            Place::WiredKey => parameter == Some(Parameter::OfConstructor),
            Place::Member => false,
            Place::Label | Place::Other => beside,
        }
    }
}

/// Where the calls that the checker gave to the runtime or the compiler name
/// their callee. No declaration in a program is that callee, whatever its name.
pub(super) fn runtime_callees(doc: &DocumentState) -> HashSet<usize> {
    let Some(output) = &doc.type_output else {
        return HashSet::default();
    };
    hew_analysis::calls::collect_calls_in_parse_result(&doc.parse_result)
        .iter()
        .filter(|call| hew_analysis::calls::is_runtime_call(call, output))
        .map(|call| call.callee_span.start)
        .collect()
}

/// Whether an identifier is a key of a supervisor child's `wired_to`, which
/// names a field or a parameter that constructs the child.
fn wires_a_child(doc: &DocumentState, span: OffsetSpan) -> bool {
    let name = &doc.source[span.start..span.end];
    doc.parse_result.program.items.iter().any(|(item, whole)| {
        matches!(item, Item::Supervisor(supervisor)
            if whole.contains(&span.start)
                && supervisor
                    .children
                    .iter()
                    .filter_map(|child| child.wired_to.as_ref())
                    .flatten()
                    .any(|(key, _)| key == name))
    })
}

/// Every identifier in `doc` whose spelling is `wanted`, inside f-strings too,
/// and its place when nothing explains it. `resolved` says whether the checker
/// published what an identifier stands for.
pub(super) fn identifiers(
    doc: &DocumentState,
    tokens: &[(TokenRole, OffsetSpan)],
    wanted: impl Fn(&str) -> bool,
    mut resolved: impl FnMut(OffsetSpan) -> bool,
) -> Vec<(OffsetSpan, Option<Place>)> {
    let mut explained = runtime_callees(doc);
    let mut labels: HashSet<usize> = hew_analysis::calls::spawn_labels(&doc.parse_result)
        .iter()
        .map(|label| label.start)
        .collect();
    for call in hew_analysis::calls::collect_calls_in_parse_result(&doc.parse_result) {
        let starts = call.labels.iter().map(|label| label.start);
        if doc
            .type_output
            .as_ref()
            .is_some_and(|output| hew_analysis::calls::is_runtime_call(&call, output))
        {
            explained.extend(starts);
        } else {
            labels.extend(starts);
        }
    }
    // The checker explains every label that a program can use, so the ones it
    // leaves in a file without errors only declare something: a parameter
    // without a body, or a field of a variant.
    let clean = doc.parse_result.errors.is_empty()
        && doc
            .type_output
            .as_ref()
            .is_some_and(|output| output.errors.is_empty() && !output.resolutions.is_empty());
    let in_macro = |span: OffsetSpan| {
        doc.parse_result.program.items.iter().any(|(item, whole)| {
            matches!(item, Item::Macro(_) | Item::MacroCall(_)) && whole.contains(&span.start)
        })
    };
    let is_keyword: HashSet<usize> = doc
        .parse_result
        .contextual_keyword_starts
        .iter()
        .copied()
        .collect();
    let mut found = Vec::new();
    for (index, (role, span)) in tokens.iter().enumerate() {
        let span = *span;
        if !role.can_name()
            || is_keyword.contains(&span.start)
            || !wanted(&doc.source[span.start..span.end])
        {
            continue;
        }
        let before = index.checked_sub(1).map(|index| tokens[index].0);
        let after = tokens.get(index + 1).map(|(role, _)| *role);
        let declares_function = before == Some(TokenRole::Fn);
        let imported = || {
            doc.parse_result.program.items.iter().any(|(item, whole)| {
                matches!(item, Item::Import(_))
                    && whole.start <= span.start
                    && span.end <= whole.end
            })
        };
        let place =
            if declares_function || explained.contains(&span.start) || resolved(span) || imported()
            {
                None
            } else if before == Some(TokenRole::Dot) {
                Some(Place::Member)
            } else if labels.contains(&span.start) {
                Some(Place::ArgumentLabel)
            } else if after == Some(TokenRole::Colon) {
                if wires_a_child(doc, span) {
                    Some(Place::WiredKey)
                } else {
                    (!clean).then_some(Place::Label)
                }
            } else if *role == TokenRole::ContextualKeyword
                && !in_macro(span)
                && (clean || after.is_some_and(TokenRole::can_name))
            {
                // The checker explains the names in a file without errors, and
                // no name has another right after it.
                continue;
            } else {
                Some(Place::Other)
            };
        found.push((span, place));
    }
    found
}
