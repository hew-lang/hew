//! Identifiers, and the ones the checker does not explain.
//!
//! Code the checker rejects, and a few places it does not look at, hold
//! identifiers with no published identity. A query reports the ones that could
//! be uses of what it was asked about, and a rename refuses over them.

use std::collections::HashSet;

use hew_analysis::OffsetSpan;
use hew_lexer::Token;
use hew_parser::ast::Item;

use super::DocumentState;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum TokenRole {
    Identifier,
    Dot,
    Colon,
    /// `fn`, before the name a function declares.
    Fn,
    Other,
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
    let (role, first) = tokens.next()?;
    if *role != TokenRole::Identifier || first.start < span.start || first.end > span.end {
        return None;
    }
    let mut leaf = *first;
    while let Some((role, _)) = tokens.next() {
        if *role != TokenRole::Dot {
            break;
        }
        let (role, token) = tokens.next()?;
        if *role != TokenRole::Identifier || token.end > span.end {
            return None;
        }
        leaf = *token;
    }
    Some(leaf)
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
    Other,
}

impl Place {
    /// Whether an identifier here can name a local. `labelled` is whether
    /// that local is a parameter that calls can label, and `beside` whether
    /// the identifier is in the item that declares it.
    pub(super) fn can_name_local(self, labelled: bool, beside: bool) -> bool {
        match self {
            Place::ArgumentLabel => labelled,
            Place::Member => false,
            Place::Label | Place::Other => beside,
        }
    }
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
    let mut explained = HashSet::new();
    let mut labels = HashSet::new();
    for call in hew_analysis::calls::collect_calls_in_parse_result(&doc.parse_result) {
        let starts = call.labels.iter().map(|label| label.start);
        if doc
            .type_output
            .as_ref()
            .is_some_and(|output| hew_analysis::calls::is_runtime_call(&call, output))
        {
            explained.extend(starts);
            explained.insert(call.callee_span.start);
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
    let mut found = Vec::new();
    for (index, (role, span)) in tokens.iter().enumerate() {
        let span = *span;
        if *role != TokenRole::Identifier || !wanted(&doc.source[span.start..span.end]) {
            continue;
        }
        let before = index.checked_sub(1).map(|index| tokens[index].0);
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
            } else if matches!(tokens.get(index + 1), Some((TokenRole::Colon, _))) {
                (!clean).then_some(Place::Label)
            } else {
                Some(Place::Other)
            };
        found.push((span, place));
    }
    found
}
