//! Programs assembled from the author's text and generated scaffolding.
//!
//! The author's text comes first in the woven source and generated text
//! follows it, while the token stream runs in program order. Every token the
//! author wrote therefore keeps its own line and column, and diagnostics need
//! no translation.

use std::ops::Range;

/// One stretch of the program, in program order.
#[derive(Debug)]
pub(super) enum Piece {
    /// Bytes of the author's text.
    Authored(Range<usize>),
    Generated(String),
}

pub(super) struct Woven {
    /// The author's text followed by the generated pieces.
    pub source: String,
    pub parsed: hew_parser::ParseResult,
    /// Where each piece lies in `source`.
    pub spans: Vec<Range<usize>>,
}

pub(super) fn weave(authored: &str, pieces: &[Piece]) -> Woven {
    let mut source = authored.to_owned();
    source.push('\n');
    let spans: Vec<Range<usize>> = pieces
        .iter()
        .map(|piece| match piece {
            Piece::Authored(range) => range.clone(),
            Piece::Generated(text) => {
                let start = source.len();
                source.push_str(text);
                source.push('\n');
                start..start + text.len()
            }
        })
        .collect();
    let tokens: Vec<_> = spans
        .iter()
        .flat_map(|piece| {
            hew_lexer::lex(&source[piece.clone()])
                .into_iter()
                .map(|(token, span)| {
                    (
                        token,
                        hew_lexer::Span {
                            start: span.start + piece.start,
                            end: span.end + piece.start,
                        },
                    )
                })
        })
        .collect();
    let mut parsed = hew_parser::parse_tokens(&source, &tokens);
    settle_errors(authored, &spans, &mut parsed.errors);
    Woven {
        source,
        parsed,
        spans,
    }
}

/// Keep the errors in the author's text. An unfinished input is only noticed at
/// the scaffolding after it, so without any such error the first one moves to
/// the end of what the author wrote before it.
fn settle_errors(authored: &str, spans: &[Range<usize>], errors: &mut Vec<hew_parser::ParseError>) {
    let (mut own, scaffolding): (Vec<_>, Vec<_>) = std::mem::take(errors)
        .into_iter()
        .partition(|error| error.span.start < authored.len());
    for error in &mut own {
        error.span.end = error.span.end.min(authored.len());
    }
    let refused = |error: &hew_parser::ParseError| error.severity == hew_parser::Severity::Error;
    if !own.iter().any(refused) {
        own.extend(scaffolding.into_iter().find(refused).map(|mut error| {
            let end = spans
                .iter()
                .take_while(|piece| !piece.contains(&error.span.start))
                .filter(|piece| piece.start < authored.len())
                .last()
                .map_or(0, |piece| {
                    piece.start + authored[piece.clone()].trim_end().len()
                });
            error.span = end..end;
            // It names the generated token that follows.
            if let Some((expected, _)) = error.message.split_once(", found ") {
                error.message = format!("{expected}, found the end of the input");
            }
            error.fixes.clear();
            error
        }));
    }
    *errors = own;
}

/// The program as a reader would write it.
pub(super) fn listing(authored: &str, pieces: &[Piece]) -> String {
    pieces.iter().fold(String::new(), |mut text, piece| {
        text.push_str(match piece {
            Piece::Authored(range) => &authored[range.clone()],
            Piece::Generated(generated) => generated,
        });
        text.push('\n');
        text
    })
}
