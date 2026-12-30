//! Documentation examples keep the author's byte offsets through expansion.

use super::{Ident, Item, ParseResult, Parser, Span, Token};
use hew_lexer::Span as LexSpan;

/// A fence with its comment prefixes replaced by spaces. The entry is either
/// the example's own `main` with test attributes or a function enclosing just
/// the statements. Declarations keep their places in the original document.
#[derive(Debug)]
pub struct Example {
    code: String,
    offset: usize,
    entry: Entry,
}

#[derive(Debug)]
enum Entry {
    Main {
        at: usize,
        attributes: &'static str,
    },
    Wrapper {
        header: String,
        declarations: Vec<Span>,
    },
}

impl Example {
    /// Classify the authored tokens before adding any test syntax.
    #[must_use]
    pub fn new(code: String, offset: usize, name: &str, no_run: bool) -> Self {
        let attributes = if no_run {
            "#[test] #[real_time]"
        } else {
            "#[test]"
        };
        let items = super::parse(&code).program.items;
        let main = items.iter().find_map(|(item, span)| {
            matches!(item, Item::Function(f) if f.name == Ident::new("main")).then_some(span.start)
        });
        let entry = if let Some(at) = main {
            Entry::Main { at, attributes }
        } else {
            Entry::Wrapper {
                header: format!("{attributes} fn {name}() {{"),
                declarations: items.into_iter().map(|(_, span)| span).collect(),
            }
        };
        Self {
            code,
            offset,
            entry,
        }
    }

    #[must_use]
    pub fn has_main(&self) -> bool {
        matches!(self.entry, Entry::Main { .. })
    }

    /// Parse declarations separately so the wrapper's opening token cannot
    /// become the end of the last declaration.
    #[must_use]
    pub fn parse(&self) -> ParseResult {
        let mut parsed = self.parser(0..self.code.len(), false).finish_expanded();
        if !self.has_main() {
            let entry = self.parser(0..self.code.len(), true).finish_expanded();
            parsed.program.items.extend(entry.program.items);
            parsed.errors.extend(entry.errors);
        }
        parsed
    }

    /// Replay exactly the tokens for one item during macro expansion. Items
    /// in the surrounding module still come from the original file.
    #[must_use]
    pub fn item_parser(&self, span: &Span) -> Option<Parser<'_>> {
        let range = span.start.checked_sub(self.offset)?..span.end.checked_sub(self.offset)?;
        self.code.get(range.clone())?;
        let wrapper = !self.has_main() && range == (0..self.code.len());
        Some(self.parser(range, wrapper))
    }

    fn parser(&self, range: Span, wrapper: bool) -> Parser<'_> {
        let source = &self.code[range.clone()];
        let mut tokens = hew_lexer::lex_fragment(source);
        match &self.entry {
            Entry::Main { at, attributes } if range.contains(at) => {
                let at = at - range.start;
                let index = tokens.partition_point(|(_, span)| span.start < at);
                tokens.splice(index..index, generated(attributes, at));
            }
            Entry::Main { .. } => {}
            Entry::Wrapper {
                header,
                declarations,
            } => {
                let mut items = declarations.iter().peekable();
                tokens.retain(|(_, span)| {
                    let at = range.start + span.start;
                    while items.next_if(|item| item.end <= at).is_some() {}
                    items.peek().is_some_and(|item| item.contains(&at)) != wrapper
                });
                if wrapper {
                    tokens.splice(..0, generated(header, 0));
                    let end = source.len();
                    tokens.push((Token::RightBrace, LexSpan { start: end, end }));
                }
            }
        }
        Parser::from_tokens(
            source,
            self.offset + range.start,
            std::sync::Arc::default(),
            &tokens,
        )
    }
}

fn generated(text: &str, at: usize) -> impl Iterator<Item = (Token<'_>, LexSpan)> {
    hew_lexer::lex_fragment(text)
        .into_iter()
        .map(move |(token, _)| (token, LexSpan { start: at, end: at }))
}
