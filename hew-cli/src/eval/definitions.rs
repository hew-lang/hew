//! What the prompt remembers between lines.

use hew_parser::ast::Item;

/// A named value the prompt holds.
pub(super) struct Value {
    pub name: String,
    pub mutable: bool,
    pub ty: String,
    /// Some of its fields were moved out by an earlier line.
    pub partly_moved: bool,
}

impl std::fmt::Display for Value {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        let keyword = if self.mutable { "var" } else { "let" };
        write!(f, "{keyword} {}: {}", self.name, self.ty)?;
        if self.partly_moved {
            f.write_str("  (partly moved)")?;
        }
        Ok(())
    }
}

struct Definition {
    /// What a later definition must repeat to replace this one.
    identities: Vec<String>,
    source: String,
}

/// The declarations typed so far, newest last.
#[derive(Default)]
pub(super) struct Definitions(Vec<Definition>);

impl Definitions {
    /// Add `sources`, replacing the definitions they repeat.
    pub fn add<'a>(&mut self, sources: impl Iterator<Item = &'a str>) {
        for source in sources {
            let identities = identities(source);
            self.0
                .retain(|old| !old.identities.iter().all(|old| identities.contains(old)));
            self.0.push(Definition {
                identities,
                source: source.to_owned(),
            });
        }
    }

    pub fn clear(&mut self) {
        self.0.clear();
    }

    pub fn len(&self) -> usize {
        self.0.len()
    }

    /// The declarations `replacing` leaves in place, as one source text. A
    /// remembered `main` stays out: the prompt's own lines are the program.
    pub fn source_without<'a>(&self, replacing: impl Iterator<Item = &'a str>) -> String {
        let replaced: Vec<_> = replacing.flat_map(identities).collect();
        self.0
            .iter()
            .filter(|kept| {
                !kept
                    .identities
                    .iter()
                    .all(|identity| replaced.contains(identity) || identity == "fn main")
            })
            .fold(String::new(), |text, kept| text + &kept.source + "\n")
    }

    /// Every declaration, a remembered `main` included, as one source text.
    pub fn source(&self) -> String {
        self.0
            .iter()
            .fold(String::new(), |text, kept| text + &kept.source + "\n")
    }

    pub fn has_main(&self) -> bool {
        self.0
            .iter()
            .flat_map(|definition| &definition.identities)
            .any(|identity| identity == "fn main")
    }

    /// Each definition's first line, without its body.
    pub fn headers(&self) -> impl Iterator<Item = String> + '_ {
        self.0
            .iter()
            .flat_map(|definition| headers(&definition.source))
    }

    /// The names a line can refer to.
    pub fn names(&self) -> impl Iterator<Item = &str> {
        self.0
            .iter()
            .flat_map(|definition| &definition.identities)
            .filter_map(|identity| identity.split_once(' '))
            .map(|(_, name)| name)
            .filter(|name| name.chars().all(|c| c.is_alphanumeric() || c == '_'))
    }
}

pub(super) fn defines_main(source: &str) -> bool {
    identities(source)
        .iter()
        .any(|identity| identity == "fn main")
}

fn identities(source: &str) -> Vec<String> {
    let program = hew_parser::parse(source).program;
    program
        .items
        .iter()
        .map(|(item, span)| identity(item, header(&source[span.clone()])))
        .collect()
}

fn identity(item: &Item, header: &str) -> String {
    match item {
        Item::Function(function) => format!("fn {}", function.name.name),
        // Everything else is what its header says up to its first
        // punctuation: `type Point`, `const LIMIT`, `actor Counter`.
        Item::Impl(_) | Item::Import(_) => header.to_owned(),
        _ => header
            .trim_start_matches("pub ")
            .split(['{', '(', ':', '=', '<', ';'])
            .next()
            .unwrap_or(header)
            .trim()
            .to_owned(),
    }
}

fn headers(source: &str) -> Vec<String> {
    hew_parser::parse(source)
        .program
        .items
        .iter()
        .map(|(_, span)| {
            header(&source[span.clone()])
                .split_whitespace()
                .collect::<Vec<_>>()
                .join(" ")
        })
        .collect()
}

/// An item's text up to its body.
fn header(item: &str) -> &str {
    let tokens = hew_lexer::lex(item);
    let is_import = matches!(tokens.first(), Some((hew_lexer::Token::Import, _)));
    let end = tokens
        .iter()
        .find(|(token, _)| {
            matches!(token, hew_lexer::Token::Semicolon)
                || (!is_import && matches!(token, hew_lexer::Token::LeftBrace))
        })
        .map_or(item.len(), |(_, span)| span.start);
    let start = tokens.first().map_or(0, |(_, span)| span.start);
    item[start..end.max(start)].trim()
}

#[cfg(test)]
mod tests {
    use super::*;

    fn listed(definitions: &Definitions) -> Vec<String> {
        definitions.headers().collect()
    }

    #[test]
    fn a_definition_replaces_the_one_it_repeats() {
        let mut definitions = Definitions::default();
        definitions.add(
            [
                "/// Doubles.\nfn double(x: i64) -> i64 {\n    x * 2\n}",
                "type Point {\n    x: i64;\n}",
                "impl Point {\n    fn read(self) -> i64 { self.x }\n}",
                "const LIMIT: i64 = 3;",
                "import std.fs;",
            ]
            .into_iter(),
        );
        definitions.add(
            [
                "fn double(x: i64) -> i64 { x + x }",
                "const LIMIT: i64 = 4;",
            ]
            .into_iter(),
        );
        assert_eq!(
            listed(&definitions),
            [
                "type Point",
                "impl Point",
                "import std.fs",
                "fn double(x: i64) -> i64",
                "const LIMIT: i64 = 4",
            ]
        );
        let names: Vec<_> = definitions.names().collect();
        assert!(
            names.contains(&"double") && names.contains(&"Point"),
            "{names:?}"
        );
        assert!(!definitions
            .source_without(["type Point { y: i64; }"].into_iter())
            .contains("x: i64;"));
    }
}
