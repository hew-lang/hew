//! `hew explain`: one lookup for error codes, lints, keywords and the standard
//! library.

mod keywords;
mod library;

use std::fmt::Write as _;
use std::io::{IsTerminal as _, Write as _};

use hew_types::check::{LintId, LintLevel};
use serde_json::{json, Value};

use crate::error_pages::{self, ErrorPage};
use crate::failure::{Failure, Kind};

/// Version of the JSON documents `hew explain --format json` prints.
const EXPLAIN_SCHEMA: &str = "hew.explain/1";

/// How many search results the text listing shows.
const TEXT_RESULTS: usize = 40;

/// One thing `hew explain` can explain.
enum Topic {
    Error(ErrorPage),
    Lint(LintId),
    Keyword(keywords::Keyword),
    Library(library::Entry),
}

impl Topic {
    fn kind(&self) -> &'static str {
        match self {
            Self::Error(_) => "error",
            Self::Lint(_) => "lint",
            Self::Keyword(_) => "keyword",
            Self::Library(entry) => entry.kind,
        }
    }

    fn name(&self) -> &str {
        match self {
            Self::Error(page) => page.code,
            Self::Lint(lint) => lint.as_str(),
            Self::Keyword(keyword) => keyword.word,
            Self::Library(entry) => &entry.path,
        }
    }

    fn summary(&self) -> String {
        match self {
            Self::Error(page) => page.summary(),
            Self::Lint(lint) => lint.doc_summary().to_string(),
            Self::Keyword(keyword) => keyword.summary.to_string(),
            Self::Library(entry) => entry.summary(),
        }
    }

    fn url(&self) -> Option<String> {
        match self {
            Self::Error(page) => Some(page.url()),
            Self::Library(entry) => Some(entry.url()),
            Self::Lint(_) | Self::Keyword(_) => None,
        }
    }

    /// The explanation, without a title.
    fn markdown(&self) -> String {
        match self {
            Self::Error(page) => page.body().to_string(),
            Self::Lint(lint) => lint_markdown(*lint),
            Self::Keyword(keyword) => {
                let mut out = keyword.summary.to_string();
                if !keyword.reserved {
                    out.push_str(
                        "\n\nA keyword only in this position; elsewhere it is an ordinary name.",
                    );
                }
                if let Some(guide) = keyword.guide() {
                    out.push_str("\n\n");
                    out.push_str(&guide);
                }
                out
            }
            Self::Library(entry) => entry.markdown(),
        }
    }

    /// The entry a search or listing prints.
    fn json_line(&self) -> Value {
        let mut line =
            json!({ "kind": self.kind(), "name": self.name(), "summary": self.summary() });
        if let Self::Library(entry) = self {
            if !entry.signature.is_empty() {
                line["signature"] = json!(entry.signature);
            }
        }
        if let Some(url) = self.url() {
            line["url"] = json!(url);
        }
        line
    }

    fn json(&self) -> Value {
        let mut document = self.json_line();
        document["schema"] = json!(EXPLAIN_SCHEMA);
        document["markdown"] = json!(self.markdown());
        match self {
            Self::Error(page) => {
                document["code"] = json!(page.code);
                document["markdown"] = json!(page.source);
            }
            Self::Lint(lint) => document["default_level"] = json!(level_name(lint.default_level())),
            Self::Keyword(keyword) => document["reserved"] = json!(keyword.reserved),
            Self::Library(entry) => document["module"] = json!(entry.module),
        }
        document
    }
}

fn level_name(level: LintLevel) -> &'static str {
    match level {
        LintLevel::Allow => "allow",
        LintLevel::Warn => "warn",
        LintLevel::Deny => "deny",
    }
}

fn lint_markdown(lint: LintId) -> String {
    let name = lint.as_str();
    format!(
        "{}\n\n\
         Default level: {}.\n\n\
         ## How to change it\n\n\
         - For one place, put `// hew:allow({name})` on the line above it.\n\
         - For one command, pass `-A {name}` to allow it, `-W {name}` to warn or `-D {name}` to fail.\n",
        lint.doc_summary(),
        level_name(lint.default_level()),
    )
}

/// `hew explain [TOPIC]` and `hew explain --search TEXT`.
pub fn cmd_explain(args: &crate::args::ExplainArgs) {
    let json = args.format.is_json();
    if let Some(text) = args.search.as_deref() {
        search(text, json);
    } else if let Some(query) = args.topic.as_deref() {
        explain(query, json);
    } else if json {
        println!("{}", index_json());
    } else {
        show(&index_text());
    }
}

fn explicit_error_code(trimmed: &str) -> bool {
    trimmed.contains('[')
        || trimmed
            .get(..2)
            .is_some_and(|start| start.eq_ignore_ascii_case("e_"))
}

/// Everything that `query` names. An exact name beats the same name in another
/// letter case, and a short library name can match several declarations.
fn lookup(query: &str) -> Vec<Topic> {
    let trimmed = query.trim();
    // Accept a whole pasted diagnostic, including the location and message.
    if let Some((prefix, rest)) = trimmed.split_once('[') {
        if prefix.ends_with("warning") || prefix.ends_with("error") || prefix.is_empty() {
            if let Some((name, _)) = rest.split_once(']') {
                if let Some(id) = LintId::from_name(name) {
                    return vec![Topic::Lint(id)];
                }
                return error_pages::find(name)
                    .map(Topic::Error)
                    .into_iter()
                    .collect();
            }
        }
    }
    if explicit_error_code(trimmed) {
        return error_pages::find(trimmed)
            .map(Topic::Error)
            .into_iter()
            .collect();
    }
    let word = trimmed.replace("::", ".");
    let mut topics: Vec<Topic> = Vec::new();
    let lint = word.replace('-', "_");
    topics.extend(LintId::from_name(&lint).map(Topic::Lint));
    topics.extend(
        keywords::all()
            .filter(|keyword| keyword.word == word)
            .map(Topic::Keyword),
    );
    if !topics.is_empty() {
        return topics;
    }
    topics.extend(error_pages::find(&word).map(Topic::Error));
    let library = library::entries();
    let mut named: Vec<library::Entry> = library
        .iter()
        .filter(|entry| entry.is_named(&word))
        .cloned()
        .collect();
    if named.is_empty() {
        let lower = word.to_ascii_lowercase();
        named = library
            .into_iter()
            .filter(|entry| {
                library::Entry {
                    path: entry.path.to_ascii_lowercase(),
                    ..entry.clone()
                }
                .is_named(&lower)
            })
            .collect();
    }
    // `json` names the module before every declaration that is also called so.
    if let Some(module) = named.iter().position(|entry| entry.kind == "module") {
        named = vec![named.swap_remove(module)];
    }
    topics.extend(named.into_iter().map(Topic::Library));
    topics
}

fn explain(query: &str, json: bool) {
    let topics = lookup(query);
    match topics.as_slice() {
        [] => not_found(query),
        [topic] => {
            if json {
                println!("{}", topic.json());
            } else {
                show(&page_text(topic, colour()));
            }
        }
        _ if json => println!("{}", results_json("matches", query, &topics)),
        // Declarations of one name that differ only in where they live read
        // best together; more than a few read best as a list.
        few if few.len() <= 3 => {
            let pages: Vec<String> = few.iter().map(|topic| page_text(topic, colour())).collect();
            show(&pages.join("\n"));
        }
        many => {
            let mut out = format!(
                "`{query}` names {} things. Explain one by its full name:\n\n",
                many.len()
            );
            write_lines(&mut out, many);
            show(&out);
        }
    }
}

fn suggestions(query: &str) -> Vec<String> {
    let query = query.trim();
    let codes = || error_pages::similar(query).into_iter().map(str::to_owned);
    if explicit_error_code(query) {
        return codes().collect();
    }

    // A whole leading word of a lint name is stronger evidence than one
    // word shared with an error. Accept the spellings lookup accepts.
    let wanted = query
        .replace("::", ".")
        .replace('-', "_")
        .to_ascii_lowercase();
    let prefix = format!("{wanted}_");
    let lints: Vec<_> = LintId::ALL
        .iter()
        .map(|lint| lint.as_str())
        .filter(|name| name.starts_with(&prefix))
        .take(5)
        .map(str::to_owned)
        .collect();
    if !lints.is_empty() {
        return lints;
    }

    // Compare as many trailing segments as were written.
    let segments = wanted.split('.').count();
    let allowed = 1 + wanted.len() / 5;
    let mut close: Vec<(usize, String)> = everything()
        .into_iter()
        .filter(|topic| !matches!(topic, Topic::Error(_)))
        .map(|topic| {
            let name = topic.name().to_string();
            let parts: Vec<&str> = name.split('.').collect();
            let tail = parts[parts.len().saturating_sub(segments)..].join(".");
            let distance = error_pages::edit_distance(&wanted, &tail.to_ascii_lowercase());
            (distance, name)
        })
        .filter(|(distance, _)| *distance <= allowed)
        .collect();
    close.sort();
    if let Some(&(nearest, _)) = close.first() {
        close.retain(|(distance, _)| *distance == nearest);
    }
    // A qualified library name cannot be a bare error code.
    let fallback = (!wanted.contains('.')).then(codes).into_iter().flatten();
    close
        .into_iter()
        .map(|(_, name)| name)
        .chain(fallback)
        .take(5)
        .collect()
}

fn not_found(query: &str) -> ! {
    let suggestions = suggestions(query);
    let search = format!(
        "search every topic with `hew explain --search {}`",
        query.trim()
    );
    let help = if suggestions.is_empty() {
        search
    } else {
        format!(
            "did you mean {}? Otherwise, {search}",
            join_names(&suggestions)
        )
    };
    crate::failure::exit_with(
        &Failure::new(
            Kind::Usage,
            format!(
                "no error code, lint, keyword or standard library name `{}`",
                query.trim()
            ),
        )
        .help(help),
    )
}

/// Every topic, in the order the index lists them.
fn everything() -> Vec<Topic> {
    error_pages::all()
        .map(Topic::Error)
        .chain(LintId::ALL.iter().copied().map(Topic::Lint))
        .chain(keywords::all().map(Topic::Keyword))
        .chain(library::entries().into_iter().map(Topic::Library))
        .collect()
}

/// Topics whose name, summary or text holds every word of `text`, the closest
/// matches first.
fn search(text: &str, json: bool) {
    let words: Vec<String> = text
        .split_whitespace()
        .map(str::to_ascii_lowercase)
        .collect();
    if words.is_empty() {
        crate::failure::exit(Kind::Usage, "`--search` needs at least one word");
    }
    let mut ranked: Vec<(usize, Topic)> = everything()
        .into_iter()
        .filter_map(|topic| rank(&topic, &words).map(|rank| (rank, topic)))
        .collect();
    ranked.sort_by_key(|(rank, _)| *rank);
    let topics: Vec<Topic> = ranked.into_iter().map(|(_, topic)| topic).collect();
    if json {
        println!("{}", results_json("search", text, &topics));
        return;
    }
    if topics.is_empty() {
        println!("Nothing mentions `{text}`.");
        return;
    }
    let mut out = String::new();
    write_lines(&mut out, &topics[..topics.len().min(TEXT_RESULTS)]);
    if topics.len() > TEXT_RESULTS {
        let _ = writeln!(
            out,
            "\n{} more. Add a word to narrow the search, or use `--format json` for all of them.",
            topics.len() - TEXT_RESULTS
        );
    }
    show(&out);
}

/// Lower is closer: every word in the last part of the name, in the whole
/// name, in the name and summary, then anywhere in the text.
fn rank(topic: &Topic, words: &[String]) -> Option<usize> {
    let name = topic.name().to_ascii_lowercase();
    let last = name.rsplit('.').next().unwrap_or(&name);
    // The alias applies to the name only. Keep hyphens in search terms
    // such as "two-arm" that can occur in a lint's description.
    let alias = matches!(topic, Topic::Lint(_)).then(|| name.replace('_', "-"));
    let holds = |text: &str| {
        words.iter().all(|word| {
            text.contains(word.as_str())
                || alias
                    .as_ref()
                    .is_some_and(|alt| alt.contains(word.as_str()))
        })
    };
    if words
        .iter()
        .any(|word| last == word || alias.as_ref() == Some(word))
        && holds(&name)
    {
        return Some(0);
    }
    if holds(last) {
        return Some(1);
    }
    if holds(&name) {
        return Some(2);
    }
    let summary = topic.summary().to_ascii_lowercase();
    if holds(&format!("{name} {summary}")) {
        return Some(3);
    }
    let text = match topic {
        Topic::Library(entry) => format!("{} {}", entry.signature, entry.doc),
        Topic::Error(page) => page.source.to_string(),
        Topic::Lint(_) | Topic::Keyword(_) => return None,
    };
    holds(&format!("{name} {}", text.to_ascii_lowercase())).then_some(4)
}

fn results_json(kind: &str, query: &str, topics: &[Topic]) -> Value {
    json!({
        "schema": EXPLAIN_SCHEMA,
        "kind": kind,
        "query": query,
        "results": topics.iter().map(Topic::json_line).collect::<Vec<_>>(),
    })
}

fn write_lines(out: &mut String, topics: &[Topic]) {
    let width = topics
        .iter()
        .map(|topic| topic.name().len())
        .max()
        .unwrap_or(0)
        .min(48);
    for topic in topics {
        let line = format!(
            "  {:<width$}  {:<8}  {}",
            topic.name(),
            topic.kind(),
            topic.summary()
        );
        let _ = writeln!(out, "{}", line.trim_end());
    }
}

fn modules() -> impl Iterator<Item = Topic> {
    library::entries()
        .into_iter()
        .filter(|entry| entry.kind == "module")
        .map(Topic::Library)
}

/// The listing printed by `hew explain` without a topic.
fn index_text() -> String {
    let mut out = String::from(
        "Explain an error code, lint, keyword or standard library name:\n\n  \
         hew explain E_OWN_USE_AFTER_MOVE\n  \
         hew explain select\n  \
         hew explain Vec.push\n  \
         hew explain std.encoding.json\n  \
         hew explain --search \"read file\"\n",
    );
    let sections: [(&str, Vec<Topic>); 3] = [
        ("Standard library modules", modules().collect()),
        (
            "Lints",
            LintId::ALL.iter().copied().map(Topic::Lint).collect(),
        ),
        (
            "Error codes",
            error_pages::all().map(Topic::Error).collect(),
        ),
    ];
    let reserved: Vec<&str> = keywords::all()
        .filter(|keyword| keyword.reserved)
        .map(|keyword| keyword.word)
        .collect();
    out.push_str("\nKeywords\n\n");
    for row in reserved.chunks(10) {
        let _ = writeln!(out, "  {}", row.join("  "));
    }
    for (title, topics) in sections {
        let width = topics
            .iter()
            .map(|topic| topic.name().len())
            .max()
            .unwrap_or(0);
        let _ = writeln!(out, "\n{title}\n");
        for topic in topics {
            let line = format!("  {:<width$}  {}", topic.name(), topic.summary());
            let _ = writeln!(out, "{}", line.trim_end());
        }
    }
    let _ = writeln!(out, "\nOnline: {}", error_pages::REFERENCE_URL);
    out
}

fn index_json() -> Value {
    let codes: Vec<Value> = error_pages::all()
        .map(|page| json!({ "code": page.code, "summary": page.summary(), "url": page.url() }))
        .collect();
    json!({
        "schema": EXPLAIN_SCHEMA,
        "kind": "index",
        "codes": codes,
        "lints": LintId::ALL.iter().map(|lint| Topic::Lint(*lint).json_line()).collect::<Vec<_>>(),
        "keywords": keywords::all().map(|keyword| Topic::Keyword(keyword).json_line()).collect::<Vec<_>>(),
        "modules": modules().map(|module| module.json_line()).collect::<Vec<_>>(),
        "url": error_pages::REFERENCE_URL,
    })
}

/// A page for a terminal: the title and headings stand out, code blocks are
/// indented, and the page ends with its URL.
fn page_text(topic: &Topic, colour: bool) -> String {
    let (bold, reset) = if colour {
        ("\x1b[1m", "\x1b[0m")
    } else {
        ("", "")
    };
    let mut out = match topic {
        Topic::Error(page) => format!("{bold}{}{reset}\n\n", page.code),
        _ => format!("{bold}{}{reset} ({})\n\n", topic.name(), topic.kind()),
    };
    let mut in_code = false;
    for line in topic.markdown().lines() {
        if line.trim_start().starts_with("```") {
            in_code = !in_code;
        } else if in_code {
            let _ = writeln!(
                out,
                "{}",
                if line.is_empty() {
                    String::new()
                } else {
                    format!("    {line}")
                }
            );
        } else if let Some(heading) = heading(line) {
            let _ = writeln!(out, "{bold}{heading}{reset}");
        } else {
            let _ = writeln!(out, "{line}");
        }
    }
    if let Topic::Library(entry) = topic {
        if entry.kind == "module" {
            let members: Vec<Topic> = library::entries()
                .into_iter()
                .filter(|member| member.module == entry.path && member.kind != "module")
                .map(Topic::Library)
                .collect();
            if !members.is_empty() {
                let _ = writeln!(out, "\n{bold}Contents{reset}\n");
                write_lines(&mut out, &members);
            }
        }
    }
    if let Some(url) = topic.url() {
        if !out.ends_with("\n\n") {
            out.push('\n');
        }
        let _ = writeln!(out, "Online: {url}");
    }
    out
}

fn heading(line: &str) -> Option<&str> {
    let text = line.trim_start_matches('#');
    (text.len() < line.len())
        .then(|| text.strip_prefix(' '))
        .flatten()
}

fn colour() -> bool {
    std::io::stdout().is_terminal() && std::env::var_os("NO_COLOR").is_none()
}

fn join_names(names: &[String]) -> String {
    let quoted: Vec<String> = names.iter().map(|name| format!("`{name}`")).collect();
    match quoted.as_slice() {
        [] => String::new(),
        [only] => only.clone(),
        [init @ .., last] => format!("{} or {last}", init.join(", ")),
    }
}

/// Print `text`, through a pager when stdout is a terminal.
fn show(text: &str) {
    if std::io::stdout().is_terminal() && page_through_pager(text) {
        return;
    }
    print!("{text}");
}

fn page_through_pager(text: &str) -> bool {
    let pager = std::env::var("HEW_PAGER")
        .or_else(|_| std::env::var("PAGER"))
        .unwrap_or_else(|_| "less -FRX".to_string());
    let mut words = pager.split_whitespace();
    let Some(program) = words.next() else {
        return false;
    };
    let Ok(mut child) = std::process::Command::new(program)
        .args(words)
        .stdin(std::process::Stdio::piped())
        .spawn()
    else {
        return false;
    };
    if let Some(mut stdin) = child.stdin.take() {
        // A pager closed early (`q`) closes the pipe; that is not an error.
        let _ = stdin.write_all(text.as_bytes());
    }
    let _ = child.wait();
    true
}

#[cfg(test)]
mod tests {
    use super::*;

    fn names(query: &str) -> Vec<String> {
        lookup(query)
            .iter()
            .map(|topic| format!("{} {}", topic.kind(), topic.name()))
            .collect()
    }

    #[test]
    fn pasted_lint_headers_name_the_registry_entry() {
        for id in LintId::ALL {
            let name = id.as_str();
            for level in ["warning", "error"] {
                assert_eq!(
                    names(&format!("file.hew:2:3: {level}[{name}]: detail")),
                    [format!("lint {name}")]
                );
            }
        }
    }

    #[test]
    fn one_lookup_finds_every_kind_of_topic() {
        assert_eq!(names("needless-bool"), ["lint needless_bool"]);
        assert_eq!(names("select"), ["keyword select"]);
        assert_eq!(names("Vec.push"), ["method std.builtins.Vec.push"]);
        assert_eq!(names("vec.PUSH"), ["method std.builtins.Vec.push"]);
        assert_eq!(names("std.encoding.json"), ["module std.encoding.json"]);
        assert_eq!(names("json"), ["module std.encoding.json"]);
        assert_eq!(
            names("std::encoding::json::encode"),
            ["function std.encoding.json.encode"]
        );
        assert_eq!(
            names("E_OWN_USE_AFTER_MOVE"),
            ["error E_OWN_USE_AFTER_MOVE"]
        );
        assert_eq!(names("own_use_after_move"), ["error E_OWN_USE_AFTER_MOVE"]);
        assert!(names("no_such_name_at_all").is_empty());
    }

    #[test]
    fn partial_lint_names_suggest_the_matching_lints() {
        for query in ["len_zero", "len-zero"] {
            assert_eq!(suggestions(query), ["len_zero_comparison"]);
        }
        assert!(rank(
            &Topic::Lint(LintId::LenZeroComparison),
            &["len-zero".into()]
        )
        .is_some());
        assert!(rank(
            &Topic::Lint(LintId::NeedlessMatchToIfLet),
            &["two-arm".into()]
        )
        .is_some());
        assert!(suggestions("HashMap.is_empty")
            .iter()
            .all(|name| !name.starts_with("E_")));
        let matches = suggestions("needless");
        assert!(matches.iter().any(|name| name == "needless_bool"));
        assert!(matches.iter().any(|name| name == "needless_range_loop"));
        assert_eq!(
            suggestions("error[E_DIVISION_BY_ZER]")[0],
            "E_DIVISION_BY_ZERO"
        );
    }

    #[test]
    fn a_page_drops_fences_and_ends_with_its_url() {
        let page = error_pages::all().next().expect("a page");
        let text = page_text(&Topic::Error(page), false);
        assert!(!text.contains("```"));
        assert!(text.ends_with(&format!("Online: {}\n", page.url())));
    }
}
