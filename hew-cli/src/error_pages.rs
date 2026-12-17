//! The error code reference behind `hew explain` and the `err/` pages of
//! `hew doc`.
//!
//! Each stable diagnostic code has one Markdown page, `docs/diagnostics/<CODE>.md`,
//! embedded at build time. A page opens with `# <CODE>` and a one-sentence
//! summary paragraph, then explains the cause, shows an example and lists
//! fixes. `make diagnostics-docs-check` keeps the set of pages equal to the set
//! of codes the compiler can emit.

use std::fmt::Write as _;
use std::io::{IsTerminal as _, Write as _};

/// Where the published reference lives. Each page is `<base>/<CODE>`.
pub const REFERENCE_URL: &str = "https://docs.hew.sh/err";

static PAGES: &[(&str, &str)] = include!(concat!(env!("OUT_DIR"), "/error_pages.rs"));

/// One error code and its reference page.
#[derive(Clone, Copy, Debug)]
pub struct ErrorPage {
    pub code: &'static str,
    pub source: &'static str,
}

impl ErrorPage {
    /// The page's summary: the first paragraph after the title.
    pub fn summary(&self) -> String {
        self.source
            .lines()
            .skip_while(|line| !line.starts_with("# "))
            .skip(1)
            .skip_while(|line| line.trim().is_empty())
            .take_while(|line| !line.trim().is_empty())
            .map(str::trim)
            .collect::<Vec<_>>()
            .join(" ")
    }

    /// The page body after the title line.
    pub fn body(&self) -> &'static str {
        self.source
            .split_once('\n')
            .map_or("", |(_, body)| body)
            .trim_start_matches('\n')
    }

    /// The published URL of this page.
    pub fn url(&self) -> String {
        format!("{REFERENCE_URL}/{}", self.code)
    }
}

/// Every page, sorted by code.
pub fn all() -> impl ExactSizeIterator<Item = ErrorPage> {
    PAGES
        .iter()
        .map(|&(code, source)| ErrorPage { code, source })
}

/// Normalize what a user typed into a code: `E_FOO`, `e_foo`, `foo`,
/// `error[E_FOO]` and `[E_FOO]` all name `E_FOO`.
pub fn normalize(query: &str) -> String {
    let mut text = query.trim();
    if let Some(start) = text.find('[') {
        text = &text[start + 1..];
    }
    text = text.trim_end_matches([']', ':']);
    let upper = text.trim().to_ascii_uppercase().replace('-', "_");
    if upper.starts_with("E_") {
        upper
    } else {
        format!("E_{upper}")
    }
}

/// Look up a page by anything [`normalize`] accepts.
pub fn find(query: &str) -> Option<ErrorPage> {
    let code = normalize(query);
    PAGES
        .binary_search_by(|(candidate, _)| (*candidate).cmp(code.as_str()))
        .ok()
        .map(|index| {
            let (code, source) = PAGES[index];
            ErrorPage { code, source }
        })
}

/// Codes that resemble `query`, closest first, for a "did you mean" hint.
fn similar(query: &str) -> Vec<&'static str> {
    let code = normalize(query);
    let words: Vec<&str> = code
        .trim_start_matches("E_")
        .split('_')
        .filter(|word| word.len() > 2)
        .collect();
    let mut scored: Vec<(usize, &'static str)> = PAGES
        .iter()
        .filter_map(|&(candidate, _)| {
            let distance = edit_distance(&code, candidate);
            let shared = words
                .iter()
                .filter(|word| candidate.split('_').any(|part| part == **word))
                .count();
            (distance <= 3 || shared > 0)
                .then_some((distance.saturating_sub(shared * 4), candidate))
        })
        .collect();
    scored.sort_unstable();
    scored.into_iter().take(5).map(|(_, code)| code).collect()
}

fn edit_distance(a: &str, b: &str) -> usize {
    let b: Vec<char> = b.chars().collect();
    let mut previous: Vec<usize> = (0..=b.len()).collect();
    for (i, left) in a.chars().enumerate() {
        let mut current = vec![i + 1];
        for (j, right) in b.iter().enumerate() {
            let substitute = previous[j] + usize::from(left != *right);
            current.push(substitute.min(previous[j + 1] + 1).min(current[j] + 1));
        }
        previous = current;
    }
    previous[b.len()]
}

/// Render a page for a terminal: the title and headings stand out, code
/// blocks are indented, and the page ends with its URL.
pub fn render_for_terminal(page: ErrorPage, colour: bool) -> String {
    let (bold, reset) = if colour {
        ("\x1b[1m", "\x1b[0m")
    } else {
        ("", "")
    };
    let mut out = format!("{bold}{}{reset}\n\n", page.code);
    let mut in_code = false;
    for line in page.body().lines() {
        if line.trim_start().starts_with("```") {
            in_code = !in_code;
            continue;
        }
        if in_code {
            if line.is_empty() {
                out.push('\n');
            } else {
                out.push_str("    ");
                out.push_str(line);
                out.push('\n');
            }
        } else if let Some(heading) = line.strip_prefix("## ") {
            out.push_str(bold);
            out.push_str(heading);
            out.push_str(reset);
            out.push('\n');
        } else {
            out.push_str(line);
            out.push('\n');
        }
    }
    if !out.ends_with("\n\n") {
        out.push('\n');
    }
    let _ = writeln!(out, "Online: {}", page.url());
    out
}

/// The listing printed by `hew explain` without a code.
pub fn render_listing() -> String {
    let width = PAGES.iter().map(|(code, _)| code.len()).max().unwrap_or(0);
    let mut out = String::from(
        "Every coded compiler error has a reference page. Run `hew explain <CODE>` to read one.\n\n",
    );
    for page in all() {
        let _ = writeln!(out, "  {:<width$}  {}", page.code, page.summary());
    }
    let _ = writeln!(out, "\nOnline: {REFERENCE_URL}");
    out
}

/// Version of the JSON documents `hew explain --format json` prints.
const EXPLAIN_SCHEMA: &str = "hew.explain/1";

fn page_json(page: ErrorPage) -> serde_json::Value {
    serde_json::json!({
        "schema": EXPLAIN_SCHEMA,
        "kind": "error",
        "code": page.code,
        "summary": page.summary(),
        "markdown": page.source,
        "url": page.url(),
    })
}

fn listing_json() -> serde_json::Value {
    let codes: Vec<serde_json::Value> = all()
        .map(|page| serde_json::json!({ "code": page.code, "summary": page.summary(), "url": page.url() }))
        .collect();
    serde_json::json!({ "schema": EXPLAIN_SCHEMA, "kind": "error-list", "codes": codes, "url": REFERENCE_URL })
}

/// `hew explain [CODE]`.
pub fn cmd_explain(args: &crate::args::ExplainArgs) {
    let json = args.format.is_json();
    let Some(query) = args.code.as_deref() else {
        if json {
            println!("{}", listing_json());
        } else {
            show(&render_listing());
        }
        return;
    };
    let Some(page) = find(query) else {
        eprintln!("error: no error code `{}`", normalize(query));
        let suggestions = similar(query);
        if !suggestions.is_empty() {
            eprintln!("  = help: did you mean {}?", join_codes(&suggestions));
        }
        eprintln!("  = note: run `hew explain` to list every code");
        std::process::exit(2);
    };
    if json {
        println!("{}", page_json(page));
        return;
    }
    let colour = std::io::stdout().is_terminal() && std::env::var_os("NO_COLOR").is_none();
    show(&render_for_terminal(page, colour));
}

fn join_codes(codes: &[&str]) -> String {
    let quoted: Vec<String> = codes.iter().map(|code| format!("`{code}`")).collect();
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

    #[test]
    fn pages_are_sorted_titled_and_summarized() {
        assert!(all().len() > 0, "no error pages embedded");
        let mut previous = "";
        for page in all() {
            assert!(page.code > previous, "{} is out of order", page.code);
            previous = page.code;
            assert_eq!(
                page.source.lines().next(),
                Some(format!("# {}", page.code).as_str()),
                "{} must open with its code as the title",
                page.code
            );
            assert!(!page.summary().is_empty(), "{} has no summary", page.code);
        }
    }

    #[test]
    fn lookup_accepts_what_users_type() {
        let code = all().next().expect("a page").code;
        let bare = code.trim_start_matches("E_");
        for query in [
            code.to_string(),
            code.to_ascii_lowercase(),
            bare.to_string(),
            format!("error[{code}]"),
            format!("[{code}]:"),
        ] {
            assert_eq!(find(&query).map(|page| page.code), Some(code), "{query}");
        }
        assert!(find("E_NOT_A_REAL_CODE_AT_ALL").is_none());
    }

    #[test]
    fn terminal_rendering_drops_fences_and_ends_with_the_url() {
        let page = all().next().expect("a page");
        let text = render_for_terminal(page, false);
        assert!(!text.contains("```"));
        assert!(text.ends_with(&format!("Online: {REFERENCE_URL}/{}\n", page.code)));
    }
}
