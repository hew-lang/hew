//! The error code reference behind `hew explain` and the `err/` pages of
//! `hew doc`.
//!
//! Each stable diagnostic code has one Markdown page, `docs/diagnostics/<CODE>.md`,
//! embedded at build time. A page opens with `# <CODE>` and a one-sentence
//! summary paragraph, then explains the cause, shows an example and lists
//! fixes. `make diagnostics-docs-check` keeps the set of pages equal to the set
//! of codes the compiler can emit.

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
pub fn similar(query: &str) -> Vec<&'static str> {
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

pub fn edit_distance(a: &str, b: &str) -> usize {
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
}
