//! Structured diagnostic edits shared by compiler producers and tooling.

use serde::{Deserialize, Serialize};

/// A byte-offset span, independent of any editor position encoding.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize)]
pub struct OffsetSpan {
    pub start: usize,
    pub end: usize,
}

impl From<crate::ast::Span> for OffsetSpan {
    fn from(span: crate::ast::Span) -> Self {
        Self {
            start: span.start,
            end: span.end,
        }
    }
}

/// One exact replacement in the diagnostic's source input.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct TextEdit {
    pub span: OffsetSpan,
    pub new_text: String,
}

/// Whether a fix can be applied without a programmer choosing its meaning.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum Applicability {
    MachineApplicable,
    MaybeIncorrect,
    HasPlaceholders,
}

/// One alternative. Its edits are a single indivisible change.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct DiagnosticFix {
    pub title: String,
    pub applicability: Applicability,
    pub edits: Vec<TextEdit>,
}

impl DiagnosticFix {
    /// Produce an exact single-site alternative from the owning syntax fact.
    #[must_use]
    pub fn replace(
        title: impl Into<String>,
        span: crate::ast::Span,
        replacement: impl Into<String>,
        applicability: Applicability,
    ) -> Self {
        Self {
            title: title.into(),
            applicability,
            edits: vec![TextEdit {
                span: span.into(),
                new_text: replacement.into(),
            }],
        }
    }
}

/// Compute the Levenshtein (edit) distance between two strings.
fn levenshtein(a: &str, b: &str) -> usize {
    // Optimal string alignment: an adjacent transposition (`coutn` for
    // `count`) is one edit, the most common typing slip.
    let (a, b) = (a.as_bytes(), b.as_bytes());
    let (m, n) = (a.len(), b.len());
    let mut before: Vec<usize> = vec![0; n + 1];
    let mut prev: Vec<usize> = (0..=n).collect();
    let mut curr = vec![0; n + 1];
    for i in 1..=m {
        curr[0] = i;
        for j in 1..=n {
            let cost = usize::from(a[i - 1] != b[j - 1]);
            curr[j] = (prev[j] + 1).min(curr[j - 1] + 1).min(prev[j - 1] + cost);
            if i > 1 && j > 1 && a[i - 1] == b[j - 2] && a[i - 2] == b[j - 1] {
                curr[j] = curr[j].min(before[j - 2] + 1);
            }
        }
        std::mem::swap(&mut before, &mut prev);
        std::mem::swap(&mut prev, &mut curr);
    }
    prev[n]
}

/// Find names similar to `target` from `candidates`, returning up to 3 suggestions.
///
/// A candidate is considered similar if its Levenshtein distance is at most
/// max(1, `target.len()` / 3), which scales with identifier length.
pub fn find_similar<'a, I>(target: &str, candidates: I) -> Vec<String>
where
    I: IntoIterator<Item = &'a str>,
{
    let max_dist = (target.len() / 3).max(1);
    let mut matches: Vec<(usize, String)> = candidates
        .into_iter()
        .filter(|c| *c != target)
        .filter_map(|c| {
            // `PI` for `pi`: the letters are right, whatever their case.
            if target.eq_ignore_ascii_case(c) {
                return Some((1, c.to_string()));
            }
            // `x` and `y` are one edit apart and have nothing in common.
            let d = levenshtein(target, c);
            (d <= max_dist && d < target.len().max(c.len())).then(|| (d, c.to_string()))
        })
        .collect();
    // Rank by distance, then spelling: candidates often come from hash
    // containers, so input order must not decide ties.
    matches.sort();
    matches.truncate(3);
    matches.into_iter().map(|(_, s)| s).collect()
}

#[cfg(test)]
mod tests {
    use super::levenshtein;

    #[test]
    fn test_levenshtein() {
        assert_eq!(levenshtein("kitten", "sitting"), 3);
        assert_eq!(levenshtein("", "abc"), 3);
        assert_eq!(levenshtein("abc", "abc"), 0);
        assert_eq!(levenshtein("abc", "ab"), 1);
    }

    #[test]
    fn test_levenshtein_single_edit() {
        // insertion
        assert_eq!(levenshtein("color", "colour"), 1);
        // deletion
        assert_eq!(levenshtein("colour", "color"), 1);
        // substitution
        assert_eq!(levenshtein("cat", "bat"), 1);
        // adjacent transposition
        assert_eq!(levenshtein("coutn", "count"), 1);
        assert_eq!(levenshtein("recieve", "receive"), 1);
    }

    #[test]
    fn test_levenshtein_empty_strings() {
        assert_eq!(levenshtein("", ""), 0);
        assert_eq!(levenshtein("a", ""), 1);
        assert_eq!(levenshtein("", "a"), 1);
    }
}
