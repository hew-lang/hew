//! Moves the entries in `changes/` into CHANGELOG.md and BREAKING.md.

use std::fs;
use std::path::{Path, PathBuf};

use crate::{workspace_root, Result};

struct Document {
    file: &'static str,
    unreleased: &'static str,
    parts: &'static [&'static str],
}

const CHANGELOG: Document = Document {
    file: "CHANGELOG.md",
    unreleased: "## [Unreleased]",
    parts: &[
        "### Added",
        "### Changed",
        "### Changed (breaking)",
        "### Deprecated",
        "### Removed",
        "### Fixed",
        "### Security",
        "### Documentation",
    ],
};

const BREAKING: Document = Document {
    file: "BREAKING.md",
    unreleased: "## Unreleased",
    parts: &[
        "### Source changes",
        "### Behaviour changes",
        "### Native, ABI and wire changes",
    ],
};

#[derive(Debug, PartialEq, Eq)]
struct Entry {
    part: String,
    topic: Option<String>,
    body: String,
}

pub fn run(args: &[String]) -> Result<()> {
    let root = workspace_root()?;
    match args {
        [mode] if mode == "--check" => load(&root).map(|_| ()),
        [mode] if mode == "--write" => write(&root),
        _ => Err("changes requires --write or --check".to_string()),
    }
}

/// Every change file with its document and entries, in file name order.
fn load(root: &Path) -> Result<Vec<(PathBuf, &'static Document, Vec<Entry>)>> {
    let directory = root.join("changes");
    let mut paths = fs::read_dir(&directory)
        .and_then(|entries| {
            entries
                .map(|entry| entry.map(|entry| entry.path()))
                .collect::<std::io::Result<Vec<_>>>()
        })
        .map_err(|error| format!("{}: {error}", directory.display()))?;
    paths.sort();

    let mut files = Vec::new();
    let mut problems = Vec::new();
    for path in paths {
        let name = path.file_name().unwrap_or_default().to_string_lossy();
        if name == "README.md" {
            continue;
        }
        let document = if name.ends_with(".breaking.md") {
            &BREAKING
        } else {
            &CHANGELOG
        };
        let parsed = if name.ends_with(".md") {
            fs::read_to_string(&path)
                .map_err(|error| error.to_string())
                .and_then(|text| parse(document, &text))
        } else {
            Err("expected a .md file".to_string())
        };
        match parsed {
            Ok(entries) => files.push((path, document, entries)),
            Err(problem) => problems.push(format!("changes/{name}: {problem}")),
        }
    }
    if problems.is_empty() {
        Ok(files)
    } else {
        Err(problems.join("\n"))
    }
}

fn write(root: &Path) -> Result<()> {
    let files = load(root)?;
    for document in [&CHANGELOG, &BREAKING] {
        let entries = files
            .iter()
            .filter(|(_, target, _)| target.file == document.file)
            .flat_map(|(_, _, entries)| entries)
            .collect::<Vec<_>>();
        if entries.is_empty() {
            continue;
        }
        let path = root.join(document.file);
        let mut text =
            fs::read_to_string(&path).map_err(|error| format!("{}: {error}", path.display()))?;
        for entry in entries {
            text = insert(document, &text, entry)?;
        }
        fs::write(&path, text).map_err(|error| format!("{}: {error}", path.display()))?;
    }
    for (path, _, _) in &files {
        fs::remove_file(path).map_err(|error| format!("{}: {error}", path.display()))?;
    }
    println!("changes: moved the entries of {} file(s)", files.len());
    Ok(())
}

/// Each line with its heading level, 0 for text and for fenced code.
fn levels(text: &str) -> Vec<(usize, &str)> {
    let mut fence: Option<&str> = None;
    text.lines()
        .map(|line| {
            let trimmed = line.trim_start();
            let marker = ["`", "~"].into_iter().find_map(|mark| {
                let length = trimmed.len() - trimmed.trim_start_matches(mark).len();
                (length >= 3).then(|| &trimmed[..length])
            });
            match (fence, marker) {
                (None, Some(open)) => fence = Some(open),
                (Some(open), Some(close)) if close.starts_with(open) => fence = None,
                (None, None) => {
                    let hashes = line.len() - line.trim_start_matches('#').len();
                    if line[hashes..].starts_with(' ') {
                        return (hashes, line);
                    }
                }
                _ => {}
            }
            (0, line)
        })
        .collect()
}

fn parse(document: &Document, text: &str) -> Result<Vec<Entry>> {
    let mut entries: Vec<Entry> = Vec::new();
    for (level, line) in levels(text) {
        match level {
            3 => {
                let part = line.trim_end();
                if !document.parts.contains(&part) {
                    return Err(format!(
                        "`{part}` is not a heading of {}; use one of {}",
                        document.file,
                        document.parts.join(", ")
                    ));
                }
                entries.push(Entry {
                    part: part.to_string(),
                    topic: None,
                    body: String::new(),
                });
            }
            4 => {
                let Some(part) = entries.last().map(|entry| entry.part.clone()) else {
                    return Err(format!("`{line}` needs a `###` heading above it"));
                };
                entries.push(Entry {
                    part,
                    topic: Some(line.trim_end().to_string()),
                    body: String::new(),
                });
            }
            0 => match entries.last_mut() {
                Some(entry) => {
                    entry.body.push_str(line);
                    entry.body.push('\n');
                }
                None if line.trim().is_empty() => {}
                None => return Err("the text needs a `###` heading above it".to_string()),
            },
            _ => return Err(format!("`{line}` must be a `###` or `####` heading")),
        }
    }
    for entry in &mut entries {
        // The documents sit one directory above the change files.
        entry.body = entry.body.trim_matches('\n').replace("](../", "](");
    }
    entries.retain(|entry| !entry.body.is_empty());
    if entries.is_empty() {
        return Err("no entries".to_string());
    }
    Ok(entries)
}

/// Adds an entry at the end of its part, or of its topic within the part.
fn insert(document: &Document, text: &str, entry: &Entry) -> Result<String> {
    let mut lines = levels(text);
    let end_of = |lines: &[(usize, &str)], start: usize, level: usize| {
        lines[start + 1..]
            .iter()
            .position(|(other, _)| (1..=level).contains(other))
            .map_or(lines.len(), |offset| start + 1 + offset)
    };

    let release = if let Some(index) = lines
        .iter()
        .position(|(level, line)| *level == 2 && line.trim_end() == document.unreleased)
    {
        index
    } else {
        let index = lines
            .iter()
            .position(|(level, _)| *level == 2)
            .ok_or_else(|| format!("{} has no release section", document.file))?;
        lines.splice(index..index, [(2, document.unreleased), (0, "")]);
        index
    };

    let mut start = release;
    let mut end = end_of(&lines, release, 2);
    let mut missing = Vec::new();
    for (level, heading) in [(3, Some(&entry.part)), (4, entry.topic.as_ref())] {
        let Some(heading) = heading else {
            // Text without a topic belongs before the part's first topic.
            if missing.is_empty() {
                end = end_of(&lines, start, level);
            }
            continue;
        };
        let found = missing.is_empty().then(|| {
            (start + 1..end).find(|&index| {
                lines[index].0 == level && lines[index].1.trim_end() == heading.as_str()
            })
        });
        if let Some(index) = found.flatten() {
            start = index;
            end = end_of(&lines, start, level);
        } else {
            missing.push(heading.as_str());
        }
    }
    while lines[end - 1].1.trim().is_empty() {
        end -= 1;
    }

    let after_heading = lines[end - 1].0 > 0;
    let continues_list = missing.is_empty() && !after_heading && entry.body.starts_with("- ");
    let mut added = Vec::new();
    if !continues_list {
        added.push("");
    }
    for heading in missing {
        added.extend([heading, ""]);
    }
    added.extend(entry.body.lines());

    let (before, after) = lines.split_at(end);
    let mut result = before
        .iter()
        .map(|(_, line)| *line)
        .chain(added)
        .chain(after.iter().map(|(_, line)| *line))
        .collect::<Vec<_>>()
        .join("\n");
    result.push('\n');
    Ok(result)
}

#[cfg(test)]
mod tests {
    use super::*;

    fn fold(document: &Document, text: &str, change: &str) -> String {
        parse(document, change)
            .unwrap()
            .iter()
            .fold(text.to_string(), |text, entry| {
                insert(document, &text, entry).unwrap()
            })
    }

    #[test]
    fn an_entry_joins_the_list_under_its_heading() {
        let text = "# Changelog\n\n## [Unreleased]\n\n### Fixed\n\n- One.\n\n## [0.1.0]\n\n### Fixed\n\n- Old.\n";
        assert_eq!(
            fold(&CHANGELOG, text, "### Fixed\n\n- Two, see\n  [linking](../docs-linking.md).\n"),
            "# Changelog\n\n## [Unreleased]\n\n### Fixed\n\n- One.\n- Two, see\n  [linking](docs-linking.md).\n\n## [0.1.0]\n\n### Fixed\n\n- Old.\n"
        );
    }

    #[test]
    fn a_missing_heading_is_added_to_the_unreleased_section_only() {
        let text = "# Changelog\n\n## [Unreleased]\n\n## [0.1.0]\n\n### Added\n\n- Old.\n";
        assert_eq!(
            fold(&CHANGELOG, text, "### Added\n\n- New.\n"),
            "# Changelog\n\n## [Unreleased]\n\n### Added\n\n- New.\n\n## [0.1.0]\n\n### Added\n\n- Old.\n"
        );
    }

    #[test]
    fn a_missing_unreleased_section_is_created_above_the_last_release() {
        let change = "### Source changes\n\n#### Tooling\n\nBuild with `x`:\n\n```sh\n## not a heading\nx\n```\n";
        let once = fold(
            &BREAKING,
            "# Breaking\n\n## Hew 0.1.0\n\nNothing.\n",
            change,
        );
        assert_eq!(
            once,
            "# Breaking\n\n## Unreleased\n\n### Source changes\n\n#### Tooling\n\nBuild with `x`:\n\n```sh\n## not a heading\nx\n```\n\n## Hew 0.1.0\n\nNothing.\n"
        );
        assert_eq!(
            fold(&BREAKING, &once, "### Source changes\n\nPlain.\n\n#### Tooling\n\nMore.\n"),
            "# Breaking\n\n## Unreleased\n\n### Source changes\n\nPlain.\n\n#### Tooling\n\nBuild with `x`:\n\n```sh\n## not a heading\nx\n```\n\nMore.\n\n## Hew 0.1.0\n\nNothing.\n"
        );
    }

    #[test]
    fn a_change_file_needs_entries_under_known_headings() {
        for (text, problem) in [
            ("- Loose.\n", "needs a `###` heading"),
            ("### Fixes\n\n- One.\n", "is not a heading of CHANGELOG.md"),
            ("## Fixed\n\n- One.\n", "must be a `###` or `####` heading"),
            ("### Fixed\n", "no entries"),
        ] {
            let error = parse(&CHANGELOG, text).unwrap_err();
            assert!(error.contains(problem), "{text:?}: {error}");
        }
    }
}
