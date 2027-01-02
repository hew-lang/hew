//! Changes to a `hew.toml` that keep its comments, order and layout.

use std::path::Path;

use toml_edit::{Array, DocumentMut, InlineTable, Item, Value};

use super::{parse_manifest_text, DepSpec, DepTable, ManifestError};

/// Add the dependency `name` to the `hew.toml` at `path`, or change where an
/// existing one comes from. Its features and other settings stay.
///
/// # Errors
///
/// Returns [`ManifestError`] when the manifest cannot be read, parsed or
/// written.
pub fn set_dependency(path: &Path, name: &str, spec: &DepSpec) -> Result<(), ManifestError> {
    let text = std::fs::read_to_string(path)?;
    parse_manifest_text(&text)?;
    let mut document = text.parse::<DocumentMut>()?;
    if document.get("dependencies").is_none() {
        // A comment at the end of the file stays above the new section.
        let end = document.trailing().as_str().unwrap_or_default().to_owned();
        let mut section = toml_edit::Table::new();
        section.decor_mut().set_prefix(format!("{end}\n"));
        document.insert("dependencies", Item::Table(section));
        document.set_trailing("");
    }
    let dependencies = &mut document["dependencies"];
    let Some(table) = dependencies.as_table_like_mut() else {
        unreachable!("a parsed manifest has a table of dependencies");
    };
    let sorted = table.iter().map(|(key, _)| key).is_sorted();
    match table.get_mut(name) {
        Some(existing) => change(existing, spec),
        None => {
            table.insert(name, Item::Value(new_value(spec)));
        }
    }
    if sorted {
        table.sort_values();
    }
    write(path, &text, &document)
}

/// Remove the dependency `name` from the `hew.toml` at `path`. Returns
/// whether it was there.
///
/// # Errors
///
/// Returns [`ManifestError`] when the manifest cannot be read, parsed or
/// written.
pub fn remove_dependency(path: &Path, name: &str) -> Result<bool, ManifestError> {
    let text = std::fs::read_to_string(path)?;
    parse_manifest_text(&text)?;
    let mut document = text.parse::<DocumentMut>()?;
    let removed = document
        .get_mut("dependencies")
        .and_then(Item::as_table_like_mut)
        .is_some_and(|table| table.remove(name).is_some());
    if removed {
        write(path, &text, &document)?;
    }
    Ok(removed)
}

/// Add `entry` to the `members` of the workspace root at `path`.
pub(crate) fn add_workspace_member(path: &Path, entry: &str) -> Result<(), ManifestError> {
    let text = std::fs::read_to_string(path)?;
    let mut document = text.parse::<DocumentMut>()?;
    let members = document["workspace"]["members"].or_insert(toml_edit::value(Array::new()));
    if let Some(members) = members.as_array_mut() {
        // An array with one member to a line stays that way.
        let line = members
            .iter()
            .last()
            .and_then(|last| last.decor().prefix()?.as_str())
            .and_then(|prefix| prefix.rfind('\n').map(|at| prefix[at..].to_owned()));
        members.push(entry);
        if let (Some(line), Some(added)) = (line, members.iter_mut().last()) {
            added.decor_mut().set_prefix(line);
        }
    }
    write(path, &text, &document)
}

/// The manifest `text` as it is published: a dependency's local `path` means
/// nothing outside this checkout. `None` when it names no path.
pub(crate) fn without_dependency_paths(text: &str) -> Result<Option<String>, ManifestError> {
    let mut document = text.parse::<DocumentMut>()?;
    let mut changed = false;
    for section in ["dependencies", "dev-dependencies"] {
        let Some(table) = document.get_mut(section).and_then(Item::as_table_like_mut) else {
            continue;
        };
        for (_, spec) in table.iter_mut() {
            if let Some(spec) = spec.as_table_like_mut() {
                changed |= spec.remove("path").is_some();
            }
        }
    }
    Ok(changed.then(|| rendered(text, &document)))
}

/// The keys of `spec` that say which package it is.
fn source(spec: &DepSpec) -> [(&'static str, Option<&str>); 3] {
    match spec {
        DepSpec::Version(version) => [
            ("path", None),
            ("version", Some(version)),
            ("registry", None),
        ],
        DepSpec::Table(DepTable {
            version,
            registry,
            path,
            ..
        }) => [
            ("path", path.as_deref()),
            (
                "version",
                (path.is_none() || version != "*").then_some(version),
            ),
            ("registry", registry.as_deref()),
        ],
    }
}

fn new_value(spec: &DepSpec) -> Value {
    match spec {
        DepSpec::Version(version) => version.as_str().into(),
        DepSpec::Table(_) => {
            let mut table = InlineTable::new();
            for (key, value) in source(spec) {
                if let Some(value) = value {
                    table.insert(key, value.into());
                }
            }
            table.into()
        }
    }
}

fn change(existing: &mut Item, spec: &DepSpec) {
    let Some(table) = existing.as_table_like_mut() else {
        replace_value(existing, new_value(spec));
        return;
    };
    for (key, value) in source(spec) {
        match (value, table.get_mut(key)) {
            (Some(value), Some(item)) => replace_value(item, value.into()),
            (Some(value), None) => {
                table.insert(key, toml_edit::value(value));
            }
            (None, _) => {
                table.remove(key);
            }
        }
    }
}

/// Put `value` where `item` is, keeping the spaces and comment around it.
fn replace_value(item: &mut Item, mut value: Value) {
    if let Some(old) = item.as_value() {
        *value.decor_mut() = old.decor().clone();
    }
    *item = Item::Value(value);
}

fn write(path: &Path, before: &str, document: &DocumentMut) -> Result<(), ManifestError> {
    std::fs::write(path, rendered(before, document))?;
    Ok(())
}

/// `document` with the line endings of the text it was read from.
fn rendered(before: &str, document: &DocumentMut) -> String {
    let text = document.to_string();
    if before.contains("\r\n") {
        text.replace("\r\n", "\n").replace('\n', "\r\n")
    } else {
        text
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    const PACKAGE: &str =
        "# My program.\n[package]\nname = \"app\"\nversion = \"0.1.0\" # soon 1.0\n";

    fn edited(text: &str, edit: impl FnOnce(&Path)) -> String {
        let directory = tempfile::tempdir().unwrap();
        let path = directory.path().join("hew.toml");
        std::fs::write(&path, text).unwrap();
        edit(&path);
        std::fs::read_to_string(&path).unwrap()
    }

    fn version(requirement: &str) -> DepSpec {
        DepSpec::Version(requirement.to_owned())
    }

    fn local(path: &str) -> DepSpec {
        DepSpec::Table(DepTable {
            version: "*".to_owned(),
            optional: None,
            features: None,
            default_features: None,
            registry: None,
            path: Some(path.to_owned()),
        })
    }

    #[test]
    fn adding_a_dependency_keeps_the_rest_of_the_manifest() {
        let text = edited(PACKAGE, |path| {
            set_dependency(path, "acme.http", &version("^1.0.0")).unwrap();
            set_dependency(path, "acme.db", &local("../db")).unwrap();
        });
        assert_eq!(
            text,
            format!(
                "{PACKAGE}\n[dependencies]\n\"acme.db\" = {{ path = \"../db\" }}\n\
                 \"acme.http\" = \"^1.0.0\"\n"
            )
        );
    }

    #[test]
    fn a_new_section_goes_below_everything() {
        let before = format!("{PACKAGE}# Soon: a license.\n");
        let text = edited(&before, |path| {
            set_dependency(path, "http", &version("^1")).unwrap();
        });
        assert_eq!(text, format!("{before}\n[dependencies]\nhttp = \"^1\"\n"));
    }

    #[test]
    fn changing_a_dependency_keeps_its_features_and_comments() {
        let before = format!(
            "{PACKAGE}\n[dependencies]\n# Storage.\ndb = {{ version = \"^1\", features = [\"tls\"] }} # fast\n\
             http = \"^1\" # pinned\n"
        );
        let text = edited(&before, |path| {
            set_dependency(path, "db", &local("../db")).unwrap();
            set_dependency(path, "http", &version("^2")).unwrap();
        });
        assert_eq!(
            text,
            format!(
                "{PACKAGE}\n[dependencies]\n# Storage.\ndb = {{ features = [\"tls\"] , path = \"../db\" }} # fast\n\
                 http = \"^2\" # pinned\n"
            )
        );
    }

    #[test]
    fn removing_a_dependency_keeps_the_others_as_written() {
        let before = format!("{PACKAGE}\n[dependencies]\nz = \"^1\" # last\na = \"^1\"\n");
        let text = edited(&before, |path| {
            assert!(remove_dependency(path, "a").unwrap());
            assert!(!remove_dependency(path, "a").unwrap());
        });
        assert_eq!(
            text,
            format!("{PACKAGE}\n[dependencies]\nz = \"^1\" # last\n")
        );
    }

    #[test]
    fn a_named_registry_makes_a_table() {
        let spec = DepSpec::Table(DepTable {
            version: "^1.0".to_owned(),
            optional: None,
            features: None,
            default_features: None,
            registry: Some("internal".to_owned()),
            path: None,
        });
        let text = edited(PACKAGE, |path| {
            set_dependency(path, "corp.auth", &spec).unwrap();
        });
        assert_eq!(
            text,
            format!(
                "{PACKAGE}\n[dependencies]\n\"corp.auth\" = {{ version = \"^1.0\", registry = \"internal\" }}\n"
            )
        );
    }

    #[test]
    fn windows_line_endings_stay() {
        let text = edited(&PACKAGE.replace('\n', "\r\n"), |path| {
            set_dependency(path, "db", &local("../db")).unwrap();
        });
        assert_eq!(text.matches('\n').count(), text.matches("\r\n").count());
        parse_manifest_text(&text).unwrap();
    }

    #[test]
    fn a_new_member_follows_the_layout_of_the_list() {
        let add = |text| edited(text, |path| add_workspace_member(path, "web").unwrap());
        assert_eq!(
            add("[workspace]\nmembers = [\"app\"] # all\n"),
            "[workspace]\nmembers = [\"app\", \"web\"] # all\n"
        );
        assert_eq!(
            add("[workspace]\nmembers = [\n  \"app\",\n  # Shared.\n  \"lib\",\n]\n"),
            "[workspace]\nmembers = [\n  \"app\",\n  # Shared.\n  \"lib\",\n  \"web\",\n]\n"
        );
        assert_eq!(
            add("[workspace]\nmembers = []\n"),
            "[workspace]\nmembers = [\"web\"]\n"
        );
    }

    #[test]
    fn a_published_manifest_names_no_local_path() {
        let before = format!(
            "{PACKAGE}\n[dependencies]\ndb = {{ path = \"../db\", version = \"^1.0.0\" }}\n\n\
             [dev-dependencies.check]\npath = \"../check\"\n"
        );
        let text = without_dependency_paths(&before).unwrap().unwrap();
        assert!(!text.contains("path"), "{text}");
        let manifest = parse_manifest_text(&text).unwrap();
        assert_eq!(manifest.dependencies["db"].version_req(), "^1.0.0");
        assert_eq!(without_dependency_paths(PACKAGE).unwrap(), None);
    }
}
