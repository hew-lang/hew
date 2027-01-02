//! Whether some trait can make a file depend on a method that the file never
//! names.
//!
//! An impl that leaves a method out uses the type's own method of that name, so
//! an empty impl depends on methods it does not write. Only a trait that
//! declares a method with that name does this.

use rustc_hash::FxHashSet as HashSet;
use std::collections::BTreeMap;
use std::path::{Path, PathBuf};

use hew_analysis::RenameError;
use hew_parser::ast::{Item, TraitItem};

use super::proof::Names;
use super::{frontend_options, physical_path, Source};

/// Whether a trait that the project can reach declares a method with one of
/// the names. An import that leads nowhere counts as one that does.
pub(super) fn declare_method(
    names: &Names,
    sources: &BTreeMap<PathBuf, Source>,
    overlay: &hew_compile::SourceSet,
    pkg_paths: &[PathBuf],
) -> bool {
    let options = frontend_options(overlay, pkg_paths);
    // A declaration in the project already requires the full proof. Walk
    // the library only to classify an external import or rule out a match.
    let library = std::cell::LazyCell::new(|| {
        struct Library {
            paths: HashSet<PathBuf>,
            declared: bool,
        }
        let mut paths = HashSet::default();
        let mut declared = false;
        for root in options.std_roots() {
            // A root that is not there holds no traits.
            let _ = crate::server::workspace::for_each_hew_file(&root, |path| {
                paths.insert(physical_path(path));
                declared = declared
                    || std::fs::read_to_string(path).is_ok_and(|text| {
                        names.occur_in(&text) && declares(names, &hew_parser::parse(&text))
                    });
                Ok::<(), RenameError>(())
            });
        }
        Library { paths, declared }
    });
    let mut seen: HashSet<PathBuf> = sources.keys().cloned().collect();
    let mut waiting: Vec<PathBuf> = sources.keys().cloned().collect();
    while let Some(path) = waiting.pop() {
        let Some(text) = overlay
            .get(&path)
            .map(str::to_string)
            .or_else(|| std::fs::read_to_string(&path).ok())
        else {
            return true;
        };
        let parsed = hew_parser::parse(&text);
        if names.occur_in(&text) && declares(names, &parsed) {
            return true;
        }
        for (item, _) in &parsed.program.items {
            let Item::Import(import) = item else { continue };
            let found = match &import.file_path {
                Some(file) => path.parent().map(|directory| directory.join(file)),
                None => hew_compile::resolve_module_import(&path, &import.path, &options),
            };
            let Some(found) = found.map(|found| physical_path(&found)) else {
                return true;
            };
            if sources.contains_key(&found) {
                continue;
            }
            if library.declared {
                return true;
            }
            if library.paths.contains(&found) {
                continue;
            }
            // The files beside it can belong to the same module.
            for file in beside(&found) {
                if seen.insert(file.clone()) {
                    waiting.push(file);
                }
            }
        }
    }
    library.declared
}

/// Whether a trait in the file declares a method with one of the names. A
/// macro could write one.
fn declares(names: &Names, parsed: &hew_parser::ParseResult) -> bool {
    !parsed.errors.is_empty()
        || parsed.program.items.iter().any(|(item, _)| match item {
            Item::Trait(decl) => decl.items.iter().any(|item| {
                matches!(item, TraitItem::Method(method)
                    if [&names.old, &names.new].iter().any(|name| *name == method.name.name.as_str()))
            }),
            Item::Macro(_) | Item::MacroCall(_) => true,
            _ => false,
        })
}

/// A source file and the other sources in its directory.
fn beside(file: &Path) -> Vec<PathBuf> {
    let mut files = vec![file.to_path_buf()];
    if let Some(entries) = file.parent().and_then(|dir| std::fs::read_dir(dir).ok()) {
        files.extend(
            entries
                .filter_map(|entry| Some(physical_path(&entry.ok()?.path())))
                .filter(|path| path.extension().is_some_and(|extension| extension == "hew")),
        );
    }
    files
}
