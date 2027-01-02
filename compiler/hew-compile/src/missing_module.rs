//! What to say about an import that no file answers.

use std::path::{Path, PathBuf};

use hew_parser::module::ModulePath;
use hew_types::error::find_similar;
use hew_types::module_registry::ModuleAnchor;

use crate::diagnostics::portable_path;
use crate::module_loader::{
    declared_dependency, import_segments, misnamed_hew_std_cause, module_forms, package_relative,
    repeats_last_segment, source_files_in, CandidateRoot, ImportResolutionContext,
};
use crate::source_set::{resolve_candidate, SourceSet};

/// The message and `help:` lines of a failed import.
pub(crate) struct MissingModule {
    pub(crate) message: String,
    pub(crate) help: Vec<String>,
}

impl MissingModule {
    fn new(message: String, help: Option<String>) -> Self {
        Self {
            message,
            help: help.into_iter().collect(),
        }
    }
}

/// Explain why `path`, imported by `importer`, was not found: in the standard
/// library, the importer's own package, a declared dependency, or anywhere.
pub(crate) fn missing_module(
    importer: &Path,
    path: &hew_parser::ast::Path,
    anchor: &ModuleAnchor,
    ctx: &ImportResolutionContext<'_>,
    std_roots: &[PathBuf],
    candidates: impl Iterator<Item = (PathBuf, CandidateRoot)>,
) -> MissingModule {
    let segments = import_segments(path);
    let module = segments.join(".");
    if segments.first() == Some(&"std") {
        return missing_std_module(&module, &segments, std_roots, ctx.documents);
    }
    if let ModuleAnchor::Package {
        dir,
        name: Some(package),
    } = anchor
    {
        if let Some(rest) = package_relative(path, package) {
            let rest = rest
                .iter()
                .map(|(segment, _)| segment.name.as_str())
                .collect::<Vec<_>>();
            return missing_in_package(&module, &package.dotted(), dir, &rest, ctx.documents);
        }
    }
    if let Some(dependency) = declared_dependency(ctx.manifest_deps, &segments) {
        let dir = ctx
            .project_dir
            .join(".hew/packages")
            .join(segments[..dependency].iter().collect::<PathBuf>());
        let package = segments[..dependency].join(".");
        if dir.is_dir() {
            return missing_in_package(
                &module,
                &package,
                &dir,
                &segments[dependency..],
                ctx.documents,
            );
        }
        return MissingModule::new(
            format!("module `{module}` not found: dependency `{package}` is not installed"),
            Some("run `hew pkg install`".to_string()),
        );
    }

    let in_package = ctx.manifest_deps.is_some();
    let message = if in_package {
        let package = match anchor {
            ModuleAnchor::Package {
                name: Some(name), ..
            } => format!("package `{}`", name.dotted()),
            _ => "this package".to_string(),
        };
        format!(
            "module `{module}` not found: it is not in {package}, and hew.toml declares no \
             dependency with that name"
        )
    } else {
        let importer_dir = importer.parent().unwrap_or(Path::new("."));
        let installed = ctx.project_dir.join(".hew/packages");
        let mut tried = Vec::new();
        for (candidate, _) in candidates.filter(|(candidate, root)| {
            *root != CandidateRoot::Dependency || !candidate.starts_with(&installed)
        }) {
            let shown = portable_path(candidate.strip_prefix(importer_dir).unwrap_or(&candidate));
            if !tried.contains(&shown) {
                tried.push(shown);
            }
        }
        format!("module `{module}` not found (tried: {})", tried.join(", "))
    };
    let mut help = misplaced_module_help(importer, anchor, &segments, ctx);
    if help.is_empty() {
        help.extend(
            [
                Some(importer.parent().unwrap_or(Path::new("."))),
                package_dir(anchor),
            ]
            .into_iter()
            .flatten()
            .find_map(|dir| {
                let folder = dir.join(segments.iter().collect::<PathBuf>());
                folder_help(&module, modules_in(&folder, ctx.documents))
            })
            .or_else(|| {
                similar_module(importer, anchor, &segments, ctx, std_roots)
                    .map(|similar| format!("did you mean `{similar}`?"))
            })
            .or_else(|| {
                in_package.then(|| format!("if it is a package, add it with `hew add {module}`"))
            }),
        );
    }
    MissingModule { message, help }
}

/// Explain why `import "file.hew"` found nothing at `resolved`.
pub(crate) fn missing_file(
    file_path: &str,
    resolved: &Path,
    documents: &SourceSet,
) -> MissingModule {
    let help = resolved
        .parent()
        .zip(resolved.file_name())
        .and_then(|(dir, name)| {
            let names = source_files_in(dir, documents)
                .iter()
                .filter_map(|path| Some(path.file_name()?.to_str()?.to_string()))
                .collect::<Vec<_>>();
            let similar = find_similar(name.to_str()?, names.iter().map(String::as_str))
                .into_iter()
                .next()?;
            let written = match file_path.rsplit_once('/') {
                Some((dir, _)) => format!("{dir}/{similar}"),
                None => similar,
            };
            Some(format!("did you mean `\"{written}\"`?"))
        });
    MissingModule::new(format!("imported file `{file_path}` not found"), help)
}

fn missing_std_module(
    module: &str,
    segments: &[&str],
    std_roots: &[PathBuf],
    documents: &SourceSet,
) -> MissingModule {
    if std_roots.is_empty() {
        // The toolchain's whole standard library is missing, not this module.
        let probed = hew_types::module_registry::compiler_stdlib_root_candidates()
            .iter()
            .map(|root| portable_path(&root.join("std")))
            .collect::<Vec<_>>()
            .join(", ");
        return MissingModule::new(
            format!(
                "std not found: module `{module}` needs the toolchain's standard library \
                 (tried: {probed})"
            ),
            Some("set HEW_STD to a std/ directory".to_string()),
        );
    }
    let help = misnamed_hew_std_cause()
        .or_else(|| {
            let inside = std_modules(std_roots, documents)
                .iter()
                .map(ModulePath::dotted)
                .filter_map(|name| Some(name.strip_prefix(module)?.strip_prefix('.')?.to_string()))
                .filter(|name| !name.contains('.'))
                .collect();
            folder_help(module, inside)
        })
        .or_else(|| {
            nearest_std_module(segments.last()?, std_roots, documents)
                .map(|nearest| format!("did you mean `{nearest}`?"))
        });
    MissingModule::new(
        format!("module `{module}` not found in the standard library"),
        help,
    )
}

/// The help for an import that names a folder: which modules are in it.
fn folder_help(module: &str, mut inside: Vec<String>) -> Option<String> {
    const SHOWN: usize = 6;
    inside.sort();
    inside.dedup();
    let first = inside.first()?;
    let listed = inside
        .iter()
        .take(SHOWN)
        .map(|name| format!("`{name}`"))
        .collect::<Vec<_>>()
        .join(", ");
    let more = match inside.len().saturating_sub(SHOWN) {
        0 => String::new(),
        more => format!(" and {more} more"),
    };
    Some(format!(
        "`{module}` is a folder of modules ({listed}{more}); import one of them, such as \
         `{module}.{first}`"
    ))
}

/// `module` names `rest` below the package `package` in `dir`, which has no
/// such file.
fn missing_in_package(
    module: &str,
    package: &str,
    dir: &Path,
    rest: &[&str],
    documents: &SourceSet,
) -> MissingModule {
    if rest.is_empty() {
        let leaf = package.rsplit('.').next().unwrap_or(package);
        return MissingModule::new(
            format!("module `{module}` not found: package `{package}` has no `{leaf}.hew`"),
            Some(format!(
                "a package is imported by its name through `{leaf}.hew`; create it, or import \
                 one of the package's modules, such as `{package}.name`"
            )),
        );
    }
    let [(directory_form, _), (flat_form, _)] = module_forms(Path::new(""), rest);
    MissingModule::new(
        format!(
            "module `{module}` not found: package `{package}` has no `{}` or `{}`",
            portable_path(&flat_form),
            portable_path(&directory_form),
        ),
        folder_help(
            module,
            modules_in(&dir.join(rest.iter().collect::<PathBuf>()), documents),
        )
        .or_else(|| {
            nearest_module(dir, rest, documents)
                .map(|nearest| format!("did you mean `{package}.{}`?", nearest.join(".")))
        }),
    )
}

fn package_dir(anchor: &ModuleAnchor) -> Option<&Path> {
    match anchor {
        ModuleAnchor::Package { dir, .. } => Some(dir),
        _ => None,
    }
}

/// The module that a misspelled or shortened import most likely means.
fn similar_module(
    importer: &Path,
    anchor: &ModuleAnchor,
    segments: &[&str],
    ctx: &ImportResolutionContext<'_>,
    std_roots: &[PathBuf],
) -> Option<String> {
    // `import json;` for `std.encoding.json`.
    if let [name] = segments {
        if let Some(module) = std_module_named(name, std_roots, ctx.documents) {
            return Some(module);
        }
    }
    let importer_dir = importer.parent().unwrap_or(Path::new("."));
    let package_dir = package_dir(anchor).filter(|dir| *dir != importer_dir);
    if let Some(module) = std::iter::once(importer_dir)
        .chain(package_dir)
        .find_map(|dir| nearest_module(dir, segments, ctx.documents))
    {
        return Some(module.join("."));
    }
    // A misspelled dependency keeps the rest of the path that follows it.
    ctx.manifest_deps?.iter().find_map(|dependency| {
        let length = dependency.split('.').count();
        let written = segments.get(..length)?.join(".");
        find_similar(&written, [dependency.as_str()])
            .into_iter()
            .next()
            .map(|dependency| {
                std::iter::once(dependency.as_str())
                    .chain(segments[length..].iter().copied())
                    .collect::<Vec<_>>()
                    .join(".")
            })
    })
}

/// The module below `base` whose path differs from `segments` by a typo. It
/// lists one directory for each segment.
fn nearest_module(base: &Path, segments: &[&str], documents: &SourceSet) -> Option<Vec<String>> {
    let mut dir = base.to_path_buf();
    let mut nearest = Vec::new();
    for (index, segment) in segments.iter().enumerate() {
        let names = if index + 1 == segments.len() {
            modules_in(&dir, documents)
        } else {
            directories_in(&dir, documents)
        };
        let name = if names.iter().any(|name| name == segment) {
            (*segment).to_string()
        } else {
            find_similar(segment, names.iter().map(String::as_str))
                .into_iter()
                .next()?
        };
        dir.push(&name);
        nearest.push(name);
    }
    (nearest != segments).then_some(nearest)
}

/// The modules directly in `dir`: its files, and directories with an entry.
fn modules_in(dir: &Path, documents: &SourceSet) -> Vec<String> {
    hew_files_in(dir, documents)
        .filter(|name| !name.ends_with("_test"))
        .chain(directories_in(dir, documents).into_iter().filter(|name| {
            let entry = dir.join(name).join(name).with_extension("hew");
            resolve_candidate(documents, &entry).is_some()
        }))
        .collect()
}

/// The names of the Hew files in `dir`, without their extension.
fn hew_files_in(dir: &Path, documents: &SourceSet) -> impl Iterator<Item = String> {
    source_files_in(dir, documents)
        .into_iter()
        .filter(|path| path.extension().is_some_and(|ext| ext == "hew"))
        .filter_map(|path| Some(path.file_stem()?.to_str()?.to_string()))
}

fn directories_in(dir: &Path, documents: &SourceSet) -> Vec<String> {
    if !documents.uses_filesystem() {
        return documents.directories_in(dir);
    }
    std::fs::read_dir(dir)
        .into_iter()
        .flatten()
        .flatten()
        .filter(|entry| entry.path().is_dir())
        .filter_map(|entry| entry.file_name().into_string().ok())
        .filter(|name| !name.starts_with('.'))
        .collect()
}

/// The closest existing `std` module to a mistyped import's last path
/// segment: an exact leaf match (`std.server` -> `std.net.http.server`, a missed or
/// mis-nested path segment) when one exists, else a near-miss typo
/// (`std.servr` -> `std.net.http.server`).
///
/// Near-miss matching compares leaf names, since whole dotted paths differ by
/// more than [`find_similar`]'s threshold. The exact leaf match is checked
/// first because `find_similar` filters exact matches out.
fn nearest_std_module(
    leaf: &str,
    search_paths: &[PathBuf],
    documents: &SourceSet,
) -> Option<String> {
    let modules = std_modules(search_paths, documents);
    if let Some(exact) = modules.iter().find(|module| module_leaf(module) == leaf) {
        return Some(exact.dotted());
    }
    let best_leaf = find_similar(leaf, modules.iter().map(module_leaf))
        .into_iter()
        .next()?;
    modules
        .iter()
        .find(|module| module_leaf(module) == best_leaf)
        .map(ModulePath::dotted)
}

/// The `std` module that a bare name stands for, preferring the ones that
/// newcomers reach for when several share it.
fn std_module_named(name: &str, search_paths: &[PathBuf], documents: &SourceSet) -> Option<String> {
    hew_types::error::unimported_std_module(name)
        .map(str::to_string)
        .or_else(|| {
            std_modules(search_paths, documents)
                .iter()
                .find(|module| module_leaf(module) == name)
                .map(ModulePath::dotted)
        })
}

fn module_leaf(module: &ModulePath) -> &str {
    module.segments.last().map_or("", |leaf| leaf.as_str())
}

/// Suggested `std.…` module paths below the roots. Runs only on a failed import, so
/// it is not cached.
fn std_modules(search_paths: &[PathBuf], documents: &SourceSet) -> Vec<ModulePath> {
    let mut modules = Vec::new();
    for root in search_paths {
        collect_module_names_at(
            &root.join("std"),
            documents,
            &mut vec!["std".to_string()],
            &mut modules,
        );
    }
    modules.retain(|module| hew_types::module_registry::suggest_module_import(&module.dotted()));
    // Directory order differs between file systems.
    modules.sort();
    modules
}

/// Recognizes the same two entry-file shapes as the import resolver
/// (`<dir>/<dir-name>.hew` and flat `<name>.hew`).
fn collect_module_names_at(
    dir: &Path,
    documents: &SourceSet,
    segments: &mut Vec<String>,
    out: &mut Vec<ModulePath>,
) {
    for name in directories_in(dir, documents) {
        let inside = dir.join(&name);
        segments.push(name);
        collect_module_names_at(&inside, documents, segments, out);
        segments.pop();
    }
    for stem in hew_files_in(dir, documents) {
        if segments.last() == Some(&stem) {
            // `<dir>/<dir-name>.hew` — the directory's own canonical entry.
            out.push(ModulePath::new(segments.iter()));
        } else {
            // A flat file: its own name is the trailing path segment.
            segments.push(stem);
            out.push(ModulePath::new(segments.iter()));
            segments.pop();
        }
    }
}

/// How to reach a module that exists where the import does not look: a
/// directory module beside a file that belongs to no package, or a module in
/// a parent directory of the importing file.
fn misplaced_module_help(
    importer: &Path,
    anchor: &ModuleAnchor,
    segments: &[&str],
    ctx: &ImportResolutionContext<'_>,
) -> Vec<String> {
    let importer_dir = importer.parent().unwrap_or(Path::new("."));
    let [(directory_form, _), (flat_form, _)] = module_forms(Path::new(""), segments);
    let source_module = segments.join(".");
    if matches!(anchor, ModuleAnchor::Loose)
        && resolve_candidate(ctx.documents, &importer_dir.join(&directory_form)).is_some()
    {
        return vec![
            format!(
                "{} forms a directory module, and directory modules belong to a package",
                portable_path(&directory_form)
            ),
            format!(
                "run `hew init` in this directory, or import `{source_module}.{}` for the entry \
                 file alone",
                segments.last().copied().unwrap_or_default(),
            ),
        ];
    }
    let Some(found) = importer_dir.ancestors().skip(1).find_map(|dir| {
        [&directory_form, &flat_form]
            .into_iter()
            .map(|form| dir.join(form))
            .find(|candidate| resolve_candidate(ctx.documents, candidate).is_some())
    }) else {
        return Vec::new();
    };
    let reach = match anchor {
        ModuleAnchor::Package {
            dir,
            name: Some(package),
        } if found.starts_with(dir) => {
            let below = found.strip_prefix(dir).unwrap_or(&found).with_extension("");
            let mut module = package
                .segments
                .iter()
                .map(|segment| segment.as_str())
                .collect::<Vec<_>>();
            let below = below
                .iter()
                .filter_map(|segment| segment.to_str())
                .collect::<Vec<_>>();
            // `dir/dir.hew` is reached as `dir`.
            let below = if repeats_last_segment(&below) {
                &below[..below.len() - 1]
            } else {
                &below[..]
            };
            if below != [module.last().copied().unwrap_or_default()] {
                module.extend(below);
            }
            format!("import `{}` names it through the package", module.join("."))
        }
        _ => "imports are relative to the importing file; a package (`hew init`) names its \
              modules from its root"
            .to_string(),
    };
    vec![
        format!(
            "`{}` is in a parent directory of the importing file",
            portable_path(&found)
        ),
        reach,
    ]
}
