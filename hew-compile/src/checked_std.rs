//! The caller chooses the lifetime of a standard library. Only source facts
//! belong here. In particular, file admission and diagnostic order belong to
//! each traversal, even on a cache hit.

use std::collections::BTreeMap;
use std::hash::{Hash, Hasher};
use std::path::{Path, PathBuf};
use std::sync::{Arc, OnceLock};

use hew_types::stdlib_loader::StdParse;

use crate::module_loader::{comparable_std_roots, ResolvedImport};
use crate::source_set::SourceContent;
use crate::{FrontendOptions, SourceSet};

#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
enum Mode {
    Native,
    Wasm,
    Sandbox,
}

/// A static source table has one identity for the lifetime of the process.
/// The source paths still depend on where the host mounted the table.
#[derive(Debug)]
pub(crate) struct Embedded {
    table: &'static [(&'static str, &'static str)],
    roots: Vec<PathBuf>,
    pub files: BTreeMap<PathBuf, SourceContent>,
}

impl PartialEq for Embedded {
    fn eq(&self, other: &Self) -> bool {
        std::ptr::eq(self.table, other.table) && self.roots == other.roots
    }
}
impl Eq for Embedded {}
impl Hash for Embedded {
    fn hash<H: Hasher>(&self, state: &mut H) {
        std::ptr::hash(self.table, state);
        self.roots.hash(state);
    }
}

/// What decides the checked std: its exact sources, pointer width and mode.
#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub struct StdKey {
    selection: Selection,
    disk: Arc<Sources>,
}

/// A caller can edit any public field on `FrontendOptions`, including replacing
/// its entire document set. Reconstruct this projection at admission, after
/// applying the root buffer, before exposing any shared files to the loader.
#[derive(Clone, Debug, PartialEq, Eq, Hash)]
struct Selection {
    roots: Vec<PathBuf>,
    filesystem: bool,
    width: hew_types::PointerWidth,
    mode: Mode,
    sources: Arc<Sources>,
    embedded: Option<Arc<Embedded>>,
}

// Equality compares bytes, never file dates, including for same-size editor
// replacements. Hash only a discriminator. A caller normally holds one version
// per root and target, and the per-file SHA-256 belongs to first admission.
#[derive(Default, Debug, PartialEq, Eq)]
struct Sources(BTreeMap<PathBuf, Text>);

impl Hash for Sources {
    fn hash<H: Hasher>(&self, state: &mut H) {
        self.0.len().hash(state);
    }
}

#[derive(Debug, PartialEq, Eq)]
enum Text {
    Source(Arc<str>),
    Link(PathBuf),
    Bytes(Arc<[u8]>),
    Prepared(Arc<str>),
}

impl Sources {
    fn directory(&mut self, dir: &Path) {
        let Ok(entries) = std::fs::read_dir(dir) else {
            return;
        };
        for entry in entries.flatten() {
            let Ok(kind) = entry.file_type() else {
                continue;
            };
            let path = entry.path();
            if kind.is_dir() {
                self.directory(&path);
            } else if kind.is_symlink() {
                // Retargeting a link can change a resolved edge even if both
                // targets are already in the inventory. Never traverse cycles.
                if let Ok(target) = std::fs::read_link(&path) {
                    self.0.insert(path, Text::Link(target));
                }
            } else if kind.is_file() && path.extension().is_some_and(|ext| ext == "hew") {
                if let Ok(bytes) = std::fs::read(&path) {
                    let text = match String::from_utf8(bytes) {
                        Ok(text) => Text::Source(text.into()),
                        Err(error) => Text::Bytes(error.into_bytes().into()),
                    };
                    self.0.insert(path, text);
                }
            }
        }
    }
}

impl FrontendOptions {
    /// Supply a compiled-in std to an in-memory host. Explicit documents
    /// always win, including buffers opened before mounting the library.
    pub fn embed_std(&mut self, table: &'static [(&'static str, &'static str)]) {
        if self.documents.uses_filesystem() {
            return;
        }
        let roots = comparable_std_roots(&self.std_roots(), &self.documents);
        let mut files = BTreeMap::new();
        for (path, text) in table {
            let relative = crate::compile_time::normalize(Path::new(path));
            if !relative.starts_with("std") {
                continue;
            }
            let text = SourceContent::Text(Arc::from(*text));
            for root in &roots {
                files.insert(root.join(&relative), text.clone());
            }
        }
        self.documents.embedded = Some(Arc::new(Embedded {
            table,
            roots,
            files,
        }));
    }

    fn selection(&self) -> Selection {
        let roots = comparable_std_roots(&self.std_roots(), &self.documents);
        let filesystem = self.documents.uses_filesystem();
        let mut sources = Sources::default();
        for root in &roots {
            let directory = root.join("std");
            let directory = if filesystem {
                directory.canonicalize().unwrap_or(directory)
            } else {
                directory
            };
            for (path, content) in self
                .documents
                .sources
                .range(directory.clone()..)
                .take_while(|(path, _)| path.starts_with(&directory))
            {
                if path.extension().is_none_or(|ext| ext != "hew") {
                    continue;
                }
                let source = match content {
                    SourceContent::Text(text) => Text::Source(Arc::clone(text)),
                    SourceContent::Bytes(bytes) => Text::Bytes(Arc::clone(bytes)),
                    SourceContent::Prepared { source, .. } => Text::Prepared(Arc::clone(source)),
                };
                sources.0.insert(path.clone(), source);
            }
        }
        Selection {
            roots,
            filesystem,
            width: self.target.pointer_width(),
            mode: if self.target.is_wasm_target() {
                Mode::Wasm
            } else if self.target.sandbox {
                Mode::Sandbox
            } else {
                Mode::Native
            },
            sources: Arc::new(sources),
            embedded: self.documents.embedded.clone(),
        }
    }

    /// Take an immutable snapshot of the selected standard library. A new
    /// request observes disk changes even when timestamps and sizes coincide.
    #[must_use]
    pub fn std_key(&self) -> StdKey {
        self.selection().snapshot()
    }

    /// Start from a std that the caller keeps. A value for any other key
    /// is a cache miss, including after an edit or a change of target.
    /// This pins the selected disk snapshot. Call again to see disk edits.
    /// A [`crate::SourceAnalysisBatch`] refreshes that snapshot for each root.
    pub fn use_std(&mut self, get: impl FnOnce(&StdKey) -> Arc<CheckedStd>) {
        let key = self.std_key();
        let value = get(&key);
        self.documents.retained_std = (value.key() == &key).then_some(value);
    }

    pub(crate) fn selected_std(&self) -> Arc<CheckedStd> {
        let selection = self.selection();
        self.documents
            .retained_std
            .as_ref()
            .filter(|std| std.key.selection == selection)
            .cloned()
            .unwrap_or_else(|| Arc::new(CheckedStd::build(&selection.snapshot())))
    }

    pub(crate) fn admit(&mut self) {
        let standard = self.selected_std();
        self.documents = self.documents.for_frontend();
        self.documents.standard = Some(standard);
    }
}

impl Selection {
    fn snapshot(self) -> StdKey {
        let mut disk = Sources::default();
        if self.filesystem {
            for root in &self.roots {
                let dir = root.join("std");
                disk.directory(&dir.canonicalize().unwrap_or(dir));
            }
            for path in self.sources.0.keys() {
                disk.0.remove(path);
            }
        }
        StdKey {
            selection: self,
            disk: Arc::new(disk),
        }
    }
}

/// The standard library, analysed once. Immutable and shared across threads.
#[derive(Debug)]
pub struct CheckedStd {
    key: StdKey,
    pub(crate) prelude: Arc<hew_types::check::EmbeddedPrelude>,
    files: BTreeMap<PathBuf, StdFile>,
    // A single writer for cold import walks. Locking each edge separately
    // would deadlock on opposite traversals of an erroneous cycle.
    pub(crate) resolving: std::sync::Mutex<()>,
}

const _: fn() = || {
    fn send_sync<T: Send + Sync>() {}
    send_sync::<CheckedStd>();
};

impl CheckedStd {
    /// A std with errors is a value too. Only the files reached from a
    /// program are parsed and their errors are reported to that program.
    #[must_use]
    pub fn build(key: &StdKey) -> Self {
        Self {
            key: key.clone(),
            prelude: Arc::default(),
            resolving: std::sync::Mutex::new(()),
            files: key
                .selection
                .embedded
                .iter()
                .flat_map(|embedded| embedded.files.iter())
                .filter_map(|(path, content)| {
                    if key.selection.sources.0.contains_key(path) {
                        return None;
                    }
                    let SourceContent::Text(source) = content else {
                        return None;
                    };
                    Some((
                        path.clone(),
                        StdFile {
                            source: Arc::clone(source),
                            ..StdFile::default()
                        },
                    ))
                })
                .chain(
                    key.disk
                        .0
                        .iter()
                        .chain(&key.selection.sources.0)
                        .filter_map(|(path, text)| {
                            let source = match text {
                                Text::Source(text) => Arc::clone(text),
                                Text::Link(_) | Text::Prepared(_) => return None,
                                Text::Bytes(bytes) => Arc::from(std::str::from_utf8(bytes).ok()?),
                            };
                            Some((
                                path.clone(),
                                StdFile {
                                    source,
                                    ..StdFile::default()
                                },
                            ))
                        }),
                )
                .collect(),
        }
    }

    #[must_use]
    pub fn key(&self) -> &StdKey {
        &self.key
    }
}

#[derive(Default, Debug)]
pub(crate) struct StdFile {
    pub source: Arc<str>,
    pub fingerprint: OnceLock<String>,
    pub parsed: OnceLock<StdParse>,
    pub resolved: OnceLock<StdImport>,
    macro_syntax: OnceLock<bool>,
    pub scans: Arc<hew_types::check::SourceScans>,
    pub physical: OnceLock<hew_mir::physical::PhysicalSourceFile>,
    pub line_starts: OnceLock<Vec<usize>>,
    pub display: OnceLock<String>,
}

impl StdFile {
    pub fn needs_expansion(&self) -> bool {
        *self.macro_syntax.get_or_init(|| {
            hew_expand::source_contains_non_builtin_attribute(&self.source)
                || self
                    .parse()
                    .items
                    .iter()
                    .any(|(item, _)| hew_expand::item_contains_macro_syntax(item))
        })
    }

    pub fn parse(&self) -> &StdParse {
        self.parsed
            .get_or_init(|| StdParse::new(Arc::clone(&self.source)))
    }
}

impl SourceSet {
    pub(crate) fn std_file(&self, path: &Path) -> Option<&StdFile> {
        self.standard.as_ref()?.files.get(path)
    }
}

/// Direct dependencies in admission order, including directory peers.
/// Replaying this walk preserves diamond deduplication and warning order.
#[derive(Debug)]
pub(crate) struct StdImport {
    pub module: ResolvedImport,
    pub edges: Vec<PathBuf>,
}
