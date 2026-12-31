//! The caller chooses the lifetime of a standard library. Source declarations
//! belong here. File admission and diagnostic order belong to
//! each traversal, even on a cache hit.

use std::collections::BTreeMap;
use std::hash::{Hash, Hasher};
use std::path::{Path, PathBuf};
use std::sync::{Arc, Mutex, OnceLock};

use hew_types::stdlib_loader::StdParse;

use crate::module_loader::{comparable_std_roots, ResolvedImport};
use crate::source_set::SourceContent;
use crate::{FrontendOptions, SourceSet};

#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
enum Mode {
    Native,
    Wasm,
    WasmModule,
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

/// Identifies the source namespace, editor buffers, pointer width and mode.
/// Disk contents belong to the individual module revisions within this key.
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
    Disk,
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
                self.0.insert(path, Text::Disk);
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
            mode: if self.target.wasm_module_host {
                Mode::WasmModule
            } else if self.target.is_wasm_target() {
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

    /// Reserve identities from the directory inventory. File contents are
    /// admitted on demand, once per reached file in each request.
    #[must_use]
    pub fn std_key(&self) -> StdKey {
        self.selection().snapshot()
    }

    /// Start from a std that the caller keeps. A value for any other key
    /// is a cache miss, including after an edit or a change of target.
    /// Each request checks the bytes of reached files, even for a retained key.
    pub fn use_std(&mut self, get: impl FnOnce(&StdKey) -> Arc<CheckedStd>) {
        let key = self.std_key();
        let value = get(&key);
        self.documents.retained_std = (value.key() == &key).then_some(value);
    }

    pub(crate) fn selected_std(&self, key: &StdKey, retain: bool) -> Arc<CheckedStd> {
        self.documents
            .retained_std
            .as_ref()
            .filter(|std| std.key() == key)
            .cloned()
            .unwrap_or_else(|| {
                let mut standard = CheckedStd::build(key);
                if !retain {
                    standard.library = Arc::new(hew_types::check::Library::single_use());
                }
                Arc::new(standard)
            })
    }

    pub(crate) fn admit(&mut self, retain: bool) {
        let standard = self.selected_std(&self.std_key(), retain);
        self.documents = self.documents.for_frontend();
        self.documents.std_reads = (0..standard.key.disk.0.len())
            .map(|_| OnceLock::new())
            .collect();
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

/// One current revision per path. A request pins the files it admits, so a
/// later edit cannot change a graph already being checked on another thread.
#[derive(Debug)]
enum FileSlot {
    Fixed(Box<StdFile>),
    Disk {
        index: usize,
        latest: Mutex<Option<Arc<StdFile>>>,
    },
}

#[derive(Debug)]
struct Prelude {
    sources: Vec<Arc<str>>,
    declarations: Arc<hew_types::check::PreludeDeclarations>,
}

/// The standard library, shared across threads. Each published revision is immutable.
#[derive(Debug)]
pub struct CheckedStd {
    key: StdKey,
    pub(crate) prelude: Arc<hew_types::check::EmbeddedPrelude>,
    files: BTreeMap<PathBuf, FileSlot>,
    declarations: Mutex<Option<Prelude>>,
    library: Arc<hew_types::check::Library>,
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
            declarations: Mutex::default(),
            library: Arc::default(),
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
                    Some((path.clone(), FileSlot::fixed(Arc::clone(source))))
                })
                .chain(
                    key.disk
                        .0
                        .iter()
                        .chain(&key.selection.sources.0)
                        .enumerate()
                        .filter_map(|(index, (path, text))| {
                            let slot = match text {
                                Text::Disk => FileSlot::Disk {
                                    index,
                                    latest: Mutex::default(),
                                },
                                Text::Source(text) => FileSlot::fixed(Arc::clone(text)),
                                Text::Link(_) | Text::Prepared(_) => return None,
                                Text::Bytes(bytes) => {
                                    FileSlot::fixed(Arc::from(std::str::from_utf8(bytes).ok()?))
                                }
                            };
                            Some((path.clone(), slot))
                        }),
                )
                .collect(),
        }
    }

    /// The frontend can also check a supplied graph or a std source directly.
    /// Only the resolver's actual implicit imports project this prefix. Never
    /// treat the spelling of a module as authority over a user declaration.
    pub(crate) fn implicit_declarations(
        &self,
        documents: &SourceSet,
        graph: &hew_parser::module::ModuleGraph,
    ) -> Option<Arc<hew_types::check::PreludeDeclarations>> {
        use hew_parser::module::ModulePath;
        use hew_types::stdlib_authority::IMPLICIT_PRELUDE_STD_SOURCES;
        let sources = IMPLICIT_PRELUDE_STD_SOURCES.map(|(leaf, _)| {
            let relative = PathBuf::from("std").join(format!("{leaf}.hew"));
            let (path, _) = self
                .key
                .selection
                .roots
                .iter()
                .find_map(|root| self.files.get_key_value(&root.join(&relative)))?;
            let module = graph.modules.get(&ModulePath::new(["std", leaf]))?;
            if module.source_paths.first()? != path {
                return None;
            }
            Some((leaf, path, documents.std_file(path)?))
        });
        if sources.iter().any(Option::is_none) {
            return None;
        }
        let mut current = self
            .declarations
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        let revisions = sources
            .iter()
            .flatten()
            .map(|(_, _, file)| Arc::clone(&file.source))
            .collect::<Vec<_>>();
        if let Some(prelude) = &*current {
            if prelude
                .sources
                .iter()
                .zip(&revisions)
                .all(|(a, b)| Arc::ptr_eq(a, b))
            {
                return Some(Arc::clone(&prelude.declarations));
            }
        }
        let declarations = Arc::new(hew_types::check::PreludeDeclarations::new(
            self.key.selection.filesystem,
            self.files.keys().cloned().collect(),
            sources
                .into_iter()
                .flatten()
                .map(|(leaf, path, file)| (leaf, path, file.authored_items())),
        ));
        *current = Some(Prelude {
            sources: revisions,
            declarations: Arc::clone(&declarations),
        });
        Some(declarations)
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
    declarations: OnceLock<Arc<hew_types::check::ModuleDeclarations>>,
    // Lock only the first file in a cold walk. Nested edges may form
    // cycles and must never wait on a second writer.
    pub resolving: Mutex<()>,
    pub resolved: Mutex<Option<Arc<StdImport>>>,
    macro_syntax: OnceLock<bool>,
    pub scans: Arc<hew_types::check::SourceScans>,
    pub physical: OnceLock<hew_mir::physical::PhysicalSourceFile>,
    pub line_starts: OnceLock<Vec<usize>>,
    pub display: OnceLock<String>,
}

impl StdFile {
    pub fn new(source: Arc<str>) -> Self {
        Self {
            source,
            ..Self::default()
        }
    }

    // An attribute can replace the entire declaration, including its span.
    // Its expansion belongs to the program's syntax contexts.
    fn authored_items(
        &self,
    ) -> impl Iterator<Item = (usize, &hew_parser::ast::Spanned<hew_parser::ast::Item>)> {
        let expands = self.needs_expansion();
        self.parse()
            .items
            .iter()
            .enumerate()
            .filter(move |(_, (item, span))| {
                !expands
                    || (!hew_expand::item_contains_macro_syntax(item)
                        && self.source.get(span.clone()).is_some_and(|text| {
                            !hew_expand::source_contains_non_builtin_attribute(text)
                        }))
            })
    }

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

impl FileSlot {
    fn fixed(source: Arc<str>) -> Self {
        Self::Fixed(Box::new(StdFile::new(source)))
    }
}

impl SourceSet {
    pub(crate) fn library_declarations(
        &self,
        checker: &mut hew_types::Checker,
        graph: &hew_parser::module::ModuleGraph,
    ) {
        let Some(standard) = &self.standard else {
            return;
        };
        let Some(prelude) = standard.implicit_declarations(self, graph) else {
            return;
        };
        checker.set_prelude_declarations(prelude);
        let mut sources = BTreeMap::new();
        for module in graph.modules.values() {
            if module.id == graph.root {
                continue;
            }
            for path in &module.source_paths {
                if let Some(file) = self.std_file(path) {
                    sources.insert(path.clone(), Arc::clone(&file.source));
                }
            }
            if let Some(path) = module.source_paths.first() {
                if let Some(file) = self.std_file(path) {
                    checker.add_library_file(path, file.authored_items(), &file.declarations);
                }
            }
        }
        if graph
            .modules
            .get(&graph.root)
            .is_some_and(|module| !module.source_paths.is_empty())
        {
            checker.set_library(Arc::clone(&standard.library), sources);
        }
    }

    pub(crate) fn std_file(&self, path: &Path) -> Option<&StdFile> {
        match self.standard.as_ref()?.files.get(path)? {
            FileSlot::Fixed(file) => Some(file),
            FileSlot::Disk { index, latest } => self.std_reads[*index]
                .get_or_init(|| {
                    let source = std::fs::read_to_string(path).ok()?;
                    let mut current = latest
                        .lock()
                        .unwrap_or_else(std::sync::PoisonError::into_inner);
                    if let Some(file) = &*current {
                        if file.source.as_ref() == source {
                            return Some(Arc::clone(file));
                        }
                    }
                    let file = Arc::new(StdFile::new(source.into()));
                    *current = Some(Arc::clone(&file));
                    Some(file)
                })
                .as_deref(),
        }
    }

    pub(crate) fn std_import(&self, path: &Path) -> Option<Arc<StdImport>> {
        let import = self
            .std_file(path)?
            .resolved
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .clone()?;
        import.current(self).then_some(import)
    }
}

/// A resolved item can contain the items of its imports. Reuse the complete
/// walk only when every source, including directory peers, still matches.
#[derive(Debug)]
pub(crate) struct StdImport {
    pub source: Arc<str>,
    pub module: ResolvedImport,
    pub edges: Vec<(PathBuf, Arc<StdImport>)>,
}

impl StdImport {
    fn current(&self, documents: &SourceSet) -> bool {
        self.edges.iter().all(|(path, edge)| {
            documents
                .std_file(path)
                .is_some_and(|file| Arc::ptr_eq(&file.source, &edge.source))
                && edge.current(documents)
        })
    }
}
