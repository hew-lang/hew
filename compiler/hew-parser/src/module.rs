//! Module graph types for the Hew compiler.
//!
//! Represents the structure of a multi-module compilation: each source file
//! becomes a [`Module`], and the edges between them (imports) form a
//! [`ModuleGraph`].  The graph carries a topological ordering so that
//! downstream passes can process modules in dependency order.

use rustc_hash::{FxHashMap as HashMap, FxHashSet as HashSet};
use std::collections::BTreeMap;
use std::fmt;
use std::path::{Path, PathBuf};

use serde::{Deserialize, Serialize};

use crate::ast::{ImportSpec, Item, Span, Spanned, Symbol};

// ── ModulePath ───────────────────────────────────────────────────────

/// A module's source path as interned segments (e.g. `std`, `net`, `http`
/// for `std.net.http`). This is the module graph's key; semantic module
/// identity is the checker's `ModulePath`.
///
/// Ordering follows segment spelling, so graph iteration and topological
/// seeding do not depend on interning order.
#[derive(Debug, Clone, Hash, Eq, PartialEq, Ord, PartialOrd, Serialize, Deserialize)]
pub struct ModulePath {
    pub segments: Vec<Symbol>,
}

impl ModulePath {
    /// The module path spelled by `segments`, as written in an import or
    /// derived from a source file's location.
    #[must_use]
    pub fn new<S: AsRef<str>>(segments: impl IntoIterator<Item = S>) -> Self {
        Self {
            segments: segments
                .into_iter()
                .map(|segment| Symbol::intern(segment.as_ref()))
                .collect(),
        }
    }

    /// Create a root module path (no segments).
    #[must_use]
    pub fn root() -> Self {
        Self {
            segments: Vec::new(),
        }
    }

    /// The segments joined with `.`, the spelling module sources are keyed by.
    #[must_use]
    pub fn dotted(&self) -> String {
        self.join(".")
    }

    /// The segments joined with `separator`; empty for the root.
    #[must_use]
    pub fn join(&self, separator: &str) -> String {
        self.segments
            .iter()
            .map(|segment| segment.as_str())
            .collect::<Vec<_>>()
            .join(separator)
    }
}

impl fmt::Display for ModulePath {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        if self.segments.is_empty() {
            write!(f, "(root)")
        } else {
            write!(f, "{}", self.join("::"))
        }
    }
}

// ── Module ───────────────────────────────────────────────────────────

/// A single module in the module graph.
#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub struct Module {
    pub id: ModulePath,
    /// Items defined directly in this module.
    pub items: std::sync::Arc<Vec<Spanned<Item>>>,
    /// Imports declared in this module.
    pub imports: Vec<ModuleImport>,
    /// Source file paths (one for single-file modules, multiple for directory modules).
    pub source_paths: Vec<PathBuf>,
    /// Module-level documentation.
    pub doc: Option<String>,
}

/// Every source a file-import chain rooted at `items` reaches.
///
/// A file import (`import "helper.hew";`) publishes its declarations into the
/// importing file, and a file it imports in turn publishes into that same
/// chain. The frontend flattens the whole chain into one namespace, so the
/// stages that must not lower those declarations a second time — the checker's
/// namespace choice and HIR's module-graph pass — ask this one walk which
/// sources the chain covers rather than each re-deriving a one-level answer.
#[must_use]
pub fn file_import_chain_sources(items: &[Spanned<Item>]) -> HashSet<PathBuf> {
    let mut sources = HashSet::default();
    collect_file_import_chain_sources(items, &mut sources);
    sources
}

fn collect_file_import_chain_sources(items: &[Spanned<Item>], sources: &mut HashSet<PathBuf>) {
    for (item, _) in items {
        let Item::Import(decl) = item else { continue };
        if decl.file_path.is_none() {
            continue;
        }
        let Some(resolved_items) = decl.resolved_items.as_ref() else {
            continue;
        };
        let mut fresh = false;
        for source in decl
            .resolved_source_paths
            .iter()
            .chain(decl.resolved_item_source_paths.iter())
        {
            fresh |= sources.insert(source.clone());
        }
        if fresh {
            collect_file_import_chain_sources(resolved_items, sources);
        }
    }
}

// ── ModuleImport ─────────────────────────────────────────────────────

/// A resolved import within a module.
#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub struct ModuleImport {
    pub target: ModulePath,
    pub spec: Option<ImportSpec>,
    pub span: Span,
}

// ── DuplicateModule ──────────────────────────────────────────────────

/// Error produced when a module is inserted into the graph more than once.
#[derive(Debug, Clone, PartialEq)]
pub struct DuplicateModule {
    /// The id of the module that was already present.
    pub id: ModulePath,
}

impl fmt::Display for DuplicateModule {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "duplicate module `{}`", self.id)
    }
}

impl std::error::Error for DuplicateModule {}

// ── CycleError ───────────────────────────────────────────────────────

/// Error produced when the module graph contains an import cycle.
#[derive(Debug, Clone)]
pub struct CycleError {
    /// The cycle as a list of module ids (first == last).
    pub cycle: Vec<ModulePath>,
    /// The source span of each import statement on the cycle path.
    ///
    /// `import_spans[i]` is the span of the import in `cycle[i]` that
    /// introduces the edge to `cycle[i + 1]`.  The slice has the same length
    /// as `cycle` minus one (there is no incoming edge for the last element,
    /// which repeats the first module id to close the cycle).
    pub import_spans: Vec<Span>,
}

impl fmt::Display for CycleError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "import cycle detected: ")?;
        for (i, id) in self.cycle.iter().enumerate() {
            if i > 0 {
                write!(f, " -> ")?;
            }
            write!(f, "{}", id.dotted())?;
        }
        Ok(())
    }
}

impl std::error::Error for CycleError {}

// ── ModuleGraph ──────────────────────────────────────────────────────

/// The complete module graph for a compilation.
#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub struct ModuleGraph {
    /// All modules in the graph, keyed by their ID.
    ///
    /// An ordered map on purpose: several consumers iterate it (the topo-order
    /// DFS seed, collision scans in the checker and HIR lowering, the JSON
    /// dump), and every one of them must see the same order on every run. A
    /// hash-seeded map here made function order, `BindingId`s and diagnostic
    /// order drift between compiles of one unchanged program.
    ///
    /// Custom serialization converts `ModulePath` keys to strings (JSON requires
    /// string keys).  Format: `"std::net::http"` or `"(root)"` for the root.
    #[serde(
        serialize_with = "serialize_module_map",
        deserialize_with = "deserialize_module_map"
    )]
    pub modules: BTreeMap<ModulePath, Module>,
    /// The root module (entry point).
    pub root: ModulePath,
    /// Topological order for processing (dependencies before dependents).
    ///
    /// Where the import DAG leaves freedom (a diamond, unrelated siblings) the
    /// order is fixed by `ModulePath` ordering of the DFS seeds, so it is the
    /// same for every graph built from the same modules.
    pub topo_order: Vec<ModulePath>,
    /// Per-item defining source file for each module, keyed by the module's
    /// dotted path and parallel to that module's `items` vector. A directory
    /// module assembles its primary file plus every peer `.hew` file; the
    /// item spans stay file-relative byte offsets with no file identity of
    /// their own, so this table is the only sound way to attribute an
    /// assembled item to its declaring file. Absent entries (older callers,
    /// hand-built graphs) mean "every item comes from the module's first
    /// source path".
    #[serde(default, skip_serializing_if = "HashMap::is_empty")]
    pub item_sources: HashMap<String, Vec<PathBuf>>,
}

// ── FileSpanIndices ──────────────────────────────────────────────────

/// The ordered source paths of one library snapshot. Reserving an index
/// makes no module visible. Only an admitted source fills its slot.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct LibraryFiles(std::sync::Arc<[PathBuf]>);

impl FromIterator<PathBuf> for LibraryFiles {
    fn from_iter<T: IntoIterator<Item = PathBuf>>(files: T) -> Self {
        let mut paths: Vec<_> = files.into_iter().collect();
        paths.sort_unstable();
        paths.dedup();
        Self(paths.into())
    }
}

impl LibraryFiles {
    /// Zero-based slot for this exact source, including directory peers.
    #[must_use]
    pub fn slot(&self, path: &Path) -> Option<usize> {
        self.0
            .binary_search_by(|entry| entry.as_path().cmp(path))
            .ok()
    }

    /// Number of positions reserved before program sources.
    #[must_use]
    pub fn reserved(&self) -> usize {
        self.0.len()
    }
}

/// One span-key discriminator per SOURCE FILE in a module graph.
///
/// The checker keys every recorded fact by `(byte range, index)`. A byte range
/// is an offset into one FILE, so the index must discriminate files: two files
/// with an expression at the same offset would otherwise share a key and the
/// second would silently overwrite the first's type.
///
/// A per-MODULE index is not sufficient. A directory module assembles its entry
/// file plus every peer `.hew` file into ONE module whose items keep their own
/// file-relative spans, so two peer files with same-length declarations collide.
/// That produced a codegen abort — `mm/dog.hew` and `mm/cat.hew` each declaring
/// `pub type X { name: string }` plus a constructor made `make_cat` build a
/// `Dog`, and the Move type check rejected the mismatch. Whether the collision
/// bites depends only on byte offsets, so renaming a field appeared to "fix" it.
///
/// Every consumer that stamps or reads a span key must derive its index from
/// this one allocation. Index zero belongs to the root. The library
/// reserves one-based positions in source order. Other sources follow in
/// topological order, including a distinct index for each directory peer.
#[derive(Debug, Clone, Default)]
pub struct FileSpanIndices {
    reserved: u32,
    module_base: HashMap<ModulePath, u32>,
    item_index: HashMap<ModulePath, Vec<u32>>,
    by_path: HashMap<PathBuf, u32>,
    module_name: HashMap<u32, String>,
    paths: HashMap<u32, PathBuf>,
}

impl FileSpanIndices {
    /// The index of a module's ENTRY file — the fallback for any item whose
    /// defining file was not recorded.
    #[must_use]
    pub fn module_base(&self, id: &ModulePath) -> Option<u32> {
        self.module_base.get(id).copied()
    }

    /// The index for `modules[id].items[item_idx]`, attributed to the file that
    /// actually declares it.
    #[must_use]
    pub fn item_index(&self, id: &ModulePath, item_idx: usize) -> Option<u32> {
        self.item_index
            .get(id)
            .and_then(|indices| indices.get(item_idx).copied())
            .or_else(|| self.module_base(id))
    }

    /// The index for a canonical source path. Non-root first writer wins: a
    /// file reached on its own and as a directory peer keeps the identity of
    /// whichever module was checked first. Otherwise root paths use index zero.
    /// Per-item alias identities remain available through `item_index`.
    #[must_use]
    pub fn path_index(&self, path: &Path) -> Option<u32> {
        self.by_path.get(path).copied()
    }

    /// The source file an index was allocated for. A module recorded without
    /// source paths owns an index with no file.
    #[must_use]
    pub fn file_path(&self, index: u32) -> Option<&Path> {
        self.paths.get(&index).map(PathBuf::as_path)
    }

    /// The dotted module path that owns an index.
    #[must_use]
    pub fn module_name(&self, index: u32) -> Option<&str> {
        self.module_name.get(&index).map(String::as_str)
    }

    /// A receiver module loaded from embedded source has the same
    /// reserved file number as a later explicit import of that source.
    pub fn use_embedded_slot(&mut self, name: &str, slot: usize) {
        let Some(index) = u32::try_from(slot).ok().filter(|&n| n < self.reserved) else {
            return;
        };
        let index = index + 1;
        let module = ModulePath::new(name.split('.'));
        self.module_base.entry(module).or_insert(index);
        self.module_name
            .entry(index)
            .or_insert_with(|| name.to_owned());
    }

    /// Return the file index allocated for `dotted_module`, assigning a
    /// distinct non-root index when the source is compiler-embedded and has no
    /// entry in the parsed module graph.
    ///
    /// # Panics
    ///
    /// Panics if more than `u32::MAX` module file indices are allocated in one
    /// compilation.
    pub fn allocate_embedded_module_index(&mut self, dotted_module: &str) -> u32 {
        let module_id = ModulePath::new(dotted_module.split('.'));
        if let Some(existing) = self.module_base.get(&module_id).copied() {
            return existing;
        }
        let max_used = self
            .module_base
            .values()
            .copied()
            .chain(self.by_path.values().copied())
            .chain(self.module_name.keys().copied())
            .chain(self.paths.keys().copied())
            .max()
            .unwrap_or(0)
            .max(self.reserved);
        let index = max_used.checked_add(1).expect("file span index overflow");
        self.module_base.insert(module_id, index);
        self.module_name.insert(index, dotted_module.to_string());
        index
    }
}

impl ModuleGraph {
    #[must_use]
    pub fn new(root: ModulePath) -> Self {
        Self {
            modules: BTreeMap::new(),
            root,
            topo_order: Vec::new(),
            item_sources: HashMap::default(),
        }
    }

    /// The defining source file of `modules[id].items[item_idx]`, when
    /// per-item attribution was recorded and disagrees are impossible: the
    /// recorded vector must be parallel to the module's items.
    #[must_use]
    pub fn item_source(&self, id: &ModulePath, item_idx: usize) -> Option<&PathBuf> {
        self.item_sources.get(&id.dotted())?.get(item_idx)
    }

    /// Allocate one span-key discriminator per SOURCE FILE in the graph.
    ///
    /// See [`FileSpanIndices`] for why the unit is a file and not a module.
    #[must_use]
    pub fn file_span_indices(&self) -> FileSpanIndices {
        self.file_span_indices_with_library(&LibraryFiles::default())
    }

    /// Allocate files against the same library positions as the checker.
    /// A second route to a file keeps a separate per-item attribution.
    ///
    /// # Panics
    /// Panics if a compilation needs more than `u32::MAX` file indices.
    #[must_use]
    pub fn file_span_indices_with_library(&self, library: &LibraryFiles) -> FileSpanIndices {
        let mut next = u32::try_from(library.reserved()).expect("file span index overflow");
        let mut indices = FileSpanIndices {
            reserved: next,
            ..FileSpanIndices::default()
        };
        for module_id in &self.topo_order {
            if *module_id == self.root {
                continue;
            }
            let Some(module) = self.modules.get(module_id) else {
                // Deliberately does NOT advance the counter: an id in
                // `topo_order` with no module entry (a dangling import that
                // survived to lowering) must not shift the numbering on one
                // consumer only.
                continue;
            };
            let dotted = module_id.dotted();
            let mut files: Vec<PathBuf> = Vec::new();
            for path in &module.source_paths {
                if !files.contains(path) {
                    files.push(path.clone());
                }
            }
            let mut allocate = || {
                next = next.checked_add(1).expect("file span index overflow");
                next
            };
            let mut slots = Vec::with_capacity(files.len());
            for path in &files {
                let idx = library
                    .slot(path)
                    .filter(|_| !indices.by_path.contains_key(path))
                    .and_then(|slot| u32::try_from(slot + 1).ok())
                    .unwrap_or_else(&mut allocate);
                slots.push(idx);
                indices.by_path.entry(path.clone()).or_insert(idx);
                indices.paths.insert(idx, path.clone());
                indices.module_name.insert(idx, dotted.clone());
            }
            // A sourceless module still owns a distinct index.
            let base = slots.first().copied().unwrap_or_else(|| {
                let index = allocate();
                indices.module_name.insert(index, dotted.clone());
                index
            });
            indices.module_base.insert(module_id.clone(), base);

            // Per-item indices. An item with no recorded source (or one naming
            // a file outside `source_paths`) belongs to the module's entry
            // file, which is `base`.
            let sources = self.item_sources.get(&dotted);
            let item_indices: Vec<u32> = (0..module.items.len())
                .map(|item_idx| {
                    sources
                        .and_then(|paths| paths.get(item_idx))
                        .and_then(|path| {
                            files
                                .iter()
                                .position(|candidate| candidate == path)
                                .map(|offset| slots[offset])
                        })
                        .unwrap_or(base)
                })
                .collect();
            indices.item_index.insert(module_id.clone(), item_indices);
        }
        // A source-less bootstrap has no root paths. Preserve non-root alias
        // precedence when a hand-built graph also attributes that path to root.
        if let Some(root) = self.modules.get(&self.root) {
            for path in &root.source_paths {
                indices.by_path.entry(path.clone()).or_insert(0);
            }
            if let Some(path) = root.source_paths.first() {
                indices.paths.insert(0, path.clone());
            }
        }
        indices
    }

    /// Insert a module into the graph.
    ///
    /// # Errors
    ///
    /// Returns [`DuplicateModule`] if a module with the same id was already
    /// present. The existing entry is left unchanged.
    pub fn add_module(&mut self, module: Module) -> Result<(), DuplicateModule> {
        use std::collections::btree_map::Entry;
        match self.modules.entry(module.id.clone()) {
            Entry::Vacant(e) => {
                e.insert(module);
                Ok(())
            }
            Entry::Occupied(_) => Err(DuplicateModule { id: module.id }),
        }
    }

    /// Return the direct dependencies (import targets) of a module.
    #[must_use]
    pub fn dependencies(&self, id: &ModulePath) -> Vec<&ModulePath> {
        self.modules
            .get(id)
            .map(|m| m.imports.iter().map(|imp| &imp.target).collect())
            .unwrap_or_default()
    }

    /// Compute a topological ordering of the module graph via DFS.
    /// Returns `Err(CycleError)` if a cycle is detected.
    #[expect(clippy::missing_errors_doc, reason = "internal API")]
    pub fn compute_topo_order(&mut self) -> Result<(), CycleError> {
        #[derive(Clone, Copy, PartialEq)]
        enum Mark {
            Temporary,
            Permanent,
        }

        fn visit(
            id: &ModulePath,
            entry_span: Span,
            modules: &BTreeMap<ModulePath, Module>,
            marks: &mut HashMap<ModulePath, Mark>,
            order: &mut Vec<ModulePath>,
            stack: &mut Vec<(ModulePath, Span)>,
        ) -> Result<(), CycleError> {
            match marks.get(id) {
                Some(Mark::Permanent) => return Ok(()),
                Some(Mark::Temporary) => {
                    // Build cycle path from the stack.
                    let start = stack.iter().position(|(s, _)| s == id).unwrap_or(0);
                    let cycle: Vec<ModulePath> = stack[start..]
                        .iter()
                        .map(|(m, _)| m.clone())
                        .chain(std::iter::once(id.clone()))
                        .collect();
                    let import_spans: Vec<Span> = stack[start + 1..]
                        .iter()
                        .map(|(_, sp)| sp.clone())
                        .chain(std::iter::once(entry_span.clone()))
                        .collect();
                    return Err(CycleError {
                        cycle,
                        import_spans,
                    });
                }
                None => {}
            }

            marks.insert(id.clone(), Mark::Temporary);
            stack.push((id.clone(), entry_span));

            if let Some(module) = modules.get(id) {
                for imp in &module.imports {
                    visit(&imp.target, imp.span.clone(), modules, marks, order, stack)?;
                }
            }

            stack.pop();
            marks.insert(id.clone(), Mark::Permanent);
            order.push(id.clone());
            Ok(())
        }

        let mut marks: HashMap<ModulePath, Mark> = HashMap::default();
        let mut order: Vec<ModulePath> = Vec::new();

        // Collect keys up-front to avoid borrow issues. `modules` is ordered,
        // so the seeds (and with them the order among unrelated modules) are
        // the same on every run.
        let ids: Vec<ModulePath> = self.modules.keys().cloned().collect();

        for id in &ids {
            if !marks.contains_key(id) {
                visit(
                    id,
                    0..0,
                    &self.modules,
                    &mut marks,
                    &mut order,
                    &mut Vec::new(),
                )?;
            }
        }

        self.topo_order = order;
        Ok(())
    }
}

// ── ModulePath ↔ String map serialization ─────────────────────────────
//
// JSON requires object keys to be strings.  `ModulePath` is a struct, so
// serde_json refuses to serialize `BTreeMap<ModulePath, _>` by default.
// These helpers convert keys via `Display` / `FromStr`-style parsing.

fn serialize_module_map<S>(
    map: &BTreeMap<ModulePath, Module>,
    serializer: S,
) -> Result<S::Ok, S::Error>
where
    S: serde::Serializer,
{
    use serde::ser::SerializeMap;
    let mut ser_map = serializer.serialize_map(Some(map.len()))?;
    for (k, v) in map {
        ser_map.serialize_entry(&k.to_string(), v)?;
    }
    ser_map.end()
}

fn deserialize_module_map<'de, D>(deserializer: D) -> Result<BTreeMap<ModulePath, Module>, D::Error>
where
    D: serde::Deserializer<'de>,
{
    let string_map: BTreeMap<String, Module> = BTreeMap::deserialize(deserializer)?;
    Ok(string_map
        .into_iter()
        .map(|(k, v)| {
            let id = if k == "(root)" {
                ModulePath::root()
            } else {
                ModulePath::new(k.split("::"))
            };
            (id, v)
        })
        .collect())
}

#[cfg(test)]
mod tests {
    use super::*;

    fn module(id: &str, deps: &[&str]) -> Module {
        Module {
            id: ModulePath::new([id.to_string()]),
            items: Vec::new().into(),
            imports: deps
                .iter()
                .map(|d| ModuleImport {
                    target: ModulePath::new([d.to_string()]),
                    spec: None,
                    span: 0..0,
                })
                .collect(),
            source_paths: Vec::new(),
            doc: None,
        }
    }

    #[test]
    fn display_module_id() {
        let id = ModulePath::new(["std", "net", "http"]);
        assert_eq!(id.to_string(), "std::net::http");
        assert_eq!(ModulePath::root().to_string(), "(root)");
    }

    #[test]
    fn topo_order_linear() {
        let mut g = ModuleGraph::new(ModulePath::new(["a"]));
        g.add_module(module("a", &["b"])).unwrap();
        g.add_module(module("b", &["c"])).unwrap();
        g.add_module(module("c", &[])).unwrap();
        g.compute_topo_order().unwrap();
        let names: Vec<&str> = g
            .topo_order
            .iter()
            .map(|id| id.segments[0].as_str())
            .collect();
        // c before b before a
        assert_eq!(names, vec!["c", "b", "a"]);
    }

    #[test]
    fn topo_order_diamond() {
        let mut g = ModuleGraph::new(ModulePath::new(["a"]));
        g.add_module(module("a", &["b", "c"])).unwrap();
        g.add_module(module("b", &["d"])).unwrap();
        g.add_module(module("c", &["d"])).unwrap();
        g.add_module(module("d", &[])).unwrap();
        g.compute_topo_order().unwrap();
        let pos = |name: &str| {
            g.topo_order
                .iter()
                .position(|id| id.segments[0].as_str() == name)
                .unwrap()
        };
        assert!(pos("d") < pos("b"));
        assert!(pos("d") < pos("c"));
        assert!(pos("b") < pos("a"));
        assert!(pos("c") < pos("a"));
    }

    /// A diamond leaves the DFS free to visit `b` or `c` first. That freedom
    /// must resolve the same way for every graph built from the same modules:
    /// HIR lowering mints `BindingId`s and orders function bodies by walking
    /// `topo_order`, so a different order here changes every downstream dump
    /// and diagnostic. Twenty fresh graphs give a hash-seeded map essentially
    /// no chance of agreeing by luck.
    #[test]
    fn topo_order_diamond_is_identical_across_fresh_graphs() {
        let orders: Vec<Vec<String>> = (0..20)
            .map(|_| {
                let mut g = ModuleGraph::new(ModulePath::new(["a"]));
                g.add_module(module("a", &["b", "c"])).unwrap();
                g.add_module(module("b", &["d"])).unwrap();
                g.add_module(module("c", &["d"])).unwrap();
                g.add_module(module("d", &[])).unwrap();
                g.compute_topo_order().unwrap();
                g.topo_order.iter().map(ModulePath::to_string).collect()
            })
            .collect();
        for order in &orders[1..] {
            assert_eq!(
                order, &orders[0],
                "topological order drifted between graphs"
            );
        }
    }

    #[test]
    fn cycle_detected() {
        let mut g = ModuleGraph::new(ModulePath::new(["a"]));
        g.add_module(module("a", &["b"])).unwrap();
        g.add_module(module("b", &["a"])).unwrap();
        let err = g.compute_topo_order().unwrap_err();
        assert!(err.to_string().contains("import cycle detected"));
    }

    #[test]
    fn dependencies() {
        let mut g = ModuleGraph::new(ModulePath::new(["a"]));
        g.add_module(module("a", &["b", "c"])).unwrap();
        g.add_module(module("b", &[])).unwrap();
        g.add_module(module("c", &[])).unwrap();
        let deps = g.dependencies(&ModulePath::new(["a"]));
        let names: Vec<&str> = deps.iter().map(|id| id.segments[0].as_str()).collect();
        assert!(names.contains(&"b"));
        assert!(names.contains(&"c"));
        assert_eq!(deps.len(), 2);
    }

    #[test]
    fn cycle_error_carries_import_spans() {
        // Build a two-module cycle with distinct import spans so we can
        // verify each span is threaded into CycleError.import_spans.
        let mut g = ModuleGraph::new(ModulePath::new(["a"]));

        let module_a = Module {
            id: ModulePath::new(["a"]),
            items: vec![].into(),
            imports: vec![ModuleImport {
                target: ModulePath::new(["b"]),
                spec: None,
                span: 10..20,
            }],
            source_paths: vec![],
            doc: None,
        };
        let module_b = Module {
            id: ModulePath::new(["b"]),
            items: vec![].into(),
            imports: vec![ModuleImport {
                target: ModulePath::new(["a"]),
                spec: None,
                span: 30..40,
            }],
            source_paths: vec![],
            doc: None,
        };

        g.add_module(module_a).unwrap();
        g.add_module(module_b).unwrap();

        let err = g.compute_topo_order().unwrap_err();

        // cycle contains a → b → a (first == last).
        assert_eq!(err.cycle.len(), 3);
        // import_spans has one entry per edge — two for the a→b→a cycle.
        assert_eq!(
            err.import_spans.len(),
            err.cycle.len() - 1,
            "import_spans should have one span per cycle edge"
        );
        // At least one of the spans must be non-empty (from our fixtures).
        let has_real_span = err.import_spans.iter().any(|s| !s.is_empty());
        assert!(
            has_real_span,
            "cycle error should carry import spans: {err}"
        );
        // The dummy root-entry span (0..0) must never appear in import_spans.
        assert!(
            !err.import_spans.iter().any(|s| s.start == 0 && s.end == 0),
            "dummy 0..0 span must not appear in import_spans: {:?}",
            err.import_spans
        );
        // Both fixture edge spans must be present. Their order depends on
        // which seed the DFS starts from, which this test does not pin.
        assert!(
            err.import_spans.contains(&(10..20)),
            "a→b import span 10..20 must appear in import_spans: {:?}",
            err.import_spans
        );
        assert!(
            err.import_spans.contains(&(30..40)),
            "b→a import span 30..40 must appear in import_spans: {:?}",
            err.import_spans
        );
    }

    #[test]
    fn file_indices_preserve_root_and_alias_source_contexts() {
        let root = ModulePath::new(["root"]);
        let alias = ModulePath::new(["alias"]);
        let peer = ModulePath::new(["peer"]);
        let mut graph = ModuleGraph::new(root.clone());
        let items = crate::parse("pub fn value() -> i64 { 7 }").program.items;
        for (name, path) in [
            ("root", "root.hew"),
            ("alias", "shared.hew"),
            ("peer", "shared.hew"),
        ] {
            let mut source = module(name, &[]);
            source.items = items.clone().into();
            source.source_paths.push(PathBuf::from(path));
            graph.add_module(source).unwrap();
        }
        graph.topo_order = vec![alias.clone(), peer.clone(), root.clone()];
        let indices = graph.file_span_indices();
        assert_eq!(indices.path_index(Path::new("root.hew")), Some(0));
        assert_eq!(
            indices.path_index(Path::new("shared.hew")),
            indices.item_index(&alias, 0)
        );
        assert_ne!(indices.item_index(&alias, 0), indices.item_index(&peer, 0));

        graph.modules.get_mut(&root).unwrap().source_paths.clear();
        let bootstrap = graph.file_span_indices();
        assert_eq!(bootstrap.path_index(Path::new("root.hew")), None);
        assert_eq!(bootstrap.item_index(&peer, 0), indices.item_index(&peer, 0));
        graph
            .modules
            .get_mut(&root)
            .unwrap()
            .source_paths
            .push(PathBuf::from("shared.hew"));
        assert_eq!(
            graph
                .file_span_indices()
                .path_index(Path::new("shared.hew")),
            indices.path_index(Path::new("shared.hew"))
        );
    }

    #[test]
    fn duplicate_module_detected() {
        let mut g = ModuleGraph::new(ModulePath::new(["a"]));
        g.add_module(module("a", &[])).unwrap();

        let err = g.add_module(module("a", &[])).unwrap_err();
        assert_eq!(err.id, ModulePath::new(["a"]));
        assert!(
            err.to_string().contains("duplicate module"),
            "error message should describe the collision: {err}"
        );

        // Original entry must be unchanged.
        assert!(g.modules.contains_key(&ModulePath::new(["a"])));
    }
}
