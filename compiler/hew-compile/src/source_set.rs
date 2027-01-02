//! In-memory source overlays and admitted file-content snapshots for frontend runs.

use rustc_hash::{FxHashMap as HashMap, FxHashSet as HashSet};
use std::collections::{BTreeMap, BTreeSet};
use std::path::{Path, PathBuf};
use std::sync::Arc;

use hew_parser::ast::Program;

use crate::compile_time;
use crate::observation::{Answer, Observation};

/// Source text that overrides the filesystem for one frontend run.
///
/// The LSP, the browser analysis surface and the REPL all check buffers that
/// either have no file behind them or differ from the file on disk. They hand
/// the driver this set instead of running a frontend of their own.
#[derive(Debug, Clone)]
pub struct SourceSet {
    pub(crate) sources: BTreeMap<PathBuf, SourceContent>,
    // A caller's candidate is never consulted by a read. Admission selects
    // the matching library after applying the root document override.
    pub(crate) embedded: Option<Arc<crate::checked_std::Embedded>>,
    pub(crate) retained_std: Option<Arc<crate::CheckedStd>>,
    pub(crate) std_reads: Arc<[std::sync::OnceLock<Option<Arc<crate::checked_std::StdFile>>>]>,
    pub(crate) standard: Option<Arc<crate::CheckedStd>>,
    /// One context world for compiler-prepared syntax retained across live inputs.
    pub(crate) prepared_expansions: Arc<hew_parser::macro_syntax::ExpansionMap>,
    pub(crate) filesystem: bool,
    reads: Arc<std::sync::Mutex<BTreeMap<PathBuf, Option<String>>>>,
    /// What this run asked the file system besides the contents of `reads`.
    observed: Arc<std::sync::Mutex<BTreeSet<Observation>>>,
    pub(crate) dependency_roots: Arc<std::sync::Mutex<HashSet<PathBuf>>>,
    /// Successful reads retained only within one explicit frontend admission.
    admitted: Option<Arc<std::sync::Mutex<BTreeMap<PathBuf, SourceContent>>>>,
    shared: Option<SharedSources>,
    /// Where the links of each path lead, asked once in a run or by the runs
    /// that share sources.
    canonical: Option<Arc<std::sync::Mutex<CanonicalPaths>>>,
}

type CanonicalPaths = HashMap<PathBuf, Option<PathBuf>>;

/// What several runs of one command share: the files they read, each parsed
/// once, and what the command asked the file system. A file whose text changed
/// is another file. A command that starts later asks again.
#[derive(Debug, Clone, Default)]
pub struct SharedSources {
    files: Arc<std::sync::Mutex<HashMap<PathBuf, Arc<crate::checked_std::StdFile>>>>,
    canonical: Arc<std::sync::Mutex<CanonicalPaths>>,
    held: Arc<std::sync::Mutex<HashMap<Observation, bool>>>,
}

impl SharedSources {
    fn file(&self, path: &Path, source: &str) -> Arc<crate::checked_std::StdFile> {
        let mut files = self
            .files
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        if let Some(file) = files.get(path) {
            if file.source.as_ref() == source {
                return Arc::clone(file);
            }
        }
        let file = Arc::new(crate::checked_std::StdFile::new(source.into()));
        files.insert(path.to_path_buf(), Arc::clone(&file));
        file
    }

    /// [`Observation::holds`], asked once in this command.
    fn holds(&self, observation: &Observation) -> bool {
        let held = || {
            self.held
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner)
        };
        if let Some(&holds) = held().get(observation) {
            return holds;
        }
        let holds = observation.holds();
        held().insert(observation.clone(), holds);
        holds
    }
}

impl Default for SourceSet {
    fn default() -> Self {
        Self {
            sources: BTreeMap::new(),
            embedded: None,
            retained_std: None,
            standard: None,
            std_reads: Arc::default(),
            prepared_expansions: Arc::default(),
            filesystem: true,
            reads: Arc::default(),
            observed: Arc::default(),
            dependency_roots: Arc::default(),
            admitted: None,
            shared: None,
            canonical: None,
        }
    }
}

#[derive(Debug, Clone)]
pub(crate) enum SourceContent {
    Text(Arc<str>),
    Bytes(Arc<[u8]>),
    Prepared {
        source: Arc<str>,
        program: Arc<Program>,
        kind: PreparedKind,
    },
}

#[derive(Debug, Clone)]
pub(crate) enum PreparedKind {
    Session,
    Example {
        syntax: Arc<hew_parser::Example>,
        standalone: Option<PathBuf>,
    },
}

impl SourceContent {
    fn bytes(&self) -> &[u8] {
        match self {
            Self::Text(source) | Self::Prepared { source, .. } => source.as_bytes(),
            Self::Bytes(bytes) => bytes,
        }
    }
}

impl SourceSet {
    /// Read and parse files on disk through `sources`, which other runs use too.
    pub fn share(&mut self, sources: &SharedSources) {
        self.shared = Some(sources.clone());
    }

    /// Whether the file system still gives this answer.
    #[must_use]
    pub fn holds(&self, observation: &Observation) -> bool {
        match &self.shared {
            Some(shared) => shared.holds(observation),
            None => observation.holds(),
        }
    }

    /// The shared file at `path` that has this text, unless a document stands
    /// in for it.
    pub(crate) fn shared_file(
        &self,
        path: &Path,
        source: &str,
    ) -> Option<Arc<crate::checked_std::StdFile>> {
        let shared = self.shared.as_ref()?;
        (self.filesystem && self.content(path).is_none()).then(|| shared.file(path, source))
    }

    /// Whether missing documents are read from the host filesystem.
    #[must_use]
    pub fn uses_filesystem(&self) -> bool {
        self.filesystem
    }

    #[must_use]
    pub fn is_file(&self, path: &Path) -> bool {
        self.contains(path)
            || (self.filesystem && {
                let is_file = path.is_file();
                self.observe(path, Answer::File(is_file));
                is_file
            })
    }

    pub(crate) fn observe(&self, path: &Path, answer: Answer) {
        self.observed
            .lock()
            .expect("source observation table poisoned")
            .insert(Observation {
                path: path.to_path_buf(),
                answer,
            });
    }

    pub(crate) fn canonical(&self, path: &Path) -> Option<PathBuf> {
        let Some(known) = &self.canonical else {
            return path.canonicalize().ok();
        };
        let known = || {
            known
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner)
        };
        if let Some(canonical) = known().get(path) {
            return canonical.clone();
        }
        let canonical = path.canonicalize().ok();
        // Every run gives the answer that came first.
        known()
            .entry(path.to_path_buf())
            .or_insert(canonical)
            .clone()
    }

    /// `path` on the file system with its links resolved.
    pub(crate) fn resolve(&self, path: &Path) -> Option<PathBuf> {
        let resolved = self.canonical(path);
        self.observe(path, Answer::Resolved(resolved.clone()));
        resolved
    }

    /// Everything this run asked the file system, with the answers it got.
    ///
    /// # Panics
    ///
    /// Panics if a shared input table's mutex is poisoned.
    #[must_use]
    pub fn observations(&self) -> Vec<Observation> {
        let mut observed = self
            .observed
            .lock()
            .expect("source observation table poisoned")
            .clone();
        for (path, fingerprint) in &*self.reads.lock().expect("source input table poisoned") {
            // Which module a source is part of also depends on its neighbours.
            if let Some(directory) = path.parent() {
                observed.insert(Observation {
                    path: directory.to_path_buf(),
                    answer: Answer::sources(directory),
                });
            }
            observed.insert(Observation {
                path: path.clone(),
                answer: Answer::Contents(fingerprint.clone()),
            });
        }
        observed.into_iter().collect()
    }

    #[must_use]
    pub fn in_memory() -> Self {
        Self {
            filesystem: false,
            ..Self::default()
        }
    }

    /// Start a fresh read epoch while preserving the caller's supplied overlays.
    /// Clones inside the run share admitted bytes; later runs never reuse them.
    pub(crate) fn for_frontend(&self) -> Self {
        Self {
            sources: self.sources.clone(),
            embedded: self.embedded.clone(),
            retained_std: None,
            standard: None,
            std_reads: Arc::default(),
            prepared_expansions: Arc::clone(&self.prepared_expansions),
            filesystem: self.filesystem,
            reads: Arc::default(),
            observed: Arc::default(),
            dependency_roots: Arc::default(),
            admitted: Some(Arc::default()),
            shared: self.shared.clone(),
            canonical: Some(
                self.shared
                    .as_ref()
                    .map(|shared| Arc::clone(&shared.canonical))
                    .unwrap_or_default(),
            ),
        }
    }

    pub(crate) fn input_identity(&self, path: &Path) -> PathBuf {
        if self.filesystem {
            self.disk_identity(path)
                .unwrap_or_else(|| path.to_path_buf())
        } else {
            compile_time::normalize(path)
        }
    }

    /// [`disk_identity`], with the answer kept for this run.
    pub(crate) fn disk_identity(&self, path: &Path) -> Option<PathBuf> {
        let identity = identity_through(path, |path| self.canonical(path));
        self.observe(path, Answer::Identity(identity.clone()));
        identity
    }

    fn read_content(&self, path: &Path, text: bool) -> std::io::Result<SourceContent> {
        let mut admitted = self
            .admitted
            .as_ref()
            .map(|table| table.lock().expect("source admission table poisoned"));
        // The spelling and canonical identity are both pinned on the
        // first read. Reopening a module for its externs needs no stat.
        if let Some(content) = admitted.as_ref().and_then(|table| table.get(path)) {
            return Ok(content.clone());
        }
        let identity = self.input_identity(path);
        if let Some(content) = admitted.as_ref().and_then(|table| table.get(&identity)) {
            return Ok(content.clone());
        }
        self.reads
            .lock()
            .expect("source input table poisoned")
            .insert(identity.clone(), None);
        let standard = self.std_file(&identity);
        let mut shared = None;
        let content = if let Some(file) = standard {
            SourceContent::Text(Arc::clone(&file.source))
        } else if let Some(content) = self.content(path) {
            content.clone()
        } else if self.filesystem {
            let bytes = std::fs::read(path)?;
            if text {
                match String::from_utf8(bytes) {
                    Ok(source) => {
                        shared = self.shared_file(&identity, &source);
                        SourceContent::Text(shared.as_ref().map_or_else(
                            || Arc::from(source.as_str()),
                            |file| Arc::clone(&file.source),
                        ))
                    }
                    Err(error) => SourceContent::Bytes(error.into_bytes().into()),
                }
            } else {
                SourceContent::Bytes(bytes.into())
            }
        } else {
            return Err(std::io::Error::new(
                std::io::ErrorKind::NotFound,
                "compilation input was not supplied",
            ));
        };
        let digest = || source_fingerprint(content.bytes());
        let fingerprint = standard
            .or(shared.as_deref())
            .map_or_else(digest, |file| file.fingerprint.get_or_init(digest).clone());
        self.reads
            .lock()
            .expect("source input table poisoned")
            .insert(identity.clone(), Some(fingerprint));
        if let Some(admitted) = admitted.as_mut() {
            admitted.insert(identity, content.clone());
            admitted.insert(path.to_path_buf(), content.clone());
        }
        Ok(content)
    }

    /// Read an input and record its content fingerprint.
    ///
    /// # Errors
    /// Returns an I/O error if the input cannot be read or was not supplied.
    ///
    /// # Panics
    /// Panics if a shared input table's mutex is poisoned.
    pub fn read_bytes(&self, path: &Path) -> std::io::Result<Vec<u8>> {
        self.read_content(path, false)
            .map(|content| content.bytes().to_vec())
    }

    /// Read shared UTF-8 text, retaining the exact admitted bytes for this run.
    ///
    /// # Errors
    /// Returns an I/O error for missing inputs or invalid UTF-8.
    ///
    /// # Panics
    /// Panics if a shared input table's mutex is poisoned.
    pub fn read_text(&self, path: &Path) -> std::io::Result<Arc<str>> {
        match self.read_content(path, true)? {
            SourceContent::Text(source) | SourceContent::Prepared { source, .. } => Ok(source),
            SourceContent::Bytes(bytes) => {
                let source: Arc<str> = std::str::from_utf8(&bytes)
                    .map_err(|error| std::io::Error::new(std::io::ErrorKind::InvalidData, error))?
                    .into();
                if let Some(admitted) = &self.admitted {
                    let mut admitted = admitted.lock().expect("source admission table poisoned");
                    admitted.insert(
                        self.input_identity(path),
                        SourceContent::Text(Arc::clone(&source)),
                    );
                    admitted.insert(path.to_path_buf(), SourceContent::Text(Arc::clone(&source)));
                }
                Ok(source)
            }
        }
    }

    fn admitted_content(&self, path: &Path) -> Option<SourceContent> {
        let admitted = self
            .admitted
            .as_ref()?
            .lock()
            .expect("source admission table poisoned");
        admitted
            .get(path)
            .or_else(|| admitted.get(&self.input_identity(path)))
            .cloned()
    }

    /// UTF-8 text from an already observed input; never reads new content.
    pub(crate) fn admitted_text(&self, path: &Path) -> Option<Arc<str>> {
        match self.admitted_content(path)? {
            SourceContent::Text(source) | SourceContent::Prepared { source, .. } => Some(source),
            SourceContent::Bytes(bytes) => std::str::from_utf8(&bytes).ok().map(Arc::from),
        }
    }

    /// Display an observed asset even when its bytes are not valid source text.
    pub(crate) fn admitted_diagnostic_text(&self, path: &Path) -> Option<Arc<str>> {
        match self.admitted_content(path)? {
            SourceContent::Text(source) | SourceContent::Prepared { source, .. } => Some(source),
            SourceContent::Bytes(bytes) => {
                Some(Arc::from(String::from_utf8_lossy(&bytes).as_ref()))
            }
        }
    }

    /// Mutating an admitted clone begins a new provider, preserving the old run.
    fn leave_admission(&mut self) {
        self.standard = None;
        self.canonical = None;
        if self.admitted.take().is_some() {
            self.reads = Arc::default();
            self.observed = Arc::default();
            self.dependency_roots = Arc::default();
        }
    }

    /// Return the inputs observed by this frontend run.
    ///
    /// # Panics
    ///
    /// Panics if the shared input table's mutex is poisoned.
    #[must_use]
    pub fn inputs(&self) -> Vec<hew_types::compile_time::CompilationInput> {
        let dependency_roots = self
            .dependency_roots
            .lock()
            .expect("source dependency table poisoned");
        self.reads
            .lock()
            .expect("source input table poisoned")
            .iter()
            .map(|(path, sha256)| hew_types::compile_time::CompilationInput {
                path: path.clone(),
                display_path: path.to_string_lossy().replace('\\', "/"),
                sha256: sha256.clone(),
                dependency_root: dependency_roots
                    .iter()
                    .filter(|root| path.starts_with(root))
                    .max_by_key(|root| root.components().count())
                    .cloned(),
            })
            .collect()
    }
    pub fn insert_bytes(&mut self, path: impl Into<PathBuf>, bytes: impl Into<Vec<u8>>) {
        self.leave_admission();
        let mut path = path.into();
        if !self.filesystem {
            path = compile_time::normalize(&path);
        }
        let bytes = SourceContent::Bytes(bytes.into().into());
        if let Some(canonical) = self.filesystem.then(|| buffer_identity(&path)).flatten() {
            self.sources.insert(canonical, bytes.clone());
        }
        self.sources.insert(path, bytes);
    }

    #[must_use]
    pub fn get_bytes(&self, path: &Path) -> Option<&[u8]> {
        match self.content(path)? {
            SourceContent::Text(text) => Some(text.as_bytes()),
            SourceContent::Bytes(bytes) => Some(bytes),
            SourceContent::Prepared { source, .. } => Some(source.as_bytes()),
        }
    }
    #[must_use]
    pub fn new() -> Self {
        Self::default()
    }

    /// Record `source` as the current content of `path`.
    ///
    /// The canonical spelling is recorded alongside the given one because the
    /// import resolver canonicalizes every candidate before loading it.
    pub fn insert(&mut self, path: impl Into<PathBuf>, source: impl Into<String>) {
        self.leave_admission();
        let mut path = path.into();
        if !self.filesystem {
            path = compile_time::normalize(&path);
        }
        let source = SourceContent::Text(source.into().into());
        if let Some(canonical) = self.filesystem.then(|| buffer_identity(&path)).flatten() {
            if canonical != path {
                self.sources.insert(canonical, source.clone());
            }
        }
        self.sources.insert(path, source);
    }

    #[must_use]
    pub fn is_empty(&self) -> bool {
        self.sources.is_empty() && self.embedded.is_none()
    }

    fn contains(&self, path: &Path) -> bool {
        self.content(path).is_some()
            || self.admitted.as_ref().is_some_and(|table| {
                let admitted = table.lock().expect("source admission table poisoned");
                admitted.contains_key(path) || admitted.contains_key(&self.input_identity(path))
            })
    }

    /// The documents directly inside `dir`, so a host without a filesystem
    /// lists a directory module's peers from the sources it was given.
    pub(crate) fn files_in(&self, dir: &Path) -> Vec<PathBuf> {
        if !self.filesystem {
            // Document keys are normalized on insertion. All descendants of
            // a directory are adjacent, so a peer lookup stays local.
            let dir = compile_time::normalize(dir);
            return self
                .documents_below(&dir)
                .filter(|path| path.parent() == Some(&dir))
                .map(Path::to_path_buf)
                .collect();
        }
        let cwd = std::env::current_dir().unwrap_or_default();
        let relative_dir = compile_time::normalize(dir.strip_prefix(&cwd).unwrap_or(dir));
        self.sources
            .keys()
            .filter(|path| {
                path.parent() == Some(dir) || path.parent() == Some(relative_dir.as_path())
            })
            .map(|path| dir.join(path.file_name().expect("a source file has a name")))
            .collect()
    }

    /// The names of the directories inside `dir` that hold documents, for a
    /// host without a filesystem.
    pub(crate) fn directories_in(&self, dir: &Path) -> Vec<String> {
        let dir = compile_time::normalize(dir);
        let names: BTreeSet<String> = self
            .documents_below(&dir)
            .filter_map(|path| {
                let mut below = path.strip_prefix(&dir).ok()?.iter();
                let name = below.next()?.to_str()?;
                below.next().map(|_| name.to_string())
            })
            .collect();
        names.into_iter().collect()
    }

    fn documents_below<'a>(&'a self, dir: &'a Path) -> impl Iterator<Item = &'a Path> {
        std::iter::once(&self.sources)
            .chain(self.embedded.iter().map(|embedded| &embedded.files))
            .flat_map(move |files| {
                files
                    .range(dir.to_path_buf()..)
                    .map(|(path, _)| path.as_path())
                    .take_while(move |path| path.starts_with(dir))
            })
    }

    /// The recorded content of `path`, under its given or canonical spelling.
    #[must_use]
    pub fn get(&self, path: &Path) -> Option<&str> {
        match self.content(path)? {
            SourceContent::Text(text) => Some(text),
            SourceContent::Bytes(bytes) => std::str::from_utf8(bytes).ok(),
            SourceContent::Prepared { source, .. } => Some(source),
        }
    }

    /// Retain a documentation example whose spans already index the authored
    /// text. Store only the example, so every fence can share one source file.
    pub fn insert_example(
        &mut self,
        path: &Path,
        origin: &Path,
        source: Arc<str>,
        program: Program,
        example: hew_parser::Example,
    ) {
        let kind = PreparedKind::Example {
            syntax: Arc::new(example),
            standalone: (path != origin).then(|| origin.to_path_buf()),
        };
        self.insert_syntax(path.to_path_buf(), source, program, kind);
    }

    pub(crate) fn example(&self, path: &Path) -> Option<&hew_parser::Example> {
        // Graph paths are already resolved. Avoid probing disk for each item.
        match self.sources.get(path)? {
            SourceContent::Prepared {
                kind: PreparedKind::Example { syntax, .. },
                ..
            } => Some(syntax),
            _ => None,
        }
    }

    pub(crate) fn diagnostic_path<'a>(&'a self, path: &'a Path) -> &'a Path {
        self.standalone_origin(path).unwrap_or(path)
    }

    pub(crate) fn standalone_origin(&self, path: &Path) -> Option<&Path> {
        match self.content(path)? {
            SourceContent::Prepared {
                kind:
                    PreparedKind::Example {
                        standalone: Some(origin),
                        ..
                    },
                ..
            } => Some(origin),
            _ => None,
        }
    }

    /// Retain compiler-prepared syntax with its original diagnostic source.
    /// Session declaration snapshots keep expansion hygiene and source spans;
    /// rendering and reparsing their text would discard those identities.
    pub(crate) fn insert_prepared(&mut self, path: PathBuf, source: String, mut program: Program) {
        if !program.expansions.templates.is_empty() || !program.expansions.expansions.is_empty() {
            self.prepared_expansions = Arc::new(std::mem::take(&mut program.expansions));
        }
        self.insert_syntax(path, source.into(), program, PreparedKind::Session);
    }

    fn insert_syntax(
        &mut self,
        path: PathBuf,
        source: Arc<str>,
        program: Program,
        kind: PreparedKind,
    ) {
        self.leave_admission();
        let content = SourceContent::Prepared {
            source,
            kind,
            program: program.into(),
        };
        if let Some(canonical) = self.filesystem.then(|| buffer_identity(&path)).flatten() {
            self.sources.insert(canonical, content.clone());
        }
        self.sources.insert(
            if self.filesystem {
                path
            } else {
                compile_time::normalize(&path)
            },
            content,
        );
    }

    pub(crate) fn retain_prepared_expansions(
        &mut self,
        expansions: hew_parser::macro_syntax::ExpansionMap,
    ) {
        self.prepared_expansions = Arc::new(expansions);
    }

    pub(crate) fn parse_document(&self, path: &Path, source: &str) -> hew_parser::ParseResult {
        if let Some(SourceContent::Prepared {
            source: retained,
            program,
            kind,
        }) = self.content(path)
        {
            if retained.as_ref() == source {
                if matches!(
                    kind,
                    PreparedKind::Example {
                        standalone: None,
                        ..
                    }
                ) {
                    let mut parsed = hew_parser::parse(source);
                    parsed.program.items.extend(program.items.iter().cloned());
                    return parsed;
                }
                return hew_parser::ParseResult {
                    program: (**program).clone(),
                    errors: Vec::new(),
                    contextual_keyword_starts: Vec::new(),
                    recovered_spans: Vec::new(),
                };
            }
        }
        if let Some(file) = self.std_file(&self.input_identity(path)) {
            return file.parse().root_parse();
        }
        hew_parser::parse(source)
    }

    fn content(&self, path: &Path) -> Option<&SourceContent> {
        if self.is_empty() {
            return None;
        }
        if let Some(source) = self.sources.get(path) {
            return Some(source);
        }
        if !self.filesystem {
            let path = compile_time::normalize(path);
            // Includes are rooted at the virtual workspace. The directory
            // where the host process happens to run has no such meaning.
            let lookup = |path: &Path| {
                self.sources
                    .get(path)
                    .or_else(|| self.embedded.as_ref()?.files.get(path))
            };
            return lookup(&path).or_else(|| lookup(path.strip_prefix("/").ok()?));
        }
        std::path::absolute(path)
            .ok()
            .and_then(|path| identity_through(&path, |path| self.canonical(path)))
            .and_then(|path| self.sources.get(&path))
            .or_else(|| self.sources.get(path.strip_prefix("/").ok()?))
    }
}

/// The fingerprint a [`hew_types::compile_time::CompilationInput`] records.
#[must_use]
pub fn source_fingerprint(content: &[u8]) -> String {
    use sha2::{Digest, Sha256};
    use std::fmt::Write as _;
    Sha256::digest(content)
        .iter()
        .fold(String::with_capacity(64), |mut fingerprint, byte| {
            write!(fingerprint, "{byte:02x}").expect("writing to a String cannot fail");
            fingerprint
        })
}

/// The one path that every spelling of a buffer leads to, whether the file is
/// on disk or not. A relative buffer is in the current directory.
fn buffer_identity(path: &Path) -> Option<PathBuf> {
    disk_identity(&std::path::absolute(path).ok()?)
}

/// Resolve the existing prefix of an input, including missing directories.
pub(crate) fn disk_identity(path: &Path) -> Option<PathBuf> {
    identity_through(path, |path| path.canonicalize().ok())
}

fn identity_through(path: &Path, canonical: impl Fn(&Path) -> Option<PathBuf>) -> Option<PathBuf> {
    for ancestor in path.ancestors() {
        if let Some(canonical) = canonical(ancestor) {
            return Some(compile_time::normalize(
                &canonical.join(path.strip_prefix(ancestor).ok()?),
            ));
        }
    }
    None
}

/// The overlay used when a caller supplies no [`crate::FrontendOptions`].
pub(crate) static EMPTY_DOCUMENTS: std::sync::LazyLock<SourceSet> =
    std::sync::LazyLock::new(SourceSet::default);

/// The canonical path of an import candidate, or `None` when nothing supplies
/// it. An open buffer stands in for a file the filesystem does not have, so an
/// editor can check a document set that is not on disk.
pub(crate) fn resolve_candidate(documents: &SourceSet, candidate: &Path) -> Option<PathBuf> {
    if !documents.filesystem {
        return documents
            .contains(candidate)
            .then(|| compile_time::normalize(candidate));
    }
    documents.resolve(candidate).or_else(|| {
        documents
            .contains(candidate)
            .then(|| candidate.to_path_buf())
    })
}

/// Read a source file, preferring an open buffer over the file on disk.
pub(crate) fn read_source(documents: &SourceSet, path: &Path) -> std::io::Result<Arc<str>> {
    documents.read_text(path)
}
