//! One-shot answers to the questions an editor asks, for `hew query`.
//!
//! The answers come from the language server's own handlers over the same
//! analysis, so the command line and the editor agree. Lines and columns are
//! 1-based and count characters, as compiler diagnostics do.

use rustc_hash::FxHashMap as HashMap;
use std::collections::BTreeMap;
use std::path::{Path, PathBuf};
use std::sync::atomic::{AtomicUsize, Ordering};

use hew_analysis::calls::{collect_calls_in_parse_result, CallSite};
use hew_analysis::symbols::build_document_symbols;
use hew_analysis::util::compute_line_offsets;
use hew_analysis::{SymbolInfo, SymbolKind};
use serde::Serialize;
use tower_lsp_server::ls_types::{
    GotoDefinitionParams, GotoDefinitionResponse, HoverContents, HoverParams, Location,
    MarkedString, PartialResultParams, Position, ReferenceContext, ReferenceParams,
    TextDocumentIdentifier, TextDocumentPositionParams, Uri, WorkDoneProgressParams,
};
use tower_lsp_server::LspService;

use super::handlers::navigation::Uses;
use super::uri::{source_file_key, FileUriExt as _};
use super::{analysis, handlers, position_to_offset, workspace, DocumentState, HewLanguageServer};

/// A range of source text.
#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord, Serialize)]
pub struct Place {
    pub file: PathBuf,
    pub line: usize,
    pub column: usize,
    pub end_line: usize,
    pub end_column: usize,
    /// The first line of the range, trimmed.
    pub text: String,
}

/// A declaration, with the declarations inside it.
#[derive(Debug, Clone, Serialize)]
pub struct Symbol {
    pub name: String,
    pub kind: SymbolKind,
    /// Where the name is written.
    pub place: Place,
    /// The line the declaration ends on.
    pub last_line: usize,
    #[serde(skip_serializing_if = "Vec::is_empty")]
    pub members: Vec<Symbol>,
}

/// A function on the other end of a call.
#[derive(Debug, Clone, Serialize)]
pub struct CallPeer {
    pub name: String,
    /// The declaration, unless the call goes through a value or into the
    /// runtime.
    pub place: Option<Place>,
    /// The calls themselves.
    pub calls: Vec<Place>,
}

/// Who calls a function, and what it calls.
#[derive(Debug, Clone, Serialize)]
pub struct Calls {
    pub name: String,
    pub place: Place,
    pub callers: Vec<CallPeer>,
    pub callees: Vec<CallPeer>,
    /// Where else the function could be called: names the compiler cannot
    /// explain, and uses that pass the function on instead of calling it.
    #[serde(skip)]
    pub unresolved: Vec<Place>,
}

/// The uses of a name.
#[derive(Debug, Clone)]
pub struct References {
    pub places: Vec<Place>,
    /// Same-named places that the compiler cannot explain, so that they could
    /// be uses too.
    pub unresolved: Vec<Place>,
}

/// A 1-based line and character column in a file.
#[derive(Debug, Clone)]
pub struct Cursor {
    pub file: PathBuf,
    pub line: usize,
    pub column: usize,
}

/// A source tree that can be asked questions. It reads files from disk and
/// changes nothing.
pub struct Session {
    service: LspService<HewLanguageServer>,
    roots: Vec<PathBuf>,
    pkg_paths: Vec<PathBuf>,
    editor: EditorNames,
}

/// How an editor spells the files that a session knows by their real path. A
/// folder can sit behind a link, and Windows has short names for long ones.
#[derive(Default)]
struct EditorNames {
    /// The open documents, by the URI of the real path.
    open: HashMap<Uri, Uri>,
    /// Each root's real path, as its URI spells it, and the editor's. A URI
    /// drops the `\\?\` that Windows puts before a real path.
    roots: Vec<(PathBuf, PathBuf)>,
}

impl EditorNames {
    fn of(&self, uri: Uri) -> Uri {
        if let Some(open) = self.open.get(&uri) {
            return open.clone();
        }
        let spelled = uri.to_checked_file_path().and_then(|path| {
            self.roots.iter().find_map(|(real, spelled)| {
                let inside = path.strip_prefix(real).ok()?;
                Uri::from_checked_file_path(spelled.join(inside))
            })
        });
        spelled.unwrap_or(uri)
    }
}

impl std::fmt::Debug for Session {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        formatter
            .debug_struct("Session")
            .field("roots", &self.roots)
            .finish_non_exhaustive()
    }
}

impl Session {
    /// Answer questions about the files under `root`.
    #[must_use]
    pub fn new(root: PathBuf, pkg_paths: Vec<PathBuf>) -> Self {
        let paths = pkg_paths.clone();
        let (service, _) = LspService::new(move |client| {
            HewLanguageServer::new_with_options(client, paths.clone())
        });
        Self {
            service,
            roots: vec![root],
            pkg_paths,
            editor: EditorNames::default(),
        }
    }

    /// Answer questions about the files under `roots`, where an open document
    /// says what the editor holds instead of the file on disk.
    pub(super) fn of_editor(
        roots: Vec<PathBuf>,
        pkg_paths: Vec<PathBuf>,
        documents: Vec<(Uri, DocumentState)>,
    ) -> Self {
        let mut session = Self::new(PathBuf::new(), pkg_paths);
        session.roots = roots
            .iter()
            .map(|root| workspace::normalize_workspace_path(root))
            .collect();
        session.editor.roots = roots
            .into_iter()
            .filter_map(|root| {
                let real = source_file_key(&Uri::from_checked_file_path(&root)?);
                Some((real.to_checked_file_path()?.into_owned(), root))
            })
            .collect();
        for (uri, document) in documents {
            let key = source_file_key(&uri);
            session.server().documents.insert(key.clone(), document);
            session.editor.open.insert(key, uri);
        }
        session
    }

    /// Every use that an editor lists for a position.
    pub(super) fn editor_references(&self, params: &ReferenceParams) -> Option<Vec<Location>> {
        let mut params = params.clone();
        let asked = &mut params.text_document_position.text_document.uri;
        *asked = source_file_key(asked);
        self.load_mentions(&params.text_document_position);
        let mut found = handlers::navigation::references(self.server(), &params)?;
        for location in &mut found {
            location.uri = self.editor.of(location.uri.clone());
        }
        Some(found)
    }

    /// The type, signature and documentation of what the cursor is on, as
    /// Markdown.
    ///
    /// # Errors
    /// The file cannot be read, or has no such position.
    pub fn hover(&self, cursor: &Cursor) -> Result<Option<String>, String> {
        let target = self.target(cursor)?;
        let answer = handlers::language_features::hover(
            self.server(),
            &HoverParams {
                text_document_position_params: target,
                work_done_progress_params: WorkDoneProgressParams::default(),
            },
        );
        Ok(answer.map(|hover| match hover.contents {
            HoverContents::Markup(markup) => markup.value,
            HoverContents::Scalar(text) => marked(text),
            HoverContents::Array(parts) => parts
                .into_iter()
                .map(marked)
                .collect::<Vec<_>>()
                .join("\n\n"),
        }))
    }

    /// Where the thing under the cursor is declared.
    ///
    /// # Errors
    /// The file cannot be read, or has no such position.
    pub fn definition(&self, cursor: &Cursor) -> Result<Vec<Place>, String> {
        let target = self.target(cursor)?;
        Ok(places(&self.definition_of(target)))
    }

    /// Every use of the thing under the cursor in the tree, and its
    /// declaration.
    ///
    /// # Errors
    /// The file cannot be read, or has no such position.
    pub fn references(&self, cursor: &Cursor) -> Result<References, String> {
        let target = self.target(cursor)?;
        self.load_mentions(&target);
        let uses = self.uses_of(target, true);
        Ok(References {
            places: places(&uses.references),
            unresolved: places(&[uses.guesses, uses.unresolved].concat()),
        })
    }

    /// The declarations in one file.
    ///
    /// # Errors
    /// The file cannot be read.
    pub fn outline(&self, file: &Path) -> Result<Vec<Symbol>, String> {
        let source = read(file)?;
        let parsed = hew_parser::parse(&source);
        let lines = compute_line_offsets(&source);
        Ok(build_document_symbols(&source, &parsed)
            .iter()
            .map(|symbol| to_symbol(file, &source, &lines, symbol))
            .collect())
    }

    /// The declarations under the root whose name contains `name`, in any
    /// letter case. Members carry the name of what declares them.
    #[must_use]
    pub fn symbols(&self, name: &str) -> Vec<Symbol> {
        let wanted = name.to_lowercase();
        let mut found = Vec::new();
        for file in self.files() {
            for symbol in self.outline(&file).unwrap_or_default() {
                collect_named(symbol, "", &wanted, &mut found);
            }
        }
        found
    }

    /// The callers and callees of the function under the cursor, or of the
    /// function around it.
    ///
    /// # Errors
    /// The file cannot be read, or has no such position.
    pub fn calls(&self, cursor: &Cursor) -> Result<Option<Calls>, String> {
        let target = self.target(cursor)?;
        let declared = self
            .definition_of(target.clone())
            .into_iter()
            .find_map(|location| self.callable_at(&location, false));
        let here = Location {
            uri: target.text_document.uri.clone(),
            range: tower_lsp_server::ls_types::Range::new(target.position, target.position),
        };
        let Some(callable) = declared
            .or_else(|| self.callable_at(&here, false))
            .or_else(|| self.callable_at(&here, true))
        else {
            return Ok(None);
        };
        self.load_mentions(&callable.name_position);
        let (callers, unresolved) = self.callers(&callable);
        Ok(Some(Calls {
            callers,
            unresolved,
            callees: self.callees(&callable),
            name: callable.name,
            place: callable.place,
        }))
    }

    /// How many errors the compiler reports for `file` once a question has
    /// loaded it. Answers about a broken file can be incomplete.
    #[must_use]
    pub fn errors(&self, file: &Path) -> usize {
        use tower_lsp_server::ls_types::DiagnosticSeverity;
        uri_of(file)
            .ok()
            .and_then(|uri| {
                let document = self.server().documents.get(&uri)?;
                Some(
                    document
                        .diagnostics_by_uri
                        .values()
                        .flatten()
                        .filter(|diagnostic| diagnostic.severity == Some(DiagnosticSeverity::ERROR))
                        .count(),
                )
            })
            .unwrap_or(0)
    }

    fn server(&self) -> &HewLanguageServer {
        self.service.inner()
    }

    fn files(&self) -> Vec<PathBuf> {
        let mut files = workspace::workspace_symbol_paths(&dashmap::DashMap::new(), &self.roots);
        // Installed packages are copies that the next install replaces.
        files.retain(|file| {
            !self
                .roots
                .iter()
                .find_map(|root| file.strip_prefix(root).ok())
                .unwrap_or(file)
                .components()
                .any(|component| component.as_os_str() == ".hew")
        });
        files.sort();
        files.dedup();
        files
    }

    /// Load the cursor's file and translate the cursor to the protocol's
    /// 0-based UTF-16 position.
    fn target(&self, cursor: &Cursor) -> Result<TextDocumentPositionParams, String> {
        let source = read(&cursor.file)?;
        let line = source
            .split('\n')
            .nth(cursor.line.wrapping_sub(1))
            .ok_or_else(|| format!("{} has no line {}", cursor.file.display(), cursor.line))?;
        let before = cursor.column.wrapping_sub(1);
        if before > line.trim_end_matches('\r').chars().count() {
            return Err(format!(
                "{}:{} has no column {}",
                cursor.file.display(),
                cursor.line,
                cursor.column
            ));
        }
        let character: usize = line.chars().take(before).map(char::len_utf16).sum();
        let uri = uri_of(&cursor.file)?;
        self.load(std::slice::from_ref(&uri));
        Ok(TextDocumentPositionParams {
            text_document: TextDocumentIdentifier { uri },
            position: Position::new(narrow(cursor.line - 1), narrow(character)),
        })
    }

    /// Analyze files that no question has needed yet.
    fn load(&self, uris: &[Uri]) {
        let documents = &self.server().documents;
        let missing: Vec<&Uri> = uris
            .iter()
            .filter(|uri| !documents.contains_key(uri))
            .collect();
        let next = AtomicUsize::new(0);
        let loaded = std::sync::Mutex::new(Vec::with_capacity(missing.len()));
        let workers = std::thread::available_parallelism()
            .map_or(1, usize::from)
            .min(missing.len());
        std::thread::scope(|scope| {
            for _ in 0..workers {
                std::thread::Builder::new()
                    .stack_size(hew_compile::COMPILER_STACK_SIZE)
                    .spawn_scoped(scope, || {
                        while let Some(uri) = missing.get(next.fetch_add(1, Ordering::Relaxed)) {
                            let source = uri
                                .to_checked_file_path()
                                .and_then(|path| std::fs::read_to_string(path).ok());
                            if let Some(source) = source {
                                let document = analysis::analyze_document(
                                    uri,
                                    &source,
                                    documents,
                                    &self.pkg_paths,
                                );
                                loaded
                                    .lock()
                                    .expect("no analysis panics while storing its result")
                                    .push(((*uri).clone(), document));
                            }
                        }
                    })
                    .expect("start analysis thread");
            }
        });
        // Kept back until now, so each file is checked against what was loaded
        // before and not against copies of its peers.
        for (uri, document) in loaded.into_inner().unwrap_or_default() {
            documents.insert(uri, document);
        }
    }

    /// Analyze every file of the tree that mentions the word at `target`: no
    /// other file can refer to it.
    fn load_mentions(&self, target: &TextDocumentPositionParams) {
        let declaration = self.definition_of(target.clone()).into_iter().next();
        if let Some(declaration) = &declaration {
            self.load(std::slice::from_ref(&declaration.uri));
        }
        let names = handlers::navigation::spellings(
            self.server(),
            &target.text_document.uri,
            target.position,
            declaration.as_ref(),
        );
        let mentions: Vec<Uri> = self
            .files()
            .into_iter()
            .filter(|file| {
                std::fs::read_to_string(file)
                    .is_ok_and(|source| names.iter().any(|name| source.contains(name)))
            })
            .filter_map(|file| uri_of(&file).ok())
            .collect();
        self.load(&mentions);
    }

    fn definition_of(&self, target: TextDocumentPositionParams) -> Vec<Location> {
        let answer = handlers::navigation::goto_definition(
            self.server(),
            &GotoDefinitionParams {
                text_document_position_params: target,
                work_done_progress_params: WorkDoneProgressParams::default(),
                partial_result_params: PartialResultParams::default(),
            },
        );
        match answer {
            None => Vec::new(),
            Some(GotoDefinitionResponse::Scalar(location)) => vec![location],
            Some(GotoDefinitionResponse::Array(locations)) => locations,
            Some(GotoDefinitionResponse::Link(links)) => links
                .into_iter()
                .map(|link| Location {
                    uri: link.target_uri,
                    range: link.target_selection_range,
                })
                .collect(),
        }
    }

    fn uses_of(&self, target: TextDocumentPositionParams, include_declaration: bool) -> Uses {
        handlers::navigation::uses(
            self.server(),
            &ReferenceParams {
                text_document_position: target,
                work_done_progress_params: WorkDoneProgressParams::default(),
                partial_result_params: PartialResultParams::default(),
                context: ReferenceContext {
                    include_declaration,
                },
            },
        )
        .unwrap_or_default()
    }

    /// The functions that call `callable`, and the places that could call it.
    fn callers(&self, callable: &Callable) -> (Vec<CallPeer>, Vec<Place>) {
        let uses = self.uses_of(callable.name_position.clone(), false);
        let mut unresolved = places(&[uses.guesses, uses.unresolved].concat());
        let mut by_file: HashMap<Uri, Vec<Location>> = HashMap::default();
        for location in uses.references {
            by_file
                .entry(location.uri.clone())
                .or_default()
                .push(location);
        }
        let mut callers: BTreeMap<Place, CallPeer> = BTreeMap::new();
        for (uri, locations) in by_file {
            let Some(file) = Opened::read(&uri) else {
                continue;
            };
            for location in locations {
                let offset = position_to_offset(&file.source, &file.lines, location.range.start);
                if file.imports.iter().any(|import| import.contains(&offset)) {
                    continue;
                }
                let call = file
                    .calls
                    .iter()
                    .find(|call| call.callee_span.contains(&offset));
                let Some((call, caller)) = call.zip(file.callable(offset, true)) else {
                    unresolved.extend(places(&[location]));
                    continue;
                };
                let place = file.place(caller.selection.start, caller.selection.end);
                callers
                    .entry(place.clone())
                    .or_insert_with(|| CallPeer {
                        name: caller.name,
                        place: Some(place),
                        calls: Vec::new(),
                    })
                    .calls
                    .push(file.place(call.span.start, call.span.end));
            }
        }
        unresolved.sort();
        unresolved.dedup();
        let mut callers: Vec<CallPeer> = callers.into_values().collect();
        for caller in &mut callers {
            caller.calls.sort();
            caller.calls.dedup();
        }
        (callers, unresolved)
    }

    fn callees(&self, callable: &Callable) -> Vec<CallPeer> {
        let uri = &callable.name_position.text_document.uri;
        let Some(file) = Opened::read(uri) else {
            return Vec::new();
        };
        self.load(std::slice::from_ref(uri));
        let mut callees: Vec<CallPeer> = Vec::new();
        for call in &file.calls {
            if !callable.body.contains(&call.span.start) {
                continue;
            }
            let name_at = call.callee_span.end.saturating_sub(1);
            let declared = self
                .definition_of(TextDocumentPositionParams {
                    text_document: TextDocumentIdentifier { uri: uri.clone() },
                    position: file.position(name_at),
                })
                .into_iter()
                .next();
            let peer = declared
                .as_ref()
                .and_then(|location| self.callable_at(location, false))
                .map_or_else(
                    || {
                        let place = declared
                            .as_ref()
                            .and_then(|location| places(std::slice::from_ref(location)).pop());
                        (call.name.clone(), place)
                    },
                    |callee| (callee.name, Some(callee.place)),
                );
            let at = file.place(call.span.start, call.span.end);
            match callees
                .iter_mut()
                .find(|callee| callee.name == peer.0 && callee.place == peer.1)
            {
                Some(callee) => callee.calls.push(at),
                None => callees.push(CallPeer {
                    name: peer.0,
                    place: peer.1,
                    calls: vec![at],
                }),
            }
        }
        callees
    }

    /// The function declared at `location`, or with `around`, the one whose
    /// body holds it.
    fn callable_at(&self, location: &Location, around: bool) -> Option<Callable> {
        let file = Opened::read(&location.uri)?;
        let offset = position_to_offset(&file.source, &file.lines, location.range.start);
        let found = file.callable(offset, around)?;
        Some(Callable {
            name: found.name,
            place: file.place(found.selection.start, found.selection.end),
            name_position: TextDocumentPositionParams {
                text_document: TextDocumentIdentifier {
                    uri: location.uri.clone(),
                },
                position: file.position(found.selection.start),
            },
            body: found.span,
        })
        .inspect(|callable| {
            self.load(std::slice::from_ref(
                &callable.name_position.text_document.uri,
            ));
        })
    }
}

fn places(locations: &[Location]) -> Vec<Place> {
    let mut files: HashMap<&Uri, Option<Opened>> = HashMap::default();
    let mut places: Vec<Place> = locations
        .iter()
        .filter_map(|location| {
            let file = files
                .entry(&location.uri)
                .or_insert_with(|| Opened::read(&location.uri))
                .as_ref()?;
            let start = position_to_offset(&file.source, &file.lines, location.range.start);
            let end = position_to_offset(&file.source, &file.lines, location.range.end);
            Some(file.place(start, end))
        })
        .collect();
    places.sort();
    places.dedup();
    places
}

struct Callable {
    name: String,
    place: Place,
    name_position: TextDocumentPositionParams,
    body: std::ops::Range<usize>,
}

struct Found {
    name: String,
    span: std::ops::Range<usize>,
    selection: std::ops::Range<usize>,
}

/// A parsed file, for mapping between offsets, places and declarations.
struct Opened {
    path: PathBuf,
    source: String,
    lines: Vec<usize>,
    symbols: Vec<SymbolInfo>,
    calls: Vec<CallSite>,
    imports: Vec<std::ops::Range<usize>>,
}

impl Opened {
    fn read(uri: &Uri) -> Option<Self> {
        let path = uri.to_checked_file_path()?.into_owned();
        let source = std::fs::read_to_string(&path).ok()?;
        let parsed = hew_parser::parse(&source);
        Some(Self {
            path,
            lines: compute_line_offsets(&source),
            symbols: build_document_symbols(&source, &parsed),
            calls: collect_calls_in_parse_result(&parsed),
            imports: parsed
                .program
                .items
                .iter()
                .filter(|(item, _)| matches!(item, hew_parser::ast::Item::Import(_)))
                .map(|(_, span)| span.clone())
                .collect(),
            source,
        })
    }

    fn position(&self, offset: usize) -> Position {
        let (line, character) =
            hew_analysis::util::offset_to_line_col(&self.source, &self.lines, offset);
        Position::new(narrow(line), narrow(character))
    }

    fn place(&self, start: usize, end: usize) -> Place {
        place(&self.path, &self.source, &self.lines, start, end)
    }

    /// The innermost function whose name, or with `around` whose whole
    /// declaration, holds `offset`.
    fn callable(&self, offset: usize, around: bool) -> Option<Found> {
        fn visit(
            symbols: &[SymbolInfo],
            owner: &str,
            offset: usize,
            around: bool,
            found: &mut Option<Found>,
        ) {
            for symbol in symbols {
                let name = qualified(owner, &symbol.name);
                let span = if around {
                    symbol.span
                } else {
                    symbol.selection_span
                };
                let callable = matches!(
                    symbol.kind,
                    SymbolKind::Function | SymbolKind::Method | SymbolKind::Constructor
                );
                if callable && (span.start..span.end.max(span.start + 1)).contains(&offset) {
                    *found = Some(Found {
                        name: name.clone(),
                        span: symbol.span.start..symbol.span.end,
                        selection: symbol.selection_span.start..symbol.selection_span.end,
                    });
                }
                visit(&symbol.children, &name, offset, around, found);
            }
        }
        let mut found = None;
        visit(&self.symbols, "", offset, around, &mut found);
        found
    }
}

fn qualified(owner: &str, name: &str) -> String {
    // The methods of `impl Trait for Type<T>` belong to `Type`.
    let owner = owner.strip_prefix("impl ").map_or(owner, |block| {
        let target = block.rsplit(" for ").next().unwrap_or(block);
        target.split('<').next().unwrap_or(target)
    });
    if owner.is_empty() {
        name.to_string()
    } else {
        format!("{owner}.{name}")
    }
}

fn collect_named(symbol: Symbol, owner: &str, wanted: &str, found: &mut Vec<Symbol>) {
    let name = qualified(owner, &symbol.name);
    let members = symbol.members;
    let declares = !matches!(symbol.kind, SymbolKind::Module | SymbolKind::Impl);
    if declares && symbol.name.to_lowercase().contains(wanted) {
        found.push(Symbol {
            name: name.clone(),
            members: Vec::new(),
            ..symbol
        });
    }
    for member in members {
        collect_named(member, &name, wanted, found);
    }
}

fn to_symbol(file: &Path, source: &str, lines: &[usize], symbol: &SymbolInfo) -> Symbol {
    Symbol {
        name: symbol.name.clone(),
        kind: symbol.kind,
        place: place(
            file,
            source,
            lines,
            symbol.selection_span.start,
            symbol.selection_span.end,
        ),
        last_line: line_column(source, lines, symbol.span.end).0,
        members: symbol
            .children
            .iter()
            .map(|child| to_symbol(file, source, lines, child))
            .collect(),
    }
}

fn place(file: &Path, source: &str, lines: &[usize], start: usize, end: usize) -> Place {
    let (line, column) = line_column(source, lines, start);
    let (end_line, end_column) = line_column(source, lines, end);
    Place {
        file: file.to_path_buf(),
        line,
        column,
        end_line,
        end_column,
        text: source
            .split('\n')
            .nth(line - 1)
            .unwrap_or_default()
            .trim()
            .to_string(),
    }
}

/// 1-based line and character column.
fn line_column(source: &str, lines: &[usize], offset: usize) -> (usize, usize) {
    let mut offset = offset.min(source.len());
    while !source.is_char_boundary(offset) {
        offset -= 1;
    }
    let line = lines.partition_point(|start| *start <= offset).max(1);
    (line, source[lines[line - 1]..offset].chars().count() + 1)
}

fn marked(text: MarkedString) -> String {
    match text {
        MarkedString::String(text) => text,
        MarkedString::LanguageString(code) => {
            format!("```{}\n{}\n```", code.language, code.value)
        }
    }
}

fn read(file: &Path) -> Result<String, String> {
    std::fs::read_to_string(file)
        .map_err(|error| format!("cannot read {}: {error}", file.display()))
}

fn uri_of(file: &Path) -> Result<Uri, String> {
    let path = file
        .canonicalize()
        .map_err(|error| format!("cannot read {}: {error}", file.display()))?;
    Uri::from_checked_file_path(&path)
        .ok_or_else(|| format!("{} is not a file path", path.display()))
}

fn narrow(value: usize) -> u32 {
    u32::try_from(value).unwrap_or(u32::MAX)
}
