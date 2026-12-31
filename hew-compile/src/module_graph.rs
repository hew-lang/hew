//! Module-graph assembly, prelude module attachment, cycle reporting, and macro expansion.

use rustc_hash::{FxHashMap as HashMap, FxHashSet as HashSet};
use std::collections::BTreeMap;
use std::ops::Range;
use std::path::{Path, PathBuf};
use std::sync::Arc;

use hew_parser::ast::{ImportDecl, Item, Program, Spanned};
use hew_parser::module::ModulePath;

use crate::diagnostics::{display_path, FrontendDiagnostic, FrontendFailure, FrontendMessageNote};
use crate::frontend_options::FrontendOptions;
use crate::manifest::ProjectContext;
use crate::module_loader::{
    anchor_for, canonical_direct_stdlib_module_for_source, comparable_std_roots, import_segments,
    module_id_from_file, resolve_file_imports_internal, resolve_prelude_std_source,
    undeclared_imports, ImportResolutionContext,
};
use crate::source_set::{read_source, resolve_candidate, SourceSet};

pub(crate) fn resolve_imports_internal(
    program: &mut Program,
    source: &str,
    input: &str,
    project: &ProjectContext,
    options: &FrontendOptions,
    diagnostics: &mut Vec<FrontendDiagnostic>,
) -> Result<(), FrontendFailure> {
    inject_implicit_imports(&mut program.items, source);

    let input_path = Path::new(input);
    let std_roots = options.std_roots();
    inject_prelude_module_loads(
        &mut program.items,
        input_path,
        &std_roots,
        &options.documents,
    );
    let mut import_ctx = ImportResolutionContext {
        in_progress_imports: HashSet::default(),
        resolved_imports: HashMap::default(),
        manifest_deps: project.manifest_deps.as_deref(),
        extra_pkg_path: options.pkg_path.as_deref(),
        locked_versions: project.locked_versions.as_deref(),
        package_name: project.package_name.as_deref(),
        project_dir: &project.project_dir,
        import_dirs: &options.import_dirs,
        std_roots: &std_roots,
        documents: &options.documents,
    };
    let input_canonical = resolve_candidate(&options.documents, input_path)
        .unwrap_or_else(|| input_path.to_path_buf());
    let undeclared = undeclared_imports(&input_canonical, &program.items, &import_ctx)?;
    if !undeclared.is_empty() {
        return Err(FrontendFailure::new("undeclared dependencies", undeclared));
    }
    let module_graph = build_module_graph_with_diagnostics(
        input_path,
        &mut program.items,
        program.module_doc.clone(),
        &mut import_ctx,
        diagnostics,
    )?;
    program.module_graph = Some(module_graph);
    let has_prepared_expansions = !options.documents.prepared_expansions.templates.is_empty()
        || !options.documents.prepared_expansions.expansions.is_empty();
    let needs_expansion = has_prepared_expansions
        || !program.expansions.is_empty()
        || module_graph_needs_expansion(
            program.module_graph.as_ref().expect("graph was built"),
            &input_canonical,
            source,
            &options.documents,
        );
    if needs_expansion {
        let mut sources = BTreeMap::new();
        for module in program
            .module_graph
            .as_ref()
            .expect("graph was built")
            .modules
            .values()
        {
            for path in &module.source_paths {
                if let Ok(text) = read_source(&options.documents, path) {
                    sources.insert(path.clone(), text.to_string());
                }
            }
        }
        sources.insert(input_canonical, source.to_string());
        if has_prepared_expansions {
            program.expansions = (*options.documents.prepared_expansions).clone();
        }
        if let Err((path, error)) = hew_expand::expand_program_with_shared_modules(
            program,
            sources,
            |path| {
                options
                    .documents
                    .std_file(path)
                    .is_some_and(|file| !file.needs_expansion())
            },
            |path| options.documents.example(path),
        ) {
            let text = options
                .documents
                .admitted_text(&path)
                .unwrap_or_else(|| Arc::from(source));
            return Err(FrontendFailure::new(
                "macro expansion failed",
                vec![FrontendDiagnostic::parse(
                    text,
                    &display_path(options.documents.diagnostic_path(&path)),
                    error,
                )],
            ));
        }
    }
    Ok(())
}

/// Fast-path check before reading module sources and constructing a macro
/// expansion registry. Returns `true` if any module contains macro syntax or
/// a non-builtin `#[...]` attribute.
fn module_graph_needs_expansion(
    graph: &hew_parser::module::ModuleGraph,
    input_canonical: &Path,
    root_source: &str,
    documents: &SourceSet,
) -> bool {
    if hew_expand::source_contains_non_builtin_attribute(root_source) {
        return true;
    }
    // Every resolved import is represented in the graph. Inspect each
    // source once, without walking back into it through its importers.
    graph.modules.values().any(|module| {
        let mut shared = !module.source_paths.is_empty();
        for path in &module.source_paths {
            if let Some(file) = documents.std_file(path) {
                if file.needs_expansion() {
                    return true;
                }
                continue;
            }
            shared = false;
            if path != input_canonical
                && documents
                    .admitted_text(path)
                    .or_else(|| read_source(documents, path).ok())
                    .is_some_and(|text| hew_expand::source_contains_non_builtin_attribute(&text))
            {
                return true;
            }
        }
        !shared
            && module.items.iter().any(|(item, _)| {
                !matches!(item, Item::Import(_)) && hew_expand::item_contains_macro_syntax(item)
            })
    })
}

pub fn inject_implicit_imports(items: &mut Vec<Spanned<Item>>, source: &str) {
    let existing = items
        .iter()
        .filter_map(|(item, _)| {
            if let Item::Import(decl) = item {
                if !decl.path.segments.is_empty() {
                    return Some(import_segments(&decl.path).join("::"));
                }
            }
            None
        })
        .collect::<HashSet<_>>();

    let mut needed: Vec<&[&str]> = Vec::new();
    if source_contains_regex_literal(source) {
        let path: &[&str] = &["std", "text", "regex"];
        let key = path.join("::");
        if !existing.contains(&key) {
            needed.push(path);
        }
    }

    let mut seen = HashSet::default();
    for path in needed {
        let key = path.join("::");
        if seen.insert(key) {
            items.push((
                Item::Import(ImportDecl {
                    path: hew_parser::ast::Path::from_spellings(path),
                    spec: Some(hew_parser::ast::ImportSpec::Names(Vec::new())),
                    selection_trailing_comma: false,
                    module_alias: None,
                    file_path: None,
                    resolved_items: None,
                    resolved_item_source_paths: Vec::new(),
                    resolved_source_paths: Vec::new(),
                }),
                0..0,
            ));
        }
    }
}

/// Load the modules whose declarations the prelude publishes. `monitor`
/// returns a `MonitorRef`, so `std.link_monitor` belongs to every program that
/// could name one; the import selects no names, so it loads the declarations
/// without binding anything. A standard-library module checked directly is
/// the prelude's own floor and loads nothing: `std.link_monitor` would import
/// itself, and `std.failure` would close a cycle through it. Stream's ordinary
/// source methods also belong to every program, including programs that obtain
/// a Stream from an actor without importing std.stream. Loading it through the
/// normal resolver retains its transitive codec declarations and identities.
fn inject_prelude_module_loads(
    items: &mut Vec<Spanned<Item>>,
    input: &Path,
    std_roots: &[PathBuf],
    documents: &SourceSet,
) {
    if canonical_direct_stdlib_module_for_source(input, std_roots, documents).is_some() {
        return;
    }
    for leaf in hew_types::stdlib_authority::IMPLICIT_PRELUDE_MODULE_LOADS {
        let path = ["std", leaf];
        let already_imported = items.iter().any(
            |(item, _)| matches!(item, Item::Import(decl) if import_segments(&decl.path) == path),
        );
        if already_imported {
            continue;
        }
        items.push((
            Item::Import(ImportDecl {
                path: hew_parser::ast::Path::from_spellings(&path),
                spec: Some(hew_parser::ast::ImportSpec::Names(Vec::new())),
                selection_trailing_comma: false,
                module_alias: None,
                file_path: None,
                resolved_items: None,
                resolved_item_source_paths: Vec::new(),
                resolved_source_paths: Vec::new(),
            }),
            0..0,
        ));
    }
}

const MAX_INTERPOLATION_SCAN_DEPTH: usize = 256;

fn source_contains_regex_literal(source: &str) -> bool {
    // Regex literals always begin with the `re"` token prefix.
    if !source.contains("re\"") {
        return false;
    }
    tokens_contain_regex_literal(hew_lexer::Lexer::new(source), 0)
}

fn fragment_contains_regex_literal(fragment: &str, depth: usize) -> bool {
    if depth >= MAX_INTERPOLATION_SCAN_DEPTH || !fragment.contains("re\"") {
        return false;
    }
    tokens_contain_regex_literal(hew_lexer::lex_fragment(fragment).into_iter(), depth)
}

fn tokens_contain_regex_literal<'src>(
    mut tokens: impl Iterator<Item = (hew_lexer::Token<'src>, hew_lexer::Span)>,
    depth: usize,
) -> bool {
    tokens.any(|(token, _)| match token {
        hew_lexer::Token::RegexLiteral(_) => true,
        hew_lexer::Token::InterpolatedString(raw) if raw.contains("re\"") => {
            let mut errors = Vec::new();
            hew_parser::parser::interpolation_spans(raw, 0, &mut errors)
                .into_iter()
                .any(|span| fragment_contains_regex_literal(&raw[span], depth + 1))
        }
        _ => false,
    })
}

/// Render a module-graph [`CycleError`](hew_parser::module::CycleError) into a
/// positioned diagnostic: the first edge on the cycle path becomes the
/// diagnostic's primary location, every remaining edge becomes a note in path
/// order (each pointing into the module that declares that import), and a
/// help line steers the fix.
///
/// A cycle where every module's entry file lives in the same directory is the
/// directory-module shape described in spec 3.5.1 — the fix is to promote
/// that directory to a directory module rather than importing between its
/// files. That needs the directory to lie strictly below a package or std
/// anchor: the anchor directory itself holds otherwise unrelated top-level
/// modules, and a loose directory first needs a package. Otherwise the fix is
/// a shared module both sides import.
///
/// Falls back to the bare chain message if a cycle member is missing from
/// `graph` or its source cannot be re-read; both should be unreachable.
fn cycle_error_to_frontend_failure(
    graph: &hew_parser::module::ModuleGraph,
    cycle_err: &hew_parser::module::CycleError,
    std_roots: &[PathBuf],
    documents: &SourceSet,
) -> FrontendFailure {
    let chain = cycle_err.to_string();
    let edge_count = cycle_err.import_spans.len();

    let mut locations: Vec<(PathBuf, Arc<str>, Range<usize>, String)> =
        Vec::with_capacity(edge_count);
    for i in 0..edge_count {
        let from_module = cycle_err.cycle[i].dotted();
        let to_module = cycle_err.cycle[i + 1].dotted();
        let Some(source_path) = graph
            .modules
            .get(&cycle_err.cycle[i])
            .and_then(|module| module.source_paths.first())
        else {
            return FrontendFailure::message_only(chain);
        };
        let Ok(source) = read_source(documents, source_path) else {
            return FrontendFailure::message_only(chain);
        };
        let label = match (i == 0, i + 1 == edge_count) {
            (true, true) => format!(
                "import cycle: `{from_module}` imports `{to_module}`, closing the cycle on itself"
            ),
            (true, false) => format!("import cycle: `{from_module}` imports `{to_module}` here"),
            (false, true) => {
                format!("`{from_module}` imports `{to_module}` here, closing the cycle")
            }
            (false, false) => format!("`{from_module}` imports `{to_module}` here"),
        };
        locations.push((
            source_path.clone(),
            source,
            cycle_err.import_spans[i].clone(),
            label,
        ));
    }

    let shared_dir = locations[0].0.parent();
    let same_directory = shared_dir.is_some()
        && locations
            .windows(2)
            .all(|pair| pair[0].0.parent() == pair[1].0.parent());
    let anchor = anchor_for(&locations[0].0, std_roots, documents)
        .unwrap_or(hew_types::module_registry::ModuleAnchor::Loose);
    let below_anchor = anchor.dir().is_some_and(|dir| {
        shared_dir.is_some_and(|shared| shared != dir && shared.starts_with(dir))
    });
    let is_loose = matches!(anchor, hew_types::module_registry::ModuleAnchor::Loose);
    let help = if same_directory && (below_anchor || is_loose) {
        let dir_name = locations[0]
            .0
            .parent()
            .and_then(Path::file_name)
            .and_then(|name| name.to_str())
            .unwrap_or("<dir>");
        let package = if is_loose {
            "; directory modules belong to a package, so run `hew init` first"
        } else {
            ""
        };
        format!(
            "these modules share one directory; make `{dir_name}/{dir_name}.hew` the entry and \
             let the others be peers (spec 3.5.1), then drop the imports between them{package}"
        )
    } else {
        "move the shared declarations into a module both sides import".to_string()
    };

    let (first_path, first_source, first_span, first_label) = locations[0].clone();
    let notes = locations[1..]
        .iter()
        .map(|(path, source, span, label)| FrontendMessageNote {
            message: label.clone(),
            span: span.clone(),
            source: Arc::clone(source),
            filename: path.display().to_string(),
        })
        .collect();

    FrontendFailure::coded_message_with_notes(
        "E_IMPORT_CYCLE",
        first_label,
        first_span,
        &first_source,
        &first_path.display().to_string(),
        notes,
        vec![help],
    )
}

fn rewrite_direct_stdlib_module_root(
    module_graph: &mut hew_parser::module::ModuleGraph,
    items: &mut Vec<Spanned<Item>>,
    source_file: &Path,
    std_roots: &[PathBuf],
    documents: &SourceSet,
) -> Result<(), FrontendFailure> {
    use hew_parser::module::Module;

    let Some(stdlib_id) =
        canonical_direct_stdlib_module_for_source(source_file, std_roots, documents)
    else {
        return Ok(());
    };

    let original_root = module_graph.root.clone();
    let Some(mut stdlib_module) = module_graph.modules.remove(&original_root) else {
        return Ok(());
    };

    stdlib_module.id = stdlib_id.clone();
    module_graph.root = ModulePath::root();
    module_graph.modules.insert(stdlib_id, stdlib_module);
    module_graph
        .add_module(Module {
            id: module_graph.root.clone(),
            items: Vec::new().into(),
            imports: Vec::new(),
            source_paths: Vec::new(),
            doc: None,
        })
        .expect("synthetic floor-check root is unique");
    module_graph.compute_topo_order().map_err(|cycle_err| {
        cycle_error_to_frontend_failure(module_graph, &cycle_err, std_roots, documents)
    })?;
    items.clear();

    Ok(())
}

fn build_module_graph_with_diagnostics(
    source_file: &Path,
    items: &mut Vec<Spanned<Item>>,
    module_doc: Option<String>,
    ctx: &mut ImportResolutionContext<'_>,
    diagnostics: &mut Vec<FrontendDiagnostic>,
) -> Result<hew_parser::module::ModuleGraph, FrontendFailure> {
    use hew_parser::module::{Module, ModuleGraph};

    let input_canonical =
        resolve_candidate(ctx.documents, source_file).unwrap_or_else(|| source_file.to_path_buf());
    let source_dir = input_canonical.parent().unwrap_or(Path::new("."));

    ctx.in_progress_imports.insert(input_canonical.clone());
    let resolve_result =
        resolve_file_imports_internal(&input_canonical, items, ctx, diagnostics, false);
    ctx.in_progress_imports.remove(&input_canonical);
    resolve_result?;

    let root_id = module_id_from_file(source_dir, &input_canonical);
    let mut graph = ModuleGraph::new(root_id.clone());
    let mut seen_ids: HashSet<ModulePath> = HashSet::from_iter([root_id.clone()]);
    let mut ids_by_source = HashMap::from_iter([(input_canonical.clone(), root_id.clone())]);

    let root_imports = extract_module_info(
        items,
        &input_canonical,
        source_dir,
        &input_canonical,
        &root_id,
        ctx.documents,
        ctx.std_roots,
        &mut graph,
        &mut seen_ids,
        &mut ids_by_source,
    );

    let root_module = Module {
        id: root_id,
        items: items.clone().into(),
        imports: root_imports,
        source_paths: vec![input_canonical.clone()],
        doc: module_doc,
    };
    graph
        .add_module(root_module)
        .expect("root module id is unique");

    if let Err(cycle_err) = graph.compute_topo_order() {
        return Err(cycle_error_to_frontend_failure(
            &graph,
            &cycle_err,
            &comparable_std_roots(ctx.std_roots, ctx.documents),
            ctx.documents,
        ));
    }

    add_prelude_std_modules(&mut graph, Some(ctx.documents), |name| {
        resolve_prelude_std_source(ctx, name).map(|(path, source)| (Some(path), source))
    })?;

    rewrite_direct_stdlib_module_root(
        &mut graph,
        items,
        &input_canonical,
        &comparable_std_roots(ctx.std_roots, ctx.documents),
        ctx.documents,
    )?;

    // Canonical module IDs may share a final component. Reject only when two
    // whole-module imports in the SAME source scope publish the same surface
    // binding for different canonical paths. Distinct module aliases are
    // unambiguous; named/glob symbol bindings remain checker-owned.
    if let Err(msg) = check_ambiguous_module_import_bindings(&graph) {
        return Err(FrontendFailure::message_only(msg));
    }

    if let Err(msg) = check_duplicate_actor_layout_names(&graph) {
        return Err(FrontendFailure::message_only(msg));
    }

    Ok(graph)
}

/// Give a single-source program, parsed without import resolution, the same
/// standard-library modules [`build_module_graph`] adds to every program, so
/// an editor analysis lowers builtin-type methods exactly as a build does. It
/// has no module search path, so the sources are the ones compiled in.
///
/// # Panics
///
/// Never in practice: the root module is added to a freshly created graph,
/// and the compiled-in prelude sources parse.
pub fn attach_prelude_std_modules(program: &mut Program) {
    use hew_parser::module::{Module, ModuleGraph};
    let graph = program.module_graph.get_or_insert_with(|| {
        let root = ModulePath::root();
        let mut graph = ModuleGraph::new(root.clone());
        graph
            .add_module(Module {
                id: root.clone(),
                items: program.items.clone().into(),
                imports: Vec::new(),
                source_paths: Vec::new(),
                doc: program.module_doc.clone(),
            })
            .expect("a fresh graph has no root module");
        graph.topo_order.push(root);
        graph
    });
    add_prelude_std_modules(graph, None, |name| {
        let (_, source) = hew_types::stdlib_authority::IMPLICIT_PRELUDE_STD_SOURCES
            .iter()
            .find(|(leaf, _)| *leaf == name)
            .expect("every prelude module has a compiled-in source");
        Ok((None, Arc::from(*source)))
    })
    .expect("the compiled-in prelude sources parse");
}

/// Methods on builtin types are always available, like `.len()`: the
/// standard-library modules that own them join every program as ordinary
/// modules unless the program already imports them. A filesystem-selected
/// builtins source enters the graph in full, allowing the checker and HIR to
/// share its declaration occurrences. When analysis uses compiled-in sources,
/// the checker's embedded builtin registration already owns those declarations.
fn add_prelude_std_modules(
    graph: &mut hew_parser::module::ModuleGraph,
    documents: Option<&SourceSet>,
    mut source_for: impl FnMut(&str) -> Result<(Option<PathBuf>, Arc<str>), FrontendFailure>,
) -> Result<(), FrontendFailure> {
    use hew_parser::module::Module;
    for (name, _) in &hew_types::stdlib_authority::IMPLICIT_PRELUDE_STD_SOURCES {
        let id = ModulePath::new(["std", *name]);
        if graph.modules.contains_key(&id) {
            continue;
        }
        let (path, source) = source_for(name)?;
        if *name == "builtins" && path.is_none() {
            continue;
        }
        let file = path.as_ref().and_then(|path| documents?.std_file(path));
        let items = parse_prelude_std_items(name, path.as_deref(), &source, file)?;
        graph
            .add_module(Module {
                id: id.clone(),
                items,
                imports: Vec::new(),
                source_paths: path.into_iter().collect(),
                doc: None,
            })
            .expect("prelude module absence was checked");
        graph.topo_order.push(id);
    }
    Ok(())
}

fn parse_prelude_std_items(
    name: &str,
    path: Option<&Path>,
    source: &Arc<str>,
    file: Option<&crate::checked_std::StdFile>,
) -> Result<Arc<Vec<Spanned<Item>>>, FrontendFailure> {
    let filename = path.map_or_else(|| format!("std/{name}.hew"), display_path);
    let (items, errors) = if let Some(file) = file {
        let parsed = file.parse();
        (Arc::clone(&parsed.items), parsed.errors.clone())
    } else {
        let parsed = hew_parser::parse(source);
        (parsed.program.items.into(), parsed.errors)
    };
    if errors
        .iter()
        .any(|error| error.severity == hew_parser::Severity::Error)
    {
        return Err(FrontendFailure::new(
            format!("Error: the standard library source {filename} does not parse"),
            errors
                .into_iter()
                .map(|error| FrontendDiagnostic::parse(Arc::clone(source), &filename, error))
                .collect(),
        ));
    }
    Ok(items)
}

fn check_ambiguous_module_import_bindings(
    graph: &hew_parser::module::ModuleGraph,
) -> Result<(), String> {
    for (owner_id, module) in &graph.modules {
        let mut seen = HashMap::default();
        for (index, (item, _)) in module.items.iter().enumerate() {
            let Item::Import(import) = item else {
                continue;
            };
            if import.path.segments.is_empty() || import.spec.is_some() {
                continue;
            }
            let source = import_segments(&import.path).join(".");
            let binding = import
                .module_alias
                .or_else(|| import.path.last())
                .expect("non-file module imports have a path");
            let file = graph
                .item_source(owner_id, index)
                .or_else(|| module.source_paths.first());
            if let Some(existing) = seen.insert((file, binding.name), source.clone()) {
                if existing != source {
                    return Err(format!(
                        "Error: module `{}` imports both `{existing}` and `{source}` \
                         under the ambiguous binding `{binding}`. \
                         Give one import a distinct module alias.",
                        owner_id.to_string().replace("::", ".")
                    ));
                }
            }
        }
    }
    Ok(())
}

/// Reject a single module (or the root program) declaring two actors with
/// the same name.
///
/// Actor identity is the qualified `(defining-module, name)` pair, so
/// same-named actors from DIFFERENT modules are legal and keep distinct
/// layouts, handle types, and native symbols.  Within one module the
/// qualified identities collide — `bank.Account` twice — and no spawn
/// spelling could tell them apart, so that shape stays a hard error.
fn check_duplicate_actor_layout_names(
    graph: &hew_parser::module::ModuleGraph,
) -> Result<(), String> {
    for mod_id in &graph.topo_order {
        let Some(module) = graph.modules.get(mod_id) else {
            continue;
        };
        let mut seen: HashSet<&str> = HashSet::default();
        for (item, _) in module.items.iter() {
            let Item::Actor(actor) = item else { continue };
            if !seen.insert(actor.name.name.as_str()) {
                let owner = describe_actor_module(mod_id, graph);
                return Err(format!(
                    "Error: {owner} declares two actors named `{}`; the \
                     qualified actor identity is (module, name), so two \
                     declarations in one module cannot be told apart. Rename \
                     one of the actors.",
                    actor.name
                ));
            }
        }
    }
    Ok(())
}

/// Render a module id for the duplicate-actor diagnostic, naming the root
/// program explicitly instead of the bare `(root)` placeholder.
fn describe_actor_module(
    id: &hew_parser::module::ModulePath,
    graph: &hew_parser::module::ModuleGraph,
) -> String {
    if *id == graph.root {
        "the root program".to_string()
    } else {
        format!("module `{}`", id.dotted())
    }
}

/// Resolve imports and build a module graph rooted at `source_file`.
///
/// # Errors
///
/// Returns [`FrontendFailure`] when import resolution or cycle detection fails.
pub fn build_module_graph(
    source_file: &Path,
    items: &mut Vec<Spanned<Item>>,
    module_doc: Option<String>,
    ctx: &mut ImportResolutionContext<'_>,
) -> Result<hew_parser::module::ModuleGraph, FrontendFailure> {
    let mut diagnostics = Vec::new();
    build_module_graph_with_diagnostics(source_file, items, module_doc, ctx, &mut diagnostics)
}

#[expect(
    clippy::too_many_arguments,
    reason = "one module-graph frame: the source being walked, its directory, \
              the root it belongs to, the open documents, the std roots, and the \
              graph, seen-id and id-by-source state the walk threads; grouping them would hide \
              which of the three paths each argument comes from"
)]
fn extract_module_info(
    items: &[Spanned<Item>],
    current_source: &Path,
    source_dir: &Path,
    root_source: &Path,
    root_id: &hew_parser::module::ModulePath,
    documents: &SourceSet,
    std_roots: &[PathBuf],
    graph: &mut hew_parser::module::ModuleGraph,
    seen_ids: &mut HashSet<hew_parser::module::ModulePath>,
    ids_by_source: &mut HashMap<PathBuf, hew_parser::module::ModulePath>,
) -> Vec<hew_parser::module::ModuleImport> {
    use hew_parser::module::{Module, ModuleImport};

    let mut imports = Vec::new();

    for (item, span) in items {
        let Item::Import(decl) = item else { continue };

        let (module_id, first_source_path) = if !decl.path.segments.is_empty() {
            // One source is one module, however the import spelled it: a
            // package-qualified `probe.lib` and a directory-relative `lib`
            // reach the same file, and a second graph node would have the
            // checker register those declarations twice under two owners. Import
            // resolution records source paths canonically, so they compare
            // directly.
            let source = decl.resolved_source_paths.first();
            let existing = source.and_then(|source| ids_by_source.get(source).cloned());
            let module_id = existing.unwrap_or_else(|| {
                decl.resolved_source_paths
                    .iter()
                    .find_map(|path| {
                        canonical_direct_stdlib_module_for_source(path, std_roots, documents)
                    })
                    .unwrap_or_else(|| ModulePath::new(import_segments(&decl.path)))
            });
            if let Some(source) = source {
                ids_by_source
                    .entry(source.clone())
                    .or_insert_with(|| module_id.clone());
            }
            (module_id, None)
        } else if let Some(file_path) = &decl.file_path {
            let resolved = current_source
                .parent()
                .unwrap_or(source_dir)
                .join(file_path);
            let canonical = resolve_candidate(documents, &resolved).unwrap_or(resolved);
            let module_id = if canonical == root_source {
                root_id.clone()
            } else {
                module_id_from_file(source_dir, &canonical)
            };
            ids_by_source
                .entry(canonical.clone())
                .or_insert_with(|| module_id.clone());
            (module_id, Some(canonical))
        } else {
            continue;
        };

        imports.push(ModuleImport {
            target: module_id.clone(),
            spec: decl.spec.clone(),
            span: span.clone(),
        });

        if seen_ids.insert(module_id.clone()) {
            if let Some(resolved) = &decl.resolved_items {
                let child_source = first_source_path.as_deref().unwrap_or(current_source);
                let child_imports = extract_module_info(
                    resolved,
                    child_source,
                    source_dir,
                    root_source,
                    root_id,
                    documents,
                    std_roots,
                    graph,
                    seen_ids,
                    ids_by_source,
                );
                let source_paths = if decl.resolved_source_paths.is_empty() {
                    first_source_path.into_iter().collect()
                } else {
                    decl.resolved_source_paths.clone()
                };
                // Per-item file attribution for directory-assembled modules:
                // `resolved_item_source_paths` is built parallel to the
                // resolved items, so record it only when that parallelism
                // holds (an absent entry means "first source path").
                if decl.resolved_item_source_paths.len() == resolved.len() {
                    graph
                        .item_sources
                        .insert(module_id.dotted(), decl.resolved_item_source_paths.clone());
                }
                let module = Module {
                    id: module_id,
                    items: Arc::clone(resolved),
                    imports: child_imports,
                    source_paths,
                    doc: None,
                };
                graph
                    .add_module(module)
                    .expect("seen_ids prevents duplicate insertion");
            }
        }
    }

    imports
}

#[cfg(test)]
mod tests {
    use super::{import_segments, inject_implicit_imports, source_contains_regex_literal};

    #[test]
    fn source_contains_regex_literal_detects_interpolated_regexes_with_parser_parity() {
        // Positive cases: regex literals inside single and nested f-string interpolations.
        assert!(source_contains_regex_literal(
            r#"fn main() { println(f"{re"[0-9]+".is_match("123")}"); }"#
        ));
        assert!(source_contains_regex_literal(
            r#"fn main() { println(f"{f"{re"[0-9]+"}"}"); }"#
        ));
        assert!(source_contains_regex_literal(
            r#"fn main() { println(f"\" {re"x"}"); }"#
        ));
        assert!(source_contains_regex_literal(
            r#"fn main() { println(f"\\{re"x"}"); }"#
        ));
        assert!(source_contains_regex_literal(
            r#"fn main() { println(f"\u{1F600}{re"x"}"); }"#
        ));
        assert!(source_contains_regex_literal(
            r#"fn main() { println(f"{re"[0-9]+":?}"); }"#
        ));
        assert!(source_contains_regex_literal(
            r#"fn main() { println(f"{re"a{1,2}".is_match("aa")}"); }"#
        ));
        assert!(source_contains_regex_literal(
            r#"fn main() { println(f"héllo {re"x"}"); }"#
        ));
        assert!(source_contains_regex_literal(
            r#"fn main() { println(f"{{foo}} {re"x"}"); }"#
        ));

        // Negative cases: literal text, doubled braces, comments, and strings.
        assert!(!source_contains_regex_literal(
            r#"fn main() { println(f"re\"[0-9]+\""); }"#
        ));
        assert!(!source_contains_regex_literal(
            r#"fn main() { println(f"{{re\"[0-9]+\"}}"); }"#
        ));
        assert!(!source_contains_regex_literal(
            r#"fn main() { println(f"{{re"[0-9]+"}}"); }"#
        ));
        assert!(!source_contains_regex_literal(
            r#"fn main() { println(f"{ /* re"x" */ 1 }"); }"#
        ));
        assert!(!source_contains_regex_literal(
            "fn main() { println(f\"{ // re\"x\"\n 1 }\"); }"
        ));
        assert!(!source_contains_regex_literal(
            r#"fn main() { println(f"{ "re\"x\"" }"); }"#
        ));
        assert!(!source_contains_regex_literal(
            r#"fn main() { println(f"{ r"re" }"); }"#
        ));
        assert!(!source_contains_regex_literal(
            r#"fn main() { println(f"{ b"re\"x\"" }"); }"#
        ));
        assert!(!source_contains_regex_literal(
            r#"fn main() { println(f"\{re\"x\"}"); }"#
        ));
        assert!(!source_contains_regex_literal(
            r#"fn main() { println(f"\u{re"x"}"); }"#
        ));
        assert!(!source_contains_regex_literal(
            r#"fn main() { let s = "re\"x\""; let r = r"re"; let b = b"re\"x\""; /* re"x" */ // re"x" }"#
        ));
    }

    #[test]
    fn inject_implicit_imports_adds_regex_for_fstring_interpolation_only() {
        let with_regex = r#"fn main() { println(f"{re"[0-9]+".is_match("123")}"); }"#;
        let mut parsed = hew_parser::parse(with_regex);
        inject_implicit_imports(&mut parsed.program.items, with_regex);
        assert!(
            parsed.program.items.iter().any(|(item, _)| matches!(
                item,
                hew_parser::ast::Item::Import(decl)
                    if import_segments(&decl.path) == ["std", "text", "regex"]
            )),
            "f-string interpolation containing re\"...\" must inject std.text.regex"
        );

        let literal_only = r#"fn main() { println(f"re\"[0-9]+\""); }"#;
        let mut parsed = hew_parser::parse(literal_only);
        inject_implicit_imports(&mut parsed.program.items, literal_only);
        assert!(
            parsed
                .program
                .items
                .iter()
                .all(|(item, _)| !matches!(item, hew_parser::ast::Item::Import(_))),
            "literal re\"...\" text inside an f-string must not inject std.text.regex"
        );
    }
}
