//! Frontend configuration options and host-operation admission settings.

use rustc_hash::FxHashMap as HashMap;
use std::collections::BTreeMap;
use std::path::PathBuf;
use std::sync::Arc;

use hew_parser::ast::{Ident, Item, Spanned, SyntaxContext};

use crate::diagnostics::FrontendFailure;
use crate::source_set::SourceSet;

/// Source entries checked against their host-operation admission profile.
/// Each deterministic test is checked separately from its real-time siblings.
#[derive(Debug, Clone, Default)]
pub enum HostAdmission {
    #[default]
    Off,
    ProcessEntry,
    Tests(Vec<hew_types::DeclarationOccurrence>),
    /// Build-time generation, starting at `main`, with restricted host access.
    Generate,
}

pub(crate) fn require_host_typecheck(options: &FrontendOptions) -> Result<(), FrontendFailure> {
    if options.no_typecheck && !matches!(options.host_admission, HostAdmission::Off) {
        if matches!(options.host_admission, HostAdmission::Generate) {
            return Err(FrontendFailure::coded_message(
                "E_GENERATE_TYPECHECK_REQUIRED",
                "generator host-operation admission requires type checking",
            ));
        }
        return Err(FrontendFailure::coded_message(
            "E_DETERMINISTIC_TYPECHECK_REQUIRED",
            "deterministic host-operation admission requires type checking",
        ));
    }
    Ok(())
}

#[derive(Debug, Clone, Default)]
#[allow(
    clippy::struct_excessive_bools,
    reason = "each flag is an independent, orthogonal frontend toggle \
              (no_typecheck/warnings_as_errors/repl_fragment/ignore_lockfile/\
              check_recovered_parse) queried separately at distinct pipeline \
              stages — collapsing into a state enum would force unrelated flags \
              to share variants and add per-flag matches at every read site"
)]
pub struct FrontendOptions {
    /// Compiler-owned retained types for an interactive submission.
    pub session_type_seed: Option<Arc<hew_types::session::SessionTypeSeed>>,
    pub no_typecheck: bool,
    /// Compilation target governing both wasm32 capability gates and the
    /// language pointer width (`isize` and `usize`). Defaults to
    /// [`crate::SessionTarget::native`]; browser hosts set
    /// [`crate::SessionTarget::browser`].
    pub target: crate::SessionTarget,
    pub pkg_path: Option<PathBuf>,
    /// Select a project directory for manifest and lockfile resolution.
    /// When unset, use the nearest manifest above the input file, or the
    /// input's directory when it belongs to no package.
    pub project_dir: Option<PathBuf>,
    /// Directories, besides its own, where a source that is not a file on
    /// disk finds what it imports. A line typed at a prompt has no place of
    /// its own, so it sees the package's entry and the files loaded so far.
    pub import_dirs: Vec<PathBuf>,
    /// Exact roots used to resolve `std.*` modules, and the only roots whose
    /// sources are the canonical standard library. File-backed runs default
    /// to `HEW_STD` or the toolchain. An in-memory run defaults to its own
    /// document root. Read these through [`FrontendOptions::std_roots`].
    ///
    /// Every root given here is trusted as the standard library: the std
    /// authority is exactly these roots, with no other root consulted.
    pub module_search_paths: Option<Vec<PathBuf>>,
    /// Treat warning-severity diagnostics as hard errors.
    ///
    /// When `true`, [`crate::check_file`], [`crate::check_program`], [`compile_file`], and
    /// [`compile_program`] all fail with [`FrontendFailure`] when the pipeline
    /// produces any warning-severity diagnostic.  Mirrors `--deny warnings`
    /// semantics and is checked uniformly at the end of each pipeline's
    /// success arm so no path silently swallows warnings.
    pub warnings_as_errors: bool,
    /// Suppress the completeness lints that assume a whole, finished program.
    ///
    /// The `hew eval` REPL compiles a synthetic fragment — accumulated session
    /// statements wrapped in a generated `main` — where a binding used only on
    /// a later line, a helper called only later, or an import staged for a
    /// future input all look "unused" or "dead" to a whole-program checker but
    /// are not. When `true`, the `DeadCode`, `UnusedImport`, `UnusedVariable`,
    /// and `UnusedMut` lints are skipped. Eval-only: `hew check`/`hew build`
    /// leave it `false` and keep emitting them.
    pub repl_fragment: bool,
    /// Per-lint reporting levels for the semantic lint sweep, built from the
    /// CLI `--allow` / `--warn` / `--deny` flags. Installed on the checker via
    /// [`hew_types::Checker::set_lint_levels`] before `check_program`. Defaults
    /// to every lint's built-in level ([`hew_types::LintLevels::from_defaults`]).
    pub lint_levels: hew_types::LintLevels,
    /// Exact root declaration selected as the process entry. File test
    /// discovery records this occurrence before checker identities exist.
    pub entry_selection: Option<hew_types::DeclarationOccurrence>,
    /// Exact test roots for one compiled dispatcher, in selection order.
    pub test_entry_selections: Vec<hew_types::DeclarationOccurrence>,
    /// Compile-time host-operation admission for the selected execution profile.
    pub host_admission: HostAdmission,
    /// Resolve imports without the project's `hew.lock`. `hew pkg publish`
    /// checks a package against the dependencies it has just installed,
    /// which the package's own lock does not govern and which consumers never
    /// see.
    pub ignore_lockfile: bool,
    /// Type-check the program the parser recovered from a source with syntax
    /// errors. The run still stops with the parse failure and reports only the
    /// parse diagnostics, but its checker output stays available. Editors set
    /// this so one syntax error does not erase what the rest of the file means.
    pub check_recovered_parse: bool,
    /// Open editor buffers that override on-disk content for this run.
    ///
    /// Every source read the frontend performs consults this set first, so an
    /// unsaved buffer checks against its saved siblings. Empty for the CLI.
    pub documents: SourceSet,
    /// Receive handlers to keep first and in this order, for a program whose
    /// earlier code already sends to them by position. Handlers not listed
    /// follow in source order. The key is the actor's declaration path, such
    /// as `shop.Cart`, or its name alone in the entry file.
    pub handler_order: BTreeMap<String, Vec<String>>,
}

impl FrontendOptions {
    /// Resolve imports, declaration ownership and diagnostics against the
    /// same roots. Explicit search paths take precedence. File-backed runs
    /// use the toolchain's standard library and in-memory runs look for
    /// `std/` at the root of the supplied documents.
    #[must_use]
    pub fn std_roots(&self) -> Vec<PathBuf> {
        self.module_search_paths.clone().unwrap_or_else(|| {
            if self.documents.uses_filesystem() {
                hew_types::module_registry::stdlib_search_paths()
            } else {
                // The standard library belongs to the document set even
                // when the compiler itself runs in a native process.
                vec![PathBuf::from(".")]
            }
        })
    }
}

/// Apply [`FrontendOptions::handler_order`] to every actor of `program`.
pub(crate) fn order_handlers(
    program: &mut hew_parser::ast::Program,
    order: &BTreeMap<String, Vec<String>>,
) {
    if order.is_empty() {
        return;
    }
    let mut modules = Vec::new();
    if let Some(graph) = &mut program.module_graph {
        for (path, module) in &mut graph.modules {
            let path = if *path == graph.root {
                String::new()
            } else {
                path.dotted()
            };
            order_item_handlers(
                Arc::make_mut(&mut module.items).as_mut_slice(),
                &path,
                order,
            );
            modules.push((module.source_paths.clone(), path));
        }
    }
    order_item_handlers(&mut program.items, "", order);
    order_imported_handlers(&mut program.items, &modules, order, &mut HashMap::default());
}

fn order_item_handlers(
    items: &mut [Spanned<Item>],
    module: &str,
    order: &BTreeMap<String, Vec<String>>,
) {
    for (item, _) in items {
        let Item::Actor(actor) = item else { continue };
        let name = declaration_name(actor.name);
        let known = if module.is_empty() {
            order.get(&name)
        } else {
            order.get(&format!("{module}.{name}"))
        };
        if let Some(known) = known {
            actor.receive_fns.sort_by_key(|handler| {
                known
                    .iter()
                    .position(|name| name == handler.name.name.as_str())
                    .unwrap_or(known.len())
            });
        }
    }
}

/// The name a declaration has in its path, which tells apart those that one
/// macro wrote more than once.
#[must_use]
pub fn declaration_name(name: Ident) -> String {
    if name.ctx == SyntaxContext::ROOT {
        name.to_string()
    } else {
        format!("{name}#{}", name.ctx.row())
    }
}

type Items = Arc<Vec<Spanned<Item>>>;

/// An import carries the items of the module it resolved to, shared with every
/// other import of that module. `ordered` keeps them shared: it holds each
/// module's items as they were, by address, with their ordered form.
fn order_imported_handlers(
    items: &mut [Spanned<Item>],
    modules: &[(Vec<PathBuf>, String)],
    order: &BTreeMap<String, Vec<String>>,
    ordered: &mut HashMap<*const Vec<Spanned<Item>>, (Items, Items)>,
) {
    for (item, _) in items {
        let Item::Import(import) = item else { continue };
        let Some(items) = &mut import.resolved_items else {
            continue;
        };
        let address = Arc::as_ptr(items);
        if let Some((_, done)) = ordered.get(&address) {
            *items = Arc::clone(done);
            continue;
        }
        let Some((_, module)) = modules
            .iter()
            .find(|(sources, _)| *sources == import.resolved_source_paths)
        else {
            continue;
        };
        let original = Arc::clone(items);
        let mut own = Vec::clone(items);
        order_item_handlers(&mut own, module, order);
        order_imported_handlers(&mut own, modules, order, ordered);
        *items = Arc::new(own);
        ordered.insert(address, (original, Arc::clone(items)));
    }
}
