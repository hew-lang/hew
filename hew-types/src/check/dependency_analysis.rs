//! Request-local dependency checkpoints for independent real-root checks.
//!
//! A checkpoint contains no request root declarations or root body facts. Each
//! consumer forks all mutable checker tables, reanchors the actual source root,
//! registers its own lexical imports/functions and finalizes its own output.
//! Uncertain registration order/scope cases use the ordinary complete checker.

use std::path::PathBuf;

use hew_parser::ast::{
    FnDecl, Item, Param, Program, RecordKind, Spanned, TraitBound, TraitItem, TypeBodyItem,
    TypeExpr, TypeParam, VariantKind, WhereClause,
};
use hew_parser::module::{ModuleGraph, ModulePath};

use super::{machine_normalize, Checker, LintId, LintLevel, TypeCheckOutput};

const MAX_CHECKPOINTS: usize = 4;

#[derive(Debug, PartialEq)]
struct DependencyKey {
    program: Program,
    next_default_span: usize,
    sources: Vec<(String, std::sync::Arc<str>, String)>,
    embedded_std_files: std::collections::HashSet<PathBuf>,
    registry: Vec<PathBuf>,
    lint_levels: Vec<LintLevel>,
}

#[derive(Debug)]
struct DependencySeed {
    key: DependencyKey,
    checker: Option<Checker>,
    normalized_program: Option<std::sync::Arc<machine_normalize::NormalizedProgram>>,
    lookup_footprint: std::collections::HashSet<String>,
}

/// Semantic dependency reuse. Forks share only immutable dependency seeds.
/// Each lookup must use the freshly resolved graph and admitted sources.
///
/// Distinct dependency closures (including physical paths and resolver-selected
/// provenance) have distinct keys. At most four sealed checkers are retained;
/// eviction affects performance only. No root analysis is retained here.
#[derive(Debug, Default)]
pub struct DependencyAnalysisCache {
    seeds: Vec<std::sync::Arc<DependencySeed>>,
    reused_roots: usize,
    bootstraps: usize,
    cache_hits: usize,
    finalizations: usize,
    reuse: FinalizationReuse,
}

impl DependencyAnalysisCache {
    /// Start an independent check with only the sealed dependencies retained.
    #[must_use]
    pub fn fork(&self) -> Self {
        Self {
            seeds: self.seeds.clone(),
            ..Self::default()
        }
    }

    /// Adopt the sealed dependencies a fork added, as the most recently used.
    pub fn retain(&mut self, fork: &Self) {
        for seed in &fork.seeds {
            self.seeds
                .retain(|kept| !std::sync::Arc::ptr_eq(kept, seed) && kept.key != seed.key);
            self.seeds.push(std::sync::Arc::clone(seed));
        }
        let excess = self.seeds.len().saturating_sub(MAX_CHECKPOINTS);
        self.seeds.drain(..excess);
    }

    /// Number of roots checked from a dependency checkpoint in this batch.
    #[must_use]
    pub fn reused_roots(&self) -> usize {
        self.reused_roots
    }

    /// Dependency-only checker pipelines run by this request-local cache.
    #[must_use]
    pub fn bootstraps(&self) -> usize {
        self.bootstraps
    }

    /// Real roots forked from an already retained checkpoint (excluding its
    /// first root, which paid for the dependency bootstrap).
    #[must_use]
    pub fn cache_hits(&self) -> usize {
        self.cache_hits
    }

    /// Dependency-only finalizations recorded by this request-local cache.
    #[must_use]
    pub fn finalizations(&self) -> usize {
        self.finalizations
    }

    /// Finalization passes roots extended from a checkpoint's memo.
    #[must_use]
    pub fn finalization_reuse(&self) -> FinalizationReuse {
        self.reuse
    }

    /// Finalize the sealed dependencies once, on a fork, and keep the
    /// products every root would otherwise recompute. A dependency set whose
    /// own finalization reports an error keeps no memo: its roots finalize
    /// everything, so they report exactly what a complete check reports.
    fn record_finalization(
        &mut self,
        dependency_checker: &mut Checker,
        program: &Program,
        normalized_program: Option<std::sync::Arc<machine_normalize::NormalizedProgram>>,
    ) {
        let mut recorder = dependency_checker.fork_input_state();
        recorder
            .settle_body_constraints(normalized_program.as_ref().map_or(program, |n| &n.program));
        if recorder.revised_actor_callback_inputs().is_some() {
            return;
        }
        recorder.finalization_memo = FinalizationMemo::Record(Box::default());
        let output = recorder.finish_program(program, normalized_program);
        if !output.errors.is_empty() {
            return;
        }
        if let FinalizationMemo::Record(memo) = recorder.finalization_memo {
            dependency_checker.finalization_memo =
                FinalizationMemo::Reuse(std::sync::Arc::new(*memo), FinalizationReuse::default());
            self.finalizations += 1;
        }
    }

    /// Check with the same configured, fresh checker the ordinary frontend
    /// would use. `sources` is its exact non-root diagnostic/lint source map,
    /// including raw comments; AST equality alone cannot key lint directives.
    #[expect(
        clippy::too_many_lines,
        reason = "checkpoint bootstrap, root reanchoring and finalization form one request-local handoff"
    )]
    pub fn check_program(
        &mut self,
        checker: &mut Checker,
        program: &Program,
        mut sources: Vec<(String, std::sync::Arc<str>, String)>,
    ) -> TypeCheckOutput {
        let Some(original_dependencies) = dependency_program(program, &checker.module_registry)
        else {
            return checker.check_program(program);
        };
        let Some(registry) = checker.module_registry.dependency_analysis_context() else {
            return checker.check_program(program);
        };
        if checker.has_checked_program
            || checker.wasm_target
            || checker.pointer_width != crate::PointerWidth::Bits64
            || checker.repl_fragment
            || checker.entry_selection.is_some()
            || checker.test_entry_selections.is_some()
        {
            return checker.check_program(program);
        }
        // Checkpoints must register the same generated providers as a complete
        // check, and publish their AST and source origins to lowering.
        let Ok(normalized_program) = machine_normalize::normalize(program) else {
            return checker.check_program(program);
        };
        let source_program = program;
        let program = normalized_program
            .as_ref()
            .map_or(program, |normalized| &normalized.program);
        let dependencies = if normalized_program.is_some() {
            let Some(dependencies) = dependency_program(program, &checker.module_registry) else {
                return checker.check_program(source_program);
            };
            dependencies
        } else {
            original_dependencies
        };
        sources.sort();
        let key = DependencyKey {
            program: dependencies,
            next_default_span: normalized_program.as_ref().map_or_else(
                || machine_normalize::next_free_span(program),
                |normalized| normalized.next_free_span(),
            ),
            sources,
            embedded_std_files: checker.embedded_std_files.clone(),
            registry,
            lint_levels: LintId::ALL
                .iter()
                .map(|id| checker.lint_levels.level(*id))
                .collect(),
        };
        let seed_index = self.seeds.iter().position(|seed| seed.key == key);
        let index = if let Some(index) = seed_index {
            // The first seed is the next one evicted.
            let used = self.seeds.remove(index);
            self.seeds.push(used);
            self.seeds.len() - 1
        } else {
            let mut dependency_checker = checker.fork_input_state();
            let inputs = || {
                checker
                    .input_provider
                    .as_ref()
                    .map(|provider| provider.inputs())
            };
            let admitted = inputs();
            // The root is explicitly empty and source-less. This bootstrap is
            // never published, and is not direct shipped-stdlib compilation.
            self.bootstraps += 1;
            dependency_checker.has_checked_program = true;
            dependency_checker.prepare_program(&key.program, true);
            dependency_checker.next_default_span = key.next_default_span;
            let normalized_dependencies = normalized_program.as_ref().map(|normalized| {
                let mut dependencies = (**normalized).clone();
                dependencies.program = key.program.clone();
                std::sync::Arc::new(dependencies)
            });
            let normalized_program = dependency_checker
                .prepare_implied_error_displays(&key.program, normalized_dependencies);
            let prepared = normalized_program
                .as_ref()
                .map_or(&key.program, |normalized| &normalized.program);
            dependency_checker.next_default_span = normalized_program
                .as_ref()
                .map_or(key.next_default_span, |normalized| {
                    normalized.next_free_span()
                });
            dependency_checker.check_dependency_bodies(prepared);
            dependency_checker.check_embedded_builtin_impl_bodies(prepared);
            dependency_checker.check_requested_bodies(prepared);
            if dependency_checker.errors.is_empty() {
                self.record_finalization(
                    &mut dependency_checker,
                    &key.program,
                    normalized_program.clone(),
                );
            }
            // A compile-time file read outside the resolved source graph
            // is absent from the key. Never freeze it into another proof.
            if inputs() != admitted {
                return checker.check_program(source_program);
            }
            if self.seeds.len() == MAX_CHECKPOINTS {
                self.seeds.remove(0);
            }
            self.seeds.push(std::sync::Arc::new(DependencySeed {
                lookup_footprint: dependency_lookup_footprint(&key, &checker.lint_sources),
                normalized_program,
                key,
                // An invalid dependency cannot seed a checker. Remember that
                // exact snapshot so later roots go straight to full analysis
                // rather than repeating an unsuccessful bootstrap first.
                checker: dependency_checker
                    .errors
                    .is_empty()
                    .then_some(dependency_checker),
            }));
            self.seeds.len() - 1
        };
        let seed = &self.seeds[index];
        let Some(dependency_checker) = &seed.checker else {
            return checker.check_program(source_program);
        };
        if !root_registration_is_independent(program, &seed.lookup_footprint, dependency_checker) {
            return checker.check_program(source_program);
        }

        // Generated providers belong to the cached dependency modules. Keep
        // the real root and its source identity, and publish those same module
        // bodies and expansion origins in this output's normalized program.
        let normalized_program = seed
            .normalized_program
            .as_ref()
            .map(|providers| {
                let mut normalized = (**providers).clone();
                let mut augmented = program.clone();
                if let (Some(graph), Some(dependencies)) =
                    (&mut augmented.module_graph, &providers.program.module_graph)
                {
                    for (id, module) in &dependencies.modules {
                        if *id != dependencies.root {
                            graph.modules.insert(id.clone(), module.clone());
                            if let Some(sources) = dependencies.item_sources.get(&id.dotted()) {
                                graph.item_sources.insert(id.dotted(), sources.clone());
                            }
                        }
                    }
                }
                machine_normalize::project_normalized_imports(&mut augmented);
                normalized.program = augmented;
                std::sync::Arc::new(normalized)
            })
            .or_else(|| normalized_program.clone());
        let program = normalized_program
            .as_ref()
            .map_or(program, |normalized| &normalized.program);
        let mut fork = dependency_checker.fork_input_state();
        fork.input_provider.clone_from(&checker.input_provider);
        if let Some(provider) = &fork.input_provider {
            fork.module_registry
                .set_input_provider(std::sync::Arc::clone(provider));
        }
        // Each real root owns fresh lint text and a new root identity. Existing
        // dependency IDs remain a stable prefix *within this fork*, never an
        // identity authority between separate outputs/source snapshots.
        fork.lint_sources = checker.lint_sources.clone();
        // mint_module_identities restores this table before its first query or
        // mint. Move the fork-owned prefix through that handoff, rather than
        // cloning it a second time only to discard the first copy.
        fork.seed_defs = Some(std::mem::take(&mut fork.defs));
        // The root-only registration projection must not replace the final
        // augmented graph's file identities retained by dependency body facts.
        fork.admit_file_span_indices(program);
        let root = root_registration_program(program);
        fork.mint_module_identities(&root);
        fork.mint_source_declaration_identities(&root);
        if let Some(graph) = &program.module_graph {
            let module = &graph.modules[&graph.root];
            let owner = graph.root.dotted();
            fork.module_source_paths
                .insert(owner.clone(), module.source_paths.clone());
            if let Some(sources) = graph.item_sources.get(&owner) {
                fork.module_item_sources.insert(owner, sources.clone());
            }
        }
        fork.impls_registered = false;
        fork.collect_declarations(&root);
        // The ordinary dependency-body pass restores this context before root
        // bodies; root-only registration above must preserve the same boundary.
        fork.current_item_source = None;
        fork.current_item_ordinal = 0;
        fork.current_module = None;
        fork.current_module_idx = 0;
        fork.check_root_bodies(program);
        fork.settle_body_constraints(program);
        if fork.revised_actor_callback_inputs().is_some() {
            return checker.check_program(source_program);
        }
        let output = fork.finish_program(source_program, normalized_program);
        if let FinalizationMemo::Reuse(_, reused) = &fork.finalization_memo {
            self.reuse.add(*reused);
        }
        *checker = fork;
        self.reused_roots += 1;
        if seed_index.is_some() {
            self.cache_hits += 1;
        }
        output
    }
}

fn ordinary_function_or_import(item: &Item) -> bool {
    match item {
        Item::Function(function) => {
            function.attributes.is_empty()
                && function.intrinsic.is_none()
                && !signature_has_infer(function)
        }
        Item::Import(import) => import.file_path.is_none(),
        _ => false,
    }
}

// A plain, concrete struct introduces only a type name. It cannot add a
// method, a generic binder or generated providers to dependency checking.
// As for a function, reject any overlap with dependency lookups below.
fn ordinary_root_item(item: &Item) -> bool {
    if let Item::TypeDecl(decl) = item {
        return decl.kind == hew_parser::ast::TypeDeclKind::Struct
            && decl.type_params.is_none()
            && decl.where_clause.is_none()
            && decl.wire.is_none()
            && decl.resource_marker.is_none()
            && !decl.is_opaque
            && !decl.repr_c
            && decl.lang_item.is_none()
            && decl.serial_case.is_none()
            && decl.body.iter().all(|item| matches!(item, TypeBodyItem::Field {attributes, ..} if attributes.is_empty()))
            && !item_has_inferred_declaration(item);
    }
    ordinary_function_or_import(item)
}

fn dependency_program(
    program: &Program,
    registry: &crate::module_registry::ModuleRegistry,
) -> Option<Program> {
    let graph = program.module_graph.as_ref()?;
    let root = graph.modules.get(&graph.root)?;
    // Directory roots and source-less/synthetic roots retain their existing
    // frontend authority. A physical root inside the dependency closure would
    // need cycle-aware reanchoring and cannot use this independent-root seed.
    // Programs with macro templates, expansion contexts, or macro-used imports
    // also require full template validation and root-owned hygiene contexts
    // that the root-stripped dependency checkpoint does not carry.
    if root.source_paths.len() != 1
        || !program.expansions.is_empty()
        || !program.expansions.used_imports.is_empty()
        || !program
            .items
            .iter()
            .all(|(item, _)| ordinary_root_item(item))
    {
        return None;
    }
    let root_source = &root.source_paths[0];
    if registry.stdlib_owner(root_source).is_some() {
        return None;
    }
    let namespace = registry.source_namespace();
    let root_physical = namespace.key(root_source);
    let automatic_prelude = automatic_prelude_closure(graph);
    for (id, module) in &graph.modules {
        if *id == graph.root {
            continue;
        }
        if module
            .imports
            .iter()
            .any(|import| import.target == graph.root)
            || module
                .source_paths
                .iter()
                .any(|source| namespace.key(source) == root_physical)
        {
            return None;
        }
        let prelude_floor = automatic_prelude.contains(id)
            && !module.source_paths.is_empty()
            && module
                .source_paths
                .iter()
                .all(|source| registry.is_std_source(source, &id.dotted()));
        if (!prelude_floor
            && !module
                .items
                .iter()
                .all(|(item, _)| ordinary_function_or_import(item)))
            || module
                .items
                .iter()
                .any(|(item, _)| item_has_inferred_declaration(item))
        {
            return None;
        }
    }
    let mut dependencies = program.clone();
    dependencies.items.clear();
    dependencies.module_doc = None;
    let graph = dependencies.module_graph.as_mut()?;
    let original_root = graph.root.clone();
    let mut root = graph.modules.remove(&original_root)?;
    root.items = std::sync::Arc::default();
    root.imports.clear();
    root.source_paths.clear();
    root.doc = None;
    graph.item_sources.remove(&original_root.dotted());
    // The seed root is a private graph floor only: no real source, imports or
    // declarations survive. Its lexical position in the original graph is
    // irrelevant to this key. Keep the exact non-root traversal/file-index
    // order, with the empty root consistently last.
    let checkpoint_root = ModulePath::root();
    if graph.modules.contains_key(&checkpoint_root) {
        return None;
    }
    root.id = checkpoint_root.clone();
    graph.topo_order.retain(|id| *id != original_root);
    graph.topo_order.push(checkpoint_root.clone());
    graph.root = checkpoint_root.clone();
    graph.modules.insert(checkpoint_root, root);
    Some(dependencies)
}

fn automatic_prelude_closure(graph: &ModuleGraph) -> std::collections::HashSet<ModulePath> {
    let mut closure = std::collections::HashSet::new();
    // The frontend loads these modules for every ordinary root, whether it
    // already imported one explicitly or needed an empty-selection import.
    // Membership never confers std authority: dependency_program separately
    // verifies the canonical provenance of every selected physical source.
    let mut pending = crate::stdlib_authority::IMPLICIT_PRELUDE_STD_SOURCES
        .iter()
        .map(|(leaf, _)| ModulePath::new(["std", *leaf]))
        .chain(
            crate::stdlib_authority::IMPLICIT_PRELUDE_MODULE_LOADS
                .iter()
                .map(|leaf| ModulePath::new(["std", *leaf])),
        )
        .collect::<Vec<_>>();
    while let Some(id) = pending.pop() {
        if !closure.insert(id.clone()) {
            continue;
        }
        if let Some(module) = graph.modules.get(&id) {
            pending.extend(module.imports.iter().map(|import| import.target.clone()));
        }
    }
    closure
}

fn root_registration_program(program: &Program) -> Program {
    let graph = program
        .module_graph
        .as_ref()
        .expect("a dependency seed requires a graph");
    let id = &graph.root;
    let owner = id.dotted();
    Program {
        items: program.items.clone(),
        module_doc: program.module_doc.clone(),
        expansions: program.expansions.clone(),
        module_graph: Some(ModuleGraph {
            modules: [(id.clone(), graph.modules[id].clone())].into(),
            root: id.clone(),
            topo_order: vec![id.clone()],
            item_sources: graph
                .item_sources
                .get(&owner)
                .map(|sources| (owner, sources.clone()))
                .into_iter()
                .collect(),
        }),
    }
}

fn root_registration_is_independent(
    program: &Program,
    footprint: &std::collections::HashSet<String>,
    seed: &Checker,
) -> bool {
    let mut bindings = Vec::new();
    for (item, span) in &program.items {
        match item {
            Item::TypeDecl(decl) => bindings.push(decl.name.to_string()),
            Item::Function(function) => {
                bindings.push(function.name.to_string());
                // This intentionally global checker guard is populated before
                // dependency bodies in the fresh path. New root binder names
                // could suppress a dependency undefined-type error.
                if function.type_params.as_ref().is_some_and(|parameters| {
                    parameters.iter().any(|parameter| {
                        !seed
                            .declared_type_param_names
                            .contains(parameter.name.name.as_str())
                    })
                }) {
                    return false;
                }
            }
            Item::Import(import) => {
                bindings.extend(
                    Checker::import_publication_candidates(import, span)
                        .into_iter()
                        .map(|(binding, _)| binding),
                );
            }
            _ => return false,
        }
    }
    !bindings.iter().any(|name| {
        footprint.contains(name)
            || seed
                .defs
                .lookup_builtin_callable(hew_parser::ast::Symbol::intern(name))
                .is_some()
            || super::builtin_named_type(name).is_some()
    })
}

fn dependency_lookup_footprint(
    key: &DependencyKey,
    sources: &super::LintSources,
) -> std::collections::HashSet<String> {
    let mut names = std::collections::HashSet::new();
    for (routing, source, _filename) in &key.sources {
        let mut declaration_names = Vec::new();
        if let Some(graph) = &key.program.module_graph {
            for (id, module) in &graph.modules {
                if *id == graph.root {
                    continue;
                }
                let owner = id.dotted();
                for (index, (item, _)) in module.items.iter().enumerate() {
                    let path = graph
                        .item_sources
                        .get(&owner)
                        .and_then(|sources| sources.get(index))
                        .or_else(|| module.source_paths.first());
                    let Some(path) = path else {
                        continue;
                    };
                    if path.to_string_lossy() != routing.as_str() && owner != *routing {
                        continue;
                    }
                    if owner == *routing && module.source_paths.first() != Some(path) {
                        continue;
                    }
                    if let Item::Function(function) = item {
                        declaration_names.push(function.decl_span.clone());
                    }
                }
            }
        }
        // Identifiers outside declaration-name tokens conservatively include
        // dependency lookups. The compiler lexer preserves Unicode identity
        // and skips comment/literal contents, which cannot bind a root name.
        let local;
        let tokens = if let Some(scans) = sources.scans(Some(routing)) {
            scans.identifiers.get_or_init(|| identifiers(source))
        } else {
            local = identifiers(source);
            &local
        };
        for (name, span) in tokens {
            if span
                .as_ref()
                .is_none_or(|span| !declaration_names.contains(span))
            {
                names.insert(name.clone());
            }
        }
    }
    names
}

fn identifiers(source: &str) -> Vec<(String, Option<hew_parser::ast::Span>)> {
    let mut names = Vec::new();
    let mut interpolated = std::collections::HashSet::new();
    for (token, span) in hew_lexer::lex(source) {
        if let hew_lexer::Token::Identifier(name) = token {
            names.push((name.to_string(), Some(span.start..span.end)));
        } else if let hew_lexer::Token::InterpolatedString(text) = token {
            collect_interpolated_identifiers(text, &mut interpolated);
        }
    }
    names.extend(interpolated.into_iter().map(|name| (name, None)));
    names
}

fn collect_interpolated_identifiers(text: &str, names: &mut std::collections::HashSet<String>) {
    // The outer literal token encloses expressions the parser checks. Remove
    // ASCII literal punctuation before lexing its complete content, so quotes
    // or comment markers in literal text cannot hide an enclosed expression.
    // This deliberately includes literal words as safe false positives, while
    // the lexer remains the authority for Unicode identifier boundaries.
    let lexable = text
        .chars()
        .map(|character| {
            if character.is_ascii() && !character.is_ascii_alphanumeric() && character != '_' {
                ' '
            } else {
                character
            }
        })
        .collect::<String>();
    for (token, _) in hew_lexer::lex(&lexable) {
        if let hew_lexer::Token::Identifier(name) = token {
            names.insert(name.to_string());
        }
    }
}

pub(super) fn signature_has_infer(function: &FnDecl) -> bool {
    callable_signature_has_infer(
        &function.params,
        function.return_type.as_ref(),
        function.type_params.as_deref(),
        function.where_clause.as_ref(),
    )
}

fn callable_signature_has_infer(
    params: &[Param],
    result: Option<&Spanned<TypeExpr>>,
    generics: Option<&[TypeParam]>,
    where_clause: Option<&WhereClause>,
) -> bool {
    params
        .iter()
        .any(|parameter| type_has_infer(&parameter.ty.0))
        || result.is_some_and(|ty| type_has_infer(&ty.0))
        || type_parameters_have_infer(generics)
        || where_clause_has_infer(where_clause)
}

fn type_parameters_have_infer(parameters: Option<&[TypeParam]>) -> bool {
    parameters.is_some_and(|parameters| {
        parameters
            .iter()
            .any(|parameter| parameter.bounds.iter().any(bound_has_infer))
    })
}

fn where_clause_has_infer(clause: Option<&WhereClause>) -> bool {
    clause.is_some_and(|clause| {
        clause.predicates.iter().any(|predicate| {
            type_has_infer(&predicate.ty.0) || predicate.bounds.iter().any(bound_has_infer)
        })
    })
}

fn item_has_inferred_declaration(item: &Item) -> bool {
    match item {
        Item::Function(function) => signature_has_infer(function),
        Item::Import(_) => false,
        Item::Const(declaration) => type_has_infer(&declaration.ty.0),
        Item::TypeAlias(declaration) => {
            type_has_infer(&declaration.ty.0)
                || type_parameters_have_infer(declaration.type_params.as_deref())
        }
        Item::TypeDecl(declaration) => {
            type_parameters_have_infer(declaration.type_params.as_deref())
                || where_clause_has_infer(declaration.where_clause.as_ref())
                || declaration.body.iter().any(|item| match item {
                    TypeBodyItem::Field { ty, .. } => type_has_infer(&ty.0),
                    TypeBodyItem::Variant(variant) => match &variant.kind {
                        VariantKind::Unit => false,
                        VariantKind::Tuple(types) => types.iter().any(|ty| type_has_infer(&ty.0)),
                        VariantKind::Struct(fields) => {
                            fields.iter().any(|(_, ty)| type_has_infer(&ty.0))
                        }
                    },
                })
        }
        Item::Record(declaration) => {
            type_parameters_have_infer(declaration.type_params.as_deref())
                || where_clause_has_infer(declaration.where_clause.as_ref())
                || match &declaration.kind {
                    RecordKind::Named(fields) => {
                        fields.iter().any(|field| type_has_infer(&field.ty.0))
                    }
                    RecordKind::Tuple(types) => types.iter().any(|ty| type_has_infer(&ty.0)),
                }
        }
        Item::Trait(declaration) => {
            type_parameters_have_infer(declaration.type_params.as_deref())
                || declaration
                    .super_traits
                    .as_ref()
                    .is_some_and(|bounds| bounds.iter().any(bound_has_infer))
                || declaration.items.iter().any(|item| match item {
                    TraitItem::Method(method) => callable_signature_has_infer(
                        &method.params,
                        method.return_type.as_ref(),
                        method.type_params.as_deref(),
                        method.where_clause.as_ref(),
                    ),
                    TraitItem::AssociatedType {
                        bounds, default, ..
                    } => {
                        bounds.iter().any(bound_has_infer)
                            || default.as_ref().is_some_and(|ty| type_has_infer(&ty.0))
                    }
                })
        }
        Item::Impl(declaration) => {
            type_parameters_have_infer(declaration.type_params.as_deref())
                || declaration
                    .trait_bound
                    .as_ref()
                    .is_some_and(bound_has_infer)
                || type_has_infer(&declaration.target_type.0)
                || where_clause_has_infer(declaration.where_clause.as_ref())
                || declaration
                    .type_aliases
                    .iter()
                    .any(|alias| type_has_infer(&alias.ty.0))
                || declaration.methods.iter().any(signature_has_infer)
        }
        Item::ExternBlock(declaration) => declaration.functions.iter().any(|function| {
            callable_signature_has_infer(
                &function.params,
                function.return_type.as_ref(),
                None,
                None,
            )
        }),
        // These declaration families require additional preparation/normalizing
        // contracts; even an automatic dependency conservatively uses the full
        // checker rather than treating an unvisited signature as explicit.
        Item::Macro(_)
        | Item::MacroCall(_)
        | Item::Actor(_)
        | Item::Supervisor(_)
        | Item::Machine(_) => true,
    }
}

fn bound_has_infer(bound: &TraitBound) -> bool {
    bound
        .type_args
        .as_ref()
        .is_some_and(|arguments| arguments.iter().any(|argument| type_has_infer(&argument.0)))
        || bound
            .assoc_type_bindings
            .iter()
            .any(|binding| type_has_infer(&binding.ty.0))
}

fn type_has_infer(ty: &TypeExpr) -> bool {
    match ty {
        TypeExpr::Infer => true,
        TypeExpr::Named { type_args, .. } => type_args
            .as_ref()
            .is_some_and(|arguments| arguments.iter().any(|argument| type_has_infer(&argument.0))),
        TypeExpr::QualifiedAssocPath(path) => path.type_exprs().any(|(ty, _)| type_has_infer(ty)),
        TypeExpr::Fallible { success, error } => {
            type_has_infer(&success.0) || type_has_infer(&error.0)
        }
        TypeExpr::Result { ok, err } => type_has_infer(&ok.0) || type_has_infer(&err.0),
        TypeExpr::Option(inner) | TypeExpr::Slice(inner) | TypeExpr::Borrow(inner) => {
            type_has_infer(&inner.0)
        }
        TypeExpr::Tuple(items) => items.iter().any(|item| type_has_infer(&item.0)),
        TypeExpr::Array { element, .. } => type_has_infer(&element.0),
        TypeExpr::Function {
            params,
            return_type,
            ..
        } => {
            params
                .iter()
                .any(|parameter| type_has_infer(&parameter.ty.0))
                || type_has_infer(&return_type.0)
        }
        TypeExpr::ActorFn {
            params,
            return_type,
        } => {
            params.iter().any(|parameter| type_has_infer(&parameter.0))
                || type_has_infer(&return_type.0)
        }
        TypeExpr::Pointer { pointee, .. } => type_has_infer(&pointee.0),
        TypeExpr::TraitObject(bounds) => bounds.iter().any(bound_has_infer),
    }
}

/// Dependency-only finalization products, computed once per checkpoint.
///
/// A checkpoint root declares only ordinary functions and imports, and no
/// dependency imports it (`dependency_program`), so a root cannot add a type,
/// impl or trait, nor be reached from a dependency body. Each product below is
/// therefore a fixed prefix of every forked root's finalization: the root
/// extends it with its own facts instead of recomputing the dependencies.
#[derive(Debug, Default)]
pub(super) struct DependencyFinalization {
    /// Types reached from dependency expressions, and every fact row that
    /// requiring them computed.
    pub(super) type_fact_visited: std::collections::BTreeSet<crate::type_facts::TypeInstanceKey>,
    pub(super) type_fact_rows: std::collections::BTreeMap<
        crate::type_facts::TypeInstanceKey,
        crate::type_facts::TypeFacts,
    >,
    /// The solved suspension graph of every dependency body.
    pub(super) effects: super::effects::EffectMemo,
    /// The dependencies' generic requirement discharge.
    pub(super) generics: super::types::GenericRequirementMemo,
    /// Task escapes the dependencies settled, and the scope results they proved.
    pub(super) task_escapes: usize,
    pub(super) task_scope_results: std::collections::HashSet<super::SpanKey>,
}

/// Finalization passes a checkpoint root extended from the dependencies'
/// memo instead of repeating them; summed across a batch's roots.
#[derive(Debug, Default, Clone, Copy, PartialEq, Eq)]
pub struct FinalizationReuse {
    pub effects: usize,
    pub type_facts: usize,
    pub generic_requirements: usize,
    pub task_lifetimes: usize,
}

impl FinalizationReuse {
    fn add(&mut self, other: Self) {
        self.effects += other.effects;
        self.type_facts += other.type_facts;
        self.generic_requirements += other.generic_requirements;
        self.task_lifetimes += other.task_lifetimes;
    }
}

/// How this checker's finalization relates to a dependency checkpoint.
#[derive(Debug, Default)]
pub(super) enum FinalizationMemo {
    /// Finalize every fact; no checkpoint is involved.
    #[default]
    Off,
    /// The dependency-only finalization fills this memo as it runs.
    Record(Box<DependencyFinalization>),
    /// A root forked from a checkpoint extends this sealed memo.
    Reuse(std::sync::Arc<DependencyFinalization>, FinalizationReuse),
}

impl FinalizationMemo {
    /// A forked checker shares a sealed memo; a recording is never inherited.
    pub(super) fn fork(&self) -> Self {
        match self {
            Self::Reuse(memo, _) => {
                Self::Reuse(std::sync::Arc::clone(memo), FinalizationReuse::default())
            }
            Self::Off | Self::Record(_) => Self::Off,
        }
    }

    pub(super) fn shared(&self) -> Option<std::sync::Arc<DependencyFinalization>> {
        match self {
            Self::Reuse(memo, _) => Some(std::sync::Arc::clone(memo)),
            Self::Off | Self::Record(_) => None,
        }
    }

    pub(super) fn reuse(&self) -> Option<&DependencyFinalization> {
        match self {
            Self::Reuse(memo, _) => Some(memo),
            Self::Off | Self::Record(_) => None,
        }
    }

    /// Count a pass this root extended from the memo.
    pub(super) fn reused(&mut self, pass: impl FnOnce(&mut FinalizationReuse)) {
        if let Self::Reuse(_, reused) = self {
            pass(reused);
        }
    }

    pub(super) fn is_recording(&self) -> bool {
        matches!(self, Self::Record(_))
    }

    pub(super) fn record(&mut self) -> Option<&mut DependencyFinalization> {
        match self {
            Self::Record(memo) => Some(memo),
            Self::Off | Self::Reuse(..) => None,
        }
    }
}
