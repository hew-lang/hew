//! Checker methods grouped by responsibility: imports.
//! Split from `registration.rs`: checker methods, part 1 of 6.
#![allow(
    unused_imports,
    redundant_imports,
    clippy::wildcard_imports,
    reason = "chunk files share the parent module's import header"
)]
use super::super::types::ImportBindingKey;
#[allow(
    clippy::wildcard_imports,
    reason = "submodules mirror the legacy check namespace during the split"
)]
use super::super::*;
use super::*;
use crate::BuiltinType;
use hew_parser::ast::Ident;
use hew_parser::ast::WireMetadata;
use hew_parser::module::ModulePath;

/// The source name a quoted file's stem claim carries. Two files with one
/// stem do not collide with each other, only with a module bound to it.
const FILE_STEM_CLAIM: &str = "<file stem>";

fn is_file_stem_claim(identity: &str) -> bool {
    identity.ends_with(&format!(".{FILE_STEM_CLAIM}"))
}

fn path_matches_skipped(path: &hew_parser::ast::Path, skipped: &HashSet<String>) -> bool {
    match path.segments.as_slice() {
        [(ident, _)] => skipped.contains(ident.name.as_str()),
        [(owner, _), (leaf, _)] => skipped.iter().any(|name| {
            name.split_once('.')
                .is_some_and(|(a, b)| a == owner.name.as_str() && b == leaf.name.as_str())
        }),
        _ => false,
    }
}

impl Checker {
    /// Report `import` declarations no resolution went through.
    fn record_reportable_import(&mut self, name: &str, span: &Span) {
        let Some(site) = self.scope_site() else {
            return;
        };
        let source_module = self.diagnostic_source(site.file);
        self.reportable_imports
            .push(super::types::ReportableImport {
                site: super::scope::ImportSite::new(site.file, span),
                span: span.clone(),
                name: name.to_string(),
                source_module,
            });
    }

    /// Resolve a written identifier through `Scope` to mark its import use in
    /// the current file.
    pub(in crate::check) fn resolve_import_use(&mut self, name: Ident) {
        if let Some(site) = self.scope_site() {
            let _ = self.scopes.resolve_prefix(
                &self.env,
                site,
                super::super::scope::Namespace::Value,
                &[(name, 0..0)],
            );
        }
    }

    /// A method can be the only use of its module when a builtin such as
    /// `Node.peer` supplies the receiver without a written type.
    pub(in crate::check) fn note_impl_import_use(&mut self, declaration: crate::DefId) {
        let Some(origin) = self
            .fn_sigs
            .get(&declaration)
            .and_then(|sig| sig.impl_method.as_ref())
        else {
            return;
        };
        self.note_trait_import_use(
            origin.trait_method.map(|(owner, _)| owner),
            self.defs.impl_provider(declaration),
        );
    }

    pub(in crate::check) fn note_trait_import_use(
        &mut self,
        owner: Option<crate::DefId>,
        provider: Option<crate::ModuleId>,
    ) {
        if let Some(site) = self.scope_site() {
            self.scopes.record_impl_use(site.file, owner, provider);
        }
    }

    /// Credit module imports that contribute public impls for external public
    /// types to the module surface. A façade can expose an associated method
    /// without calling it locally, so call-site tracking alone would report
    /// that provider import as unused.
    pub(in crate::check) fn credit_public_impl_provider_imports(&mut self) {
        let importers: std::collections::HashSet<_> = self
            .reportable_imports
            .iter()
            .filter(|import| import.source_module.is_some())
            .map(|import| import.site.file)
            .collect();
        if importers.is_empty() {
            return;
        }

        let providers: std::collections::HashSet<_> = self
            .fn_sigs
            .iter()
            .filter_map(|(declaration, sig)| {
                let origin = sig.impl_method.as_ref()?;
                let receiver = origin.receiver?;
                if !self.defs.visibility(*declaration).is_pub()
                    || !self.defs.visibility(receiver).is_pub()
                {
                    return None;
                }
                let provider = self.defs.impl_provider(*declaration)?;
                let receiver_module = self.defs.module(receiver)?;
                (self.scopes.namespace_of(provider) != self.scopes.namespace_of(receiver_module))
                    .then_some(provider)
            })
            .collect();

        for importer in importers {
            for provider in &providers {
                self.scopes
                    .mark_import_provider_used(importer, *provider, &self.defs);
            }
        }
    }

    /// Credit the binding at the written head of a dotted expression. The
    /// checker calls this only after selecting that expression as a type or
    /// constructor path, so lexical value shadowing has already been ruled out.
    pub(in crate::check) fn note_import_use_of_expr_head(&mut self, expr: &Expr) {
        hew_parser::stack::ensure_sufficient_stack(|| {
            self.note_import_use_of_expr_head_inner(expr);
        });
    }

    fn note_import_use_of_expr_head_inner(&mut self, expr: &Expr) {
        match expr {
            Expr::Ident(name) => self.resolve_import_use(*name),
            Expr::FieldAccess { object, .. } => self.note_import_use_of_expr_head(&object.0),
            _ => {}
        }
    }

    /// Seed lifecycle import bindings from module-graph edges before type
    /// declaration members are pre-registered.
    ///
    /// `collect_types` intentionally runs before the ordinary import pass, but
    /// enum/record members can themselves name an imported lifecycle type
    /// (`std.link_monitor`'s `Crashed(CrashKind)`).  A source declaration alone
    /// is not authority: require a matching resolved graph edge, then publish
    /// exactly the same lexical/canonical bindings the later import pass would.
    #[expect(
        clippy::too_many_lines,
        reason = "lifecycle import seeding mirrors all declaration kinds atomically"
    )]
    pub(super) fn seed_resolved_lifecycle_import_bindings(
        &mut self,
        module: &hew_parser::module::Module,
        importer: Option<&str>,
        module_graph: &hew_parser::module::ModuleGraph,
    ) {
        let saved_importer_file_idx = self.current_module_idx;
        let span_indices = std::sync::Arc::clone(&self.file_span_indices);
        for (item_idx, (item, span)) in module.items.iter().enumerate() {
            // These bindings are written before the ordinary import pass, but
            // they still belong to the importing SOURCE FILE. A directory
            // module can assemble imports from several peers, so module-level
            // or ambient indexing would publish a cross-file binding.
            self.current_module_idx = if module.id == module_graph.root {
                0
            } else {
                span_indices
                    .item_index(&module.id, item_idx)
                    .unwrap_or_default()
            };
            let Item::Import(decl) = item else {
                continue;
            };
            let Some(resolved) = module.imports.iter().find(|edge| {
                edge.target
                    .segments
                    .iter()
                    .map(|segment| segment.as_str())
                    .eq(decl
                        .path
                        .segments
                        .iter()
                        .map(|(segment, _)| segment.name.as_str()))
            }) else {
                continue;
            };
            let canonical_module = resolved.target.dotted();
            let owner = match canonical_module.as_str() {
                "std.failure" => "std.failure",
                "std.link_monitor" => "std.link_monitor",
                _ => continue,
            };
            let target_is_canonical =
                module_graph
                    .modules
                    .get(&resolved.target)
                    .is_some_and(|target| {
                        target.source_paths.iter().any(|source| {
                            self.module_registry
                                .is_std_source(source, &canonical_module)
                        })
                    });
            let module_binding = decl.module_binding().map_or_else(
                || owner.rsplit('.').next().unwrap_or(owner).to_string(),
                |ident| ident.to_string(),
            );
            // Every module-path import supplies an exact lexical owner for
            // qualified sibling references. A selective import such as
            // `import hew::closableerr::{ Closable as C }` still makes
            // `closableerr.CloseError` an explicit source spelling; keeping
            // that owner fact only for whole-module imports would leave the
            // type resolver to compare a short surface name against a full
            // declaration identity.
            // Synthetic declaration-only prelude loads (`0..0`, empty selection)
            // load declarations without exposing a lexical module qualifier.
            if !Self::is_synthetic_declaration_only_import(decl, Some(span)) {
                self.module_import_bindings.insert(
                    (
                        importer.map(str::to_owned),
                        self.current_module_idx,
                        module_binding.clone(),
                    ),
                    canonical_module.clone(),
                );
            }

            let lifecycle_names: &[&str] = match owner {
                "std.failure" => &[
                    "CrashNotification",
                    "CrashKind",
                    "DeliveryStage",
                    "DownTarget",
                ],
                "std.link_monitor" => {
                    &["MonitorId", "DownReason", "DownNotification", "MonitorRef"]
                }
                _ => unreachable!("matched canonical lifecycle owner"),
            };
            for source_name in lifecycle_names {
                let source_identity = format!("{owner}.{source_name}");
                if target_is_canonical {
                    self.canonical_lifecycle_import_authority.insert((
                        importer.map(str::to_owned),
                        if decl.spec.is_none() {
                            module_binding.clone()
                        } else {
                            let Some(binding) =
                                StdlibBarePublication::Import(&decl.spec).bare_binding(source_name)
                            else {
                                continue;
                            };
                            binding
                        },
                        source_identity.clone(),
                    ));
                    if decl.spec.is_none() {
                        // HIR does not re-resolve module imports. Publish the
                        // checker-proven whole-module spelling so a hook
                        // annotation such as `f.CrashNotification` retains the
                        // canonical lifecycle identity across TypeCheckOutput.
                        let qualified_surface = format!("{module_binding}.{source_name}");
                        if qualified_surface != source_identity {
                            self.import_type_name_aliases.insert(
                                (
                                    importer.map(str::to_owned),
                                    self.current_module_idx,
                                    qualified_surface,
                                ),
                                source_identity.clone(),
                            );
                        }
                    }
                }
                let Some(binding) =
                    StdlibBarePublication::Import(&decl.spec).bare_binding(source_name)
                else {
                    continue;
                };
                self.known_types.insert(binding.clone());
                self.record_published_bare_type(&binding, &source_identity);
                self.import_type_name_aliases.insert(
                    (
                        importer.map(str::to_owned),
                        self.current_module_idx,
                        binding.clone(),
                    ),
                    source_identity,
                );
                self.unqualified_to_module.insert(
                    (
                        importer.map(str::to_owned),
                        self.current_module_idx,
                        binding,
                    ),
                    canonical_module.clone(),
                );
            }
        }
        self.current_module_idx = saved_importer_file_idx;
    }

    /// Record direct lexical authority for lifecycle types imported from an
    /// exact shipped stdlib source.  A user module can be named `std.failure`,
    /// so module spelling and ordinary visibility are intentionally not proof.
    pub(super) fn record_canonical_lifecycle_import_authority(
        &mut self,
        decl: &ImportDecl,
        importer: Option<&str>,
    ) {
        let module_name = decl.path.to_string();
        let owner = match module_name.as_str() {
            "std.failure" => "std.failure",
            "std.link_monitor" => "std.link_monitor",
            _ => return,
        };
        if !decl
            .resolved_source_paths
            .iter()
            .any(|source| self.module_registry.is_std_source(source, &module_name))
        {
            return;
        }
        let module_binding = decl.module_binding().map_or_else(
            || owner.rsplit('.').next().unwrap_or(owner).to_string(),
            |ident| ident.to_string(),
        );
        let lifecycle_names: &[&str] = match owner {
            "std.failure" => &[
                "CrashInfo",
                "CrashAction",
                "CrashNotification",
                "CrashKind",
                "DeliveryStage",
                "DownTarget",
            ],
            "std.link_monitor" => &["MonitorId", "DownReason", "DownNotification", "MonitorRef"],
            _ => unreachable!("matched canonical lifecycle owner"),
        };
        for source_name in lifecycle_names {
            let Some(binding) = StdlibBarePublication::Import(&decl.spec).bare_binding(source_name)
            else {
                if decl.spec.is_none() {
                    let source_identity = format!("{owner}.{source_name}");
                    self.canonical_lifecycle_import_authority.insert((
                        importer.map(str::to_owned),
                        module_binding.clone(),
                        source_identity.clone(),
                    ));
                    let qualified_surface = format!("{module_binding}.{source_name}");
                    if qualified_surface != source_identity {
                        self.import_type_name_aliases.insert(
                            (
                                importer.map(str::to_owned),
                                self.current_module_idx,
                                qualified_surface,
                            ),
                            source_identity,
                        );
                    }
                }
                continue;
            };
            self.canonical_lifecycle_import_authority.insert((
                importer.map(str::to_owned),
                binding,
                format!("{owner}.{source_name}"),
            ));
        }
    }

    /// IMPORT-lexical nominal authority: a bare name the
    /// declaring file does not itself declare resolves through the declaring
    /// module's DIRECT imports — through the names each import actually
    /// BINDS. A named item import binds exactly its
    /// bound name, so `import sm::{ Tok as ForeignTok }` binds `ForeignTok`
    /// and leaves bare `Tok` meaning NOTHING here. Exactly one bound source
    /// declaration across the import set mints its declaring file's
    /// identity; zero or several → `None`: the spelling stays as written and
    /// the contract compare fails closed — ambiguity never picks a winner on
    /// the C-ABI axis.
    pub(in crate::check) fn extern_nominal_imported_owner(&self, name: &str) -> Option<String> {
        // (declaring file, source-declared name) pairs the bound spelling
        // denotes. Deduped: two import edges to one declaration are one
        // meaning, not an ambiguity.
        let mut declarations = self
            .current_module_direct_import_bindings
            .iter()
            .filter_map(|(module, spec)| {
                // Which SOURCE name does the bound spelling `name` denote
                // under this import? None = this import does not bind it.
                let source_name = match spec {
                    None => return None,
                    Some(spec) => {
                        spec.items()
                            .find(|n| {
                                n.alias
                                    .map_or(n.name.name.as_str(), |ident| ident.name.as_str())
                                    == name
                            })?
                            .name
                    }
                };
                Some((module, source_name))
            })
            .flat_map(|(module, source_name)| {
                self.module_source_paths
                    .get(module)
                    .into_iter()
                    .flatten()
                    .filter(|source| {
                        self.file_type_decls
                            .get(*source)
                            .is_some_and(|declared| declared.contains(source_name.name.as_str()))
                    })
                    .map(|source| (source, source_name))
                    .collect::<Vec<_>>()
            })
            .collect::<Vec<_>>();
        declarations.sort_unstable();
        declarations.dedup();
        match declarations.as_slice() {
            [(single, source_name)] => Some(format!(
                "{}.{source_name}",
                self.defs.module_path_for_source(single)?
            )),
            _ => None,
        }
    }

    /// Whether `decl` is a synthetic prelude module load injected at `0..0`
    /// with an empty selection list to load declarations without binding any
    /// lexical names in the importing scope.
    ///
    /// Authored macro-only selective imports (`import helper.{my_macro};`) also
    /// carry an empty `ImportSpec::Names` after expansion strips macro names,
    /// but keep their real source span (or `None` on sub-module internal loads)
    /// and retain their implicit module qualifier.
    pub(in crate::check) fn is_synthetic_declaration_only_import(
        decl: &ImportDecl,
        span: Option<&Span>,
    ) -> bool {
        span.is_some_and(|span| span.start == 0 && span.end == 0)
            && decl.file_path.is_none()
            && decl.module_alias.is_none()
            && matches!(&decl.spec, Some(ImportSpec::Names(names)) if names.is_empty())
    }

    pub(in crate::check) fn import_publication_candidates(
        decl: &ImportDecl,
        span: &Span,
    ) -> Vec<(String, String)> {
        let mut candidates = Vec::new();
        if Self::is_synthetic_declaration_only_import(decl, Some(span)) {
            return candidates;
        }
        let mut implicit = decl.module_binding();
        if let Some(ImportSpec::Names(names)) = &decl.spec {
            for selected in names {
                // An explicit qualifier replaces the implicit one. Keep
                // repeated selectors visible to the ordinary collision check.
                let source = if selected.is_module_marker() {
                    implicit = None;
                    let Some(module) = decl.module_binding() else {
                        continue;
                    };
                    module
                } else {
                    selected.name
                };
                candidates.push((
                    selected.alias.unwrap_or(source).to_string(),
                    source.to_string(),
                ));
            }
        }
        if let Some(binding) = implicit {
            candidates.push((binding.to_string(), binding.to_string()));
        }

        if !decl.publishes_file_items() {
            return candidates;
        }

        // A quoted file also answers to its stem as a qualifier
        // (`import "util/base64.hew";` reaches `base64.encode`). A module
        // import bound to the same name would make every `base64.name`
        // ambiguous, so the stem is claimed too. Files that share a stem only
        // ever publish their items bare and may sit side by side; see
        // `FILE_STEM_CLAIM`.
        let stem = decl
            .file_path
            .as_deref()
            .and_then(|path| std::path::Path::new(path).file_stem())
            .and_then(std::ffi::OsStr::to_str);

        let Some(items) = decl.resolved_items.as_ref() else {
            return candidates;
        };
        for (item, _) in items.iter() {
            let mut push = |name: &str| candidates.push((name.to_string(), name.to_string()));
            match item {
                Item::Function(item) if item.visibility.is_pub() => push(item.name.name.as_str()),
                Item::Const(item) if item.visibility.is_pub() => push(item.name.name.as_str()),
                Item::TypeDecl(item) if item.visibility.is_pub() => push(item.name.name.as_str()),
                Item::TypeAlias(item) if item.visibility.is_pub() => push(item.name.name.as_str()),
                Item::Trait(item) if item.visibility.is_pub() => push(item.name.name.as_str()),
                Item::Actor(item) if item.visibility.is_pub() => push(item.name.name.as_str()),
                Item::Machine(item) if item.visibility.is_pub() => {
                    push(item.name.name.as_str());
                    push(&format!("{}.Event", item.name));
                }
                Item::Record(item) if item.visibility.is_pub() => push(item.name.name.as_str()),
                _ => {}
            }
        }
        // A public item named like the file already claims the stem.
        if let Some(stem) = stem.filter(|stem| !candidates.iter().any(|(name, _)| name == stem)) {
            candidates.push((stem.to_string(), FILE_STEM_CLAIM.to_string()));
        }
        candidates
    }

    pub(super) fn preflight_import_publication(&mut self, decl: &ImportDecl, span: &Span) -> bool {
        let candidates = Self::import_publication_candidates(decl, span);
        let source_owner = if decl.path.segments.is_empty() {
            decl.file_path.as_deref().map_or_else(
                || "<file-import>".to_string(),
                |path| format!("file:{path}"),
            )
        } else {
            decl.path.to_string()
        };
        let mut seen = HashSet::new();
        let mut valid = true;

        for (binding, source_name) in &candidates {
            if !seen.insert(binding.clone()) {
                self.errors.push(TypeError::new(
                    TypeErrorKind::ImportBindingCollision,
                    span.clone(),
                    format!(
                        "import publishes `{binding}` more than once; no bindings from this import were added"
                    ),
                ));
                valid = false;
                continue;
            }

            if let Some(prelude_owner) = self.protected_prelude_bindings.get(binding) {
                let reimports_same_prelude_item =
                    prelude_owner == &source_owner && source_name == binding;
                if !reimports_same_prelude_item {
                    self.errors.push(TypeError::new(
                        TypeErrorKind::ImportPreludeCollision,
                        span.clone(),
                        format!(
                            "import binding `{binding}` collides with the protected prelude; no bindings from this import were added"
                        ),
                    ));
                    valid = false;
                    continue;
                }
            }

            let key = (
                self.current_module.clone(),
                self.current_module_idx,
                binding.clone(),
            );
            let source_identity = format!("{source_owner}.{source_name}");
            if let Some((previous_span, previous_module, previous_identity)) =
                self.import_binding_spans.get(&key).cloned()
            {
                if previous_identity == source_identity
                    || (is_file_stem_claim(&previous_identity)
                        && is_file_stem_claim(&source_identity))
                {
                    continue;
                }
                self.errors.push(
                    TypeError::new(
                        TypeErrorKind::ImportBindingCollision,
                        span.clone(),
                        format!(
                            "import binding `{binding}` is already defined in this file; no bindings from this import were added"
                        ),
                    )
                    .with_note_source(
                        previous_span,
                        "previous import binding here",
                        previous_module,
                    ),
                );
                valid = false;
            }
        }

        if valid {
            for (binding, source_name) in candidates {
                let source_identity = format!("{source_owner}.{source_name}");
                self.import_binding_spans.insert(
                    (
                        self.current_module.clone(),
                        self.current_module_idx,
                        binding,
                    ),
                    (span.clone(), self.current_module.clone(), source_identity),
                );
            }
        } else {
            self.refused_import_names.extend(
                candidates
                    .into_iter()
                    .map(|(binding, _)| (self.current_module.clone(), binding)),
            );
        }
        valid
    }

    /// A name selected in `import m.{ name }` must be declared by `m`.
    /// Otherwise the selection binds nothing, and the mistake would surface
    /// only as an unused import and an unknown name at its first use.
    fn reject_unknown_selected_names(&mut self, decl: &ImportDecl, span: &Span) {
        let (Some(ImportSpec::Names(names)), Some(items)) = (&decl.spec, &decl.resolved_items)
        else {
            return;
        };
        let mut declared: Vec<&str> = Vec::new();
        for (item, _) in items.iter() {
            match item {
                Item::Function(item) => declared.push(item.name.name.as_str()),
                Item::Const(item) => declared.push(item.name.name.as_str()),
                Item::TypeDecl(item) => {
                    declared.push(item.name.name.as_str());
                    declared.extend(item.body.iter().filter_map(|member| match member {
                        TypeBodyItem::Variant(variant) => Some(variant.name.name.as_str()),
                        TypeBodyItem::Field { .. } => None,
                    }));
                }
                Item::TypeAlias(item) => declared.push(item.name.name.as_str()),
                Item::Trait(item) => declared.push(item.name.name.as_str()),
                Item::Actor(item) => declared.push(item.name.name.as_str()),
                Item::Supervisor(item) => declared.push(item.name.name.as_str()),
                // Composite states nest names this flat scan does not
                // reach; stay silent rather than guess.
                Item::Machine(item) if !item.composite_groups.is_empty() => return,
                Item::Machine(item) => {
                    declared.push(item.name.name.as_str());
                    declared.extend(item.states.iter().map(|state| state.name.name.as_str()));
                    declared.extend(
                        item.events
                            .iter()
                            .chain(&item.emits)
                            .map(|event| event.name.name.as_str()),
                    );
                }
                Item::Record(item) => declared.push(item.name.name.as_str()),
                Item::Macro(item) => declared.push(item.name.name.as_str()),
                Item::ExternBlock(block) => {
                    declared.extend(block.functions.iter().map(|f| f.name.name.as_str()));
                }
                // An `import` inside the module may re-publish names this
                // check cannot see; stay silent rather than guess.
                Item::Import(_) | Item::MacroCall(_) => return,
                Item::Impl(_) => {}
            }
        }
        let module = decl.path.to_string();
        for selected in names {
            let name = selected.name.name.as_str();
            if name == "self"
                || declared.contains(&name)
                || crate::lookup_builtin_type(name).is_some()
                || crate::lookup_builtin_type(&format!("{module}.{name}")).is_some()
            {
                continue;
            }
            // Uses of the name follow from this mistake.
            self.refused_import_names
                .insert((self.current_module.clone(), name.to_string()));
            let similar = crate::error::find_similar(name, declared.iter().copied());
            self.report_error_with_suggestions(
                TypeErrorKind::UnresolvedImport,
                span,
                format!("module `{module}` has no item named `{name}`"),
                similar,
            );
        }
    }

    /// Register an import's publications and bind it in the importing
    /// file's scope once its module identity is minted.
    pub(in crate::check) fn register_import(
        &mut self,
        decl: &ImportDecl,
        import_span: Option<&Span>,
    ) {
        if let Some(span) = import_span {
            self.reject_unknown_selected_names(decl, span);
        }
        let importer = self.scope_site().map(|site| site.file);
        let target = self.register_import_publications(decl, import_span);
        if let Some(file) = importer {
            self.bind_import_to(file, decl, import_span, target);
        }
    }

    #[expect(
        clippy::too_many_lines,
        reason = "import registration consolidates stdlib, user-module, and error paths in one place"
    )]
    fn register_import_publications(
        &mut self,
        decl: &ImportDecl,
        import_span: Option<&Span>,
    ) -> Option<crate::ModuleId> {
        let mut target = None;
        if import_span.is_some_and(|span| !self.preflight_import_publication(decl, span)) {
            return target;
        }
        let mut resolved_module_owner: Option<String> = None;
        if let Some(items) = decl.resolved_items.as_ref() {
            let requested_owner = if decl.path.segments.is_empty() {
                ModulePath::new([decl
                    .file_path
                    .as_deref()
                    .and_then(|path| std::path::Path::new(path).file_stem())
                    .and_then(std::ffi::OsStr::to_str)
                    .unwrap_or("file")])
            } else {
                import_module_path(decl)
            };
            let primary = self.defs.mint_module(
                &self
                    .module_registry
                    .source_module_identity(&requested_owner, &decl.resolved_source_paths)
                    .dotted(),
                &decl.resolved_source_paths,
            );
            target = Some(primary);
            // The identity table interns by canonical source, so a module the
            // compile already reached under another spelling answers with the
            // render it was minted under. That render is the one owner every
            // registration below keys by; the requested spelling is only how
            // this importer wrote it.
            let owner = self.defs.module_path(primary).to_string();
            resolved_module_owner = Some(owner.clone());
            for source in decl.resolved_source_paths.iter().skip(1) {
                self.defs.mint_source_file_module(&owner, source);
            }
            self.assign_module_packages();
            if self.defs.module_has_source_declarations(primary) {
                let mut files: Vec<crate::ModuleId> = decl
                    .resolved_item_source_paths
                    .iter()
                    .chain(&decl.resolved_source_paths)
                    .filter_map(|source| self.defs.module_for_source(source))
                    .collect();
                files.push(primary);
                self.declare_minted_items_in_scope(&files, primary);
                for (index, (item, span)) in items.iter().enumerate() {
                    let module = decl
                        .resolved_item_source_paths
                        .get(index)
                        .and_then(|source| self.defs.module_for_source(source))
                        .unwrap_or(primary);
                    if self.item_needs_mint_in_scope(primary, item) {
                        self.mint_item_declaration_identities(
                            Some(module),
                            Some(primary),
                            crate::check::NominalNamespace::Owned,
                            index,
                            item,
                            span,
                        );
                    }
                }
            } else {
                for (index, (item, span)) in items.iter().enumerate() {
                    let module = decl
                        .resolved_item_source_paths
                        .get(index)
                        .and_then(|source| self.defs.module_for_source(source))
                        .unwrap_or(primary);
                    self.mint_item_declaration_identities(
                        Some(module),
                        Some(primary),
                        crate::check::NominalNamespace::Owned,
                        index,
                        item,
                        span,
                    );
                }
            }
        }
        let module_path = decl.path.to_string();

        // Retain immutable loader metadata independently of the registry borrow
        // before registering mutable checker declarations and diagnostics.
        let load_error_detail: Option<String> = match self.module_registry.load_shared(&module_path)
        {
            Ok(info) => {
                if info.unsupported_type_signatures.is_empty() {
                    let functions = &info.functions;
                    let clean_names = &info.clean_names;
                    let handle_types = &info.handle_types;
                    let resource_wrapper_types = &info.resource_wrapper_types;
                    let drop_types = &info.drop_types;
                    let resolved_source_path = info.source_path.clone();
                    let registry_source_items = &info.source_items;

                    let requested_owner = module_path.clone();
                    // The resolved import is the authority for which module
                    // this is: the registry's own `source_path` can be one PEER
                    // file of a directory module, and that file has its own
                    // per-file identity, so minting from it would answer with
                    // the file rather than the module it assembles into.
                    let canonical_owner = resolved_module_owner.clone().unwrap_or_else(|| {
                        resolved_source_path.as_ref().map_or_else(
                            || requested_owner.clone(),
                            |source_path| {
                                self.module_registry
                                    .source_module_identity(
                                        &import_module_path(decl),
                                        std::slice::from_ref(source_path),
                                    )
                                    .dotted()
                            },
                        )
                    });
                    if let Some(source_path) = resolved_source_path.as_ref() {
                        self.record_canonical_std_module_source(
                            &canonical_owner,
                            std::slice::from_ref(source_path),
                        );
                    }
                    let registry_module = self
                        .defs
                        .mint_module(&canonical_owner, resolved_source_path.as_slice());
                    // A peer's registry source does not replace the resolved
                    // directory module's namespace at the import site.
                    target.get_or_insert(registry_module);
                    self.assign_module_packages();
                    if self.defs.module_has_source_declarations(registry_module) {
                        self.declare_minted_items_in_scope(&[registry_module], registry_module);
                        for (ordinal, (item, span)) in registry_source_items.iter().enumerate() {
                            if self.item_needs_mint_in_scope(registry_module, item) {
                                self.mint_item_declaration_identities(
                                    Some(registry_module),
                                    Some(registry_module),
                                    crate::check::NominalNamespace::Owned,
                                    ordinal,
                                    item,
                                    span,
                                );
                            }
                        }
                    } else {
                        for (ordinal, (item, span)) in registry_source_items.iter().enumerate() {
                            self.mint_item_declaration_identities(
                                Some(registry_module),
                                Some(registry_module),
                                crate::check::NominalNamespace::Owned,
                                ordinal,
                                item,
                                span,
                            );
                        }
                    }
                    // Preserve the importer's lexical module binding even
                    // when the selected source belongs to a directory
                    // module whose canonical owner has a different leaf
                    // (`codec.request` -> `codec`). The binding maps to the
                    // canonical owner below; it must not be renamed by
                    // source canonicalization.
                    let requested_short = module_path
                        .rsplit('.')
                        .next()
                        .unwrap_or(&module_path)
                        .to_string();
                    let short = decl.module_alias.unwrap_or(Ident::new(&requested_short));

                    // Registry-backed stdlib imports can also carry a resolved
                    // Hew source surface.  Grant lifecycle authority only when
                    // that surface identifies the exact shipped source file;
                    // the registry's successful lookup by module spelling is
                    // not itself provenance proof.
                    let importer = self.current_module.clone();
                    self.record_canonical_lifecycle_import_authority(decl, importer.as_deref());

                    // Register the stdlib module's own Hew declarations and
                    // imports FIRST so its `Scope` and `DefTable` can resolve
                    // every C ABI signature below directly.
                    let resolved_items = decl.resolved_items.as_deref().or_else(|| {
                        (!registry_source_items.is_empty()).then_some(registry_source_items)
                    });
                    if let Some(resolved_items) = resolved_items.filter(|items| !items.is_empty()) {
                        let module_full_path = canonical_owner.clone();
                        self.register_resolved_stdlib_hew_source(
                            decl,
                            &module_full_path,
                            short.name.as_str(),
                            &module_full_path,
                            resolved_items,
                            StdlibBarePublication::Import(&decl.spec),
                        );
                    }

                    for func in functions {
                        let sig = FnSig {
                            params: func
                                .params
                                .iter()
                                .map(|parameter| {
                                    parameter.map(|ty| {
                                        self.canonicalize_registry_signature(
                                            ty,
                                            &canonical_owner,
                                            &[],
                                        )
                                    })
                                })
                                .collect(),
                            return_type: self.canonicalize_registry_signature(
                                &func.return_type,
                                &canonical_owner,
                                &[],
                            ),
                            ..FnSig::default()
                        };
                        if let Some(declaration) = self.declare_contractless_extern(
                            registry_module,
                            &canonical_owner,
                            hew_parser::ast::Symbol::intern(&func.name),
                            &func.name,
                        ) {
                            self.insert_fn_sig(declaration, sig);
                        }
                    }

                    if !Self::is_synthetic_declaration_only_import(decl, import_span) {
                        self.modules.insert(short.to_string());
                        self.module_import_bindings.insert(
                            (
                                self.current_module.clone(),
                                self.current_module_idx,
                                short.to_string(),
                            ),
                            canonical_owner.clone(),
                        );
                        if let Some(span) = import_span {
                            self.record_reportable_import(&short.to_string(), span);
                        }
                    }
                    // Register opaque handles and fielded resource wrappers so
                    // registry-only imports can use either in type annotations.
                    //
                    // Under the loaded module's CANONICAL owner, never the
                    // extracted short spelling. Publishing `stream.Sink` beside the source
                    // module's `std.stream.Sink` puts two owners on one
                    // declaration, and every later unique-owner resolution then
                    // reads that as an ambiguity and leaves the name as written.
                    let canonical_known_types = handle_types
                        .iter()
                        .chain(resource_wrapper_types.iter())
                        .map(|type_name| {
                            self.resolve_nominal_declaration(
                                NominalOrigin::RegistrySignature {
                                    canonical_owner: &canonical_owner,
                                },
                                type_name,
                            )
                            .unwrap_or_else(|| type_name.clone())
                        })
                        .collect::<Vec<_>>();
                    self.known_types.extend(canonical_known_types);

                    // Hew declarations own complete signatures. Clean names only
                    // adapt an extern symbol when no Hew declaration owns the name.
                    for (method, c_symbol) in clean_names {
                        let key = format!("{canonical_owner}.{method}");
                        if self
                            .fn_in_module(registry_module, Ident::new(method))
                            .is_some_and(|id| self.fn_sigs.contains_key(&id))
                        {
                            self.module_fn_exports.insert(key);
                        } else if let Some(declaration) = self
                            .fn_in_module(registry_module, Ident::new(c_symbol))
                            .or_else(|| {
                                self.extern_table
                                    .declaration_by_symbol_and_module(c_symbol, &canonical_owner)
                                    .map(|(id, _)| *id)
                            })
                        {
                            self.module_fn_exports.insert(key.clone());
                            self.scopes.declare_item(
                                self.scopes.namespace_of(registry_module),
                                Ident::new(method),
                                super::scope::Binding::Fn(declaration),
                            );
                            self.declare_contractless_extern(
                                registry_module,
                                &canonical_owner,
                                hew_parser::ast::Symbol::intern(method),
                                &key,
                            );
                        }
                    }

                    // Registry signatures are lexical input. Publish their
                    // metadata against the declarations just registered.
                    for (names, is_drop) in [(handle_types, false), (drop_types, true)] {
                        for name in names {
                            let canonical = self
                                .resolve_nominal_declaration(
                                    NominalOrigin::RegistrySignature {
                                        canonical_owner: &canonical_owner,
                                    },
                                    name,
                                )
                                .unwrap_or_else(|| name.clone());
                            let Some(declaration) = self.require_declaration_path(
                                &canonical,
                                import_span.unwrap_or(&(0..0)),
                            ) else {
                                continue;
                            };
                            let head = self
                                .head_of_declaration(crate::NominalId::of_declaration(declaration));
                            if is_drop {
                                self.registry.register_drop_type(head);
                            } else {
                                self.registry.register_handle_type(head);
                            }
                        }
                    }

                    self.handle_bearing_dirty = true;
                    return target;
                }
                Some(format!(
                    "module file contains slice annotations that cannot be lowered in \
                     signature(s): {}",
                    info.unsupported_type_signatures.join(", ")
                ))
            }
            Err(ModuleError::NotFound { .. }) => {
                Some("module not found in any search path".to_string())
            }
            Err(ModuleError::ParseError {
                ref file_path,
                line,
                column,
                ref message,
                ..
            }) => Some(format!(
                "module file `{}` has parse error at {line}:{column}: {message}",
                file_path.display()
            )),
        };
        // `self.module_registry` borrow is released here.

        // --- User module path ---
        if let Some(ref resolved_items) = decl.resolved_items {
            if decl.publishes_file_items() {
                if self.flat_file_import_already_registered(decl) {
                    return target;
                }
                let owner = resolved_module_owner
                    .clone()
                    .unwrap_or_else(|| self.current_module.clone().unwrap_or_default());
                self.register_file_import_items(
                    &owner,
                    resolved_items,
                    &decl.resolved_item_source_paths,
                );
            } else {
                // Lifecycle nominal identities require stronger provenance than
                // the ordinary resolved-item surface: only an exact canonical
                // stdlib source path can grant this import binding authority.
                let importer = self.current_module.clone();
                self.record_canonical_lifecycle_import_authority(decl, importer.as_deref());
                // The qualifier a bare reference reaches this module's names
                // through. A whole-module alias (`import path as m;`) overrides
                // the default last-segment qualifier, so the module's qualified
                // keys, exports, and importer bindings are all keyed on `m`.
                let short = decl
                    .module_binding()
                    .expect("import path is non-empty")
                    .to_string();
                let full_dot_path = resolved_module_owner
                    .clone()
                    .unwrap_or_else(|| decl.path.to_string());
                // `resolved_items` can be supplied directly by a module
                // loader without a separately traversed graph node. Preserve
                // the same source-derived authority before publishing its
                // function metadata into the importer.
                let is_canonical_std = self.record_canonical_std_module_source(
                    &full_dot_path,
                    &decl.resolved_source_paths,
                );
                if !Self::is_synthetic_declaration_only_import(decl, import_span) {
                    self.modules.insert(short.clone());
                    self.modules.insert(full_dot_path.clone());
                    self.user_modules.insert(short.clone());
                    self.user_modules.insert(full_dot_path.clone());
                    // Selective imports retain the lexical module spelling for
                    // qualified siblings (`m.Type`) just as whole-module imports
                    // do. The table maps that surface binding to the exact source
                    // owner; it never grants a short-name fallback.
                    self.module_import_bindings.insert(
                        (
                            self.current_module.clone(),
                            self.current_module_idx,
                            short.clone(),
                        ),
                        full_dot_path.clone(),
                    );
                    if let Some(span) = import_span {
                        self.record_reportable_import(&short, span);
                    }
                }
                // Dedup pure-Hew modules (e.g. `std::fs`) that may be transitively
                // imported by multiple stdlib sub-modules.  Without this guard,
                // each referring module's `ImportDecl` carries its own
                // `resolved_items` copy and `register_user_module` would register
                // types like `IoError` once per importer, triggering duplicate-
                // definition errors.  The `registered_stdlib_hew_sources` set tracks
                // by canonical `module_path` so all `import std::fs` ImportDecls
                // collapse to the same key.
                if self.stdlib_hew_source_already_registered(decl, &full_dot_path) {
                    // Global declaration registration is deliberately deduped,
                    // but each importing scope still needs its own selected
                    // bare bindings. This path is reached when a transitive
                    // import registered the source before a root named import.
                    self.publish_imported_hew_bindings(
                        short.as_str(),
                        &full_dot_path,
                        resolved_items.iter(),
                        StdlibBarePublication::Import(&decl.spec),
                    );
                } else {
                    // The full dot-path (e.g. "subpkg.helper") is the declaring-module
                    // identity used in access-check side tables.
                    let saved_is_canonical_std = std::mem::replace(
                        &mut self.current_module_is_canonical_std,
                        is_canonical_std,
                    );
                    self.register_user_module(
                        short.as_str(),
                        &full_dot_path,
                        resolved_items,
                        &decl.resolved_item_source_paths,
                        &decl.spec,
                    );
                    self.current_module_is_canonical_std = saved_is_canonical_std;
                }
            }
        } else if let Some(error) =
            Self::unresolved_import_error(decl, import_span, &module_path, load_error_detail)
        {
            self.errors.push(error);
        }
        target
    }

    pub(super) fn unresolved_import_error(
        decl: &ImportDecl,
        import_span: Option<&Span>,
        module_path: &str,
        load_error_detail: Option<String>,
    ) -> Option<TypeError> {
        let detail = if decl.path.segments.is_empty() {
            Some("file import was not resolved before type checking".to_string())
        } else {
            load_error_detail
        }?;
        let span = import_span.cloned().unwrap_or(0..0);
        let import_target = if decl.path.segments.is_empty() {
            decl.file_path.as_deref().unwrap_or("<file import>")
        } else {
            module_path
        };
        Some(TypeError::unresolved_import(span, import_target, &detail))
    }

    /// Determine whether a SOURCE export named `name` is opted in by the
    /// `ImportSpec`. Matching is by SOURCE NAME only: in `import m::{ T as U }`,
    /// the export `T` is opted in and `U` is the binding it publishes under — a
    /// DISTINCT source export literally named `U` is NOT opted in by that alias.
    /// Matching `alias == name` here would falsely opt a real `U` in and publish
    /// it under `U` too, conflating two distinct nominal types. The alias affects
    /// only the binding name (`resolve_import_name`), never which source item the
    /// spec selects.
    #[expect(clippy::ref_option, reason = "avoids cloning the option contents")]
    pub(in crate::check) fn should_import_name(name: &str, spec: &Option<ImportSpec>) -> bool {
        match spec {
            None => false, // bare import → qualified only
            Some(spec) => spec.items().any(|n| n.name == Ident::new(name)),
        }
    }

    /// Resolve the binding name for an imported symbol, applying any alias.
    #[expect(clippy::ref_option, reason = "avoids cloning the option contents")]
    pub(in crate::check) fn resolve_import_name(
        spec: &Option<ImportSpec>,
        name: &str,
    ) -> Option<String> {
        match spec {
            Some(spec) => spec.items().find(|n| n.name == Ident::new(name)).map(|n| {
                n.alias
                    .map_or(n.name.name.as_str(), |ident| ident.name.as_str())
                    .to_string()
            }),
            None => None,
        }
    }

    /// Republish selected public names from an already-registered Hew source
    /// into one importing scope. This deliberately performs no declaration
    /// registration and therefore cannot create duplicate defs.
    pub(super) fn publish_imported_hew_bindings<'a>(
        &mut self,
        module_short: &str,
        module_full_path: &str,
        items: impl IntoIterator<Item = &'a Spanned<Item>>,
        publication: StdlibBarePublication<'_>,
    ) {
        for (item, _) in items {
            match item {
                Item::Function(fd) if fd.visibility.is_pub() => {
                    if let Some(binding) = publication.bare_binding(fd.name.name.as_str()) {
                        self.publish_stdlib_hew_function_binding(
                            binding,
                            &format!("{module_full_path}.{}", fd.name),
                            publication,
                        );
                    }
                }
                Item::Trait(decl) if decl.visibility.is_pub() => {
                    if let Some(binding) = publication.bare_binding(decl.name.name.as_str()) {
                        self.unqualified_to_module.insert(
                            (
                                self.current_module.clone(),
                                self.current_module_idx,
                                binding,
                            ),
                            module_full_path.to_string(),
                        );
                    }
                }
                Item::TypeAlias(decl) if decl.visibility.is_pub() => {
                    if let Some(binding) = publication.bare_binding(decl.name.name.as_str()) {
                        self.publish_stdlib_hew_type_binding(
                            module_short,
                            binding,
                            format!("{module_full_path}.{}", decl.name),
                            publication,
                        );
                    }
                }
                Item::Record(decl) if decl.visibility.is_pub() => {
                    let canonical = format!("{module_full_path}.{}", decl.name);
                    if let Some(binding) = publication.bare_binding(decl.name.name.as_str()) {
                        self.publish_stdlib_hew_type_binding(
                            module_short,
                            binding.clone(),
                            canonical.clone(),
                            publication,
                        );
                        if matches!(decl.kind, RecordKind::Tuple(_)) {
                            self.publish_stdlib_hew_function_binding(
                                binding,
                                &canonical,
                                publication,
                            );
                        }
                    }
                }
                Item::TypeDecl(td) if td.visibility.is_pub() => {
                    if let Some(binding) = publication.bare_binding(td.name.name.as_str()) {
                        self.publish_stdlib_hew_type_binding(
                            module_short,
                            binding,
                            format!("{module_full_path}.{}", td.name),
                            publication,
                        );
                    }
                }
                Item::Machine(md) if md.visibility.is_pub() => {
                    let event_name = format!("{}.Event", md.name);
                    for name in [&md.name.to_string(), &event_name] {
                        if let Some(binding) = publication.bare_binding(name) {
                            self.publish_stdlib_hew_type_binding(
                                module_short,
                                binding,
                                format!("{module_full_path}.{name}"),
                                publication,
                            );
                        }
                    }
                }
                Item::Actor(ad) if ad.visibility.is_pub() => {
                    if let Some(binding) = publication.bare_binding(ad.name.name.as_str()) {
                        self.publish_stdlib_hew_type_binding(
                            module_short,
                            binding,
                            format!("{module_full_path}.{}", ad.name),
                            publication,
                        );
                    }
                }
                _ => {}
            }
        }
    }

    /// Register items from a file-based import into the IMPORTING file's
    /// namespace.
    ///
    /// `owner` is the imported file's own module identity. A `pub fn` it
    /// declares is published under the importer's namespace — the same key
    /// shape the importer's own declarations use, so a file import is visible
    /// exactly where it was written and nowhere else — and aliased to the
    /// declaration `{owner}.{name}` that HIR, MIR and codegen derive the symbol
    /// from. A file two files both import registers once per importer.
    #[expect(
        clippy::too_many_lines,
        reason = "single-pass walk over every Item variant with parallel registration paths"
    )]
    pub(in crate::check) fn register_file_import_items(
        &mut self,
        owner: &str,
        items: &[Spanned<Item>],
        item_source_paths: &[std::path::PathBuf],
    ) {
        let importer_source = self.current_item_source.clone();
        let mut current_import_pub_spans = HashMap::new();
        let mut skipped_type_names = HashSet::new();

        for (index, (item, span)) in items.iter().enumerate() {
            self.current_item_source = item_source_paths.get(index).cloned();
            match item {
                Item::Function(fd) => {
                    if !fd.visibility.is_pub() {
                        continue;
                    }
                    if !self.register_flat_file_import_pub_name(
                        &mut current_import_pub_spans,
                        fd.name.name.as_str(),
                        span,
                    ) {
                        continue;
                    }
                    let binding = Self::declared_fn_identity(
                        self.canonical_fn_owner(),
                        fd.name.name.as_str(),
                    );
                    let declaration =
                        Self::declared_fn_identity(Some(owner), fd.name.name.as_str());
                    self.import_fn_name_aliases.insert(
                        (
                            self.current_module.clone(),
                            self.current_module_idx,
                            binding,
                        ),
                        declaration,
                    );
                }
                Item::Const(cd) => {
                    if !cd.visibility.is_pub() {
                        continue;
                    }
                    if !self.register_flat_file_import_pub_name(
                        &mut current_import_pub_spans,
                        cd.name.name.as_str(),
                        span,
                    ) {
                        continue;
                    }
                    let ty = self.resolve_registered_annotation_ty_no_holes(&cd.ty);
                    self.register_source_constant(Some(owner), cd, ty);
                    let source_identity = format!("{owner}.{}", cd.name);
                    self.record_published_bare_const(cd.name.name.as_str(), &source_identity);
                    self.file_import_const_exports
                        .entry(cd.name.to_string())
                        .or_default()
                        .insert(source_identity);
                }
                Item::TypeAlias(decl) => {
                    if decl.visibility.is_pub()
                        && self.register_flat_file_import_type_name(
                            &mut current_import_pub_spans,
                            decl.name.name.as_str(),
                            span,
                        )
                    {
                        self.publish_file_import_type_name(owner, decl.name.name.as_str());
                    }
                }
                Item::TypeDecl(td) => {
                    if !td.visibility.is_pub() {
                        continue;
                    }
                    if !self.register_flat_file_import_type_name(
                        &mut current_import_pub_spans,
                        td.name.name.as_str(),
                        span,
                    ) {
                        skipped_type_names.insert(td.name.to_string());
                        continue;
                    }
                    let importer_module = self.current_module.replace(owner.to_string());
                    let importer_file = self.current_module_idx;
                    self.current_module_idx = self
                        .current_item_source
                        .as_ref()
                        .and_then(|source| self.file_span_indices.path_index(source))
                        .unwrap_or(importer_file);
                    self.register_type_decl(td);
                    self.current_module = importer_module;
                    self.current_module_idx = importer_file;
                    self.known_types.insert(td.name.to_string());
                    self.publish_file_import_type_name(owner, td.name.name.as_str());
                }
                Item::Machine(md) => {
                    if !md.visibility.is_pub() {
                        continue;
                    }
                    if !self.register_flat_file_import_type_name(
                        &mut current_import_pub_spans,
                        md.name.name.as_str(),
                        span,
                    ) {
                        skipped_type_names.insert(md.name.to_string());
                        continue;
                    }
                    let event_type_name = format!("{}.Event", md.name);
                    if !self.register_flat_file_import_type_name(
                        &mut current_import_pub_spans,
                        &event_type_name,
                        span,
                    ) {
                        skipped_type_names.insert(event_type_name);
                        continue;
                    }
                    let importer_module = self.current_module.replace(owner.to_string());
                    let importer_file = self.current_module_idx;
                    self.current_module_idx = self
                        .current_item_source
                        .as_ref()
                        .and_then(|source| self.file_span_indices.path_index(source))
                        .unwrap_or(importer_file);
                    self.register_machine_decl(md, span);
                    self.current_module = importer_module;
                    self.current_module_idx = importer_file;
                    self.known_types.insert(md.name.to_string());
                    self.known_types.insert(format!("{}.Event", md.name));
                    self.publish_file_import_type_name(owner, md.name.name.as_str());
                    self.publish_file_import_type_name(owner, &format!("{}.Event", md.name));
                }
                Item::Trait(tr) => {
                    // Register the declaration for every imported trait so the
                    // declaring file's own impls see its default method bodies;
                    // `pub` still governs the namespace claim below.
                    let info = self.trait_info_from_decl(
                        tr,
                        self.current_module.clone(),
                        self.current_module_idx,
                    );
                    if tr.visibility.is_pub()
                        && !self.register_flat_file_import_type_name(
                            &mut current_import_pub_spans,
                            tr.name.name.as_str(),
                            span,
                        )
                    {
                        continue;
                    }
                    // The declaring file's registration owns the trait's
                    // definition; the importer binds its spelling in `Scope`.
                    let declaration = format!("{owner}.{}", tr.name);
                    let registered = self
                        .lookup_declaration(&declaration)
                        .is_some_and(|id| self.trait_defs.contains_key(&id));
                    if !registered {
                        if let Some(trait_id) = self.insert_trait_def(&declaration, info) {
                            self.register_trait_supers(trait_id, tr);
                        }
                    }
                }
                Item::Actor(ad) => {
                    if !ad.visibility.is_pub() {
                        continue;
                    }
                    if !self.register_flat_file_import_type_name(
                        &mut current_import_pub_spans,
                        ad.name.name.as_str(),
                        span,
                    ) {
                        continue;
                    }
                    // The declaring file owns the identity; the bare spelling is
                    // only the binding published into this importer's scope. A
                    // bare declaration row here would be a second authority for
                    // one actor, and the ask/spawn boundaries downstream would
                    // then disagree with the qualified path HIR carries.
                    let importer_module = self.current_module.take();
                    self.current_module = Some(owner.to_string()).filter(|owner| !owner.is_empty());
                    self.register_actor_base(ad, self.current_module.clone().as_deref());
                    self.current_module = importer_module;
                    self.publish_file_import_type_name(owner, ad.name.name.as_str());
                }
                Item::Supervisor(sd) => {
                    if !sd.visibility.is_pub() {
                        continue;
                    }
                    if !self.register_flat_file_import_type_name(
                        &mut current_import_pub_spans,
                        sd.name.name.as_str(),
                        span,
                    ) {
                        continue;
                    }
                    // Same rule as an actor above: the declaring file owns the
                    // identity and the bare spelling is only the binding this
                    // importer sees, so `spawn Inner` reaches the declaration
                    // SIR matches rather than a bare row of its own.
                    let identity = if owner.is_empty() {
                        sd.name.to_string()
                    } else {
                        format!("{owner}.{}", sd.name)
                    };
                    let saved_importer_module = self.current_module.take();
                    let saved_importer_file = self.current_module_idx;
                    if !owner.is_empty() {
                        self.current_module = Some(owner.to_string());
                    }
                    self.current_module_idx = self
                        .current_item_source
                        .as_ref()
                        .and_then(|source| self.file_span_indices.path_index(source))
                        .unwrap_or(saved_importer_file);
                    self.register_supervisor_decl_as(sd, identity.as_str());
                    self.current_module = saved_importer_module;
                    self.current_module_idx = saved_importer_file;
                    self.publish_file_import_type_name(owner, sd.name.name.as_str());
                }
                Item::Impl(id) if id.target_type.0.is_impl_target() => {
                    if matches!(&id.target_type.0, TypeExpr::Named { path, .. }
                            if path_matches_skipped(path, &skipped_type_names))
                    {
                        continue;
                    }
                    let importer_module = self.current_module.take();
                    self.current_module = Some(owner.to_string()).filter(|owner| !owner.is_empty());
                    let importer_file = self.current_module_idx;
                    self.current_module_idx = self
                        .current_item_source
                        .as_ref()
                        .and_then(|source| self.file_span_indices.path_index(source))
                        .unwrap_or(importer_file);
                    // The impl's `Self` type arguments (e.g. `[E]` for
                    // `impl<E> Index for Vec<E>`), resolved so a later
                    // dispatch on a concrete receiver can bind the impl's
                    // type parameters: `E` resolves to a bare
                    // `Ty::Named { name: "E" }`, which is exactly the
                    // placeholder the dispatch-time binding zips against
                    // the receiver's concrete args.
                    let self_ty = self.resolve_impl_target(id);
                    let type_name = self.impl_target_identity(&self_ty);
                    let primitive_key = id
                        .trait_bound
                        .as_ref()
                        .and_then(|_| Self::canonical_primitive_or_builtin_key(&self_ty));
                    // The enclosing impl's self type, as every other
                    // registration path publishes it. `register_impl_method`
                    // reads it to tell `impl Render for Box<i64>` from
                    // `impl<T> Render for Box<T>`: without it a flat-file
                    // import's specialization looks generic, so it claims the
                    // shared `Box::render` dispatch key the generic
                    // declaration owns instead of taking only its own
                    // mangled key.
                    let prev_self_type =
                        self.current_self_type.replace((type_name.clone(), self_ty));
                    if !self.admit_source_impl(id, span, SourceImplOrigin::Source) {
                        self.current_self_type = prev_self_type;
                        self.current_module = importer_module;
                        self.current_module_idx = importer_file;
                        continue;
                    }
                    let impl_trait = self.impl_trait_ref(id);
                    for method in &id.methods {
                        if !method.visibility.is_pub() {
                            continue;
                        }
                        let sig = self.register_impl_method(
                            &type_name,
                            method,
                            id.type_params.as_ref(),
                            id.where_clause.as_ref(),
                            id.trait_bound.as_ref(),
                        );
                        if let (Some(canonical), Some(trait_ref)) =
                            (primitive_key.clone(), impl_trait.as_ref())
                        {
                            self.record_primitive_trait_impl_method(
                                canonical,
                                trait_ref.trait_id,
                                method.name.to_string(),
                                sig,
                            );
                        }
                    }
                    if let Some(trait_ref) = &impl_trait {
                        self.record_trait_impl_from_decl(id, trait_ref, span);
                    }
                    self.current_self_type = prev_self_type;
                    self.current_module = importer_module;
                    self.current_module_idx = importer_file;
                }
                _ => {}
            }
        }

        self.current_item_source = importer_source;
        self.flat_file_import_pub_spans
            .extend(current_import_pub_spans.into_iter().map(|(name, span)| {
                (
                    (self.current_module.clone(), self.current_module_idx, name),
                    span,
                )
            }));
    }

    pub(in crate::check) fn register_flat_file_import_pub_name(
        &mut self,
        current_import_pub_spans: &mut HashMap<String, Span>,
        name: &str,
        span: &Span,
    ) -> bool {
        let key = (
            self.current_module.clone(),
            self.current_module_idx,
            name.to_string(),
        );
        if let Some(prev_span) = self
            .flat_file_import_pub_spans
            .get(&key)
            .cloned()
            .or_else(|| current_import_pub_spans.get(name).cloned())
        {
            self.errors.push(TypeError::duplicate_definition(
                span.clone(),
                name,
                prev_span,
            ));
            return false;
        }

        match current_import_pub_spans.entry(name.to_string()) {
            Entry::Occupied(_) => {}
            Entry::Vacant(entry) => {
                entry.insert(span.clone());
            }
        }

        true
    }

    pub(in crate::check) fn register_flat_file_import_type_name(
        &mut self,
        current_import_pub_spans: &mut HashMap<String, Span>,
        name: &str,
        span: &Span,
    ) -> bool {
        // The claim belongs to the IMPORTING file's namespace, the same one the
        // importer's own declarations claim: a file import that collides with a
        // declaration the importer wrote is a duplicate, while two modules
        // importing one file each get their own copy of its names.
        let importer = self.current_module.clone();
        self.register_flat_file_import_pub_name(current_import_pub_spans, name, span)
            && self.register_type_namespace_name(importer.as_deref(), Ident::new(name), span)
    }

    /// Publish an imported file's type-shaped declaration into the importing
    /// file's scope, owned by the file that declared it.
    ///
    /// This is the type half of the same rule the callable arm applies: the
    /// declaration keeps the imported file's identity (`{owner}.{name}`) and
    /// the bare spelling is published only where the import was written. A file
    /// that did not import it sees the owner-qualified export, so the use-time
    /// scope gate names the declaring file instead of admitting the bare name
    /// program-wide.
    pub(super) fn publish_file_import_type_name(&mut self, owner: &str, name: &str) {
        self.record_module_type_export(owner, name);
        let source_identity = format!("{owner}.{name}");
        self.record_published_bare_type(name, &source_identity);
        self.unqualified_to_module.insert(
            (
                self.current_module.clone(),
                self.current_module_idx,
                name.to_string(),
            ),
            owner.to_string(),
        );
    }

    pub(super) fn flat_file_import_already_registered(&mut self, decl: &ImportDecl) -> bool {
        let import_source = decl
            .resolved_source_paths
            .first()
            .cloned()
            .or_else(|| decl.file_path.as_ref().map(std::path::PathBuf::from));
        let Some(import_source) = import_source else {
            return false;
        };
        // Per importing file: one file imported by two files publishes its
        // names into both scopes, and a global source set would leave the
        // second importer with nothing.
        !self.registered_flat_file_import_sources.insert((
            self.current_module.clone(),
            self.current_module_idx,
            import_source,
        ))
    }

    /// Build the precise cross-module record-name collision set, mirroring the
    /// HIR/MIR authoritative notion (`imported_type_name_collides` /
    /// `collided_type_names`): a bare record/type-decl name collides when 2+
    /// distinct non-root modules (package OR file-import) declare it, AFTER
    /// re-export subsumption so a stdlib module surfaced through two import
    /// paths (e.g. `std::net::http` and `std::net::http::client` both
    /// re-exporting `http.Response`) is not double-counted. Only a colliding
    /// record is owner-qualified to its declaring module; a name unique to one
    /// module keeps its bare identity, so no `http.Response`/`xml.Node`
    /// over-qualification and no cabi over-qualification SIGSEGV.
    pub(in crate::check) fn compute_cross_module_colliding_record_names(
        program: &Program,
    ) -> HashSet<String> {
        let Some(mg) = program.module_graph.as_ref() else {
            return HashSet::new();
        };
        let preferred = collision_preferred_package_module_ids(program);
        let mut colliding: HashSet<String> = HashSet::new();
        for module in mg.modules.values() {
            for (item, _) in module.items.iter() {
                let name = match item {
                    Item::TypeDecl(decl) => &decl.name,
                    Item::Record(decl) => &decl.name,
                    _ => continue,
                };
                if colliding.contains(name.name.as_str()) {
                    continue;
                }
                if collision_imported_type_name_collides(program, &preferred, name.name.as_str()) {
                    colliding.insert(name.to_string());
                }
            }
        }
        colliding
    }

    /// Retire the temporary source-leaf and lexical-module keys for an imported
    /// type after its full-owner definition has been published.
    pub(super) fn retire_imported_type_keys(
        &mut self,
        module_short: &str,
        module_full_path: &str,
        name: &str,
    ) {
        let canonical = format!("{module_full_path}.{name}");
        let surface = format!("{module_short}.{name}");
        for key in [name, surface.as_str()] {
            if key == canonical {
                continue;
            }
            // A root declaration owns its leaf spelling canonically. Imports
            // with the same leaf may use that row transiently while their
            // source definition is assembled, but must not retire the root's
            // namespace row when their own canonical publication completes.
            if key == name
                && self
                    .type_namespace_owners
                    .contains_key(&(None, Ident::new(name)))
            {
                continue;
            }
            self.type_def_spans.remove(key);
        }
    }
}

/// The module an import names, segment by segment.
fn import_module_path(decl: &ImportDecl) -> ModulePath {
    ModulePath {
        segments: decl
            .path
            .segments
            .iter()
            .map(|(ident, _)| ident.name)
            .collect(),
    }
}
