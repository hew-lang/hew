//! The spelling boundary: the one place a source
//! identifier becomes an identity.
//!
//! A head identifier `Ident { name, ctx }` binds to the innermost lexical
//! binder with the same `(name, ctx)`; failing that, to an item of the module
//! the context was written in (the caller's module for source identifiers,
//! the defining module of a macro template for an expansion context), then
//! that module's imports, then the prelude. Every further segment walks the
//! binding found: a module's items, a nominal's or trait's members, an enum's
//! variants. Every segment resolved is recorded in `resolutions` by span so
//! tooling and lowering read the answer instead of resolving again.

use rustc_hash::{FxHashMap as HashMap, FxHashSet as HashSet};
use std::sync::Arc;

use hew_parser::ast::{Ident, Span, Spanned, Symbol, SyntaxContext};

use super::types::SpanKey;
use crate::builtin_type::BuiltinType;
use crate::def_table::{DeclarationKind, Predicate, TypeParamId};
use crate::env::{TypeBindingId, TypeEnv};
use crate::layered::{LayeredMap, Rows};
use crate::{DefId, DefTable, ModuleId, NominalId, TypeHead};

/// What a name is bound to in a module or the prelude.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum Binding {
    Type(NominalId),
    Actor(NominalId),
    Trait(DefId),
    Fn(DefId),
    Const(DefId),
    Module(ModuleId),
    Builtin(BuiltinType),
    /// A compiler predicate (`Send`, `Clone`, ...): a sourceless trait row.
    Predicate(DefId),
}

impl Binding {
    /// The binding a top-level declaration row introduces, or `None` for a
    /// member row (methods, handlers, states), which binds under its owner.
    #[must_use]
    pub fn of_item(defs: &DefTable, id: DefId) -> Option<Self> {
        let nominal = || NominalId::from_minted_declaration(id);
        Some(match defs.kind(id) {
            DeclarationKind::Type
            | DeclarationKind::TypeAlias
            | DeclarationKind::Record
            | DeclarationKind::Supervisor
            | DeclarationKind::Machine
            | DeclarationKind::MachineEventType
            | DeclarationKind::ActorRequestType
            | DeclarationKind::ActorResponseType
            | DeclarationKind::ActorStreamType => Self::Type(nominal()),
            DeclarationKind::Actor => Self::Actor(nominal()),
            DeclarationKind::Trait if DefTable::as_predicate(id).is_some() => Self::Predicate(id),
            DeclarationKind::Trait => Self::Trait(id),
            DeclarationKind::Function | DeclarationKind::ExternFunction => Self::Fn(id),
            DeclarationKind::Const => Self::Const(id),
            _ => return None,
        })
    }

    pub(super) fn resolution(self) -> Resolution {
        match self {
            Self::Type(id) | Self::Actor(id) => Resolution::Nominal(id),
            Self::Trait(id) | Self::Fn(id) | Self::Const(id) | Self::Predicate(id) => {
                Resolution::Def(id)
            }
            Self::Module(id) => Resolution::Module(id),
            Self::Builtin(builtin) => Resolution::Builtin(builtin),
        }
    }
}

/// The identity one resolved path segment names.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum Resolution {
    /// A function, constant, trait or predicate.
    Def(DefId),
    Nominal(NominalId),
    Param(TypeParamId),
    Local(TypeBindingId),
    Module(ModuleId),
    Builtin(BuiltinType),
    /// A variant of an enum, by declaration index.
    Variant(TypeHead, u32),
    /// A declared record field, by its nominal owner and declaration index.
    Field(NominalId, u32),
    /// A member row under a nominal, trait or actor: a method, handler or companion.
    Member(DefId),
}

impl Resolution {
    pub(super) fn of_member(defs: &DefTable, id: DefId) -> Self {
        if matches!(
            defs.kind(id),
            DeclarationKind::Variant | DeclarationKind::MachineState
        ) {
            if let (Some(owner), Some(site)) = (defs.owner(id), defs.site(id)) {
                return Self::Variant(
                    TypeHead::of_declaration(defs, NominalId::of_declaration(owner)),
                    site.ordinal(),
                );
            }
        }
        Binding::of_item(defs, id).map_or(Self::Member(id), Binding::resolution)
    }
}

/// Which namespace a head identifier is looked up in. A type position never
/// sees a value local, and a value position never sees a generic binder.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Namespace {
    Type,
    Value,
}

/// A path whose segment `segment` names nothing reachable from the segments
/// before it.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Unresolved {
    pub segment: usize,
    pub name: Ident,
    pub span: Span,
}

/// Where a path is being resolved: the file it was written in (imports are
/// file-local) and that file's span-key index.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct ScopeSite {
    pub file: ModuleId,
    pub span_file: u32,
    /// Whether `span_file` is the file the spans are written in, so a
    /// resolution may be published under it. A compiler-embedded std source
    /// has no index of its own.
    pub publish: bool,
}

/// One hygiene context: which context it was minted under and, for an
/// expansion, the module its template was written in.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct ContextRow {
    pub parent: SyntaxContext,
    /// `None` for [`SyntaxContext::ROOT`]: a source identifier resolves in the
    /// module it was written in.
    pub def_module: Option<ModuleId>,
}

/// The syntax contexts of one compilation. Until macro expansion mints
/// contexts, the table holds only the source context.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct SyntaxContexts {
    rows: Vec<ContextRow>,
}

impl Default for SyntaxContexts {
    fn default() -> Self {
        Self::new()
    }
}

impl SyntaxContexts {
    #[must_use]
    pub fn new() -> Self {
        Self {
            rows: vec![ContextRow {
                parent: SyntaxContext::ROOT,
                def_module: None,
            }],
        }
    }

    /// Mint an expansion context whose template was written in `def_module`.
    ///
    /// # Panics
    ///
    /// Panics if a compilation mints more than `u32::MAX` contexts.
    pub fn mint(&mut self, parent: SyntaxContext, def_module: ModuleId) -> SyntaxContext {
        let ctx = SyntaxContext::from_row(
            u32::try_from(self.rows.len()).expect("more than u32::MAX syntax contexts"),
        );
        self.rows.push(ContextRow {
            parent,
            def_module: Some(def_module),
        });
        ctx
    }

    /// The module whose items an identifier of `ctx` resolves against.
    #[must_use]
    pub fn def_module(&self, ctx: SyntaxContext, site: ModuleId) -> ModuleId {
        self.rows
            .get(ctx.row() as usize)
            .and_then(|row| row.def_module)
            .unwrap_or(site)
    }

    #[must_use]
    pub fn len(&self) -> usize {
        self.rows.len()
    }

    #[must_use]
    pub fn is_empty(&self) -> bool {
        self.rows.is_empty()
    }
}

/// One source file's imports and the namespace its declarations join.
#[derive(Debug, Clone, Default)]
struct FileScope {
    /// The module whose items this file sees unqualified: its own for a
    /// single-file module, the assembler for a directory module's peer file.
    namespace: Option<ModuleId>,
    imports: HashMap<Symbol, (Binding, ImportSite)>,
    /// Modules whose items would be available bare if public. Keep these
    /// separate from bindings so a diagnostic cannot grant access.
    file_imports: Vec<ModuleId>,
    /// Names two imports of this file bind to different declarations; a
    /// reference to one is ambiguous.
    ambiguous: HashMap<Symbol, Vec<Binding>>,
}

/// One import declaration: the file it is written in and its source span.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct ImportSite {
    pub file: ModuleId,
    pub start: usize,
    pub end: usize,
}

impl ImportSite {
    #[must_use]
    pub fn new(file: ModuleId, span: &Span) -> Self {
        Self {
            file,
            start: span.start,
            end: span.end,
        }
    }
}

/// A generic declaration's lexical region in its defining source file.
#[derive(Debug, Clone)]
struct GenericScope {
    owner: DefId,
    file: ModuleId,
    span: Span,
    parameters: HashMap<Ident, TypeParamId>,
    /// Each binder at the span its name is written at.
    written: Vec<(Span, TypeParamId)>,
}

/// Every scope of one compilation, and the resolutions made through them.
#[derive(Debug, Clone, Default)]
pub struct Scopes {
    /// Source scopes in admission order, with direct lookup by defining file.
    library: Vec<Arc<Scopes>>,
    library_index: HashMap<ModuleId, usize>,
    catalogue_owners: HashMap<DefId, ModuleId>,
    items: HashMap<ModuleId, LayeredMap<Ident, Option<Binding>>>,
    files: HashMap<ModuleId, FileScope>,
    prelude: LayeredMap<Symbol, Binding>,
    members: LayeredMap<(DefId, Symbol), Resolution>,
    source_type_params: Rows<GenericScope>,
    /// The first region owns the written parameters. Additional regions
    /// cover generated copies of the signature.
    parameter_owner: LayeredMap<DefId, usize>,
    /// Candidate rows in publication order, keyed by file and hygienic name.
    source_type_param_regions: LayeredMap<(ModuleId, Ident), Vec<usize>>,
    contexts: SyntaxContexts,
    resolutions: LayeredMap<SpanKey, Resolution>,
    /// The field each shorthand initializer label (`Point { x }`) names, by
    /// the label's token. The token is also the value's span, whose binding
    /// `resolutions` holds, so the label's identity is published apart.
    shorthand_labels: HashMap<SpanKey, (NominalId, u32)>,
    /// Import declarations a resolution went through.
    used_imports: HashSet<ImportSite>,
    /// Local spellings distinguish aliases of the same declaration. An impl
    /// provider can keep the module loaded without using any selected name.
    used_bindings: HashSet<(ImportSite, Symbol)>,
    selected_traits: HashSet<(ModuleId, DefId)>,
    selected_providers: HashSet<(ModuleId, ModuleId)>,
    /// Direct module imports, including aliases and selective imports.
    pub(super) imported_modules: HashSet<(ModuleId, ModuleId)>,
    /// The leaf a module's own source may qualify its items with
    /// (`selfqualtype.Meter` inside `hew.selfqualtype`). Imports and items
    /// shadow it.
    own_leaves: HashMap<ModuleId, Symbol>,
}

impl Scopes {
    pub(in crate::check) fn take_body_rows(&mut self) -> impl Fn(&mut Self) + use<> {
        take_body_rows!(self; resolutions, shorthand_labels, used_imports, used_bindings, selected_traits, selected_providers)
    }
}

impl Scopes {
    pub(super) fn attach_source(
        &mut self,
        module: ModuleId,
        scopes: &Arc<Self>,
        known: impl Iterator<Item = DefId>,
    ) {
        if let Some(items) = scopes.items.get(&module) {
            self.items.insert(module, items.clone());
        }
        self.catalogue_owners.extend(known.map(|id| (id, module)));
        self.library_index.insert(module, self.library.len());
        self.library.push(Arc::clone(scopes));
    }

    fn source(&self, module: ModuleId) -> Option<&Self> {
        Some(&self.library[*self.library_index.get(&module)?])
    }

    fn owner_source(&self, owner: DefId) -> Option<&Self> {
        self.source(
            owner
                .library_owner()
                .or_else(|| self.catalogue_owners.get(&owner).copied())?,
        )
    }

    fn generic_scopes(&self) -> impl Iterator<Item = &GenericScope> {
        self.library
            .iter()
            .flat_map(|source| source.source_type_params.iter())
            .chain(self.source_type_params.iter())
    }

    pub(super) fn freeze(&mut self) {
        for items in self.items.values_mut() {
            items.freeze();
        }
        self.prelude.freeze();
        self.members.freeze();
        self.parameter_owner.freeze();
        self.source_type_params.freeze();
        self.source_type_param_regions.freeze();
    }

    /// Scopes holding the prelude: the compiler predicates and the builtin
    /// types written without an import.
    #[must_use]
    pub fn new() -> Self {
        let mut scopes = Self::default();
        for predicate in Predicate::ALL {
            scopes.prelude.insert(
                Symbol::intern(predicate.spelling()),
                Binding::Predicate(DefTable::predicate(predicate)),
            );
        }
        for info in crate::builtin_type::builtin_types() {
            let builtin = info.kind;
            if builtin.is_primitive()
                || builtin.is_encoding_value()
                || builtin.requires_source_import()
                || info.canonical_name.contains('.')
            {
                continue;
            }
            let name = Symbol::intern(info.canonical_name);
            if scopes.prelude_binding(name).is_none() {
                scopes.bind_prelude(name, Binding::Builtin(builtin));
            }
        }
        scopes
    }

    /// The namespace containing a source file's declarations.
    #[must_use]
    pub fn namespace_of(&self, file: ModuleId) -> ModuleId {
        self.files
            .get(&file)
            .and_then(|scope| scope.namespace)
            .unwrap_or(file)
    }

    /// Whether an import of `file` names this trait, or a module that declares
    /// or re-exports it.
    #[must_use]
    pub(crate) fn imports_trait(&self, file: ModuleId, trait_id: DefId, owner: ModuleId) -> bool {
        let Some(scope) = self.files.get(&file) else {
            return false;
        };
        scope
            .imports
            .values()
            .map(|(binding, _)| binding)
            .chain(scope.ambiguous.values().flatten())
            .any(|binding| match binding {
                Binding::Trait(id) => *id == trait_id,
                Binding::Module(module) => {
                    let namespace = self.namespace_of(*module);
                    namespace == self.namespace_of(owner)
                        || self.items.get(&namespace).is_some_and(|items| {
                            items
                                .iter()
                                .any(|(_, item)| *item == Some(Binding::Trait(trait_id)))
                        })
                }
                _ => false,
            })
    }

    /// Record that `file` joins `namespace`'s items.
    pub fn join_namespace(&mut self, file: ModuleId, namespace: ModuleId) {
        self.files.entry(file).or_default().namespace = Some(namespace);
    }

    /// Bind a top-level declaration in its module's namespace. Returns the
    /// binding it displaced, which the caller reports as a duplicate.
    pub fn declare_item(
        &mut self,
        namespace: ModuleId,
        name: hew_parser::ast::Ident,
        binding: Binding,
    ) -> Option<Binding> {
        let previous = self.item(namespace, name);
        if previous == Some(binding) {
            return None;
        }
        self.items
            .entry(namespace)
            .or_default()
            .insert(name, Some(binding));
        previous
    }

    /// Let `namespace`'s own source qualify its items by `leaf`, the last
    /// segment of the module path it was imported under.
    pub fn bind_own_leaf(&mut self, namespace: ModuleId, leaf: Symbol) {
        self.own_leaves.insert(namespace, leaf);
    }

    /// Withdraw the item `name` binds in `namespace`: a declaration the
    /// checker refused, so the name keeps reaching what it reached before.
    pub fn unbind_item(&mut self, namespace: ModuleId, name: hew_parser::ast::Ident) {
        if let Some(items) = self.items.get_mut(&namespace) {
            items.insert(name, None);
        }
    }

    /// The item `name` binds in `namespace`.
    #[must_use]
    pub fn item(&self, namespace: ModuleId, name: hew_parser::ast::Ident) -> Option<Binding> {
        self.items.get(&namespace)?.get(&name).copied().flatten()
    }

    /// Every item of `namespace`.
    #[must_use]
    pub fn items(&self, namespace: ModuleId) -> Vec<(Symbol, Binding)> {
        self.items.get(&namespace).map_or_else(Vec::new, |items| {
            items
                .iter()
                .filter(|(name, _)| name.ctx == SyntaxContext::ROOT)
                .filter_map(|(name, binding)| Some((name.name, (*binding)?)))
                .collect()
        })
    }

    /// The names `file` can write unqualified whose binding is `wanted`: its
    /// own items, its imports and the prelude.
    #[must_use]
    pub fn visible_names(&self, file: ModuleId, wanted: fn(&Binding) -> bool) -> Vec<Symbol> {
        let own = self.items(self.namespace_of(file));
        let imports = self
            .files
            .get(&file)
            .into_iter()
            .flat_map(|scope| &scope.imports)
            .map(|(name, (binding, _))| (*name, *binding));
        let prelude = self.prelude.iter().map(|(name, binding)| (*name, *binding));
        let mut names: Vec<Symbol> = own
            .into_iter()
            .chain(imports)
            .chain(prelude)
            .filter(|(_, binding)| wanted(binding))
            .map(|(name, _)| name)
            .collect();
        names.sort_unstable_by_key(|name| name.as_str());
        names.dedup();
        names
    }

    /// Resolve a dotted type path (`["Type"]`, `["mod", "Type"]`, ...)
    /// from `file` without recording span resolutions or marking import uses.
    #[must_use]
    pub(super) fn lookup_type_path(&self, file: ModuleId, segments: &[&str]) -> Option<Resolution> {
        let (&head, rest) = segments.split_first()?;
        let (binding, _) = self.item_head(file, file, hew_parser::ast::Ident::new(head))?;
        let mut current = binding.resolution();
        for &segment in rest {
            current = self.resolve_member(current, Symbol::intern(segment))?;
        }
        Some(current)
    }

    /// The bare name of a type visible in this file. Whole-module imports
    /// expose a module head. A selected type can be visible under an alias.
    pub(super) fn visible_type_name(
        &self,
        file: ModuleId,
        name: Symbol,
        id: NominalId,
    ) -> Option<Symbol> {
        let binding = Binding::Type(id);
        let resolves = |name| {
            self.item_head(file, file, Ident::from_symbol(name))
                .is_some_and(|(target, _)| target == binding)
        };
        if resolves(name) {
            return Some(name);
        }
        self.files
            .get(&file)?
            .imports
            .iter()
            .filter_map(|(alias, (target, _))| {
                (*target == binding && resolves(*alias)).then_some(*alias)
            })
            .min_by_key(|alias| alias.as_str())
    }

    /// Bind a member row under its owner.
    pub fn declare_member(&mut self, owner: DefId, name: Symbol, member: Resolution) {
        if self.member(owner, name).is_none() {
            self.members.insert((owner, name), member);
        }
    }

    /// Bind an import in one file's scope.
    pub fn bind_import(
        &mut self,
        file: ModuleId,
        name: Symbol,
        binding: Binding,
        site: ImportSite,
    ) {
        let scope = self.files.entry(file).or_default();
        match scope.imports.get(&name) {
            Some((existing, existing_site)) if *existing != binding && *existing_site != site => {
                let candidates = scope.ambiguous.entry(name).or_default();
                for candidate in [*existing, binding] {
                    if !candidates.contains(&candidate) {
                        candidates.push(candidate);
                    }
                }
            }
            // Registering a dependency can bind an import again without its
            // source span. Uses must still count for the written import.
            Some((existing, _)) if *existing == binding && site.start == site.end => {}
            _ => {
                scope.imports.insert(name, (binding, site));
            }
        }
    }

    /// A named selection also makes its module reachable for qualified
    /// siblings. Keep that incidental binding behind an explicit whole-module
    /// import, regardless of declaration order.
    pub fn bind_implicit_module_import(
        &mut self,
        file: ModuleId,
        name: Symbol,
        module: ModuleId,
        site: ImportSite,
    ) {
        if self
            .files
            .get(&file)
            .and_then(|scope| scope.imports.get(&name))
            .is_some_and(|(binding, _)| *binding == Binding::Module(module))
        {
            return;
        }
        self.bind_import(file, name, Binding::Module(module), site);
    }

    pub(super) fn record_file_import(&mut self, file: ModuleId, namespace: ModuleId) {
        let imports = &mut self.files.entry(file).or_default().file_imports;
        if !imports.contains(&namespace) {
            imports.push(namespace);
        }
    }

    pub(super) fn file_imports(&self, file: ModuleId) -> &[ModuleId] {
        self.files
            .get(&file)
            .map_or(&[], |scope| &scope.file_imports)
    }

    /// The modules `file` imports whole that declare `name`, once each in
    /// import order, for the hint on a bare reference.
    #[must_use]
    pub fn modules_exporting(&self, file: ModuleId, name: Symbol) -> Vec<ModuleId> {
        let Some(scope) = self.files.get(&file) else {
            return Vec::new();
        };
        let mut modules: Vec<_> = scope
            .imports
            .iter()
            .filter_map(|(alias, (binding, site))| match binding {
                Binding::Module(module) => Some((*site, *alias, *module)),
                _ => None,
            })
            .filter(|(_, _, module)| {
                self.item(self.namespace_of(*module), Ident::from_symbol(name))
                    .is_some()
            })
            .collect();
        modules.sort_unstable_by_key(|(site, alias, _)| (site.start, site.end, *alias));
        let mut seen = HashSet::default();
        modules
            .into_iter()
            .map(|(_, _, module)| module)
            .filter(|module| seen.insert(*module))
            .collect()
    }

    /// The declarations two or more imports of `file` bind `name` to.
    #[must_use]
    pub fn ambiguous_import(&self, file: ModuleId, name: Symbol) -> &[Binding] {
        self.files
            .get(&file)
            .and_then(|scope| scope.ambiguous.get(&name))
            .map_or(&[], Vec::as_slice)
    }

    /// Count a use of the import binding `name` in `file`.
    pub fn mark_import_binding_used(&mut self, file: ModuleId, name: Symbol) {
        if let Some((_, site)) = self
            .files
            .get(&file)
            .and_then(|scope| scope.imports.get(&name))
        {
            self.mark_import_used(*site, name);
        }
    }

    /// A trait and the impl supplying its behaviour can come through
    /// separate imports. Resolve each route once, after all lexical uses
    /// are known, so an earlier dot call won't keep a redundant alias.
    pub(super) fn record_impl_use(
        &mut self,
        file: ModuleId,
        owner: Option<DefId>,
        provider: Option<ModuleId>,
    ) {
        if let Some(owner) = owner {
            self.selected_traits.insert((file, owner));
        }
        if let Some(provider) = provider {
            self.selected_providers.insert((file, provider));
        }
    }

    pub(super) fn credit_impl_imports(&mut self, defs: &DefTable) {
        for (file, owner) in std::mem::take(&mut self.selected_traits) {
            self.mark_trait_used(file, owner, defs);
        }
        for (file, provider) in std::mem::take(&mut self.selected_providers) {
            self.mark_import_provider_used(file, provider, defs);
        }
    }

    /// Credit the import route supplying a selected declaration's module.
    /// Impl lookup can select a method on a prelude type without resolving a
    /// written module name. Follow the same file-local module bindings here;
    /// an umbrella supplies the declarations reached through its peer files.
    pub(crate) fn mark_import_provider_used(
        &mut self,
        file: ModuleId,
        provider: ModuleId,
        defs: &DefTable,
    ) {
        let provider = self.namespace_of(provider);
        if self.namespace_of(file) == provider {
            return;
        }
        let mut pending = std::collections::VecDeque::new();
        for (_, scope) in self
            .files
            .iter()
            .filter(|(peer, _)| self.namespace_of(**peer) == self.namespace_of(file))
        {
            for (binding, site) in scope.imports.values() {
                // A written receiver type or alias may already have credited
                // the provider. Keep a redundant sibling import unused.
                if self.import_used(*site) {
                    let owner = match binding {
                        Binding::Module(module) => Some(*module),
                        Binding::Type(id) | Binding::Actor(id) => defs.module(id.declaration()),
                        _ => None,
                    };
                    if owner.is_some_and(|module| self.namespace_of(module) == provider) {
                        return;
                    }
                }
                if let Binding::Module(module) = binding {
                    pending.push_back((*module, vec![*site]));
                }
            }
        }
        pending.make_contiguous().sort_by_key(|(module, route)| {
            (
                route[0].file != file,
                defs.module_path(route[0].file),
                route[0].start,
                route[0].end,
                defs.module_path(*module),
            )
        });
        let mut visited = HashSet::default();
        while let Some((module, route)) = pending.pop_front() {
            let namespace = self.namespace_of(module);
            if namespace == provider {
                self.used_imports.extend(route);
                return;
            }
            if !visited.insert(namespace) {
                continue;
            }
            let mut imports: Vec<_> = self
                .files
                .iter()
                .filter(|(file, _)| self.namespace_of(**file) == namespace)
                .flat_map(|(_, scope)| scope.imports.values())
                .filter_map(|(binding, site)| match binding {
                    Binding::Module(module) => Some((*module, *site)),
                    _ => None,
                })
                .collect();
            imports.sort_by_key(|(_, site)| (defs.module_path(site.file), site.start, site.end));
            for (module, site) in imports {
                let mut route = route.clone();
                route.push(site);
                pending.push_back((module, route));
            }
        }
    }

    pub(crate) fn mark_import_used(&mut self, site: ImportSite, name: Symbol) {
        self.used_imports.insert(site);
        self.used_bindings.insert((site, name));
    }

    pub(super) fn binding_used(&self, site: ImportSite, name: Symbol) -> bool {
        self.used_bindings.contains(&(site, name))
    }

    /// A dot call or an implicit operation names no trait. Use the selected
    /// declaration, even when the import renamed it.
    fn mark_trait_used(&mut self, file: ModuleId, declaration: DefId, defs: &DefTable) {
        // Unlike lexical names, methods can be supplied by a peer file of
        // the same directory module. Prefer the caller's own import.
        let binding = self
            .files
            .iter()
            .filter(|(peer, _)| self.namespace_of(**peer) == self.namespace_of(file))
            .flat_map(|(_, scope)| &scope.imports)
            .filter(|(_, (binding, _))| *binding == Binding::Trait(declaration))
            .map(|(name, (_, site))| (*site, *name))
            .min_by_key(|(site, name)| {
                (
                    site.file != file,
                    !self.binding_used(*site, *name),
                    defs.module_path(site.file),
                    site.start,
                    name.as_str(),
                )
            });
        if let Some((site, name)) = binding {
            self.mark_import_used(site, name);
        }
    }

    /// Whether a resolution went through the import declaration at `site`.
    #[must_use]
    pub fn import_used(&self, site: ImportSite) -> bool {
        self.used_imports.contains(&site)
    }

    /// Take the completed lexical and provider import uses for publication.
    pub(crate) fn take_used_imports(&mut self) -> HashSet<ImportSite> {
        std::mem::take(&mut self.used_imports)
    }

    /// The prelude binding of `name`.
    #[must_use]
    pub fn prelude_binding(&self, name: Symbol) -> Option<Binding> {
        self.prelude.get(&name).copied()
    }

    /// Bind a name in the prelude.
    pub fn bind_prelude(&mut self, name: Symbol, binding: Binding) {
        self.prelude.insert(name, binding);
    }

    /// Publish binders under their declaration and lexical source region,
    /// and each written binder's own identity at the span that names it.
    pub fn declare_type_parameters(
        &mut self,
        file: ModuleId,
        declaration: DefId,
        span: Span,
        names: impl IntoIterator<Item = (Ident, Span)>,
    ) {
        let mut parameters = HashMap::default();
        let mut written = Vec::new();
        for (index, (name, span)) in names.into_iter().enumerate() {
            let id = TypeParamId::new(declaration, index);
            if !span.is_empty() {
                written.push((span, id));
            }
            parameters.insert(name, id);
        }
        if parameters.is_empty() {
            return;
        }
        self.push_generic_scope(GenericScope {
            owner: declaration,
            file,
            span,
            parameters,
            written,
        });
    }

    /// Publish the implicit receiver binder of a trait in its source region.
    pub fn declare_receiver_parameter(&mut self, file: ModuleId, owner: DefId, span: Span) {
        self.push_generic_scope(GenericScope {
            owner,
            file,
            span,
            parameters: HashMap::from_iter([(
                Ident::new("Self"),
                TypeParamId::new(owner, usize::from(u16::MAX)),
            )]),
            written: Vec::new(),
        });
    }

    fn push_generic_scope(&mut self, scope: GenericScope) {
        let index = self.source_type_params.len();
        if self.parameter_owner.get(&scope.owner).is_none() {
            self.parameter_owner.insert(scope.owner, index);
        }
        for name in scope.parameters.keys() {
            self.source_type_param_regions
                .extend_value((scope.file, *name))
                .push(index);
        }
        self.source_type_params.push(scope);
    }

    /// Every written generic binder: its file, the span naming it and its
    /// identity.
    pub fn type_parameter_declarations(
        &self,
    ) -> impl Iterator<Item = (ModuleId, &Span, TypeParamId)> + '_ {
        self.generic_scopes().flat_map(|scope| {
            scope
                .written
                .iter()
                .map(move |(span, id)| (scope.file, span, *id))
        })
    }

    /// Parameters bound by this exact declaration, in declaration order.
    #[must_use]
    pub fn declaration_parameters(&self, owner: DefId) -> Vec<crate::ParamHead> {
        let mut parameters: Vec<_> = self
            .owner_source(owner)
            .into_iter()
            .chain(std::iter::once(self))
            .find_map(|s| {
                s.parameter_owner
                    .get(&owner)
                    .map(|index| &s.source_type_params[*index])
            })
            .into_iter()
            .flat_map(|scope| &scope.parameters)
            .filter(|(_, id)| id.index != u16::MAX)
            .map(|(name, id)| crate::ParamHead::new(*id, name.name))
            .collect();
        parameters.sort_by_key(|parameter| parameter.id.index);
        parameters
    }

    /// Publish each declaration's binders without exposing lexical spelling indexes.
    #[must_use]
    pub fn declaration_parameter_facts(
        &self,
    ) -> HashMap<DefId, (ModuleId, Vec<Span>, Vec<crate::ParamHead>)> {
        let mut facts: HashMap<DefId, (ModuleId, Vec<Span>, Vec<crate::ParamHead>)> =
            HashMap::default();
        for scope in self.generic_scopes() {
            let entry = facts.entry(scope.owner).or_insert_with(|| {
                (
                    scope.file,
                    Vec::new(),
                    self.declaration_parameters(scope.owner),
                )
            });
            if !entry.1.contains(&scope.span) {
                entry.1.push(scope.span.clone());
            }
        }
        facts
    }

    /// Whether an inferred parameter is bound at this source expression.
    pub(super) fn parameter_visible_at(
        &self,
        parameter: TypeParamId,
        file: ModuleId,
        span: &Span,
    ) -> bool {
        self.source(file)
            .into_iter()
            .chain(std::iter::once(self))
            .flat_map(|s| s.source_type_params.iter())
            .any(|scope| {
                Some(scope.owner) == parameter.declaration_owner()
                    && scope.file == file
                    && scope.span.start <= span.start
                    && span.end <= scope.span.end
                    && scope.parameters.values().any(|id| *id == parameter)
            })
    }

    /// Resolve a parameter inside its defining lexical region.
    #[must_use]
    pub fn source_type_parameter(
        &self,
        file: ModuleId,
        span: &Span,
        name: Ident,
    ) -> Option<TypeParamId> {
        if span.is_empty() {
            return None;
        }
        self.source(file)
            .into_iter()
            .chain(std::iter::once(self))
            .flat_map(|s| {
                s.source_type_param_regions
                    .get(&(file, name))
                    .into_iter()
                    .flatten()
                    .map(|index| &s.source_type_params[*index])
            })
            .filter(|scope| scope.span.start <= span.start && span.end <= scope.span.end)
            .filter_map(|scope| {
                Some((
                    scope.span.end - scope.span.start,
                    *scope.parameters.get(&name)?,
                ))
            })
            .min_by_key(|(size, _)| *size)
            .map(|(_, parameter)| parameter)
    }

    #[must_use]
    pub fn contexts(&self) -> &SyntaxContexts {
        &self.contexts
    }

    pub fn contexts_mut(&mut self) -> &mut SyntaxContexts {
        &mut self.contexts
    }

    /// Every segment resolved so far, by span.
    #[must_use]
    pub fn resolutions(&self) -> &LayeredMap<SpanKey, Resolution> {
        &self.resolutions
    }

    /// Resolve a value head without publishing a source use.
    pub(crate) fn value_head(
        &self,
        env: &TypeEnv,
        site: ScopeSite,
        head: Ident,
    ) -> Option<Resolution> {
        self.resolve_head(env, site, Namespace::Value, head, &(0..0))
            .map(|(resolution, _)| resolution)
    }

    /// Resolve a type identifier without publishing a use.
    pub(super) fn type_head(
        &self,
        env: &TypeEnv,
        site: ScopeSite,
        head: Ident,
    ) -> Option<Resolution> {
        self.resolve_head(env, site, Namespace::Type, head, &(0..0))
            .map(|(resolution, _)| resolution)
    }

    /// See [`super::types::Checker::fork`].
    pub(super) fn freeze_resolutions(&mut self) {
        self.resolutions.freeze();
    }

    /// Take the resolution table for publication.
    pub fn take_resolutions(&mut self) -> HashMap<SpanKey, Resolution> {
        self.resolutions.take_rows()
    }

    /// The field a shorthand initializer label names, by the label's token.
    #[must_use]
    pub fn shorthand_label(&self, key: &SpanKey) -> Option<(NominalId, u32)> {
        self.shorthand_labels.get(key).copied()
    }

    /// Take the shorthand label table for publication.
    pub fn take_shorthand_labels(&mut self) -> HashMap<SpanKey, (NominalId, u32)> {
        std::mem::take(&mut self.shorthand_labels)
    }

    /// Publish the field a shorthand initializer label names.
    pub(crate) fn record_shorthand_label(
        &mut self,
        site: ScopeSite,
        span: &Span,
        field: (NominalId, u32),
    ) {
        if site.publish {
            self.shorthand_labels
                .insert(SpanKey::in_module(span, site.span_file), field);
        }
    }

    /// Publish an identity already selected by the checker for one source
    /// segment. Value and method checking use this for declarations whose
    /// selection also depends on inferred receiver or binding types.
    pub(crate) fn record_resolution(
        &mut self,
        site: ScopeSite,
        span: &Span,
        resolution: Resolution,
    ) {
        self.record(site, span, resolution);
    }

    /// Resolve a whole path. Every segment must name something.
    ///
    /// # Errors
    ///
    /// Returns the first segment that names nothing reachable.
    pub fn resolve(
        &mut self,
        env: &TypeEnv,
        site: ScopeSite,
        namespace: Namespace,
        path: &[Spanned<Ident>],
    ) -> Result<Resolution, Unresolved> {
        let (resolution, rest) = self.resolve_prefix(env, site, namespace, path)?;
        match rest.first() {
            None => Ok(resolution),
            Some((name, span)) => Err(Unresolved {
                segment: path.len() - rest.len(),
                name: *name,
                span: span.clone(),
            }),
        }
    }

    /// Resolve the longest item prefix of an `Ident`/`FieldAccess` chain and
    /// return the member segments left over (fields, methods).
    ///
    /// # Errors
    ///
    /// Returns an error only when the head names nothing.
    pub fn resolve_prefix<'p>(
        &mut self,
        env: &TypeEnv,
        site: ScopeSite,
        namespace: Namespace,
        path: &'p [Spanned<Ident>],
    ) -> Result<(Resolution, &'p [Spanned<Ident>]), Unresolved> {
        let Some((head, head_span)) = path.first() else {
            return Err(Unresolved {
                segment: 0,
                name: Ident::from_symbol(hew_parser::ast::sym::UNDERSCORE),
                span: 0..0,
            });
        };
        let Some((mut current, import)) = self.resolve_head(env, site, namespace, *head, head_span)
        else {
            return Err(Unresolved {
                segment: 0,
                name: *head,
                span: head_span.clone(),
            });
        };
        self.record(site, head_span, current);
        let mut index = 1;
        while let Some((segment, span)) = path.get(index) {
            let Some(next) = self.resolve_member(current, segment.name) else {
                break;
            };
            self.record(site, span, next);
            current = next;
            index += 1;
        }
        // A module is not a type: `string` in type position under
        // `import std.string;` names the primitive, not the import.
        let names_type = !(matches!(namespace, Namespace::Type)
            && matches!(current, Resolution::Module(_))
            && index == path.len());
        if let (Some(import), true) = (import, names_type) {
            self.mark_import_used(import, head.name);
        }
        Ok((current, &path[index..]))
    }

    fn record(&mut self, site: ScopeSite, span: &Span, resolution: Resolution) {
        if span.is_empty() || !site.publish {
            return;
        }
        let key = SpanKey::in_module(span, site.span_file);
        // The implicit Self annotation on a receiver shares the authored
        // `self` token's span. Its type is published separately; the token's
        // navigation identity remains the local binding.
        if matches!(resolution, Resolution::Param(parameter) if parameter.index == u16::MAX)
            && matches!(self.resolutions.get(&key), Some(Resolution::Local(_)))
        {
            return;
        }
        self.resolutions.insert(key, resolution);
    }

    /// The resolution of a head identifier, with the import declaration it
    /// went through when an import bound it.
    fn resolve_head(
        &self,
        env: &TypeEnv,
        site: ScopeSite,
        namespace: Namespace,
        head: Ident,
        span: &Span,
    ) -> Option<(Resolution, Option<ImportSite>)> {
        let module = self.contexts.def_module(head.ctx, site.file);
        let item = self.item_head(site.file, module, head);
        match namespace {
            Namespace::Value => {
                if let Some((depth, binding)) = env.lookup_ref_with_depth(head) {
                    // Top-level constants also occupy TypeEnv slots for type
                    // checking, but their source identity is the declaration.
                    // A nested lexical binding still shadows that declaration.
                    if depth == 0 {
                        if let Some((Binding::Const(id), import)) = item {
                            return Some((Resolution::Def(id), import));
                        }
                    }
                    return Some((Resolution::Local(binding.id), None));
                }
            }
            Namespace::Type => {
                if let Some(parameter) = self.source_type_parameter(module, span, head) {
                    return Some((Resolution::Param(parameter), None));
                }
            }
        }
        item.map(|(binding, import)| (binding.resolution(), import))
    }

    fn item_head(
        &self,
        file: ModuleId,
        definition_module: ModuleId,
        head: Ident,
    ) -> Option<(Binding, Option<ImportSite>)> {
        let scope = self.files.get(&definition_module);
        let own = self.namespace_of(definition_module);
        self.item(self.namespace_of(file), head)
            .or_else(|| self.item(own, Ident::from_symbol(head.name)))
            .map(|binding| (binding, None))
            .or_else(|| {
                scope
                    .filter(|file| !file.ambiguous.contains_key(&head.name))
                    .and_then(|file| file.imports.get(&head.name))
                    .map(|(binding, import)| (*binding, Some(*import)))
            })
            .or_else(|| {
                (self.own_leaves.get(&own) == Some(&head.name))
                    .then_some((Binding::Module(own), None))
            })
            .or_else(|| self.prelude.get(&head.name).map(|binding| (*binding, None)))
    }

    fn resolve_member(&self, current: Resolution, name: Symbol) -> Option<Resolution> {
        match current {
            Resolution::Module(module) => self
                .item(self.namespace_of(module), Ident::from_symbol(name))
                .map(Binding::resolution),
            Resolution::Nominal(nominal) => self.member(nominal.declaration(), name),
            Resolution::Def(owner) | Resolution::Member(owner) => self.member(owner, name),
            Resolution::Param(_)
            | Resolution::Local(_)
            | Resolution::Builtin(_)
            | Resolution::Variant(..)
            | Resolution::Field(..) => None,
        }
    }

    fn member(&self, owner: DefId, name: Symbol) -> Option<Resolution> {
        self.members
            .get(&(owner, name))
            .or_else(|| self.owner_source(owner)?.members.get(&(owner, name)))
            .copied()
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::def_table::DeclarationOccurrence;
    use crate::ty::Ty;

    fn declare(
        defs: &mut DefTable,
        scopes: &mut Scopes,
        module: ModuleId,
        span: std::ops::Range<usize>,
        kind: DeclarationKind,
        name: &str,
        path: &str,
    ) -> DefId {
        let id = defs
            .declare(
                DeclarationOccurrence::new(Some(module), &span, kind, 0),
                Ident::from_symbol(Symbol::intern(name)),
                None,
                path,
            )
            .expect("fresh declaration");
        let binding = Binding::of_item(defs, id).expect("an item row");
        scopes.declare_item(module, Ident::from_symbol(Symbol::intern(name)), binding);
        id
    }

    fn at(name: &str, start: usize) -> Spanned<Ident> {
        (Ident::new(name), start..start + name.len())
    }

    #[test]
    fn const_item_identity_yields_to_nested_lexical_binding() {
        let mut defs = DefTable::new();
        let mut scopes = Scopes::new();
        let root = defs
            .mint_root_module(&[std::path::PathBuf::from("/nonexistent/main.hew")])
            .expect("root");
        let constant = declare(
            &mut defs,
            &mut scopes,
            root,
            0..10,
            DeclarationKind::Const,
            "C",
            "C",
        );
        let site = ScopeSite {
            file: root,
            span_file: 0,
            publish: true,
        };
        let mut env = TypeEnv::new();
        env.define(Ident::new("C"), Ty::I64, false);
        assert_eq!(
            scopes.resolve(&env, site, Namespace::Value, &[at("C", 20)]),
            Ok(Resolution::Def(constant))
        );
        env.push_scope();
        env.define(Ident::new("C"), Ty::I64, false);
        let local = env.lookup_ref(Ident::new("C")).expect("nested binding").id;
        assert_eq!(
            scopes.resolve(&env, site, Namespace::Value, &[at("C", 30)]),
            Ok(Resolution::Local(local))
        );
    }

    /// A module's own source may qualify its items with the leaf it was
    /// imported under; an import of another module under that leaf wins.
    #[test]
    fn own_leaf_qualifies_items_until_an_import_shadows_it() {
        let mut defs = DefTable::new();
        let mut scopes = Scopes::new();
        let meters = defs.mint_module(
            "hew.meters",
            &[std::path::PathBuf::from("/nonexistent/meters.hew")],
        );
        let other = defs.mint_module("other", &[std::path::PathBuf::from("/nonexistent/o.hew")]);
        let meter = declare(
            &mut defs,
            &mut scopes,
            meters,
            0..10,
            DeclarationKind::Type,
            "Meter",
            "hew.meters.Meter",
        );
        declare(
            &mut defs,
            &mut scopes,
            other,
            0..10,
            DeclarationKind::Type,
            "Meter",
            "other.Meter",
        );
        let env = TypeEnv::new();
        let site = ScopeSite {
            file: meters,
            span_file: 0,
            publish: false,
        };
        let path = [at("meters", 0), at("Meter", 7)];
        assert!(
            scopes.resolve(&env, site, Namespace::Type, &path).is_err(),
            "without the binding the leaf names nothing"
        );
        scopes.bind_own_leaf(meters, Symbol::intern("meters"));
        assert_eq!(
            scopes.resolve(&env, site, Namespace::Type, &path),
            Ok(Resolution::Nominal(NominalId::from_minted_declaration(
                meter
            )))
        );
        scopes.bind_import(
            meters,
            Symbol::intern("meters"),
            Binding::Module(other),
            ImportSite::new(meters, &(0..1)),
        );
        assert_ne!(
            scopes.resolve(&env, site, Namespace::Type, &path),
            Ok(Resolution::Nominal(NominalId::from_minted_declaration(
                meter
            ))),
            "an import under the same leaf shadows the module's own leaf"
        );
    }

    /// Hygiene: an identifier written by an
    /// expansion context resolves in the template's defining module and never
    /// sees the caller's locals; the same spelling in the source context
    /// resolves in the caller's module and sees them.
    #[test]
    fn expansion_context_resolves_in_its_defining_module() {
        let mut defs = DefTable::new();
        let mut scopes = Scopes::new();
        let ma = defs.mint_module("ma", &[std::path::PathBuf::from("/nonexistent/ma.hew")]);
        let root = defs
            .mint_root_module(&[std::path::PathBuf::from("/nonexistent/main.hew")])
            .expect("root");
        let ma_helper = declare(
            &mut defs,
            &mut scopes,
            ma,
            0..10,
            DeclarationKind::Function,
            "helper",
            "ma.helper",
        );
        let root_helper = declare(
            &mut defs,
            &mut scopes,
            root,
            0..10,
            DeclarationKind::Function,
            "helper",
            "helper",
        );
        let ctx1 = scopes.contexts_mut().mint(SyntaxContext::ROOT, ma);
        assert_eq!(scopes.contexts().len(), 2);

        let mut env = TypeEnv::new();
        env.define_with_span(Ident::new("v"), Ty::I64, false, 40..41);
        let local = env.lookup_ref(Ident::new("v")).expect("local").id;
        let site = ScopeSite {
            file: root,
            span_file: 0,
            publish: true,
        };

        let caller_v = [(Ident::new("v"), 50..51)];
        assert_eq!(
            scopes.resolve(&env, site, Namespace::Value, &caller_v),
            Ok(Resolution::Local(local))
        );
        let template_v = [(
            Ident {
                name: Symbol::intern("v"),
                ctx: ctx1,
            },
            60..61,
        )];
        assert!(
            scopes
                .resolve(&env, site, Namespace::Value, &template_v)
                .is_err(),
            "a template identifier must not capture a caller local"
        );

        let caller_helper = [at("helper", 70)];
        assert_eq!(
            scopes.resolve(&env, site, Namespace::Value, &caller_helper),
            Ok(Resolution::Def(root_helper))
        );
        let template_helper = [(
            Ident {
                name: Symbol::intern("helper"),
                ctx: ctx1,
            },
            80..86,
        )];
        assert_eq!(
            scopes.resolve(&env, site, Namespace::Value, &template_helper),
            Ok(Resolution::Def(ma_helper))
        );
    }

    /// A module is reached through its import binding and its items through
    /// the module; a module is never visible transitively, and a segment
    /// past an item that has no such member is reported by position.
    #[test]
    fn qualified_paths_walk_module_items_and_members() {
        let mut defs = DefTable::new();
        let mut scopes = Scopes::new();
        let ma = defs.mint_module("ma", &[std::path::PathBuf::from("/nonexistent/ma.hew")]);
        let mb = defs.mint_module("mb", &[std::path::PathBuf::from("/nonexistent/mb.hew")]);
        let root = defs
            .mint_root_module(&[std::path::PathBuf::from("/nonexistent/main.hew")])
            .expect("root");
        let shape = declare(
            &mut defs,
            &mut scopes,
            ma,
            0..10,
            DeclarationKind::Type,
            "Shape",
            "ma.Shape",
        );
        declare(
            &mut defs,
            &mut scopes,
            mb,
            0..10,
            DeclarationKind::Type,
            "X",
            "mb.X",
        );
        let shape_nominal = NominalId::from_minted_declaration(shape);
        let shape_head = TypeHead::of_declaration(&defs, shape_nominal);
        scopes.declare_member(
            shape,
            Symbol::intern("Circle"),
            Resolution::Variant(shape_head, 0),
        );
        scopes.bind_import(
            root,
            Symbol::intern("ma"),
            Binding::Module(ma),
            ImportSite::new(root, &(0..1)),
        );
        scopes.bind_import(
            ma,
            Symbol::intern("mb"),
            Binding::Module(mb),
            ImportSite::new(ma, &(0..1)),
        );
        let env = TypeEnv::new();
        let site = ScopeSite {
            file: root,
            span_file: 0,
            publish: true,
        };

        let path = [at("ma", 0), at("Shape", 3)];
        assert_eq!(
            scopes.resolve(&env, site, Namespace::Type, &path),
            Ok(Resolution::Nominal(shape_nominal))
        );
        assert_eq!(
            scopes.resolutions().get(&SpanKey::in_module(&(0..2), 0)),
            Some(&Resolution::Module(ma))
        );
        let variant = [at("ma", 20), at("Shape", 23), at("Circle", 29)];
        assert_eq!(
            scopes.resolve(&env, site, Namespace::Value, &variant),
            Ok(Resolution::Variant(shape_head, 0))
        );
        let transitive = [at("mb", 40), at("X", 43)];
        assert_eq!(
            scopes.resolve(&env, site, Namespace::Type, &transitive),
            Err(Unresolved {
                segment: 0,
                name: Ident::new("mb"),
                span: 40..42,
            })
        );
        let chain = [at("ma", 50), at("Shape", 53), at("area", 59)];
        let (resolution, rest) = scopes
            .resolve_prefix(&env, site, Namespace::Value, &chain)
            .expect("prefix");
        assert_eq!(resolution, Resolution::Nominal(shape_nominal));
        assert_eq!(rest.len(), 1);
    }

    /// A user trait spelled like a predicate takes the name in its module
    /// scope; the predicate stays reachable from modules that declare none.
    #[test]
    fn module_items_shadow_prelude_predicates() {
        let mut defs = DefTable::new();
        let mut scopes = Scopes::new();
        let root = defs
            .mint_root_module(&[std::path::PathBuf::from("/nonexistent/main.hew")])
            .expect("root");
        let other = defs.mint_module("other", &[std::path::PathBuf::from("/nonexistent/o.hew")]);
        let user_send = declare(
            &mut defs,
            &mut scopes,
            root,
            0..10,
            DeclarationKind::Trait,
            "Send",
            "Send#user",
        );
        let env = TypeEnv::new();
        let send = [at("Send", 0)];
        assert_eq!(
            scopes.resolve(
                &env,
                ScopeSite {
                    file: root,
                    span_file: 0,
                    publish: true,
                },
                Namespace::Type,
                &send
            ),
            Ok(Resolution::Def(user_send))
        );
        assert_eq!(
            scopes.resolve(
                &env,
                ScopeSite {
                    file: other,
                    span_file: 1,
                    publish: true,
                },
                Namespace::Type,
                &send
            ),
            Ok(Resolution::Def(DefTable::predicate(Predicate::Send)))
        );
    }

    /// A generic binder shadows a nominal of the same spelling in type
    /// position and is invisible in value position (rule R6).
    #[test]
    fn type_params_shadow_nominals_in_type_position_only() {
        let mut defs = DefTable::new();
        let mut scopes = Scopes::new();
        let root = defs
            .mint_root_module(&[std::path::PathBuf::from("/nonexistent/main.hew")])
            .expect("root");
        let nominal = declare(
            &mut defs,
            &mut scopes,
            root,
            0..10,
            DeclarationKind::Type,
            "T",
            "T",
        );
        let function = declare(
            &mut defs,
            &mut scopes,
            root,
            20..40,
            DeclarationKind::Function,
            "g",
            "g",
        );
        let param = TypeParamId::new(function, 0);
        scopes.declare_type_parameters(root, function, 20..40, [(Ident::new("T"), 0..0)]);
        let env = TypeEnv::new();
        let site = ScopeSite {
            file: root,
            span_file: 0,
            publish: true,
        };
        let t = [at("T", 25)];
        assert_eq!(
            scopes.resolve(&env, site, Namespace::Type, &t),
            Ok(Resolution::Param(param))
        );
        assert_eq!(
            scopes.resolve(&env, site, Namespace::Value, &t),
            Ok(Resolution::Nominal(NominalId::from_minted_declaration(
                nominal
            )))
        );
        let t = [at("T", 45)];
        assert_eq!(
            scopes.resolve(&env, site, Namespace::Type, &t),
            Ok(Resolution::Nominal(NominalId::from_minted_declaration(
                nominal
            )))
        );
    }

    #[test]
    fn lexical_type_parameters_preserve_nesting_files_and_hygiene() {
        let mut defs = DefTable::new();
        let mut scopes = Scopes::new();
        let outer_file = defs.mint_module("outer", &[]);
        let other_file = defs.mint_module("other", &[]);
        let owners: Vec<_> = [
            ("outer", outer_file),
            ("inner", outer_file),
            ("other", other_file),
            ("generated", outer_file),
        ]
        .into_iter()
        .enumerate()
        .map(|(index, (name, file))| {
            declare(
                &mut defs,
                &mut scopes,
                file,
                index..index + 1,
                DeclarationKind::Function,
                name,
                name,
            )
        })
        .collect();
        let name = Ident::new("T");
        let generated = Ident {
            ctx: scopes.contexts_mut().mint(SyntaxContext::ROOT, outer_file),
            ..name
        };
        scopes.declare_type_parameters(outer_file, owners[0], 0..100, [(name, 0..0)]);
        scopes.declare_type_parameters(outer_file, owners[1], 20..40, [(name, 0..0)]);
        scopes.declare_type_parameters(other_file, owners[2], 20..40, [(name, 0..0)]);
        scopes.declare_type_parameters(outer_file, owners[3], 20..40, [(generated, 0..0)]);

        for (file, span, spelling, owner) in [
            (outer_file, 10..11, name, owners[0]),
            (outer_file, 25..26, name, owners[1]),
            (other_file, 25..26, name, owners[2]),
            (outer_file, 25..26, generated, owners[3]),
            (outer_file, 35..45, name, owners[0]),
        ] {
            assert_eq!(
                scopes.source_type_parameter(file, &span, spelling),
                Some(TypeParamId::new(owner, 0))
            );
        }
        assert_eq!(
            scopes.source_type_parameter(other_file, &(45..46), name),
            None
        );
        assert_eq!(
            scopes.source_type_parameter(outer_file, &(25..25), name),
            None
        );
    }
}
