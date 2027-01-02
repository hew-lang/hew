//! Normalize machine evaluators into ordinary declarations before checking.
//!
//! Selection, output collection and candidate construction are local value
//! operations. The generated step's provenance requests staged receiver
//! replacement through the ordinary checked method-call contract.

#![cfg_attr(
    target_pointer_width = "64",
    expect(
        clippy::result_large_err,
        reason = "normalization uses the shared checker diagnostic value"
    )
)]

use rustc_hash::FxHashMap as HashMap;
use std::path::PathBuf;
use std::sync::Arc;

use hew_parser::ast::{
    Block, CallArg, ContextVariantExpr, ContextVariantPattern, ContextVariantRecord,
    DeclarationOrigin, Expr, FieldLabel, FnDecl, Ident, IntRadix, Item, Literal, MachineDecl,
    MachineEvent, MachineState, MachineTransition, MachineTransitionBodyForm, MachineTrigger,
    MatchArm, NominalPatternPayload, Path, Pattern, PatternField, Program, ResourceMarker, Span,
    Spanned, Stmt, StringPart, TypeBodyItem, TypeDecl, TypeDeclKind, TypeExpr, VariantDecl,
    VariantKind, Visibility,
};

use super::machine_hierarchy::{Hierarchy, NodeId};

mod configuration;
mod defaults;
mod history;
mod interfaces;
mod observation;
#[cfg(feature = "verify-machines")]
mod verification;
use crate::error::{TypeError, TypeErrorKind};
#[cfg(feature = "verify-machines")]
pub use verification::statistics as machine_verification_statistics;

/// The program the checker checks and HIR lowers when the compiler writes
/// declarations of its own into it, with diagnostic provenance for the
/// generated nodes. Original top-level items keep their declaration ordinal
/// and span.
#[derive(Debug, Clone)]
pub struct NormalizedProgram {
    pub program: Program,
    /// One checked hierarchy per physical machine declaration, shared by imports.
    pub hierarchies: HashMap<ExpansionKey, Hierarchy>,
    pub source_origins: Arc<SourceSpanOrigins>,
    /// Authored payloads, before inheritance and companion span replacement.
    pub(super) payloads: Vec<MachinePayloads>,
    /// The generated `let` of every copy of a transition head binding, keyed
    /// by its pattern span: the binding's identity (one per authored head
    /// name, shared by the guard and body copies of every rule and arm it is
    /// flattened and inlined into) and its name.
    pub head_bindings: HashMap<Span, (usize, Ident)>,
    /// Generated body ranges for the plain and observed evaluator of each machine.
    evaluator_pairs: Vec<(Span, Span)>,
    /// The expansion context the implied Display impls name `Display` in.
    pub implied_context: Option<hew_parser::ast::SyntaxContext>,
    /// Each fresh span of a payload type copied from `events { .. }` or
    /// `emits { .. }` into its generated enum, with the span it was written
    /// at. The checker publishes the copy's facts at the written span too.
    pub authored_payload_spans: HashMap<Span, Span>,
    /// Each generated variant of a machine's state, region and event enums,
    /// by its span, with the authored names it carries the identity of.
    pub authored_variants: HashMap<Span, AuthoredVariant>,
}

#[derive(Debug, Clone)]
pub(super) struct MachinePayloads {
    pub state_variant: Span,
    pub fields: Vec<PayloadField>,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub(super) struct PayloadField {
    pub variant: Span,
    pub category: &'static str,
    pub owner: Ident,
    pub name: Ident,
    pub span: Span,
}

impl MachinePayloads {
    fn collect(
        machine: &MachineDecl,
        states: &TypeDecl,
        regions: &[TypeDecl],
        events: &TypeDecl,
        outputs: &TypeDecl,
    ) -> Self {
        // Inherited fields appear in several generated variants. Keep one
        // checked occurrence and the owner that actually declared the field.
        let mut owners: HashMap<_, _> = machine
            .states
            .iter()
            .map(|s| (s.name, &s.fields))
            .chain(machine.composite_groups.iter().map(|s| (s.name, &s.fields)))
            .flat_map(|(name, fields)| fields.iter().map(move |(_, ty)| (ty.1.clone(), name)))
            .collect();
        let mut fields = Vec::new();
        let enums = std::iter::once(states)
            .chain(regions)
            .map(|decl| ("state", decl))
            .chain([("event", events), ("output", outputs)]);
        for (category, decl) in enums {
            for item in &decl.body {
                let TypeBodyItem::Variant(variant) = item else {
                    continue;
                };
                let VariantKind::Struct(members) = &variant.kind else {
                    continue;
                };
                for (name, (_, span)) in members {
                    let owner = if category == "state" {
                        let Some(owner) = owners.remove(span) else {
                            continue;
                        };
                        owner
                    } else {
                        variant.name
                    };
                    fields.push(PayloadField {
                        variant: variant.span.clone(),
                        category,
                        owner,
                        name: *name,
                        span: span.clone(),
                    });
                }
            }
        }
        Self {
            state_variant: variant_spans(states)
                .next()
                .expect("checked machine has a state"),
            fields,
        }
    }
}

/// The authored declaration a generated machine variant stands for and the
/// written names that refer to it: transition heads, and state names in
/// bodies, guards and hooks, which normalization rewrites into generated
/// constructors. All spans are in the machine's own source file.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct AuthoredVariant {
    /// The authored `state`, `events` entry or compound declaration.
    pub declaration: Span,
    /// Each written state or event name that names this variant.
    pub uses: Vec<Span>,
    /// Each written machine name that qualifies a state path (`Door.Shut`).
    /// Recorded on a variant of the machine's own state enum, whose owner is
    /// the machine.
    pub owner_uses: Vec<Span>,
}

impl AuthoredVariant {
    fn add(spans: &mut Vec<Span>, span: Span) {
        if !span.is_empty() && !spans.contains(&span) {
            spans.push(span);
        }
    }
}

impl NormalizedProgram {
    /// Allocate checked invocations after nested generated signatures as well
    /// as top-level declarations, preserving their distinct semantic keys.
    pub(super) fn next_free_span(&self) -> usize {
        self.source_origins
            .source_spans
            .keys()
            .chain(
                self.source_origins
                    .implied_displays
                    .iter()
                    .map(|(span, _)| span),
            )
            .map(|span| span.end + 1)
            .max()
            .unwrap_or(0)
            .max(next_free_span(&self.program))
    }

    /// `machines` (or the source program, when no machine expanded) with the
    /// implied Display impls written in.
    pub(super) fn with_error_displays(
        machines: Option<&Self>,
        displays: super::error_display::ErrorDisplays,
    ) -> Self {
        Self {
            program: displays.program,
            hierarchies: machines.map(|m| m.hierarchies.clone()).unwrap_or_default(),
            source_origins: Arc::new(SourceSpanOrigins {
                source_spans: machines
                    .map(|m| m.source_origins.source_spans.clone())
                    .unwrap_or_default(),
                implied_displays: machines
                    .into_iter()
                    .flat_map(|m| m.source_origins.implied_displays.iter().cloned())
                    .chain(displays.origins)
                    .collect(),
            }),
            payloads: machines.map(|m| m.payloads.clone()).unwrap_or_default(),
            head_bindings: machines
                .map(|m| m.head_bindings.clone())
                .unwrap_or_default(),
            evaluator_pairs: machines
                .map(|m| m.evaluator_pairs.clone())
                .unwrap_or_default(),
            implied_context: Some(displays.context),
            authored_payload_spans: machines
                .map(|m| m.authored_payload_spans.clone())
                .unwrap_or_default(),
            authored_variants: machines
                .map(|m| m.authored_variants.clone())
                .unwrap_or_default(),
        }
    }

    /// Report each head binding once, not once per copy. An unused-variable
    /// warning stands only when no copy is read (a name the guard reads and
    /// the body does not, or the reverse, is used); any other diagnostic on a
    /// copy is kept once per binding.
    pub(super) fn merge_head_binding_diagnostics(
        &self,
        errors: &mut Vec<TypeError>,
        warnings: &mut Vec<TypeError>,
    ) {
        if self.head_bindings.is_empty() {
            return;
        }
        let mut copies: HashMap<usize, usize> = HashMap::default();
        for (binding, _) in self.head_bindings.values() {
            *copies.entry(*binding).or_default() += 1;
        }
        let mut unused: HashMap<usize, usize> = HashMap::default();
        for warning in warnings.iter() {
            if warning.kind == TypeErrorKind::UnusedVariable {
                if let Some((binding, _)) = self.head_bindings.get(&warning.span) {
                    *unused.entry(*binding).or_default() += 1;
                }
            }
        }
        let mut reported = rustc_hash::FxHashSet::default();
        let mut keep = |diagnostic: &mut TypeError| {
            let Some((binding, name)) = self.head_bindings.get(&diagnostic.span) else {
                return true;
            };
            if diagnostic.kind == TypeErrorKind::UnusedVariable {
                if unused.get(binding) != copies.get(binding) {
                    return false;
                }
                // A head name must name a payload field, so `_name` is no fix.
                diagnostic.suggestions = vec![format!("remove `{name}` from the rule head")];
            }
            reported.insert((
                *binding,
                diagnostic.kind.as_kind_str(),
                diagnostic.message.clone(),
            ))
        };
        errors.retain_mut(&mut keep);
        warnings.retain_mut(&mut keep);
    }

    /// Merge only matching diagnostics produced by the two copies of the same
    /// evaluator. Matching is one-to-one so repeated authored errors remain
    /// repeated, and diagnostics unique to either generated body are retained.
    pub(super) fn merge_evaluator_diagnostics(&self, diagnostics: &mut Vec<TypeError>) {
        let mut remove = vec![false; diagnostics.len()];
        for (plain, observed) in &self.evaluator_pairs {
            for diagnostic in diagnostics.iter() {
                if !plain.contains(&diagnostic.span.start) {
                    continue;
                }
                let Some(source) = self.source_span(&diagnostic.span) else {
                    continue;
                };
                if let Some((other_index, _)) = diagnostics.iter().enumerate().find(|(i, other)| {
                    !remove[*i]
                        && observed.contains(&other.span.start)
                        && self.source_span(&other.span) == Some(source)
                        && diagnostic.kind == other.kind
                        && diagnostic.message == other.message
                        && diagnostic.severity == other.severity
                        && diagnostic.source_module == other.source_module
                        && diagnostic.suggestions == other.suggestions
                        && diagnostic.notes == other.notes
                }) {
                    remove[other_index] = true;
                }
            }
        }
        let mut index = 0;
        diagnostics.retain(|_| {
            let keep = !remove[index];
            index += 1;
            keep
        });
    }

    /// The source span a diagnostic at `span` in a generated node reports at.
    pub(super) fn source_span(&self, span: &Span) -> Option<&Span> {
        self.source_origins.source_span(span)
    }
}

/// Authored source attribution for compiler-generated nodes. Semantic span
/// identities remain unchanged; diagnostics and debug consumers project them
/// through this shared map only when reporting a source location.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct SourceSpanOrigins {
    pub(super) source_spans: HashMap<Span, Span>,
    /// Generated impl extents and their authored type declarations.
    pub(super) implied_displays: Vec<(Span, Span)>,
}

impl SourceSpanOrigins {
    /// Resolve a generated span to its authored origin, if it has one.
    ///
    /// # Panics
    /// Panics if generated source origins contain a cycle.
    #[must_use]
    pub fn source_span(&self, span: &Span) -> Option<&Span> {
        let direct_origin = |span: &Span| {
            self.source_spans.get(span).or_else(|| {
                self.implied_displays
                    .iter()
                    .find(|(range, _)| range.start <= span.start && span.end <= range.end)
                    .map(|(_, origin)| origin)
            })
        };
        let mut origin = direct_origin(span)?;
        let mut remaining = self.source_spans.len() + self.implied_displays.len();
        // A default provider can originate in an already generated machine
        // node. Reporting consumers need the authored endpoint of that chain.
        while let Some(parent) = direct_origin(origin) {
            assert!(remaining > 0, "generated source origins must be acyclic");
            remaining -= 1;
            origin = parent;
        }
        Some(origin)
    }
}

/// Machine shells, defaults and implied displays need stable spans even
/// when an unrelated module has a longer file or expands more declarations.
/// Each half of this region is partitioned by the library inventory.
/// Mandatory and deferred call-site defaults occupy the upper two regions.
pub(super) fn generated_range(
    files: &hew_parser::module::LibraryFiles,
    slot: usize,
    displays: bool,
) -> std::ops::Range<usize> {
    const SPACE: usize = 1 << 28;
    let width = SPACE / files.reserved().next_power_of_two();
    let start = if displays { 2 * SPACE } else { SPACE } + width * slot;
    start..start + width
}

/// Expand machine declarations through the same checked hierarchy used by compilation.
///
/// # Errors
/// Returns source diagnostics for invalid machine declarations or transition relations.
///
/// # Panics
/// Panics if cloned modules or their per-item source provenance violate the
/// normalization invariants.
pub fn normalize(program: &Program) -> Result<Option<Arc<NormalizedProgram>>, Vec<TypeError>> {
    normalize_over(program, None, None)
}

#[expect(
    clippy::too_many_lines,
    reason = "normalize physical modules while preserving source and expansion provenance"
)]
pub(super) fn normalize_over(
    program: &Program,
    base: Option<&NormalizedProgram>,
    library: Option<&hew_parser::module::LibraryFiles>,
) -> Result<Option<Arc<NormalizedProgram>>, Vec<TypeError>> {
    let requires_normalization = |(item, _): &Spanned<Item>| {
        matches!(item, Item::Machine(_)) || matches!(item, Item::Actor(actor) if actor.is_interface)
    };
    let contains_declaration = program.items.iter().any(requires_normalization)
        || program.module_graph.as_ref().is_some_and(|graph| {
            graph
                .modules
                .values()
                .any(|module| module.items.iter().any(requires_normalization))
        });
    if base.is_none() && !contains_declaration && !defaults::contains_defaults(program) {
        return Ok(None);
    }
    let mut builder = Builder {
        next_span: next_free_span(program).max(base.map_or(0, NormalizedProgram::next_free_span)),
        source_spans: HashMap::default(),
        origin: 0..0,
        expansions: HashMap::default(),
        payloads: Vec::new(),
        hierarchies: HashMap::default(),
        head_bindings: HashMap::default(),
        evaluator_pairs: Vec::new(),
        head_binding_ids: HashMap::default(),
        expansion: 0,
        configuration_types: HashMap::default(),
        configuration_hierarchy: None,
        configuration_root: None,
        initializing: false,
        history_slots: Vec::new(),
        history_target: None,
        history_sites: Vec::new(),
        authored_payload_spans: HashMap::default(),
        copying_authored_payloads: false,
        authored_variants: HashMap::default(),
        node_variants: HashMap::default(),
        synthesized_body: None,
    };
    if let Some(base) = base {
        builder
            .source_spans
            .clone_from(&base.source_origins.source_spans);
        builder.hierarchies.clone_from(&base.hierarchies);
        builder.head_bindings.clone_from(&base.head_bindings);
        builder.payloads.clone_from(&base.payloads);
        builder.evaluator_pairs.clone_from(&base.evaluator_pairs);
        builder
            .authored_payload_spans
            .clone_from(&base.authored_payload_spans);
        builder
            .authored_variants
            .clone_from(&base.authored_variants);
    }
    let mut normalized = program.clone();
    let root_sources = program
        .module_graph
        .as_ref()
        .map(|graph| item_sources(graph, &graph.root))
        .unwrap_or_default();
    let (root_items, root_origins) =
        builder.items(&program.items, &root_sources, "(root)", None)?;
    normalized.items = root_items;
    if let Some(graph) = &mut normalized.module_graph {
        for (id, module) in &mut graph.modules {
            if *id != graph.root {
                if let Some(library) = base
                    .and_then(|base| base.program.module_graph.as_ref())
                    .filter(|g| g.modules.contains_key(id))
                {
                    module.items = Arc::clone(&library.modules[id].items);
                    if let Some(sources) = library.item_sources.get(&id.dotted()) {
                        graph.item_sources.insert(id.dotted(), sources.clone());
                    }
                    continue;
                }
            }
            let old_items = &program
                .module_graph
                .as_ref()
                .expect("graph cloned above")
                .modules[id]
                .items;
            // Only rewrite modules that generate declarations.
            if !old_items.iter().any(|(item, _)| {
                matches!(item, Item::Machine(_))
                    || defaults::has(item)
                    || matches!(item, Item::Trait(_))
            }) {
                continue;
            }
            let old_len = old_items.len();
            let sources = graph
                .item_sources
                .get(&id.dotted())
                .cloned()
                .unwrap_or_else(|| {
                    module
                        .items
                        .iter()
                        .filter_map(|_| module.source_paths.first().cloned())
                        .collect()
                });
            let (items, origins) = if *id == graph.root && same_item_list(old_items, &program.items)
            {
                (normalized.items.clone(), root_origins.clone())
            } else {
                let source_module = (*id != graph.root).then(|| id.dotted());
                let range = library.and_then(|files| {
                    Some(generated_range(
                        files,
                        files.slot(module.source_paths.first()?)?,
                        false,
                    ))
                });
                if let Some(range) = &range {
                    builder.next_span = range.start;
                }
                let result =
                    builder.items(old_items, &sources, &id.dotted(), source_module.as_deref())?;
                if let Some(range) = range {
                    assert!(
                        builder.next_span <= range.end,
                        "generated declaration span range exhausted in {id:?}"
                    );
                }
                result
            };
            module.items = items.into();
            if let Some(sources) = graph.item_sources.get_mut(&id.dotted()) {
                let old_sources = sources.clone();
                *sources = origins
                    .into_iter()
                    .filter_map(|ordinal| {
                        old_sources
                            .get(ordinal)
                            .or_else(|| module.source_paths.first())
                            .cloned()
                    })
                    .collect();
                debug_assert_eq!(
                    sources.len(),
                    module.items.len(),
                    "machine source provenance must remain parallel to items (original {old_len})"
                );
            }
        }
    }
    let mut errors = Vec::new();
    project_modules(&mut normalized, |items, sources, owner| {
        if let Err(mut error) = interfaces::compose(items, sources, &mut builder) {
            error.source_module = owner;
            errors.push(error);
        }
    });
    if !errors.is_empty() {
        return Err(errors);
    }
    Ok(Some(Arc::new(NormalizedProgram {
        program: normalized,
        hierarchies: builder.hierarchies,
        source_origins: Arc::new(SourceSpanOrigins {
            source_spans: builder.source_spans,
            implied_displays: base
                .map(|b| b.source_origins.implied_displays.clone())
                .unwrap_or_default(),
        }),
        payloads: builder.payloads,
        head_bindings: builder.head_bindings,
        evaluator_pairs: builder.evaluator_pairs,
        implied_context: base.and_then(|b| b.implied_context),
        authored_payload_spans: builder.authored_payload_spans,
        authored_variants: builder.authored_variants,
    })))
}

/// The first position beyond authored items and every macro expansion.
pub(super) fn next_free_span(program: &Program) -> usize {
    program
        .items
        .iter()
        .map(|(_, span)| span.end)
        .chain(
            program
                .module_graph
                .iter()
                .flat_map(|graph| graph.modules.values())
                .flat_map(|module| module.items.iter().map(|(_, span)| span.end)),
        )
        .chain(
            program
                .expansions
                .expansions
                .iter()
                .map(|expansion| expansion.synthetic.end),
        )
        .max()
        .unwrap_or(0)
        + 1
}

/// Whether two item lists are the same declarations: the root module carries
/// the program's own items, while the synthetic root of a direct stdlib
/// compile does not. Spans and item kinds settle it. Structural equality
/// would recurse into every import's resolved body, and with a shared import
/// DAG the same bodies are compared once per path that reaches them.
pub(super) fn same_item_list(left: &[Spanned<Item>], right: &[Spanned<Item>]) -> bool {
    left.len() == right.len()
        && left
            .iter()
            .zip(right)
            .all(|((left_item, left_span), (right_item, right_span))| {
                left_span == right_span
                    && std::mem::discriminant(left_item) == std::mem::discriminant(right_item)
            })
}

/// Fresh spans for declaration parts copied into a generated declaration: a
/// span-keyed fact about the copy never lands on the original.
pub(super) trait FreshSpans {
    /// A fresh span for the copy of the node written at `copied`.
    fn fresh_span(&mut self, copied: &Span) -> Span;

    /// Give a copy of generic parameters and a where clause fresh spans
    /// inside the generated declaration, so their bounds name the
    /// declaration's own binders rather than the copied ones.
    fn refresh_generics(
        &mut self,
        type_params: Option<&mut Vec<hew_parser::ast::TypeParam>>,
        where_clause: Option<&mut hew_parser::ast::WhereClause>,
    ) {
        let mut bounds = Vec::new();
        for param in type_params.into_iter().flatten() {
            param.span = self.fresh_span(&param.span);
            bounds.extend(param.bounds.iter_mut());
        }
        let mut predicates = where_clause
            .into_iter()
            .flat_map(|clause| clause.predicates.iter_mut());
        let mut written: Vec<&mut hew_parser::ast::TraitBound> = bounds;
        for predicate in &mut predicates {
            self.refresh_type(&mut predicate.ty);
            written.extend(predicate.bounds.iter_mut());
        }
        for bound in written {
            for (_, span) in &mut bound.path.segments {
                *span = self.fresh_span(span);
            }
            for arg in bound.type_args.iter_mut().flatten() {
                self.refresh_type(arg);
            }
            for binding in &mut bound.assoc_type_bindings {
                self.refresh_type(&mut binding.ty);
            }
        }
    }

    /// Give a copied type expression fresh spans throughout.
    fn refresh_type(&mut self, ty: &mut Spanned<TypeExpr>) {
        self.refresh_type_parts(ty);
    }

    /// Walk children through `refresh_type` so an instantiation can replace
    /// a type parameter without reinterpreting the argument in its own scope.
    fn refresh_type_parts(&mut self, ty: &mut Spanned<TypeExpr>) {
        ty.1 = self.fresh_span(&ty.1);
        match &mut ty.0 {
            TypeExpr::Named { path, type_args } => {
                for (_, span) in &mut path.segments {
                    *span = self.fresh_span(span);
                }
                if let Some(args) = type_args {
                    for ty in args {
                        self.refresh_type(ty);
                    }
                }
            }
            TypeExpr::Tuple(types) => {
                for ty in types {
                    self.refresh_type(ty);
                }
            }
            TypeExpr::Option(ty) | TypeExpr::Slice(ty) | TypeExpr::Borrow(ty) => {
                self.refresh_type(ty);
            }
            TypeExpr::Result { ok, err }
            | TypeExpr::Fallible {
                success: ok,
                error: err,
            } => {
                self.refresh_type(ok);
                self.refresh_type(err);
            }
            TypeExpr::Array { element, .. }
            | TypeExpr::Pointer {
                pointee: element, ..
            } => self.refresh_type(element),
            TypeExpr::Function {
                params,
                return_type,
                ..
            } => {
                for ty in params {
                    self.refresh_type(&mut ty.ty);
                }
                self.refresh_type(return_type);
            }
            TypeExpr::ActorFn {
                params,
                return_type,
            } => {
                for ty in params {
                    self.refresh_type(ty);
                }
                self.refresh_type(return_type);
            }
            TypeExpr::QualifiedAssocPath(path) => {
                self.refresh_type(&mut path.base);
                for ty in path.trait_args.iter_mut().flatten() {
                    self.refresh_type(ty);
                }
            }
            TypeExpr::TraitObject(_) | TypeExpr::Infer => {}
        }
    }
}

impl FreshSpans for Builder {
    fn fresh_span(&mut self, copied: &Span) -> Span {
        let fresh = self.span();
        if self.copying_authored_payloads {
            self.authored_payload_spans
                .insert(fresh.clone(), copied.clone());
        }
        fresh
    }
}

type ExpansionKey = (Option<PathBuf>, String, Span, usize);
type VariantFields = (Ident, Vec<(Ident, Spanned<TypeExpr>)>);
type ExpandedItems = (Vec<Spanned<Item>>, Vec<usize>);

struct Builder {
    next_span: usize,
    source_spans: HashMap<Span, Span>,
    origin: Span,
    /// One expansion per physical declaration, shared by import projections.
    expansions: HashMap<ExpansionKey, Vec<Spanned<Item>>>,
    payloads: Vec<MachinePayloads>,
    hierarchies: HashMap<ExpansionKey, Hierarchy>,
    /// See [`NormalizedProgram::head_bindings`].
    head_bindings: HashMap<Span, (usize, Ident)>,
    evaluator_pairs: Vec<(Span, Span)>,
    /// One identity per authored head name: the expansion it belongs to and
    /// its span in the head. A wildcard-source rule is several rules after
    /// flattening, all carrying the same head.
    head_binding_ids: HashMap<(usize, Span), usize>,
    /// The machine expansion being built.
    expansion: usize,
    configuration_types: HashMap<Ident, (Ident, Vec<Ident>)>,
    configuration_hierarchy: Option<Arc<Hierarchy>>,
    configuration_root: Option<Spanned<Expr>>,
    initializing: bool,
    history_slots: Vec<history::HistorySlot>,
    history_target: Option<NodeId>,
    history_sites: Vec<Span>,
    /// See [`NormalizedProgram::authored_payload_spans`].
    authored_payload_spans: HashMap<Span, Span>,
    /// Whether fresh spans currently replace authored event or emit payloads.
    copying_authored_payloads: bool,
    /// See [`NormalizedProgram::authored_variants`].
    authored_variants: HashMap<Span, AuthoredVariant>,
    /// The generated variant span of each configuration node of the machine
    /// being built.
    node_variants: HashMap<NodeId, Span>,
    /// The span of a rule body the parser synthesized from the head's target
    /// (`=> T;`, `=> T { .. }`), while that body is rewritten: the head
    /// already publishes that name.
    synthesized_body: Option<Span>,
}

fn variant_spans(declaration: &TypeDecl) -> impl Iterator<Item = Span> + '_ {
    declaration.body.iter().filter_map(|item| match item {
        TypeBodyItem::Variant(variant) => Some(variant.span.clone()),
        TypeBodyItem::Field { .. } => None,
    })
}

fn machine_companion(machine: &MachineDecl, suffix: &str) -> Ident {
    Ident {
        name: hew_parser::ast::Symbol::intern(&format!("{}{suffix}", machine.name)),
        ctx: machine.name.ctx,
    }
}

fn machine_region_companion(machine: &MachineDecl, group: Ident, region: Ident) -> Ident {
    Ident {
        name: hew_parser::ast::Symbol::intern(&format!(
            "{}Region{}_{}{}_{}",
            machine.name,
            group.name.as_str().len(),
            group,
            region.name.as_str().len(),
            region
        )),
        ctx: machine.name.ctx,
    }
}

const OUTPUTS: &str = "_$machine_outputs";
const DISPOSITION: &str = "_$machine_disposition";
const RULE: &str = "_$machine_rule";
const INPUT: &str = "_$machine_input";
const CANDIDATE: &str = "_$machine_candidate";

impl Builder {
    fn span(&mut self) -> Span {
        let span = self.next_span..self.next_span + 1;
        self.next_span += 2;
        self.source_spans.insert(span.clone(), self.origin.clone());
        span
    }

    fn expr(&mut self, expr: Expr) -> Spanned<Expr> {
        (expr, self.span())
    }
    fn binary_expr(
        &mut self,
        op: hew_parser::ast::BinaryOp,
        left: Spanned<Expr>,
        right: Spanned<Expr>,
    ) -> Spanned<Expr> {
        let span = self.span();
        (Expr::binary(left, op, right, span.clone()), span)
    }
    fn stmt(&mut self, stmt: Stmt) -> Spanned<Stmt> {
        (stmt, self.span())
    }
    fn ident(&mut self, name: hew_parser::ast::Ident) -> Spanned<Expr> {
        self.expr(Expr::Ident(name))
    }
    fn field(&mut self, object: &str, name: &str) -> Spanned<Expr> {
        let object = self.ident(Ident::new(object));
        let field = (Ident::new(name), self.span());
        self.expr(Expr::FieldAccess {
            object: hew_parser::chain::Chain::new(object),
            field,
        })
    }
    fn ty(&mut self, name: hew_parser::ast::Ident) -> Spanned<TypeExpr> {
        let span = self.span();
        (
            TypeExpr::Named {
                path: Path::single(name, span.clone()),
                type_args: None,
            },
            span,
        )
    }
    fn block(&mut self, stmts: Vec<Spanned<Stmt>>, trailing: Spanned<Expr>) -> Spanned<Expr> {
        self.expr(Expr::Block(Block {
            stmts,
            trailing_expr: Some(Box::new(trailing)),
        }))
    }
    fn var(
        &mut self,
        name: impl std::fmt::Display,
        ty: Option<Spanned<TypeExpr>>,
        value: Spanned<Expr>,
    ) -> Spanned<Stmt> {
        let name_span = self.span();
        self.stmt(Stmt::Var {
            name: Ident::new(&name.to_string()),
            name_span,
            ty,
            value: Some(value),
        })
    }
    fn let_value(
        &mut self,
        name: hew_parser::ast::Ident,
        ty: Option<Spanned<TypeExpr>>,
        value: Spanned<Expr>,
    ) -> Spanned<Stmt> {
        let pattern = (Pattern::Identifier(name), self.span());
        self.stmt(Stmt::Let {
            pattern,
            ty,
            value: Some(value),
            else_block: None,
        })
    }
    fn variant(
        &mut self,
        name: Ident,
        fields: Vec<(Ident, Spanned<Expr>)>,
        field_labels: Vec<FieldLabel>,
    ) -> Spanned<Expr> {
        let name_span = self.span();
        self.expr(Expr::ContextVariant(ContextVariantExpr {
            name,
            name_span,
            record: (!fields.is_empty()).then_some(Box::new(ContextVariantRecord {
                fields,
                field_labels,
                base: None,
            })),
        }))
    }
    fn pattern(
        &mut self,
        name: Ident,
        fields: &[(Ident, Spanned<TypeExpr>)],
        prefix: &str,
    ) -> Spanned<Pattern> {
        let fields: Vec<_> = fields
            .iter()
            .map(|(name, _)| {
                let name_span = self.span();
                PatternField {
                    name: *name,
                    name_span,
                    pattern: Some((
                        Pattern::Identifier(Ident::new(&format!("{prefix}{name}"))),
                        self.span(),
                    )),
                }
            })
            .collect();
        // The generated pattern binds the fields its evaluator reads and
        // ends with `..`, so a field it leaves out, such as saved history,
        // is ignored by the ordinary pattern rule.
        let rest = Some(self.span());
        let name_span = self.span();
        (
            Pattern::ContextVariant(ContextVariantPattern {
                name,
                name_span,
                payload: (!fields.is_empty())
                    .then_some(NominalPatternPayload::Record { fields, rest }),
            }),
            self.span(),
        )
    }
    /// The staged machine value for `state`, spelled through the machine's own
    /// name. A contextual `.Variant` needs an expected type, and reading
    /// `state` or `self` in an unannotated `let` supplies none.
    fn state_value(&mut self, machine: &MachineDecl, state: &MachineState) -> Spanned<Expr> {
        let config_fields = self
            .configuration_types
            .get(&state.name)
            .map(|(_, fields)| fields.clone());
        let mut fields: Vec<_> = state
            .fields
            .iter()
            .filter(|(field, _)| {
                config_fields
                    .as_ref()
                    .is_none_or(|fields| fields.contains(field))
            })
            .map(|(name, _)| {
                (
                    *name,
                    self.ident(Ident::new(&format!("_$machine_state_{name}"))),
                )
            })
            .collect();
        self.carry_history(machine, state.name, &mut fields);
        self.qualified_variant(machine, state.name, fields)
    }

    fn qualified_variant(
        &mut self,
        machine: &MachineDecl,
        name: Ident,
        fields: Vec<(Ident, Spanned<Expr>)>,
    ) -> Spanned<Expr> {
        let owner = self
            .configuration_types
            .get(&name)
            .map_or(machine.name, |(owner, _)| *owner);
        self.enum_value(owner, name, fields)
    }

    fn enum_value(
        &mut self,
        owner: Ident,
        name: Ident,
        fields: Vec<(Ident, Spanned<Expr>)>,
    ) -> Spanned<Expr> {
        if fields.is_empty() {
            let object = self.ident(owner);
            let field = (name, self.span());
            return self.expr(Expr::FieldAccess {
                object: hew_parser::chain::Chain::new(object),
                field,
            });
        }
        let path = Path {
            segments: vec![(owner, self.span()), (name, self.span())],
        };
        self.expr(Expr::StructInit {
            path,
            fields,
            field_labels: Vec::new(),
            type_args: None,
            base: None,
        })
    }
    /// Bind every const parameter as an immutable `usize` local at the top of
    /// the generated `step`, so each inlined guard, transition body and hook
    /// names it like an ordinary value. The declared default is the value: a
    /// machine type annotation cannot spell const arguments, and
    /// `validate_relation` refuses a parameter that has no default.
    fn const_param_bindings(&mut self, machine: &MachineDecl) -> Vec<Spanned<Stmt>> {
        machine
            .const_params
            .iter()
            .filter_map(|param| {
                let default = param.default?;
                let ty = self.ty(Ident::new("usize"));
                let literal = self.expr(Expr::Literal(Literal::Integer {
                    value: i128::from(default),
                    radix: IntRadix::Decimal,
                }));
                Some(self.let_value(param.name, Some(ty), literal))
            })
            .collect()
    }

    /// A const parameter is a fixed machine-wide value, so a body binding of
    /// the same name would silently shade it for the rest of its block.
    fn refuse_const_shadow(
        &self,
        pattern: &Spanned<Pattern>,
        machine: &MachineDecl,
    ) -> Result<(), TypeError> {
        let mut names = Vec::new();
        collect_pattern_bindings(&pattern.0, &mut names);
        for name in names {
            self.refuse_const_shadow_name(name, machine)?;
        }
        Ok(())
    }

    fn refuse_const_shadow_name(
        &self,
        name: Ident,
        machine: &MachineDecl,
    ) -> Result<(), TypeError> {
        if machine.const_params.iter().any(|param| param.name == name) {
            return Err(self.error(format!(
                "`{name}` is a const parameter of machine `{}` and cannot be rebound in a machine body",
                machine.name
            )));
        }
        Ok(())
    }

    fn error(&self, message: impl Into<String>) -> TypeError {
        TypeError::new(
            TypeErrorKind::MachineDeclaration,
            self.origin.clone(),
            message.into(),
        )
    }

    /// `self` is the actor receiver. A machine body names its source state
    /// `state`, so the two spellings never both mean the source payload.
    fn self_refusal(&self) -> TypeError {
        self.error("E_MACHINE_SELF: `self` is not bound inside a machine body")
            .with_suggestion("inside a machine transition the source state is `state`")
    }

    fn items(
        &mut self,
        items: &[Spanned<Item>],
        sources: &[PathBuf],
        module: &str,
        source_module: Option<&str>,
    ) -> Result<ExpandedItems, Vec<TypeError>> {
        let mut result = items.to_vec();
        let mut origins: Vec<_> = (0..items.len()).collect();
        let mut companions = Vec::new();
        let mut errors = Vec::new();
        for (ordinal, (item, span)) in items.iter().enumerate() {
            let Item::Machine(machine) = item else {
                continue;
            };
            self.origin = span.clone();
            // Register the rejected state declaration through the ordinary
            // namespace authority, without bodies that would add cascades.
            if crate::ty::is_reserved_type_name(machine.name.name.as_str()) {
                let mut declaration = self.enum_decl(machine.name, &[], machine.visibility);
                declaration.origin = DeclarationOrigin::MachineState;
                result[ordinal] = (Item::TypeDecl(declaration), span.clone());
                continue;
            }
            let source = sources.get(ordinal).cloned();
            let context = if source.is_some() {
                String::new()
            } else {
                module.to_string()
            };
            let key = (
                source,
                context,
                span.clone(),
                if span.is_empty() { ordinal } else { 0 },
            );
            let expansion = self
                .expansions
                .get(&key)
                .cloned()
                .map_or_else(|| self.machine(machine, ordinal, &key), Ok);
            match expansion {
                Ok(mut generated) => {
                    self.expansions.insert(key, generated.clone());
                    // Replacing in place preserves every authored root's
                    // source occurrence, including the machine itself.
                    result[ordinal] = (generated.remove(0).0, span.clone());
                    origins.extend(std::iter::repeat_n(ordinal, generated.len()));
                    companions.extend(generated);
                }
                // A refusal in an imported module reports against that
                // module's source, not the root's.
                Err(error) => errors.push(match source_module {
                    Some(module) => error.with_source_module(module),
                    None => error,
                }),
            }
        }
        result.extend(companions);
        let original_len = result.len();
        for index in 0..original_len {
            self.origin = result[index].1.clone();
            let helpers = self.normalize_defaults(&mut result[index].0, &mut errors);
            origins.extend(std::iter::repeat_n(origins[index], helpers.len()));
            result.extend(helpers);
        }
        if errors.is_empty() {
            Ok((result, origins))
        } else {
            Err(errors)
        }
    }

    #[expect(
        clippy::too_many_lines,
        reason = "build ordinary declarations from one machine"
    )]
    fn machine(
        &mut self,
        machine: &MachineDecl,
        machine_ordinal: usize,
        key: &ExpansionKey,
    ) -> Result<Vec<Spanned<Item>>, TypeError> {
        self.expansion += 1;
        self.node_variants.clear();
        super::machine_control::validate(machine)?;
        let mut hierarchy = Hierarchy::check(machine)?;
        let resolved = hierarchy.resolve_relation(machine)?;
        let authored = machine;
        let machine = &resolved;
        if let Some(state) = machine
            .states
            .iter()
            .find(|state| state.name.name == hew_parser::ast::sym::EVENT)
        {
            return Err(TypeError::new(
                TypeErrorKind::DuplicateDefinition,
                state.span.clone(),
                format!(
                    "state `Event` conflicts with the event type `{}.Event`",
                    machine.name
                ),
            ));
        }
        self.validate_relation(machine, &hierarchy)?;
        #[cfg(feature = "verify-machines")]
        verification::verify_chart(authored, machine, &hierarchy);
        let params = if machine.type_params.is_empty() {
            None
        } else {
            Some(machine.type_params.clone())
        };
        self.configuration_types.clear();
        self.configuration_hierarchy = Some(Arc::new(hierarchy.clone()));
        self.history_slots = history::slots(machine, &hierarchy);
        for node in hierarchy.hook_nodes() {
            if !hierarchy
                .configurations(hierarchy.container(node))
                .contains(&node)
            {
                continue;
            }
            let name = hierarchy.name(machine, node);
            let config = self.configuration(machine, &hierarchy, node)?;
            let owner = if let Some(region) = hierarchy.container(node) {
                let group = hierarchy.parent(region).expect("region has a parent");
                machine_region_companion(
                    machine,
                    hierarchy.name(machine, group),
                    hierarchy.name(machine, region),
                )
            } else {
                machine.name
            };
            self.configuration_types.insert(
                name,
                (owner, config.fields.iter().map(|(name, _)| *name).collect()),
            );
        }
        let parallel_groups = hierarchy.parallel_groups(machine);
        let mut region_enums = Vec::new();
        let mut region_nodes = Vec::new();
        for group in &parallel_groups {
            let group_name = hierarchy.name(machine, *group);
            for region in hierarchy.group_regions(machine, *group) {
                let region_name = hierarchy.name(machine, region);
                let region_type = machine_region_companion(machine, group_name, region_name);
                let variants = hierarchy
                    .configurations(Some(region))
                    .into_iter()
                    .map(|node| {
                        self.configuration(machine, &hierarchy, node)
                            .map(|state| (state.name, state.fields))
                    })
                    .collect::<Result<Vec<_>, _>>()?;
                let mut declaration = self.enum_decl(region_type, &variants, machine.visibility);
                declaration.type_params.clone_from(&params);
                declaration.where_clause.clone_from(&machine.where_clause);
                region_enums.push(declaration);
                region_nodes.push(region);
            }
        }
        let mut state_variants = hierarchy
            .configurations(None)
            .into_iter()
            .map(|node| {
                self.configuration(machine, &hierarchy, node)
                    .map(|state| (state.name, state.fields))
            })
            .collect::<Result<Vec<_>, _>>()?;
        for (_, fields) in &mut state_variants {
            fields.extend(self.history_fields(machine));
        }
        let mut state_enum = self.enum_decl(machine.name, &state_variants, machine.visibility);
        self.mark_history_fields(&mut state_enum);
        state_enum.origin = DeclarationOrigin::MachineState;
        state_enum.type_params.clone_from(&params);
        state_enum.where_clause.clone_from(&machine.where_clause);
        let mut event_enum = self.enum_decl(
            machine_companion(machine, ".Event"),
            &machine
                .events
                .iter()
                .map(|event| (event.name, event.fields.clone()))
                .collect::<Vec<_>>(),
            machine.visibility,
        );
        event_enum.origin = DeclarationOrigin::MachineEventType {
            machine_start: self.origin.start,
            machine_end: self.origin.end,
            machine_ordinal,
        };
        event_enum.type_params.clone_from(&params);
        event_enum.where_clause.clone_from(&machine.where_clause);
        self.record_authored_variants(
            machine,
            &hierarchy,
            &state_enum,
            region_nodes.into_iter().zip(&region_enums),
            &event_enum,
        );
        let mut output_enum = self.enum_decl(
            machine_companion(machine, "Output"),
            &machine
                .emits
                .iter()
                .map(|event| (event.name, event.fields.clone()))
                .collect::<Vec<_>>(),
            machine.visibility,
        );
        output_enum.type_params.clone_from(&params);
        output_enum.where_clause.clone_from(&machine.where_clause);
        self.payloads.push(MachinePayloads::collect(
            authored,
            &state_enum,
            &region_enums,
            &event_enum,
            &output_enum,
        ));
        let disposition_enum = self.enum_decl(
            machine_companion(machine, "StepDisposition"),
            &[
                (Ident::new("Taken"), Vec::new()),
                (Ident::new("Ignored"), Vec::new()),
            ],
            machine.visibility,
        );
        let generic = if machine.type_params.is_empty() {
            String::new()
        } else {
            format!(
                "<{}>",
                machine
                    .type_params
                    .iter()
                    .map(|param| param.name.name.as_str())
                    .collect::<Vec<_>>()
                    .join(", ")
            )
        };
        // These shells contain only ordinary source syntax. All copied source
        // expressions are transformed below, with fresh node spans.
        let source = format!("type {name}Step{generic} {{ outputs: Vec<{name}Output{generic}>; disposition: {name}StepDisposition; input: string; rules: Vec<i64>; }} impl{generic} {name}{generic} {{ fn step(var self, event: {name}.Event{generic}, limit: i64 = 1024) -> Result<{name}Step{generic}, MachineStepError> {{}} fn state_name(self) -> string {{}} fn step_observed_with_limit(var self, event: {name}.Event{generic}, limit: i64, requested: Vec<{name}Scope>) -> Result<MachineObservedStep<{name}Step{generic}, {name}Scope, {name}Subtree{generic}>, MachineStepError> {{}} }} impl{generic} Machine for {name}{generic} {{ type Event = {name}.Event{generic}; type Step = {name}Step{generic}; type Scope = {name}Scope; type Subtree = {name}Subtree{generic}; fn step_info(self, report: {name}Step{generic}) -> MachineStepInfo {{}} }}", name = machine.name);
        // The shell is parsed at fresh offsets: a node it leaves unrefreshed
        // must not share a span with authored source or another shell.
        let shell_base = self.next_span;
        self.next_span += source.len() + 1;
        let mut contexts = hew_parser::macro_syntax::TokenContexts::default();
        let machine_names = [
            machine.name,
            machine_companion(machine, "Output"),
            machine_companion(machine, "Step"),
            machine_companion(machine, "StepDisposition"),
            machine_companion(machine, "Scope"),
            machine_companion(machine, "Subtree"),
        ];
        for (token, span) in hew_lexer::Lexer::new(&source) {
            if let hew_lexer::Token::Identifier(spelling) = token {
                if let Some(name) = machine_names
                    .iter()
                    .find(|name| name.name.as_str() == spelling)
                    .or_else(|| {
                        machine
                            .type_params
                            .iter()
                            .map(|param| &param.name)
                            .find(|name| name.name.as_str() == spelling)
                    })
                {
                    contexts.insert(shell_base + span.start..shell_base + span.end, name.ctx);
                }
            }
        }
        let parsed = hew_parser::parse_generated(
            &source,
            shell_base,
            Arc::new(contexts),
            hew_parser::macro_syntax::FragmentInputs::default(),
        );
        if !parsed.errors.is_empty() {
            return Err(self.error(format!(
                "could not normalize machine declarations: {:?}",
                parsed.errors
            )));
        }
        let mut shell = parsed.program.items.into_iter();
        let Item::TypeDecl(mut report) = shell.next().expect("report shell").0 else {
            unreachable!()
        };
        report.origin = DeclarationOrigin::MachineReport;
        report.visibility = machine.visibility;
        // The shell text spells the parameters without their bounds; the
        // declared bounds and where clause are the machine's, so the report
        // and the impl carry them verbatim.
        report.type_params.clone_from(&params);
        report.where_clause.clone_from(&machine.where_clause);
        let report_start = self.next_span;
        self.refresh_generics(report.type_params.as_mut(), report.where_clause.as_mut());
        self.refresh_type_decl(&mut report);
        let report_span = report_start..self.next_span;
        let impl_start = self.next_span;
        let Item::Impl(mut implementation) = shell.next().expect("impl shell").0 else {
            unreachable!()
        };
        implementation.type_params.clone_from(&params);
        implementation
            .where_clause
            .clone_from(&machine.where_clause);
        self.refresh_generics(
            implementation.type_params.as_mut(),
            implementation.where_clause.as_mut(),
        );
        self.refresh_type(&mut implementation.target_type);
        let step = &mut implementation.methods[0];
        step.origin = DeclarationOrigin::MachineStep;
        step.visibility = machine.visibility;
        // Shell-parser offsets are not source identities. The generated
        // budget literal belongs to this authored machine, just like its body.
        for param in &mut step.params {
            if let Some(default) = &mut param.default {
                *default = self.expr(default.0.clone());
            }
        }
        let plain_start = self.next_span;
        step.body = self.configuration_step(machine, &hierarchy, false)?;
        let plain_body = plain_start..self.next_span;
        self.refresh_signature(step);
        let state_name = &mut implementation.methods[1];
        state_name.origin = DeclarationOrigin::MachineCompanion;
        state_name.visibility = machine.visibility;
        let receiver = self.ident(Ident::new("self"));
        let arms = state_variants
            .iter()
            .map(|(name, fields)| {
                let pattern = self.pattern(*name, fields, "_$machine_in_");
                let body = self.expr(Expr::Literal(Literal::String(name.to_string())));
                MatchArm {
                    append_separator: None,
                    pattern,
                    guard: None,
                    body,
                }
            })
            .collect();
        let expression = self.expr(Expr::Match {
            scrutinee: Box::new(receiver),
            arms,
        });
        state_name.body = Block {
            stmts: Vec::new(),
            trailing_expr: Some(Box::new(expression)),
        };
        self.refresh_signature(state_name);
        let observed = &mut implementation.methods[2];
        observed.origin = DeclarationOrigin::MachineStep;
        observed.visibility = machine.visibility;
        observed.params[1].name = Ident::new(configuration::EVENT);
        let observed_start = self.next_span;
        observed.body = self.configuration_step(machine, &hierarchy, true)?;
        self.evaluator_pairs
            .push((plain_body, observed_start..self.next_span));
        self.refresh_signature(observed);
        let implementation_span = impl_start..self.next_span;
        let contract_start = self.next_span;
        let Item::Impl(mut contract) = shell.next().expect("machine trait shell").0 else {
            unreachable!("machine trait shell must be an impl")
        };
        contract.type_params.clone_from(&params);
        contract.where_clause.clone_from(&machine.where_clause);
        self.refresh_generics(
            contract.type_params.as_mut(),
            contract.where_clause.as_mut(),
        );
        self.refresh_type(&mut contract.target_type);
        for alias in &mut contract.type_aliases {
            alias.span = self.span();
            self.refresh_type(&mut alias.ty);
        }
        let info = &mut contract.methods[0];
        info.origin = DeclarationOrigin::MachineCompanion;
        info.visibility = machine.visibility;
        info.body = self.step_info_body();
        self.refresh_signature(info);
        let mut forwarding = implementation.methods[0].clone();
        for param in &mut forwarding.params {
            param.default = None;
            param.default_provider = None;
        }
        forwarding.origin = DeclarationOrigin::MachineCompanion;
        let receiver = self.ident(Ident::new("self"));
        let method = (Ident::new("step"), self.span());
        let event = self.ident(Ident::new("event"));
        let limit = self.ident(Ident::new("limit"));
        let call = self.expr(Expr::MethodCall {
            receiver: hew_parser::chain::Chain::new(receiver),
            method,
            args: vec![CallArg::Positional(event), CallArg::Positional(limit)],
        });
        forwarding.body = Block {
            stmts: Vec::new(),
            trailing_expr: Some(Box::new(call)),
        };
        self.refresh_signature(&mut forwarding);
        contract.methods.insert(0, forwarding);
        let mut observed = implementation.methods[2].clone();
        observed.origin = DeclarationOrigin::MachineCompanion;
        observed.params[1].name = Ident::new("event");
        observed.body = self.observed_forwarding();
        self.refresh_signature(&mut observed);
        contract.methods.push(observed);
        let contract_span = contract_start..self.next_span;
        let mut generated = vec![
            Item::TypeDecl(state_enum),
            Item::TypeDecl(event_enum),
            Item::TypeDecl(output_enum),
            Item::TypeDecl(disposition_enum),
            Item::TypeDecl(report),
            Item::Impl(implementation),
            Item::Impl(contract),
        ];
        let mut spans = Vec::new();
        for (index, item) in generated[..4].iter_mut().enumerate() {
            let start = self.next_span;
            // The state declaration retains the authored machine occurrence;
            // its field annotations retain that lexical binder scope too.
            if index != 0 {
                if let Item::TypeDecl(decl) = item {
                    self.refresh_generics(decl.type_params.as_mut(), decl.where_clause.as_mut());
                    // The event and output enums carry the payloads written
                    // in `events { .. }` and `emits { .. }`.
                    self.copying_authored_payloads = index <= 2;
                    self.refresh_type_decl(decl);
                    self.copying_authored_payloads = false;
                }
            }
            self.span();
            spans.push(start..self.next_span);
        }
        spans.extend([report_span, implementation_span, contract_span]);
        for mut declaration in region_enums {
            let start = self.next_span;
            self.refresh_generics(
                declaration.type_params.as_mut(),
                declaration.where_clause.as_mut(),
            );
            self.refresh_type_decl(&mut declaration);
            self.span();
            let span = start..self.next_span;
            self.source_spans.insert(span.clone(), self.origin.clone());
            generated.push(Item::TypeDecl(declaration));
            spans.push(span);
        }
        for mut declaration in self.history_declarations(machine, &hierarchy) {
            let start = self.next_span;
            self.refresh_generics(
                declaration.type_params.as_mut(),
                declaration.where_clause.as_mut(),
            );
            self.refresh_type_decl(&mut declaration);
            self.span();
            generated.push(Item::TypeDecl(declaration));
            spans.push(start..self.next_span);
        }
        for (item, span) in self.observation_declarations(machine, &hierarchy)? {
            generated.push(item);
            spans.push(span);
        }
        if machine.wire.is_some() {
            for item in &mut generated {
                if let Item::TypeDecl(declaration) = item {
                    self.wire_declaration(machine, declaration)?;
                }
            }
        }
        for span in &spans {
            self.source_spans.insert(span.clone(), self.origin.clone());
        }
        self.hierarchies.insert(key.clone(), hierarchy);
        Ok(generated.into_iter().zip(spans).collect())
    }

    /// Link each generated configuration and event variant to its authored
    /// declaration and to the state and event names the rules' heads write.
    fn record_authored_variants<'a>(
        &mut self,
        machine: &MachineDecl,
        hierarchy: &Hierarchy,
        state_enum: &TypeDecl,
        region_enums: impl Iterator<Item = (NodeId, &'a TypeDecl)>,
        event_enum: &TypeDecl,
    ) {
        self.node_variants.clear();
        let enums = std::iter::once((None, state_enum))
            .chain(region_enums.map(|(region, declaration)| (Some(region), declaration)));
        for (container, declaration) in enums {
            for (node, variant) in hierarchy
                .configurations(container)
                .into_iter()
                .zip(variant_spans(declaration))
            {
                self.node_variants.insert(node, variant.clone());
                self.authored_variants.insert(
                    variant,
                    AuthoredVariant {
                        declaration: hierarchy.span(machine, node),
                        ..AuthoredVariant::default()
                    },
                );
            }
        }
        for (event, variant) in machine.events.iter().zip(variant_spans(event_enum)) {
            let mut authored = AuthoredVariant {
                declaration: event.span.clone(),
                ..AuthoredVariant::default()
            };
            for rule in &machine.transitions {
                if rule.trigger == MachineTrigger::Event(event.name) {
                    AuthoredVariant::add(&mut authored.uses, rule.event_span.clone());
                }
            }
            self.authored_variants.insert(variant, authored);
        }
        for (index, rule) in machine.transitions.iter().enumerate() {
            let (source, _) = hierarchy.boundary(index);
            let heads = [
                (Some(source), &rule.source_path, &rule.source_spans),
                (
                    hierarchy.target(index),
                    &rule.target_path,
                    &rule.target_spans,
                ),
            ];
            for (node, path, spans) in heads {
                let Some(node) = node.filter(|_| !spans.is_empty()) else {
                    continue;
                };
                for (segment, span) in hierarchy
                    .segment_nodes(machine, node, path)
                    .into_iter()
                    .zip(spans)
                {
                    match segment {
                        Some(segment) => self.record_state_use(segment, span.clone()),
                        None => self.record_machine_use(hierarchy, node, span.clone()),
                    }
                }
            }
        }
    }

    /// The written span of the identifier expression being rewritten. An
    /// identifier expression's span can run on to the next token.
    fn written_ident(&self, name: Ident) -> Span {
        self.origin.start..self.origin.start + name.name.as_str().len()
    }

    /// Record a state name written in a body, guard, hook or initializer.
    /// The parser spans a body it synthesized from the head's target at the
    /// whole target path, which the head already publishes.
    fn record_written_state(&mut self, name: Ident, span: Span) {
        if self.synthesized_body.as_ref() == Some(&self.origin) {
            return;
        }
        if let Some(node) = self
            .configuration_hierarchy
            .as_ref()
            .and_then(|hierarchy| hierarchy.resolve(name, span.clone()).ok())
        {
            self.record_state_use(node, span);
        }
    }

    /// Record the machine name qualifying a state written in a body.
    fn record_written_machine(&mut self, state: Ident, span: Span) {
        if self.synthesized_body.as_ref() == Some(&self.origin) {
            return;
        }
        if let Some((hierarchy, node)) =
            self.configuration_hierarchy.clone().and_then(|hierarchy| {
                let node = hierarchy.resolve(state, span.clone()).ok()?;
                Some((hierarchy, node))
            })
        {
            self.record_machine_use(&hierarchy, node, span);
        }
    }

    /// Record a written name of a configuration state. A name with no
    /// generated variant of its own (a sequential compound, a region)
    /// carries no identity to publish.
    fn record_state_use(&mut self, node: NodeId, span: Span) {
        if let Some(authored) = self
            .node_variants
            .get(&node)
            .and_then(|variant| self.authored_variants.get_mut(variant))
        {
            AuthoredVariant::add(&mut authored.uses, span);
        }
    }

    /// Record a written machine name qualifying the path to `node`.
    fn record_machine_use(&mut self, hierarchy: &Hierarchy, node: NodeId, span: Span) {
        if let Some(authored) = hierarchy
            .configuration_path(node)
            .first()
            .and_then(|top| self.node_variants.get(top))
            .and_then(|variant| self.authored_variants.get_mut(variant))
        {
            AuthoredVariant::add(&mut authored.owner_uses, span);
        }
    }

    fn step_info_body(&mut self) -> Block {
        let input = self.field("report", "input");
        let rule = self.field("report", "rules");
        let scrutinee = self.field("report", "disposition");
        let arms = ["Taken", "Ignored"]
            .into_iter()
            .map(|name| {
                let pattern = self.pattern(Ident::new(name), &[], "");
                let body = self.variant(Ident::new(name), Vec::new(), Vec::new());
                MatchArm {
                    append_separator: None,
                    pattern,
                    guard: None,
                    body,
                }
            })
            .collect();
        let disposition = self.expr(Expr::Match {
            scrutinee: Box::new(scrutinee),
            arms,
        });
        let path = Path::single(Ident::new("MachineStepInfo"), self.span());
        let value = self.expr(Expr::StructInit {
            path,
            fields: vec![
                (Ident::new("input"), input),
                (Ident::new("rules"), rule),
                (Ident::new("disposition"), disposition),
            ],
            field_labels: Vec::new(),
            type_args: None,
            base: None,
        });
        Block {
            stmts: Vec::new(),
            trailing_expr: Some(Box::new(value)),
        }
    }

    fn enum_decl(
        &mut self,
        name: hew_parser::ast::Ident,
        variants: &[VariantFields],
        visibility: Visibility,
    ) -> TypeDecl {
        TypeDecl {
            origin: DeclarationOrigin::MachineCompanion,
            visibility,
            kind: TypeDeclKind::Enum,
            name,
            type_params: None,
            where_clause: None,
            body: variants
                .iter()
                .map(|(name, fields)| {
                    TypeBodyItem::Variant(VariantDecl {
                        name: *name,
                        implicit_fields: Vec::new(),
                        tag: None,
                        tag_explicit: false,
                        doc_comment: None,
                        span: self.span(),
                        kind: if fields.is_empty() {
                            VariantKind::Unit
                        } else {
                            VariantKind::Struct(fields.clone())
                        },
                    })
                })
                .collect(),
            doc_comment: None,
            wire: None,
            is_indirect: false,
            is_open: false,
            resource_marker: ResourceMarker::None,
            serial_case: None,
            is_opaque: false,
            repr_c: false,
            lang_item: None,
        }
    }

    /// Generated records and enums receive ordinary wire metadata. Assignment
    /// uses the parser's shared policy; every codec consumes the resulting
    /// declaration through the existing serial-layout and data-plan path.
    fn wire_declaration(
        &self,
        machine: &MachineDecl,
        declaration: &mut TypeDecl,
    ) -> Result<(), TypeError> {
        use hew_parser::ast::{WireFieldMeta, WireMetadata};
        let source = machine.wire.as_ref().expect("wire machine");
        let mut wire = WireMetadata {
            field_meta: Vec::new(),
            reserved: Vec::new(),
            version: source.version,
        };
        let fields = declaration
            .body
            .iter()
            .filter_map(|member| {
                if let TypeBodyItem::Field { name, .. } = member {
                    Some(*name)
                } else {
                    None
                }
            })
            .collect::<Vec<_>>();
        let tags = hew_parser::wire::assign_wire_numbers(&vec![None; fields.len()], &[], 1)
            .map_err(|error| self.error(format!("cannot assign wire field tags: {error:?}")))?;
        wire.field_meta = fields
            .into_iter()
            .zip(tags)
            .map(|(name, field_number)| WireFieldMeta {
                field_name: name.to_string(),
                field_number,
                field_number_explicit: false,
                is_optional: false,
                is_deprecated: false,
                is_repeated: false,
            })
            .collect();
        let explicit = declaration
            .body
            .iter()
            .filter_map(|member| {
                if let TypeBodyItem::Variant(variant) = member {
                    Some(variant.tag)
                } else {
                    None
                }
            })
            .collect::<Vec<_>>();
        let tags = hew_parser::wire::assign_wire_numbers(&explicit, &[], 0)
            .map_err(|error| self.error(format!("cannot assign wire variant tags: {error:?}")))?;
        for (variant, tag) in declaration
            .body
            .iter_mut()
            .filter_map(|member| {
                if let TypeBodyItem::Variant(variant) = member {
                    Some(variant)
                } else {
                    None
                }
            })
            .zip(tags)
        {
            variant.tag = Some(tag);
        }
        declaration.wire = Some(wire);
        Ok(())
    }

    fn validate_relation(
        &self,
        machine: &MachineDecl,
        hierarchy: &Hierarchy,
    ) -> Result<(), TypeError> {
        if machine.states.is_empty() || machine.events.is_empty() {
            return Err(self.error("a machine must declare a state and an input event"));
        }
        for param in &machine.const_params {
            if param.default.is_none() {
                return Err(self.error(format!(
                    "const parameter `{}` on machine `{}` needs a default value because \
                     machine type annotations do not accept const arguments",
                    param.name, machine.name
                )));
            }
        }
        // The generated declarations carry the machine's where clause, so a
        // predicate naming anything but a declared parameter would reach HIR
        // as an unlowerable impl shape instead of a machine diagnostic.
        for predicate in machine
            .where_clause
            .iter()
            .flat_map(|clause| &clause.predicates)
        {
            let declared = matches!(
                &predicate.ty.0,
                TypeExpr::Named { path, type_args: None }
                    if path.as_single().is_some_and(|name| machine.type_params.iter().any(|param| param.name == name))
            );
            if !declared {
                return Err(self.error(format!(
                    "where-clause predicate on machine `{}` must name a declared type parameter",
                    machine.name
                )));
            }
        }
        for transition in &machine.transitions {
            if let MachineTrigger::Event(name) = transition.trigger {
                if !machine.events.iter().any(|event| event.name == name) {
                    let span = if transition.event_span.is_empty() {
                        transition.span.clone()
                    } else {
                        transition.event_span.clone()
                    };
                    let mut error = TypeError::new(
                        TypeErrorKind::MachineDeclaration,
                        span,
                        format!("machine `{}` has no input event `{name}`", machine.name),
                    );
                    error.suggestions = crate::error::find_similar(
                        name.name.as_str(),
                        machine.events.iter().map(|event| event.name.name.as_str()),
                    );
                    return Err(error);
                }
            }
            for (state, spans) in [
                (transition.source_state, &transition.source_spans),
                (transition.target_state, &transition.target_spans),
            ] {
                if state.name != hew_parser::ast::sym::UNDERSCORE {
                    hierarchy.resolve(state, spans.last().unwrap_or(&transition.span).clone())?;
                }
            }
            if transition.target_state.name != hew_parser::ast::sym::UNDERSCORE
                && !returns_variant(
                    &transition.body.0,
                    transition.target_state,
                    transition.source_state,
                    machine,
                )
            {
                return Err(missing_target_refusal(transition, machine));
            }
            if let Some(refusal) = redundant_target_refusal(transition, machine) {
                return Err(refusal);
            }
        }
        for state in &machine.states {
            for event in &machine.events {
                let rules = hierarchy.rules_for(machine, state.name, event.name);
                let mut covered = false;
                let mut guarded = false;
                for index in rules {
                    let rule = &machine.transitions[index];
                    if covered {
                        return Err(self.error(format!(
                            "unreachable rule after the unconditional fallback for `{}` / `{}`",
                            state.name, event.name
                        )));
                    }
                    covered = rule.guard.is_none();
                    guarded |= rule.guard.is_some();
                }
                if !covered && !machine.has_default {
                    return Err(uncovered_pair_refusal(machine, state, event, guarded));
                }
            }
        }
        Ok(())
    }

    fn step_body_shell(&mut self, machine: &MachineDecl) -> Block {
        let element_ty = self.machine_ty(machine, "Output");
        let outputs_span = self.span();
        let outputs_ty = (
            TypeExpr::Named {
                path: Path::single(Ident::new("Vec"), outputs_span.clone()),
                type_args: Some(vec![element_ty]),
            },
            outputs_span,
        );
        let empty = self.expr(Expr::Array(Vec::new()));
        let outputs = self.var(OUTPUTS, Some(outputs_ty), empty);
        let disposition_ty = self.ty(machine_companion(machine, "StepDisposition"));
        let taken = self.variant(Ident::new("Ignored"), Vec::new(), Vec::new());
        let disposition = self.var(DISPOSITION, Some(disposition_ty), taken);
        let none = self.expr(Expr::Array(Vec::new()));
        let rule_ty = self.ty(Ident::new("i64"));
        let option_span = self.span();
        let rule_ty = (
            TypeExpr::Named {
                path: Path::single(Ident::new("Vec"), option_span.clone()),
                type_args: Some(vec![rule_ty]),
            },
            option_span,
        );
        let rule_binding = self.var(RULE, Some(rule_ty), none);
        let empty = self.expr(Expr::Literal(Literal::String(String::new())));
        let input_ty = self.ty(Ident::new("string"));
        let input_binding = self.var(INPUT, Some(input_ty), empty);
        let mut stmts = self.const_param_bindings(machine);
        stmts.extend([outputs, disposition, rule_binding, input_binding]);
        Block {
            stmts,
            trailing_expr: None,
        }
    }

    fn finish_step(&mut self, machine: &MachineDecl, shell: &mut Block, dispatch: Spanned<Expr>) {
        let state_ty = self.machine_ty(machine, "");
        let candidate = self.let_value(Ident::new(CANDIDATE), Some(state_ty), dispatch);
        // Construct the report before changing the candidate receiver, so
        // ordinary candidate/output failure cleanup precedes any commit.
        let output_value = self.ident(Ident::new(OUTPUTS));
        let disposition_value = self.ident(Ident::new(DISPOSITION));
        let input_value = self.ident(Ident::new(INPUT));
        let rule_value = self.ident(Ident::new(RULE));
        let report_path = Path::single(machine_companion(machine, "Step"), self.span());
        let report = self.expr(Expr::StructInit {
            path: report_path,
            fields: vec![
                (Ident::new("outputs"), output_value),
                (Ident::new("disposition"), disposition_value),
                (Ident::new("input"), input_value),
                (Ident::new("rules"), rule_value),
            ],
            field_labels: Vec::new(),
            type_args: None,
            base: None,
        });
        let report_ty = self.machine_ty(machine, "Step");
        let report_binding =
            self.let_value(Ident::new("_$machine_report"), Some(report_ty), report);
        let receiver = self.ident(Ident::new("self"));
        let candidate_value = self.ident(Ident::new(CANDIDATE));
        let commit = self.stmt(Stmt::Assign {
            target: receiver,
            op: None,
            value: candidate_value,
        });
        let result = self.ident(Ident::new("_$machine_report"));
        shell.stmts.extend([candidate, report_binding, commit]);
        shell.trailing_expr = Some(Box::new(result));
    }

    fn record_rule(&mut self, index: usize) -> Spanned<Stmt> {
        let receiver = self.ident(Ident::new(RULE));
        let method = (Ident::new("push"), self.span());
        let value = self.expr(Expr::Literal(Literal::Integer {
            value: i128::try_from(index).expect("checked rule index"),
            radix: IntRadix::Decimal,
        }));
        let push = self.expr(Expr::MethodCall {
            receiver: hew_parser::chain::Chain::new(receiver),
            method,
            args: vec![CallArg::Positional(value)],
        });
        self.stmt(Stmt::Expression(push))
    }

    fn machine_ty(&mut self, machine: &MachineDecl, suffix: &str) -> Spanned<TypeExpr> {
        let args: Vec<_> = machine
            .type_params
            .iter()
            .map(|param| self.ty(param.name))
            .collect();
        let span = self.span();
        (
            TypeExpr::Named {
                path: Path::single(machine_companion(machine, suffix), span.clone()),
                type_args: (!args.is_empty()).then_some(args),
            },
            span,
        )
    }

    fn machine_region_ty(
        &mut self,
        machine: &MachineDecl,
        group: Ident,
        region: Ident,
    ) -> Spanned<TypeExpr> {
        let args = machine
            .type_params
            .iter()
            .map(|param| self.ty(param.name))
            .collect::<Vec<_>>();
        let span = self.span();
        (
            TypeExpr::Named {
                path: Path::single(
                    machine_region_companion(machine, group, region),
                    span.clone(),
                ),
                type_args: (!args.is_empty()).then_some(args),
            },
            span,
        )
    }

    fn refresh_signature(&mut self, function: &mut FnDecl) {
        function.fn_span = self.span();
        function.decl_span = self.span();
        for param in &mut function.params {
            param.name_span = self.span();
            self.refresh_type(&mut param.ty);
        }
        if let Some(ty) = &mut function.return_type {
            self.refresh_type(ty);
        }
    }

    fn refresh_type_decl(&mut self, decl: &mut TypeDecl) {
        for item in &mut decl.body {
            match item {
                TypeBodyItem::Field { ty, span, .. } => {
                    self.refresh_type(ty);
                    *span = self.span();
                }
                TypeBodyItem::Variant(variant) => match &mut variant.kind {
                    VariantKind::Unit => {}
                    VariantKind::Tuple(types) => {
                        for ty in types {
                            self.refresh_type(ty);
                        }
                    }
                    VariantKind::Struct(fields) => {
                        for (_, ty) in fields {
                            self.refresh_type(ty);
                        }
                    }
                },
            }
        }
    }

    /// `State { ..base, field: value }` reads the fields the literal does not
    /// name off `base`, in either spelling of the state (`S { .. }` or
    /// `.S { .. }`). Expanding before the rewrite keeps one authority for that
    /// read: each carried field becomes the field access the programmer would
    /// otherwise write, so `..state` resolves through the same state-field
    /// rule as `state.field`, and an unreadable base is refused by ordinary
    /// field-access checking.
    fn expand_state_base(
        &mut self,
        state_name: Option<Ident>,
        fields: &mut Vec<(Ident, Spanned<Expr>)>,
        field_labels: &mut Vec<FieldLabel>,
        base: &mut Option<Box<Spanned<Expr>>>,
    ) {
        let Some(declared) = state_name
            .and_then(|name| self.configuration_types.get(&name))
            .map(|(_, fields)| fields.clone())
        else {
            return;
        };
        let Some(base_expr) = base.take() else {
            return;
        };
        let named: Vec<Ident> = fields.iter().map(|(field, _)| *field).collect();
        for field in &declared {
            if named.contains(field) {
                continue;
            }
            let field_span = self.span();
            let read = self.expr(Expr::FieldAccess {
                object: hew_parser::chain::Chain::new((*base_expr).clone()),
                field: (*field, field_span),
            });
            fields.push((*field, read));
            field_labels.push(FieldLabel::explicit(self.span()));
        }
    }

    /// Rewrite a named field list's values.
    fn rewrite_field_inits(
        &mut self,
        fields: &mut [(Ident, Spanned<Expr>)],
        machine: &MachineDecl,
        state: &MachineState,
        event: Option<&MachineEvent>,
    ) -> Result<(), TypeError> {
        for (_, value) in fields.iter_mut() {
            *value = self.rewrite(value, machine, state, event)?;
        }
        Ok(())
    }

    /// A rule's guard or body, rewritten with the rule's head bindings in
    /// scope: `{ let a = event.a; ..; part }`. The guard and the body sit on
    /// either side of the exit hooks, so each carries its own copy; a hook
    /// never sees a head name.
    fn rewrite_rule_part(
        &mut self,
        part: &Spanned<Expr>,
        index: usize,
        machine: &MachineDecl,
        state: &MachineState,
        event: Option<&MachineEvent>,
    ) -> Result<Spanned<Expr>, TypeError> {
        let rule = &machine.transitions[index];
        let value = self.rewrite(part, machine, state, event)?;
        #[cfg(feature = "verify-machines")]
        super::machine_control::validate_expr(&value)
            .expect("rewritten machine fragment must retain local jump scopes");
        if rule.event_bindings.is_empty() {
            return Ok(value);
        }
        let saved = self.origin.clone();
        let mut prelude = Vec::with_capacity(rule.event_bindings.len());
        for (name, head) in &rule.event_bindings {
            self.origin = head.clone();
            self.refuse_const_shadow_name(*name, machine)?;
            let field = Expr::FieldAccess {
                object: hew_parser::chain::Chain::new((
                    Expr::Ident(Ident {
                        name: hew_parser::ast::Symbol::intern("event"),
                        ctx: machine.body_context,
                    }),
                    head.clone(),
                )),
                field: (*name, head.clone()),
            };
            let field = self.rewrite(&(field, head.clone()), machine, state, event)?;
            let next_id = self.head_binding_ids.len();
            let id = *self
                .head_binding_ids
                .entry((self.expansion, head.clone()))
                .or_insert(next_id);
            let binding = self.span();
            self.head_bindings.insert(binding.clone(), (id, *name));
            prelude.push(self.stmt(Stmt::Let {
                pattern: (Pattern::Identifier(*name), binding),
                ty: None,
                value: Some(field),
                else_block: None,
            }));
        }
        let result = self.block(prelude, value);
        self.origin = saved;
        Ok(result)
    }

    fn rewrite(
        &mut self,
        source: &Spanned<Expr>,
        machine: &MachineDecl,
        state: &MachineState,
        event: Option<&MachineEvent>,
    ) -> Result<Spanned<Expr>, TypeError> {
        hew_parser::stack::ensure_sufficient_stack(|| {
            let saved = self.origin.clone();
            self.origin = source.1.clone();
            let mut expr = source.0.clone();
            self.rewrite_expr(&mut expr, machine, state, event)?;
            // A chain's intermediate values are rewritten expressions too: each
            // takes a fresh span traced to its source prefix, and the last step's
            // span is the chain's own.
            if let Expr::Binary { steps, .. } = &mut expr {
                if let Some((_, init)) = steps.split_last_mut() {
                    for step in init {
                        self.origin = step.span.clone();
                        step.span = self.span();
                    }
                }
                self.origin = source.1.clone();
            }
            let mut result = self.expr(expr);
            if let Expr::Binary { steps, .. } = &mut result.0 {
                if let Some(last) = steps.last_mut() {
                    last.span = result.1.clone();
                }
            }
            self.origin = saved;
            Ok(result)
        })
    }

    #[expect(
        clippy::too_many_lines,
        reason = "recursive AST expression rewrite with one arm per admitted shape"
    )]
    fn rewrite_expr(
        &mut self,
        expr: &mut Expr,
        machine: &MachineDecl,
        state: &MachineState,
        event: Option<&MachineEvent>,
    ) -> Result<(), TypeError> {
        match expr {
            Expr::Ident(name)
                if self.initializing
                    && name.name.as_str() == "event"
                    && name.ctx == machine.body_context =>
            {
                return Err(self.error("an initial constructor cannot read the input event"));
            }
            Expr::Ident(name)
                if name.name.as_str() == "event" && name.ctx == machine.body_context =>
            {
                if event.is_none() {
                    return Err(self.error("an internal reaction cannot read an input event"));
                }
                *name = Ident::new(configuration::EVENT);
            }
            Expr::Ident(name) if name.name.as_str() == "self" => return Err(self.self_refusal()),
            Expr::Ident(name)
                if name.name.as_str() == "state" && name.ctx == machine.body_context =>
            {
                *expr = self
                    .configuration_root
                    .clone()
                    .unwrap_or_else(|| self.state_value(machine, state))
                    .0;
            }
            Expr::Ident(name)
                if machine
                    .composite_groups
                    .iter()
                    .any(|group| group.name == *name) =>
            {
                let hierarchy = self
                    .configuration_hierarchy
                    .clone()
                    .expect("machine hierarchy");
                let node = hierarchy.resolve(*name, self.origin.clone())?;
                self.record_written_state(*name, self.written_ident(*name));
                if let Some(value) =
                    self.complete_compound_constructor(machine, *name, Vec::new())?
                {
                    *expr = value.0;
                } else {
                    *expr = self
                        .initial_configuration(machine, &hierarchy, hierarchy.leaf(node))?
                        .0;
                }
            }
            Expr::Ident(name) if machine.states.iter().any(|state| state.name == *name) => {
                let name = *name;
                self.record_written_state(name, self.written_ident(name));
                *expr = self.qualified_variant(machine, name, Vec::new()).0;
            }
            Expr::FieldAccess { object, field } if matches!(&object.0, Expr::Ident(name) if name.name.as_str() == "state" && name.ctx == machine.body_context) =>
            {
                let field = field.0;
                if !state.fields.iter().any(|(name, _)| *name == field) {
                    return Err(
                        self.error(format!("state `{}` has no field `{field}`", state.name))
                    );
                }
                *expr = Expr::Ident(Ident::new(&format!("_$machine_state_{field}")));
            }
            Expr::FieldAccess { object, field } if matches!(&object.0, Expr::Ident(name) if name.name.as_str() == "event" && name.ctx == machine.body_context) =>
            {
                let event = event.ok_or_else(|| {
                    self.error(if self.initializing {
                        "an initial constructor cannot read the input event"
                    } else {
                        "an internal reaction cannot read an input event"
                    })
                })?;
                let field = field.0;
                if !event.fields.iter().any(|(name, _)| *name == field) {
                    return Err(self.error(format!(
                        "input event `{}` has no field `{field}`",
                        event.name
                    )));
                }
                *expr = Expr::Ident(Ident::new(&format!("_$machine_event_{field}")));
            }
            Expr::FieldAccess { object, field }
                if matches!(&object.0, Expr::Ident(name) if *name == machine.name)
                    && (self.configuration_types.contains_key(&field.0)
                        || machine
                            .composite_groups
                            .iter()
                            .any(|group| group.name == field.0)) =>
            {
                let name = field.0;
                self.record_written_machine(name, object.1.clone());
                self.record_written_state(name, field.1.clone());
                *expr = if let Some(value) =
                    self.complete_compound_constructor(machine, name, Vec::new())?
                {
                    value.0
                } else {
                    self.qualified_variant(machine, name, Vec::new()).0
                };
            }
            Expr::MachineEmit {
                event_name,
                fields,
                field_labels,
            } => {
                if self.initializing {
                    return Err(self.error("an initial constructor cannot emit outputs"));
                }
                if !machine
                    .emits
                    .iter()
                    .any(|output| output.name == *event_name)
                {
                    return Err(self.error(format!(
                        "`{event_name}` is not declared in the machine's typed output vocabulary"
                    )));
                }
                self.rewrite_field_inits(fields, machine, state, event)?;
                let value = self.variant(*event_name, fields.clone(), field_labels.clone());
                let receiver = self.ident(Ident::new(OUTPUTS));
                let method = (Ident::new("push"), self.span());
                *expr = Expr::MethodCall {
                    receiver: hew_parser::chain::Chain::new(receiver),
                    method,
                    args: vec![CallArg::Positional(value)],
                };
            }
            Expr::Binary { first, steps } => {
                for operand in Expr::binary_operands_mut(first, steps) {
                    *operand = self.rewrite(operand, machine, state, event)?;
                }
            }
            Expr::Coalesce { left, right }
            | Expr::OptionalChain {
                receiver: left,
                body: right,
            } => {
                **left = self.rewrite(left, machine, state, event)?;
                **right = self.rewrite(right, machine, state, event)?;
            }
            Expr::Unary { operand, .. } | Expr::Clone(operand) => {
                **operand = self.rewrite(operand, machine, state, event)?;
            }
            Expr::PostfixTry(operand) => {
                **operand = self.rewrite(operand, machine, state, event)?;
            }
            Expr::FieldAccess { object, .. } => {
                **object = self.rewrite(object, machine, state, event)?;
            }
            Expr::Index { object, index } => {
                **object = self.rewrite(object, machine, state, event)?;
                **index = self.rewrite(index, machine, state, event)?;
            }
            Expr::Tuple(values) => {
                for value in values {
                    *value = self.rewrite(value, machine, state, event)?;
                }
            }
            Expr::Array(elements) => {
                for element in elements {
                    let operand = element.expr_mut();
                    *operand = self.rewrite(operand, machine, state, event)?;
                }
            }
            Expr::ArrayRepeat { value, count } => {
                **value = self.rewrite(value, machine, state, event)?;
                **count = self.rewrite(count, machine, state, event)?;
            }
            Expr::MapLiteral { entries } => {
                for (key, value) in entries {
                    *key = self.rewrite(key, machine, state, event)?;
                    *value = self.rewrite(value, machine, state, event)?;
                }
            }
            Expr::Block(block) => *block = self.rewrite_block(block, machine, state, event)?,
            Expr::If {
                condition,
                then_block,
                else_block,
            } => {
                **condition = self.rewrite(condition, machine, state, event)?;
                **then_block = self.rewrite(then_block, machine, state, event)?;
                if let Some(other) = else_block {
                    **other = self.rewrite(other, machine, state, event)?;
                }
            }
            Expr::Match { scrutinee, arms } => {
                **scrutinee = self.rewrite(scrutinee, machine, state, event)?;
                self.rewrite_arms(arms, machine, state, event)?;
            }
            Expr::Call {
                function,
                type_args,
                args,
                ..
            } => {
                **function = self.rewrite(function, machine, state, event)?;
                self.rewrite_args(args, machine, state, event)?;
                if let Some(args) = type_args {
                    for ty in args {
                        self.refresh_type(ty);
                    }
                }
            }
            Expr::MethodCall { receiver, args, .. } => {
                **receiver = self.rewrite(receiver, machine, state, event)?;
                self.rewrite_args(args, machine, state, event)?;
            }
            Expr::ContextVariant(context) => {
                if let Some(record) = &mut context.record {
                    self.expand_state_base(
                        Some(context.name),
                        &mut record.fields,
                        &mut record.field_labels,
                        &mut record.base,
                    );
                    self.rewrite_field_inits(&mut record.fields, machine, state, event)?;
                    if let Some(base) = &mut record.base {
                        **base = self.rewrite(base, machine, state, event)?;
                    }
                }
                let name = context.name;
                let fields = context
                    .record
                    .as_ref()
                    .map_or_else(Vec::new, |record| record.fields.clone());
                let written = context.name_span.clone();
                if let Some(completed) =
                    self.complete_compound_constructor(machine, name, fields.clone())?
                {
                    self.record_written_state(name, written);
                    *expr = completed.0;
                } else if self.configuration_types.contains_key(&name) {
                    self.record_written_state(name, written);
                    *expr = self.qualified_variant(machine, name, fields).0;
                }
            }
            Expr::StructInit {
                path,
                fields,
                field_labels,
                base,
                type_args,
            } => {
                let state_name = match path.segments.as_slice() {
                    [(owner, _), (leaf, _)] if *owner == machine.name => Some(*leaf),
                    [(leaf, _)] => Some(*leaf),
                    _ => None,
                };
                self.expand_state_base(state_name, fields, field_labels, base);
                self.rewrite_field_inits(fields, machine, state, event)?;
                if let Some(base) = base {
                    **base = self.rewrite(base, machine, state, event)?;
                }
                if let Some(args) = type_args {
                    for ty in args {
                        self.refresh_type(ty);
                    }
                }
                if let Some(name) = state_name {
                    let completed =
                        self.complete_compound_constructor(machine, name, fields.clone())?;
                    let names_state = completed.is_some()
                        || machine.states.iter().any(|state| state.name == name);
                    if names_state {
                        if let [(_, owner), _] = path.segments.as_slice() {
                            self.record_written_machine(name, owner.clone());
                        }
                        if let Some((_, leaf)) = path.segments.last() {
                            self.record_written_state(name, leaf.clone());
                        }
                    }
                    if let Some(completed) = completed {
                        *expr = completed.0;
                    } else if names_state {
                        *expr = self.qualified_variant(machine, name, fields.clone()).0;
                    }
                }
            }
            Expr::Cast { expr, ty } => {
                **expr = self.rewrite(expr, machine, state, event)?;
                self.refresh_type(ty);
            }
            Expr::Range { start, end, .. } => {
                if let Some(value) = start {
                    **value = self.rewrite(value, machine, state, event)?;
                }
                if let Some(value) = end {
                    **value = self.rewrite(value, machine, state, event)?;
                }
            }
            Expr::InterpolatedString(parts) => {
                for part in parts {
                    if let StringPart::Expr(value) | StringPart::StructuralExpr(value) = part {
                        *value = self.rewrite(value, machine, state, event)?;
                    }
                }
            }
            Expr::Literal(_)
            | Expr::Ident(_)
            | Expr::RegexLiteral(_)
            | Expr::ByteStringLiteral(_)
            | Expr::ByteArrayLiteral(_) => {}
            other => {
                let construct = match other {
                    Expr::Await(_) => "`await`",
                    Expr::GenBlock { .. } => "a `gen` block",
                    Expr::Spawn { .. } => "`spawn`",
                    _ => "this expression",
                };
                return Err(self.error(format!(
                    "{construct} is not admitted in the pure machine evaluator"
                )));
            }
        }
        Ok(())
    }

    fn rewrite_args(
        &mut self,
        args: &mut [CallArg],
        machine: &MachineDecl,
        state: &MachineState,
        event: Option<&MachineEvent>,
    ) -> Result<(), TypeError> {
        for arg in args {
            let value = match arg {
                CallArg::Positional(value) | CallArg::Named { value, .. } => value,
            };
            *value = self.rewrite(value, machine, state, event)?;
        }
        Ok(())
    }
    fn rewrite_arms(
        &mut self,
        arms: &mut [MatchArm],
        machine: &MachineDecl,
        state: &MachineState,
        event: Option<&MachineEvent>,
    ) -> Result<(), TypeError> {
        for arm in arms {
            self.refuse_const_shadow(&arm.pattern, machine)?;
            self.refresh_pattern(&mut arm.pattern);
            if let Some(guard) = &mut arm.guard {
                *guard = self.rewrite(guard, machine, state, event)?;
            }
            arm.body = self.rewrite(&arm.body, machine, state, event)?;
        }
        Ok(())
    }
    fn refresh_pattern(&mut self, pattern: &mut Spanned<Pattern>) {
        pattern.1 = self.span();
        match &mut pattern.0 {
            Pattern::Regex {
                binding: Some((_, span)),
                ..
            } => self.refresh_binding_span(span),
            Pattern::Tuple(patterns) => {
                for pattern in patterns {
                    self.refresh_pattern(pattern);
                }
            }
            Pattern::Or(alternatives) => {
                for alternative in alternatives {
                    self.refresh_pattern(alternative);
                }
            }
            Pattern::RecordShorthand { fields, rest } => {
                for field in fields {
                    self.refresh_pattern_field(field);
                }
                if let Some(rest) = rest {
                    *rest = self.span();
                }
            }
            Pattern::ContextVariant(ContextVariantPattern {
                payload: Some(payload),
                ..
            })
            | Pattern::NominalPath {
                payload: Some(payload),
                ..
            } => match payload {
                NominalPatternPayload::Tuple(patterns) => {
                    for pattern in patterns {
                        self.refresh_pattern(pattern);
                    }
                }
                NominalPatternPayload::Record { fields, rest } => {
                    for field in fields {
                        self.refresh_pattern_field(field);
                    }
                    if let Some(rest) = rest {
                        *rest = self.span();
                    }
                }
            },
            _ => {}
        }
    }
    // A nested binding has its own definition span. Each evaluator copy
    // needs a fresh identity for HIR, traced back to the authored name.
    fn refresh_binding_span(&mut self, span: &mut Span) {
        let origin = std::mem::replace(&mut self.origin, span.clone());
        *span = self.span();
        self.origin = origin;
    }

    fn refresh_pattern_field(&mut self, field: &mut hew_parser::ast::PatternField) {
        self.refresh_binding_span(&mut field.name_span);
        if let Some(pattern) = &mut field.pattern {
            self.refresh_pattern(pattern);
        }
    }

    fn rewrite_block(
        &mut self,
        block: &Block,
        machine: &MachineDecl,
        state: &MachineState,
        event: Option<&MachineEvent>,
    ) -> Result<Block, TypeError> {
        let mut block = block.clone();
        for (stmt, span) in &mut block.stmts {
            *span = self.span();
            match stmt {
                Stmt::Let {
                    pattern,
                    ty,
                    value,
                    else_block,
                } => {
                    self.refuse_const_shadow(pattern, machine)?;
                    self.refresh_pattern(pattern);
                    if let Some(ty) = ty {
                        self.refresh_type(ty);
                    }
                    if let Some(value) = value {
                        *value = self.rewrite(value, machine, state, event)?;
                    }
                    if let Some(other) = else_block {
                        *other = self.rewrite_block(other, machine, state, event)?;
                    }
                }
                Stmt::Var {
                    name, ty, value, ..
                } => {
                    self.refuse_const_shadow_name(*name, machine)?;
                    if let Some(ty) = ty {
                        self.refresh_type(ty);
                    }
                    if let Some(value) = value {
                        *value = self.rewrite(value, machine, state, event)?;
                    }
                }
                Stmt::Assign { target, value, .. } => {
                    *target = self.rewrite(target, machine, state, event)?;
                    *value = self.rewrite(value, machine, state, event)?;
                }
                Stmt::Expression(value) => *value = self.rewrite(value, machine, state, event)?,
                Stmt::Match { scrutinee, arms } => {
                    *scrutinee = self.rewrite(scrutinee, machine, state, event)?;
                    self.rewrite_arms(arms, machine, state, event)?;
                }
                Stmt::If {
                    condition,
                    then_block,
                    else_block,
                } => {
                    *condition = self.rewrite(condition, machine, state, event)?;
                    *then_block = self.rewrite_block(then_block, machine, state, event)?;
                    if let Some(other) = else_block {
                        if let Some(block) = &mut other.block {
                            *block = self.rewrite_block(block, machine, state, event)?;
                        }
                        if other.if_stmt.is_some() {
                            return Err(self.error(
                                "machine statement else-if must use an ordinary nested block",
                            ));
                        }
                    }
                }
                Stmt::For {
                    pattern,
                    iterable,
                    body,
                    ..
                } => {
                    self.refuse_const_shadow(pattern, machine)?;
                    self.refresh_pattern(pattern);
                    *iterable = self.rewrite(iterable, machine, state, event)?;
                    *body = self.rewrite_block(body, machine, state, event)?;
                }
                Stmt::While {
                    condition, body, ..
                } => {
                    *condition = self.rewrite(condition, machine, state, event)?;
                    *body = self.rewrite_block(body, machine, state, event)?;
                }
                Stmt::Loop { body, .. } => {
                    *body = self.rewrite_block(body, machine, state, event)?;
                }
                Stmt::Break { .. } | Stmt::Continue { .. } => {}
                _ => {
                    return Err(
                        self.error("this statement is not admitted in the pure machine evaluator")
                    )
                }
            }
        }
        if let Some(value) = &mut block.trailing_expr {
            **value = self.rewrite(value, machine, state, event)?;
        }
        Ok(block)
    }
}

/// Names a pattern binds, for the const-parameter shadowing refusal.
fn collect_pattern_bindings(pattern: &Pattern, names: &mut Vec<Ident>) {
    match pattern {
        Pattern::Identifier(name)
        | Pattern::Regex {
            binding: Some((name, _)),
            ..
        } => names.push(*name),
        Pattern::Tuple(patterns) => {
            for (pattern, _) in patterns {
                collect_pattern_bindings(pattern, names);
            }
        }
        Pattern::Or(alternatives) => {
            for (alternative, _) in alternatives {
                collect_pattern_bindings(alternative, names);
            }
        }
        Pattern::RecordShorthand { fields, .. } => {
            collect_pattern_fields(fields, names);
        }
        Pattern::ContextVariant(ContextVariantPattern {
            payload: Some(payload),
            ..
        })
        | Pattern::NominalPath {
            payload: Some(payload),
            ..
        } => match payload {
            NominalPatternPayload::Tuple(patterns) => {
                for (pattern, _) in patterns {
                    collect_pattern_bindings(pattern, names);
                }
            }
            NominalPatternPayload::Record { fields, .. } => {
                collect_pattern_fields(fields, names);
            }
        },
        Pattern::Wildcard
        | Pattern::Literal(_)
        | Pattern::Range { .. }
        | Pattern::Regex { binding: None, .. }
        | Pattern::ContextVariant(_)
        | Pattern::NominalPath { .. } => {}
    }
}

fn collect_pattern_fields(fields: &[PatternField], names: &mut Vec<Ident>) {
    for field in fields {
        match &field.pattern {
            Some((pattern, _)) => collect_pattern_bindings(pattern, names),
            // `{ a }` shorthand binds the field name itself.
            None => names.push(field.name),
        }
    }
}

/// Does `expr` produce `target` on every normal path?
///
/// `source` is the rule's source state. `state` names the refined source
/// payload, so a rule whose source and target are the same state produces that
/// state by naming it, and one whose source is a wildcard or a different state
/// does not.
fn returns_variant(expr: &Expr, target: Ident, source: Ident, machine: &MachineDecl) -> bool {
    hew_parser::stack::ensure_sufficient_stack(|| {
        returns_variant_inner(expr, target, source, machine)
    })
}

fn returns_variant_inner(expr: &Expr, target: Ident, source: Ident, machine: &MachineDecl) -> bool {
    match expr {
        Expr::ContextVariant(context) => context.name == target,
        Expr::Ident(name) if name.name.as_str() == "state" && name.ctx == machine.body_context => {
            source == target
        }
        Expr::Ident(name) => *name == target,
        Expr::StructInit { path, .. } => path_names_state(path, target, machine.name),
        Expr::FieldAccess { object, field } => {
            field.0 == target && matches!(&object.0, Expr::Ident(name) if *name == machine.name)
        }
        Expr::Block(block) => block
            .trailing_expr
            .as_ref()
            .is_some_and(|value| returns_variant(&value.0, target, source, machine)),
        Expr::If {
            then_block,
            else_block: Some(other),
            ..
        } => {
            returns_variant(&then_block.0, target, source, machine)
                && returns_variant(&other.0, target, source, machine)
        }
        Expr::Match { arms, .. } => {
            !arms.is_empty()
                && arms
                    .iter()
                    .all(|arm| returns_variant(&arm.body.0, target, source, machine))
        }
        _ => false,
    }
}

/// Refuse a block body that is nothing but the target state it already names.
///
/// `=> Filled { Filled { items: v } }`, `=> Empty { .Empty }` and
/// `=> Empty { Log.Empty }` all say what the transition head said. The field
/// list with the target elided, or no body at all for a unit state, is the one
/// spelling. A body that carries statements keeps naming the target - `emit`
/// and local bindings have nowhere else to live.
///
/// Only an authored block can be redundant: the implicit and field-list forms
/// name the target in the head, where it belongs. `on Append { item }:` splices a
/// `let` prelude in front of the authored body, so the authored statements are
/// the ones past that prelude.
fn redundant_target_refusal(
    transition: &MachineTransition,
    machine: &MachineDecl,
) -> Option<TypeError> {
    if transition.target_state.name == hew_parser::ast::sym::UNDERSCORE
        || transition.body_form != MachineTransitionBodyForm::Block
    {
        return None;
    }
    let Expr::Block(block) = &transition.body.0 else {
        return None;
    };
    if !block.stmts.is_empty() {
        return None;
    }
    let trailing = block.trailing_expr.as_deref()?;
    if !names_target(&trailing.0, transition.target_state, machine.name) {
        return None;
    }
    let target = &transition.target_state;
    let fielded = machine
        .states
        .iter()
        .any(|state| state.name == *target && !state.fields.is_empty());
    let hint = if fielded {
        format!("write the field list with the target elided: `=> {target} {{ field: value }}`")
    } else {
        format!("a transition to a unit state has no body: `=> {target};`")
    };
    Some(
        TypeError::new(
            TypeErrorKind::MachineDeclaration,
            transition.body.1.clone(),
            format!(
                "E_MACHINE_REDUNDANT_TARGET: the body of a transition to `{target}` repeats `{target}`"
            ),
        )
        .with_suggestion(hint),
    )
}

/// A transition body that does not produce its target state, anchored on the
/// body. A block whose value is one field of the target (`=> B { n }`) was
/// meant as the payload `{ n: n }`: a lone shorthand field reads as a block
/// there, since `{ name }` is also the block that yields `name`.
/// A state that does not say what one of the machine's events does to it.
fn uncovered_pair_refusal(
    machine: &MachineDecl,
    state: &hew_parser::ast::MachineState,
    event: &hew_parser::ast::MachineEvent,
    guarded: bool,
) -> TypeError {
    let (state_name, event_name) = (state.name, event.name);
    let reason = if guarded {
        "; every rule for it has a guard, and all of them may be false"
    } else {
        ""
    };
    TypeError::new(
        TypeErrorKind::MachineDeclaration,
        if state.span.is_empty() {
            0..0
        } else {
            state.span.clone()
        },
        format!(
            "machine `{}` does not say what `{event_name}` does in state `{state_name}`{reason}",
            machine.name
        ),
    )
    .with_suggestion(format!(
        "add a rule such as `on {event_name}: {state_name} => {state_name};`, or \
         `default {{ state }}` to ignore every event that has no rule"
    ))
}

fn missing_target_refusal(transition: &MachineTransition, machine: &MachineDecl) -> TypeError {
    let target = transition.target_state;
    let error = TypeError::new(
        TypeErrorKind::MachineDeclaration,
        transition.body.1.clone(),
        format!("transition to `{target}` must produce that state on every normal path"),
    );
    let lone_field = match &transition.body.0 {
        Expr::Block(block)
            if transition.body_form == MachineTransitionBodyForm::Block
                && block.stmts.is_empty() =>
        {
            match block.trailing_expr.as_deref() {
                Some((Expr::Ident(name), _)) => Some(*name),
                _ => None,
            }
        }
        _ => None,
    };
    let names_target_field = |name: Ident| {
        machine
            .states
            .iter()
            .any(|state| state.name == target && state.fields.iter().any(|(f, _)| *f == name))
    };
    match lone_field {
        Some(name) if names_target_field(name) => error.with_suggestion(format!(
            "the braces were read as a block yielding `{name}`; to set the field, write `{{ {name}: {name} }}`"
        )),
        _ => error,
    }
}

/// Does `expr` name `target` directly, in any of its spellings?
fn names_target(expr: &Expr, target: Ident, machine: Ident) -> bool {
    match expr {
        Expr::Ident(name) => *name == target,
        Expr::ContextVariant(context) => context.name == target,
        Expr::StructInit { path, .. } => path_names_state(path, target, machine),
        Expr::FieldAccess { object, field } => {
            field.0 == target && matches!(&object.0, Expr::Ident(name) if *name == machine)
        }
        _ => false,
    }
}

/// `target` or `machine.target`: the two path spellings of a machine state.
fn path_names_state(path: &Path, target: Ident, machine: Ident) -> bool {
    match path.segments.as_slice() {
        [(leaf, _)] => *leaf == target,
        [(owner, _), (leaf, _)] => *owner == machine && *leaf == target,
        _ => false,
    }
}

fn item_sources(
    graph: &hew_parser::module::ModuleGraph,
    id: &hew_parser::module::ModulePath,
) -> Vec<PathBuf> {
    let Some(module) = graph.modules.get(id) else {
        return Vec::new();
    };
    module
        .items
        .iter()
        .enumerate()
        .filter_map(|(ordinal, _)| {
            graph
                .item_source(id, ordinal)
                .or_else(|| module.source_paths.first())
                .cloned()
        })
        .collect()
}

/// Import inventories are projections of the normalized graph, never a second
/// normalization pass with different expression or method identities.
pub(super) fn project_normalized_imports(program: &mut Program) {
    project_modules(program, |_, _, _| {});
}

/// Visit each module after its dependencies, before any importer takes a copy.
fn project_modules(
    program: &mut Program,
    mut visit: impl FnMut(&mut [Spanned<Item>], &[PathBuf], Option<String>),
) {
    let Some(mut graph) = program.module_graph.take() else {
        visit(&mut program.items, &[], None);
        return;
    };
    let shared_root = graph
        .modules
        .get(&graph.root)
        .is_some_and(|root| same_item_list(&root.items, &program.items));
    for id in graph.topo_order.clone() {
        let Some(module) = graph.modules.get(&id) else {
            continue;
        };
        let updates = import_updates(&module.items, &module.imports, &graph);
        if let Some(module) = graph.modules.get_mut(&id) {
            if !updates.is_empty() {
                apply_import_updates(Arc::make_mut(&mut module.items).as_mut_slice(), updates);
            }
            if id == graph.root && shared_root {
                continue;
            }
            let owner = (id != graph.root).then(|| id.dotted());
            let sources = graph
                .item_sources
                .get(&id.dotted())
                .map_or(&[][..], Vec::as_slice);
            if module
                .items
                .iter()
                .any(|(item, _)| matches!(item, Item::Actor(actor) if actor.is_interface))
            {
                visit(
                    Arc::make_mut(&mut module.items).as_mut_slice(),
                    sources,
                    owner,
                );
            }
        }
    }
    if let Some(root) = graph.modules.get(&graph.root) {
        let updates = import_updates(&program.items, &root.imports, &graph);
        apply_import_updates(&mut program.items, updates);
    }
    let sources = graph
        .item_sources
        .get(&graph.root.dotted())
        .map_or(&[][..], Vec::as_slice);
    visit(&mut program.items, sources, None);
    if shared_root {
        let root = graph.modules.get_mut(&graph.root).expect("shared root");
        for ((item, _), (copy, _)) in program.items.iter().zip(Arc::make_mut(&mut root.items)) {
            if let (Item::Actor(actor), Item::Actor(projected)) = (item, copy) {
                if actor.is_interface {
                    projected.receive_fns.clone_from(&actor.receive_fns);
                }
            }
        }
    }
    program.module_graph = Some(graph);
}

type ImportUpdate = (usize, Arc<Vec<Spanned<Item>>>, Vec<PathBuf>);

fn import_updates(
    items: &[Spanned<Item>],
    imports: &[hew_parser::module::ModuleImport],
    graph: &hew_parser::module::ModuleGraph,
) -> Vec<ImportUpdate> {
    items
        .iter()
        .enumerate()
        .filter_map(|(ordinal, (item, span))| {
            let Item::Import(decl) = item else {
                return None;
            };
            let import = imports.iter().find(|import| {
                import.span == *span
                    && graph
                        .modules
                        .get(&import.target)
                        .is_some_and(|target| target.source_paths == decl.resolved_source_paths)
            })?;
            let target = graph.modules.get(&import.target)?;
            if decl
                .resolved_items
                .as_ref()
                .is_some_and(|items| Arc::ptr_eq(items, &target.items))
            {
                return None;
            }
            Some((
                ordinal,
                Arc::clone(&target.items),
                item_sources(graph, &import.target),
            ))
        })
        .collect()
}

fn apply_import_updates(items: &mut [Spanned<Item>], updates: Vec<ImportUpdate>) {
    for (ordinal, resolved_items, sources) in updates {
        let Item::Import(decl) = &mut items[ordinal].0 else {
            unreachable!("import projection preserves item kinds")
        };
        decl.resolved_items = Some(resolved_items);
        decl.resolved_item_source_paths = sources;
    }
}
