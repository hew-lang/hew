//! A bounded purity proof for the ordinary machine evaluator.
//!
//! Every reachable helper, including the release hooks of its local
//! resources and linear values, must be demonstrably pure. Stored machine
//! payloads have their own declaration check in `machine_payloads`.

use rustc_hash::{FxHashMap as HashMap, FxHashSet as HashSet};
use std::collections::BTreeSet;

use hew_parser::ast::{
    DeclarationOrigin, Expr, FnDecl, Item, Program, Span, Spanned, Stmt, StringPart,
};

use super::dispatch::{CallTarget, HashMapMethod, MethodTargetFamily};
use super::lints::{self, NodeVisitor};
use super::{MethodCallRewrite, SpanKey, TypeCheckOutput, UserComparisonDispatch};
use crate::error::{TypeError, TypeErrorKind};
use crate::{
    DeclarationKind, DeclarationMarker, DeclarationOccurrence, DefId, ResolvedTy, TypeFactService,
};

#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
enum ReleaseHookKind {
    ResourceClose,
    LinearAbandon,
}

impl ReleaseHookKind {
    fn unknown_message(self, type_name: &str) -> String {
        match self {
            Self::ResourceClose => {
                format!("releasing `{type_name}` runs a `close` with no inspectable checked body")
            }
            Self::LinearAbandon => format!(
                "releasing `{type_name}` runs an `#[on(abandon)]` hook with no inspectable checked body"
            ),
        }
    }

    fn releasing_message(self, type_name: &str, reason: &str) -> String {
        match self {
            Self::ResourceClose => format!("releasing `{type_name}` runs its `close`: {reason}"),
            Self::LinearAbandon => {
                format!("releasing `{type_name}` runs its `#[on(abandon)]` hook: {reason}")
            }
        }
    }
}

struct Body<'a> {
    function: &'a FnDecl,
    module_idx: u32,
    source_module: Option<String>,
}

#[derive(Default)]
struct Summary {
    calls: Vec<(DefId, Span)>,
    /// Authored release hooks (`close` for `#[resource]`, `#[on(abandon)]` for
    /// `#[linear]`) a release of this helper's values can run, with the type
    /// they release.
    releases: Vec<(DefId, crate::NominalId, ReleaseHookKind, Span)>,
    refusal: Option<(Span, String)>,
}

/// The declared `#[resource]` and `#[linear]` types whose authored release
/// hooks (`close` or `#[on(abandon)]`) releasing a value of each type can run,
/// memoized across helpers.
type ReleaseCache = HashMap<ResolvedTy, BTreeSet<(crate::NominalId, ReleaseHookKind)>>;

/// `resource_closes` names each `#[resource]` type's inherent `close`.
pub(super) fn validate(
    output: &TypeCheckOutput,
    resource_closes: &HashMap<crate::NominalId, DefId>,
) -> Vec<TypeError> {
    let Some(normalized) = &output.normalized_program else {
        return Vec::new();
    };
    if normalized.hierarchies.is_empty() {
        return Vec::new();
    }
    let mut bodies = HashMap::default();
    let mut machines = Vec::new();
    let mut missing_steps = Vec::new();
    collect_bodies(
        &normalized.program,
        output,
        &mut bodies,
        &mut machines,
        &mut missing_steps,
    );
    if !missing_steps.is_empty() {
        return missing_steps
            .into_iter()
            .map(|span| {
                TypeError::new(
                    TypeErrorKind::MachineDeclaration,
                    span,
                    "generated machine step lost its checked declaration identity".to_string(),
                )
            })
            .collect();
    }
    if machines.is_empty() {
        return Vec::new();
    }
    let facts = TypeFactService::new(output.type_fact_context.clone(), output.type_facts.clone());
    let mut summaries = HashMap::default();
    let mut release_cache = ReleaseCache::default();
    for (declaration, body) in &bodies {
        let mut visitor = EffectVisitor {
            output,
            resource_closes,
            module_idx: body.module_idx,
            summary: Summary::default(),
            release_cache: &mut release_cache,
            facts: &facts,
        };
        if body.function.is_generator
            || body.function.intrinsic.is_some()
            || body
                .function
                .attributes
                .iter()
                .any(|attribute| attribute.name == "extern_symbol")
        {
            visitor.refuse(
                &body.function.fn_span,
                "machine helpers must be ordinary synchronous source functions",
            );
        }
        lints::walk_body(&body.function.body, &mut visitor);
        summaries.insert(*declaration, visitor.summary);
    }
    let mut errors = Vec::new();
    for declaration in machines {
        let source_module = bodies
            .get(&declaration)
            .and_then(|body| body.source_module.clone());
        let mut visiting = HashSet::default();
        let mut proven = HashSet::default();
        let proof = prove(
            &output.defs,
            declaration,
            &summaries,
            &mut visiting,
            &mut proven,
        );
        if let Err((span, reason)) = proof {
            let mut error = TypeError::new(
                TypeErrorKind::MachineDeclaration,
                span,
                format!("machine evaluator is not demonstrably pure: {reason}"),
            );
            error.source_module = source_module;
            errors.push(error);
        }
    }
    errors
}

/// The declared `#[resource]` and `#[linear]` types whose authored release
/// hook (`close` or `#[on(abandon)]`) releasing a value of `ty` can run: the
/// type itself and everything it holds, through `Rc`, collections, records and
/// enum payloads. A builtin handle's release is a closed runtime operation, not
/// an authored body.
fn released_resources(
    ty: &ResolvedTy,
    output: &TypeCheckOutput,
    cache: &mut ReleaseCache,
) -> BTreeSet<(crate::NominalId, ReleaseHookKind)> {
    if let Some(found) = cache.get(ty) {
        return found.clone();
    }
    let mut found = BTreeSet::new();
    collect_released_resources(ty, output, &mut found, &mut HashSet::default());
    cache.insert(ty.clone(), found.clone());
    found
}

fn collect_released_resources(
    ty: &ResolvedTy,
    output: &TypeCheckOutput,
    found: &mut BTreeSet<(crate::NominalId, ReleaseHookKind)>,
    seen: &mut HashSet<ResolvedTy>,
) {
    if !seen.insert(ty.clone()) {
        return;
    }
    match ty {
        ResolvedTy::Named { head, args, .. } => {
            let declaration = head
                .declaration(&output.defs)
                .and_then(|id| output.type_fact_context.declarations().get(&id));
            // Native-backed carriers own their typed payloads. A source
            // declaration instead owns its stored members; a generic argument
            // alone does not introduce a value or a release obligation.
            if head.is_actor() || head.builtin().is_some() || declaration.is_none() {
                for arg in args {
                    collect_released_resources(arg, output, found, seen);
                }
            }
            let Some(declaration) = declaration else {
                return;
            };
            if declaration.builtin.is_none() {
                let hook_kind = match declaration.marker {
                    DeclarationMarker::Resource => Some(ReleaseHookKind::ResourceClose),
                    DeclarationMarker::Linear => Some(ReleaseHookKind::LinearAbandon),
                    DeclarationMarker::None => None,
                };
                if let Some(hook_kind) = hook_kind {
                    found.insert((
                        head.declaration(&output.defs)
                            .expect("declared resource or linear type has nominal identity"),
                        hook_kind,
                    ));
                }
            }
            for member in &declaration.members {
                let member = output
                    .type_fact_context
                    .instantiate_member(member, &declaration.type_params, args)
                    .expect("a published declaration's members instantiate");
                collect_released_resources(&member, output, found, seen);
            }
        }
        ResolvedTy::Tuple(elements) => {
            for element in elements {
                collect_released_resources(element, output, found, seen);
            }
        }
        ResolvedTy::Array(element, _) | ResolvedTy::Slice(element) | ResolvedTy::Task(element) => {
            collect_released_resources(element, output, found, seen);
        }
        _ => {}
    }
}

#[expect(
    clippy::too_many_arguments,
    reason = "records a single function/method body and optional machine step"
)]
fn record_body_declaration<'a>(
    function: &'a FnDecl,
    kind: DeclarationKind,
    declaration_span: &Span,
    ordinal: usize,
    module: Option<crate::ModuleId>,
    module_idx: u32,
    source_module: Option<&str>,
    output: &TypeCheckOutput,
    bodies: &mut HashMap<DefId, Body<'a>>,
    machines: &mut Vec<DefId>,
    missing_steps: &mut Vec<Span>,
) {
    let occurrence = DeclarationOccurrence::new_with_synthetic_ordinal(
        module,
        declaration_span,
        ordinal,
        kind,
        0,
    );
    let Some(declaration) = output.defs.declaration(occurrence) else {
        if function.origin == DeclarationOrigin::MachineStep {
            missing_steps.push(function.fn_span.clone());
        }
        return;
    };
    if function.origin == DeclarationOrigin::MachineStep && !machines.contains(&declaration) {
        machines.push(declaration);
    }
    bodies.entry(declaration).or_insert_with(|| Body {
        function,
        module_idx,
        source_module: source_module.map(str::to_string),
    });
}

fn collect_bodies<'a>(
    program: &'a Program,
    output: &TypeCheckOutput,
    bodies: &mut HashMap<DefId, Body<'a>>,
    machines: &mut Vec<DefId>,
    missing_steps: &mut Vec<Span>,
) {
    let mut add_items =
        |items: &'a [Spanned<Item>],
         contexts: Vec<(Option<crate::ModuleId>, u32, Option<String>)>| {
            for (ordinal, ((item, span), (module, module_idx, source_module))) in
                items.iter().zip(contexts).enumerate()
            {
                match item {
                    Item::Function(function) => {
                        record_body_declaration(
                            function,
                            DeclarationKind::Function,
                            span,
                            ordinal,
                            module,
                            module_idx,
                            source_module.as_deref(),
                            output,
                            bodies,
                            machines,
                            missing_steps,
                        );
                    }
                    Item::Impl(implementation) => {
                        for function in &implementation.methods {
                            record_body_declaration(
                                function,
                                DeclarationKind::ImplMethod,
                                &function.fn_span,
                                ordinal,
                                module,
                                module_idx,
                                source_module.as_deref(),
                                output,
                                bodies,
                                machines,
                                missing_steps,
                            );
                        }
                    }
                    _ => {}
                }
            }
        };
    add_items(
        &program.items,
        program
            .items
            .iter()
            .map(|_| (output.defs.root_module(), 0, None))
            .collect(),
    );
    if let Some(graph) = &program.module_graph {
        let indices = &output.file_span_indices;
        for id in &graph.topo_order {
            if *id == graph.root {
                continue;
            }
            let Some(module) = graph.modules.get(id) else {
                continue;
            };
            let dotted = id.dotted();
            let contexts = module
                .items
                .iter()
                .enumerate()
                .map(|(ordinal, _)| {
                    let owner = graph
                        .item_source(id, ordinal)
                        .or_else(|| module.source_paths.first())
                        .and_then(|source| output.defs.module_for_source(source))
                        .or_else(|| output.defs.module_for_path(&dotted));
                    (
                        owner,
                        indices.item_index(id, ordinal).unwrap_or_default(),
                        Some(dotted.clone()),
                    )
                })
                .collect();
            add_items(&module.items, contexts);
        }
    }
}

fn prove(
    defs: &crate::DefTable,
    declaration: DefId,
    summaries: &HashMap<DefId, Summary>,
    visiting: &mut HashSet<DefId>,
    proven: &mut HashSet<DefId>,
) -> Result<(), (Span, String)> {
    if proven.contains(&declaration) || !visiting.insert(declaration) {
        return Ok(());
    }
    let Some(summary) = summaries.get(&declaration) else {
        return Err((
            0..0,
            format!(
                "helper `{}` has no inspectable checked body",
                defs.display(declaration)
            ),
        ));
    };
    if let Some(refusal) = &summary.refusal {
        return Err(refusal.clone());
    }
    for (callee, span) in &summary.calls {
        if let Err((_, reason)) = prove(defs, *callee, summaries, visiting, proven) {
            return Err((
                span.clone(),
                format!("call to `{}`: {reason}", defs.display(*callee)),
            ));
        }
    }
    for (hook, nominal, hook_kind, span) in &summary.releases {
        if let Err((_, reason)) = prove(defs, *hook, summaries, visiting, proven) {
            return Err((
                span.clone(),
                hook_kind.releasing_message(defs.path(nominal.declaration()), &reason),
            ));
        }
    }
    visiting.remove(&declaration);
    proven.insert(declaration);
    Ok(())
}

struct EffectVisitor<'a> {
    output: &'a TypeCheckOutput,
    resource_closes: &'a HashMap<crate::NominalId, DefId>,
    module_idx: u32,
    summary: Summary,
    release_cache: &'a mut ReleaseCache,
    facts: &'a TypeFactService,
}

impl EffectVisitor<'_> {
    fn arithmetic(&mut self, span: &Span) {
        let key = SpanKey::in_module(span, self.module_idx);
        if let Some(dispatch) = self.output.arithmetic_dispatch.get(&key) {
            if let Some(method) = dispatch.implementation {
                self.summary.calls.push((method, span.clone()));
            } else {
                self.refuse(
                    span,
                    "an arithmetic trait bound does not guarantee a pure implementation",
                );
            }
        }
    }

    fn refuse(&mut self, span: &Span, reason: impl Into<String>) {
        if self.summary.refusal.is_none() {
            self.summary.refusal = Some((span.clone(), reason.into()));
        }
    }
    /// A value of the expression's type may be released in this helper,
    /// running the `close` of every `#[resource]` and the `#[on(abandon)]`
    /// hook of every `#[linear]` type it can reach.
    fn releases(&mut self, key: &SpanKey, span: &Span) {
        let Some(ty) = self.output.resolved_expr_types.get(key) else {
            return;
        };
        for (nominal, hook_kind) in released_resources(ty, self.output, self.release_cache) {
            if self
                .summary
                .releases
                .iter()
                .any(|(_, known, known_kind, _)| *known == nominal && *known_kind == hook_kind)
            {
                continue;
            }
            let hook = match hook_kind {
                ReleaseHookKind::ResourceClose => self.resource_closes.get(&nominal).copied(),
                ReleaseHookKind::LinearAbandon => self.output.linear_abandon.get(&nominal).copied(),
            };
            match hook {
                Some(hook) => self
                    .summary
                    .releases
                    .push((hook, nominal, hook_kind, span.clone())),
                None => self.refuse(
                    span,
                    hook_kind.unknown_message(self.output.defs.path(nominal.declaration())),
                ),
            }
        }
    }
    /// `call` is the source spelling of the callee, as the programmer wrote it.
    fn target(&mut self, target: &CallTarget, span: &Span, call: &str) {
        match target {
            CallTarget::User(declaration) | CallTarget::ImplMethod(declaration) => {
                self.summary.calls.push((*declaration, span.clone()));
            }
            CallTarget::Runtime(family) if family.is_machine_pure() => {}
            CallTarget::RuntimeCollection(MethodTargetFamily::Vec(method))
                if *method != super::dispatch::VecMethod::Contains => {}
            // A machine may build and grow a local `Vec` or `HashMap` state
            // value purely, the same as it already may for `bytes` (see
            // `pure_runtime`). `insert` touches only the map's own local
            // value; the rest of `HashMapMethod` stays refused until each is
            // reviewed the same way.
            CallTarget::RuntimeCollection(MethodTargetFamily::HashMap(HashMapMethod::Insert)) => {}
            // These closed compiler intrinsics raise an ordinary checked fault;
            // they do not perform externally visible work before unwinding.
            CallTarget::Builtin { endpoint } if matches!(endpoint.as_str(), "panic" | "assert") => {
            }
            _ => self.refuse(
                span,
                format!("`{call}` is not admitted in a machine transition"),
            ),
        }
    }
    fn method(&mut self, key: &SpanKey, span: &Span, call: &str) {
        if let Some(target) = self
            .output
            .resolved_calls
            .get(key)
            .map(|call| &call.target)
            .or_else(|| self.output.direct_call_targets.get(key))
        {
            self.target(target, span, call);
            return;
        }
        match self.output.method_call_rewrites.get(key) {
            Some(
                MethodCallRewrite::RewriteToFunction { target, .. }
                | MethodCallRewrite::RewriteModuleQualifiedToFunction { target, .. },
            ) => self.target(target, span, call),
            Some(
                MethodCallRewrite::GenericMathIntrinsic { .. }
                | MethodCallRewrite::VecFrom
                | MethodCallRewrite::RecordCloneInplace { .. }
                | MethodCallRewrite::CopyCloneNoop,
            ) => {}
            _ => self.refuse(
                span,
                format!("`{call}` has no admitted pure checked target"),
            ),
        }
    }
}

impl NodeVisitor for EffectVisitor<'_> {
    fn visit_stmt(&mut self, stmt: &Stmt, span: &Span) {
        if matches!(stmt, Stmt::Assign { op: Some(_), .. }) {
            self.arithmetic(span);
        }
        if matches!(stmt, Stmt::Defer { body: _, .. }) {
            self.refuse(span, "deferred effects are not admitted in machine helpers");
        }
    }
    fn visit_expr(&mut self, expr: &Expr, span: &Span) {
        let key = SpanKey::in_module(span, self.module_idx);
        self.releases(&key, span);
        match expr {
            Expr::Binary { steps, .. } => {
                for step in steps {
                    self.arithmetic(&step.span);
                }
            }
            Expr::Unary { .. } => self.arithmetic(span),
            _ => {}
        }
        if let Some(dispatch) = self.output.user_comparison_dispatch.get(&key) {
            let (UserComparisonDispatch::Eq { method }
            | UserComparisonDispatch::Ordering { method }) = dispatch;
            self.summary.calls.push((*method, span.clone()));
        }
        match expr {
            Expr::Call { function, .. } if self.output.trait_qualified_calls.contains(&key) => {
                let method = match &function.0 {
                    Expr::FieldAccess { field, .. } => field.0.to_string(),
                    _ => "call".to_string(),
                };
                self.method(&key, span, &format!("{method}(...)"));
            }
            Expr::Call { function, .. } => {
                let call = match &function.0 {
                    Expr::Ident(name) => format!("{name}(...)"),
                    Expr::FieldAccess { field, .. } => format!("{}(...)", field.0),
                    _ => "call".to_string(),
                };
                if self
                    .output
                    .suspension_effects
                    .construct_calls
                    .contains(&key)
                {
                    // A checked constructor has no executable callee.
                } else if let Some(target) = self.output.direct_call_targets.get(&key) {
                    self.target(target, span, &call);
                } else {
                    self.refuse(span, format!("`{call}` has no checked direct target"));
                }
            }
            Expr::MethodCall { method, .. } => {
                self.method(&key, span, &format!("{}(...)", method.0));
            }
            Expr::Index { .. }
                if self.output.method_call_rewrites.contains_key(&key)
                    || self.output.dyn_trait_method_calls.contains_key(&key) =>
            {
                self.method(&key, span, "Index.at(...)");
            }
            Expr::Clone(_) => self.method(&key, span, "clone"),
            Expr::Spawn { .. }
            | Expr::SpawnLambdaActor { .. }
            | Expr::With { .. }
            | Expr::Scope { .. }
            | Expr::ForkChild { .. }
            | Expr::ForkBlock { .. }
            | Expr::ScopeDeadline { .. }
            | Expr::Select { .. }
            | Expr::UnsafeBlock(_)
            | Expr::Yield(_)
            | Expr::Await(_)
            | Expr::GenBlock { .. }
            | Expr::Lambda { .. }
            | Expr::MachineEmit { .. } => self.refuse(
                span,
                "concurrency, unsafe access and latent effects are not admitted in machine helpers",
            ),
            Expr::Ident(name)
                if crate::ExecutionContextReader::from_surface_name(name.name.as_str())
                    .is_some() =>
            {
                self.refuse(span, "machine evaluation cannot observe execution context");
            }
            Expr::InterpolatedString(parts) => {
                for part in parts {
                    if let StringPart::Expr(value) | StringPart::StructuralExpr(value) = part {
                        if let Some(ty) = self
                            .output
                            .interpolation_display_types
                            .get(&SpanKey::in_module(&value.1, self.module_idx))
                        {
                            let intrinsic = ResolvedTy::from_ty(ty)
                                .ok()
                                .and_then(|ty| self.facts.builtin_display_plan(&ty));
                            // Allocation failure does not make a builtin
                            // conversion effectful. Authored Display bodies
                            // still require an explicit purity proof.
                            if intrinsic.is_none() {
                                self.refuse(
                                    &value.1,
                                    "machine evaluation cannot call a custom Display implementation",
                                );
                            }
                        }
                    }
                }
            }
            _ => {}
        }
    }
}
