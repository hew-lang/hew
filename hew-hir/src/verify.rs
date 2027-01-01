use rustc_hash::{FxHashMap as HashMap, FxHashSet as HashSet};
use std::ops::Range;
use std::sync::{Arc, OnceLock};

use crate::diagnostic::{HirDiagnostic, HirDiagnosticKind};
use crate::ids::{BindingId, HirNodeId, ItemId, ResolvedRef, ScopeId, SiteId};
use crate::node::{
    HirBinaryStep, HirBlock, HirExpr, HirExprKind, HirItem, HirLiteral, HirLiteralTest,
    HirMatchArmPredicate, HirModule, HirStmtKind, HirSupervisorDecl, HirVarSelfMethodTarget,
};
use hew_types::{BuiltinType, RcIntrinsicOp, ResolvedTy};

#[must_use]
pub fn verify_hir(module: &HirModule) -> Vec<HirDiagnostic> {
    analyze_hir(module).diagnostics
}

/// Structural diagnostics and source facts from one immutable HIR traversal.
///
/// The borrowed module keeps these facts tied to the representation that
/// produced them. A host that changes HIR must analyze the changed module.
#[derive(Debug)]
pub struct HirAnalysis<'a> {
    module: &'a HirModule,
    diagnostics: Vec<HirDiagnostic>,
    source_facts: HirSourceFacts,
    site_parents: HashMap<SiteId, Option<SiteId>>,
}

impl<'a> HirAnalysis<'a> {
    #[must_use]
    pub fn module(&self) -> &'a HirModule {
        self.module
    }

    #[must_use]
    pub fn diagnostics(&self) -> &[HirDiagnostic] {
        &self.diagnostics
    }

    #[must_use]
    pub fn site_sources(&self) -> &HashMap<SiteId, HirSiteSource> {
        &self.source_facts.sites
    }

    #[must_use]
    pub fn scope_extents(&self) -> &HashMap<ScopeId, HirScopeExtent> {
        &self.source_facts.scopes
    }

    #[must_use]
    pub fn site_parents(&self) -> &HashMap<SiteId, Option<SiteId>> {
        &self.site_parents
    }

    #[must_use]
    pub fn into_source_facts(self) -> HirSourceFacts {
        self.source_facts
    }
}

/// Authored source locations projected from HIR's canonical origin map.
#[derive(Debug)]
pub struct HirSourceFacts {
    pub sites: HashMap<SiteId, HirSiteSource>,
    pub scopes: HashMap<ScopeId, HirScopeExtent>,
    /// The lexical owner of each declaration, including patterns outside the body span.
    pub binding_scopes: HashMap<BindingId, Option<ScopeId>>,
    /// The file span index each item with a body was lowered from.
    pub item_files: HashMap<crate::ids::ItemId, u32>,
    /// The `Self` type of each impl method body.
    pub item_receivers: HashMap<crate::ids::ItemId, hew_types::ResolvedTy>,
    /// Sites corresponding to `return` statements or return expressions.
    pub return_sites: HashSet<SiteId>,
    /// Sites of lexical block closing delimiters, with the block's tail.
    pub scope_exit_sites: HashMap<SiteId, Option<SiteId>>,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct HirSiteSource {
    pub scope: Option<ScopeId>,
    pub span: Range<usize>,
    pub source_module: Option<String>,
    /// The file span index `span` indexes, when the enclosing item recorded one.
    pub file: Option<u32>,
}

/// One lexical block scope: its source extent and the scope enclosing it.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct HirScopeExtent {
    pub span: Range<usize>,
    pub parent: Option<ScopeId>,
    pub source_module: Option<String>,
    /// The file span index `span` indexes, when the enclosing item recorded one.
    pub file: Option<u32>,
}

/// A proof belongs to the exact immutable function that was lowered. A
/// host editing a function with `Arc::make_mut` gets a new allocation and
/// the ordinary verification walk. No module or program is retained here.
#[derive(Clone)]
pub(crate) struct SharedFunction {
    pub(crate) function: Arc<crate::HirFn>,
    proof: Arc<OnceLock<Verifier>>,
}

impl SharedFunction {
    pub(crate) fn new(function: crate::HirFn) -> Self {
        Self {
            function: Arc::new(function),
            proof: Arc::default(),
        }
    }
}

#[derive(Clone, Default)]
pub struct FunctionProofs(HashMap<ItemId, SharedFunction>);

impl FunctionProofs {
    pub(crate) fn register(&mut self, entry: SharedFunction) {
        self.0.insert(entry.function.id, entry);
    }
}

// Memoization is not part of the HIR value.
impl PartialEq for FunctionProofs {
    fn eq(&self, _: &Self) -> bool {
        true
    }
}

impl std::fmt::Debug for FunctionProofs {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("FunctionProofs").finish_non_exhaustive()
    }
}

/// Analyze structural contracts and collect source attribution together.
#[must_use]
pub fn analyze_hir(module: &HirModule) -> HirAnalysis<'_> {
    let sites = module.checked_sites.len();
    let mut verifier = Verifier {
        origins: std::sync::Arc::clone(&module.source_origins),
        pattern_scopes: module.pattern_scopes.clone(),
        site_spans: HashMap::with_capacity_and_hasher(sites, rustc_hash::FxBuildHasher),
        site_parents: HashMap::with_capacity_and_hasher(sites, rustc_hash::FxBuildHasher),
        nodes: HashSet::with_capacity_and_hasher(
            sites + module.items.len(),
            rustc_hash::FxBuildHasher,
        ),
        bindings: HashMap::with_capacity_and_hasher(
            (module.first_synthetic_binding.0 as usize).min(sites),
            rustc_hash::FxBuildHasher,
        ),
        ..Verifier::default()
    };
    verifier.module(module);
    HirAnalysis {
        module,
        diagnostics: verifier.diagnostics,
        source_facts: HirSourceFacts {
            sites: verifier.site_spans,
            scopes: verifier.scope_extents,
            binding_scopes: verifier.bindings,
            item_files: module.item_files.clone(),
            item_receivers: module.item_receivers.clone(),
            return_sites: verifier.return_sites,
            scope_exit_sites: verifier.scope_exit_sites,
        },
        site_parents: verifier.site_parents,
    }
}

#[derive(Debug, Default)]
struct Verifier {
    bindings: HashMap<BindingId, Option<ScopeId>>,
    pattern_scopes: crate::HirPatternScopes,
    origins: std::sync::Arc<hew_types::check::SourceSpanOrigins>,
    nodes: HashSet<HirNodeId>,
    diagnostics: Vec<HirDiagnostic>,
    extent_parts: Option<HashMap<ScopeId, Vec<Range<usize>>>>,
    current_source_module: Option<String>,
    current_source_file: Option<u32>,
    site_spans: HashMap<SiteId, HirSiteSource>,
    current_expr_parent: Option<SiteId>,
    site_parents: HashMap<SiteId, Option<SiteId>>,
    current_scope: Option<ScopeId>,
    scope_extents: HashMap<ScopeId, HirScopeExtent>,
    return_sites: HashSet<SiteId>,
    scope_exit_sites: HashMap<SiteId, Option<SiteId>>,
}

impl Verifier {
    fn checked_function(&mut self, module: &HirModule, func: &Arc<crate::HirFn>) {
        let Some(shared) = module
            .function_proofs
            .0
            .get(&func.id)
            .filter(|shared| Arc::ptr_eq(func, &shared.function))
        else {
            return self.function(func);
        };
        let proof = shared.proof.get_or_init(|| {
            // Record raw extents. Origin projection and attribution are
            // properties of the receiving module, including macro edits.
            let mut local = Self {
                extent_parts: Some(HashMap::default()),
                ..Self::default()
            };
            local.function(func);
            local
        });
        // Preserve global uniqueness diagnostics and pattern-table edits.
        if !proof.diagnostics.is_empty()
            || !self.nodes.is_disjoint(&proof.nodes)
            || proof
                .bindings
                .keys()
                .any(|id| self.bindings.contains_key(id))
            || proof.site_spans.keys().any(|id| {
                self.site_spans.contains_key(id)
                    || self.pattern_scopes.continuations.contains_key(id)
                    || self.pattern_scopes.fallthroughs.contains_key(id)
            })
        {
            return self.function(func);
        }
        self.nodes.extend(&proof.nodes);
        self.bindings.extend(&proof.bindings);
        self.site_parents.extend(&proof.site_parents);
        self.return_sites.extend(&proof.return_sites);
        self.scope_exit_sites.extend(&proof.scope_exit_sites);
        for (&id, site) in &proof.site_spans {
            let mut source = site.clone();
            source.source_module.clone_from(&self.current_source_module);
            source.file = self.current_source_file;
            if let Some(mapped) = self.origins.source_span(&source.span) {
                source.span = mapped.clone();
            }
            self.site_spans.insert(id, source);
        }
        for (&id, scope) in &proof.scope_extents {
            let mut extent = scope.clone();
            extent.source_module.clone_from(&self.current_source_module);
            extent.file = self.current_source_file;
            self.scope_extents.entry(id).or_insert(extent);
        }
        if let Some(scopes) = &proof.extent_parts {
            for (&id, parts) in scopes {
                self.project_extent(id, parts.iter());
            }
        }
    }

    fn function(&mut self, func: &crate::node::HirFn) {
        if func.failure_domain != hew_types::CallableFailureDomain::HewFault {
            self.diagnostics.push(self.diagnostic(
                HirDiagnosticKind::CheckerBoundaryViolation {
                    name: "callable failure domain".into(),
                    reason: "declaration disagrees with its failure ABI".into(),
                },
                func.span.clone(),
                "callable failure domain must agree with the checked declaration",
            ));
        }
        self.node(func.node, func.span.clone());
        if let Some(receiver) = func.var_self_receiver {
            let valid = !func.is_generator
                && func.params.first().is_some_and(|param| {
                    param.id == receiver
                        && param.mutable
                        && matches!(&func.return_ty, ResolvedTy::Tuple(fields)
                        if matches!(fields.as_slice(), [_, returned] if *returned == param.ty))
                });
            if !valid {
                self.diagnostics.push(self.diagnostic(
                    HirDiagnosticKind::CheckerBoundaryViolation {
                        name: "var self receiver".to_string(),
                        reason: "marker must name the mutable first parameter returned as Self".to_string(),
                    },
                    func.span.clone(),
                    "var self transfer requires one exact receiver binding and (result, Self) return type",
                ));
            }
        }
        for param in &func.params {
            self.binding(param.id, param.span.clone());
        }
        self.block(&func.body);
    }

    /// Supervisor declarations contribute their node, owner binding,
    /// construction parameters and every configuration expression. The
    /// parameters are in scope for those expressions, a closure's captures
    /// included.
    fn supervisor(&mut self, sup: &HirSupervisorDecl) {
        self.node(sup.node, sup.span.clone());
        self.binding(sup.owner.id, sup.owner.span.clone());
        for param in &sup.params {
            self.binding(param.id, param.span.clone());
        }
        for bound in [&sup.max_restarts, &sup.window_ns] {
            if let crate::node::SupervisorBound::Evaluated(expr) = bound {
                self.expr(expr);
            }
        }
        if let Some(backoff) = &sup.backoff {
            self.expr(backoff);
        }
        if let Some(interceptor) = &sup.interceptor {
            self.node(interceptor.node, interceptor.span.clone());
            for parameter in &interceptor.params {
                self.binding(parameter.id, parameter.span.clone());
            }
            self.block(&interceptor.body);
        }
        // Register each child's declaration site and every
        // key and size expression's real site. Without
        // this, MIR diagnostics that carry a supervisor child's
        // site (a missing required field, an unknown field name)
        // key into the analysis source map with an ID the table
        // never claims — silently rendering with no location, or
        // worse, numerically colliding with an unrelated site
        // that IS registered and rendering a wrong caret.
        for child in &sup.children {
            self.site(child.site, child.span.clone());
            for (_, arg) in &child.init_args {
                self.expr(arg);
            }
            for expr in child
                .count
                .iter()
                .chain(child.max.iter())
                .chain(child.stop.iter())
                .chain(child.backoff.iter())
            {
                self.expr(expr);
            }
        }
    }

    fn module(&mut self, module: &HirModule) {
        for item in &module.items {
            self.enter_item(module, item);
            match item {
                HirItem::Function(func) => self.checked_function(module, func),
                HirItem::TypeDecl(decl) => {
                    // Type declarations contribute only their HirNodeId
                    // uniqueness to the verifier — they carry no bindings,
                    // sites, or expressions to validate. The marker /
                    // consuming-method validations fire upstream in
                    // `lower_type_decl`.
                    self.node(decl.node, decl.span.clone());
                }
                HirItem::Record(record) => {
                    // Record declarations contribute only their HirNodeId
                    // uniqueness to the verifier — they carry no bindings,
                    // sites, or expressions to validate. The @linear-field
                    // guard fires upstream in `lower_record_decl`.
                    self.node(record.node, record.span.clone());
                }
                HirItem::Actor(actor) => {
                    self.node(actor.node, actor.span.clone());
                    for field in &actor.state_fields {
                        if let Some(default) = &field.default {
                            self.expr(default);
                        }
                        if field.deferred && field.default.is_some() {
                            self.diagnostics.push(self.diagnostic(
                                HirDiagnosticKind::CheckerBoundaryViolation {
                                    name: format!("actor field {}", field.name),
                                    reason: "a deferred init field cannot carry a default".to_string(),
                                },
                                field.span.clone(),
                                "a state field is initialized by its default or by init, never both",
                            ));
                        }
                    }
                    if let Some(bounds) = &actor.mailbox_bounds {
                        for binding in bounds.inputs.iter().flatten() {
                            self.binding(*binding, actor.span.clone());
                        }
                        self.expr(&bounds.capacity);
                        if let Some(waiters) = &bounds.waiters {
                            self.expr(waiters);
                        }
                    }
                    if let Some(init) = &actor.init {
                        for param in init.state_bindings.iter().chain(&init.params) {
                            self.binding(param.id, param.span.clone());
                        }
                        self.block(&init.body);
                    }
                    for receive in &actor.receive_handlers {
                        for param in receive.state_bindings.iter().chain(&receive.params) {
                            self.binding(param.id, param.span.clone());
                        }
                        self.block(&receive.body);
                    }
                    for method in &actor.methods {
                        for param in method.state_bindings.iter().chain(&method.params) {
                            self.binding(param.id, param.span.clone());
                        }
                        self.block(&method.body);
                    }
                    for hook in &actor.lifecycle_hooks {
                        for param in hook.state_bindings.iter().chain(&hook.params) {
                            self.binding(param.id, param.span.clone());
                        }
                        self.block(&hook.body);
                    }
                }
                HirItem::Supervisor(sup) => self.supervisor(sup),
                HirItem::Impl(block) => {
                    // V0b: impl-block metadata only contributes its own
                    // HirNodeId. The per-method bodies are emitted as
                    // sibling `HirItem::Function` entries and are walked
                    // through the `Function` arm above, so this arm only
                    // verifies the block's own node.
                    self.node(block.node, block.span.clone());
                }
                HirItem::ExternFn(ef) => {
                    if Some(ef.failure_domain)
                        != hew_types::CallableFailureDomain::for_extern_abi(&ef.abi)
                    {
                        self.diagnostics.push(self.diagnostic(
                            HirDiagnosticKind::CheckerBoundaryViolation {
                                name: "callable failure domain".into(),
                                reason: "declaration disagrees with its failure ABI".into(),
                            },
                            ef.span.clone(),
                            "callable failure domain must agree with the checked declaration",
                        ));
                    }
                    // Extern fns have no body, no parameter bindings — only
                    // their own HirNodeId contributes to uniqueness. The
                    // signature is verified by the checker before lowering.
                    self.node(ef.node, ef.span.clone());
                }
                HirItem::Const(c) => {
                    self.node(c.node, c.span.clone());
                    self.expr(&c.value);
                }
            }
            self.leave_item();
        }
    }

    fn diagnostic(
        &self,
        kind: HirDiagnosticKind,
        span: std::ops::Range<usize>,
        note: impl Into<String>,
    ) -> HirDiagnostic {
        HirDiagnostic::new(kind, span, note).with_source_module(self.current_source_module.clone())
    }

    /// The checker may preserve an unsupported target for diagnostics while
    /// recovering its surrounding expression.  That sentinel must never cross
    /// into an executable HIR call carrier: later phases intentionally consume
    /// the structured target and have no name-based recovery path.
    fn executable_call_target(&mut self, target: &hew_types::CallTarget, expr: &HirExpr) {
        if let hew_types::CallTarget::Unsupported { reason } = target {
            self.diagnostics.push(self.diagnostic(
                HirDiagnosticKind::CheckerBoundaryViolation {
                    name: "call target".to_string(),
                    reason: reason.clone(),
                },
                expr.span.clone(),
                "unsupported checker call target must not reach executable HIR",
            ));
        }
    }

    fn destructure_bindings(
        &mut self,
        value: &HirExpr,
        fields: &[crate::node::HirDestructureField],
    ) {
        self.initializer(value);
        for binding in fields.iter().filter_map(|field| field.binding.as_ref()) {
            self.binding(binding.id, binding.span.clone());
        }
    }

    fn enter_scope(&mut self, id: ScopeId, span: Range<usize>) {
        let parent = self.current_scope.replace(id);
        self.scope_extents
            .entry(id)
            .or_insert_with(|| HirScopeExtent {
                span,
                parent,
                source_module: self.current_source_module.clone(),
                file: self.current_source_file,
            });
    }

    fn initializer(&mut self, value: &HirExpr) {
        self.expr(value);
        if let Some(&scope) = self.pattern_scopes.continuations.get(&value.site) {
            let end = self
                .current_scope
                .map_or(value.span.end, |id| self.scope_extents[&id].span.end);
            self.enter_scope(scope, value.span.end..end);
        }
    }

    fn block(&mut self, block: &HirBlock) {
        self.node(block.node, 0..0);
        if let Some((site, span)) = &block.exit {
            self.site(*site, span.clone());
            self.scope_exit_sites
                .insert(*site, block.tail.as_ref().map(|tail| tail.site));
        }
        let enclosing = self.current_scope;
        self.enter_scope(block.scope, block.span.clone());
        self.block_body(block);
        self.project_extent(
            block.scope,
            block
                .statements
                .iter()
                .map(|stmt| &stmt.span)
                .chain(block.tail.iter().map(|expr| &expr.span)),
        );
        self.current_scope = enclosing;
    }

    // Keep the lexical end for pattern continuations until the scope closes.
    // Generated spans can have different origins, so project each part
    // before combining them. Empty blocks keep their declared span.
    fn project_extent<'a>(
        &mut self,
        scope: ScopeId,
        spans: impl Iterator<Item = &'a Range<usize>>,
    ) {
        if let Some(parts) = &mut self.extent_parts {
            parts.insert(scope, spans.cloned().collect());
            return;
        }
        let parts = spans.map(|span| self.origins.source_span(span).unwrap_or(span).clone());
        if let Some(extent) = parts.reduce(|a, b| a.start.min(b.start)..a.end.max(b.end)) {
            self.scope_extents
                .get_mut(&scope)
                .expect("entered scope")
                .span = extent;
        }
    }

    fn block_body(&mut self, block: &HirBlock) {
        for stmt in &block.statements {
            self.node(stmt.node, stmt.span.clone());
            match &stmt.kind {
                HirStmtKind::Let(binding, value) => {
                    if let Some(value) = value {
                        self.initializer(value);
                    }
                    self.binding(binding.id, binding.span.clone());
                }
                HirStmtKind::Destructure { value, fields } => {
                    self.destructure_bindings(value, fields);
                }
                HirStmtKind::Assign { target, value, .. } => {
                    self.expr(target);
                    self.expr(value);
                }
                HirStmtKind::Expr(expr) => self.expr(expr),
                HirStmtKind::Return { value, site } => {
                    if let Some(site) = site {
                        self.site(*site, stmt.span.clone());
                        self.return_sites.insert(*site);
                    }
                    if let Some(expr) = value {
                        self.expr(expr);
                    }
                }
                HirStmtKind::Defer { body, .. } => self.expr(body),
            }
        }
        if let Some(tail) = &block.tail {
            self.expr(tail);
        }
    }

    fn expr(&mut self, expr: &HirExpr) {
        let enclosing = self.current_scope;
        if let Some(first_arm) = self.pattern_scopes.fallthroughs.get(&expr.site) {
            self.current_scope = self.scope_extents[first_arm].parent;
        }
        let parent = self.current_expr_parent.replace(expr.site);
        self.site_parents.insert(expr.site, parent);
        hew_parser::stack::ensure_sufficient_stack(|| self.expr_inner(expr));
        self.current_expr_parent = parent;
        self.current_scope = enclosing;
    }

    /// A chain's intermediate values are expressions of their own: each has
    /// a node and site, and is the parent of the operands it combines.
    fn binary_chain(&mut self, expr: &HirExpr, first: &HirExpr, steps: &[HirBinaryStep]) {
        let value_site = |index: usize| {
            steps
                .get(index)
                .and_then(|step| step.result.as_ref())
                .map_or(expr.site, |result| result.site)
        };
        let last = steps.len().saturating_sub(1);
        for (index, step) in steps.iter().enumerate() {
            match &step.result {
                Some(result) if index < last => {
                    self.node(result.node, result.span.clone());
                    self.site(result.site, result.span.clone());
                    self.site_parents
                        .insert(result.site, Some(value_site(index + 1)));
                }
                None if index == last => {}
                _ => self.diagnostics.push(self.diagnostic(
                    HirDiagnosticKind::CheckerBoundaryViolation {
                        name: "binary chain".to_string(),
                        reason:
                            "only the last step's value is the enclosing expression".to_string(),
                    },
                    expr.span.clone(),
                    "a binary chain step lacks its result facts",
                )),
            }
        }
        let parent = self.current_expr_parent;
        for (index, operand) in HirExprKind::binary_operands(first, steps).enumerate() {
            self.current_expr_parent = Some(value_site(index.saturating_sub(1)));
            self.expr(operand);
        }
        self.current_expr_parent = parent;
    }

    /// A call evaluates each of its arguments exactly once.
    fn evaluation_order(&mut self, expr: &HirExpr) {
        let (HirExprKind::Call {
            args,
            evaluation_order: order,
            ..
        }
        | HirExprKind::CallDynMethod {
            args,
            evaluation_order: order,
            ..
        }
        | HirExprKind::CallTraitMethodStatic {
            args,
            evaluation_order: order,
            ..
        }
        | HirExprKind::VarSelfMethodCall {
            args,
            evaluation_order: order,
            ..
        }
        | HirExprKind::ActorAsk {
            args,
            evaluation_order: order,
            ..
        }
        | HirExprKind::ActorMessage {
            args,
            evaluation_order: order,
            ..
        }
        | HirExprKind::ActorGenStream {
            args,
            evaluation_order: order,
            ..
        }) = &expr.kind
        else {
            return;
        };
        if order.is_empty() {
            return;
        }
        let mut sorted = order.clone();
        sorted.sort_unstable();
        if !sorted.iter().copied().eq(0..args.len()) {
            self.diagnostics.push(self.diagnostic(
                HirDiagnosticKind::CheckerBoundaryViolation {
                    name: "call evaluation order".to_string(),
                    reason: format!(
                        "evaluation order {order:?} is not a permutation of {} arguments",
                        args.len()
                    ),
                },
                expr.span.clone(),
                "a call must evaluate each argument exactly once",
            ));
        }
    }

    #[expect(
        clippy::too_many_lines,
        reason = "exhaustive match remains in one structural HIR walker"
    )]
    fn expr_inner(&mut self, expr: &HirExpr) {
        self.node(expr.node, expr.span.clone());
        self.evaluation_order(expr);
        self.site(expr.site, expr.span.clone());

        match &expr.kind {
            HirExprKind::RcIntrinsic {
                op,
                receiver,
                value,
                result_ty,
                ..
            } => {
                let operands_valid = match op {
                    RcIntrinsicOp::New => receiver.is_none() && value.is_some(),
                    RcIntrinsicOp::Set => receiver.is_some() && value.is_some(),
                    RcIntrinsicOp::Clone
                    | RcIntrinsicOp::GetCopy
                    | RcIntrinsicOp::Downgrade
                    | RcIntrinsicOp::StrongCount
                    | RcIntrinsicOp::WeakCount
                    | RcIntrinsicOp::IsUnique
                    | RcIntrinsicOp::WeakClone
                    | RcIntrinsicOp::WeakUpgrade => receiver.is_some() && value.is_none(),
                };
                if !operands_valid || &expr.ty != result_ty {
                    self.diagnostics.push(self.diagnostic(
                        HirDiagnosticKind::CheckerBoundaryViolation {
                            name: format!("Rc/Weak intrinsic {op:?}"),
                            reason: "operand shape or result type is inconsistent".to_string(),
                        },
                        expr.span.clone(),
                        "typed Rc/Weak intrinsic failed HIR validation",
                    ));
                }
                for operand in receiver.iter().chain(value.iter()) {
                    self.expr(operand);
                }
            }
            HirExprKind::BindingRef { resolved, name } => {
                if *resolved == ResolvedRef::Unresolved {
                    self.diagnostics.push(self.diagnostic(
                        HirDiagnosticKind::UnresolvedSymbol { name: name.clone() },
                        expr.span.clone(),
                        "resolved HIR contains an unresolved binding reference",
                    ));
                }
            }
            HirExprKind::Binary { first, steps } => self.binary_chain(expr, first, steps),
            HirExprKind::IdentityCompare { left, right } => {
                self.expr(left);
                self.expr(right);
            }
            HirExprKind::Unary { operand, .. } | HirExprKind::WireCodec { operand, .. } => {
                self.expr(operand);
            }
            HirExprKind::NumericCast {
                value,
                from_ty,
                to_ty,
            }
            | HirExprKind::SaturatingWidthCast {
                value,
                from_ty,
                to_ty,
                ..
            }
            | HirExprKind::TryWidthCast {
                value,
                from_ty,
                to_ty,
                ..
            } => {
                let node_name = match &expr.kind {
                    HirExprKind::SaturatingWidthCast { .. } => "saturating width cast",
                    HirExprKind::TryWidthCast { .. } => "try width cast",
                    _ => "numeric cast",
                };
                self.expr(value);
                if value.ty != *from_ty {
                    self.diagnostics.push(self.diagnostic(
                        HirDiagnosticKind::CheckerBoundaryViolation {
                            name: node_name.to_string(),
                            reason: format!(
                                "cast source metadata {} disagrees with value type {}",
                                from_ty.user_facing(),
                                value.ty.user_facing()
                            ),
                        },
                        expr.span.clone(),
                        "cast source type metadata must match the lowered operand",
                    ));
                }
                let expected_expr_ty = if matches!(expr.kind, HirExprKind::TryWidthCast { .. }) {
                    ResolvedTy::Named {
                        args: vec![to_ty.clone()],
                        head: hew_types::TypeHead::Builtin(BuiltinType::Option),
                        is_opaque: false,
                    }
                } else {
                    to_ty.clone()
                };
                if expr.ty != expected_expr_ty {
                    self.diagnostics.push(self.diagnostic(
                        HirDiagnosticKind::CheckerBoundaryViolation {
                            name: node_name.to_string(),
                            reason: format!(
                                "cast result metadata {} disagrees with expression type {}",
                                expected_expr_ty.user_facing(),
                                expr.ty.user_facing()
                            ),
                        },
                        expr.span.clone(),
                        "cast result type metadata must match the expression type",
                    ));
                }
                if !from_ty.can_lower_cast_to(to_ty) {
                    self.diagnostics.push(self.diagnostic(
                        HirDiagnosticKind::CheckerBoundaryViolation {
                            name: node_name.to_string(),
                            reason: format!(
                                "cast from {} to {} is outside the checker-admitted numeric matrix",
                                from_ty.user_facing(),
                                to_ty.user_facing()
                            ),
                        },
                        expr.span.clone(),
                        "cast HIR node carries a non-numeric cast",
                    ));
                }
            }
            HirExprKind::ArrayLiteral { elements } => {
                // Lowering to SIR converts each element to the array's type.
                if !matches!(&expr.ty, ResolvedTy::Array(_, len)
                    if usize::try_from(*len).ok() == Some(elements.len()))
                {
                    self.diagnostics.push(self.diagnostic(
                        HirDiagnosticKind::CheckerBoundaryViolation {
                            name: "fixed array literal".into(),
                            reason:
                                "the literal's length disagrees with the checked array type".into(),
                        },
                        expr.span.clone(),
                        "fixed array literal must have its checked length",
                    ));
                }
                for element in elements {
                    self.expr(element);
                }
            }
            HirExprKind::ArrayRepeat { value } => {
                if !matches!(&expr.ty, ResolvedTy::Array(_, _)) {
                    self.diagnostics.push(self.diagnostic(
                        HirDiagnosticKind::CheckerBoundaryViolation {
                            name: "fixed array repeat".into(),
                            reason: "the repeat has no array type".into(),
                        },
                        expr.span.clone(),
                        "fixed array repeat must have an array type",
                    ));
                }
                self.expr(value);
            }
            HirExprKind::TupleLiteral { elements } => {
                // Arity check: expr.ty must be ResolvedTy::Tuple with width
                // matching elements.len(). Checker-authoritative invariant: the
                // lowering pass reads tuple types from TypeCheckOutput.expr_types,
                // never re-derives them. A mismatch here surfaces a checker/HIR
                // boundary violation (poison in the side-table), not a user error.
                match &expr.ty {
                    ResolvedTy::Tuple(fields) => {
                        if fields.len() != elements.len() {
                            self.diagnostics.push(self.diagnostic(
                                HirDiagnosticKind::CheckerBoundaryViolation {
                                    name: "tuple literal".to_string(),
                                    reason: format!(
                                        "tuple type has arity {} but literal has {} elements",
                                        fields.len(),
                                        elements.len()
                                    ),
                                },
                                expr.span.clone(),
                                "tuple literal element count does not match declared type width",
                            ));
                        }
                    }
                    // A zero-element tuple literal `()` whose resolved type is
                    // `ResolvedTy::Unit` is structurally valid: the checker
                    // accepts `Ok(())` and `Result<(),E>` returns (fixture
                    // `result_constructors_accept_unit_payloads` passes), but
                    // `()` resolves to `Unit` rather than `Tuple([])`, so it
                    // must be admitted here rather than rejected as a
                    // CheckerBoundaryViolation. Non-empty literals with a
                    // non-tuple type still fail closed below.
                    ResolvedTy::Unit if elements.is_empty() => {}
                    other => {
                        self.diagnostics.push(self.diagnostic(
                            HirDiagnosticKind::CheckerBoundaryViolation {
                                name: "tuple literal".to_string(),
                                reason: format!("expected tuple type, got {}", other.user_facing()),
                            },
                            expr.span.clone(),
                            "tuple literal must have tuple type",
                        ));
                    }
                }

                for elem in elements {
                    self.expr(elem);
                }
            }
            HirExprKind::Call {
                target,
                callee,
                args,
                ..
            } => {
                self.executable_call_target(target, expr);

                self.expr(callee);
                for arg in args {
                    self.expr(arg);
                }
            }
            HirExprKind::ChildrenOperation { receiver: x, .. } => {
                self.expr(x);
            }
            HirExprKind::StartMember { owner: x, args, .. } => {
                self.expr(x);
                for (_, x) in args {
                    self.expr(x);
                }
            }
            HirExprKind::Spawn { args, .. } => {
                for (_, arg) in args {
                    self.expr(arg);
                }
            }
            HirExprKind::CallDynMethod {
                target,
                receiver,
                args,
                ..
            }
            | HirExprKind::ResolvedImplCall {
                target,
                receiver,
                args,
                ..
            } => {
                self.executable_call_target(target, expr);

                self.expr(receiver);
                for arg in args {
                    self.expr(arg);
                }
            }
            HirExprKind::CallTraitMethodStatic {
                target,
                receiver,
                args,
                ..
            } => {
                self.executable_call_target(target, expr);
                for operand in receiver.receiver().into_iter().chain(args) {
                    self.expr(operand);
                }
            }
            HirExprKind::VarSelfMethodCall {
                call_target,
                target,
                receiver,
                args,
                ..
            } => {
                self.executable_call_target(call_target, expr);
                if !matches!(
                    (target, call_target),
                    (
                        HirVarSelfMethodTarget::Direct,
                        hew_types::CallTarget::User(_) | hew_types::CallTarget::ImplMethod(_)
                    ) | (
                        HirVarSelfMethodTarget::StaticTrait { .. },
                        hew_types::CallTarget::StaticTraitMethod { .. }
                    )
                ) {
                    self.diagnostics.push(self.diagnostic(
                        HirDiagnosticKind::CheckerBoundaryViolation {
                            name: "var self call target".to_string(),
                            reason: "dispatch must retain its structured direct or static-trait target".to_string(),
                        },
                        expr.span.clone(),
                        "var self calls cannot select a receiver transfer from an endpoint spelling",
                    ));
                }

                self.expr(receiver);
                for arg in args {
                    self.expr(arg);
                }
            }
            HirExprKind::ActorAsk { receiver, args, .. }
            | HirExprKind::ActorMessage { receiver, args, .. }
            | HirExprKind::ActorDelivery { receiver, args, .. }
            | HirExprKind::ActorGenStream { receiver, args, .. } => {
                self.expr(receiver);
                for arg in args {
                    self.expr(arg);
                }
            }
            HirExprKind::Block(block) | HirExprKind::CollectionLiteralBlock(block) => {
                self.block(block);
            }
            HirExprKind::If {
                condition,
                then_expr,
                else_expr,
            } => {
                self.expr(condition);
                self.expr(then_expr);
                if let Some(else_expr) = else_expr {
                    self.expr(else_expr);
                }
            }
            HirExprKind::StructInit { fields, base, .. } => {
                for (_, field) in fields {
                    self.expr(field);
                }
                if let Some(base) = base {
                    self.expr(base);
                }
            }
            HirExprKind::FieldAccess { object, .. } => {
                self.expr(object);
            }
            HirExprKind::ContextReader { .. }
            | HirExprKind::Literal(_)
            | HirExprKind::RegexLiteralRef { .. }
            | HirExprKind::Break { .. }
            | HirExprKind::Continue { .. }
            | HirExprKind::ActorSelf => {}
            HirExprKind::Scope { body, .. }
            | HirExprKind::ForkBlock { body, .. }
            | HirExprKind::Loop { body, .. } => self.block(body),
            HirExprKind::ScopeRecovery {
                scope,
                error,
                handler,
            } => {
                self.expr(scope);
                self.binding(error.id, error.span.clone());
                self.expr(handler);
            }
            HirExprKind::With {
                snapshot,
                bindings,
                body,
            } => {
                self.binding(snapshot.id, snapshot.span.clone());
                for (_, value) in bindings {
                    self.expr(value);
                }
                self.block(body);
            }
            HirExprKind::ScopeDeadline { duration, body, .. } => {
                self.expr(duration);
                self.block(body);
            }
            HirExprKind::AwaitTask { operand, .. } => self.expr(operand),
            HirExprKind::Select(select) => {
                for arm in &select.arms {
                    match &arm.kind {
                        crate::node::HirSelectArmKind::StreamNext { stream } => {
                            self.expr(stream);
                        }
                        crate::node::HirSelectArmKind::ConnectionReceive { call }
                        | crate::node::HirSelectArmKind::Call { call } => {
                            self.expr(call);
                        }
                        crate::node::HirSelectArmKind::TaskAwait { task } => {
                            self.expr(task);
                        }
                        crate::node::HirSelectArmKind::AfterTimer { duration } => {
                            self.expr(duration);
                        }
                    }
                    let enclosing = self.current_scope;
                    if let Some(scope) = arm.scope {
                        self.enter_scope(scope, arm.body.span.clone());
                    }
                    if let Some(binding) = arm.binding_id {
                        self.binding(binding, arm.body.span.clone());
                    }
                    self.expr(&arm.body);
                    self.current_scope = enclosing;
                }
            }
            HirExprKind::Closure {
                params,
                body,
                captures,
                ..
            } => {
                // A closure has its own subprogram, even inside a binding arm.
                self.current_scope = None;
                // Register the closure's own parameters BEFORE walking the
                // body: a nested closure in the body may capture one of these
                // params (`|x| { |y| x + y }`), and the capture-declared check
                // below resolves `capture.binding` against `self.bindings`.
                // Without this the inner capture of an outer-closure param is
                // a spurious DanglingRef — exactly the path actor methods and
                // named-fn bodies already register (see the actor-method and
                // Function arms). Mirrors that registration here.
                for param in params {
                    self.binding(param.id, param.span.clone());
                }

                self.expr(body);

                let mut seen = rustc_hash::FxHashSet::default();
                for capture in captures {
                    if !self.bindings.contains_key(&capture.binding) {
                        self.diagnostics.push(self.diagnostic(
                            HirDiagnosticKind::DanglingRef {
                                resolved: ResolvedRef::Binding(capture.binding),
                            },
                            expr.span.clone(),
                            "closure capture references a binding not declared in resolved HIR",
                        ));
                    }
                    if !seen.insert(capture.binding) {
                        self.diagnostics.push(self.diagnostic(
                            HirDiagnosticKind::DuplicateBindingId {
                                id: capture.binding,
                            },
                            expr.span.clone(),
                            "closure capture list contains the same binding more than once",
                        ));
                    }
                }
            }
            HirExprKind::GenBlock {
                body,
                yield_ty,
                return_ty,
                captures,
            } => {
                // Each gen capture must reference a binding that exists in the
                // resolved HIR, and no binding may appear twice (the env field
                // layout is keyed by binding — duplicates would collide). Mirrors
                // the closure/lambda capture verification above.
                let mut seen_captures = rustc_hash::FxHashSet::default();
                for capture in captures {
                    if !self.bindings.contains_key(&capture.binding) {
                        self.diagnostics.push(self.diagnostic(
                            HirDiagnosticKind::DanglingRef {
                                resolved: ResolvedRef::Binding(capture.binding),
                            },
                            expr.span.clone(),
                            "generator capture references a binding not declared in resolved HIR",
                        ));
                    }
                    if !seen_captures.insert(capture.binding) {
                        self.diagnostics.push(self.diagnostic(
                            HirDiagnosticKind::DuplicateBindingId {
                                id: capture.binding,
                            },
                            expr.span.clone(),
                            "generator capture list contains the same binding more than once",
                        ));
                    }
                }
                match expr.ty.generator_parts() {
                    Some((yielded, returned)) => {
                        if yielded != yield_ty || returned != return_ty {
                            self.diagnostics.push(self.diagnostic(
                                HirDiagnosticKind::CheckerBoundaryViolation {
                                    name: "gen block".to_string(),
                                    reason: format!(
                                        "GenBlock carries Yield={}, Return={} but expr type is {}",
                                        yield_ty.user_facing(),
                                        return_ty.user_facing(),
                                        expr.ty.user_facing()
                                    ),
                                },
                                expr.span.clone(),
                                "gen block HIR metadata disagrees with its expression type",
                            ));
                        }
                    }
                    None => {
                        self.diagnostics.push(self.diagnostic(
                            HirDiagnosticKind::CheckerBoundaryViolation {
                                name: "gen block".to_string(),
                                reason: format!(
                                    "expected Generator<Yield, Return>, got {}",
                                    expr.ty.user_facing()
                                ),
                            },
                            expr.span.clone(),
                            "gen block HIR expression does not have Generator type",
                        ));
                    }
                }

                self.block(body);
            }
            HirExprKind::Yield { value, yield_ty } => {
                if expr.ty != ResolvedTy::Unit {
                    self.diagnostics.push(self.diagnostic(
                        HirDiagnosticKind::CheckerBoundaryViolation {
                            name: "yield".to_string(),
                            reason: format!(
                                "yield expression has non-unit result type {}",
                                expr.ty.user_facing()
                            ),
                        },
                        expr.span.clone(),
                        "yield HIR expression result type must be unit",
                    ));
                }
                if let Some(value) = value {
                    self.expr(value);
                    // An inferred generator or a function can be yielded
                    // through a written type. SIR verifies the view when
                    // moving the item.
                    let callable = |ty: &ResolvedTy| {
                        matches!(
                            ty.callable_body(),
                            ResolvedTy::Function { .. } | ResolvedTy::Closure { .. }
                        )
                    };
                    let view = (value.ty.generator_parts().is_some()
                        && yield_ty.generator_parts().is_some())
                        || (callable(&value.ty) && callable(yield_ty));
                    if value.ty != *yield_ty && !view {
                        self.diagnostics.push(self.diagnostic(
                            HirDiagnosticKind::CheckerBoundaryViolation {
                                name: "yield".to_string(),
                                reason: format!(
                                    "yield value type {} disagrees with enclosing Yield {}",
                                    value.ty.user_facing(),
                                    yield_ty.user_facing()
                                ),
                            },
                            value.span.clone(),
                            "yield value type does not match enclosing generator Yield type",
                        ));
                    }
                }
            }
            HirExprKind::TupleIndex { tuple, .. } => {
                self.expr(tuple);
            }
            HirExprKind::Index { container, index }
            | HirExprKind::BorrowedIndex { container, index } => {
                self.expr(container);
                self.expr(index);
            }
            HirExprKind::Slice {
                container,
                start,
                end,
            } => {
                self.expr(container);
                if let Some(s) = start {
                    self.expr(s);
                }
                if let Some(e) = end {
                    self.expr(e);
                }
            }
            HirExprKind::CoerceToDynTrait { value, .. } => {
                self.expr(value);
            }
            HirExprKind::GeneratorNext { receiver, .. }
            | HirExprKind::SettleCursor { cursor: receiver }
            | HirExprKind::RecordCloneCall { src: receiver, .. } => {
                self.expr(receiver);
            }
            HirExprKind::CallableSpecialize { source, type_args } => {
                if source.ty.instantiate_callable(type_args).as_ref() != Some(&expr.ty) {
                    self.diagnostics.push(HirDiagnostic::new(
                        HirDiagnosticKind::CheckerBoundaryViolation {
                            name: "callable specialization".into(),
                            reason: "specialized signature differs from checked arguments".into(),
                        },
                        expr.span.clone(),
                        "invalid callable specialization",
                    ));
                }
                self.expr(source);
            }
            HirExprKind::SubsumedValue { source, .. } => self.expr(source),
            HirExprKind::Interpolation { segments } => {
                for value in segments
                    .iter()
                    .filter_map(crate::HirInterpolationSegment::value)
                {
                    self.expr(value);
                }
            }
            HirExprKind::MachineVariantCtor { payload, .. } => {
                if let Some(fields) = payload {
                    for (_, val) in fields {
                        self.expr(val);
                    }
                }
            }
            HirExprKind::While {
                condition, body, ..
            } => {
                self.expr(condition);
                self.block(body);
            }
            HirExprKind::Match { scrutinee, arms } => {
                self.expr(scrutinee);
                for arm in arms {
                    let enclosing = self.current_scope;
                    if let Some(scope) = arm.scope {
                        self.enter_scope(scope, arm.span.clone());
                    }
                    match &arm.predicate {
                        HirMatchArmPredicate::Literal { lit, ty } => {
                            self.match_literal_predicate(lit, ty, arm.span.clone());
                        }
                        HirMatchArmPredicate::Range { start, end, ty, .. } => {
                            self.match_range_predicate(start, end, ty, arm.span.clone());
                        }
                        HirMatchArmPredicate::RecordProject { ty } => {
                            self.match_record_project_predicate(
                                ty,
                                &scrutinee.ty,
                                arm.span.clone(),
                            );
                        }
                        HirMatchArmPredicate::TupleProject { arity } => {
                            self.match_tuple_project_predicate(
                                *arity,
                                &scrutinee.ty,
                                &arm.bindings,
                                arm.span.clone(),
                            );
                        }
                        HirMatchArmPredicate::Binding { binding_id, .. } => {
                            self.binding(*binding_id, arm.span.clone());
                        }
                        HirMatchArmPredicate::Wildcard
                        | HirMatchArmPredicate::EnumVariant { .. }
                        | HirMatchArmPredicate::Regex { .. } => {}
                    }
                    for predicate in &arm.payload_predicates {
                        self.match_literal_test(&predicate.test, &predicate.ty, arm.span.clone());
                    }
                    self.nested_payload_predicates(
                        &arm.payload_variant_predicates,
                        arm.span.clone(),
                    );
                    for binding in &arm.bindings {
                        self.binding(binding.binding, binding.span.clone());
                    }
                    for statement in &arm.pattern_bindings {
                        self.node(statement.node, statement.span.clone());
                        if let HirStmtKind::Destructure { value, fields } = &statement.kind {
                            self.destructure_bindings(value, fields);
                        } else {
                            self.diagnostics.push(self.diagnostic(
                                HirDiagnosticKind::CheckerBoundaryViolation {
                                    name: "match pattern binding".into(),
                                    reason:
                                        "pattern binding is not an aggregate destructure".into(),
                                },
                                statement.span.clone(),
                                "match arm contains an invalid pattern-binding plan",
                            ));
                        }
                    }
                    if let Some(guard) = &arm.guard {
                        self.expr(guard);
                    }
                    self.expr(&arm.body);
                    if let Some(scope) = arm.scope {
                        self.project_extent(
                            scope,
                            arm.guard
                                .iter()
                                .map(|guard| &guard.span)
                                .chain(std::iter::once(&arm.body.span)),
                        );
                    }
                    self.current_scope = enclosing;
                }
            }
            HirExprKind::RangeValue { start, end, .. } => {
                self.expr(start);
                self.expr(end);
            }
            HirExprKind::RangeAdapt { range, adapter } => {
                self.expr(range);
                if let crate::HirRangeAdapter::Step(step) = adapter {
                    self.expr(step);
                }
            }
            HirExprKind::ForRange {
                range,
                body,
                binding,
                walks,
                ..
            } => {
                self.expr(range);
                if let Some(walks) = walks {
                    self.expr(walks);
                }
                self.binding_in(binding.id, binding.span.clone(), Some(body.scope));
                self.block(body);
            }
            HirExprKind::Return { value, .. } => {
                self.return_sites.insert(expr.site);
                if let Some(value) = value {
                    self.expr(value);
                }
            }
            HirExprKind::Unsupported(reason) => {
                self.diagnostics.push(self.diagnostic(
                    HirDiagnosticKind::CheckerBoundaryViolation {
                        name: "HIR expression".to_string(),
                        reason: reason.clone(),
                    },
                    expr.span.clone(),
                    "incomplete HIR must stop before semantic lowering",
                ));
            }
        }
    }

    fn binding(&mut self, id: BindingId, span: std::ops::Range<usize>) {
        self.binding_in(id, span, self.current_scope);
    }

    fn binding_in(&mut self, id: BindingId, span: Range<usize>, scope: Option<ScopeId>) {
        if self.bindings.insert(id, scope).is_some() {
            self.diagnostics.push(self.diagnostic(
                HirDiagnosticKind::DuplicateBindingId { id },
                span,
                "binding id reused inside resolved HIR",
            ));
        }
    }

    fn nested_payload_predicates(
        &mut self,
        predicates: &[crate::node::HirPayloadVariantPredicate],
        span: Range<usize>,
    ) {
        for predicate in predicates {
            for binding in &predicate.bindings {
                self.binding(binding.binding, binding.span.clone());
            }
            for literal in &predicate.literals {
                self.match_literal_test(&literal.test, &literal.ty, span.clone());
            }
            self.nested_payload_predicates(&predicate.nested, span.clone());
        }
    }

    fn match_literal_test(&mut self, test: &HirLiteralTest, ty: &ResolvedTy, span: Range<usize>) {
        match test {
            HirLiteralTest::Equal(lit) => self.match_literal_predicate(lit, ty, span),
            HirLiteralTest::Range { start, end, .. } => {
                self.match_range_predicate(start, end, ty, span);
            }
        }
    }

    /// A range compares integers or `char`s, so both bounds must be one of
    /// those at the checked slot type.
    fn match_range_predicate(
        &mut self,
        start: &HirLiteral,
        end: &HirLiteral,
        ty: &ResolvedTy,
        span: Range<usize>,
    ) {
        let ordered = |bound: &HirLiteral| match (bound, ty) {
            (HirLiteral::Integer(_), ty) => ty.is_integer(),
            (HirLiteral::Char(_), ResolvedTy::Char) => true,
            _ => false,
        };
        if !(ordered(start) && ordered(end)) {
            self.diagnostics.push(self.diagnostic(
                HirDiagnosticKind::CheckerBoundaryViolation {
                    name: "range match predicate".to_string(),
                    reason: format!(
                        "range {start:?} to {end:?} disagrees with checked scrutinee type {ty:?}"
                    ),
                },
                span,
                "range predicates compare integers or chars of the checked type",
            ));
        }
    }

    fn match_literal_predicate(&mut self, lit: &HirLiteral, ty: &ResolvedTy, span: Range<usize>) {
        let valid = match (lit, ty) {
            (HirLiteral::Integer(_), ty) => ty.is_integer_literal_match_scrutinee(),
            (HirLiteral::Float(_), ResolvedTy::F32 | ResolvedTy::F64)
            | (HirLiteral::Bool(_), ResolvedTy::Bool)
            | (HirLiteral::Char(_), ResolvedTy::Char)
            | (HirLiteral::String(_), ResolvedTy::String)
            | (HirLiteral::Duration(_), ResolvedTy::Duration)
            | (HirLiteral::Unit, ResolvedTy::Unit) => true,
            _ => false,
        };
        if !valid {
            self.diagnostics.push(self.diagnostic(
                HirDiagnosticKind::CheckerBoundaryViolation {
                    name: "literal match predicate".to_string(),
                    reason: format!("literal {lit:?} disagrees with checked scrutinee type {ty:?}"),
                },
                span,
                "literal predicates must preserve the checked scalar type",
            ));
        }
    }

    fn match_record_project_predicate(
        &mut self,
        predicate_ty: &ResolvedTy,
        scrutinee_ty: &ResolvedTy,
        span: Range<usize>,
    ) {
        if predicate_ty != scrutinee_ty || !matches!(predicate_ty, ResolvedTy::Named { .. }) {
            self.diagnostics.push(self.diagnostic(
                HirDiagnosticKind::CheckerBoundaryViolation {
                    name: "record match project".to_string(),
                    reason: format!(
                        "predicate type {} disagrees with scrutinee type {}",
                        predicate_ty.user_facing(),
                        scrutinee_ty.user_facing()
                    ),
                },
                span,
                "record project predicates must carry the resolved record scrutinee type",
            ));
        }
    }

    fn match_tuple_project_predicate(
        &mut self,
        arity: u32,
        scrutinee_ty: &ResolvedTy,
        bindings: &[crate::node::HirMatchArmBinding],
        span: Range<usize>,
    ) {
        let ResolvedTy::Tuple(items) = scrutinee_ty else {
            self.diagnostics.push(self.diagnostic(
                HirDiagnosticKind::CheckerBoundaryViolation {
                    name: "tuple match project".to_string(),
                    reason: format!(
                        "tuple project predicate on non-tuple scrutinee {}",
                        scrutinee_ty.user_facing()
                    ),
                },
                span,
                "tuple project predicates require a tuple-typed scrutinee",
            ));
            return;
        };
        if usize::try_from(arity).ok() != Some(items.len()) {
            self.diagnostics.push(self.diagnostic(
                HirDiagnosticKind::CheckerBoundaryViolation {
                    name: "tuple match project".to_string(),
                    reason: format!(
                        "predicate arity {arity} disagrees with scrutinee arity {}",
                        items.len()
                    ),
                },
                span.clone(),
                "tuple project arity must match the scrutinee tuple width",
            ));
        }
        if let Some(binding) = bindings.iter().find(|binding| {
            usize::try_from(binding.field_idx).map_or(true, |idx| idx >= items.len())
        }) {
            self.diagnostics.push(self.diagnostic(
                HirDiagnosticKind::CheckerBoundaryViolation {
                    name: "tuple match project".to_string(),
                    reason: format!(
                        "binding `{}` projects field {} from arity {} tuple",
                        binding.name,
                        binding.field_idx,
                        items.len()
                    ),
                },
                span,
                "tuple project binding indices must be within tuple arity",
            ));
        }
    }

    fn site(&mut self, id: SiteId, span: Range<usize>) {
        if let std::collections::hash_map::Entry::Vacant(entry) = self.site_spans.entry(id) {
            entry.insert(HirSiteSource {
                scope: self.current_scope,
                span: self.origins.source_span(&span).cloned().unwrap_or(span),
                source_module: self.current_source_module.clone(),
                file: self.current_source_file,
            });
        } else {
            self.diagnostics.push(self.diagnostic(
                HirDiagnosticKind::DuplicateSiteId { id },
                span,
                "site id reused inside resolved HIR",
            ));
        }
    }

    fn node(&mut self, id: HirNodeId, span: std::ops::Range<usize>) {
        if !self.nodes.insert(id) {
            self.diagnostics.push(self.diagnostic(
                HirDiagnosticKind::DuplicateNodeId { id },
                span,
                "HIR node id reused inside resolved HIR",
            ));
        }
    }

    /// Attribute the item's diagnostics and source facts to its module and file.
    fn enter_item(&mut self, module: &HirModule, item: &HirItem) {
        self.current_source_module = Self::item_source_module(module, item);
        self.current_source_file = module.item_files.get(&Self::item_id(item)).copied();
    }

    fn leave_item(&mut self) {
        self.current_source_module = None;
        self.current_source_file = None;
    }

    fn item_source_module(module: &HirModule, item: &HirItem) -> Option<String> {
        module
            .diagnostic_source_modules
            .get(&Self::item_id(item))
            .cloned()
    }

    fn item_id(item: &HirItem) -> ItemId {
        match item {
            HirItem::Function(item) => item.id,
            HirItem::TypeDecl(item) => item.id,
            HirItem::Record(item) => item.id,
            HirItem::Actor(item) => item.id,
            HirItem::Supervisor(item) => item.id,
            HirItem::Impl(item) => item.id,
            HirItem::ExternFn(item) => item.id,
            HirItem::Const(item) => item.id,
        }
    }
}

#[cfg(test)]
mod tests {
    use rustc_hash::{FxHashMap as HashMap, FxHashSet as HashSet};
    use std::sync::Arc;

    use super::verify_hir;
    use crate::ids::IdGen;
    use crate::node::{
        HirBlock, HirExpr, HirExprKind, HirFn, HirItem, HirLiteral, HirModule,
        HirVarSelfMethodTarget,
    };
    use crate::{IntentKind, TypeClassTable};
    use hew_types::{CallTarget, ImplId, MethodTargetFamily, ResolvedTy, VecMethod};

    fn unit_expr(ids: &mut IdGen) -> HirExpr {
        HirExpr {
            node: ids.node(),
            site: ids.site(),
            ty: ResolvedTy::Unit,
            intent: IntentKind::Read,
            kind: HirExprKind::Literal(HirLiteral::Unit),
            span: 0..0,
        }
    }

    fn executable_expr(ids: &mut IdGen, kind: HirExprKind) -> HirExpr {
        HirExpr {
            node: ids.node(),
            site: ids.site(),
            ty: ResolvedTy::Unit,
            intent: IntentKind::Read,
            kind,
            span: 0..0,
        }
    }

    fn function_with_tail(ids: &mut IdGen, name: &str, tail: HirExpr) -> HirItem {
        HirItem::Function(
            HirFn {
                failure_domain: hew_types::CallableFailureDomain::HewFault,
                id: ids.item(),
                node: ids.node(),
                declaration: hew_types::DefId::for_test(name),
                name: name.to_string(),
                type_params: Vec::new(),
                params: Vec::new(),
                return_ty: ResolvedTy::Unit,
                body: HirBlock {
                    node: ids.node(),
                    scope: ids.scope(),
                    statements: Vec::new(),
                    tail: Some(Box::new(tail)),
                    ty: ResolvedTy::Unit,
                    span: 0..0,
                    exit: None,
                    continues: false,
                },
                span: 0..0,
                is_generator: false,
                intrinsic_id: None,
                var_self_receiver: None,
                terminal_receiver: None,
            }
            .into(),
        )
    }

    fn module(items: Vec<HirItem>) -> HirModule {
        HirModule {
            function_proofs: crate::verify::FunctionProofs::default(),
            first_synthetic_binding: crate::BindingId(0),
            session_entry: None,
            source_origins: Arc::default(),
            pattern_scopes: crate::HirPatternScopes::default(),
            checked_sites: HashMap::default(),
            io_timeouts: HashSet::default(),
            indexed_place_operations: HashMap::default(),
            entry_exit_plan: None,
            test_entry_plans: Vec::new(),
            items,
            diagnostic_source_modules: HashMap::default(),
            item_files: HashMap::default(),
            item_receivers: HashMap::default(),
            root_item_ids: HashSet::default(),
            trait_object_layouts: Arc::default(),
            type_classes: TypeClassTable::default(),

            call_site_type_args: HashMap::default(),

            supervisor_child_slots: HashMap::default(),
            regex_literals: Vec::new(),
            defs: Arc::default(),
        }
    }

    #[test]
    #[expect(
        clippy::too_many_lines,
        reason = "the verifier regression exercises every executable call carrier in one shared fixture"
    )]
    fn unsupported_targets_are_rejected_for_every_executable_call_carrier() {
        let mut ids = IdGen::default();
        let unsupported = |carrier: &str| CallTarget::Unsupported {
            reason: format!("unsupported {carrier}"),
        };

        let ordinary_callee = unit_expr(&mut ids);
        let ordinary = executable_expr(
            &mut ids,
            HirExprKind::Call {
                target: unsupported("ordinary call"),
                callee: Box::new(ordinary_callee),
                args: Vec::new(),
                evaluation_order: Vec::new(),
            },
        );
        let indirect_callee = unit_expr(&mut ids);
        let indirect = executable_expr(
            &mut ids,
            HirExprKind::Call {
                target: CallTarget::IndirectFunctionValue,
                callee: Box::new(indirect_callee),
                args: Vec::new(),
                evaluation_order: Vec::new(),
            },
        );
        let dynamic_receiver = unit_expr(&mut ids);
        let dynamic = executable_expr(
            &mut ids,
            HirExprKind::CallDynMethod {
                receiver: Box::new(dynamic_receiver),
                target: unsupported("dynamic method call"),
                trait_name: "T".to_string(),
                method_name: "m".to_string(),
                slot: 0,
                args: Vec::new(),
                evaluation_order: Vec::new(),
                ret_ty: ResolvedTy::Unit,
                signature: Box::default(),
            },
        );
        let resolved_impl_receiver = unit_expr(&mut ids);
        let resolved_impl = executable_expr(
            &mut ids,
            HirExprKind::ResolvedImplCall {
                receiver: Box::new(resolved_impl_receiver),
                target: unsupported("resolved impl call"),
                impl_id: ImplId(0),
                method_name: "len".to_string(),
                target_symbol: "hew_vec_len_i64".to_string(),
                target_family: MethodTargetFamily::Vec(VecMethod::Len),
                type_args: Vec::new(),
                args: Vec::new(),
                ret_ty: ResolvedTy::Unit,
            },
        );
        let static_trait_receiver = unit_expr(&mut ids);
        let static_trait = executable_expr(
            &mut ids,
            HirExprKind::CallTraitMethodStatic {
                receiver: crate::StaticTraitSelf::Receiver(Box::new(static_trait_receiver)),
                trait_args: Vec::new(),
                target: unsupported("static trait call"),
                receiver_type_param: hew_types::ParamHead::for_test("T"),
                args: Vec::new(),
                evaluation_order: Vec::new(),
                ret_ty: ResolvedTy::Unit,
            },
        );
        let var_self_receiver = unit_expr(&mut ids);
        let var_self = executable_expr(
            &mut ids,
            HirExprKind::VarSelfMethodCall {
                receiver_update: hew_types::ReceiverUpdate::Replace,
                receiver: Box::new(var_self_receiver),
                call_target: unsupported("var-self method call"),
                target: HirVarSelfMethodTarget::Direct,
                args: Vec::new(),
                evaluation_order: Vec::new(),
                ret_ty: ResolvedTy::Unit,
                receiver_ty: ResolvedTy::Unit,
            },
        );

        let module = module(vec![
            function_with_tail(&mut ids, "ordinary", ordinary),
            function_with_tail(&mut ids, "indirect", indirect),
            function_with_tail(&mut ids, "dynamic", dynamic),
            function_with_tail(&mut ids, "resolved_impl", resolved_impl),
            function_with_tail(&mut ids, "static_trait", static_trait),
            function_with_tail(&mut ids, "var_self", var_self),
        ]);
        let diagnostics = verify_hir(&module);
        let mut reasons: Vec<_> = diagnostics
            .iter()
            .filter_map(|diagnostic| match &diagnostic.kind {
                crate::HirDiagnosticKind::CheckerBoundaryViolation { name, reason }
                    if name == "call target" =>
                {
                    Some(reason.as_str())
                }
                _ => None,
            })
            .collect();
        reasons.sort_unstable();

        assert_eq!(
            reasons,
            vec![
                "unsupported dynamic method call",
                "unsupported ordinary call",
                "unsupported resolved impl call",
                "unsupported static trait call",
                "unsupported var-self method call",
            ],
            "every executable HIR call carrier must reject an Unsupported checker target, while a valid indirect function-value call remains executable"
        );
    }

    #[test]
    fn call_evaluation_order_must_name_each_argument_once() {
        let mut ids = IdGen::default();
        let call = |ids: &mut IdGen, evaluation_order: Vec<usize>| {
            let callee = unit_expr(ids);
            let args = vec![unit_expr(ids), unit_expr(ids)];
            executable_expr(
                ids,
                HirExprKind::Call {
                    target: CallTarget::IndirectFunctionValue,
                    callee: Box::new(callee),
                    args,
                    evaluation_order,
                },
            )
        };
        let reordered = call(&mut ids, vec![1, 0]);
        let repeated = call(&mut ids, vec![0, 0]);
        let short = call(&mut ids, vec![1]);
        let module = module(vec![
            function_with_tail(&mut ids, "reordered", reordered),
            function_with_tail(&mut ids, "repeated", repeated),
            function_with_tail(&mut ids, "short", short),
        ]);
        let rejected = verify_hir(&module)
            .iter()
            .filter(|diagnostic| {
                matches!(&diagnostic.kind,
                    crate::HirDiagnosticKind::CheckerBoundaryViolation { name, .. }
                        if name == "call evaluation order")
            })
            .count();
        assert_eq!(
            rejected, 2,
            "a permutation verifies; a repeated or missing argument does not"
        );
    }
}
