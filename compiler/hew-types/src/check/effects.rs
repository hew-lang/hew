//! Suspension effects of callable bodies and checked invocations.
//!
//! A body suspends when it awaits, forks, selects or calls something that
//! suspends. A call takes its effect from its target: a declaration or closure
//! contributes its body, a runtime family its static contract, and a call
//! through a parameter depends on its supplied value. Stored slots bound
//! the invocation effect. Discharge their obligations once every body is known.

use crate::error::ActorMethodRefusal;
use rustc_hash::{FxHashMap as HashMap, FxHashSet as HashSet};
use std::collections::BTreeSet;

use hew_parser::ast::{Expr, Span, Spanned};

use super::{CallTarget, Checker, MethodCallRewrite, SpanKey};
use crate::env::TypeBindingId;
pub use crate::ty::EffectBody;
use crate::Ty;

#[path = "effect_solver.rs"]
pub(super) mod effect_solver;
#[path = "effect_instances.rs"]
mod instances;
use effect_solver::{EffectProgress, EffectSolver};
pub(in crate::check) use instances::{ConstructionContexts, Unproven};

/// The solved effects of a library revision. A root resumes the solver from
/// this progress and answers only its own bodies and calls.
#[derive(Debug, Default)]
pub(super) struct EffectMemo {
    progress: EffectProgress,
    /// Every dependency body, call owner and release owner `progress` settled.
    settled: HashSet<EffectBody>,
    suspending: HashSet<EffectBody>,
    calls: HashMap<EffectCallSite, bool>,
    obligations: usize,
    /// Generic declarations a root call would give a dependency obligation
    /// another construction context.
    obligation_contexts: HashSet<crate::DefId>,
    flow_sites: HashSet<SpanKey>,
    /// Every dependency callable formal, and those whose context-free
    /// sources the dependency solve read.
    formals: HashSet<TypeBindingId>,
    read_formals: HashSet<TypeBindingId>,
}

impl EffectMemo {
    /// Dependency answers hold for this root only when it adds no obligation
    /// (its witness would depend on solve order), constructs no dependency
    /// obligation in a new context, and passes no callable to a dependency
    /// formal (that formal's context-free sources would grow).
    fn holds_for(
        &self,
        checker: &Checker,
        graph: &EffectGraph,
        flows: &HashMap<SpanKey, Vec<super::CallableArgumentFlow>>,
    ) -> bool {
        graph.obligations.len() == self.obligations
            && self.root_flows_avoid(flows, &self.read_formals)
            && !graph
                .value_uses
                .values()
                .any(|id| self.obligation_contexts.contains(id))
            && graph.calls.keys().all(|site| {
                self.calls.contains_key(site)
                    || !self
                        .obligation_contexts
                        .iter()
                        .any(|id| checker.effect_target_candidate(site, *id))
            })
    }

    /// No root argument flows into a dependency formal, so every dependency
    /// formal keeps exactly the context-free sources it was settled with.
    pub(super) fn flows_hold_for(
        &self,
        flows: &HashMap<SpanKey, Vec<super::CallableArgumentFlow>>,
    ) -> bool {
        self.root_flows_avoid(flows, &self.formals)
    }

    /// Even an argument with no callable candidates settles a formal that had
    /// no source at all, so any root flow into `formals` invalidates them.
    fn root_flows_avoid(
        &self,
        flows: &HashMap<SpanKey, Vec<super::CallableArgumentFlow>>,
        formals: &HashSet<TypeBindingId>,
    ) -> bool {
        flows.iter().all(|(site, flows)| {
            self.flow_sites.contains(site)
                || flows.iter().all(|flow| !formals.contains(&flow.formal))
        })
    }
}

/// The checker-owned contract consumed by lowering.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub enum SuspensionEffect {
    #[default]
    Never,
    MaySuspend,
}

impl SuspensionEffect {
    fn from_bool(suspends: bool) -> Self {
        if suspends {
            Self::MaySuspend
        } else {
            Self::Never
        }
    }
}

/// Field indices a private method can access, including through sibling calls.
#[derive(Debug, Clone)]
pub enum ActorMethodFields {
    Borrow(Vec<u32>),
    Snapshot(Vec<u32>),
}

impl ActorMethodFields {
    #[must_use]
    pub fn fields(&self) -> &[u32] {
        match self {
            Self::Borrow(fields) | Self::Snapshot(fields) => fields,
        }
    }

    #[must_use]
    pub fn snapshots(&self) -> Option<&[u32]> {
        match self {
            Self::Borrow(_) => None,
            Self::Snapshot(fields) => Some(fields),
        }
    }
}

/// The value whose concrete frame must satisfy a Send requirement.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub enum SendOperand {
    /// A fork, select or actor message transfer at the published source site.
    Transfer,
    /// A formal parameter of a generic call, indexed from the end so an
    /// implicit receiver or environment does not shift authored arguments.
    /// The projection selects the value constrained by the bound.
    ParameterFromEnd {
        index: usize,
        projection: Vec<SendProjection>,
    },
    /// A type application with no corresponding value operand.
    Type,
}

/// A step from a call argument to the value constrained by a Send bound.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum SendProjection {
    TupleField(usize),
    CallableReturn,
}

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct SendObligation {
    pub ty: Ty,
    pub operand: SendOperand,
}

/// Complete body summaries and invocation verdicts.
#[derive(Debug, Clone, Default)]
pub struct SuspensionEffects {
    /// Checked state access and call convention for each private actor method.
    pub actor_method_inputs: HashMap<crate::DefId, ActorMethodFields>,
    /// Transfer and bound requirements settled against the inferred frame.
    pub send_obligations: HashMap<SpanKey, Vec<SendObligation>>,
    pub bodies: HashMap<EffectBody, SuspensionEffect>,
    pub calls: HashMap<SpanKey, SuspensionEffect>,
    /// Checked constructors have no executable callee.
    pub construct_calls: HashSet<SpanKey>,
    pub fork_transfers: HashMap<SpanKey, ForkTransferFact>,
    /// Exact checker body for each visited expression, including implicit calls.
    pub call_owners: HashMap<SpanKey, EffectBody>,
    /// Checked receiver types for explicit and indexed value operations.
    pub receivers: HashMap<SpanKey, Ty>,
    /// Selected value-operation demands, including structural comparisons.
    pub value_operations: HashMap<SpanKey, (Ty, crate::ValueCapability)>,
    /// Interpolated values whose selected rendering can invoke user bodies.
    pub rendering_operations: HashMap<SpanKey, Ty>,
    /// Checked iterables whose `for` protocol invokes source methods.
    pub iteration_operations: HashMap<SpanKey, Ty>,
    /// Generator values whose exact producer cannot wait, including on release.
    pub nonwaiting_generators: HashSet<SpanKey>,
    pub unresolved_calls: HashMap<SpanKey, EffectBody>,
    /// Boundaries whose transitive external effects must be confined, in
    /// declaration order: admission walks them first to last.
    pub confined: BTreeSet<crate::DefId>,
    /// Required source-visible release effects, including captured values.
    pub releases: Vec<super::cleanup_effects::CleanupEffect>,
    /// Existing actor-field binding identities, shared by every callback.
    pub actor_fields: HashMap<TypeBindingId, (crate::NominalId, u32)>,
    /// Deferred or forked bodies constructed by a checked body.
    pub constructed_bodies: HashMap<EffectBody, Vec<EffectBody>>,
}

/// Proven capture capabilities and acquisition at a fork operand boundary.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct ForkTransferFact {
    pub is_send: bool,
    pub is_sync: bool,
    pub acquisition: crate::ClosureCaptureAcquisition,
}

#[derive(Debug, Clone)]
pub(super) struct Invocation {
    owner: Option<EffectBody>,
    pub(super) receiver: Option<Ty>,
    /// The callee value's type when the call dispatches through a value.
    callee: Option<Ty>,
    /// Source spelling of the callee for diagnostics.
    name: String,
    source_module: Option<String>,
}

/// A loop performs two distinct calls under the same loop node.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub(super) enum EffectCallSite {
    Authored(SpanKey),
    ForIntoIter(SpanKey),
    ForNext(SpanKey),
}

impl EffectCallSite {
    fn diagnostic_span(&self) -> &SpanKey {
        match self {
            Self::Authored(key) | Self::ForIntoIter(key) | Self::ForNext(key) => key,
        }
    }

    fn authored_span(&self) -> Option<&SpanKey> {
        match self {
            Self::Authored(key) => Some(key),
            Self::ForIntoIter(_) | Self::ForNext(_) => None,
        }
    }

    fn order(&self) -> u8 {
        match self {
            Self::Authored(_) => 0,
            Self::ForIntoIter(_) => 1,
            Self::ForNext(_) => 2,
        }
    }
}

#[derive(Debug, Clone)]
struct PendingForkTransfer {
    required: crate::traits::MarkerTrait,
    context: &'static str,
    key: SpanKey,
    send_in_scope: bool,
    diagnostic_span: Option<Span>,
    ty: Ty,
    candidates: super::IndirectCallCandidates,
    source_module: Option<String>,
    acquisition: crate::ClosureCaptureAcquisition,
}

/// A closure or named function flowing into a written callable type that
/// never suspends.
#[derive(Debug, Clone)]
struct SuspensionObligation {
    body: EffectBody,
    owner: Option<EffectBody>,
    once: bool,
    key: SpanKey,
    slot: ObligationSlot,
    source_module: Option<String>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum MethodContract {
    ResourceClose,
    RuntimeHook,
    Nowait,
    Interceptor,
}

pub(super) const FILTER_WAIT_ADVICE: &str = "A publication filter of type `fn[nowait, send](PeerInfo) -> bool` must not wait. Do the waiting before publishing and capture the result";

/// A wait witness can be in a different file from the supplied argument.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(super) struct WaitSite {
    key: SpanKey,
    source_module: Option<String>,
}

/// The written boundary a body is supplied to.
#[derive(Debug, Clone, PartialEq, Eq)]
enum ObligationSlot {
    /// A callable type that never suspends, as the user wrote it.
    Callable(String),
    NowaitArgument,
    Callback(WaitSite),
    /// A method called by implicit language operations.
    Method(MethodContract),
    /// A trait-object slot whose trait method is not `fn[suspends]`:
    /// the trait method and the trait object, as the user wrote them.
    Dyn {
        method: String,
        generator_next: bool,
        target: String,
        receiver: Ty,
        /// The arguments of the impl that fills the slot. A trait's own
        /// arguments can fix some that the receiver does not name.
        impl_args: HashMap<crate::ParamHead, Ty>,
    },
}

/// The body that coerces a value to a trait object, and the type arguments
/// the coercion gives the impl of a method in the object's table.
pub(super) type ErasedMethod = (Option<EffectBody>, HashMap<crate::ParamHead, Ty>);

#[derive(Debug, Clone, Default)]
pub(super) struct EffectGraph {
    /// The checked trait body and its substitutions for each materialized default.
    pub(super) defaults: HashMap<EffectBody, (EffectBody, HashMap<crate::ParamHead, Ty>)>,
    /// Generic value construction is an instantiation, but does not
    /// execute the body or contribute its effect to the enclosing code.
    pub(super) value_uses: HashMap<SpanKey, crate::DefId>,
    /// The impl methods a coercion to a trait object puts in the object's
    /// table, with the body that coerces and the impl's type arguments
    /// there. The table instantiates each method whether or not a call
    /// reaches it. A site checked more than once keeps every distinct
    /// owner and argument list it was checked with.
    pub(super) erased_methods: HashMap<(SpanKey, crate::DefId), Vec<ErasedMethod>>,
    pub(super) argument_sites: crate::LayeredMap<(SpanKey, usize), SpanKey>,
    /// Diagnostic context only. The ordinary callable qualifiers enforce
    /// the predicate contract, including through forwarded arguments.
    pub(super) filter_arguments: HashSet<SpanKey>,
    constrained: HashMap<TypeBindingId, WaitSite>,
    /// Closures whose invoked captures must satisfy a non-waiting boundary.
    pub(super) constrained_closures: HashSet<EffectBody>,
    pub(super) spawn_moves: HashSet<SpanKey>,
    pub(super) send_obligations: HashMap<SpanKey, Vec<SendObligation>>,
    pub builtin_suspensions: HashSet<CallTarget>,
    pub current_body: Option<EffectBody>,
    pub(super) enclosing_interceptor: Option<EffectBody>,
    pub(super) expression_owners: crate::LayeredMap<SpanKey, EffectBody>,
    receivers: crate::LayeredMap<SpanKey, Ty>,
    value_operations: crate::LayeredMap<SpanKey, (Ty, crate::ValueCapability)>,
    rendering_operations: crate::LayeredMap<SpanKey, Ty>,
    iteration_operations: crate::LayeredMap<SpanKey, Ty>,
    pub constructed_bodies: HashMap<EffectBody, Vec<EffectBody>>,
    pub confined: BTreeSet<crate::DefId>,
    /// Checked bodies and the sites that wait independently of callees.
    pub bodies: crate::LayeredMap<EffectBody, Vec<(WaitSite, &'static str)>>,
    pub(super) calls: crate::LayeredMap<EffectCallSite, Invocation>,
    /// Every authored call the body checker visited, including unresolved
    /// calls. Imported-body eligibility refuses a body missing a selected
    /// target instead of inferring one from the callee spelling.
    seen_calls: crate::LayeredMap<SpanKey, Option<EffectBody>>,
    construct_calls: HashSet<SpanKey>,
    submission_effects: crate::LayeredMap<SpanKey, bool>,
    fork_transfers: Vec<PendingForkTransfer>,
    obligations: crate::layered::Rows<SuspensionObligation>,
    /// The authored expression that owns each intermediate release.
    pub(super) cleanup_origins: crate::LayeredMap<SpanKey, SpanKey>,
    pub(super) releases: crate::layered::Rows<super::cleanup_effects::CleanupEffect>,
    pub(super) once_releases: HashMap<EffectBody, Vec<super::cleanup_effects::CleanupValue>>,
}

impl EffectGraph {
    /// See [`Checker::fork`].
    pub(super) fn freeze(&mut self) {
        self.argument_sites.freeze();
        self.expression_owners.freeze();
        self.receivers.freeze();
        self.value_operations.freeze();
        self.rendering_operations.freeze();
        self.iteration_operations.freeze();
        self.calls.freeze();
        self.seen_calls.freeze();
        self.submission_effects.freeze();
        self.bodies.freeze();
        self.cleanup_origins.freeze();
        self.obligations.freeze();
        self.releases.freeze();
    }

    /// The declarations whose bodies must not wait, as a trait object's slot
    /// or by contract.
    pub(super) fn obliged_declarations(&self) -> impl Iterator<Item = crate::DefId> + '_ {
        self.obligations
            .iter()
            .filter_map(|obligation| match obligation.body {
                EffectBody::Declaration(id) => Some(id),
                _ => None,
            })
    }

    pub(super) fn resolve_library_types(&mut self, close: impl Fn(&mut Ty)) {
        for calls in self.erased_methods.values_mut() {
            for (_, args) in calls {
                args.values_mut().for_each(&close);
            }
        }
        for obligations in self.send_obligations.values_mut() {
            for obligation in obligations {
                close(&mut obligation.ty);
            }
        }
        self.receivers.values_mut().for_each(&close);
        for (ty, _) in self.value_operations.values_mut() {
            close(ty);
        }
        self.rendering_operations.values_mut().for_each(&close);
        self.iteration_operations.values_mut().for_each(&close);
        for call in self.calls.values_mut() {
            call.receiver.iter_mut().for_each(&close);
            call.callee.iter_mut().for_each(&close);
        }
        for transfer in &mut self.fork_transfers {
            close(&mut transfer.ty);
        }
        for obligation in &mut self.obligations {
            if let ObligationSlot::Dyn {
                receiver,
                impl_args,
                ..
            } = &mut obligation.slot
            {
                close(receiver);
                impl_args.values_mut().for_each(&close);
            }
        }
        for release in &mut self.releases {
            close(&mut release.value.ty);
        }
        for release in self.once_releases.values_mut().flatten() {
            close(&mut release.ty);
        }
    }

    pub(in crate::check) fn take_body_rows(&mut self) -> impl Fn(&mut Self) + use<> {
        take_body_rows!(self; value_uses, erased_methods, argument_sites, filter_arguments, constrained,
        constrained_closures, spawn_moves, send_obligations, expression_owners, receivers, value_operations, rendering_operations,
        iteration_operations, constructed_bodies, confined, bodies, calls, seen_calls, construct_calls, submission_effects, fork_transfers, obligations, cleanup_origins, releases, once_releases)
    }
}

impl EffectGraph {
    fn cleanup_origin<'a>(&'a self, mut key: &'a SpanKey) -> &'a SpanKey {
        while let Some(outer) = self.cleanup_origins.get(key) {
            key = outer;
        }
        key
    }

    fn generator_pull(&self, site: &EffectCallSite) -> Option<&Ty> {
        self.iteration_operations
            .get(site.diagnostic_span())
            .filter(|ty| ty.as_generator().is_some())
    }
}

impl Checker {
    pub(super) fn record_send_obligation(
        &mut self,
        ty: &Ty,
        span: &Span,
        operands: &[SendOperand],
    ) {
        let key = SpanKey::in_module(span, self.current_module_idx);
        let ty = self.subst.resolve(ty);
        let requirements = self.effect_graph.send_obligations.entry(key).or_default();
        for operand in operands {
            let requirement = SendObligation {
                ty: ty.clone(),
                operand: operand.clone(),
            };
            if !requirements.contains(&requirement) {
                requirements.push(requirement);
            }
        }
    }

    fn effect_for_method(&self, site: &EffectCallSite) -> Option<&super::types::CheckedForMethod> {
        let plan = self.for_loop_plans.get(site.diagnostic_span())?;
        let crate::CheckedForLoopKind::Iterator(plan) = &plan.kind else {
            return None;
        };
        match site {
            EffectCallSite::ForIntoIter(_) => plan.into_iter.as_ref(),
            EffectCallSite::ForNext(_) => Some(&plan.next),
            EffectCallSite::Authored(_) => None,
        }
    }

    pub(super) fn effect_call_target(&self, site: &EffectCallSite) -> Option<&CallTarget> {
        site.authored_span()
            .and_then(|key| self.call_target(key))
            .or_else(|| self.effect_for_method(site).map(|method| &method.target))
    }

    fn effect_trait_args(&self, site: &EffectCallSite) -> Option<&[Ty]> {
        if let Some(method) = self.effect_for_method(site) {
            return Some(&method.trait_args);
        }
        let key = site.authored_span()?;
        match self.method_call_rewrites.get(key)? {
            MethodCallRewrite::StaticTraitDispatch { trait_args, .. }
            | MethodCallRewrite::BinderStaticCall(super::types::BinderTraitCall {
                trait_args,
                ..
            }) => Some(trait_args),
            _ => None,
        }
    }

    pub(super) fn record_iteration_effect(
        &mut self,
        span: &Span,
        ty: &Ty,
        candidates: super::IndirectCallCandidates,
    ) {
        let key = SpanKey::in_module(span, self.current_module_idx);
        self.generic_trait_call_arguments
            .entry(key.clone())
            .or_insert_with(|| {
                vec![super::CallableDispatchActual {
                    slot: 0,
                    candidates,
                }]
            });
        if let Some(owner) = &self.effect_graph.current_body {
            self.effect_graph
                .expression_owners
                .entry(key.clone())
                .or_insert_with(|| owner.clone());
        }
        self.effect_graph
            .iteration_operations
            .insert(key, ty.clone());
    }

    pub(super) fn record_generator_loop(
        &mut self,
        span: &Span,
        receiver: &Ty,
        candidates: super::IndirectCallCandidates,
    ) {
        self.record_iteration_effect(span, receiver, candidates);
        self.effect_graph.calls.insert(
            EffectCallSite::ForNext(SpanKey::in_module(span, self.current_module_idx)),
            Invocation {
                owner: self.effect_graph.current_body.clone(),
                receiver: Some(receiver.clone()),
                callee: None,
                name: "generator iteration".to_string(),
                source_module: self.current_diagnostic_source_module(),
            },
        );
    }

    pub(super) fn record_iterator_protocol_effects(
        &mut self,
        span: &Span,
        receiver: &Ty,
        plan: &crate::CheckedForLoop,
    ) {
        let crate::CheckedForLoopKind::Iterator(plan) = &plan.kind else {
            return;
        };
        let key = SpanKey::in_module(span, self.current_module_idx);
        let owner = self.effect_graph.current_body.clone();
        let source_module = self.current_diagnostic_source_module();
        if plan.into_iter.is_some() {
            self.effect_graph.calls.insert(
                EffectCallSite::ForIntoIter(key.clone()),
                Invocation {
                    owner: owner.clone(),
                    receiver: Some(receiver.clone()),
                    callee: None,
                    name: "IntoIterator.into_iter(...)".to_string(),
                    source_module: source_module.clone(),
                },
            );
        }
        self.effect_graph.calls.insert(
            EffectCallSite::ForNext(key),
            Invocation {
                owner,
                receiver: Some(plan.cursor_type.clone()),
                callee: None,
                name: "Iterator.next(...)".to_string(),
                source_module,
            },
        );
    }

    pub(super) fn record_rendering_effect(&mut self, span: &Span, ty: &Ty) {
        self.effect_graph.rendering_operations.insert(
            SpanKey::in_module(span, self.current_module_idx),
            ty.clone(),
        );
        self.record_display_site(ty, span);
    }

    /// Record the `Display.fmt` that rendering a `ty` calls without naming it.
    pub(super) fn record_display_site(&mut self, ty: &Ty, span: &Span) {
        let slot = self
            .lang_trait(crate::LangItem::Display)
            .and_then(|display| self.trait_method_ids_of(display, "fmt"));
        if let Some((display, fmt)) = slot {
            let bound = super::TraitRef::bare(display);
            self.record_trait_dispatch_site(ty, &bound, fmt, &[], span);
        }
    }

    pub(super) fn record_constructed_effect_body(&mut self, body: &EffectBody) {
        if let Some(owner) = &self.effect_graph.current_body {
            self.effect_graph
                .constructed_bodies
                .entry(owner.clone())
                .or_default()
                .push(body.clone());
        }
    }

    pub(super) fn enter_named_effect_body(&mut self, name: &str) -> Option<EffectBody> {
        let body = self.lookup_declaration(name).map(EffectBody::Declaration);
        if let Some(body) = &body {
            self.effect_graph.bodies.entry(body.clone()).or_default();
        }
        std::mem::replace(&mut self.effect_graph.current_body, body)
    }

    /// Record owning task inputs after invocation checking has resolved their
    /// types and consumption. Rechecking expressions here would repeat moves.
    pub(super) fn record_fork_call_inputs(
        &mut self,
        branch: &Spanned<Expr>,
        reason: ActorMethodRefusal,
    ) {
        self.refuse_concurrent_actor_method(&branch.1, reason);
        match &branch.0 {
            Expr::Call { function, args, .. } => {
                if let Some(ty) = self.callee_value_type(function) {
                    // Forking a callback constrains the callee. A callback
                    // carried as data to another worker keeps its own contract.
                    if matches!(ty.callable_body(), Ty::Function { capabilities, .. } if capabilities.wait == crate::CallableWait::Parameter)
                    {
                        let candidates =
                            self.callable_candidates_for_expr(&function.0, &function.1);
                        self.constrain_formals(
                            &candidates,
                            &SpanKey::in_module(&function.1, self.current_module_idx),
                        );
                    }
                    self.check_fork_transfer(&function.0, &function.1, &ty);
                }
                for arg in args {
                    let (expr, span) = arg.expr();
                    if let Some(ty) = self
                        .expr_types
                        .get(&SpanKey::in_module(span, self.current_module_idx))
                        .cloned()
                    {
                        self.check_fork_transfer(expr, span, &ty);
                    }
                }
            }
            Expr::MethodCall {
                receiver,
                method,
                args,
            } => {
                let key = SpanKey::in_module(&branch.1, self.current_module_idx);
                if matches!(
                    self.method_call_rewrites.get(&key),
                    Some(MethodCallRewrite::RecordFnFieldCall { .. })
                ) {
                    let field = Expr::FieldAccess {
                        object: receiver.clone(),
                        field: method.clone(),
                    };
                    if let Some(ty) = self.record_fn_field_type(receiver, method.0.name.as_str()) {
                        let candidates = self.callable_field_candidates(receiver, method);
                        self.check_fork_value_transfer(&field, &branch.1, &ty, candidates);
                    }
                } else if !matches!(
                    self.method_call_receiver_kinds.get(&key),
                    Some(
                        super::MethodCallReceiverKind::ModuleBinding { .. }
                            | super::MethodCallReceiverKind::EnumConstructorPath { .. }
                    )
                ) {
                    if let Some(ty) = self
                        .expr_types
                        .get(&SpanKey::in_module(&receiver.1, self.current_module_idx))
                        .cloned()
                    {
                        self.check_fork_transfer(&receiver.0, &receiver.1, &ty);
                    }
                }
                for arg in args {
                    let (expr, span) = arg.expr();
                    if let Some(ty) = self
                        .expr_types
                        .get(&SpanKey::in_module(span, self.current_module_idx))
                        .cloned()
                    {
                        self.check_fork_transfer(expr, span, &ty);
                    }
                }
            }
            _ => {}
        }
    }

    pub(super) fn check_select_call_transfer(
        &mut self,
        expr: &Expr,
        span: &Span,
        shared: bool,
        loan: Option<bool>,
    ) {
        let key = SpanKey::in_module(span, self.current_module_idx);
        let ty = self.expr_types.get(&key).cloned().or_else(|| match expr {
            Expr::Ident(name) => self.env.lookup_ref(*name).map(|binding| binding.ty.clone()),
            _ => None,
        });
        let Some(ty) = ty else {
            self.report_error(
                crate::error::TypeErrorKind::CheckerInvariant,
                span,
                "select call input lacks its checked type".into(),
            );
            return;
        };
        if let Some(exclusive) = loan {
            self.record_select_input_loan(expr, span, &ty, exclusive);
        }
        self.check_select_call_transfer_typed(
            span,
            ty,
            self.callable_candidates_for_expr(expr, span),
            shared,
        );
    }

    pub(super) fn record_select_input_loan(
        &mut self,
        expr: &Expr,
        span: &Span,
        ty: &Ty,
        exclusive: bool,
    ) {
        if self.type_has_marker(ty, crate::traits::MarkerTrait::Copy) {
            return;
        }
        let Some((root, path)) = self.expr_place(expr) else {
            return;
        };
        self.reject_prepared_input_access(root, &path, span, !exclusive);
        let Some(binding) = self.env.lookup_ref(root) else {
            return;
        };
        self.prepared_inputs.push(super::types::PreparedInput {
            binding: binding.id,
            path,
            span: span.clone(),
            access: if exclusive {
                super::types::PreparedAccess::Exclusive
            } else {
                super::types::PreparedAccess::Shared
            },
        });
    }

    pub(super) fn check_select_call_transfer_typed(
        &mut self,
        span: &Span,
        ty: Ty,
        candidates: super::IndirectCallCandidates,
        shared: bool,
    ) {
        let key = SpanKey::in_module(span, self.current_module_idx);
        let acquisition = self.capture_acquisition(
            super::callables::CaptureConstruct::SelectSource { shared },
            &ty,
            false,
        );
        self.effect_graph.fork_transfers.push(PendingForkTransfer {
            required: if shared {
                crate::traits::MarkerTrait::Sync
            } else {
                crate::traits::MarkerTrait::Send
            },
            context: "select call",
            key,
            send_in_scope: false,
            diagnostic_span: None,
            ty,
            candidates,
            source_module: self.current_diagnostic_source_module(),
            acquisition,
        });
    }

    pub(super) fn record_actor_marker_transfer(
        &mut self,
        expr: &Expr,
        span: &Span,
        error_span: &Span,
        ty: Ty,
        acquisition: crate::ClosureCaptureAcquisition,
    ) {
        self.effect_graph.fork_transfers.push(PendingForkTransfer {
            required: crate::traits::MarkerTrait::Send,
            context: "actor send",
            key: SpanKey::in_module(span, self.current_module_idx),
            send_in_scope: self.type_is_send(&ty),
            diagnostic_span: Some(error_span.clone()),
            ty,
            candidates: self.callable_candidates_for_expr(expr, span),
            source_module: self.current_diagnostic_source_module(),
            acquisition,
        });
    }

    pub(super) fn check_fork_transfer(&mut self, expr: &Expr, span: &Span, ty: &Ty) {
        let candidates = self.callable_candidates_for_expr(expr, span);
        self.check_fork_value_transfer(expr, span, ty, candidates);
    }

    fn check_fork_value_transfer(
        &mut self,
        expr: &Expr,
        span: &Span,
        ty: &Ty,
        candidates: super::IndirectCallCandidates,
    ) {
        let ty = self.subst.resolve(ty);
        let key = SpanKey::in_module(span, self.current_module_idx);
        let is_place = self.expr_place(expr).is_some();
        let acquisition = self.capture_acquisition(
            super::callables::CaptureConstruct::ForkOperand { is_place },
            &ty,
            false,
        );
        self.effect_graph.fork_transfers.push(PendingForkTransfer {
            required: crate::traits::MarkerTrait::Send,
            context: "fork",
            key,
            send_in_scope: self.type_is_send(&ty),
            diagnostic_span: None,
            ty: ty.clone(),
            candidates,
            source_module: self.current_diagnostic_source_module(),
            acquisition,
        });
        if matches!(ty, Ty::Borrow { .. }) {
            self.report_error(
                crate::error::TypeErrorKind::InvalidSend,
                span,
                "fork cannot retain a borrowed view in its owning task environment".to_string(),
            );
        } else if acquisition == crate::ClosureCaptureAcquisition::Move {
            self.mark_expr_moved(expr, span);
        }
    }

    /// The current body suspends on its own through `witness`.
    pub(super) fn mark_body_suspends(&mut self, witness: &'static str, span: &Span) {
        if let Some(owner) = self.effect_graph.current_body.clone() {
            let site = self.wait_site(&SpanKey::in_module(span, self.current_module_idx));
            self.effect_graph
                .bodies
                .entry(owner)
                .or_default()
                .push((site, witness));
        }
    }

    /// Enter the declaration-owned effect body of a crash hook.
    pub(super) fn enter_crash_hook_body(&mut self, qualified_name: &str) -> Option<EffectBody> {
        let body = self
            .lookup_declaration(qualified_name)
            .map(EffectBody::Declaration);
        if let Some(body) = &body {
            self.effect_graph.bodies.entry(body.clone()).or_default();
        }
        std::mem::replace(&mut self.effect_graph.current_body, body)
    }

    /// Only a send authored in the restricted body can use immediate
    /// admission. An ordinary helper retains its own effect and calling path.
    pub(super) fn in_interceptor_body(&self) -> bool {
        self.effect_graph.enclosing_interceptor.is_some()
            && self.effect_graph.enclosing_interceptor == self.effect_graph.current_body
    }

    /// Consume the actor policy checker's immutable submission verdict.
    pub(super) fn record_submission_suspension(&mut self, span: &Span, may_suspend: bool) {
        let key = SpanKey::in_module(span, self.current_module_idx);
        self.effect_graph
            .submission_effects
            .insert(key, may_suspend);
    }

    /// A closure or named function coerced into a written callable type must
    /// not suspend unless that type says `fn[suspends]`. Bodies are known only
    /// after the fixed point, so the check is deferred to it.
    ///
    /// An erasure into a trait object supplies each impl method to a slot;
    /// a slot whose trait method is not `fn[suspends]` obliges that method's
    /// body not to suspend.
    pub(super) fn record_dyn_slot_obligations(
        &mut self,
        traits: &[crate::ty::TraitObjectBound],
        fillers: Vec<(crate::DefId, crate::DefId, HashMap<crate::ParamHead, Ty>)>,
        receiver: &Ty,
        span: &Span,
    ) {
        let Some(layout) = self.trait_object_layouts.get(traits) else {
            return;
        };
        let target = Ty::TraitObject {
            traits: traits.to_vec(),
        }
        .user_facing()
        .to_string();
        let mut obligations = Vec::new();
        for (method, impl_method, impl_args) in fillers {
            let plain = layout
                .slots
                .iter()
                .any(|slot| slot.method == method && slot.effect == super::SlotEffect::Plain);
            if plain {
                obligations.push(SuspensionObligation {
                    body: EffectBody::Declaration(impl_method),
                    owner: self.effect_graph.current_body.clone(),
                    once: false,
                    key: SpanKey::in_module(span, self.current_module_idx),
                    slot: ObligationSlot::Dyn {
                        generator_next: receiver.as_generator().is_some()
                            && self
                                .lang_items
                                .get(crate::LangItem::IteratorNext.key())
                                .is_some_and(|binding| binding.method_id == Some(method)),
                        method: self.defs.display(method).to_string(),
                        target: target.clone(),
                        receiver: receiver.clone(),
                        impl_args,
                    },
                    source_module: self.current_diagnostic_source_module(),
                });
            }
        }
        self.effect_graph.obligations.extend(obligations);
    }

    /// Use the resolved trait, since user traits can shadow predicate names.
    pub(super) fn is_runtime_hook(&self, trait_id: crate::DefId, method: &str) -> bool {
        use crate::traits::MarkerTrait;
        match self.trait_marker(trait_id) {
            Some(MarkerTrait::Hash) => method == "hash",
            Some(MarkerTrait::Eq) => method == "eq",
            Some(MarkerTrait::Ord | MarkerTrait::PartialOrd) => {
                matches!(method, "lt" | "le" | "gt" | "ge")
            }
            Some(MarkerTrait::Display) => method == "fmt",
            Some(MarkerTrait::Clone) => method == "clone",
            _ => {
                // An impl can supply an inherited operator alongside ordinary methods.
                self.declaring_trait_of(trait_id, method)
                    .is_some_and(|owner| self.arithmetic_trait(owner))
                    || (matches!(method, "encode" | "decode")
                        && self.defs.lookup_path("std.stream.Codec") == Some(trait_id))
            }
        }
    }

    /// The trait owns the checked body. Link each selected implementation
    /// to it with the receiver and trait arguments of that implementation.
    pub(super) fn record_default_effect(
        &mut self,
        declaration: crate::DefId,
        slot: crate::DefId,
        receiver: &Ty,
        trait_ref: &super::TraitRef,
    ) {
        let mut substitutions = HashMap::from_iter([(
            crate::ParamHead::receiver(trait_ref.trait_id),
            receiver.clone(),
        )]);
        if let Some(info) = self.trait_info(trait_ref.trait_id) {
            substitutions.extend(
                info.type_params
                    .iter()
                    .copied()
                    .zip(trait_ref.args.iter().cloned()),
            );
        }
        let body = EffectBody::Declaration(declaration);
        self.effect_graph.bodies.entry(body.clone()).or_default();
        self.effect_graph
            .defaults
            .insert(body, (EffectBody::Declaration(slot), substitutions));
    }

    /// Materialized trait defaults share their source slot's checked body, so
    /// their formal parameter identities and return provenance mirror the slot.
    pub(super) fn inherit_default_callable_formals(&mut self) {
        let mappings: Vec<(EffectBody, EffectBody)> = self
            .effect_graph
            .defaults
            .iter()
            .map(|(declaration, (slot, _))| (declaration.clone(), slot.clone()))
            .collect();
        for (declaration, slot) in mappings {
            if let Some(formals) = self.callable_formals.get(&slot).cloned() {
                self.callable_formals
                    .entry(declaration.clone())
                    .or_insert(formals);
            }
            if let Some(returns) = self.callable_return_candidates.get(&slot).cloned() {
                self.callable_return_candidates
                    .entry(declaration.clone())
                    .or_insert(returns);
            }
            if let Some(outputs) = self.callable_receiver_outputs.get(&slot).cloned() {
                self.callable_receiver_outputs
                    .entry(declaration.clone())
                    .or_insert(outputs);
            }
            if let (EffectBody::Declaration(decl_id), EffectBody::Declaration(slot_id)) =
                (&declaration, &slot)
            {
                if let Some(member) = self
                    .callback_lifetimes
                    .iterator_members
                    .get(slot_id)
                    .copied()
                {
                    self.callback_lifetimes
                        .iterator_members
                        .entry(*decl_id)
                        .or_insert(member);
                }
            }
        }
    }

    pub(super) fn require_function_contract(
        &mut self,
        fd: &hew_parser::ast::FnDecl,
        body: &EffectBody,
    ) {
        for attr in &fd.attributes {
            let contract = match attr.name.as_str() {
                "nowait" => MethodContract::Nowait,
                "intercept" => MethodContract::Interceptor,
                _ => continue,
            };
            if contract == MethodContract::Interceptor {
                self.effect_graph.enclosing_interceptor = Some(body.clone());
            }
            self.require_no_wait(body.clone(), &fd.fn_span, contract);
        }
    }

    pub(super) fn require_no_wait(
        &mut self,
        body: EffectBody,
        span: &Span,
        contract: MethodContract,
    ) {
        let owner = match (&body, contract) {
            (EffectBody::Declaration(id) | EffectBody::Generator(id), MethodContract::Nowait) => {
                Some(EffectBody::Declaration(*id))
            }
            _ => None,
        };
        self.effect_graph.obligations.push(SuspensionObligation {
            body,
            owner,
            once: false,
            key: SpanKey::in_module(span, self.current_module_idx),
            slot: ObligationSlot::Method(contract),
            source_module: self.current_diagnostic_source_module(),
        });
    }

    pub(super) fn record_suspension_obligations(
        &mut self,
        expected: &Ty,
        actual: &Ty,
        span: &Span,
    ) {
        let expected_resolved = self.subst.resolve(expected);
        let actual_resolved = self.subst.resolve(actual);
        match (
            expected_resolved.callable_body(),
            actual_resolved.callable_body(),
        ) {
            (Ty::Function { capabilities, .. }, Ty::Closure { identity, .. }) => {
                if matches!(
                    capabilities.wait,
                    crate::CallableWait::Omitted | crate::CallableWait::Nowait
                ) {
                    self.record_plain_callable_obligation(
                        identity.clone(),
                        expected,
                        capabilities.call == crate::CallableCallMode::Once,
                        span,
                    );
                }
            }
            (Ty::Function { capabilities, .. }, Ty::Function { .. })
                if matches!(
                    capabilities.wait,
                    crate::CallableWait::Omitted | crate::CallableWait::Nowait
                ) =>
            {
                let key = SpanKey::in_module(span, self.current_module_idx);
                let candidates = self
                    .expression_value_candidates
                    .get(&key)
                    .cloned()
                    .unwrap_or_else(|| self.resolved_callable_candidate(span));
                for candidate in candidates.known {
                    let body = match candidate {
                        super::CallableCandidate::Declaration(id) => EffectBody::Declaration(id),
                        super::CallableCandidate::Closure(key) => EffectBody::Closure(key),
                        super::CallableCandidate::Formal(formal) => {
                            self.constrain_formal(formal, &key);
                            continue;
                        }
                        _ => continue,
                    };
                    self.record_plain_callable_obligation(
                        body,
                        expected,
                        capabilities.call == crate::CallableCallMode::Once,
                        span,
                    );
                }
            }
            (Ty::Named { args: expected, .. }, Ty::Named { args: actual, .. })
            | (Ty::Tuple(expected), Ty::Tuple(actual)) => {
                for (expected, actual) in expected.iter().zip(actual) {
                    self.record_suspension_obligations(expected, actual, span);
                }
            }
            (Ty::Array(expected, _), Ty::Array(actual, _)) => {
                self.record_suspension_obligations(expected, actual, span);
            }
            _ => {}
        }
    }

    fn record_plain_callable_obligation(
        &mut self,
        body: EffectBody,
        expected: &Ty,
        once: bool,
        span: &Span,
    ) {
        let written = expected.user_facing().to_string();
        let slot = if expected
            .callable_signature()
            .is_some_and(|(capabilities, _, _)| capabilities.wait == crate::CallableWait::Nowait)
        {
            ObligationSlot::NowaitArgument
        } else {
            ObligationSlot::Callable(written)
        };
        if self.effect_graph.obligations.iter().any(|owed| {
            owed.body == body
                && owed.slot == slot
                && owed.key.module_idx == self.current_module_idx
                && span.start <= owed.key.start
                && owed.key.end <= span.end
        }) {
            return;
        }
        self.effect_graph.obligations.push(SuspensionObligation {
            body,
            owner: self.effect_graph.current_body.clone(),
            once,
            key: SpanKey::in_module(span, self.current_module_idx),
            slot,
            source_module: self.current_diagnostic_source_module(),
        });
    }

    pub(super) fn callee_value_type(&self, callee: &Spanned<Expr>) -> Option<Ty> {
        self.expr_types
            .get(&SpanKey::in_module(&callee.1, self.current_module_idx))
            .cloned()
            .or_else(|| match &callee.0 {
                Expr::Ident(name) => self.env.lookup_ref(*name).map(|binding| binding.ty.clone()),
                _ => None,
            })
    }

    /// The instantiated type of a callable record field selected as a method.
    pub(super) fn record_fn_field_type(&self, receiver: &Spanned<Expr>, field: &str) -> Option<Ty> {
        let receiver_ty = self
            .expr_types
            .get(&SpanKey::in_module(&receiver.1, self.current_module_idx))?;
        let Ty::Named { head, args } = self.subst.resolve(receiver_ty) else {
            return None;
        };
        let definition = self.head_type_def(head)?;
        Some(self.instantiate_type_def_member(
            definition.fields.get(field)?,
            &definition.type_params,
            &args,
        ))
    }

    fn record_value_operation_effects(&mut self, expr: &Expr, span: &Span) {
        let key = SpanKey::in_module(span, self.current_module_idx);
        let receiver = match expr {
            Expr::MethodCall { receiver, .. } => Some(receiver.as_ref()),
            Expr::Index { object, .. } => Some(object.as_ref()),
            _ => None,
        };
        if let Some(receiver) = receiver.and_then(|receiver| self.callee_value_type(receiver)) {
            if matches!(
                self.method_call_rewrites.get(&key),
                Some(MethodCallRewrite::GeneratorNext { .. })
            ) {
                let candidates = match expr {
                    Expr::MethodCall { receiver, .. } => {
                        self.callable_candidates_for_expr(&receiver.0, &receiver.1)
                    }
                    _ => super::IndirectCallCandidates::unknown(),
                };
                self.record_iteration_effect(span, &receiver, candidates);
            }
            self.effect_graph.receivers.insert(key.clone(), receiver);
        }
        if let Expr::InterpolatedString(parts) = expr {
            for part in parts {
                if let hew_parser::ast::StringPart::Expr(value)
                | hew_parser::ast::StringPart::StructuralExpr(value) = part
                {
                    if let Some(ty) = self.callee_value_type(value) {
                        self.record_rendering_effect(&value.1, &ty);
                    }
                }
            }
        }
    }

    /// A comparison selects a value capability of its left operand's type.
    pub(super) fn record_binary_value_operation(
        &mut self,
        key: &SpanKey,
        op: hew_parser::ast::BinaryOp,
        left_ty: Option<Ty>,
    ) {
        use hew_parser::ast::BinaryOp;
        let capability = match op {
            BinaryOp::Equal | BinaryOp::NotEqual => Some(crate::ValueCapability::Eq),
            BinaryOp::Less => Some(crate::ValueCapability::Less),
            BinaryOp::LessEqual => Some(crate::ValueCapability::LessEqual),
            BinaryOp::Greater => Some(crate::ValueCapability::Greater),
            BinaryOp::GreaterEqual => Some(crate::ValueCapability::GreaterEqual),
            _ => None,
        };
        if let (Some(capability), Some(ty)) = (capability, left_ty) {
            self.effect_graph
                .value_operations
                .insert(key.clone(), (ty, capability));
        }
    }

    /// The effect graph's record of a binary operation's value at `span`:
    /// the part of [`Self::record_expression_effect`] a binary form reaches.
    pub(super) fn record_binary_expression_effect(
        &mut self,
        span: &Span,
        op: hew_parser::ast::BinaryOp,
        left_ty: Option<Ty>,
    ) {
        let key = SpanKey::in_module(span, self.current_module_idx);
        self.record_expression_owner(&key);
        self.record_binary_value_operation(&key, op, left_ty);
        self.record_receiver_release_effect(&key);
    }

    /// Publish the executing body while its lexical identity is in scope.
    pub(super) fn record_expression_owner(&mut self, key: &SpanKey) {
        if let Some(owner) = &self.effect_graph.current_body {
            self.effect_graph
                .expression_owners
                .entry(key.clone())
                .or_insert_with(|| owner.clone());
        }
    }

    pub(super) fn record_expression_effect(&mut self, expr: &Expr, span: &Span) {
        let key = SpanKey::in_module(span, self.current_module_idx);
        self.record_expression_owner(&key);
        self.record_cleanup_receiver(expr, span);
        self.record_value_operation_effects(expr, span);
        self.record_receiver_release_effect(&key);
        self.record_temporary_subexpression_cleanups(expr, &key);
        let checked_invocation = self.selected_callable_target(span).is_some()
            || self.method_call_rewrites.contains_key(&key)
            || self.actor_method_dispatch.contains_key(&key)
            || self.actor_delivery_calls.contains_key(&key);
        if matches!(
            expr,
            Expr::Call { .. } | Expr::MethodCall { .. } | Expr::Spawn { .. }
        ) || (checked_invocation && matches!(expr, Expr::Index { .. }))
        {
            self.effect_graph
                .seen_calls
                .insert(key.clone(), self.effect_graph.current_body.clone());
        }
        if matches!(expr, Expr::Spawn { .. }) {
            self.record_construct_call(span);
        }
        if checked_invocation
            && matches!(
                expr,
                Expr::Call { .. } | Expr::MethodCall { .. } | Expr::Index { .. }
            )
        {
            self.record_encoder_candidates(expr, &key);
            let (callee, name) = match expr {
                Expr::Call { function, .. } => (
                    self.callee_value_type(function),
                    match &function.0 {
                        Expr::Ident(name) => name.to_string(),
                        Expr::FieldAccess { field, .. } => field.0.to_string(),
                        _ => "callee".to_string(),
                    },
                ),
                Expr::MethodCall {
                    receiver,
                    method,
                    args,
                } => {
                    let callee = match self.method_call_rewrites.get(&key) {
                        Some(MethodCallRewrite::BuiltinVecHigherOrder { op, .. }) => args
                            .get(usize::from(*op == super::VecHigherOrderOp::Fold))
                            .and_then(|arg| {
                                let (value, span) = arg.expr();
                                let candidates = self.callable_candidates_for_expr(value, span);
                                self.indirect_call_candidates
                                    .insert(key.clone(), candidates);
                                self.expr_types
                                    .get(&SpanKey::in_module(span, self.current_module_idx))
                                    .cloned()
                            }),
                        Some(MethodCallRewrite::RecordFnFieldCall { .. }) => {
                            self.record_fn_field_type(receiver, method.0.name.as_str())
                        }
                        _ if self.direct_call_targets.get(&key)
                            == Some(&CallTarget::IndirectFunctionValue) =>
                        {
                            self.record_fn_field_type(receiver, method.0.name.as_str())
                        }
                        _ => None,
                    };
                    (callee, method.0.to_string())
                }
                Expr::Index { .. } => (None, "Index.at".to_string()),
                _ => (None, "send".to_string()),
            };
            let receiver = match expr {
                // `T.make()` has no receiver value: the instantiation of `T`
                // selects its implementation.
                Expr::MethodCall { receiver, .. } => match self.method_call_rewrites.get(&key) {
                    Some(MethodCallRewrite::BinderStaticCall(call)) => {
                        Some(Ty::param(call.self_param))
                    }
                    _ => self.callee_value_type(receiver),
                },
                Expr::Index { object, .. } => self.callee_value_type(object),
                _ => None,
            };
            self.record_invocation_effect(span, receiver, callee, format!("{name}(...)"));
        }
        self.record_intrinsic_suspension(expr, span);
    }

    /// A framed sink runs the encoder it was built with, so the construction
    /// stands for its calls.
    fn record_encoder_candidates(&mut self, expr: &Expr, key: &SpanKey) {
        let builds_encoder = matches!(
            self.call_target(key),
            Some(
                CallTarget::Runtime(crate::RuntimeCallFamily::SinkFromEncoder)
                    | CallTarget::DeclaredRuntime {
                        family: crate::RuntimeCallFamily::SinkFromEncoder,
                        ..
                    }
            )
        );
        if let (true, Expr::Call { args, .. }) = (builds_encoder, expr) {
            let Some((encode, span)) = args.get(1).map(hew_parser::ast::CallArg::expr) else {
                return;
            };
            let candidates = self.callable_candidates_for_expr(encode, span);
            self.indirect_call_candidates
                .insert(key.clone(), candidates);
        }
    }

    /// Publish the body ownership and effect edge of a checked invocation.
    /// Implicit calls use their own checked span and target, just like source
    /// calls, so confinement and lifecycle summaries see the same graph.
    pub(super) fn record_invocation_effect(
        &mut self,
        span: &Span,
        receiver: Option<Ty>,
        callee: Option<Ty>,
        name: String,
    ) {
        let key = SpanKey::in_module(span, self.current_module_idx);
        let owner = self.effect_graph.current_body.clone();
        self.record_expression_owner(&key);
        self.effect_graph
            .seen_calls
            .insert(key.clone(), owner.clone());
        self.effect_graph.calls.insert(
            EffectCallSite::Authored(key),
            Invocation {
                owner,
                receiver,
                callee,
                name,
                source_module: self.current_diagnostic_source_module(),
            },
        );
    }

    fn record_receiver_release_effect(&mut self, key: &SpanKey) {
        let releases_receiver = self.call_target(key).is_some_and(|target| {
            let family = match target {
                CallTarget::Runtime(family) | CallTarget::DeclaredRuntime { family, .. } => {
                    Some(*family)
                }
                CallTarget::RuntimeCollection(method) => method.runtime_family(),
                _ => None,
            };
            family.is_some_and(|family| {
                family.consumes_receiver() || family.releases_receiver_contents()
            })
        });
        if releases_receiver {
            if let Some(receiver) = self.effect_graph.receivers.get(key).cloned() {
                self.record_owned_cleanup_effect(&receiver, &(key.start..key.end));
            }
        }
    }

    fn method_call_consumes_receiver(&self, key: &SpanKey) -> bool {
        if matches!(
            self.method_call_rewrites.get(key),
            Some(MethodCallRewrite::RewriteToFunction {
                consumes_receiver: true,
                ..
            })
        ) || self.actor_delivery_calls.contains_key(key)
        {
            return true;
        }
        if let Some(call) = self.dyn_trait_method_calls.get(key) {
            return call.signature.consumes_receiver;
        }
        if let Some(id) = self.selected_callable_declaration_at(key) {
            if let Some(sig) = self.fn_sigs.get(&id) {
                return sig.consumes_receiver;
            }
        }
        self.call_target(key).is_some_and(|target| match target {
            CallTarget::Runtime(family) | CallTarget::DeclaredRuntime { family, .. } => {
                family.consumes_receiver()
            }
            CallTarget::RuntimeCollection(method) => method
                .runtime_family()
                .is_some_and(crate::RuntimeCallFamily::consumes_receiver),
            _ => false,
        })
    }

    fn record_temporary_subexpression_cleanups(&mut self, expr: &Expr, key: &SpanKey) {
        match expr {
            Expr::MethodCall { receiver, .. } => {
                if !self.method_call_consumes_receiver(key)
                    && self.expr_place(&receiver.0).is_none()
                    && !self.reads_affine_loan(&receiver.0, &receiver.1)
                {
                    let receiver_key = SpanKey::in_module(&receiver.1, self.current_module_idx);
                    if let Some(ty) = self.expr_types.get(&receiver_key).cloned() {
                        self.record_expression_cleanup_effect(&receiver.0, &receiver.1, &ty);
                    }
                }
            }
            Expr::FieldAccess { object, field } => {
                if self.expr_place(&object.0).is_none()
                    && !self.reads_affine_loan(&object.0, &object.1)
                {
                    let object_key = SpanKey::in_module(&object.1, self.current_module_idx);
                    if let Some(ty) = self.expr_types.get(&object_key).cloned() {
                        self.record_projected_temporary_cleanup(
                            &object.0,
                            &object.1,
                            &ty,
                            field.0.name.as_str(),
                        );
                    }
                }
            }
            Expr::Index { object, .. }
                if self.expr_place(&object.0).is_none()
                    && !self.reads_affine_loan(&object.0, &object.1) =>
            {
                let object_key = SpanKey::in_module(&object.1, self.current_module_idx);
                if let Some(ty) = self.expr_types.get(&object_key).cloned() {
                    self.record_expression_cleanup_effect(&object.0, &object.1, &ty);
                }
            }
            _ => {}
        }
    }

    pub(super) fn is_construct_call(&self, span: &Span) -> bool {
        self.effect_graph
            .construct_calls
            .contains(&SpanKey::in_module(span, self.current_module_idx))
    }

    /// A checked variant constructor is a call-form expression with no
    /// executable callee. Mark it at the selection site so body eligibility
    /// does not mistake it for an unresolved function call.
    pub(super) fn record_construct_call(&mut self, span: &Span) {
        let key = SpanKey::in_module(span, self.current_module_idx);
        self.record_expression_owner(&key);
        self.effect_graph
            .seen_calls
            .insert(key.clone(), self.effect_graph.current_body.clone());
        self.effect_graph.construct_calls.insert(key);
    }

    /// Task joins and structured child teardown suspend independently of the
    /// child callable's own effect. Awaiting an ordinary call instead takes
    /// its effect from the invocation edge.
    fn record_intrinsic_suspension(&mut self, expr: &Expr, span: &Span) {
        let witness = match expr {
            Expr::Await(inner)
                if !matches!(inner.0, Expr::Call { .. } | Expr::MethodCall { .. }) =>
            {
                "await"
            }
            Expr::Select { .. } => "select",
            Expr::ForkChild { .. } | Expr::ForkBlock { .. } => "fork",
            Expr::ScopeDeadline { .. } => "scope within",
            _ => return,
        };
        self.mark_body_suspends(witness, span);
    }

    pub(super) fn call_target(&self, key: &SpanKey) -> Option<&CallTarget> {
        self.direct_call_targets
            .get(key)
            .or_else(|| self.resolved_calls.get(key).map(|call| &call.target))
            .or_else(|| {
                self.dyn_trait_method_calls
                    .get(key)
                    .map(|call| &call.target)
            })
            .or_else(|| match self.method_call_rewrites.get(key) {
                Some(
                    MethodCallRewrite::RewriteToFunction { target, .. }
                    | MethodCallRewrite::RewriteModuleQualifiedToFunction { target, .. }
                    | MethodCallRewrite::StaticTraitDispatch { target, .. }
                    | MethodCallRewrite::BinderStaticCall(super::types::BinderTraitCall {
                        target,
                        ..
                    }),
                ) => Some(target),
                _ => None,
            })
    }

    /// Direct calls made by checked impl bodies, grouped by the body's exact
    /// declaration. An unresolved or indirect edge has no declaration to
    /// propagate; its own HIR lowering still verifies the checked call fact.
    pub(super) fn checked_impl_body_callees(&self) -> HashMap<crate::DefId, Vec<crate::DefId>> {
        let mut result: HashMap<crate::DefId, Vec<crate::DefId>> = HashMap::default();
        for body in self.effect_graph.bodies.keys() {
            if let EffectBody::Declaration(id) = body {
                if self.defs.kind(*id) == crate::DeclarationKind::ImplMethod {
                    result.entry(*id).or_default();
                }
            }
        }
        for (key, owner) in &self.effect_graph.seen_calls {
            if self
                .effect_graph
                .calls
                .contains_key(&EffectCallSite::Authored(key.clone()))
                || self.effect_graph.construct_calls.contains(key)
            {
                continue;
            }
            if let Some(EffectBody::Declaration(declaration)) = owner {
                result.remove(declaration);
            }
        }
        for (key, invocation) in &self.effect_graph.calls {
            let Some(EffectBody::Declaration(owner)) = invocation.owner.as_ref() else {
                continue;
            };
            let Some(callees) = result.get_mut(owner) else {
                continue;
            };
            if let Some(CallTarget::User(id) | CallTarget::ImplMethod(id)) =
                self.effect_call_target(key)
            {
                callees.push(*id);
            }
        }
        for callees in result.values_mut() {
            callees.sort_unstable();
            callees.dedup();
        }
        result
    }

    /// Instantiate impl-owned cleanup parameters from the selected receiver.
    /// Both ordinary calls and trait-object fillers use this same binding.
    fn receiver_cleanup_substitutions(
        &self,
        declaration: crate::DefId,
        receiver: &Ty,
        enclosing: &HashMap<crate::ParamHead, Ty>,
    ) -> HashMap<crate::ParamHead, Ty> {
        let Some(method) = self
            .fn_sigs
            .get(&declaration)
            .and_then(|signature| signature.impl_method.as_ref())
        else {
            return HashMap::default();
        };
        let receiver = self.instantiate_schema_type(&self.subst.resolve(receiver), enclosing);
        crate::method_resolution::impl_receiver_substitution(
            &method.receiver_parameters,
            &method.receiver_args,
            receiver.impl_receiver_args(),
        )
        .unwrap_or_default()
    }

    pub(super) fn call_cleanup_substitutions(
        &self,
        declaration: crate::DefId,
        site: &EffectCallSite,
        receiver: Option<&Ty>,
        enclosing: &HashMap<crate::ParamHead, Ty>,
    ) -> HashMap<crate::ParamHead, Ty> {
        let Some(signature) = self.fn_sigs.get(&declaration) else {
            return HashMap::default();
        };
        let mut substitutions = receiver.map_or_else(HashMap::default, |receiver| {
            self.receiver_cleanup_substitutions(declaration, receiver, enclosing)
        });
        let arguments = site
            .authored_span()
            .and_then(|key| {
                self.call_type_args
                    .get(key)
                    .or_else(|| self.callable_value_specializations.get(key))
            })
            .or_else(|| {
                self.effect_for_method(site)
                    .filter(|method| method.target == CallTarget::ImplMethod(declaration))
                    .map(|method| &method.impl_args)
            });
        if let Some(arguments) = arguments {
            // Checked applications publish impl and method arguments in declaration
            // order. A trait slot can carry only the method's own arguments.
            let complete = arguments.len() == signature.type_params.len();
            let parameters: Vec<_> = signature
                .type_params
                .iter()
                .copied()
                .filter(|parameter| complete || !substitutions.contains_key(parameter))
                .collect();
            substitutions.extend(
                parameters.into_iter().zip(
                    arguments
                        .iter()
                        .map(|ty| self.instantiate_schema_type(&self.subst.resolve(ty), enclosing)),
                ),
            );
        }
        // A checked `for` can call `next` on an associated cursor such as
        // `I.IntoIter`. Its binder belongs to the same generic declaration;
        // instantiate it from the actual `I` before resolving that call.
        self.complete_associated_schema_substitutions(&mut substitutions);
        substitutions
    }

    fn wait_site(&self, key: &SpanKey) -> WaitSite {
        WaitSite {
            key: key.clone(),
            source_module: self.current_diagnostic_source_module(),
        }
    }

    fn constrain_formal(&mut self, id: TypeBindingId, key: &SpanKey) {
        let site = self.wait_site(key);
        self.effect_graph.constrained.entry(id).or_insert(site);
    }

    pub(super) fn constrain_formals(
        &mut self,
        candidates: &super::IndirectCallCandidates,
        origin: &SpanKey,
    ) {
        for candidate in &candidates.known {
            if let super::CallableCandidate::Formal(id) = candidate {
                self.constrain_formal(*id, origin);
            }
        }
    }

    /// A closure filling a non-waiting slot imposes its constraint on
    /// captured callbacks it invokes. Its own parameters stay transparent.
    fn constrain_captured_callbacks(&mut self) {
        for obligation in &self.effect_graph.obligations {
            if matches!(obligation.body, EffectBody::Closure(_)) {
                self.effect_graph
                    .constrained_closures
                    .insert(obligation.body.clone());
            }
        }
        let mut calls: Vec<_> = self
            .effect_graph
            .calls
            .iter()
            .filter_map(|(site, call)| {
                let owner = call.owner.as_ref()?;
                self.effect_graph
                    .constrained_closures
                    .contains(owner)
                    .then_some((site, call, owner))
            })
            .collect();
        calls.sort_by_key(|(site, _, _)| {
            let key = site.diagnostic_span();
            (key.module_idx, key.start)
        });
        for (site, call, owner) in calls {
            let Some(candidates) = site
                .authored_span()
                .and_then(|key| self.indirect_call_candidates.get(key))
            else {
                continue;
            };
            for candidate in &candidates.known {
                let super::CallableCandidate::Formal(id) = candidate else {
                    continue;
                };
                if !self
                    .callable_formals
                    .get(owner)
                    .is_some_and(|formals| formals.contains(id))
                {
                    let key = site.diagnostic_span();
                    self.effect_graph
                        .constrained
                        .entry(*id)
                        .or_insert_with(|| WaitSite {
                            key: key.clone(),
                            source_module: call.source_module.clone(),
                        });
                }
            }
        }
    }

    /// A storage or transfer requirement travels backwards through argument
    /// edges. Each formal enters the worklist once, even in a recursive group.
    fn propagate_callback_constraints(
        &mut self,
        flows: &HashMap<SpanKey, Vec<super::CallableArgumentFlow>>,
    ) {
        self.constrain_captured_callbacks();
        if self.effect_graph.constrained.is_empty() {
            return;
        }
        let mut incoming = HashMap::default();
        for (site, arguments) in flows {
            let offset = arguments
                .len()
                .saturating_sub(self.pending_callable_arguments[site].arguments.len());
            for (slot, argument) in arguments.iter().skip(offset).enumerate() {
                if let Some(key) = self.effect_graph.argument_sites.get(&(site.clone(), slot)) {
                    incoming
                        .entry(argument.formal)
                        .or_insert_with(Vec::new)
                        .push((key.clone(), site, &argument.candidates));
                }
            }
        }
        let mut pending: Vec<_> = self.effect_graph.constrained.keys().copied().collect();
        pending.sort_by_key(|binding| binding.0);
        for edges in incoming.values_mut() {
            edges.sort_by_key(|(key, _, _)| (key.module_idx, key.start));
        }
        while let Some(formal) = pending.pop() {
            let origin = self.effect_graph.constrained[&formal].clone();
            for (key, site, candidates) in incoming.remove(&formal).unwrap_or_default() {
                let call = self
                    .effect_graph
                    .calls
                    .get(&EffectCallSite::Authored(site.clone()));
                let source_module = call.and_then(|c| c.source_module.clone());
                let owner = call.and_then(|c| c.owner.clone());
                if matches!(self.expr_types.get(&key).map(Ty::callable_body), Some(Ty::Function { capabilities, .. }) if capabilities.wait == crate::CallableWait::Suspends)
                {
                    let mut error = crate::error::TypeError::new(
                        crate::error::TypeErrorKind::NowaitSuspends,
                        key.start..key.end,
                        if self.effect_graph.filter_arguments.contains(&origin.key) {
                            FILTER_WAIT_ADVICE
                        } else {
                            "a waiting callback cannot fill a non-waiting slot"
                        },
                    )
                    .with_note_source(
                        origin.key.start..origin.key.end,
                        "this use requires a non-waiting callback",
                        origin.source_module.clone(),
                    );
                    error.source_module = source_module;
                    self.errors.push(error);
                    continue;
                }
                for candidate in &candidates.known {
                    let body = match candidate {
                        super::CallableCandidate::Formal(parent) => {
                            if let std::collections::hash_map::Entry::Vacant(entry) =
                                self.effect_graph.constrained.entry(*parent)
                            {
                                entry.insert(origin.clone());
                                pending.push(*parent);
                            }
                            continue;
                        }
                        super::CallableCandidate::Declaration(id) => EffectBody::Declaration(*id),
                        super::CallableCandidate::Closure(site) => {
                            EffectBody::Closure(site.clone())
                        }
                        _ => continue,
                    };
                    self.effect_graph.obligations.push(SuspensionObligation {
                        body,
                        owner: owner.clone(),
                        key: key.clone(),
                        source_module: source_module.clone(),
                        once: false,
                        slot: ObligationSlot::Callback(origin.clone()),
                    });
                }
            }
        }
    }

    fn finish_fork_transfers(
        &mut self,
        graph: &EffectGraph,
        output: &mut SuspensionEffects,
        flows: &HashMap<SpanKey, Vec<super::CallableArgumentFlow>>,
    ) {
        for PendingForkTransfer {
            key,
            diagnostic_span,
            send_in_scope,
            ty,
            candidates,
            source_module,
            acquisition,
            required,
            context,
        } in &graph.fork_transfers
        {
            let ty = self.subst.resolve(ty);
            let proven = |marker| {
                self.type_has_marker(&ty, marker)
                    || (marker == crate::traits::MarkerTrait::Send && *send_in_scope)
                    || self.value_candidates_have_marker(&ty, candidates, marker, flows, graph)
            };
            let deferred_generator_send =
                *required == crate::traits::MarkerTrait::Send && ty.contains_generator();
            let is_send = !deferred_generator_send && proven(crate::traits::MarkerTrait::Send);
            let is_sync = proven(crate::traits::MarkerTrait::Sync);
            if deferred_generator_send {
                output
                    .send_obligations
                    .entry(key.clone())
                    .or_default()
                    .push(SendObligation {
                        ty: ty.clone(),
                        operand: SendOperand::Transfer,
                    });
            }
            output.fork_transfers.insert(
                key.clone(),
                ForkTransferFact {
                    is_send,
                    is_sync,
                    acquisition: *acquisition,
                },
            );
            let permitted = if *required == crate::traits::MarkerTrait::Send {
                is_send || deferred_generator_send
            } else {
                is_sync
            };
            if !permitted {
                // A callback slot can already have diagnosed the exact capture.
                if self.errors.iter().any(|error| {
                    error.kind == crate::error::TypeErrorKind::InvalidSend
                        && error.span == (key.start..key.end)
                        && error.source_module == *source_module
                }) {
                    continue;
                }
                let mut error = crate::error::TypeError::new(
                    crate::error::TypeErrorKind::InvalidSend,
                    diagnostic_span.clone().unwrap_or(key.start..key.end),
                    if *context == "actor send" {
                        format!(
                            "cannot send `{}` to actor: type is not Send",
                            ty.user_facing()
                        )
                    } else if *context == "fork" {
                        format!(
                            "fork cannot transfer `{}`: the value is not proven Send",
                            ty.user_facing()
                        )
                    } else {
                        format!(
                            "{context} cannot schedule `{}`: the value is not proven {required}",
                            ty.user_facing()
                        )
                    },
                );
                error.source_module.clone_from(source_module);
                if *context == "actor send" {
                    error.suggestions.push("keep the resource inside one owning actor and send that actor a message instead — see the language guide, 'Own a resource with an actor'".into());
                }
                if *required == crate::traits::MarkerTrait::Send {
                    self.explain_written_generator(&ty, &mut error.message, &mut error.suggestions);
                }
                self.errors.push(error);
            }
        }
    }

    #[allow(
        clippy::too_many_lines,
        reason = "Resolve the effect fixed point and report its source obligations in one pass"
    )]
    pub(super) fn finish_suspension_effects(
        &mut self,
        flows: &HashMap<SpanKey, Vec<super::CallableArgumentFlow>>,
    ) -> SuspensionEffects {
        self.propagate_callback_constraints(flows);
        let graph = std::mem::take(&mut self.effect_graph);
        let memo = self
            .finalization_memo
            .shared()
            .filter(|memo| memo.effects.holds_for(self, &graph, flows));
        let memo = memo.as_ref().map(|memo| &memo.effects);
        let mut solver = match memo {
            Some(memo) => EffectSolver::resume(
                self,
                &graph,
                flows,
                memo.progress.clone(),
                &memo.settled,
                &memo.flow_sites,
            ),
            None => EffectSolver::new(self, &graph, flows),
        };
        let mut conservative = HashSet::default();
        for body in graph.bodies.keys() {
            let suspends = match memo {
                Some(memo) if memo.settled.contains(body) => memo.suspending.contains(body),
                _ => solver.body(body, true).is_some(),
            };
            if suspends {
                conservative.insert(body.clone());
            }
        }
        let calls: HashMap<_, _> = graph
            .calls
            .iter()
            .map(|(key, invocation)| {
                let suspends = memo
                    .and_then(|memo| memo.calls.get(key).copied())
                    .unwrap_or_else(|| solver.invocation(key, invocation));
                (key.clone(), suspends)
            })
            .collect();
        let nonwaiting_generators: HashSet<_> = self
            .expression_value_candidates
            .iter()
            .filter(|(key, candidates)| {
                self.expr_types
                    .get(*key)
                    .is_some_and(|ty| ty.as_generator().is_some())
                    && !solver.generator_may_wait(candidates)
            })
            .map(|(key, _)| key.clone())
            .collect();
        // A memo holds only for a root with no obligation of its own, and a
        // recorded dependency set discharged all of its obligations.
        let failures: Vec<_> = graph
            .obligations
            .iter()
            .map(|obligation| {
                if memo.is_some() {
                    Vec::new()
                } else if matches!(
                    obligation.slot,
                    ObligationSlot::Dyn {
                        generator_next: true,
                        ..
                    }
                ) {
                    // The blanket impl delegates to this particular producer.
                    // Its abstract receiver alone cannot prove a synchronous pull.
                    if nonwaiting_generators.contains(&obligation.key) {
                        Vec::new()
                    } else {
                        solver.generator_obligation(obligation, flows)
                    }
                } else {
                    solver.obligation(obligation)
                }
            })
            .collect();
        if self.finalization_memo.is_recording() {
            let mut settled: HashSet<EffectBody> = graph.bodies.keys().cloned().collect();
            settled.extend(graph.calls.values().filter_map(|call| call.owner.clone()));
            settled.extend(graph.releases.iter().map(|release| release.owner.clone()));
            settled.extend(graph.once_releases.keys().cloned());
            let progress = solver.into_progress();
            let effects = EffectMemo {
                read_formals: progress.read_formals().clone(),
                progress,
                settled,
                suspending: conservative.clone(),
                calls: calls.clone(),
                obligations: graph.obligations.len(),
                obligation_contexts: self.obligation_context_declarations(&graph),
                flow_sites: flows.keys().cloned().collect(),
                formals: self.callable_formals.values().flatten().copied().collect(),
            };
            if let Some(record) = self.finalization_memo.record() {
                record.effects = effects;
            }
        } else {
            drop(solver);
        }
        let mut output = SuspensionEffects {
            nonwaiting_generators,
            send_obligations: graph.send_obligations.clone(),
            construct_calls: graph.construct_calls.clone(),
            call_owners: graph.expression_owners.clone().take_rows(),
            value_operations: graph
                .value_operations
                .iter()
                .map(|(key, (ty, capability))| {
                    (
                        key.clone(),
                        (
                            self.subst.resolve(ty).materialize_literal_defaults(),
                            *capability,
                        ),
                    )
                })
                .collect(),
            rendering_operations: graph
                .rendering_operations
                .iter()
                .map(|(key, ty)| {
                    (
                        key.clone(),
                        self.subst.resolve(ty).materialize_literal_defaults(),
                    )
                })
                .collect(),
            iteration_operations: graph
                .iteration_operations
                .iter()
                .map(|(key, ty)| {
                    (
                        key.clone(),
                        self.subst.resolve(ty).materialize_literal_defaults(),
                    )
                })
                .collect(),
            receivers: graph
                .receivers
                .iter()
                .map(|(key, ty)| {
                    (
                        key.clone(),
                        self.subst.resolve(ty).materialize_literal_defaults(),
                    )
                })
                .collect(),
            unresolved_calls: graph
                .seen_calls
                .iter()
                .filter(|(key, _)| {
                    !graph
                        .calls
                        .contains_key(&EffectCallSite::Authored((*key).clone()))
                        && !graph.construct_calls.contains(*key)
                })
                .filter_map(|(key, owner)| Some((key.clone(), owner.clone()?)))
                .collect(),
            confined: graph.confined.clone(),
            releases: self.published_cleanup_effects(&graph),
            actor_fields: self.actor_field_binding_ids.clone(),
            constructed_bodies: graph.constructed_bodies.clone(),
            ..SuspensionEffects::default()
        };
        for body in graph.bodies.keys() {
            output.bodies.insert(
                body.clone(),
                SuspensionEffect::from_bool(conservative.contains(body)),
            );
        }
        for site in graph.calls.keys() {
            let key = site.diagnostic_span();
            let suspends = calls[site];
            // Generator loops synthesize one pull, keyed by the loop rather
            // than the expression that constructs the lazy generator.
            if site.authored_span().is_some() || graph.generator_pull(site).is_some() {
                output
                    .calls
                    .insert(key.clone(), SuspensionEffect::from_bool(suspends));
            }
            if suspends && site.authored_span().is_none() {
                self.actor_callbacks.suspensions.insert(key.clone());
            }
        }
        // A broken declaration contract already diagnoses the body or
        // specialization. Recommending a wider storage slot cannot fix it.
        let failed_contracts: HashSet<_> = graph
            .obligations
            .iter()
            .zip(&failures)
            .filter(|(owed, errors)| {
                !errors.is_empty()
                    && matches!(owed.slot, ObligationSlot::Method(MethodContract::Nowait))
            })
            .map(|(owed, _)| &owed.body)
            .collect();
        let mut reported_obligations = HashSet::default();
        for (obligation, failures) in graph.obligations.iter().zip(failures) {
            if matches!(obligation.body, EffectBody::Declaration(_))
                && !graph.bodies.contains_key(&obligation.body)
            {
                continue;
            }
            if matches!(
                obligation.slot,
                ObligationSlot::Callable(_)
                    | ObligationSlot::NowaitArgument
                    | ObligationSlot::Callback(_)
            ) && failed_contracts.contains(&obligation.body)
            {
                continue;
            }
            if failures.is_empty() {
                // A pure concrete instantiation does not establish purity
                // for every use of a generic declaration.
                if matches!(obligation.slot, ObligationSlot::Callable(_))
                    && !matches!(obligation.body, EffectBody::Declaration(id)
                        if self.fn_sigs.get(&id).is_some_and(|sig| !sig.type_params.is_empty()))
                {
                    output
                        .bodies
                        .insert(obligation.body.clone(), SuspensionEffect::Never);
                }
                continue;
            }
            let witness = failures
                .first()
                .map(|(_, _, witness)| witness)
                .expect("suspending instance");
            let subject = match &obligation.body {
                EffectBody::Declaration(id) => {
                    format!("function `{}`", self.defs.callable_diagnostic_path(*id))
                }
                EffectBody::Generator(id) => {
                    format!("generator `{}`", self.defs.callable_diagnostic_path(*id))
                }
                EffectBody::GeneratorBlock(_) => "generator block".to_string(),
                EffectBody::Closure(_) => "closure".to_string(),
            };
            let boundary = match &obligation.slot {
                ObligationSlot::Callback(origin) => &origin.key,
                _ => &obligation.key,
            };
            let message = match &obligation.slot {
                ObligationSlot::Method(MethodContract::Nowait) => {
                    format!("{subject} suspends via `{witness}`. A #[nowait] function cannot wait")
                }
                ObligationSlot::Method(MethodContract::Interceptor) => {
                    "an interceptor may wait only through `call.proceed()`. Move this wait into a receive handler".to_string()
                }
                ObligationSlot::NowaitArgument | ObligationSlot::Callback(_)
                    if graph.filter_arguments.contains(boundary) => format!(
                    "{subject} suspends via `{witness}`. {FILTER_WAIT_ADVICE}"
                ),
                ObligationSlot::Callback(_) => format!(
                    "{subject} suspends via `{witness}`. This use requires a non-waiting callback"
                ),
                ObligationSlot::NowaitArgument => format!(
                    "{subject} suspends via `{witness}`. This callback argument cannot wait"
                ),
                ObligationSlot::Method(MethodContract::RuntimeHook) => {
                    format!("{subject} suspends via `{witness}`. A runtime hook cannot wait")
                }
                ObligationSlot::Method(MethodContract::ResourceClose) => format!(
                    "{subject} suspends via `{witness}`. Move the wait to an explicit operation before cleanup"
                ),
                ObligationSlot::Callable(slot) => format!(
                    "{subject} suspends via `{witness}`; `{slot}` never suspends, write `fn[suspends]`"
                ),
                ObligationSlot::Dyn { generator_next: true, target, .. } => format!(
                    "the generator can wait, so it cannot fill `Iterator::next` in `{target}`. Move the wait outside the generator or use it directly"
                ),
                ObligationSlot::Dyn { method, target, .. } => format!(
                    "{subject} suspends via `{witness}`, so it cannot fill \
                     `{method}` in `{target}`. Move the wait outside the method or declare the trait method `fn[suspends]`"
                ),
            };
            for (key, source_module, witness) in failures {
                // Distinct coercion sites in one generic body can discharge at
                // the same failing call instance. They are separate solver
                // obligations but describe one source diagnostic there.
                if !reported_obligations.insert((
                    key.clone(),
                    source_module.clone(),
                    message.clone(),
                )) {
                    continue;
                }
                let mut error = crate::error::TypeError::new(
                    match obligation.slot {
                        ObligationSlot::Method(MethodContract::Interceptor) => {
                            crate::error::TypeErrorKind::InterceptWait
                        }
                        ObligationSlot::Method(MethodContract::RuntimeHook) => {
                            crate::error::TypeErrorKind::RuntimeHookSuspends
                        }
                        ObligationSlot::Method(MethodContract::ResourceClose) => {
                            crate::error::TypeErrorKind::ResourceCloseSuspends
                        }
                        ObligationSlot::Method(MethodContract::Nowait)
                        | ObligationSlot::NowaitArgument
                        | ObligationSlot::Callback(_)
                        | ObligationSlot::Callable(_) => {
                            crate::error::TypeErrorKind::NowaitSuspends
                        }
                        ObligationSlot::Dyn { .. } => crate::error::TypeErrorKind::DynSlotSuspends,
                    },
                    key.start..key.end,
                    message.clone(),
                );
                error.source_module = source_module;
                // The interceptor diagnostic already points at the waiting
                // expression. A different wait in the body is unrelated.
                if matches!(
                    obligation.slot,
                    ObligationSlot::Method(MethodContract::Interceptor)
                ) {
                    self.errors.push(error);
                    continue;
                }
                if key != obligation.key
                    && matches!(
                        obligation.slot,
                        ObligationSlot::Dyn {
                            generator_next: true,
                            ..
                        }
                    )
                {
                    error = error.with_note_source(
                        obligation.key.start..obligation.key.end,
                        "this use requires a generator that never waits",
                        obligation.source_module.clone(),
                    );
                }
                if let ObligationSlot::Callback(origin) = &obligation.slot {
                    error = error.with_note_source(
                        origin.key.start..origin.key.end,
                        "this use requires a non-waiting callback",
                        origin.source_module.clone(),
                    );
                }
                if let Some((site, _)) = graph
                    .bodies
                    .get(&obligation.body)
                    .and_then(|sites| sites.first())
                {
                    error = error.with_note_source(
                        site.key.start..site.key.end,
                        "this operation can wait",
                        site.source_module.clone(),
                    );
                } else if let Some((site, call)) = graph
                    .calls
                    .iter()
                    .filter(|(_, call)| {
                        call.owner.as_ref() == Some(&obligation.body) && call.name == witness
                    })
                    .min_by_key(|(site, _)| site.diagnostic_span().start)
                {
                    let span = site.diagnostic_span();
                    error = error.with_note_source(
                        span.start..span.end,
                        "this call can wait",
                        call.source_module.clone(),
                    );
                }
                self.errors.push(error);
            }
        }
        self.finish_fork_transfers(&graph, &mut output, flows);
        self.settle_generator_obligations(&mut output, &graph);
        // A literal instance must name its concrete frame before the check.
        for requirements in output.send_obligations.values_mut() {
            for requirement in requirements.iter_mut() {
                requirement.ty = self.finalize_type_for_handoff(&requirement.ty);
            }
            let mut seen = HashSet::default();
            requirements.retain(|requirement| seen.insert(requirement.clone()));
        }
        self.check_generator_obligations(&mut output, &graph);
        for site in graph.spawn_moves {
            output.fork_transfers.insert(
                site,
                ForkTransferFact {
                    is_send: false,
                    is_sync: false,
                    acquisition: crate::ClosureCaptureAcquisition::Move,
                },
            );
        }
        output
    }
}
