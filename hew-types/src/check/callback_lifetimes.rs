//! Lifetimes of inline callbacks, including closures retained by a lazy
//! iterator until its terminal operation. Parameter edges use checker identities.

use super::effects::EffectBody;
use super::{
    scope, walk_block, AnonContext, CallArg, CallTarget, CallableArgumentFlow, CallableCandidate,
    Checker, Expr, FnDecl, HashMap, HashSet, Ident, MethodCallRewrite, NodeVisitor, Pattern, Span,
    SpanKey, Spanned, Ty, VecHigherOrderOp,
};
use crate::{env::TypeBindingId, DefId};

#[derive(Default, Debug, Clone)]
pub(super) struct CallbackLifetimes {
    iterator_uses: HashMap<TypeBindingId, Option<Span>>,
    /// Invocation and forwarding sites of formals that have no other use.
    formal_uses: HashMap<TypeBindingId, Vec<SpanKey>>,
    formal_destinations: HashMap<TypeBindingId, Destination>,
    argument_contexts: HashMap<(SpanKey, SpanKey), AnonContext>,
    pub(super) iterator_members: HashMap<DefId, IteratorMember>,
}

impl CallbackLifetimes {
    pub(in crate::check) fn take_body_rows(&mut self) -> impl Fn(&mut Self) + use<> {
        take_body_rows!(self; iterator_members, iterator_uses, formal_uses, formal_destinations, argument_contexts)
    }
}

/// What a shipped `std.iter` declaration does with the iterator it consumes.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum IteratorMember {
    /// The result holds the iterator and the callback.
    Adapter,
    /// The call drives the iterator to completion.
    Terminal,
}

/// If several paths escape, report a known transfer before a local store.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
enum Destination {
    Stored,
    Returned,
    Sent,
}

impl Destination {
    fn context(self) -> AnonContext {
        match self {
            Self::Stored => AnonContext::StoredInBinding,
            Self::Returned => AnonContext::Returned,
            Self::Sent => AnonContext::Sent,
        }
    }
}

#[derive(Default)]
struct ParameterUses {
    invoked: HashSet<usize>,
    mentions: Vec<(Ident, Span)>,
    forwarded: HashMap<usize, (Span, usize)>,
    destinations: HashMap<usize, Destination>,
    detached: Vec<Span>,
    opaque: bool,
}

impl ParameterUses {
    fn destination(&mut self, expr: &Spanned<Expr>, dest: Destination) {
        if matches!(expr.0, Expr::Ident(_)) {
            self.destinations.insert(expr.1.start, dest);
        }
    }
}

impl NodeVisitor for ParameterUses {
    fn visit_stmt(&mut self, stmt: &super::Stmt, _: &Span) {
        match stmt {
            super::Stmt::Return(Some(value)) => self.destination(value, Destination::Returned),
            super::Stmt::Assign { value, .. }
            | super::Stmt::Let {
                value: Some(value), ..
            }
            | super::Stmt::Var {
                value: Some(value), ..
            } => self.destination(value, Destination::Stored),
            _ => {}
        }
    }

    fn visit_expr(&mut self, expr: &Expr, span: &Span) {
        if let Expr::Call { args, .. } | Expr::MethodCall { args, .. } = expr {
            for (index, arg) in args.iter().enumerate() {
                if matches!(arg.expr().0, Expr::Ident(_)) {
                    self.forwarded
                        .insert(arg.expr().1.start, (span.clone(), index));
                }
            }
        }
        match expr {
            Expr::Call { function, .. } if matches!(function.0, Expr::Ident(_)) => {
                self.invoked.insert(function.1.start);
            }
            Expr::Spawn { args, .. } => {
                for (_, value) in args {
                    self.destination(value, Destination::Sent);
                }
            }
            Expr::Return(Some(value)) => self.destination(value, Destination::Returned),
            Expr::Ident(ident) => self.mentions.push((*ident, span.clone())),
            Expr::Lambda { .. }
            | Expr::SpawnLambdaActor { .. }
            | Expr::GenBlock { .. }
            | Expr::ForkBlock { .. }
            | Expr::ForkChild { .. } => self.detached.push(span.clone()),
            Expr::Select { arms, .. } => self
                .detached
                .extend(arms.iter().map(|a| a.source.1.clone())),
            Expr::MacroCall(_) | Expr::MacroInvocation { .. } => self.opaque = true,
            _ => {}
        }
    }
}

impl Checker {
    pub(super) fn record_direct_callback_parameters(&mut self, declaration: DefId, fd: &FnDecl) {
        if let Some(member) = self.iterator_member(declaration, fd) {
            self.callback_lifetimes
                .iterator_members
                .insert(declaration, member);
        }
        if fd.is_generator
            || fd.intrinsic.is_some()
            || fd
                .attributes
                .iter()
                .any(|attribute| attribute.name == "extern_symbol")
        {
            return;
        }
        let Some(formals) = self
            .callable_formals
            .get(&EffectBody::Declaration(declaration))
        else {
            return;
        };
        let Some(sig) = self.fn_sigs.get(&declaration) else {
            return;
        };
        // The signature's slots leave out the receiver.
        let receiver = usize::from(fd.params.first().is_some_and(|param| param.is_receiver));
        let mut candidates: HashSet<_> = formals
            .iter()
            .skip(receiver)
            .zip(&sig.params)
            .filter_map(|(id, p)| {
                matches!(p.ty.callable_body(), Ty::Function { .. }).then_some(*id)
            })
            .collect();
        if candidates.is_empty() {
            return;
        }
        let mut uses = ParameterUses::default();
        if let Some(value) = &fd.body.trailing_expr {
            uses.destination(value, Destination::Returned);
        }
        walk_block(&fd.body, &mut uses);
        if uses.opaque {
            return;
        }
        let mut uses_by_formal: HashMap<_, Vec<_>> = candidates
            .iter()
            .map(|formal| (*formal, Vec::new()))
            .collect();
        for (name, span) in &uses.mentions {
            let key = SpanKey::in_module(span, self.current_module_idx);
            let Some(scope::Resolution::Local(id)) = self.scopes.resolutions().get(&key) else {
                // An unresolved occurrence cannot prove that a same-spelled
                // parameter remains confined to this invocation.
                for (param, formal) in fd.params.iter().zip(formals) {
                    if param.name == *name {
                        candidates.remove(formal);
                    }
                }
                continue;
            };
            let forwarded = uses.forwarded.get(&span.start).and_then(|(site, index)| {
                let site = SpanKey::in_module(site, self.current_module_idx);
                // The first argument of `Trait.method(value, ...)` is its receiver.
                let receiver = usize::from(self.trait_qualified_calls.contains(&site));
                Some((site, index.checked_sub(receiver)?))
            });
            let destination = uses.destinations.get(&span.start).copied().or_else(|| {
                forwarded
                    .as_ref()
                    .and_then(|(site, _)| self.sends_callback_at(site).then_some(Destination::Sent))
            });
            if let Some(destination) = destination.filter(|_| uses_by_formal.contains_key(id)) {
                self.callback_lifetimes
                    .formal_destinations
                    .entry(*id)
                    .and_modify(|prev| *prev = (*prev).max(destination))
                    .or_insert(destination);
                candidates.remove(id);
            }
            if !candidates.contains(id) {
                continue;
            }
            let sites = uses_by_formal.get_mut(id).expect("candidate parameter");
            if uses
                .detached
                .iter()
                .any(|s| s.start <= span.start && span.end <= s.end)
            {
                candidates.remove(id);
            } else if let Some((site, index)) = forwarded {
                if !self.is_eager_vec_callback(&site, index) {
                    sites.push(site);
                }
            } else if !uses.invoked.contains(&span.start) {
                candidates.remove(id);
            }
        }
        uses_by_formal.retain(|formal, _| candidates.contains(formal));
        self.callback_lifetimes.formal_uses.extend(uses_by_formal);
    }

    /// The result type shows whether the consumed iterator outlives the call:
    /// an adapter returns one of the module's own iterator types, or the
    /// iterator type its impl was written for.
    fn iterator_member(&self, declaration: DefId, fd: &FnDecl) -> Option<IteratorMember> {
        fn holds_iterator(ty: &Ty, defs: &crate::DefTable, module: crate::ModuleId) -> bool {
            let mut holds = matches!(ty.head(), Some(crate::TypeHead::Nominal(nominal))
                if defs.module(nominal.id.declaration()) == Some(module));
            ty.for_each_child(&mut |child| holds |= holds_iterator(child, defs, module));
            holds
        }
        if self.current_module.as_deref() != Some("std.iter")
            || !self
                .current_item_source
                .as_ref()
                .is_some_and(|path| self.module_registry.is_std_source(path, "std.iter"))
        {
            return None;
        }
        if !fd.consumes_self && !fd.params.first()?.is_consume {
            return None;
        }
        let result = &self.fn_sigs.get(&declaration)?.return_type;
        let returns_input = matches!(result.head(), Some(crate::TypeHead::Param(parameter))
            if parameter.id.declaration_owner() != Some(declaration));
        let module = self.defs.module(declaration)?;
        Some(
            if returns_input || holds_iterator(result, &self.defs, module) {
                IteratorMember::Adapter
            } else {
                IteratorMember::Terminal
            },
        )
    }

    /// A forwarding function proves the same lifetime when every formal it
    /// passes the callback to has that proof. Actual-to-formal edges already
    /// account for receivers, named arguments and imported declarations.
    pub(super) fn solve_callback_arguments(
        &mut self,
        flows: &HashMap<SpanKey, Vec<CallableArgumentFlow>>,
    ) {
        // Recursive forwarding confines a callback provided every edge ends
        // at another confined formal. Remove leaks to a fixed point.
        let mut bounded: HashSet<_> = self
            .callback_lifetimes
            .formal_uses
            .keys()
            .copied()
            .collect();
        loop {
            let previous = bounded.len();
            for (formal, sites) in &self.callback_lifetimes.formal_uses {
                let forwards_safely = sites.iter().all(|site| {
                    let Some(arguments) = flows.get(site) else {
                        return false;
                    };
                    let mut routed = false;
                    for argument in arguments {
                        if argument
                            .candidates
                            .known
                            .contains(&CallableCandidate::Formal(*formal))
                        {
                            if argument.candidates.may_be_unknown
                                || !bounded.contains(&argument.formal)
                            {
                                return false;
                            }
                            routed = true;
                        }
                    }
                    routed
                });
                if !forwards_safely {
                    bounded.remove(formal);
                }
            }
            if bounded.len() == previous {
                break;
            }
        }
        // Carry an observed ownership transfer back to the supplying parameter
        // along the same actual-to-formal edges used for confinement.
        let mut destinations = self.callback_lifetimes.formal_destinations.clone();
        loop {
            let mut changed = false;
            for arg in flows.values().flatten() {
                let Some(dest) = destinations.get(&arg.formal).copied() else {
                    continue;
                };
                for candidate in &arg.candidates.known {
                    if let CallableCandidate::Formal(formal) = candidate {
                        if destinations.get(formal).is_none_or(|old| *old < dest) {
                            destinations.insert(*formal, dest);
                            changed = true;
                        }
                    }
                }
            }
            if !changed {
                break;
            }
        }
        for (site, args) in flows {
            for arg in args {
                let context = destinations
                    .get(&arg.formal)
                    .copied()
                    .map(Destination::context)
                    .or_else(|| {
                        bounded
                            .contains(&arg.formal)
                            .then_some(AnonContext::BoundedByCall(site.start, site.end))
                    });
                if let Some(context) = context {
                    for candidate in &arg.candidates.known {
                        if let CallableCandidate::Closure(closure) = candidate {
                            self.callback_lifetimes
                                .argument_contexts
                                .insert((site.clone(), closure.clone()), context);
                        }
                    }
                }
            }
        }
    }

    fn sends_callback_at(&self, key: &SpanKey) -> bool {
        self.actor_method_dispatch.contains_key(key)
            || matches!(
                self.call_target(key),
                Some(
                    CallTarget::Runtime(crate::runtime_call::RuntimeCallFamily::StreamSendLayout)
                        | CallTarget::DeclaredRuntime {
                            family: crate::runtime_call::RuntimeCallFamily::StreamSendLayout,
                            ..
                        }
                )
            )
    }

    fn is_eager_vec_callback(&self, site: &SpanKey, index: usize) -> bool {
        let Some(MethodCallRewrite::BuiltinVecHigherOrder { op, .. }) =
            self.method_call_rewrites.get(site)
        else {
            return false;
        };
        let slot = self
            .call_argument_slots
            .get(site)
            .and_then(|slots| slots.get(index))
            .copied()
            .unwrap_or(index);
        slot == usize::from(*op == VecHigherOrderOp::Fold)
    }

    pub(super) fn record_iterator_use(&mut self, span: &Span, ctx: AnonContext, in_fork: bool) {
        let key = SpanKey::in_module(span, self.current_module_idx);
        let Some(scope::Resolution::Local(id)) = self.scopes.resolutions().get(&key) else {
            return;
        };
        let consumer = match ctx {
            AnonContext::ConsumedIterator(start, end) if !in_fork => Some(start..end),
            _ => None,
        };
        self.callback_lifetimes
            .iterator_uses
            .entry(*id)
            .and_modify(|uses| *uses = None)
            .or_insert(consumer);
    }

    pub(super) fn stored_iterator_context(&mut self, pattern: &Spanned<Pattern>) -> AnonContext {
        if matches!(pattern.0, Pattern::Identifier(_)) {
            let key = SpanKey::in_module(&pattern.1, self.current_module_idx);
            if let Some(scope::Resolution::Local(id)) = self.scopes.resolutions().get(&key) {
                if let Some(Some(usage)) = self.callback_lifetimes.iterator_uses.remove(id) {
                    return AnonContext::ConsumedIterator(usage.start, usage.end);
                }
            }
        }
        AnonContext::StoredInBinding
    }

    pub(super) fn classify_call_argument_escapes(
        &mut self,
        expression: &Expr,
        span: &Span,
        function: &Spanned<Expr>,
        args: &[CallArg],
        in_fork: bool,
        ctx: AnonContext,
    ) {
        let key = SpanKey::in_module(span, self.current_module_idx);
        let target = self.call_target(&key).and_then(|target| match target {
            CallTarget::User(id) | CallTarget::ImplMethod(id) => Some(*id),
            _ => None,
        });
        let module_call = matches!(
            self.method_call_rewrites.get(&key),
            Some(MethodCallRewrite::RewriteModuleQualifiedToFunction { .. })
        );
        let method = matches!(expression, Expr::MethodCall { .. }) && !module_call;
        // Only the declarations shipped in std.iter have these iterator
        // ownership contracts. User-defined methods with the same spelling do
        // not acquire this lifetime proof.
        let iterator_member =
            target.and_then(|id| self.callback_lifetimes.iterator_members.get(&id).copied());
        let terminal = iterator_member == Some(IteratorMember::Terminal);
        let adapter = iterator_member == Some(IteratorMember::Adapter);
        let consumed = match ctx {
            AnonContext::ConsumedIterator(start, end) if adapter => Some((start, end)),
            _ if terminal => Some((span.start, span.end)),
            _ => None,
        };
        let input_context = consumed.map_or(AnonContext::Other, |(a, b)| {
            AnonContext::ConsumedIterator(a, b)
        });
        self.classify_escapes_in_expr(
            &function.0,
            &function.1,
            in_fork,
            if method {
                input_context
            } else {
                AnonContext::BoundedByCall(span.start, span.end)
            },
        );
        for (index, arg) in args.iter().enumerate() {
            let slot = self
                .call_argument_slots
                .get(&key)
                .and_then(|slots| slots.get(index))
                .copied()
                .unwrap_or(index)
                + usize::from(method);
            let formal = self
                .callback_lifetimes
                .argument_contexts
                .get(&(
                    key.clone(),
                    SpanKey::in_module(&arg.expr().1, self.current_module_idx),
                ))
                .copied();
            let callback = if slot == 0 && !method && (terminal || adapter) {
                input_context
            } else if self.sends_callback_at(&key) {
                AnonContext::Sent
            } else if self.is_eager_vec_callback(&key, index) {
                AnonContext::BoundedByCall(span.start, span.end)
            } else if let Some((a, b)) = consumed.filter(|_| adapter) {
                AnonContext::BoundedByCall(a, b)
            } else if let Some(context) =
                formal.filter(|_| !adapter && matches!(arg.expr().0, Expr::Lambda { .. }))
            {
                context
            } else {
                AnonContext::PassedToHigherOrder
            };
            self.classify_escapes_in_expr(&arg.expr().0, &arg.expr().1, in_fork, callback);
        }
    }
}
