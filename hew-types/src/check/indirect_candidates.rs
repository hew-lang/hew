//! Checker-owned provenance for function values at indirect calls.

use super::scope::Resolution;
use super::types::{
    CallableArgumentFlow, CallableCandidate, CallableDispatchActual, CallableFieldFlow, Checker,
    IndirectCallCandidates, PendingCallableArguments, PendingCallableTarget, SpanKey,
};
use super::{CallTarget, MethodCallRewrite};
use crate::DeclarationKind;
use hew_parser::ast::{CallArg, Expr, Ident, Param, Span, Spanned};

enum FieldAccessMember {
    Named(crate::NominalId, u32),
    Tuple(usize, usize),
}

impl Checker {
    /// Provenance tracks callables, task handles and actor self. Scalars and
    /// collections of scalars cannot carry these origins; abstract and nominal
    /// values remain conservative because their members may do so.
    fn type_may_carry_value_candidates(ty: &crate::Ty) -> bool {
        match ty {
            crate::Ty::Never | crate::Ty::String | crate::Ty::Bytes => false,
            crate::Ty::Tuple(items) => items.iter().any(Self::type_may_carry_value_candidates),
            crate::Ty::Array(item, _) | crate::Ty::Slice(item) => {
                Self::type_may_carry_value_candidates(item)
            }
            crate::Ty::Named { head, args }
                if matches!(
                    head.builtin(),
                    Some(
                        crate::BuiltinType::Option
                            | crate::BuiltinType::Result
                            | crate::BuiltinType::Vec
                            | crate::BuiltinType::HashMap
                            | crate::BuiltinType::HashSet
                    )
                ) =>
            {
                args.iter().any(Self::type_may_carry_value_candidates)
            }
            ty if ty.is_primitive() => false,
            _ => true,
        }
    }

    /// Read the selected declaration or lexical binding at the authored
    /// expression. An absent row is opaque; a spelling is never a candidate.
    pub(super) fn resolved_callable_candidate(&self, span: &Span) -> IndirectCallCandidates {
        let key = SpanKey::in_module(span, self.current_module_idx);
        match self.scopes.resolutions().get(&key) {
            Some(Resolution::Local(id)) => self
                .env
                .value_candidates(*id)
                .cloned()
                .unwrap_or_else(IndirectCallCandidates::unknown),
            Some(Resolution::Def(id) | Resolution::Member(id))
                if matches!(
                    self.defs.kind(*id),
                    DeclarationKind::Function
                        | DeclarationKind::ExternFunction
                        | DeclarationKind::TraitMethod
                        | DeclarationKind::ImplMethod
                        | DeclarationKind::DefaultImplMethod
                ) =>
            {
                IndirectCallCandidates::single(CallableCandidate::Declaration(*id))
            }
            _ => IndirectCallCandidates::unknown(),
        }
    }

    pub(super) fn callable_candidates_for_expr(
        &self,
        expr: &Expr,
        span: &Span,
    ) -> IndirectCallCandidates {
        let candidates = self.unerased_value_candidates(expr, span);
        self.erased_value_candidates(span, candidates)
    }

    /// The candidates of a binary operation's value, which no operator
    /// produces beyond what its checked type admits.
    pub(super) fn binary_value_candidates(&self, span: &Span) -> IndirectCallCandidates {
        let key = SpanKey::in_module(span, self.current_module_idx);
        let candidates = self
            .typed_value_candidates(&key, false)
            .unwrap_or_else(IndirectCallCandidates::unknown);
        self.erased_value_candidates(span, candidates)
    }

    fn erased_value_candidates(
        &self,
        span: &Span,
        candidates: IndirectCallCandidates,
    ) -> IndirectCallCandidates {
        let site = SpanKey::in_module(span, self.current_module_idx);
        if self.has_dyn_erasure(&site) {
            candidates.erased(site)
        } else {
            candidates
        }
    }

    /// Candidates settled by the checked type or already published for `key`.
    fn typed_value_candidates(
        &self,
        key: &SpanKey,
        literal: bool,
    ) -> Option<IndirectCallCandidates> {
        if literal
            || self.expr_types.get(key).is_some_and(|ty| {
                !Self::type_may_carry_value_candidates(
                    &self.subst.resolve(ty).materialize_literal_defaults(),
                )
            })
        {
            return Some(IndirectCallCandidates {
                known: Vec::new(),
                may_be_unknown: false,
            });
        }
        self.expression_value_candidates.get(key).cloned()
    }

    fn vector_runtime_op(
        &self,
        receiver: &Spanned<Expr>,
        key: &SpanKey,
    ) -> Option<crate::VecValueOp> {
        let receiver = self
            .expr_types
            .get(&SpanKey::in_module(&receiver.1, self.current_module_idx))?;
        if !Self::type_may_carry_value_candidates(&self.subst.resolve(receiver)) {
            return None;
        }
        let family = match self.selected_callable_target_at(key)? {
            CallTarget::RuntimeCollection(method) => method.runtime_family()?,
            CallTarget::Runtime(family) => *family,
            _ => return None,
        };
        match family {
            crate::RuntimeCallFamily::Vector(operation) => Some(operation),
            _ => None,
        }
    }

    fn vector_origins(
        &self,
        expr: &Expr,
        span: &Span,
        key: &SpanKey,
    ) -> Option<IndirectCallCandidates> {
        use crate::VecValueOp;
        match expr {
            Expr::Array(values) => Some(IndirectCallCandidates::sequence(
                values
                    .iter()
                    .map(|item| {
                        let value = item.expr();
                        let source = self.callable_candidates_for_expr(&value.0, &value.1);
                        match item {
                            hew_parser::ast::ArrayElement::Value(_) => source,
                            hew_parser::ast::ArrayElement::Spread(_) => source.sequence_item(),
                        }
                    })
                    .collect(),
            )),
            Expr::Call { .. } | Expr::MethodCall { .. }
                if matches!(
                    self.selected_callable_target(span),
                    Some(CallTarget::Runtime(crate::RuntimeCallFamily::VecNew))
                ) =>
            {
                Some(IndirectCallCandidates::sequence(Vec::new()))
            }
            Expr::MethodCall { receiver, .. }
                if self.vector_method(key) == Some(crate::VecMethod::Clone) =>
            {
                Some(self.callable_candidates_for_expr(&receiver.0, &receiver.1))
            }
            Expr::MethodCall { receiver, .. }
            | Expr::Index {
                object: receiver, ..
            } => match self.vector_runtime_op(receiver, key)? {
                VecValueOp::Pop
                | VecValueOp::Remove
                | VecValueOp::Index
                | VecValueOp::IndexBorrow => Some(
                    self.callable_candidates_for_expr(&receiver.0, &receiver.1)
                        .sequence_item(),
                ),
                VecValueOp::Get | VecValueOp::GetBorrow => {
                    Some(IndirectCallCandidates::sequence(vec![self
                        .callable_candidates_for_expr(&receiver.0, &receiver.1)
                        .sequence_item()]))
                }
                _ => None,
            },
            _ => None,
        }
    }
    fn unerased_value_candidates(&self, expr: &Expr, span: &Span) -> IndirectCallCandidates {
        let key = SpanKey::in_module(span, self.current_module_idx);
        if let Some(candidates) =
            self.typed_value_candidates(&key, matches!(expr, Expr::Literal(_)))
        {
            return candidates;
        }

        if let Some(candidates) = self.vector_origins(expr, span, &key) {
            return candidates;
        }
        if let Some(declaration) = self.function_values.get(&key) {
            return IndirectCallCandidates::single(CallableCandidate::Declaration(*declaration));
        }
        match expr {
            Expr::ForkChild { .. } | Expr::ForkBlock { .. } => {
                IndirectCallCandidates::single(CallableCandidate::TaskProducer(key))
            }
            Expr::Await(value) => self
                .callable_candidates_for_expr(&value.0, &value.1)
                .task_results(),
            Expr::Tuple(values) => self.callable_sequence_candidates(values.iter()),
            Expr::Spawn { .. } | Expr::StructInit { .. } => {
                IndirectCallCandidates::single(CallableCandidate::Aggregate(key))
            }
            Expr::Lambda { .. } | Expr::SpawnLambdaActor { .. } => {
                IndirectCallCandidates::single(CallableCandidate::Closure(key))
            }
            Expr::GenBlock { .. } => {
                IndirectCallCandidates::single(CallableCandidate::GeneratorBlock(key))
            }
            Expr::Ident(_) if self.is_actor_self_receiver(expr) => self
                .effect_graph
                .current_body
                .clone()
                .map_or_else(IndirectCallCandidates::unknown, |body| {
                    IndirectCallCandidates::single(CallableCandidate::ActorSelf(body))
                }),
            Expr::Ident(_) => self.resolved_callable_candidate(span),
            Expr::FieldAccess { object, field } => self.callable_field_candidates(object, field),
            Expr::GenericApplySuffix { target, .. } => {
                self.callable_candidates_for_expr(&target.0, &target.1)
            }
            Expr::ContextVariant(context) if context.record.is_some() => {
                IndirectCallCandidates::single(CallableCandidate::Aggregate(key))
            }
            Expr::Call { args, .. }
                if matches!(
                    self.actor_delivery_calls.get(&key),
                    Some(crate::actor_delivery::ActorDeliveryCall::Policy { .. })
                ) =>
            {
                args.first()
                    .map_or_else(IndirectCallCandidates::unknown, |target| {
                        let (value, value_span) = target.expr();
                        self.callable_candidates_for_expr(value, value_span)
                    })
            }
            Expr::Call { args, .. } | Expr::MethodCall { args, .. }
                if self.is_construct_call(span)
                    || matches!(
                        self.selected_callable_target(span),
                        Some(CallTarget::RecordConstructor(_))
                    ) =>
            {
                self.callable_sequence_candidates(args.iter().map(CallArg::expr))
            }
            Expr::Call { .. } | Expr::MethodCall { .. } | Expr::Index { .. }
                if !matches!(expr, Expr::Index { .. })
                    || self.selected_callable_target(span).is_some() =>
            {
                IndirectCallCandidates::single(CallableCandidate::CallResult(key))
            }
            Expr::If { .. } | Expr::IfLet { .. } | Expr::Match { .. } => {
                self.branch_value_candidates(expr)
            }
            Expr::Block(block)
            | Expr::With { body: block, .. }
            | Expr::Scope { body: block }
            | Expr::ScopeDeadline { body: block, .. } => self.callable_candidates_for_block(block),
            Expr::UnsafeBlock(block) => self.callable_candidates_for_block(block),
            Expr::Coalesce { left, right }
            | Expr::OptionalChain {
                receiver: left,
                body: right,
            } => {
                let mut candidates = self.callable_candidates_for_expr(&left.0, &left.1);
                candidates.join(self.callable_candidates_for_expr(&right.0, &right.1));
                candidates
            }
            Expr::Cast { expr: value, .. }
            | Expr::PostfixTry(value)
            | Expr::Index { object: value, .. } => {
                self.callable_candidates_for_expr(&value.0, &value.1)
            }
            Expr::Clone(value) | Expr::ArrayRepeat { value, .. } => {
                self.callable_candidates_for_expr(&value.0, &value.1)
            }
            _ => IndirectCallCandidates::unknown(),
        }
    }

    fn branch_value_candidates(&self, expr: &Expr) -> IndirectCallCandidates {
        match expr {
            Expr::If {
                then_block,
                else_block: Some(else_block),
                ..
            } => {
                let mut candidates =
                    self.callable_candidates_for_expr(&then_block.0, &then_block.1);
                candidates.join(self.callable_candidates_for_expr(&else_block.0, &else_block.1));
                candidates
            }
            Expr::IfLet {
                body,
                else_body: Some(else_body),
                ..
            } => {
                let mut candidates = self.callable_candidates_for_block(body);
                candidates.join(self.callable_candidates_for_expr(&else_body.0, &else_body.1));
                candidates
            }
            Expr::Match { arms, .. } if !arms.is_empty() => {
                let mut arms = arms.iter();
                let first = arms.next().expect("nonempty match arms");
                let mut candidates =
                    self.callable_candidates_for_expr(&first.body.0, &first.body.1);
                for arm in arms {
                    candidates.join(self.callable_candidates_for_expr(&arm.body.0, &arm.body.1));
                }
                candidates
            }
            _ => IndirectCallCandidates::unknown(),
        }
    }

    fn field_access_member(
        &self,
        object: &Spanned<Expr>,
        field: &Spanned<Ident>,
    ) -> Option<FieldAccessMember> {
        let key = SpanKey::in_module(&field.1, self.current_module_idx);
        if let Some(Resolution::Field(owner, index)) = self.scopes.resolutions().get(&key) {
            return Some(FieldAccessMember::Named(*owner, *index));
        }
        // Method syntax for a callable field uses the same declaration
        // identity even when name resolution recorded a method site, and
        // tuple index access (`t.0`) projects a positional element.
        let ty = self
            .expr_types
            .get(&SpanKey::in_module(&object.1, self.current_module_idx))?;
        match self.normalize_for_use(ty) {
            crate::Ty::Named { head, .. } => {
                let owner = head.nominal()?;
                let definition = self.head_type_def(head)?;
                let index = definition
                    .field_order
                    .iter()
                    .position(|name| name == field.0.name.as_str())?;
                Some(FieldAccessMember::Named(owner, u32::try_from(index).ok()?))
            }
            crate::Ty::Tuple(elems) => {
                let index = field.0.name.as_str().parse::<usize>().ok()?;
                (index < elems.len()).then_some(FieldAccessMember::Tuple(index, elems.len()))
            }
            _ => None,
        }
    }

    pub(super) fn callable_field_candidates(
        &self,
        object: &Spanned<Expr>,
        field: &Spanned<Ident>,
    ) -> IndirectCallCandidates {
        match self.field_access_member(object, field) {
            Some(FieldAccessMember::Named(owner, index)) => self
                .callable_candidates_for_expr(&object.0, &object.1)
                .project(|receiver| CallableCandidate::Field {
                    receiver: Box::new(receiver),
                    owner,
                    index,
                }),
            Some(FieldAccessMember::Tuple(index, _)) => self
                .callable_candidates_for_expr(&object.0, &object.1)
                .project_member(None, index),
            None => self.resolved_callable_candidate(&field.1),
        }
    }

    fn callable_sequence_candidates<'a>(
        &self,
        values: impl Iterator<Item = &'a Spanned<Expr>>,
    ) -> IndirectCallCandidates {
        IndirectCallCandidates::sequence(
            values
                .map(|value| self.callable_candidates_for_expr(&value.0, &value.1))
                .collect(),
        )
    }

    pub(super) fn callable_candidates_for_block(
        &self,
        block: &hew_parser::ast::Block,
    ) -> IndirectCallCandidates {
        block.trailing_expr.as_ref().map_or_else(
            || IndirectCallCandidates {
                known: Vec::new(),
                may_be_unknown: false,
            },
            |value| self.callable_candidates_for_expr(&value.0, &value.1),
        )
    }

    /// Project through the checked cursor's vector field so both `iter()` and
    /// `into_iter()` retain the actual caller's element origins.
    pub(super) fn iteration_sources(
        &self,
        iterable: &Spanned<Expr>,
    ) -> Option<IndirectCallCandidates> {
        let key = SpanKey::in_module(&iterable.1, self.current_module_idx);
        let ty = self.normalize_for_use(self.expr_types.get(&key)?);
        let source = || self.callable_candidates_for_expr(&iterable.0, &iterable.1);
        match &ty {
            crate::Ty::Named {
                head: crate::TypeHead::Builtin(crate::BuiltinType::Vec),
                ..
            }
            | crate::Ty::Array(..)
                if Self::type_may_carry_value_candidates(&ty) =>
            {
                Some(source().sequence_item())
            }
            crate::Ty::Named { head, args }
                if *head == crate::KnownDecl::VecIter.head()
                    && args.iter().any(Self::type_may_carry_value_candidates) =>
            {
                let definition = self.head_type_def(*head)?;
                let index = definition.field_order.iter().position(|name| {
                    matches!(
                        definition.fields.get(name),
                        Some(crate::Ty::Named {
                            head: crate::TypeHead::Builtin(crate::BuiltinType::Vec),
                            ..
                        })
                    )
                })?;
                Some(
                    source()
                        .project_member(head.declaration(&self.defs), index)
                        .sequence_item(),
                )
            }
            _ => None,
        }
    }

    pub(super) fn record_binding_value_candidates(
        &mut self,
        name: Ident,
        value: Option<&Spanned<Expr>>,
    ) {
        let Some(binding) = self.env.lookup_ref(name) else {
            return;
        };
        let Some(value) = value else {
            return;
        };
        let candidates = self.callable_candidates_for_expr(&value.0, &value.1);
        let id = binding.id;
        self.env.set_value_candidates(id, candidates);
    }

    pub(super) fn record_assigned_value_candidates(
        &mut self,
        target: &Spanned<Expr>,
        value: &Spanned<Expr>,
    ) {
        let candidates = self.callable_candidates_for_expr(&value.0, &value.1);
        self.replace_place_value_candidates(target, candidates);
    }

    fn current_place_value_candidates(&self, place: &Spanned<Expr>) -> IndirectCallCandidates {
        let key = SpanKey::in_module(&place.1, self.current_module_idx);
        if let Some(Resolution::Local(binding)) = self.scopes.resolutions().get(&key) {
            return self
                .env
                .value_candidates(*binding)
                .cloned()
                .unwrap_or_else(IndirectCallCandidates::unknown);
        }
        if let Expr::FieldAccess { object, field } = &place.0 {
            match self.field_access_member(object, field) {
                Some(FieldAccessMember::Named(owner, index)) => {
                    return self
                        .current_place_value_candidates(object)
                        .project(|receiver| CallableCandidate::Field {
                            receiver: Box::new(receiver),
                            owner,
                            index,
                        });
                }
                Some(FieldAccessMember::Tuple(index, _)) => {
                    return self
                        .current_place_value_candidates(object)
                        .project_member(None, index);
                }
                None => {}
            }
        }
        self.callable_candidates_for_expr(&place.0, &place.1)
    }

    pub(super) fn replace_place_value_candidates(
        &mut self,
        target: &Spanned<Expr>,
        candidates: IndirectCallCandidates,
    ) {
        let key = SpanKey::in_module(&target.1, self.current_module_idx);
        match &target.0 {
            Expr::Ident(_) => {
                if let Some(Resolution::Local(binding)) = self.scopes.resolutions().get(&key) {
                    self.env.set_value_candidates(*binding, candidates);
                }
            }
            Expr::FieldAccess { object, field } => match self.field_access_member(object, field) {
                Some(FieldAccessMember::Named(owner, selected)) => {
                    let object_key = SpanKey::in_module(&object.1, self.current_module_idx);
                    let Some(ty) = self.expr_types.get(&object_key) else {
                        return;
                    };
                    let Some(definition) = self.ty_type_def(&self.subst.resolve(ty)) else {
                        return;
                    };
                    let count = definition.field_order.len();
                    let base = self.current_place_value_candidates(object);
                    let fields = (0..count)
                        .map(|index| {
                            let index = u32::try_from(index).expect("checked field index");
                            CallableFieldFlow {
                                owner,
                                index,
                                candidates: if index == selected {
                                    candidates.clone()
                                } else {
                                    base.project(|receiver| CallableCandidate::Field {
                                        receiver: Box::new(receiver),
                                        owner,
                                        index,
                                    })
                                },
                            }
                        })
                        .collect();
                    self.aggregate_field_candidates.insert(key.clone(), fields);
                    self.replace_place_value_candidates(
                        object,
                        IndirectCallCandidates::single(CallableCandidate::Aggregate(key)),
                    );
                }
                Some(FieldAccessMember::Tuple(selected, count)) => {
                    let base = self.current_place_value_candidates(object);
                    let elements = (0..count)
                        .map(|index| {
                            if index == selected {
                                candidates.clone()
                            } else {
                                base.project_member(None, index)
                            }
                        })
                        .collect();
                    self.replace_place_value_candidates(
                        object,
                        IndirectCallCandidates::sequence(elements),
                    );
                }
                None => {}
            },
            Expr::Index { object, .. } => {
                let mut base = self.current_place_value_candidates(object);
                base.join(IndirectCallCandidates::sequence(vec![candidates]));
                self.replace_place_value_candidates(object, base);
            }
            _ => {}
        }
    }

    pub(super) fn record_indirect_call_candidates(&mut self, span: &Span, callee: &Spanned<Expr>) {
        let candidates = self.callable_candidates_for_expr(&callee.0, &callee.1);
        let key = SpanKey::in_module(span, self.current_module_idx);
        if self.deferred_body.is_some()
            && matches!(self.callee_value_type(callee).as_ref().map(crate::Ty::callable_body), Some(crate::Ty::Function { capabilities, .. }) if capabilities.wait == crate::CallableWait::Parameter)
        {
            self.constrain_formals(&candidates, &key);
        }
        if self.deferred_body.is_some() {
            for candidate in &candidates.known {
                if let CallableCandidate::Closure(site) = candidate {
                    self.effect_graph
                        .constrained_closures
                        .insert(super::effects::EffectBody::Closure(site.clone()));
                }
            }
        }
        self.indirect_call_candidates.insert(key, candidates);
    }

    /// Implicit failure edges without replayed defers retain an opaque output.
    pub(super) fn record_receiver_output(&mut self, opaque_defers: bool) {
        let Some(body) = self.effect_graph.current_body.clone() else {
            return;
        };
        let Some(receiver) = self
            .var_self_receiver
            .as_ref()
            .and_then(|name| self.env.lookup_ref(Ident::new(name.as_str())))
        else {
            return;
        };
        let mut candidates = receiver.value_candidates.clone();
        candidates.may_be_unknown |= opaque_defers;
        self.callable_receiver_outputs
            .entry(body)
            .and_modify(|output| output.join(candidates.clone()))
            .or_insert(candidates);
    }

    /// Parameters retain their own symbolic origin until a selected call
    /// supplies an actual value. This remains precise through helper-to-helper
    /// forwarding without globally merging unrelated callers.
    pub(super) fn record_callable_formal_candidate(&mut self, name: Ident) {
        let Some(binding) = self.env.lookup_ref(name) else {
            return;
        };
        let id = binding.id;
        self.env.set_value_candidates(
            id,
            IndirectCallCandidates::single(CallableCandidate::Formal(id)),
        );
    }

    pub(super) fn record_declared_callable_formals(
        &mut self,
        declaration: crate::DefId,
        params: &[Param],
    ) {
        let formals = params
            .iter()
            .map(|param| {
                let key = SpanKey::in_module(&param.name_span, self.current_module_idx);
                match self.scopes.resolutions().get(&key) {
                    Some(Resolution::Local(id)) => Some(*id),
                    _ => None,
                }
            })
            .collect::<Option<Vec<_>>>();
        if let Some(formals) = formals {
            self.callable_formals.insert(
                super::effects::EffectBody::Declaration(declaration),
                formals,
            );
        }
    }

    fn callable_target_declaration(target: &CallTarget) -> Option<crate::DefId> {
        match target {
            CallTarget::User(id) | CallTarget::ImplMethod(id) => Some(*id),
            CallTarget::Extern { declaration, .. } => Some(*declaration),
            _ => None,
        }
    }

    pub(super) fn selected_callable_target(&self, span: &Span) -> Option<&CallTarget> {
        let key = SpanKey::in_module(span, self.current_module_idx);
        self.selected_callable_target_at(&key)
    }

    fn selected_callable_target_at(&self, key: &SpanKey) -> Option<&CallTarget> {
        self.method_call_rewrites
            .get(key)
            .and_then(|rewrite| match rewrite {
                MethodCallRewrite::RewriteToFunction { target, .. }
                | MethodCallRewrite::RewriteModuleQualifiedToFunction { target, .. }
                | MethodCallRewrite::StaticTraitDispatch { target, .. }
                | MethodCallRewrite::BinderStaticCall(super::types::BinderTraitCall {
                    target,
                    ..
                }) => Some(target),
                _ => None,
            })
            .or_else(|| self.direct_call_targets.get(key))
            .or_else(|| {
                self.dyn_trait_method_calls
                    .get(key)
                    .map(|call| &call.target)
            })
            .or_else(|| self.resolved_calls.get(key).map(|call| &call.target))
    }

    fn selected_callable_declaration(&self, span: &Span) -> Option<crate::DefId> {
        self.selected_callable_declaration_at(&SpanKey::in_module(span, self.current_module_idx))
    }

    pub(super) fn selected_callable_declaration_at(&self, key: &SpanKey) -> Option<crate::DefId> {
        self.selected_callable_target_at(key)
            .and_then(Self::callable_target_declaration)
            .or_else(|| {
                self.actor_method_dispatch
                    .get(key)
                    .map(super::ActorMethodKind::method)
            })
    }

    /// A provider invocation has no value inputs, but its result participates
    /// in the same callable-return and task-lifetime graph as a written call.
    pub(super) fn record_default_call_sources(&mut self, span: &Span, declaration: crate::DefId) {
        self.pending_callable_arguments.insert(
            SpanKey::in_module(span, self.current_module_idx),
            PendingCallableArguments {
                callee: PendingCallableTarget::Declaration(declaration),
                receiver: None,
                arguments: Vec::new(),
            },
        );
    }

    fn call_argument_value_sources(
        &self,
        args: &[CallArg],
        site: &SpanKey,
    ) -> Vec<CallableDispatchActual> {
        let slots = self.call_argument_slots.get(site);
        let mut actuals: Vec<_> = args
            .iter()
            .enumerate()
            .map(|(index, argument)| {
                let (value, span) = argument.expr();
                CallableDispatchActual {
                    slot: slots.map_or(index, |slots| slots[index]),
                    candidates: self.callable_candidates_for_expr(value, span),
                }
            })
            .collect();
        for default in self.call_default_arguments.get(site).into_iter().flatten() {
            actuals.push(CallableDispatchActual {
                slot: default.slot,
                candidates: IndirectCallCandidates::single(CallableCandidate::CallResult(
                    SpanKey::in_module(&default.span, site.module_idx),
                )),
            });
        }
        actuals.sort_by_key(|actual| actual.slot);
        actuals
    }

    fn vector_method(&self, key: &SpanKey) -> Option<crate::VecMethod> {
        match self.resolved_calls.get(key)?.method_target.family {
            crate::MethodTargetFamily::Vec(method) => Some(method),
            _ => None,
        }
    }

    /// A runtime vector operation has no source body for `CallWriteback` to
    /// resolve. Retain every possible element across writes and removals so
    /// subsequent reads and iterations observe the union, even on a loop back
    /// edge.
    fn record_vector_write(
        &mut self,
        key: &SpanKey,
        receiver: &Spanned<Expr>,
        args: &[CallableDispatchActual],
    ) {
        use crate::VecValueOp;
        let Some(operation) = self.vector_runtime_op(receiver, key) else {
            return;
        };
        let mut candidates = self.callable_candidates_for_expr(&receiver.0, &receiver.1);
        match (operation, args) {
            (VecValueOp::Pop | VecValueOp::Remove | VecValueOp::Swap, _) => {}
            (VecValueOp::Push, [item]) | (VecValueOp::Set, [_, item]) => {
                candidates.join(IndirectCallCandidates::sequence(vec![item
                    .candidates
                    .clone()]));
            }
            (VecValueOp::Append, [other]) => candidates.join(other.candidates.clone()),
            (VecValueOp::Clear, _) => candidates = IndirectCallCandidates::sequence(Vec::new()),
            _ => return,
        }
        self.replace_place_value_candidates(receiver, candidates);
    }

    fn record_callback_sites(&mut self, key: &SpanKey, args: &[CallArg]) {
        let slots = self.call_argument_slots.get(key);
        for (index, arg) in args.iter().enumerate() {
            let (_, span) = arg.expr();
            let supplied = SpanKey::in_module(span, self.current_module_idx);
            if self
                .expr_types
                .get(&supplied)
                .is_some_and(|ty| ty.callable_signature().is_some())
            {
                self.effect_graph.argument_sites.insert(
                    (key.clone(), slots.map_or(index, |slots| slots[index])),
                    supplied,
                );
            }
        }
    }

    /// Capture supplied and defaulted actuals after checking selected this
    /// call's exact declaration. Formal IDs may be registered later; the
    /// completed table joins them at the output boundary.
    pub(super) fn record_call_argument_sources(&mut self, expr: &Expr, span: &Span) {
        let indexed_argument;
        let (receiver, args): (Option<&Spanned<Expr>>, &[CallArg]) = match expr {
            Expr::Call { args, .. } => (None, args),
            Expr::MethodCall { receiver, args, .. } => (Some(receiver), args),
            Expr::Index { object, index } => {
                indexed_argument = CallArg::Positional((**index).clone());
                (Some(object), std::slice::from_ref(&indexed_argument))
            }
            _ => return,
        };
        let key = SpanKey::in_module(span, self.current_module_idx);
        // `T.make(n)` names its binder, not a receiver value.
        let receiver = receiver.filter(|_| {
            !matches!(
                self.method_call_rewrites.get(&key),
                Some(MethodCallRewrite::BinderStaticCall(_))
            )
        });
        let arguments = self.call_argument_value_sources(args, &key);
        self.record_callback_sites(&key, args);
        if let Some(receiver) = receiver {
            self.record_vector_write(&key, receiver, &arguments);
        }
        let generator = matches!(
            self.method_call_rewrites.get(&key),
            Some(MethodCallRewrite::GeneratorNext { .. })
        );
        if generator
            || matches!(
                self.method_call_rewrites.get(&key),
                Some(MethodCallRewrite::RecordFnFieldCall { .. })
            )
            || matches!(
                self.selected_callable_target(span),
                Some(
                    CallTarget::StaticTraitMethod { .. }
                        | CallTarget::DynamicVtable { .. }
                        | CallTarget::IndirectFunctionValue
                )
            )
        {
            let receiver = receiver.filter(|_| {
                generator
                    || matches!(
                        self.selected_callable_target(span),
                        Some(
                            CallTarget::StaticTraitMethod { .. } | CallTarget::DynamicVtable { .. }
                        )
                    )
            });
            let receiver_offset = usize::from(receiver.is_some());
            let mut actuals = Vec::with_capacity(args.len() + receiver_offset);
            if let Some(receiver) = receiver {
                actuals.push(CallableDispatchActual {
                    slot: 0,
                    candidates: self.callable_candidates_for_expr(&receiver.0, &receiver.1),
                });
            }
            actuals.extend(arguments.iter().map(|argument| CallableDispatchActual {
                slot: argument.slot + receiver_offset,
                candidates: argument.candidates.clone(),
            }));
            self.generic_trait_call_arguments
                .insert(key.clone(), actuals);
            if generator
                || matches!(
                    self.selected_callable_target(span),
                    Some(CallTarget::StaticTraitMethod { .. } | CallTarget::DynamicVtable { .. })
                )
            {
                return;
            }
        }
        let callee = if let Some(declaration) = self.selected_callable_declaration(span) {
            PendingCallableTarget::Declaration(declaration)
        } else if let Expr::Call { function, .. } = expr {
            PendingCallableTarget::Indirect(
                self.callable_candidates_for_expr(&function.0, &function.1),
            )
        } else {
            return;
        };
        let receiver = receiver.map(|value| self.callable_candidates_for_expr(&value.0, &value.1));
        let arguments = arguments
            .into_iter()
            .map(|argument| argument.candidates)
            .collect();
        self.pending_callable_arguments.insert(
            key,
            PendingCallableArguments {
                callee,
                receiver,
                arguments,
            },
        );
    }

    /// The initializer's written labels already carry checker-selected field
    /// identities. Preserve their value origins under the constructor site.
    pub(super) fn record_aggregate_field_sources(&mut self, expr: &Expr, span: &Span) {
        let (fields, field_labels) = match expr {
            Expr::StructInit {
                fields,
                field_labels,
                ..
            } => (fields, field_labels),
            Expr::Spawn {
                args, arg_labels, ..
            } => (args, arg_labels),
            Expr::ContextVariant(context) => {
                let Some(record) = context.record.as_ref() else {
                    return;
                };
                (&record.fields, &record.field_labels)
            }
            _ => return,
        };
        let mut writes = Vec::new();
        for ((_, value), label) in fields.iter().zip(field_labels) {
            let key = SpanKey::in_module(&label.span, self.current_module_idx);
            let field = if label.shorthand {
                self.scopes.shorthand_label(&key)
            } else {
                match self.scopes.resolutions().get(&key) {
                    Some(Resolution::Field(owner, index)) => Some((*owner, *index)),
                    _ => None,
                }
            };
            let Some((owner, index)) = field else {
                continue;
            };
            writes.push(CallableFieldFlow {
                owner,
                index,
                candidates: self.callable_candidates_for_expr(&value.0, &value.1),
            });
        }
        self.aggregate_field_candidates
            .insert(SpanKey::in_module(span, self.current_module_idx), writes);
    }

    /// Return expressions are interpreted under the caller's actual-to-formal
    /// environment. Keep their symbolic origin rather than joining callers.
    pub(super) fn record_callable_body_return(
        &mut self,
        declaration: crate::DefId,
        body: &hew_parser::ast::Block,
    ) {
        let Some(tail) = &body.trailing_expr else {
            return;
        };
        let candidates = self.callable_candidates_for_expr(&tail.0, &tail.1);
        self.callable_return_candidates
            .entry(super::effects::EffectBody::Declaration(declaration))
            .and_modify(|existing| existing.join(candidates.clone()))
            .or_insert(candidates);
    }

    pub(super) fn finish_callable_argument_flows(
        &self,
    ) -> rustc_hash::FxHashMap<SpanKey, Vec<CallableArgumentFlow>> {
        let mut flows = rustc_hash::FxHashMap::default();
        for (site, pending) in &self.pending_callable_arguments {
            let PendingCallableTarget::Declaration(callee) = pending.callee else {
                continue;
            };
            let Some(formals) = self
                .callable_formals
                .get(&super::effects::EffectBody::Declaration(callee))
            else {
                continue;
            };
            let receiver_offset = usize::from(
                pending.receiver.is_some() && formals.len() == pending.arguments.len() + 1,
            );
            if formals.len() != pending.arguments.len() + receiver_offset {
                continue;
            }
            let mut actuals = Vec::with_capacity(formals.len());
            if receiver_offset == 1 {
                actuals.push(CallableArgumentFlow {
                    callee,
                    formal: formals[0],
                    candidates: pending
                        .receiver
                        .as_ref()
                        .expect("receiver offset requires a receiver")
                        .clone(),
                });
            }
            for (index, candidates) in pending.arguments.iter().enumerate() {
                let slot = index + receiver_offset;
                let Some(formal) = formals.get(slot) else {
                    actuals.clear();
                    break;
                };
                actuals.push(CallableArgumentFlow {
                    callee,
                    formal: *formal,
                    candidates: candidates.clone(),
                });
            }
            if !actuals.is_empty() {
                flows.insert(site.clone(), actuals);
            }
        }
        flows
    }
}
