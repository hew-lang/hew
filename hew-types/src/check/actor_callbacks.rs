//! Actor methods called through synchronous callbacks use the fields the method
//! reads as ordinary captured values. No state pointer leaves the actor body.

use super::effects::{EffectBody, SuspensionEffect, SuspensionEffects};
use super::{
    scope, walk_block, ActorDecl, BTreeMap, CallTarget, Checker, ClosureEscapeRule, Expr, HashMap,
    HashSet, Ident, NodeVisitor, Span, SpanKey,
};
use crate::error::ActorMethodRefusal;
use crate::DefId;
use std::collections::BTreeSet;

#[derive(Clone, Debug, Default)]
struct MethodState {
    fields: BTreeSet<u32>,
    calls: BTreeSet<DefId>,
    writes: bool,
}

#[derive(Clone, Debug)]
struct CallbackCall {
    method: DefId,
    body: EffectBody,
    inputs: Vec<u32>,
    missing_snapshot: Option<String>,
    module: Option<String>,
}

#[derive(Clone, Debug, Default)]
pub(super) struct ActorCallbacks {
    methods: HashMap<DefId, MethodState>,
    pub(super) inferred_inputs: BTreeMap<SpanKey, Vec<u32>>,
    pending: BTreeMap<SpanKey, CallbackCall>,
    // A call with a temporarily moved-out field. Check its transitive inputs
    // once all sibling methods have been visited, including recursive groups.
    state_holes: Vec<(DefId, u32, crate::TypeError)>,
    /// Deferred execution regions, including the source of prepared calls.
    detached: Vec<(SpanKey, ActorMethodRefusal)>,
    writes: HashSet<SpanKey>,
    pub(super) suspensions: HashSet<SpanKey>,
    pub(super) loops: Vec<SpanKey>,
    /// Bodies that run at scope exit, after the statements that follow them.
    pub(super) deferred: Vec<SpanKey>,
}

struct MethodInputs<'a> {
    checker: &'a Checker,
    actor: DefId,
    state: MethodState,
}

impl NodeVisitor for MethodInputs<'_> {
    fn visit_expr(&mut self, _: &Expr, span: &Span) {
        let key = SpanKey::in_module(span, self.checker.current_module_idx);
        if let Some(scope::Resolution::Field(owner, index)) =
            self.checker.scopes.resolutions().get(&key)
        {
            if owner.declaration() == self.actor {
                self.state.fields.insert(*index);
            }
        }
        // A mailbox change needs the actor's turn and cannot run on a
        // callback's snapshot. A nested lambda actor has its own mailbox.
        if matches!(
            self.checker.actor_delivery_calls.get(&key),
            Some(crate::actor_delivery::ActorDeliveryCall::MailboxSetBound { .. })
        ) && matches!(
            self.checker.effect_graph.expression_owners.get(&key),
            Some(EffectBody::Declaration(_))
        ) {
            self.state.writes = true;
        }
        if let Some(CallTarget::User(method)) = self.checker.call_target(&key) {
            if self.checker.actor_method_owner(*method) == Some(self.actor) {
                self.state.calls.insert(*method);
            }
        }
    }
}

fn contains(outer: &Span, inner: &Span) -> bool {
    outer.start <= inner.start && inner.end <= outer.end
}

impl Checker {
    pub(super) fn has_pending_actor_callbacks(&self) -> bool {
        !self.actor_callbacks.pending.is_empty()
    }

    pub(super) fn check_private_actor_methods(&mut self, actor: &ActorDecl, identity: &str) {
        for method in &actor.methods {
            if method.attributes.iter().any(|a| a.name == "on") {
                continue;
            }
            self.env.push_scope();
            self.bind_actor_fields(&actor.fields);
            let qualified = format!("{identity}::{}", method.name);
            self.check_function_as(method, &qualified);
            self.reject_unplugged_actor_state_fields(
                &actor.fields,
                Some(method.name.name.as_str()),
            );
            if let Some(declaration) = self.enclosing_actor_method(method.name) {
                let owner = self
                    .defs
                    .owner(declaration)
                    .expect("actor method has an owner");
                let mut inputs = MethodInputs {
                    checker: self,
                    actor: owner,
                    state: MethodState::default(),
                };
                walk_block(&method.body, &mut inputs);
                let mut state = inputs.state;
                state.writes |= self.env.visible_bindings().any(|binding| {
                    self.actor_field_binding_ids.contains_key(&binding.id)
                        && (binding.mutation != crate::env::MutationState::Unwritten
                            || binding.consumed_at.is_some())
                });
                self.actor_callbacks.methods.insert(declaration, state);
            }
            self.env.pop_scope();
        }
        // Close the field inputs and writes over sibling calls, including
        // cycles. Both sets grow monotonically and are bounded by this actor.
        loop {
            let mut changed = false;
            for method in &actor.methods {
                let Some(id) = self.enclosing_actor_method(method.name) else {
                    continue;
                };
                let Some(state) = self.actor_callbacks.methods.get(&id) else {
                    continue;
                };
                let mut fields = state.fields.clone();
                let mut writes = state.writes;
                for child in &state.calls {
                    if let Some(callee) = self.actor_callbacks.methods.get(child) {
                        fields.extend(callee.fields.iter().copied());
                        writes |= callee.writes;
                    }
                }
                if fields != state.fields || writes != state.writes {
                    let state = self.actor_callbacks.methods.get_mut(&id).unwrap();
                    state.fields = fields;
                    state.writes = writes;
                    changed = true;
                }
            }
            if !changed {
                break;
            }
        }
    }

    pub(super) fn check_direct_actor_state_inputs(&mut self, method: DefId, site: &Span) {
        // A deferred call reads the fields as the exit that runs it leaves them.
        let fields: Vec<_> = self
            .env
            .visible_bindings()
            .filter(|binding| self.actor_field_binding_ids.contains_key(&binding.id))
            .map(|binding| binding.id)
            .collect();
        for field in fields {
            self.env
                .note_use_by_id(field, &[], site, crate::env::PlaceUse::ActorInput(method));
        }
        for hole in self.actor_state_holes() {
            self.push_actor_input_hole(method, hole.field, &hole.place, hole.moved_at, site);
        }
    }

    /// Report a deferred call of `method` at `site` that reads the state
    /// field bound by `binding` while `moved_path` of it is out.
    pub(super) fn report_actor_input_hole(
        &mut self,
        method: DefId,
        binding: crate::env::TypeBindingId,
        moved_path: &[String],
        moved_at: Span,
        site: &Span,
    ) {
        let Some(&(owner, field)) = self.actor_field_binding_ids.get(&binding) else {
            return;
        };
        let current = self
            .current_actor_type
            .as_ref()
            .and_then(|ty| ty.head()?.nominal());
        if current != Some(owner) {
            return;
        }
        let Some(info) = self.current_actor_fields.get(field as usize) else {
            return;
        };
        let place = std::iter::once(info.name.as_str())
            .chain(moved_path.iter().map(String::as_str))
            .collect::<Vec<_>>()
            .join(".");
        self.push_actor_input_hole(method, field, &place, moved_at, site);
    }

    /// Record one refused read of a state field by an actor method call,
    /// reported once the callee's inputs are known.
    fn push_actor_input_hole(
        &mut self,
        method: DefId,
        field: u32,
        place: &str,
        moved_at: Span,
        site: &Span,
    ) {
        if self
            .actor_callbacks
            .state_holes
            .iter()
            .any(|(m, f, error)| *m == method && *f == field && error.span == *site)
        {
            return;
        }
        let leaf = self.defs.name(method);
        let mut error = crate::TypeError::new(
            crate::error::TypeErrorKind::UseAfterConsume,
            site.clone(),
            format!("actor method `{leaf}` accesses field `{place}` after it was consumed"),
        );
        error.source_module = self.current_diagnostic_source_module();
        self.actor_callbacks.state_holes.push((
            method,
            field,
            error
                .with_note(moved_at, "field consumed here")
                .with_suggestion(format!("re-initialize `{place}` before calling `{leaf}`")),
        ));
    }

    pub(super) fn check_callback_method_call(&mut self, method: DefId, span: &Span) {
        let Some(body) = self.effect_graph.current_body.clone() else {
            return;
        };
        let site = SpanKey::in_module(span, self.current_module_idx);
        let inputs = self
            .actor_callbacks
            .inferred_inputs
            .get(&site)
            .cloned()
            .unwrap_or_else(|| {
                self.actor_callbacks
                    .methods
                    .get(&method)
                    .filter(|m| !m.writes)
                    .map_or_else(Vec::new, |m| m.fields.iter().copied().collect())
            });
        self.actor_callbacks.pending.insert(
            site,
            CallbackCall {
                method,
                body,
                inputs: inputs.clone(),
                missing_snapshot: None,
                module: self.current_diagnostic_source_module(),
            },
        );
        // Explicit and implicit field reads share acquisition, move and
        // closure-capability checks.
        let owner = self.defs.owner(method);
        for index in inputs {
            let field = self.env.visible_bindings().find_map(|binding| {
                let (actor, slot) = self.actor_field_binding_ids.get(&binding.id)?;
                if Some(actor.declaration()) == owner && *slot == index {
                    self.env
                        .binding_name_by_id(binding.id)
                        .map(|(name, _)| (*name, binding.id))
                } else {
                    None
                }
            });
            if let Some((name, id)) = field {
                self.read_lexical_binding(name, Some((id, method)), span);
            }
        }
    }

    pub(super) fn missing_callback_snapshot(&mut self, site: &Span, field: &str) {
        if let Some(call) = self
            .actor_callbacks
            .pending
            .get_mut(&SpanKey::in_module(site, self.current_module_idx))
        {
            call.missing_snapshot
                .get_or_insert_with(|| field.to_owned());
        }
    }

    /// A callback inside a private method can refer to methods checked later
    /// (including recursive siblings). Once their exact field inputs are
    /// known, repeat capture checking only when the provisional choice differs.
    pub(super) fn revised_actor_callback_inputs(&self) -> Option<BTreeMap<SpanKey, Vec<u32>>> {
        let mut revised = self.actor_callbacks.inferred_inputs.clone();
        let mut changed = false;
        for (site, call) in &self.actor_callbacks.pending {
            let fields: Vec<_> = self
                .actor_callbacks
                .methods
                .get(&call.method)
                .filter(|m| !m.writes)
                .into_iter()
                .flat_map(|m| m.fields.iter().copied())
                .collect();
            if fields != call.inputs {
                changed = true;
                revised.insert(site.clone(), fields);
            }
        }
        changed.then_some(revised)
    }

    fn actor_callback_refusal(
        &self,
        site: &SpanKey,
        call: &CallbackCall,
        effects: &SuspensionEffects,
    ) -> Option<ActorMethodRefusal> {
        let detached = self
            .actor_callbacks
            .detached
            .iter()
            .filter(|(region, _)| {
                region.module_idx == site.module_idx
                    && region.start <= site.start
                    && site.end <= region.end
            })
            .min_by_key(|(region, _)| region.end - region.start);
        if let Some((_, reason)) = detached {
            return Some(reason.clone());
        }
        let EffectBody::Closure(closure) = &call.body else {
            return Some(ActorMethodRefusal::Generator);
        };
        let Some(fact) = self.closure_escape_facts.get(closure) else {
            return Some(ActorMethodRefusal::Escapes);
        };
        let ClosureEscapeRule::BoundedByCall { start, end } = fact.rule else {
            return Some(match fact.rule {
                ClosureEscapeRule::Returned | ClosureEscapeRule::EscapesViaBlockValue => {
                    ActorMethodRefusal::Returned
                }
                ClosureEscapeRule::InsideForkBlock => ActorMethodRefusal::Fork,
                ClosureEscapeRule::DirectCallOnly | ClosureEscapeRule::NoUsesInScope => {
                    ActorMethodRefusal::Stored
                }
                ClosureEscapeRule::Sent => ActorMethodRefusal::Sent,
                ClosureEscapeRule::StoredOrSent => ActorMethodRefusal::Stored,
                _ => ActorMethodRefusal::Escapes,
            });
        };
        if self
            .actor_callbacks
            .methods
            .get(&call.method)
            .is_none_or(|m| m.writes)
        {
            return Some(ActorMethodRefusal::MethodWrites);
        }
        if effects.bodies.get(&EffectBody::Declaration(call.method))
            != Some(&SuspensionEffect::Never)
        {
            return Some(ActorMethodRefusal::MethodSuspends);
        }
        if let Some(refusal) = self.callback_interval_refusal(closure, start..end, effects) {
            return Some(refusal);
        }
        for (enclosing, fact) in &self.closure_escape_facts {
            if enclosing == closure
                || enclosing.module_idx != closure.module_idx
                || !contains(
                    &(enclosing.start..enclosing.end),
                    &(closure.start..closure.end),
                )
            {
                continue;
            }
            let ClosureEscapeRule::BoundedByCall { start, end } = fact.rule else {
                return Some(ActorMethodRefusal::EnclosingEscape);
            };
            if let Some(refusal) = self.callback_interval_refusal(enclosing, start..end, effects) {
                return Some(refusal);
            }
        }
        call.missing_snapshot
            .as_ref()
            .map(|field| ActorMethodRefusal::SnapshotUnavailable {
                field: field.clone(),
            })
    }

    fn callback_interval_refusal(
        &self,
        closure: &SpanKey,
        boundary: Span,
        effects: &SuspensionEffects,
    ) -> Option<ActorMethodRefusal> {
        let endpoint = SpanKey::in_module(&boundary, closure.module_idx);
        if let Some((_, reason)) = self.actor_callbacks.detached.iter().find(|(region, _)| {
            region.module_idx == closure.module_idx
                && contains(&(region.start..region.end), &boundary)
        }) {
            return Some(reason.clone());
        }
        if boundary.start >= closure.end
            && self.closure_escape_facts.keys().any(|body| {
                body.module_idx == closure.module_idx
                    && contains(&(body.start..body.end), &boundary)
                    && !contains(&(body.start..body.end), &(closure.start..closure.end))
            })
        {
            return Some(ActorMethodRefusal::EnclosingEscape);
        }
        if self.actor_callbacks.deferred.iter().any(|body| {
            body.module_idx == closure.module_idx
                && body.start >= closure.end
                && contains(&(body.start..body.end), &boundary)
        }) {
            return Some(ActorMethodRefusal::DeferredIterator);
        }
        // Check the call itself and the arguments or statements evaluated
        // between capturing the fields and completing the callback.
        // With an iterator created outside a loop, a later statement can
        // run on an earlier iteration before this consumption site.
        let end = self
            .actor_callbacks
            .loops
            .iter()
            .filter(|region| {
                region.module_idx == closure.module_idx
                    && region.start >= closure.end
                    && contains(&(region.start..region.end), &boundary)
            })
            .fold(boundary.end, |end, region| end.max(region.end));
        let intervenes = |key: &SpanKey| {
            key.module_idx == closure.module_idx
                && key.end <= end
                // A parent assignment or call takes effect after evaluating
                // its RHS or argument. A loop may visit it again next time.
                && !(end == boundary.end && key.start < boundary.start && boundary.end <= key.end)
                && (key.end > closure.end
                    || key == &endpoint
                    || (key.end == closure.end && key.start < closure.start))
        };
        let changed_by_call = effects
            .call_owners
            .keys()
            .filter(|key| intervenes(key))
            .any(|key| {
                matches!(self.call_target(key), Some(CallTarget::User(id))
                if self.actor_callbacks.methods.get(id).is_some_and(|state| state.writes))
            });
        if changed_by_call || self.actor_callbacks.writes.iter().any(intervenes) {
            return Some(ActorMethodRefusal::StateChanged);
        }
        if effects.bodies.get(&EffectBody::Closure(closure.clone()))
            != Some(&SuspensionEffect::Never)
        {
            return Some(ActorMethodRefusal::CallbackSuspends);
        }
        if self.actor_callbacks.suspensions.iter().any(intervenes)
            || effects
                .calls
                .iter()
                .any(|(key, effect)| intervenes(key) && *effect == SuspensionEffect::MaySuspend)
        {
            return Some(ActorMethodRefusal::CallSuspends);
        }
        if self
            .closure_capture_facts
            .get(closure)
            .is_none_or(|captures| {
                captures.iter().any(|f| {
                    self.actor_field_binding_ids.contains_key(&f.binding_id)
                        && f.access == crate::ClosureCaptureAccess::Var
                })
            })
        {
            return Some(ActorMethodRefusal::CallbackWrites);
        }
        None
    }

    pub(super) fn finish_actor_callbacks(&mut self, effects: &mut SuspensionEffects) {
        for (method, field, error) in self.actor_callbacks.state_holes.drain(..) {
            if self
                .actor_callbacks
                .methods
                .get(&method)
                .is_some_and(|state| state.fields.contains(&field))
            {
                self.errors.push(error);
            }
        }
        let mut needed = Vec::new();
        for (site, call) in std::mem::take(&mut self.actor_callbacks.pending) {
            let Some(owner) = self.actor_method_owner(call.method) else {
                continue;
            };
            let span = site.start..site.end;
            let reason = self.actor_callback_refusal(&site, &call, effects);
            if let Some(reason) = reason {
                let previous = std::mem::replace(&mut self.current_module, call.module);
                self.report_actor_method_outside(call.method, owner, &span, reason);
                self.current_module = previous;
            } else {
                needed.push(call.method);
            }
        }
        while let Some(method) = needed.pop() {
            if effects.actor_method_inputs.contains_key(&method) {
                continue;
            }
            if let Some(state) = self.actor_callbacks.methods.get(&method) {
                effects.actor_method_inputs.insert(
                    method,
                    super::effects::ActorMethodFields::Snapshot(
                        state.fields.iter().copied().collect(),
                    ),
                );
                needed.extend(state.calls.iter().copied());
            }
        }
        for (method, state) in &self.actor_callbacks.methods {
            effects
                .actor_method_inputs
                .entry(*method)
                .or_insert_with(|| {
                    super::effects::ActorMethodFields::Borrow(
                        state.fields.iter().copied().collect(),
                    )
                });
        }
    }
}

impl Checker {
    pub(super) fn mark_binding_written(&mut self, root: Ident, span: &Span) {
        self.env.mark_written(root);
        if self
            .env
            .lookup_ref(root)
            .is_some_and(|binding| self.actor_field_binding_ids.contains_key(&binding.id))
        {
            self.actor_callbacks
                .writes
                .insert(SpanKey::in_module(span, self.current_module_idx));
        }
    }

    pub(super) fn record_generator_callback(&mut self, span: &Span) {
        self.actor_callbacks.detached.push((
            SpanKey::in_module(span, self.current_module_idx),
            ActorMethodRefusal::Generator,
        ));
    }

    pub(super) fn record_callback_detached_regions(&mut self, expr: &Expr, span: &Span) {
        if self.actor_callbacks.pending.is_empty() {
            return;
        }
        if matches!(
            expr,
            Expr::Await(_)
                | Expr::Race(_)
                | Expr::Select { .. }
                | Expr::ForkBlock { .. }
                | Expr::ForkChild { .. }
                | Expr::ScopeDeadline { .. }
                | Expr::Yield(_)
        ) {
            self.actor_callbacks
                .suspensions
                .insert(SpanKey::in_module(span, self.current_module_idx));
        }
        let mut record = |span: &Span, reason| {
            self.actor_callbacks
                .detached
                .push((SpanKey::in_module(span, self.current_module_idx), reason));
        };
        match expr {
            Expr::GenBlock { .. } => record(span, ActorMethodRefusal::Generator),
            Expr::SpawnLambdaActor { .. } => record(span, ActorMethodRefusal::LambdaActor),
            Expr::ForkBlock { .. } | Expr::ForkChild { .. } => {
                record(span, ActorMethodRefusal::Fork);
            }
            Expr::Race(branches) => {
                for (_, s) in branches {
                    record(s, ActorMethodRefusal::Race);
                }
            }
            Expr::Select { arms, .. } => {
                for arm in arms {
                    record(&arm.source.1, ActorMethodRefusal::Select);
                }
            }
            _ => {}
        }
    }
}
