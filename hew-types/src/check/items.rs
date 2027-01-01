use super::const_eval::ConstEvalError;
#[allow(
    clippy::wildcard_imports,
    reason = "submodules mirror the legacy check namespace during the split"
)]
use super::*;
use crate::actor_protocol::{CoalesceEq, CoalesceKey};
use crate::compile_time::ConstantValue;
use crate::env::LentUseKind;
use hew_parser::ast::{MailboxDecl, OverflowPolicy};

/// Something an actor keeps for its next message: a field, or a capture.
struct ActorStateSeat {
    binding: crate::env::TypeBindingId,
    name: Ident,
    declaration: Span,
}

/// Actor state a body has taken and not put back on the current path.
struct ActorStateHole {
    seat: ActorStateSeat,
    path: crate::env::PlacePath,
    moved_at: Span,
    /// The payload an arm gave away, when that is what emptied the state.
    taken: Option<crate::env::CaptureTakeSite>,
}

#[derive(Debug, Clone)]
pub(super) struct DeferredMailboxBounds {
    identity: String,
    module_idx: u32,
    source_module: Option<String>,
    capacity: Spanned<Expr>,
    waiters: Option<Spanned<Expr>>,
}

#[derive(Debug, Clone)]
pub(super) struct DeferredSupervisorBounds {
    supervisor: Ident,
    module_idx: u32,
    source_module: Option<String>,
    bounds: SupervisorBounds,
}

#[derive(Debug, Clone)]
enum SupervisorBounds {
    Intensity {
        owner: crate::DefId,
        intensity: hew_parser::ast::Intensity,
    },
    Set {
        child: Ident,
        count: Option<Spanned<Expr>>,
        max: Option<Spanned<Expr>>,
    },
}

impl Checker {
    fn construction_fields(&mut self, ad: &ActorDecl, identity: &str) -> Vec<String> {
        let deferred = self
            .actor_deferred_fields
            .get(identity)
            .cloned()
            .unwrap_or_default();
        for field in &ad.fields {
            if deferred.iter().any(|key| key == field.name.name.as_str()) {
                self.actor_deferred_field_decls
                    .insert(SpanKey::in_module(&field.ty.1, self.current_module_idx));
            }
        }
        self.check_mailbox_bounds(ad, identity, &deferred);
        deferred
    }

    fn check_mailbox_bounds(&mut self, ad: &ActorDecl, identity: &str, deferred: &[String]) {
        let Some(MailboxDecl::Bounded {
            capacity, waiters, ..
        }) = &ad.mailbox
        else {
            return;
        };
        self.env.push_scope();
        for (name, annotation, span, visible) in
            ad.mailbox_inputs(|f| deferred.iter().any(|key| key == f.name.name.as_str()))
        {
            if visible {
                let ty = self.resolve_type_expr(annotation);
                self.env
                    .define_param_with_span(name, ty, false, span.clone());
                self.record_local_resolution(name, &span);
            }
        }
        for expr in std::iter::once(capacity).chain(waiters) {
            self.check_against(&expr.0, &expr.1, &Ty::I64);
        }
        self.env.pop_scope();
        self.deferred_mailbox_bounds.push(DeferredMailboxBounds {
            identity: identity.to_owned(),
            module_idx: self.current_module_idx,
            source_module: self.current_diagnostic_source_module(),
            capacity: (**capacity).clone(),
            waiters: waiters.as_deref().cloned(),
        });
    }

    /// A constant half of a mixed declaration must still pass its own check.
    pub(super) fn finish_mailbox_bounds(&mut self) {
        for pending in std::mem::take(&mut self.deferred_mailbox_bounds) {
            let mut check = |expr: &Spanned<Expr>, name: &str, min: i128| {
                match self.eval_checked_scalar_const_expr_in_module(
                    expr,
                    &ResolvedTy::I64,
                    pending.module_idx,
                ) {
                    Ok(ConstantValue::Integer(n)) if (min..=i128::from(i32::MAX)).contains(&n) => {
                        return u32::try_from(n).ok()
                    }
                    Ok(ConstantValue::Integer(_))
                    | Err(
                        ConstEvalError::ArithmeticOverflow
                        | ConstEvalError::DivisionByZero
                        | ConstEvalError::ShiftOutOfRange
                        | ConstEvalError::OutOfRange,
                    ) => {}
                    _ => return None,
                }
                let mut error = TypeError::new(
                    TypeErrorKind::MailboxBound,
                    expr.1.clone(),
                    format!("mailbox {name} must be between {min} and {}", i32::MAX),
                );
                error.source_module.clone_from(&pending.source_module);
                self.errors.push(error);
                None
            };
            let capacity = check(&pending.capacity, "capacity", 1);
            let waiters = pending
                .waiters
                .as_ref()
                .map_or(capacity, |expr| check(expr, "waiters", 0));
            if let (Some(capacity), Some(waiters), Some(protocol)) = (
                capacity,
                waiters,
                self.actor_protocol_descriptors.get_mut(&pending.identity),
            ) {
                protocol.mailbox = crate::actor_protocol::MailboxContract::Bounded {
                    capacity,
                    waiters,
                    overflow: protocol.mailbox.overflow(),
                };
            }
        }
    }

    /// The function's type parameters as a resolver scope. Every parameter is
    /// present, bounded or not, so a body annotation naming it binds the
    /// parameter rather than a same-named type or alias from another module.
    /// The declaration's own binders count even when its signature lives
    /// under a module-scoped key.
    /// The signature of the impl method whose body is being checked.
    fn checking_sig(&self) -> Option<FnSig> {
        self.checking_declaration
            .and_then(|declaration| self.fn_sigs.get(&declaration))
            .cloned()
    }

    pub(super) fn check_item(&mut self, item: &Item, span: &Span) {
        self.check_interceptor_storage(item, span);
        match item {
            Item::Macro(_) | Item::MacroCall(_) => self.report_error(
                TypeErrorKind::CheckerInvariant,
                span,
                "macro syntax must be expanded before type checking. Report this compiler bug"
                    .to_string(),
            ),
            Item::Function(fd) => self.check_function(fd),
            Item::Actor(ad) => {
                if !crate::ty::is_reserved_type_name(ad.name.name.as_str()) {
                    self.check_coalesce_key(ad, span);
                    self.check_actor(ad);
                }
            }
            Item::Const(cd) => self.check_const(cd, span),
            Item::Impl(id) => self.check_impl(id, span, None),
            Item::Trait(td) => {
                if !crate::ty::is_reserved_type_name(td.name.name.as_str()) {
                    let trait_id = self.lookup_declaration(&self.declaration_identity(td.name));
                    let trait_scope =
                        self.enter_primary_sig_scope(&[(td.type_params.as_ref(), None)]);
                    let prev_trait_self = trait_id.and_then(|trait_id| {
                        self.current_trait_for_self_projection.replace(trait_id)
                    });
                    for item in &td.items {
                        if let TraitItem::Method(method) = item {
                            if method.body.is_none() {
                                let method_scope = self.enter_primary_sig_scope(&[(
                                    method.type_params.as_ref(),
                                    method.where_clause.as_ref(),
                                )]);
                                self.check_boundary_resource_params(
                                    method.name.name.as_str(),
                                    &method.params,
                                    "trait method signature",
                                    &method.span,
                                );
                                self.exit_primary_sig_scope(method_scope);
                            }
                        }
                    }
                    if trait_id.is_some() {
                        self.current_trait_for_self_projection = prev_trait_self;
                    }
                    self.exit_primary_sig_scope(trait_scope);
                    self.check_trait_defaults(td);
                }
            }
            Item::TypeDecl(decl) => {
                if decl.repr_c {
                    self.check_c_record(decl, span);
                }
                self.check_member_bounds(decl);
            }
            Item::Record(decl) => self.check_record_member_bounds(decl),
            Item::TypeAlias(decl) => {
                let target = self
                    .named_item_declaration(decl.name)
                    .and_then(|id| self.type_aliases.get(&id))
                    .map(|alias| alias.target.clone());
                if let Some(target) = target {
                    let scope = self.enter_primary_sig_scope(&[(decl.type_params.as_ref(), None)]);
                    self.enforce_type_def_bounds_recursive(&target, &decl.ty.1);
                    self.exit_primary_sig_scope(scope);
                }
            }
            Item::ExternBlock(block) => {
                for (ordinal, function) in block.functions.iter().enumerate() {
                    // The job validator checks every parameter, including malformed
                    // loans. Suggesting consume here would contradict that contract.
                    if function.attributes.iter().any(|a| a.name == "blocking_on")
                        || self
                            .require_declaration_occurrence(
                                span,
                                crate::DeclarationKind::ExternFunction,
                                ordinal,
                            )
                            .is_some_and(|id| self.extern_table.is_interrupt(id))
                    {
                        continue;
                    }
                    self.check_boundary_resource_params(
                        function.name.name.as_str(),
                        &function.params,
                        "extern fn",
                        &function.span,
                    );
                }
            }
            // Registration handles these. Machines are normalized into ordinary
            // declarations first, so none reaches item checking.
            Item::Import(_) | Item::Machine(_) => {}
            Item::Supervisor(sd) => self.check_supervisor(sd, span),
        }
    }

    /// A field or variant payload names its type under the bounds of its own
    /// declaration, as a parameter does under those of its function. The
    /// types it names can be declared later, so this waits for all of them.
    fn check_member_bounds(&mut self, decl: &hew_parser::ast::TypeDecl) {
        let Some(definition) = self
            .type_declaration_identity(decl)
            .and_then(|id| self.type_defs.get(&crate::NominalId::of_declaration(id)))
            .cloned()
        else {
            return;
        };
        self.current_type_param_bounds
            .push(definition.bounds.clone());
        for item in &decl.body {
            match item {
                TypeBodyItem::Field { name, ty, .. } => {
                    if let Some(member) = definition.fields.get(name.name.as_str()) {
                        self.enforce_type_def_bounds_recursive(member, &ty.1);
                    }
                }
                TypeBodyItem::Variant(variant) => {
                    match (
                        &variant.kind,
                        definition.variants.get(variant.name.name.as_str()),
                    ) {
                        (VariantKind::Tuple(written), Some(VariantDef::Tuple(members))) => {
                            for (member, (_, span)) in members.iter().zip(written) {
                                self.enforce_type_def_bounds_recursive(member, span);
                            }
                        }
                        (VariantKind::Struct(written), Some(VariantDef::Struct(members))) => {
                            for (name, (_, span)) in written {
                                let member = members
                                    .iter()
                                    .find(|(member, _)| member == name.name.as_str());
                                if let Some((_, member)) = member {
                                    self.enforce_type_def_bounds_recursive(member, span);
                                }
                            }
                        }
                        _ => {}
                    }
                }
            }
        }
        self.current_type_param_bounds.pop();
    }

    /// [`Self::check_member_bounds`] for a type with unnamed fields.
    fn check_record_member_bounds(&mut self, decl: &hew_parser::ast::RecordDecl) {
        let Some(definition) = self
            .named_item_declaration(decl.name)
            .and_then(|id| self.type_defs.get(&crate::NominalId::of_declaration(id)))
            .cloned()
        else {
            return;
        };
        let spans: Vec<&Span> = match &decl.kind {
            RecordKind::Named(fields) => fields.iter().map(|field| &field.ty.1).collect(),
            RecordKind::Tuple(fields) => fields.iter().map(|(_, span)| span).collect(),
        };
        self.current_type_param_bounds
            .push(definition.bounds.clone());
        for (name, span) in definition.field_order.iter().zip(spans) {
            self.enforce_type_def_bounds_recursive(&definition.fields[name], span);
        }
        self.current_type_param_bounds.pop();
    }

    /// A `#[resource]`/`#[linear]` value passed by value across a boundary
    /// whose body is invisible - an `extern` fn or a bodyless trait method
    /// signature - must say `consume`: no body shows whether the other side
    /// closes it, and a wrong guess double-closes or leaks. A std extern whose
    /// generated ownership row proves an audited borrow of this exact nominal
    /// is exempt, as are checked resource jobs and their hooks. Builtin
    /// handles use the runtime's own drop path.
    fn check_boundary_resource_params(
        &mut self,
        function: &str,
        params: &[hew_parser::ast::Param],
        boundary: &str,
        span: &Span,
    ) {
        for (index, param) in params.iter().enumerate() {
            // Only a by-value nominal can be a resource; `&T`, pointers and
            // callables keep their own boundary rules.
            if param.is_consume || !matches!(param.ty.0, TypeExpr::Named { .. }) {
                continue;
            }
            let Ty::Named {
                head: head @ (crate::TypeHead::Nominal(_) | crate::TypeHead::Param(_)),
                ..
            } = self.resolve_type_expr(&param.ty)
            else {
                continue;
            };
            let name = head.registry_key();
            let marker = head
                .nominal()
                .and_then(|id| {
                    crate::value_class::ClassDeclarations::declared_type(
                        &self.class_declarations(),
                        id,
                    )
                    .map(std::borrow::Cow::into_owned)
                })
                .map(|declared| declared.marker);
            if !matches!(
                marker,
                Some(
                    crate::value_class::DeclarationMarker::Resource
                        | crate::value_class::DeclarationMarker::Linear
                )
            ) {
                continue;
            }
            if boundary == "extern fn"
                && crate::ffi_contracts::extern_resource_param_is_audited_borrow(
                    function,
                    index,
                    self.current_module.as_deref(),
                    name,
                )
            {
                continue;
            }
            let shown = name.rsplit('.').next().unwrap_or(name).to_string();
            self.report_error_with_suggestions(
                TypeErrorKind::BoundaryResourceMustConsume,
                span,
                format!(
                    "E_BOUNDARY_RESOURCE_MUST_CONSUME: `{shown}` is a `#[resource]`/`#[linear]` \
                     value passed to {boundary} `{function}`, whose body is not visible, so \
                     parameter `{}` must say whether it takes the value",
                    param.name
                ),
                vec![format!(
                    "write `consume {}: {shown}` when the other side takes ownership, or pass \
                     an owned id instead of the resource itself",
                    param.name
                )],
            );
        }
    }

    /// Validate `overflow: coalesce(key);`: the key must name a
    /// receive parameter, and every handler declaring it must project to a
    /// mailbox key. A handler without the parameter never merges, so it needs
    /// no annotation.
    fn check_coalesce_key(&mut self, ad: &ActorDecl, span: &Span) {
        let Some(MailboxDecl::Bounded {
            overflow: Some(OverflowPolicy::Coalesce { key_field, .. }),
            ..
        }) = &ad.mailbox
        else {
            return;
        };
        let mut declared = false;
        let actor = self.require_declaration_occurrence(span, crate::DeclarationKind::Actor, 0);
        let mut selected = Vec::new();
        for (handler_index, rf) in ad.receive_fns.iter().enumerate() {
            let Some((param_index, param)) = rf
                .params
                .iter()
                .enumerate()
                .find(|(_, param)| param.name == *key_field)
            else {
                continue;
            };
            declared = true;
            // A completion call owes its caller a reply, so the mailbox never
            // supersedes or discards one. A key on a value-returning handler
            // is a declaration that can never take effect.
            let returns_value = rf
                .return_type
                .as_ref()
                .is_some_and(|ret| !matches!(self.resolve_type_expr(ret), Ty::Unit | Ty::Error));
            if returns_value || rf.is_generator {
                let obligation = if rf.is_generator {
                    "streams values"
                } else {
                    "returns a value"
                };
                self.report_error(
                    TypeErrorKind::CoalesceKey,
                    span,
                    format!(
                        "coalesce key `{key_field}` is declared on `receive fn {}`, which \
                         {obligation}; a call that waits for a reply cannot be superseded. \
                         Choose a key that only one-way handlers declare",
                        rf.name
                    ),
                );
                continue;
            }
            let ty = self.resolve_type_expr(&param.ty);
            let Some(equality) = CoalesceEq::for_type(&ty) else {
                self.report_error(
                    TypeErrorKind::CoalesceKey,
                    span,
                    format!(
                        "coalesce key `{key_field}` on `receive fn {}` has type `{}`; a mailbox \
                         key must be an integer, bool or string",
                        rf.name,
                        ty.user_facing()
                    ),
                );
                continue;
            };
            if let Some(handler) = self.require_declaration_occurrence(
                span,
                crate::DeclarationKind::ActorReceive,
                handler_index,
            ) {
                if let Ok(param) = u32::try_from(param_index) {
                    selected.push((handler, CoalesceKey { param, equality }));
                } else {
                    self.report_error(
                        TypeErrorKind::CheckerInvariant,
                        span,
                        "coalesce key parameter index exceeds u32".to_string(),
                    );
                }
            }
        }
        if !declared {
            self.report_error(
                TypeErrorKind::CoalesceKey,
                span,
                format!(
                    "coalesce key `{key_field}` names no parameter of any `receive fn` on actor \
                     `{}`. Choose an integer, bool or string parameter of a one-way handler",
                    ad.name
                ),
            );
        }
        if let Some(actor) = actor {
            if let Some(protocol) = self
                .actor_protocol_descriptors
                .get_mut(self.defs.path(actor))
            {
                for (declaration, key) in selected {
                    if let Some(handler) = protocol
                        .handlers
                        .iter_mut()
                        .find(|handler| handler.declaration == declaration)
                    {
                        handler.coalesce_key = Some(key);
                    }
                }
            }
        }
    }

    /// Validate a `supervisor` declaration at the structural level.
    ///
    /// Checks:
    /// - Every child type resolves lexically to an actor or supervisor
    ///   (`E_SUPERVISOR_UNKNOWN_CHILD_ACTOR` /
    ///   `E_SUPERVISOR_CHILD_NOT_SUPERVISABLE`).
    /// - A supervisor cannot supervise itself (`E_SUPERVISOR_SELF_SUPERVISION`),
    ///   and the whole-program supervisor child graph must be acyclic
    ///   (`E_SUPERVISOR_CYCLE`).
    /// - A children set cannot contain a supervisor
    ///   (`E_SUPERVISOR_SET_OF_SUPERVISORS`).
    /// - Duplicate child names (`E_SUPERVISOR_DUPLICATE_CHILD`).
    /// - `wired_to` keys each reference a declared sibling (`E_SUPERVISOR_WIRED_TO_UNKNOWN_SIBLING`).
    /// - `wired_to` sibling ref type matches the dependent actor's init param type
    ///   (`E_SUPERVISOR_WIRED_TO_TYPE_MISMATCH`).
    /// - No `wired_to` dependency cycles (`E_SUPERVISOR_WIRED_CYCLE`).
    /// - `intensity:` restart budget and positive duration window
    ///   (`E_SUPERVISOR_INTENSITY_RESTARTS` / `E_SUPERVISOR_INTENSITY_WINDOW`).
    pub(super) fn check_supervisor(&mut self, sd: &SupervisorDecl, span: &Span) {
        let scope = self.enter_primary_sig_scope(&[(Some(&sd.type_params), None)]);
        let bounds = self
            .named_item_declaration(sd.name)
            .and_then(|id| self.type_defs.get(&crate::NominalId::of_declaration(id)))
            .map(|definition| definition.bounds.clone())
            .unwrap_or_default();
        self.current_type_param_bounds.push(bounds);
        // A dotted child type (`child a: bank.Account`) references the
        // module's actor; mark the import used so the program does not get a
        // spurious unused-import warning when the supervisor is the only
        // reference.
        for child in &sd.children {
            self.resolve_type_path(&child.actor_type);
        }

        // ── 2. Duplicate child names ─────────────────────────────────────────
        self.check_supervisor_duplicate_children(sd, span);

        // Resolve sibling identities and a deterministic dependency-first order.
        // The ordinary spawn checker below binds keys and checks complete types.
        self.check_supervisor_wired_to_cycles(sd, span);

        // Child construction uses the ordinary spawn contract with retained
        // config parameters in scope. Each restart repeats this construction.
        let identity = self.declaration_identity(sd.name);
        let previous_function = self.current_function.replace(identity.clone());
        let previous_effect_body = self.enter_named_effect_body(&identity);
        self.check_supervisor_init_args(sd, span);
        self.check_supervisor_interceptor(sd);
        self.effect_graph.current_body = previous_effect_body;
        self.current_function = previous_function;
        self.current_type_param_bounds.pop();
        self.exit_primary_sig_scope(scope);
    }

    /// Prove lexical child authority before publishing a typed child handle.
    fn resolve_checked_supervisor_child(
        &mut self,
        supervisor: &SupervisorDecl,
        owner: Option<crate::DefId>,
        child: &hew_parser::ast::ChildSpec,
        span: &Span,
    ) -> Option<String> {
        let child_span = if child.span.is_empty() {
            span.clone()
        } else {
            child.span.clone()
        };
        let declaration = self.resolve_supervisor_child_type(&child.actor_type);
        let identity = declaration.map(|id| self.defs.path(id.declaration()).to_string());
        if identity
            .as_ref()
            .and_then(|name| self.actor_protocol_descriptors.get(name))
            .is_some_and(|d| d.is_interface)
        {
            self.report_error(
                TypeErrorKind::SupervisorError {
                    subkind: SupervisorErrorKind::ChildNotSupervisable,
                },
                &child_span,
                "a supervisor needs a concrete actor child. Name the actor that implements this interface"
                    .to_owned(),
            );
            return None;
        }
        let definition = declaration.and_then(|id| self.type_defs.get(&id));
        let is_actor = definition.is_some_and(|definition| definition.kind == TypeDefKind::Actor);
        let is_supervisor = definition
            .is_some_and(|definition| definition.kind == TypeDefKind::Supervisor)
            || identity.as_ref().is_some_and(|name| {
                definition.is_none() && self.supervisor_children.contains_key(name)
            });
        if is_actor || is_supervisor {
            if is_supervisor {
                let mut rejected = false;
                if child.kind == ChildKind::Set {
                    self.errors.push(TypeError::new(
                        TypeErrorKind::SupervisorError {
                            subkind: SupervisorErrorKind::SetOfSupervisors,
                        },
                        child_span.clone(),
                        format!(
                            "E_SUPERVISOR_SET_OF_SUPERVISORS: supervisor `{}` children set `{}` \
                             cannot supervise supervisor `{}`; a set may only contain actors",
                            supervisor.name, child.name, child.actor_type,
                        ),
                    ));
                    rejected = true;
                }
                if let Some(child_def) = declaration.map(crate::NominalId::declaration) {
                    if owner == Some(child_def) {
                        self.errors.push(TypeError::new(
                            TypeErrorKind::SupervisorError {
                                subkind: SupervisorErrorKind::SelfSupervision,
                            },
                            child_span.clone(),
                            format!(
                                "E_SUPERVISOR_SELF_SUPERVISION: supervisor `{}` cannot supervise \
                                 itself through child `{}`",
                                supervisor.name, child.name,
                            ),
                        ));
                        rejected = true;
                    } else if !rejected {
                        if let Some(owner_def) = owner {
                            let source_module = self.current_diagnostic_source_module();
                            self.supervisor_child_edges
                                .entry(owner_def)
                                .or_default()
                                .push(super::types::SupervisorChildEdge {
                                    target: child_def,
                                    span: child_span,
                                    source_module,
                                });
                        }
                    }
                }
                if rejected {
                    return None;
                }
            }
            return identity;
        }
        self.report_supervisor_child(
            supervisor,
            child,
            child_span,
            identity.filter(|_| definition.is_some()),
        );
        None
    }

    /// Report a supervisor child whose type names no actor or supervisor;
    /// `other` is the declaration it names instead, if any.
    fn report_supervisor_child(
        &mut self,
        supervisor: &SupervisorDecl,
        child: &hew_parser::ast::ChildSpec,
        child_span: Span,
        other: Option<String>,
    ) {
        let (subkind, message) = if let Some(identity) = other {
            (
                SupervisorErrorKind::ChildNotSupervisable,
                format!(
                    "E_SUPERVISOR_CHILD_NOT_SUPERVISABLE: supervisor `{}` child `{}` names `{}`; the selected declaration `{identity}` is neither an actor nor a supervisor",
                    supervisor.name, child.name, child.actor_type,
                ),
            )
        } else {
            (
                SupervisorErrorKind::UnknownChildActor,
                format!(
                    "E_SUPERVISOR_UNKNOWN_CHILD_ACTOR: supervisor `{}` child `{}` names an unknown actor `{}`",
                    supervisor.name, child.name, child.actor_type,
                ),
            )
        };
        let mut error = TypeError::new(
            TypeErrorKind::SupervisorError { subkind },
            child_span,
            message,
        );
        if matches!(subkind, SupervisorErrorKind::UnknownChildActor) {
            error.suggestions = self.similar_types(&child.actor_type.to_string());
            if error.suggestions.is_empty() {
                error.suggestions.push(
                    "declare the actor in this module, or import it from the module that exports it"
                        .to_string(),
                );
            }
        }
        self.errors.push(error);
    }

    /// Whole-program cycle check over the supervisor child graph keyed by
    /// supervisor declaration [`DefId`]. Runs once all dependency and root
    /// supervisor declarations have resolved their children.
    pub(super) fn check_supervisor_child_cycles(&mut self) {
        #[derive(Clone, Copy, PartialEq, Eq)]
        enum VisitState {
            Visiting,
            Done,
        }
        if self.supervisor_child_edges.is_empty() {
            return;
        }
        let roots: Vec<crate::DefId> = self.supervisor_child_edges.keys().copied().collect();
        let mut state: rustc_hash::FxHashMap<crate::DefId, VisitState> =
            rustc_hash::FxHashMap::default();
        let mut stack: Vec<(crate::DefId, usize, rustc_hash::FxHashSet<crate::DefId>)> = Vec::new();
        let mut diagnostics: Vec<(Span, Option<String>, String)> = Vec::new();

        for start in roots {
            if state.contains_key(&start) {
                continue;
            }
            state.insert(start, VisitState::Visiting);
            stack.push((start, 0, rustc_hash::FxHashSet::default()));
            while let Some((node, edge_idx, seen_targets)) = stack.last_mut() {
                let node = *node;
                let next_edge = self
                    .supervisor_child_edges
                    .get(&node)
                    .and_then(|edges| edges.get(*edge_idx))
                    .cloned();
                let Some(edge) = next_edge else {
                    state.insert(node, VisitState::Done);
                    stack.pop();
                    continue;
                };
                *edge_idx += 1;
                if !seen_targets.insert(edge.target) {
                    continue;
                }
                match state.get(&edge.target).copied() {
                    Some(VisitState::Visiting) => {
                        if let Some(pos) = stack.iter().position(|(id, _, _)| *id == edge.target) {
                            let cycle_path: Vec<&str> = stack[pos..]
                                .iter()
                                .map(|(id, _, _)| self.defs.path(*id))
                                .chain(std::iter::once(self.defs.path(edge.target)))
                                .collect();
                            diagnostics.push((
                                edge.span,
                                edge.source_module,
                                format!(
                                    "E_SUPERVISOR_CYCLE: supervisor `{}` participates in a \
                                     supervision cycle ({})",
                                    self.defs.path(node),
                                    cycle_path.join(" -> "),
                                ),
                            ));
                        }
                    }
                    Some(VisitState::Done) => {}
                    None => {
                        state.insert(edge.target, VisitState::Visiting);
                        stack.push((edge.target, 0, rustc_hash::FxHashSet::default()));
                    }
                }
            }
        }

        for (span, source_module, message) in diagnostics {
            let mut error = TypeError::new(
                TypeErrorKind::SupervisorError {
                    subkind: SupervisorErrorKind::SupervisionCycle,
                },
                span,
                message,
            );
            error.source_module = source_module;
            self.errors.push(error);
        }
    }

    /// Check child construction with the supervisor's retained config in scope.
    /// Store each complete child handle at its source site for HIR to consume.
    fn check_supervisor_init_args(&mut self, sd: &SupervisorDecl, span: &Span) {
        let owner = self.named_item_declaration(sd.name);
        self.env.push_scope();

        // Bind each config param to its resolved type. `resolve_annotation_with_holes`
        // resolves the config struct name to a `Ty::Named` so a `config.field`
        // access inside an init-arg expr resolves through its record layout.
        for param in &sd.params {
            let ty = self.resolve_annotation_with_holes(
                &param.ty,
                format!(
                    "config parameter `{}` of supervisor `{}`",
                    param.name, sd.name
                ),
            );
            self.env.define_param_with_span(
                param.name,
                ty,
                param.is_mutable,
                param.name_span.clone(),
            );
            self.record_local_resolution(param.name, &param.name_span);
        }

        if let Some(owner) = owner {
            let nominal = crate::NominalId::of_declaration(owner);
            let params = self.type_defs.get(&nominal).map_or_else(Vec::new, |td| {
                td.type_params.iter().copied().map(Ty::param).collect()
            });
            let handle = Ty::actor_handle(
                crate::NominalHead::new(nominal, self.defs.path(owner)),
                params,
            );
            self.record_type(span, &handle);
        }
        // Resolve every child's target declaration first so child legality
        // (unknown actor, non-supervisable type, set of supervisors,
        // self-supervision, and child-graph edge recording) runs even if a
        // `wired_to` cycle truncated `order`.
        let resolved_children: Vec<Option<String>> = sd
            .children
            .iter()
            .map(|child| self.resolve_checked_supervisor_child(sd, owner, child, span))
            .collect();
        let order = self
            .supervisor_startup_order
            .get(&SpanKey::in_module(span, self.current_module_idx))
            .cloned()
            .unwrap_or_default();
        for index in order {
            let child = &sd.children[index];
            let Some(identity) = resolved_children[index].as_deref() else {
                continue;
            };
            let handle = self.check_supervisor_child_init_args(sd, child, identity);
            self.record_type(&child.span, &handle);
            if let Some(child_ty) = handle.as_actor_handle() {
                // Keyed by the declaration identity, as registration writes it:
                // a module supervisor answers to `{module}.{name}`, and this is
                // where each child's refined handle carrier is published.
                let identity = self.declaration_identity(sd.name);
                if let Some(children) = self.supervisor_children.get_mut(&identity) {
                    if let Some(entry) = children.get_mut(index) {
                        entry.ty = child_ty.clone();
                    }
                }
                if child.kind == ChildKind::Set && !child.is_temporary() {
                    self.check_set_replay(child, child_ty);
                }
            }
        }

        self.check_supervisor_bounds(sd, owner);
        if let Some(backoff) = &sd.backoff {
            self.check_supervisor_backoff(backoff);
        }
        for child in &sd.children {
            let bound = match &child.stop {
                Some(hew_parser::ast::StopBound::Within(duration)) => Some(duration),
                Some(hew_parser::ast::StopBound::Unbounded(word)) => {
                    self.stop_none_names_a_bound(word).then_some(word)
                }
                None => None,
            };
            if let Some(duration) = bound {
                self.check_against(&duration.0, &duration.1, &Ty::Duration);
            }
            if let Some(backoff) = &child.backoff {
                self.check_supervisor_backoff(backoff);
                if child.is_temporary() {
                    self.errors.push(TypeError::new(
                        TypeErrorKind::SupervisorError {
                            subkind: SupervisorErrorKind::TemporaryBackoff,
                        },
                        backoff.1.clone(),
                        format!(
                            "child `{}` is `restart: temporary` and never restarts, so its `backoff:` has no effect; remove the clause or use `restart: transient`",
                            child.name
                        ),
                    ));
                }
            }
        }

        self.env.pop_scope();
    }

    /// Whether `stop: none` is a bound: `none` names a binding in scope, such
    /// as a supervisor parameter, or a constant. Otherwise the word means no
    /// limit, published for lowering; a declaration of another kind named
    /// `none`, such as a function, is not the bound, and a warning says so.
    fn stop_none_names_a_bound(&mut self, word: &Spanned<Expr>) -> bool {
        let named = match word.0 {
            Expr::Ident(name) => self
                .scope_site()
                .and_then(|site| self.scopes.value_head(&self.env, site, name)),
            _ => None,
        };
        match named {
            Some(scope::Resolution::Local(_)) => return true,
            Some(scope::Resolution::Def(id))
                if self.defs.kind(id) == crate::DeclarationKind::Const =>
            {
                return true;
            }
            Some(other) => {
                let callable = matches!(other, scope::Resolution::Def(id)
                    if self.defs.kind(id) == crate::DeclarationKind::Function);
                self.warnings.push(TypeError {
                    fixes: Vec::new(),
                    severity: crate::error::Severity::Warning,
                    kind: TypeErrorKind::SupervisorError {
                        subkind: SupervisorErrorKind::StopNoneNamesNoValue,
                    },
                    span: word.1.clone(),
                    message: "`stop: none` sets no limit here; the declaration named `none` is not the bound"
                        .to_string(),
                    notes: vec![],
                    suggestions: if callable {
                        vec!["write `stop: none()` to bound the stop by its result".to_string()]
                    } else {
                        vec![]
                    },
                    source_module: self.current_module.clone(),
                });
            }
            None => {}
        }
        self.unbounded_stops
            .insert(SpanKey::in_module(&word.1, self.current_module_idx));
        false
    }

    /// A supervisor or child `backoff:` clause is an ordinary `std.restart.Backoff`.
    fn check_supervisor_backoff(&mut self, backoff: &Spanned<Expr>) {
        let ty = self.synthesize(&backoff.0, &backoff.1);
        let ty = self.subst.resolve(&ty);
        if !is_canonical_lifecycle_source_type(&ty, "std.restart.Backoff") && ty != Ty::Error {
            self.errors.push(TypeError::new(
                TypeErrorKind::SupervisorError { subkind: SupervisorErrorKind::BackoffType },
                backoff.1.clone(),
                "`backoff:` requires a std.restart.Backoff value; use restart.exponential(initial: 100ms, maximum: 5s) or restart.immediate()",
            ));
        }
    }

    /// Bind explicit values and typed wiring operands through ordinary spawn rules.
    fn check_supervisor_child_init_args(
        &mut self,
        sd: &SupervisorDecl,
        child: &hew_parser::ast::ChildSpec,
        identity: &str,
    ) -> Ty {
        let mut args = child.args.clone();
        let mut typed_arguments = rustc_hash::FxHashMap::default();
        let bindings = self
            .supervisor_wiring
            .get(&SpanKey::in_module(&child.span, self.current_module_idx))
            .cloned()
            .unwrap_or_default();
        for (key, sibling) in bindings {
            if !self.takes_spawn_key(identity, &key) {
                let at = child
                    .wired_to
                    .iter()
                    .flatten()
                    .position(|(written, _)| *written == key)
                    .and_then(|index| child.wired_labels.get(index))
                    .map_or(&child.span, |label| &label.span);
                self.report_error(TypeErrorKind::SupervisorError { subkind: SupervisorErrorKind::WiredToTypeMismatch }, at,
                format!("E_SUPERVISOR_WIRED_TO_TYPE_MISMATCH: `{identity}` has no spawn field or `init` parameter `{key}`"));
                continue;
            }
            let target = &sd.children[sibling];
            let sibling_ty = self
                .expr_types
                .get(&SpanKey::in_module(&target.span, self.current_module_idx))
                .cloned()
                .unwrap_or(Ty::Error);
            let sibling_ty = if target.kind == ChildKind::Set {
                Ty::children(sibling_ty)
            } else {
                sibling_ty
            };
            typed_arguments.insert(args.len(), sibling_ty);
            args.push((
                Ident::new(&key),
                (Expr::Tuple(Vec::new()), child.span.clone()),
            ));
        }
        // An initially empty set has no constructor invocation. Validate its
        // instantiated actor and wiring without requiring the member's keys.
        if child.kind == ChildKind::Set && child.count.is_none() {
            let Some(actor) = self.resolve_supervisor_child_type(&child.actor_type) else {
                return Ty::Error;
            };
            let type_args: Vec<_> = child
                .type_args
                .iter()
                .map(|arg| self.resolve_type_expr(arg))
                .collect();
            let Some(definition) = self.type_defs.get(&actor) else {
                return Ty::Error;
            };
            if type_args.len() != definition.type_params.len() {
                self.report_error(
                    TypeErrorKind::ArityMismatch,
                    &child.span,
                    crate::error::type_argument_count_message(
                        &format!("actor `{identity}`"),
                        definition.type_params.len(),
                        type_args.len(),
                    ),
                );
                return Ty::Error;
            }
            let substitution = definition
                .type_params
                .iter()
                .copied()
                .zip(type_args.iter().cloned())
                .collect();
            self.enforce_nominal_instantiation_bounds(actor, &type_args, &child.span);
            self.check_set_wiring(actor, child, &args, &substitution, &typed_arguments);
            return Ty::actor_handle(crate::NominalHead::new(actor, identity), type_args);
        }
        let target = (Expr::Ident(Ident::new(identity)), child.span.clone());
        let first_error = self.errors.len();
        let handle = self.check_spawn_with_typed_arguments(
            &target,
            &child.type_args,
            &args,
            &child.arg_labels,
            &child.span,
            &typed_arguments,
        );
        self.record_construct_call(&child.span);
        for error in &mut self.errors[first_error..] {
            if error.span == child.span
                && matches!(error.kind, TypeErrorKind::Mismatch { .. })
                && child.wired_to.is_some()
            {
                error.kind = TypeErrorKind::SupervisorError {
                    subkind: SupervisorErrorKind::WiredToTypeMismatch,
                };
                error.message = format!("E_SUPERVISOR_WIRED_TO_TYPE_MISMATCH: {}", error.message);
            }
        }
        handle
    }

    /// Whether a spawn of `identity` can name `key`. A field `init` sets is
    /// named here too, because the spawn rules explain that refusal.
    fn takes_spawn_key(&self, identity: &str, key: &str) -> bool {
        self.actor_spawn_args
            .get(identity)
            .is_some_and(|keys| keys.iter().any(|known| known.name.as_str() == key))
            || self
                .actor_deferred_fields
                .get(identity)
                .is_some_and(|fields| fields.iter().any(|field| field == key))
    }

    /// A restart retains the actual argument values. The declaration must
    /// support replay even when there is no initial template to check.
    fn check_set_replay(&mut self, child: &hew_parser::ast::ChildSpec, member: &Ty) {
        let Some((head, args)) = member.actor_handle_identity() else {
            return;
        };
        let Some(definition) = self.type_defs.get(&head.id) else {
            return;
        };
        let substitution = definition
            .type_params
            .iter()
            .copied()
            .zip(args.iter().cloned())
            .collect();
        let signature = self.constructor_signature(&definition.name).cloned();
        for key in self
            .actor_spawn_args
            .get(&definition.name)
            .into_iter()
            .flatten()
        {
            let name = key.name.as_str();
            let key_ty = signature
                .as_ref()
                .and_then(|signature| {
                    let index = signature
                        .param_names
                        .iter()
                        .position(|param| param == name)?;
                    Some(&signature.params[index].ty)
                })
                .or_else(|| definition.fields.get(name));
            if let Some(ty) = key_ty {
                let ty = ty.substitute_type_params_parallel(&substitution);
                if self.element_clone_blocker(&ty).is_some() {
                    self.errors.push(TypeError::new(
                        TypeErrorKind::SupervisorError { subkind: SupervisorErrorKind::SetAffineKey },
                        child.span.clone(),
                        format!("children set `{}` cannot replay key `{name}` of type `{}`; use `restart: temporary`", child.name, ty.user_facing()),
                    ));
                }
            }
        }
    }

    /// A wired set can be empty. Only the wired operands exist at this point.
    fn check_set_wiring(
        &mut self,
        actor: crate::NominalId,
        child: &hew_parser::ast::ChildSpec,
        args: &[(Ident, Spanned<Expr>)],
        substitution: &HashMap<crate::ParamHead, Ty>,
        typed: &HashMap<usize, Ty>,
    ) {
        let first = self.errors.len();
        self.check_spawn_constructor_args(
            actor,
            args,
            &child.arg_labels,
            Some(substitution),
            typed,
        );
        for error in &mut self.errors[first..] {
            if matches!(error.kind, TypeErrorKind::Mismatch { .. }) {
                error.kind = TypeErrorKind::SupervisorError {
                    subkind: SupervisorErrorKind::WiredToTypeMismatch,
                };
            }
        }
    }

    fn check_supervisor_bounds(&mut self, sd: &SupervisorDecl, owner: Option<crate::DefId>) {
        let module_idx = self.current_module_idx;
        let source_module = self.current_diagnostic_source_module();
        let defer = |bounds| DeferredSupervisorBounds {
            supervisor: sd.name,
            module_idx,
            source_module: source_module.clone(),
            bounds,
        };
        if let Some(owner) = owner {
            if let Some(intensity) = &sd.intensity {
                self.check_against(&intensity.restarts.0, &intensity.restarts.1, &Ty::I64);
                self.check_against(&intensity.window.0, &intensity.window.1, &Ty::Duration);
                self.deferred_supervisor_bounds
                    .push(defer(SupervisorBounds::Intensity {
                        owner,
                        intensity: intensity.as_ref().clone(),
                    }));
            } else {
                self.supervisor_restart_budgets
                    .insert(owner, SupervisorRestartBudget::DEFAULT);
            }
        }
        for child in sd
            .children
            .iter()
            .filter(|child| child.kind == ChildKind::Set)
        {
            for (name, expr) in [("count", &child.count), ("max", &child.max)] {
                let Some(expr) = expr else { continue };
                let first = self.errors.len();
                self.check_against(&expr.0, &expr.1, &Ty::I64);
                for error in &mut self.errors[first..] {
                    if error.span == expr.1 && matches!(error.kind, TypeErrorKind::Mismatch { .. })
                    {
                        error.kind = TypeErrorKind::SupervisorError {
                            subkind: SupervisorErrorKind::SetSizeType,
                        };
                        error.message = format!("E_SUPERVISOR_SET_SIZE_TYPE: `{name}:` on children set `{}` requires an i64 expression", child.name);
                    }
                }
            }
            self.deferred_supervisor_bounds
                .push(defer(SupervisorBounds::Set {
                    child: child.name,
                    count: child.count.clone(),
                    max: child.max.clone(),
                }));
        }
    }

    /// Fold each bound independently once constants from every module have
    /// been evaluated. Construction checks the same ranges before any spawn.
    pub(super) fn finish_supervisor_bounds(&mut self) {
        for pending in std::mem::take(&mut self.deferred_supervisor_bounds) {
            let supervisor = pending.supervisor;
            let mut check = |expr: &Spanned<Expr>,
                             ty: ResolvedTy,
                             minimum: i64,
                             maximum: i64,
                             subkind,
                             message| {
                let value = match self.eval_checked_scalar_const_expr_in_module(
                    expr,
                    &ty,
                    pending.module_idx,
                ) {
                    Ok(ConstantValue::Integer(n)) => i64::try_from(n).ok(),
                    Ok(ConstantValue::Duration(ns)) => Some(ns),
                    Err(
                        ConstEvalError::ArithmeticOverflow
                        | ConstEvalError::DivisionByZero
                        | ConstEvalError::ShiftOutOfRange
                        | ConstEvalError::OutOfRange,
                    ) => None,
                    _ => return None,
                };
                if value.is_some_and(|n| (minimum..=maximum).contains(&n)) {
                    return value;
                }
                let mut error = TypeError::new(
                    TypeErrorKind::SupervisorError { subkind },
                    expr.1.clone(),
                    message,
                );
                error.source_module.clone_from(&pending.source_module);
                self.errors.push(error);
                None
            };
            match pending.bounds {
                SupervisorBounds::Set { child, count, max } => {
                    let mut size = |name: &str, expr: &Spanned<Expr>, limit: i64| {
                        check(
                        expr, ResolvedTy::I64, 0, limit, SupervisorErrorKind::SetSizeRange,
                        format!("E_SUPERVISOR_SET_SIZE_RANGE: `{name}:` on `{supervisor}.{child}` must be between 0 and {limit}"),
                    )
                    };
                    let ceiling = i64::from(i32::MAX);
                    let limit = max
                        .as_ref()
                        .and_then(|expr| size("max", expr, ceiling))
                        .unwrap_or(ceiling);
                    if let Some(expr) = &count {
                        size("count", expr, limit);
                    }
                }
                SupervisorBounds::Intensity { owner, intensity } => {
                    let max_restarts = check(
                        &intensity.restarts, ResolvedTy::I64, 0, i64::MAX, SupervisorErrorKind::IntensityRestarts,
                        format!("E_SUPERVISOR_INTENSITY_RESTARTS: supervisor `{supervisor}` requires a non-negative restart count"),
                    );
                    let window_ns = check(
                        &intensity.window, ResolvedTy::Duration, 1, i64::MAX, SupervisorErrorKind::IntensityWindow,
                        format!("E_SUPERVISOR_INTENSITY_WINDOW: supervisor `{supervisor}` requires a restart window greater than 0ns"),
                    );
                    self.supervisor_restart_budgets.insert(
                        owner,
                        SupervisorRestartBudget {
                            max_restarts,
                            window_ns,
                        },
                    );
                }
            }
        }
    }

    fn check_supervisor_duplicate_children(&mut self, sd: &SupervisorDecl, span: &Span) {
        let mut seen: rustc_hash::FxHashMap<&str, usize> = rustc_hash::FxHashMap::default();
        for (i, child) in sd.children.iter().enumerate() {
            match seen.entry(child.name.name.as_str()) {
                std::collections::hash_map::Entry::Vacant(e) => {
                    e.insert(i);
                }
                std::collections::hash_map::Entry::Occupied(_) => {
                    self.errors.push(TypeError::new(
                        TypeErrorKind::SupervisorError {
                            subkind: SupervisorErrorKind::DuplicateChild,
                        },
                        span.clone(),
                        format!(
                            "E_SUPERVISOR_DUPLICATE_CHILD: supervisor `{}` declares child `{}` \
                             more than once; child names must be unique within a supervisor",
                            sd.name, child.name
                        ),
                    ));
                }
            }
        }
    }

    /// Resolve the construction graph once, retaining declaration identities.
    fn check_supervisor_wired_to_cycles(&mut self, sd: &SupervisorDecl, span: &Span) {
        let identity = self.declaration_identity(sd.name);
        let mut dependencies = vec![Vec::new(); sd.children.len()];
        for (index, child) in sd.children.iter().enumerate() {
            let bindings = self
                .supervisor_children
                .get(&identity)
                .and_then(|children| children.get(index))
                .map(|entry| entry.wiring.clone())
                .unwrap_or_default();
            for (key, sibling) in child.wired_to.iter().flatten() {
                if !bindings.iter().any(|(bound, _)| bound == key) {
                    self.report_error(TypeErrorKind::SupervisorError { subkind: SupervisorErrorKind::WiredToUnknownSibling }, &child.span,
                        format!("E_SUPERVISOR_WIRED_TO_UNKNOWN_SIBLING: `{sibling}` is not a child of `{}`", sd.name));
                }
            }
            dependencies[index].extend(bindings.iter().map(|(_, sibling)| *sibling));
            self.supervisor_wiring.insert(
                SpanKey::in_module(&child.span, self.current_module_idx),
                bindings,
            );
        }
        let mut dependents = vec![Vec::new(); sd.children.len()];
        let mut pending: Vec<_> = dependencies.iter().map(Vec::len).collect();
        for (child, siblings) in dependencies.iter().enumerate() {
            for sibling in siblings {
                dependents[*sibling].push(child);
            }
        }
        let mut ready: std::collections::BTreeSet<_> = pending
            .iter()
            .enumerate()
            .filter_map(|(index, count)| (*count == 0).then_some(index))
            .collect();
        let mut order = Vec::with_capacity(sd.children.len());
        while let Some(index) = ready.pop_first() {
            order.push(index);
            for dependent in &dependents[index] {
                pending[*dependent] -= 1;
                if pending[*dependent] == 0 {
                    ready.insert(*dependent);
                }
            }
        }
        if order.len() != sd.children.len() {
            self.report_error(
                TypeErrorKind::SupervisorError {
                    subkind: SupervisorErrorKind::WiredCycle,
                },
                span,
                format!(
                    "E_SUPERVISOR_WIRED_CYCLE: supervisor `{}` has a wiring dependency cycle",
                    sd.name
                ),
            );
        }
        self.supervisor_startup_order
            .insert(SpanKey::in_module(span, self.current_module_idx), order);
    }

    pub(super) fn check_function(&mut self, fd: &FnDecl) {
        // Body checking resolves the same canonical key
        // `register_fn_sig_with_name` minted — root items included — so
        // `current_function` (a `fn_sigs`-family key) is always canonical.
        let fn_name = self.named_item_declaration(fd.name).map_or_else(
            || self.canonical_fn_identity(self.canonical_fn_owner(), fd.name.name.as_str()),
            |id| self.defs.path(id).to_string(),
        );
        self.check_function_as(fd, &fn_name);
    }

    /// Check a function body. A body with a failure edge produces its
    /// success value: the tail is wrapped as `Ok(tail)`, and a unit body that
    /// falls off its end returns `Ok(())`. Every other body is checked as
    /// written; a `-> Result<T, E>` return is a value the body produces.
    fn check_function_block(&mut self, fd: &FnDecl, block_expected: Option<&Ty>) -> Ty {
        let generator_captures =
            (fd.is_generator && !self.in_receive_fn).then(|| self.begin_generator_captures(true));
        let actual = self.check_block(&fd.body, block_expected);
        if let (Some(previous), Some(declaration)) = (generator_captures, self.checking_declaration)
        {
            self.finish_generator_captures(
                super::effects::EffectBody::Generator(declaration),
                previous,
                &fd.fn_span,
            );
        }
        if self.current_failure_edge.is_some()
            && !fd.is_generator
            && !matches!(self.subst.resolve(&actual), Ty::Never | Ty::Error)
        {
            if let Some(tail) = &fd.body.trailing_expr {
                self.tail_ok_coercions
                    .insert(SpanKey::in_module(&tail.1, self.current_module_idx));
            } else if actual == Ty::Unit {
                if let Some(annotation) = &fd.return_type {
                    self.result_return_coercions.insert(
                        SpanKey::in_module(&annotation.1, self.current_module_idx),
                        super::ResultReturnKind::Success,
                    );
                }
            }
        }
        actual
    }

    /// A parameter is the only data boundary whose wait contract depends
    /// on its caller. Nested slots retain their own written contracts.
    pub(super) fn callable_parameter_type(&mut self, ty: Ty, span: &Span, fd: &FnDecl) -> Ty {
        if fd.intrinsic.is_some() {
            return ty;
        }
        self.callback_parameter(
            ty,
            span,
            fd.attributes.iter().any(|attr| attr.name == "nowait"),
        )
    }

    pub(super) fn callback_parameter(&mut self, mut ty: Ty, span: &Span, nowait: bool) -> Ty {
        let target = match &mut ty {
            Ty::GenericCallable { callable, .. } => callable.as_mut(),
            other => other,
        };
        if let Ty::Function { capabilities, .. } = target {
            if capabilities.wait != crate::CallableWait::Nowait {
                capabilities.wait = if nowait {
                    crate::CallableWait::Nowait
                } else {
                    crate::CallableWait::Parameter
                };
            }
            self.annotation_types.insert(
                SpanKey::in_module(span, self.current_module_idx),
                (self.project_assoc_types(&ty), self.current_module.clone()),
            );
        }
        ty
    }

    /// Bind parameters and establish independent mutable parameter values.
    fn bind_function_parameters(&mut self, fd: &FnDecl, in_actor: bool) {
        let signature = self.checking_sig();
        let receiver_offset = usize::from(fd.params.first().is_some_and(|param| param.is_receiver));
        // Only the first parameter can be the receiver.
        for (i, p) in fd.params.iter().enumerate() {
            let (ty, is_receiver) = self.resolve_param_binding_ty(i, p);
            let ty = self.callable_parameter_type(ty, &p.ty.1, fd);
            if !is_receiver && ty.has_inference_var() {
                if let Some(declared) = signature
                    .as_ref()
                    .and_then(|signature| signature.params.get(i - receiver_offset))
                {
                    self.expect_type(&declared.ty, &ty, &p.ty.1);
                }
            }
            let private_copy = p.is_mutable
                && !p.is_consume
                && !is_receiver
                && self.parameter_has_independent_clone(&ty);
            if in_actor {
                self.check_shadowing(p.name, &p.name_span);
            }
            if is_receiver {
                self.env.define_receiver_param_with_span(
                    p.name,
                    ty,
                    p.is_mutable,
                    p.name_span.clone(),
                );
            } else {
                self.env
                    .define_param_with_span(p.name, ty, p.is_mutable, p.name_span.clone());
            }
            self.record_local_resolution(p.name, &p.name_span);
            self.record_callable_formal_candidate(p.name);
            self.env.set_parameter_consume(
                p.name,
                p.is_consume
                    || (is_receiver && fd.consumes_self)
                    || fd
                        .attributes
                        .iter()
                        .any(|attribute| attribute.name.as_str() == "intercept"),
            );
            if private_copy {
                self.env.reinit_place(p.name, &[]);
            }
        }
    }

    /// Check a function body using `fn_name` for the `fn_sigs` lookup.
    ///
    /// Impl methods are registered under qualified names (e.g. `Connection::close`)
    /// but `FnDecl::name` is bare (e.g. `close`). Using the qualified name prevents
    /// collisions with builtins or inlined functions from other modules.
    /// Check a function and return the type its body was given.
    pub(super) fn check_function_as(&mut self, fd: &FnDecl, fn_name: &str) -> Ty {
        let declaration = self
            .checking_declaration
            .or_else(|| self.lookup_declaration(fn_name))
            .or_else(|| self.impl_method_declaration_ids.get(fn_name).copied());
        if let Some(id) = declaration {
            self.check_c_export(fd, id);
        }
        if fd.attributes.iter().any(|attr| attr.name == "confined") {
            if let Some(id) = declaration {
                self.effect_graph.confined.insert(id);
            }
        }
        let body = declaration.map(|id| {
            let creator = super::effects::EffectBody::Declaration(id);
            if fd.is_generator {
                self.effect_graph.bodies.entry(creator).or_default();
                super::effects::EffectBody::Generator(id)
            } else {
                creator
            }
        });
        let previous = std::mem::replace(&mut self.effect_graph.current_body, body.clone());
        let previous_interceptor = self.effect_graph.enclosing_interceptor.take();
        if let Some(body) = body {
            self.require_function_contract(fd, &body);
            self.effect_graph.bodies.entry(body).or_default();
        }
        let previous_declaration = std::mem::replace(&mut self.checking_declaration, declaration);
        let body_ty = self.check_function_body_as(fd, fn_name);
        if matches!(fd.return_type, Some((TypeExpr::Infer, _))) {
            self.resolve_inferred_call_returns();
        }
        self.checking_declaration = previous_declaration;
        if let Some(declaration) = declaration {
            if fd.is_generator {
                self.callable_return_candidates.insert(
                    super::effects::EffectBody::Declaration(declaration),
                    super::IndirectCallCandidates::single(super::CallableCandidate::Generator(
                        declaration,
                    )),
                );
            } else {
                self.record_callable_body_return(declaration, &fd.body);
            }
            if let Some(tail) = &fd.body.trailing_expr {
                self.record_task_return(tail);
            }
            self.record_declared_callable_formals(declaration, &fd.params);
            self.record_direct_callback_parameters(declaration, fd);
        }
        self.effect_graph.current_body = previous;
        self.effect_graph.enclosing_interceptor = previous_interceptor;
        body_ty
    }

    #[expect(
        clippy::too_many_lines,
        reason = "keeps function environment setup, body checking and restoration together"
    )]
    fn check_function_body_as(&mut self, fd: &FnDecl, fn_name: &str) -> Ty {
        if !fd
            .attributes
            .iter()
            .any(|attribute| attribute.name.as_str() == "intercept")
            && self.checking_signature().is_some_and(|signature| {
                signature.return_type.contains_interceptor_token()
                    || signature.params.iter().any(|parameter| {
                        parameter.ownership == crate::ParameterOwnership::Consume
                            && parameter.ty.contains_interceptor_token()
                    })
            })
        {
            self.report_error(
                TypeErrorKind::InterceptEscape,
                &fd.fn_span,
                "Call and Outcome may cross only an interceptor boundary".to_string(),
            );
        }
        // Functions marked `#[intrinsic("key")]` are typed declaration stubs
        // whose bodies are empty placeholders; the real semantics live in the
        // catalog. Skip body type-checking entirely — the signature was already
        // registered by `register_fn_sig_with_name`.
        if fd.intrinsic.is_some() {
            return Ty::Never;
        }
        let prev_function = self.current_function.take();
        self.current_function = Some(fn_name.to_string());
        self.env.push_scope();
        // If inside an actor, push a separate scope for parameters so
        // shadowing checks detect collisions with actor field names.
        let in_actor = !self.current_actor_fields.is_empty();
        if in_actor {
            self.env.push_scope();
        }

        self.bind_function_parameters(fd, in_actor);
        // A machine step stages an independent copy of its receiver, so only
        // an ordinary `var self` method hands its receiver back on failure.
        let var_self_receiver = fd
            .params
            .first()
            .filter(|param| {
                param.is_mutable
                    && fd.origin != hew_parser::ast::DeclarationOrigin::MachineStep
                    && fn_name.contains("::")
            })
            .filter(|param| param.is_receiver)
            .map(|param| param.name.to_string());
        let prev_var_self_receiver =
            std::mem::replace(&mut self.var_self_receiver, var_self_receiver);
        let prev_machine_body_owner = std::mem::replace(
            &mut self.machine_body_owner,
            machine_body_owner(fd, fn_name),
        );

        // Use the return type from the already-registered fn signature so that
        // TypeExpr::Infer (-> _) reuses the same Ty::Var that call sites see.
        // This ensures body-checking unification updates the shared type variable.
        let declared_ret = if let Some(sig) = self.checking_sig() {
            sig.return_type.clone()
        } else {
            fd.return_type.as_ref().map_or(Ty::Unit, |annotation| {
                let ty = self.resolve_type_expr(annotation);
                self.validate_concrete_collection_types(&ty, &annotation.1);
                ty
            })
        };
        // Generator bodies don't return the declared type — they yield it.
        // The body itself should return Unit (falls off the end).
        let edge = self.function_failure_edge(fd, &declared_ret);
        let prev_failure_edge = std::mem::replace(&mut self.current_failure_edge, edge);
        let expected_ret = self.function_body_return_type(fd, &declared_ret);
        // Store the declared yields type so Expr::Yield can check against it.
        self.current_return_type = Some(declared_ret);
        let prev_in_generator = self.in_generator;
        self.in_generator = fd.is_generator;

        // Pass expected_ret so the trailing expression is checked with check_against,
        // enabling integer/float literal coercion for function return positions.
        // check_block handles error reporting for the trailing expression;
        // expect_type below handles the remaining mismatch for non-trailing paths
        // (e.g. a Stmt::Expression followed by no trailing expr).
        //
        // Guard: do not pre-seed with Ty::Error (e.g. from an unknown return-type
        // annotation). Doing so would suppress diagnostics from the body because
        // expect_type short-circuits when either side is Ty::Error.
        let resolved_expected_ret = self.subst.resolve(&expected_ret);
        let block_expected = if matches!(resolved_expected_ret, Ty::Error) {
            None
        } else {
            Some(&expected_ret)
        };
        let body_errors = self.errors.len();
        let actual = self.check_function_block(fd, block_expected);
        if let Some((
            Expr::If {
                else_block: None, ..
            },
            tail_span,
        )) = fd.body.trailing_expr.as_deref()
        {
            if let Some(error) = self.errors[body_errors..].iter_mut().find(|error| {
                error.span == *tail_span
                    && matches!(&error.kind, TypeErrorKind::Mismatch { actual, .. } if actual == "()")
            }) {
                error.suggestions.push(IF_WITHOUT_ELSE_HELP.to_string());
            }
        }
        if !Self::arm_skips_join(&actual) {
            self.record_receiver_output(false);
        }
        // A completely empty body on a method whose `Self` is a compiler
        // builtin (`ActorHandle`, `Vec`, …) is a fail-closed
        // declaration stub: no source constructor exists for an opaque pid
        // handle or an abstract `T`, a self-call would stack-overflow, and the
        // real value is produced by codegen / the runtime. The placeholder body
        // is deliberately empty and lowers to a fail-closed zero-value, so its
        // non-`unit` return type is by design. Skip the body-vs-return mismatch
        // for these — mirrors the `#[intrinsic]` body-skip above, scoped to
        // builtin-typed impls so an ordinary user function with a forgotten body
        // still flags the missing return value.
        let empty_builtin_self_stub = fd.body.stmts.is_empty()
            && fd.body.trailing_expr.is_none()
            && self.current_self_type.as_ref().is_some_and(|(_, self_ty)| {
                matches!(
                    self_ty,
                    Ty::Named {
                        head: crate::TypeHead::Builtin(_),
                        ..
                    }
                )
            });
        if fd.body.trailing_expr.is_none()
            && !empty_builtin_self_stub
            && !matches!(self.subst.resolve(&expected_ret), Ty::Error)
        {
            let reported = self.errors.len();
            self.expect_type(
                &expected_ret,
                &actual,
                &(fd.body
                    .stmts
                    .last()
                    .map_or(fd.decl_span.clone(), |(_, s)| s.clone())),
            );
            if self.errors.len() > reported && matches!(self.subst.resolve(&actual), Ty::Unit) {
                if let Some(help) = missing_tail_value_help(fd) {
                    self.errors[reported].suggestions.push(help);
                }
            }
        }

        // Diagnostic-only stack-allocation hints for `--show-stack-hints`;
        // never affects exit code or codegen. Always on rather than gated on a
        // flag because the walk is O(bindings), negligible next to unification.
        self.classify_stack_hints(fd);

        self.in_generator = prev_in_generator;
        self.current_failure_edge = prev_failure_edge;
        self.current_return_type = None;
        self.current_function = prev_function;
        if in_actor {
            self.env.pop_scope();
        }
        self.emit_scope_warnings();
        self.var_self_receiver = prev_var_self_receiver;
        self.machine_body_owner = prev_machine_body_owner;
        actual
    }

    /// The failure edge `fd` declares. A failing generator's edge is its
    /// item type's error, since each item is a `Result<Y, E>`; such a
    /// generator is published for HIR.
    fn function_failure_edge(&mut self, fd: &FnDecl, declared: &Ty) -> Option<Ty> {
        let edge_carrier = if fd.is_generator {
            declared
                .as_generator()
                .map_or(Ty::Error, |(yields, _)| yields.clone())
        } else {
            declared.clone()
        };
        let edge = failure_edge(fd.return_type.as_ref(), &edge_carrier);
        if fd.is_generator && edge.is_some() {
            self.failing_generators
                .insert(SpanKey::in_module(&fd.fn_span, self.current_module_idx));
        }
        edge
    }

    fn function_body_return_type(&self, fd: &FnDecl, declared: &Ty) -> Ty {
        if fd.is_generator {
            Ty::Unit
        } else if self.current_failure_edge.is_some() {
            declared
                .as_result()
                .map_or(Ty::Error, |(success, _)| success.clone())
        } else if *declared == Ty::Never {
            // Every type accepts a diverging value, so the body is held to the
            // type that has no other values.
            Ty::never_type()
        } else {
            declared.clone()
        }
    }

    /// Check trait default method bodies to populate authority side-tables
    /// (e.g. `assign_target_kinds`) for assignments in those bodies.
    /// Trait default methods are not re-checked per impl; they are checked
    /// once here so every assignment target in a default body gets classified.
    pub(super) fn check_trait_defaults(&mut self, td: &TraitDecl) {
        use hew_parser::ast::Visibility;
        for trait_item in &td.items {
            if let TraitItem::Method(method) = trait_item {
                if let Some(body) = &method.body {
                    let fn_decl = FnDecl {
                        origin: hew_parser::ast::DeclarationOrigin::Authored,
                        attributes: vec![],
                        is_generator: false,
                        visibility: Visibility::Private,
                        name: method.name,
                        type_params: method.type_params.clone(),
                        params: method.params.clone(),
                        return_type: method.return_type.clone(),
                        where_clause: method.where_clause.clone(),
                        body: body.clone(),
                        doc_comment: None,
                        decl_span: 0..0,
                        fn_span: method.span.clone(),
                        intrinsic: None,
                        consumes_self: method.consumes_self,
                    };
                    let Some(trait_declaration) = self.named_item_declaration(td.name) else {
                        continue;
                    };
                    let Some(declaration) = self.defs.member_of_kind(
                        trait_declaration,
                        method.name.name,
                        crate::DeclarationKind::TraitMethod,
                    ) else {
                        continue;
                    };
                    let qualified = self.defs.path(declaration).to_string();

                    // `Self` and `Self.Item` in the body mean this trait's own
                    // receiver, exactly as in its signatures.
                    let previous = self.checking_declaration.replace(declaration);
                    let previous_default = self.checking_trait_default.replace(declaration);
                    let previous_trait = self
                        .current_trait_for_self_projection
                        .replace(trait_declaration);
                    self.check_function_as(&fn_decl, &qualified);
                    self.current_trait_for_self_projection = previous_trait;
                    self.checking_trait_default = previous_default;
                    self.checking_declaration = previous;
                }
            }
        }
    }

    pub(super) fn check_actor(&mut self, ad: &ActorDecl) {
        // The actor's checker identity: dotted `{module_path}.{name}` for a
        // module actor (the body is checked with `current_module` set), bare
        // for root/flat actors. All signature lookups during body checking
        // (`fn_sigs["{identity}::{rf}"]`), the `this` receiver type, and the
        // max-heap table key must use the same identity the registration
        // pass authored, or a same-named actor from another module would be
        // consulted instead.
        let identity = self.declaration_identity(ad.name);
        let declaration = self.named_item_declaration(ad.name);
        if ad.is_confined {
            if let Some(id) = declaration {
                self.effect_graph.confined.insert(id);
            }
        }
        let parameters = self.declaration_parameter_heads(ad.name);
        let actor_ty = declaration.map_or(Ty::Error, |id| {
            let head = self.head_of_declaration(crate::NominalId::of_declaration(id));
            Ty::named_head(head, parameters.iter().copied().map(Ty::param).collect())
        });
        let generic_bindings: HashMap<_, _> = parameters
            .iter()
            .map(|parameter| (parameter.spelling.to_string(), Ty::param(*parameter)))
            .collect();
        let has_parameters = !generic_bindings.is_empty();
        if has_parameters {
            self.generic_ctx.push(generic_bindings);
            let bounds = self
                .ty_type_def(&actor_ty)
                .map(|definition| definition.bounds.clone())
                .unwrap_or_default();
            self.current_type_param_bounds.push(bounds);
        }
        let deferred_fields = self.construction_fields(ad, &identity);
        let previous_self = self
            .current_self_type
            .replace((identity.clone(), actor_ty.clone()));
        let prev_actor_type = self.current_actor_type.replace(actor_ty);
        let prev_consumed_state = std::mem::take(&mut self.actor_consumed_state);
        let prev_actor_fields = std::mem::replace(
            &mut self.current_actor_fields,
            ad.fields
                .iter()
                .map(|f| ActorFieldInfo {
                    name: f.name.to_string(),
                    is_mutable: f.is_mutable,
                    decl_span: f.ty.1.clone(),
                    mutable_fix: Some(hew_parser::diagnostic::DiagnosticFix::replace(
                        format!("Declare `{}` with `var`", f.name),
                        if f.span.start == f.name_span.start {
                            f.span.start..f.span.start
                        } else {
                            f.span.start..f.span.start + 3
                        },
                        if f.span.start == f.name_span.start {
                            "var "
                        } else {
                            "var"
                        },
                        hew_parser::diagnostic::Applicability::MaybeIncorrect,
                    )),
                    deferred: deferred_fields
                        .iter()
                        .any(|deferred| deferred == f.name.name.as_str()),
                })
                .collect(),
        );

        let previous_function = self.current_function.replace(format!("{identity}::init"));
        let previous_effect_body = self.enter_named_effect_body(&identity);
        self.check_actor_field_defaults(ad);
        for field in &ad.fields {
            let ty = self.resolve_type_expr(&field.ty);
            self.record_owned_cleanup_effect(&ty, &field.name_span);
        }
        self.effect_graph.current_body = previous_effect_body;
        self.current_function = previous_function;

        if ad.is_interface {
            // Composition has already copied the operations. Resolve the
            // written parents in their original file as well.
            for parent in ad.super_traits.iter().flatten() {
                self.resolve_type_path(&parent.path);
            }
        } else {
            self.bind_service_interface(ad, &identity);
        }
        self.check_private_actor_methods(ad, &identity);

        if let Some(init) = &ad.init {
            self.check_actor_init(&identity, init, &ad.fields);
        }

        for rf in &ad.receive_fns {
            self.check_receive_fn(&identity, rf, &ad.fields, ad.is_interface);
        }

        // Separate lifecycle-hook fns from regular methods. Hooks carry
        // one of `#[on(start)]`, `#[on(stop)]`, or `#[on(crash)]`.
        // `#[on(upgrade)]` is parsed but rejected below: it is reserved and
        // not supported. Regular methods carry no attributes and
        // are checked as ordinary actor methods.
        //
        // `#[on(start)]` is at most once per actor; `#[on(stop)]` may
        // appear multiple times (lexical declaration order is the
        // run order — see HEW-SPEC-2026 §9.1.2).
        self.check_actor_methods(ad, &identity);
        self.record_called_actor_members(ad);

        if has_parameters {
            self.current_type_param_bounds.pop();
            self.generic_ctx.pop();
        }
        self.current_self_type = previous_self;
        self.current_actor_type = prev_actor_type;
        self.current_actor_fields = prev_actor_fields;
        self.actor_consumed_state = prev_consumed_state;
    }

    fn record_called_actor_members(&mut self, ad: &ActorDecl) {
        let Some(owner) = self.named_item_declaration(ad.name) else {
            return;
        };
        let runs_by_itself = |attributes: &[hew_parser::ast::Attribute]| {
            attributes
                .iter()
                .any(|attribute| matches!(attribute.name.as_str(), "on" | "every" | "intercept"))
        };
        let handlers = ad.receive_fns.iter().map(|handler| {
            (
                handler.name.name,
                crate::DeclarationKind::ActorReceive,
                handler.attributes.as_slice(),
            )
        });
        let methods = ad.methods.iter().map(|method| {
            (
                method.name.name,
                crate::DeclarationKind::ActorMethod,
                method.attributes.as_slice(),
            )
        });
        for (name, kind, attributes) in handlers.chain(methods) {
            if !runs_by_itself(attributes) {
                self.called_actor_members
                    .extend(self.defs.member_of_kind(owner, name, kind));
            }
        }
    }

    fn require_actor_callable_send(&mut self, ty: &Ty, span: &Span) {
        fn missing_send(ty: &Ty) -> bool {
            match ty.callable_body() {
                Ty::Function { capabilities, .. } => !capabilities.send,
                _ => ty.any_child(&missing_send),
            }
        }
        if missing_send(ty) {
            self.report_error(
                TypeErrorKind::InvalidSend,
                span,
                "an actor requires a sendable callback. Write `fn[send]`".into(),
            );
        }
    }

    fn check_actor_field_defaults(&mut self, ad: &ActorDecl) {
        for field in &ad.fields {
            let expected = self.resolve_type_expr(&field.ty);
            self.require_actor_callable_send(&expected, &field.ty.1);
            let Some(default) = &field.default else {
                continue;
            };
            self.check_expr_with_expected(&default.0, &default.1, &expected);
        }
    }

    /// Walk an actor's `methods` list, dispatching each fn to either the
    /// lifecycle-hook validator or the regular-method validator based on
    /// its `#[on(<event>)]` annotation. Tracks `#[on(start)]` uniqueness
    /// across the loop.
    fn check_actor_methods(&mut self, ad: &ActorDecl, identity: &str) {
        self.check_actor_interceptor(ad, identity);
        let mut on_start_seen: Option<Span> = None;
        let mut on_down_seen: Option<Span> = None;
        let mut on_crash_seen: Option<Span> = None;
        // The crash hook is checked after every other body so that it sees
        // each state field any of them consumes.
        let mut crash_hooks = Vec::new();
        for method in &ad.methods {
            let hook_attrs: Vec<_> = method
                .attributes
                .iter()
                .filter(|a| a.name.as_str() == "on")
                .collect();

            if hook_attrs.is_empty() {
                continue;
            }

            if hook_attrs.len() > 1 {
                self.errors.push(TypeError::new(
                    TypeErrorKind::AttributeArgument,
                    hook_attrs[1].span.clone(),
                    format!(
                        "function `{}` in actor `{}` cannot carry more than one \
                         lifecycle-hook annotation. Use a separate function for each event",
                        method.name, ad.name
                    ),
                ));
            }
            let hook_attr = hook_attrs[0];

            let Some(hook_kind_str) = self.resolve_on_hook_kind(
                ad.name.name.as_str(),
                method.name.name.as_str(),
                hook_attr,
            ) else {
                continue;
            };

            let seen = match hook_kind_str {
                "start" => Some(&mut on_start_seen),
                "down" => Some(&mut on_down_seen),
                "crash" => Some(&mut on_crash_seen),
                _ => None,
            };
            if let Some(first) = seen {
                if let Some(prev) = first {
                    self.report_error_with_note(
                        TypeErrorKind::DuplicateHook,
                        &hook_attr.span,
                        format!(
                            "actor `{}` declares more than one `#[on({hook_kind_str})]` hook. \
                             Combine the bodies in one hook",
                            ad.name
                        ),
                        prev,
                        "first hook declared here".to_string(),
                    );
                } else {
                    *first = Some(hook_attr.span.clone());
                }
            }

            // `#[on(crash)]` diverges from start/stop signature-wise:
            // crash takes a `CrashInfo` parameter and returns `CrashAction`.
            match hook_kind_str {
                "crash" => {
                    crash_hooks.push(method);
                    continue;
                }
                "link" => {
                    self.check_exit_hook(ad.name.name.as_str(), method, &ad.fields);
                    continue;
                }
                "down" => {
                    self.check_down_hook(ad.name.name.as_str(), method, &ad.fields);
                    continue;
                }
                _ => {}
            }

            // Validate signature and body. Hooks bind actor fields in
            // scope (bare names) and have no parameters beyond `self`.
            let display_kind = format!("on({hook_kind_str})");
            self.check_lifecycle_hook(ad.name.name.as_str(), method, &display_kind, &ad.fields);
        }
        for hook in crash_hooks {
            self.check_crash_hook(ad.name.name.as_str(), hook, &ad.fields);
        }
    }

    /// Resolve and validate the event identifier inside `#[on(<event>)]`.
    /// Pushes a diagnostic and returns `None` if the event is missing,
    /// unknown, or carries extra arguments that the event does not accept.
    fn resolve_on_hook_kind<'a>(
        &mut self,
        actor_name: &str,
        method_name: &str,
        hook_attr: &'a hew_parser::ast::Attribute,
    ) -> Option<&'a str> {
        let hook_kind = hook_attr.args.first().map(AttributeArg::as_str);
        match hook_kind {
            None | Some("") => {
                self.errors.push(TypeError::new(
                    TypeErrorKind::AttributeArgument,
                    hook_attr.span.clone(),
                    format!(
                        "`#[on]` on `{actor_name}.{method_name}` requires a hook kind argument; \
                         valid hook kinds are: start, stop, crash, link, down"
                    ),
                ));
                return None;
            }
            Some("start" | "stop" | "crash" | "link" | "down") => {}
            Some("abandon") => {
                self.errors.push(TypeError::new(
                    TypeErrorKind::AbandonNotLinear,
                    hook_attr.span.clone(),
                    format!(
                        "`#[on(abandon)]` on `{actor_name}.{method_name}` is not an actor \
                         lifecycle hook; it marks the abandonment action of a `#[linear]` \
                         type on an inherent `fn name(consume self)` method"
                    ),
                ));
                return None;
            }
            Some(unknown) => {
                self.errors.push(TypeError::new(
                    TypeErrorKind::AttributeArgument,
                    hook_attr.span.clone(),
                    format!(
                        "`#[on({unknown})]` on `{actor_name}.{method_name}` is not a recognized \
                         lifecycle hook; valid hook kinds are: start, stop, crash, link, down"
                    ),
                ));
                return None;
            }
        }
        let hook_kind_str = hook_kind.unwrap();

        // Typed hooks take only the event name in the attribute.
        if matches!(hook_kind_str, "crash" | "link" | "down") && hook_attr.args.len() > 1 {
            self.errors.push(TypeError::new(
                TypeErrorKind::AttributeArgument,
                hook_attr.span.clone(),
                format!(
                    "`#[on({hook_kind_str})]` on `{actor_name}.{method_name}` does not accept \
                     extra arguments"
                ),
            ));
            return None;
        }

        Some(hook_kind_str)
    }

    /// Bind actor fields as bare names with their *declared* mutability:
    /// `var` fields are writable, `let` and bare fields are read-only.
    /// Handler, method, and lifecycle-hook bodies use this binding so that
    /// assignment to an immutable field is rejected at the assignment site.
    pub(super) fn bind_actor_fields(&mut self, fields: &[FieldDecl]) {
        for (index, field) in fields.iter().enumerate() {
            let field_ty = self.resolve_type_expr(&field.ty);
            self.env.define(field.name, field_ty, field.is_mutable);
            self.record_actor_field_binding(field, index);
        }
    }

    fn record_actor_field_binding(&mut self, field: &FieldDecl, index: usize) {
        let Some(crate::Ty::Named { head, .. }) = self.current_actor_type.as_ref() else {
            return;
        };
        let Some(owner) = head.nominal() else {
            return;
        };
        let Some(binding) = self.env.lookup_ref(field.name) else {
            return;
        };
        let identity = (
            owner,
            u32::try_from(index).expect("more than u32::MAX actor fields"),
        );
        self.actor_field_binding_ids.insert(binding.id, identity);
        if !field.is_mutable {
            self.record_callable_formal_candidate(field.name);
        }
        if let Some(site) = self.scope_site() {
            self.scopes.record_resolution(
                site,
                &field.name_span,
                super::scope::Resolution::Field(identity.0, identity.1),
            );
        }
    }

    /// Reject an actor state field left CONSUMED at the end of a body that
    /// bound the actor's fields as bare names.
    ///
    /// An actor's state outlives every handler invocation and messages arrive
    /// in arbitrary order, so a consuming use of a state field that the body
    /// does not re-initialize leaves a hole the NEXT message consumes again —
    /// `receive fn steal() { return sock.detach(); }` detaches one socket once
    /// per message. No ordering discipline can plug that from outside; the
    /// sound rule is that the body must plug it itself, on every path. Because
    /// place facts join by union, a field re-initialized on only some paths is
    /// still reported.
    ///
    /// This is deliberately a CHECKER reject and NOT a lowering change: a naive
    /// retain at `ActorStateFieldLoad` regressed once
    /// (`state-load-retains-unless-borrow-proven`) and an unconditional
    /// projected-leaf drop double-freed once
    /// (`state-drop-unconditional-projected-leaf-is-borrow`). The escape hatch
    /// is re-initialization, which the assignment path already discharges.
    ///
    /// `body_ty` is the body's type. When it says nothing reaches the end, only
    /// the body's `return`s and `?`s leave it, and each was checked in place.
    ///
    /// Call sites run this AFTER popping any parameter scope, so a parameter
    /// that shadows a field name cannot be mistaken for the field.
    ///
    /// `consumer` names the body: every field it consumed on any
    /// path, even one it re-initialized, is recorded for the crash-hook read
    /// rule. A field whose type has a copy path leaves its seat as a copy and
    /// is never emptied, so only copy-less fields are recorded.
    pub(super) fn reject_unplugged_actor_state_fields(
        &mut self,
        fields: &[FieldDecl],
        consumer: Option<&str>,
        body_ty: &Ty,
    ) {
        if let Some(consumer) = consumer {
            self.record_consumed_actor_state(fields, consumer);
        }
        if !Self::arm_skips_join(body_ty) {
            self.report_actor_state_holes(None);
        }
    }

    /// The state this body keeps for the actor's next message: the actor's
    /// fields, or what a lambda actor's body captured.
    fn actor_state_seats(&self) -> Vec<ActorStateSeat> {
        self.env
            .visible_names()
            .filter_map(|(name, binding)| {
                let declaration = if self.in_lambda_actor_body {
                    if !self.is_capture_binding(binding.id) {
                        return None;
                    }
                    binding
                        .def_span
                        .clone()
                        .or_else(|| binding.shadow_span.clone())
                        .or_else(|| binding.consumed_at.clone())?
                } else {
                    // A field keeps its identity when a local shadows its name.
                    let (owner, field) = self.actor_field_binding_ids.get(&binding.id)?;
                    if self.current_actor_type.as_ref()?.head()?.nominal() != Some(*owner) {
                        return None;
                    }
                    self.current_actor_fields
                        .get(*field as usize)?
                        .decl_span
                        .clone()
                };
                Some(ActorStateSeat {
                    binding: binding.id,
                    name: *name,
                    declaration,
                })
            })
            .collect()
    }

    fn actor_state_holes(&self) -> Vec<ActorStateHole> {
        self.actor_state_seats()
            .into_iter()
            .filter_map(|seat| {
                let binding = self.env.binding_by_id(seat.binding)?;
                // A capture that moved before this body began is not its take.
                binding.consumed_at.as_ref()?;
                let (path, moved_at) = binding.first_moved_place()?;
                let taken = self.env.payload_taken_at(seat.binding, &moved_at).cloned();
                Some(ActorStateHole {
                    seat,
                    path,
                    moved_at,
                    taken,
                })
            })
            .collect()
    }

    pub(super) fn reports_actor_state_at_exit(&self) -> bool {
        !self.in_generator
            && (self.in_lambda_actor_body
                || (self.current_actor_type.is_some() && self.lambda_capture_depth.is_none()))
    }

    /// Report the state this body can leave empty, at `exit` or at its end.
    pub(super) fn report_actor_state_holes(&mut self, exit: Option<&Span>) {
        for hole in self.actor_state_holes() {
            let exit = exit.map(|exit| {
                (
                    exit.clone(),
                    "this exit can leave the actor field empty".to_string(),
                )
            });
            self.report_actor_state_hole(&hole, exit);
        }
        let Some(exit) = exit else {
            return;
        };
        for seat in self.actor_state_seats() {
            let lent = self
                .env
                .binding_by_id(seat.binding)
                .map(|binding| self.env.places_lent_here(binding))
                .unwrap_or_default();
            for lent in lent {
                let kind = LentUseKind::Exit {
                    declaration: seat.declaration.clone(),
                };
                self.env.note_lent_use(seat.binding, lent, exit, kind);
            }
        }
    }

    fn report_actor_state_hole(&mut self, hole: &ActorStateHole, exit: Option<(Span, String)>) {
        let place = Self::render_place(hole.seat.name, &hole.path);
        let origin = self.current_diagnostic_source_module();
        // A hole already reported names the state's declaration first.
        if self.errors.iter().any(|error| {
            error.kind == TypeErrorKind::UseAfterConsume
                && error.span == hole.moved_at
                && error.source_module == origin
                && error
                    .notes
                    .first()
                    .is_some_and(|(span, ..)| *span == hole.seat.declaration)
        }) {
            return;
        }
        let through = hole
            .taken
            .as_ref()
            .filter(|taken| taken.name != place)
            .map_or_else(String::new, |taken| format!(" through `{}`", taken.name));
        let mut error = TypeError::new(
            TypeErrorKind::UseAfterConsume,
            hole.moved_at.clone(),
            format!(
                "actor state `{place}` is consumed here{through} and is not re-initialized on \
                 every exit"
            ),
        );
        error.source_module = origin;
        error = error.with_note(
            hole.seat.declaration.clone(),
            "actor state outlives the handler that consumed it",
        );
        let owner = self.env.binding_by_id(hole.seat.binding);
        if owner.is_some_and(|binding| binding.is_mutable) {
            error = error.with_suggestion(format!(
                "re-initialize `{place}` before leaving the body, or finish any fallible \
                 arguments before moving the field"
            ));
        }
        let read = match &hole.taken {
            Some(taken) => Some((taken.name.clone(), taken.ty.clone())),
            None => owner
                .and_then(|binding| {
                    hole.path
                        .iter()
                        .try_fold(self.subst.resolve(&binding.ty), |ty, field| {
                            self.independent_record_or_tuple_field(&ty, field)
                                .map(|ty| self.subst.resolve(&ty))
                        })
                })
                .map(|ty| (place, ty)),
        };
        if let Some((name, ty)) = read {
            error = error.with_suggestion(self.read_in_place_help(&name, &ty));
        }
        if let Some((exit, note)) = exit {
            error = error.with_note(exit, note);
        }
        self.errors.push(error);
    }

    /// Report the uses that found a place its arm took. The arm takes the
    /// payload where it begins, so a use before the body gives it away meets
    /// an empty place too.
    pub(super) fn report_refused_lent_uses(&mut self) {
        for (used, taken) in self.env.take_refused_uses() {
            let path = &used.lent.path;
            match used.kind {
                LentUseKind::Read { path: read } => {
                    let error = if path.is_empty() {
                        self.use_after_move_error(
                            used.name.name.as_str(),
                            &used.ty,
                            &used.span,
                            Some(&taken.span),
                        )
                    } else {
                        let conflict = crate::env::place_conflict(path, &read)
                            .expect("a lent read collides with its place");
                        self.place_use_after_move_error(
                            used.name, &read, conflict, path, &used.span,
                        )
                    };
                    let reported = self
                        .errors
                        .iter()
                        .any(|other| other.kind == error.kind && other.span == error.span);
                    if !reported {
                        let place = Self::render_place(used.name, path);
                        self.errors.push(error.with_note(
                            taken.span,
                            format!(
                                "the arm takes `{}` out of `{place}` because it is consumed here",
                                taken.name
                            ),
                        ));
                    }
                }
                LentUseKind::Exit { declaration } => {
                    let place = Self::render_place(used.name, path);
                    let note = format!(
                        "the arm takes `{}` out of `{place}` where it begins, so this exit can \
                         leave `{place}` empty",
                        taken.name
                    );
                    let hole = ActorStateHole {
                        seat: ActorStateSeat {
                            binding: used.owner,
                            name: used.name,
                            declaration,
                        },
                        path: path.clone(),
                        moved_at: taken.span.clone(),
                        taken: Some(taken),
                    };
                    self.report_actor_state_hole(&hole, Some((used.span, note)));
                }
                LentUseKind::ActorInput(method) => {
                    self.report_actor_input_hole(method, used.owner, path, taken.span, &used.span);
                }
            }
        }
    }

    fn record_consumed_actor_state(&mut self, fields: &[FieldDecl], consumer: &str) {
        for field in fields {
            let Some(consumed_at) = self
                .env
                .lookup_ref(field.name)
                .and_then(|binding| binding.consumed_at.clone())
            else {
                continue;
            };
            let ty = self.resolve_type_expr(&field.ty);
            if matches!(self.element_value_facts(&ty), Ok((_, clone)) if clone != crate::CloneKind::None)
            {
                continue;
            }
            self.actor_consumed_state
                .entry(field.name.to_string())
                .or_insert_with(|| (consumer.to_string(), consumed_at));
        }
    }

    /// Bind actor fields as writable regardless of declared mutability.
    ///
    /// `init() { }` is the actor's constructor: it must be able to assign
    /// `let` fields their initial values, so the immutable-field rule does
    /// not apply inside the init body.
    pub(super) fn bind_actor_fields_for_init(&mut self, fields: &[FieldDecl]) {
        for (index, field) in fields.iter().enumerate() {
            let field_ty = self.resolve_type_expr(&field.ty);
            let deferred = self
                .current_actor_fields
                .iter()
                .any(|info| info.name == field.name.name.as_str() && info.deferred);
            if deferred {
                self.env.define_deferred_field(field.name, field_ty);
            } else {
                self.env.define(field.name, field_ty, true);
            }
            self.record_actor_field_binding(field, index);
        }
    }

    /// Every deferred field must hold a value when init finishes normally:
    /// a normal exit publishes the state to the actor.
    pub(super) fn require_deferred_fields_initialized(&mut self, exit: &str) {
        let missing: Vec<_> = self
            .current_actor_fields
            .iter()
            .filter(|field| {
                field.deferred
                    && self
                        .env
                        .deferred_field_uninitialized(Ident::new(&field.name))
            })
            .map(|field| (field.name.clone(), field.decl_span.clone()))
            .collect();
        for (name, decl_span) in missing {
            self.report_error(
                TypeErrorKind::ActorFieldUninitialized,
                &decl_span,
                format!(
                    "`init` can {exit} without initializing state \
                     field `{name}`; assign it on every path before init finishes"
                ),
            );
        }
    }

    /// A plain actor method binds every state field as initialized, so `init`
    /// may call one only after every deferred field holds a value.
    pub(super) fn require_deferred_fields_initialized_for_call(
        &mut self,
        method_key: &str,
        span: &Span,
    ) {
        let missing: Vec<_> = self
            .current_actor_fields
            .iter()
            .filter(|field| {
                field.deferred
                    && self
                        .env
                        .deferred_field_uninitialized(Ident::new(&field.name))
            })
            .map(|field| field.name.clone())
            .collect();
        let method = method_key.rsplit("::").next().unwrap_or(method_key);
        for name in missing {
            self.report_error(
                TypeErrorKind::ActorFieldUninitialized,
                span,
                format!(
                    "`init` calls `{method}` before initializing \
                     state field `{name}`; assign it first"
                ),
            );
        }
    }

    /// A branch or loop join left a deferred field initialized on some paths
    /// only. Every arm must initialize it, or none may.
    pub(super) fn report_deferred_init_conflicts(
        &mut self,
        conflicts: &[crate::env::TypeBindingId],
    ) {
        if conflicts.is_empty() {
            return;
        }
        let conflicting: Vec<_> = self
            .current_actor_fields
            .iter()
            .filter(|field| {
                field.deferred
                    && self
                        .env
                        .deferred_field_id(Ident::new(&field.name))
                        .is_some_and(|id| conflicts.contains(&id))
            })
            .map(|field| (field.name.clone(), field.decl_span.clone()))
            .collect();
        for (name, decl_span) in conflicting {
            self.report_error(
                TypeErrorKind::ActorFieldConditionalInit,
                &decl_span,
                format!(
                    "state field `{name}` is initialized on \
                     only some paths of a branch or loop in `init`; initialize it in every \
                     arm, or before the branch"
                ),
            );
        }
    }

    pub(super) fn deferred_local_initializer(
        binding: &crate::env::Binding,
    ) -> Option<&'static str> {
        if binding.is_mutable {
            match &binding.ty {
                Ty::I8
                | Ty::I16
                | Ty::I32
                | Ty::I64
                | Ty::U8
                | Ty::U16
                | Ty::U32
                | Ty::U64
                | Ty::Isize
                | Ty::Usize => Some("0"),
                Ty::F32 | Ty::F64 => Some("0.0"),
                Ty::Bool => Some("false"),
                Ty::String => Some("\"\""),
                Ty::Bytes => Some("bytes.new()"),
                Ty::Duration => Some("0ns"),
                Ty::Named {
                    head: crate::TypeHead::Builtin(crate::BuiltinType::Vec),
                    ..
                } => Some("[]"),
                Ty::Named {
                    head: crate::TypeHead::Builtin(crate::BuiltinType::HashMap),
                    ..
                } => Some("HashMap.new()"),
                Ty::Named {
                    head: crate::TypeHead::Builtin(crate::BuiltinType::HashSet),
                    ..
                } => Some("HashSet.new()"),
                Ty::Named {
                    head: crate::TypeHead::Builtin(crate::BuiltinType::Option),
                    ..
                } => Some("Option.None"),
                _ => None,
            }
        } else {
            None
        }
    }

    pub(super) fn deferred_local_fixes(
        binding: &crate::env::Binding,
    ) -> Vec<hew_parser::diagnostic::DiagnosticFix> {
        binding
            .declaration
            .as_ref()
            .and_then(|decl| decl.initializer_site)
            .zip(Self::deferred_local_initializer(binding))
            .map(|(position, value)| {
                hew_parser::diagnostic::DiagnosticFix::replace(
                    format!("Initialize with `{value}`"),
                    position..position,
                    format!(" = {value}"),
                    hew_parser::diagnostic::Applicability::MaybeIncorrect,
                )
            })
            .into_iter()
            .collect()
    }

    pub(super) fn deferred_local_suggestions(
        name: &str,
        binding: &crate::env::Binding,
    ) -> Vec<String> {
        let initializer = Self::deferred_local_initializer(binding);
        initializer.map_or_else(
            || {
                vec![format!(
                    "assign `{name}` on every reaching path before reading it"
                )]
            },
            |value| vec![format!("initialize `{name}` with `{value}`")],
        )
    }

    pub(super) fn report_local_init_conflicts(
        &mut self,
        conflicts: &[crate::env::TypeBindingId],
        span: &Span,
    ) {
        for (name, binding) in self.env.initialization_conflicts(conflicts) {
            if binding.origin != crate::env::BindingOrigin::Local {
                continue;
            }
            let mut error = TypeError::new(TypeErrorKind::LocalConditionalInit, span.clone(),
                format!("E_LOCAL_CONDITIONAL_INIT: local `{name}` is initialized on only some reaching paths; initialize it in every arm or before the branch"));
            error.suggestions = Self::deferred_local_suggestions(&name, &binding);
            error.fixes = Self::deferred_local_fixes(&binding);
            if let Some(declaration) = binding.def_span {
                error = error.with_note(declaration, "binding declared without a value here");
            }
            self.errors.push(error);
        }
    }

    /// Close the innermost loop boundary. Reports deferred fields whose
    /// initialization differs between its entry and its exits, and values an
    /// iteration consumes that the next iteration uses again. `body_ty` is
    /// the checked body's type: a `!` body never reaches its back edge.
    pub(super) fn exit_loop_checked(&mut self, body_ty: &Ty) {
        let exit = self.env.exit_loop(!Self::arm_skips_join(body_ty));
        self.record_join_cleanup_effects(&exit.cleanup);
        self.loop_value_candidates.extend(exit.value_candidates);
        self.report_deferred_init_conflicts(&exit.deferred_init_conflicts);
        self.report_loop_carried_moves(&exit.carried_moves);
    }

    /// Type-check an actor's `init()` block. The init body runs once when
    /// the actor is spawned and has access to actor fields (bare names)
    /// and init parameters, but not to receive fn parameters.
    pub(super) fn check_actor_init(
        &mut self,
        actor_name: &str,
        init: &ActorInit,
        fields: &[FieldDecl],
    ) {
        self.env.push_scope();

        let qualified_name = format!("{actor_name}::init");
        let prev_function = self.current_function.take();
        self.current_function = Some(qualified_name.clone());
        let previous_effect_body = self.enter_named_effect_body(&format!("{actor_name}::<init>"));

        // Bind actor fields directly in scope (bare field access, all
        // writable in the init body — init is where `let` fields receive
        // their initial values). Hew uses bare names, not `self.field`.
        self.bind_actor_fields_for_init(fields);

        // Push a separate scope for parameters so shadowing checks can
        // detect collisions with actor field names in the outer scope,
        // exactly as `check_receive_fn` does: an init parameter
        // named like a field is refused, not a silent alias for it.
        self.env.push_scope();

        for p in &init.params {
            self.check_shadowing(p.name, &p.ty.1);
            let ty = self.resolve_annotation_with_holes(
                &p.ty,
                format!("init parameter `{}` of actor `{actor_name}`", p.name),
            );
            self.env
                .define_param_with_span(p.name, ty, p.is_mutable, p.name_span.clone());
            self.record_local_resolution(p.name, &p.name_span);
        }

        // Init returns unit — no meaningful return type
        self.current_return_type = Some(Ty::Unit);
        let previous_init = std::mem::replace(&mut self.checking_actor_init, true);
        let body_ty = self.check_block(&init.body, None);
        self.checking_actor_init = previous_init;
        if !matches!(body_ty, Ty::Never) {
            self.require_deferred_fields_initialized("finish");
        }
        self.current_return_type = None;

        self.effect_graph.current_body = previous_effect_body;
        self.current_function = prev_function;
        self.env.pop_scope(); // params scope
        self.reject_unplugged_actor_state_fields(fields, Some("init"), &body_ty);
        self.env.pop_scope(); // fields scope
    }

    /// Type-check an actor lifecycle hook (`#[on(start)]` or `#[on(stop)]`).
    ///
    /// Required shape (HEW-SPEC-2026 §9.1.2 rules 2-4):
    /// - no parameters (actor fields are in scope by bare name, same as `init() { }`)
    /// - no type parameters
    /// - no `where` clause
    /// - return type `()` (omitted or explicitly unit)
    ///
    /// Hooks bind actor fields as bare names in scope with their declared
    /// mutability — `var` fields can be modified, `let` fields are
    /// read-only (only `init() { }` may assign them).
    /// Diagnostics emitted here cover both signature shape (rejected
    /// statically) and body type-checking (delegated to `check_block`).
    pub(super) fn check_lifecycle_hook(
        &mut self,
        actor_name: &str,
        hook: &FnDecl,
        hook_kind: &str,
        fields: &[FieldDecl],
    ) {
        self.reject_hook_modifier_set(actor_name, hook, hook_kind);
        if let Some(rt) = &hook.return_type {
            // Only `()` is permitted; reject any explicit return type.
            // `resolve_type_expr` returns `Ty::Unit` for the unit type
            // and anything else for everything else.
            let ty = self.resolve_type_expr(rt);
            if !matches!(ty, Ty::Unit) {
                self.errors.push(TypeError::new(
                    TypeErrorKind::HookSignature,
                    rt.1.clone(),
                    format!(
                        "lifecycle hook `#[{hook_kind}]` on `{actor_name}.{}` must \
                         return `()`. Remove the return annotation and any returned value",
                        hook.name
                    ),
                ));
            }
        }

        // Parameter shape: hooks take no explicit parameters. Hew actor
        // methods bind actor fields as bare names in scope (mirroring
        // `init() { }`); a hook reaches into mutable actor state the same
        // way. Reject any parameter list — the user's intent is almost
        // certainly to use a `self`-style receiver, which is not how
        // Hew actor methods work.
        if !hook.params.is_empty() {
            self.errors.push(TypeError::new(
                TypeErrorKind::HookSignature,
                hook.decl_span.clone(),
                format!(
                    "lifecycle hook `#[{hook_kind}]` on `{actor_name}.{}` must take \
                     no parameters. Actor fields are in scope by bare name (see \
                     `init() {{ }}` for the same convention)",
                    hook.name
                ),
            ));
        }

        // ── Body checking ───────────────────────────────────────────────
        let prev_actor_handler_context = self.in_actor_handler_context;
        self.in_actor_handler_context = true;
        self.env.push_scope();

        let qualified_name = format!("{actor_name}::{}", hook.name);
        let prev_function = self.current_function.take();
        self.current_function = Some(qualified_name.clone());
        let previous_effect_body = self.enter_named_effect_body(&qualified_name);

        // Bind actor fields directly in scope as bare names with their
        // declared mutability (`var` writable, `let` read-only).
        self.bind_actor_fields(fields);

        self.current_return_type = Some(Ty::Unit);
        let body_ty = self.check_block(&hook.body, None);
        self.current_return_type = None;
        self.in_actor_handler_context = prev_actor_handler_context;

        self.effect_graph.current_body = previous_effect_body;
        self.current_function = prev_function;
        self.reject_unplugged_actor_state_fields(fields, Some(hook.name.name.as_str()), &body_ty);
        self.env.pop_scope();
    }

    /// Lifecycle hooks cannot introduce generic parameters or bounds.
    fn reject_hook_modifier_set(&mut self, actor_name: &str, hook: &FnDecl, hook_kind: &str) {
        if hook.type_params.as_ref().is_some_and(|tps| !tps.is_empty()) {
            self.errors.push(TypeError::new(
                TypeErrorKind::HookSignature,
                hook.decl_span.clone(),
                format!(
                    "lifecycle hook `#[{hook_kind}]` on `{actor_name}.{}` cannot \
                     have type parameters",
                    hook.name
                ),
            ));
        }
        if hook.where_clause.is_some() {
            self.errors.push(TypeError::new(
                TypeErrorKind::HookSignature,
                hook.decl_span.clone(),
                format!(
                    "lifecycle hook `#[{hook_kind}]` on `{actor_name}.{}` cannot \
                     have a `where` clause",
                    hook.name
                ),
            ));
        }
    }

    /// Validate the parameter list of a `#[on(crash)]` hook: exactly one
    /// parameter typed `CrashInfo`.  Diagnostics live here rather than in
    /// `check_crash_hook` to keep that entry under the clippy line limit.
    fn check_crash_hook_param(&mut self, actor_name: &str, hook: &FnDecl, hook_kind: &str) {
        match hook.params.as_slice() {
            [p] => {
                let pty = self.resolve_type_expr(&p.ty);
                let is_crash_info = is_canonical_std_named_type(
                    &pty,
                    crate::BuiltinType::CrashInfo,
                    "std.failure.CrashInfo",
                );
                if !is_crash_info {
                    self.errors.push(TypeError::new(
                        TypeErrorKind::HookSignature,
                        p.ty.1.clone(),
                        format!(
                            "lifecycle hook `#[{hook_kind}]` on `{actor_name}.{}` parameter \
                             must have type `CrashInfo` (from `std.failure`)",
                            hook.name
                        ),
                    ));
                }
            }
            other => {
                self.errors.push(TypeError::new(
                    TypeErrorKind::HookSignature,
                    hook.decl_span.clone(),
                    format!(
                        "lifecycle hook `#[{hook_kind}]` on `{actor_name}.{}` must take \
                         exactly one parameter `info: CrashInfo`; got {} parameter(s)",
                        hook.name,
                        other.len()
                    ),
                ));
            }
        }
    }

    /// Validate and resolve the declared return type of a `#[on(crash)]`
    /// hook.  Returns the resolved `Ty` (falling back to a bare
    /// `Ty::Named("CrashAction")` when the user omitted the return type)
    /// so the body checker has a target type for the trailing expression.
    fn check_crash_hook_return_type(
        &mut self,
        actor_name: &str,
        hook: &FnDecl,
        hook_kind: &str,
    ) -> Ty {
        if let Some(rt) = &hook.return_type {
            let ty = self.resolve_type_expr(rt);
            if !is_canonical_std_named_type(
                &ty,
                crate::BuiltinType::CrashAction,
                "std.failure.CrashAction",
            ) {
                self.errors.push(TypeError::new(
                    TypeErrorKind::HookSignature,
                    rt.1.clone(),
                    format!(
                        "lifecycle hook `#[{hook_kind}]` on `{actor_name}.{}` must \
                         return `CrashAction` (from `std.failure`)",
                        hook.name
                    ),
                ));
            }
            ty
        } else {
            self.errors.push(TypeError::new(
                TypeErrorKind::HookSignature,
                hook.decl_span.clone(),
                format!(
                    "lifecycle hook `#[{hook_kind}]` on `{actor_name}.{}` must declare \
                     a return type of `CrashAction` (from `std.failure`)",
                    hook.name
                ),
            ));
            crate::builtin_enums::monomorphic_builtin_enum_ty("CrashAction")
                .expect("generated builtin enum catalog must contain CrashAction")
        }
    }

    pub(super) fn check_crash_hook(
        &mut self,
        actor_name: &str,
        hook: &FnDecl,
        fields: &[FieldDecl],
    ) {
        let hook_kind = "on(crash)";

        self.reject_hook_modifier_set(actor_name, hook, hook_kind);
        self.check_crash_hook_param(actor_name, hook, hook_kind);
        let return_ty = self.check_crash_hook_return_type(actor_name, hook, hook_kind);

        // ── Body checking ───────────────────────────────────────────────
        let prev_actor_handler_context = self.in_actor_handler_context;
        self.in_actor_handler_context = true;
        self.env.push_scope();

        let qualified_name = format!("{actor_name}::{}", hook.name);
        let previous_effect_body = self.enter_crash_hook_body(&qualified_name);
        let prev_function = self.current_function.take();
        self.current_function = Some(qualified_name);

        // Bind actor fields as bare names (declared mutability), then the
        // `info` parameter on top of them.  Field-shadowing by the param
        // name is intentionally permitted — same precedent as `init` and
        // receive fn parameters (HEW-SPEC-2026 §9.1.1).
        self.bind_actor_fields(fields);
        self.crash_hook_consumed_fields = fields
            .iter()
            .filter(|field| {
                self.actor_consumed_state
                    .contains_key(field.name.name.as_str())
            })
            .filter_map(|field| {
                let binding = self.env.lookup_ref(field.name)?;
                Some((binding.id, field.name.to_string()))
            })
            .collect();
        if let Some(p) = hook.params.first() {
            let pty = self.resolve_type_expr(&p.ty);
            self.env
                .define_param_with_span(p.name, pty, p.is_mutable, p.name_span.clone());
            self.record_local_resolution(p.name, &p.name_span);
        }

        self.current_return_type = Some(return_ty.clone());
        let block_expected =
            (!matches!(self.subst.resolve(&return_ty), Ty::Error)).then_some(&return_ty);
        let body_ty = self.check_block(&hook.body, block_expected);
        self.record_scope_cleanup_effects();
        self.effect_graph.current_body = previous_effect_body;
        self.crash_hook_consumed_fields.clear();
        self.current_return_type = None;
        self.in_actor_handler_context = prev_actor_handler_context;

        self.current_function = prev_function;
        self.reject_unplugged_actor_state_fields(fields, None, &body_ty);
        self.env.pop_scope();
    }

    /// Validate a `#[on(link)]` linked-actor end hook.
    ///
    /// Fires when an actor THIS actor is linked to crashes/exits, delivering a
    /// typed `CrashNotification { target, kind }`. Mirrors `#[on(crash)]`'s
    /// attribute shape (one typed payload param) but, unlike crash, returns
    /// `()` — an exit hook reacts (log / re-establish a link / drop work), it
    /// does not steer a restart decision. The signature is
    /// `fn on_exit(note: CrashNotification)`.
    pub(super) fn check_exit_hook(
        &mut self,
        actor_name: &str,
        hook: &FnDecl,
        fields: &[FieldDecl],
    ) {
        let hook_kind = "on(link)";

        self.reject_hook_modifier_set(actor_name, hook, hook_kind);

        // Param: exactly one canonical `note: CrashNotification`. Match either
        // the compiler discriminator or the exact source-owned std identity:
        // the module graph resolves the declaration to
        // `std.failure.CrashNotification` without a builtin marker, while an
        // unrelated user type can share the short name.
        match hook.params.as_slice() {
            [p] => {
                let pty = self.resolve_type_expr(&p.ty);
                let is_crash_notification =
                    is_canonical_lifecycle_source_type(&pty, "std.failure.CrashNotification");
                if !is_crash_notification && !matches!(pty, Ty::Error) {
                    self.errors.push(TypeError::new(
                        TypeErrorKind::HookSignature,
                        p.ty.1.clone(),
                        format!(
                            "lifecycle hook `#[{hook_kind}]` on `{actor_name}.{}` parameter \
                             must have type `CrashNotification` (from `std.failure`)",
                            hook.name
                        ),
                    ));
                }
            }
            other => {
                self.errors.push(TypeError::new(
                    TypeErrorKind::HookSignature,
                    hook.decl_span.clone(),
                    format!(
                        "lifecycle hook `#[{hook_kind}]` on `{actor_name}.{}` must take \
                         exactly one parameter `note: CrashNotification`; got {} parameter(s)",
                        hook.name,
                        other.len()
                    ),
                ));
            }
        }

        // Return type: `()`. Reject a declared non-unit return.
        if let Some(rt) = &hook.return_type {
            let ty = self.resolve_type_expr(rt);
            if !matches!(ty, Ty::Unit) {
                self.errors.push(TypeError::new(
                    TypeErrorKind::HookSignature,
                    rt.1.clone(),
                    format!(
                        "lifecycle hook `#[{hook_kind}]` on `{actor_name}.{}` must return `()`; \
                         an exit hook reacts to a peer's failure, it does not return a value",
                        hook.name
                    ),
                ));
            }
        }

        // ── Body checking ───────────────────────────────────────────────
        let prev_actor_handler_context = self.in_actor_handler_context;
        self.in_actor_handler_context = true;
        self.env.push_scope();

        let qualified_name = format!("{actor_name}::{}", hook.name);
        let prev_function = self.current_function.take();
        self.current_function = Some(qualified_name.clone());
        let previous_effect_body = self.enter_named_effect_body(&qualified_name);

        self.bind_actor_fields(fields);
        if let Some(p) = hook.params.first() {
            let pty = self.resolve_type_expr(&p.ty);
            self.env
                .define_param_with_span(p.name, pty, p.is_mutable, p.name_span.clone());
            self.record_local_resolution(p.name, &p.name_span);
        }

        self.current_return_type = Some(Ty::Unit);
        let body_ty = self.check_block(&hook.body, None);
        self.current_return_type = None;
        self.in_actor_handler_context = prev_actor_handler_context;

        self.effect_graph.current_body = previous_effect_body;
        self.current_function = prev_function;
        self.reject_unplugged_actor_state_fields(fields, Some(hook.name.name.as_str()), &body_ty);
        self.env.pop_scope();
    }

    /// Validate a typed monitor DOWN hook.
    pub(super) fn check_down_hook(
        &mut self,
        actor_name: &str,
        hook: &FnDecl,
        fields: &[FieldDecl],
    ) {
        let hook_kind = "on(down)";
        self.reject_hook_modifier_set(actor_name, hook, hook_kind);

        match hook.params.as_slice() {
            [p] => {
                let pty = self.resolve_type_expr(&p.ty);
                let is_down_notification =
                    is_canonical_lifecycle_source_type(&pty, "std.link_monitor.DownNotification");
                if !is_down_notification && !matches!(pty, Ty::Error) {
                    self.errors.push(TypeError::new(
                        TypeErrorKind::HookSignature,
                        p.ty.1.clone(),
                        format!(
                            "lifecycle hook `#[{hook_kind}]` on `{actor_name}.{}` parameter \
                             must have type `DownNotification` (from `std.link_monitor`)",
                            hook.name
                        ),
                    ));
                }
            }
            other => {
                self.errors.push(TypeError::new(
                    TypeErrorKind::HookSignature,
                    hook.decl_span.clone(),
                    format!(
                        "lifecycle hook `#[{hook_kind}]` on `{actor_name}.{}` must take \
                         exactly one parameter `note: DownNotification`; got {} parameter(s)",
                        hook.name,
                        other.len()
                    ),
                ));
            }
        }

        if let Some(rt) = &hook.return_type {
            let ty = self.resolve_type_expr(rt);
            if !matches!(ty, Ty::Unit) {
                self.errors.push(TypeError::new(
                    TypeErrorKind::HookSignature,
                    rt.1.clone(),
                    format!(
                        "lifecycle hook `#[{hook_kind}]` on `{actor_name}.{}` must return `()`",
                        hook.name
                    ),
                ));
            }
        }

        let prev_actor_handler_context = self.in_actor_handler_context;
        self.in_actor_handler_context = true;
        self.env.push_scope();
        let qualified_name = format!("{actor_name}::{}", hook.name);
        let prev_function = self.current_function.take();
        self.current_function = Some(qualified_name.clone());
        let previous_effect_body = self.enter_named_effect_body(&qualified_name);
        self.bind_actor_fields(fields);
        if let Some(p) = hook.params.first() {
            let pty = self.resolve_type_expr(&p.ty);
            self.env
                .define_param_with_span(p.name, pty, p.is_mutable, p.name_span.clone());
            self.record_local_resolution(p.name, &p.name_span);
        }
        self.current_return_type = Some(Ty::Unit);
        let body_ty = self.check_block(&hook.body, None);
        self.current_return_type = None;
        self.in_actor_handler_context = prev_actor_handler_context;
        self.effect_graph.current_body = previous_effect_body;
        self.current_function = prev_function;
        self.reject_unplugged_actor_state_fields(fields, Some(hook.name.name.as_str()), &body_ty);
        self.env.pop_scope();
    }

    fn validate_receive_attributes(&mut self, rf: &ReceiveFnDecl) {
        for attr in &rf.attributes {
            // Direct checker clients can supply a program without macro expansion.
            if attr.name == "wire" && !attr.args.is_empty() {
                self.errors.push(TypeError::new(
                    TypeErrorKind::AttributeArgument,
                    attr.span.clone(),
                    "remove the arguments from `#[wire]` on a receive function",
                ));
            } else if !hew_parser::is_valid_receive_attribute(attr.name.as_str()) {
                self.errors.push(TypeError::new(
                    TypeErrorKind::UnknownAttribute {
                        name: attr.name.clone(),
                    },
                    attr.span.clone(),
                    format!(
                        "remove `#[{}]` from receive function `{}`",
                        attr.name, rf.name
                    ),
                ));
            }
        }
    }

    /// Validate `#[every(duration)]` attributes on a receive fn.
    pub(super) fn validate_every_attribute(&mut self, rf: &ReceiveFnDecl) {
        self.validate_receive_attributes(rf);
        let every_attrs: Vec<_> = rf.attributes.iter().filter(|a| a.name == "every").collect();
        if every_attrs.is_empty() {
            return;
        }

        if every_attrs.len() > 1 {
            self.errors.push(TypeError::new(
                TypeErrorKind::AttributeArgument,
                every_attrs[1].span.clone(),
                format!(
                    "receive fn `{}` has multiple `#[every]` attributes. Keep one interval",
                    rf.name
                ),
            ));
            return;
        }

        let attr = every_attrs[0];

        // Must have exactly one duration argument.
        if attr.args.len() != 1 {
            self.errors.push(TypeError::new(
                TypeErrorKind::AttributeArgument,
                attr.span.clone(),
                format!(
                    "`#[every]` requires one duration, as in `#[every(5s)]`. Found {} arguments",
                    attr.args.len()
                ),
            ));
            return;
        }

        match &attr.args[0] {
            AttributeArg::Duration(ns) => {
                if *ns <= 0 {
                    self.errors.push(TypeError::new(
                        TypeErrorKind::InvalidDuration,
                        attr.span.clone(),
                        "#[every] duration must be positive",
                    ));
                }
            }
            _ => {
                self.errors.push(TypeError::new(
                    TypeErrorKind::InvalidDuration,
                    attr.span.clone(),
                    "`#[every]` takes a duration, as in `#[every(100ms)]`",
                ));
            }
        }

        // Periodic handlers must not have parameters (they receive no message payload).
        if !rf.params.is_empty() {
            self.errors.push(TypeError::new(
                TypeErrorKind::EverySignature,
                rf.span.clone(),
                format!(
                    "#[every] receive fn `{}` must not have parameters; periodic handlers are called automatically with no arguments",
                    rf.name
                ),
            ));
        }

        // Periodic handlers must not have a return type (fire-and-forget).
        if rf.return_type.is_some() {
            self.errors.push(TypeError::new(
                TypeErrorKind::EverySignature,
                rf.span.clone(),
                format!(
                    "#[every] receive fn `{}` must not have a return type; periodic handlers are fire-and-forget",
                    rf.name
                ),
            ));
        }

        // Periodic handlers must not be generators. Generator receive fns
        // have no dispatchable MIR body (`lower_actor_handler_layouts` skips
        // them), so a periodic timer could never deliver a tick to one —
        // reject at check time rather than arm a message no handler accepts.
        if rf.is_generator {
            self.errors.push(TypeError::new(
                TypeErrorKind::EverySignature,
                rf.span.clone(),
                format!(
                    "#[every] receive fn `{}` must not be a generator; periodic handlers are plain fire-and-forget receive fns",
                    rf.name
                ),
            ));
        }
    }

    /// Reject an opaque handle type used as a receive-fn (actor message)
    /// parameter, directly or nested inside a record/enum/tuple payload.
    ///
    /// Opaque representations need a supported local transfer layout.
    /// Canonical encoding values have owned layouts and Send facts; their
    /// local messages use those layouts. Remote serializability is checked
    /// independently at the wire boundary.
    fn reject_opaque_message_payload(&mut self, ty: &Ty, param_span: &Span, handler: &str) {
        let Some(opaque_name) = self.ty_message_payload_contains_opaque(ty) else {
            return;
        };
        self.report_error(
            TypeErrorKind::OpaqueMessagePayload {
                type_name: opaque_name.clone(),
                handler: handler.to_string(),
            },
            param_span,
            format!(
                "opaque type `{opaque_name}` has no supported actor message \
                 transfer layout. Open or construct the handle locally inside \
                 the handler instead \
                 [E_OPAQUE_MESSAGE_PAYLOAD]"
            ),
        );
    }

    /// The object's bounds must prove that every concrete value stored
    /// behind the erased type may cross the actor boundary.
    fn reject_dyn_message_type(&mut self, ty: &Ty, span: &Span) {
        if !ty.contains_trait_object() || self.type_is_send(ty) {
            return;
        }
        self.report_error_with_suggestions(
            TypeErrorKind::InvalidSend,
            span,
            format!(
                "E_DYN_NOT_SEND: `{}` cannot cross an actor boundary without a `Send` guarantee",
                ty.user_facing()
            ),
            vec![
                "add the built-in `Send` bound to the trait object, as in `dyn (Trait + Send)`"
                    .to_string(),
            ],
        );
    }

    /// Whether a handler's declaration is refused for carrying `ty`. A message
    /// leaves its sender's heap, so a parameter or reply that is not `Send`
    /// would make a handler nobody can call. A type parameter is judged where
    /// the actor is instantiated, and a generator at the call, which knows
    /// what it captures.
    pub(in crate::check) fn message_type_is_refused(&self, ty: &Ty) -> bool {
        fn undecided(ty: &Ty) -> bool {
            matches!(
                ty,
                Ty::Error
                    | Ty::Var(_)
                    | Ty::Named {
                        head: crate::TypeHead::Param(_),
                        ..
                    }
            ) || ty.any_child(&undecided)
        }
        let ty = self.subst.resolve(ty);
        !undecided(&ty) && !ty.contains_generator() && !self.type_is_send(&ty)
    }

    fn reject_unsendable_message_type(&mut self, ty: &Ty, span: &Span) {
        if !self.message_type_is_refused(ty) {
            return;
        }
        let ty = self.subst.resolve(ty);
        self.report_error_with_suggestions(
            TypeErrorKind::InvalidSend,
            span,
            format!(
                "`{}` cannot be part of a message: type is not Send",
                ty.user_facing()
            ),
            vec![
                "send the value it holds, or keep it in one actor's state and message that actor"
                    .to_string(),
            ],
        );
    }

    #[expect(
        clippy::too_many_lines,
        reason = "receive body checking establishes actor and callable contexts"
    )]
    pub(super) fn check_receive_fn(
        &mut self,
        actor_name: &str,
        rf: &ReceiveFnDecl,
        fields: &[FieldDecl],
        signature_only: bool,
    ) {
        if rf.type_params.as_ref().is_some_and(|tp| !tp.is_empty()) {
            self.report_error_with_suggestions(
                TypeErrorKind::GenericHandler,
                &rf.span,
                format!(
                    "`receive fn {}` cannot have type parameters of its own; \
                     a message has one fixed type",
                    rf.name
                ),
                vec![format!(
                    "put the parameter on the actor, as in `actor {}<T>`, or write the \
                     message's type",
                    crate::short_name(actor_name)
                )],
            );
        }
        // Validate #[every(duration)] attribute if present.
        self.validate_every_attribute(rf);
        self.actor_handler_state_guards.insert(
            SpanKey::in_module(&rf.span, self.current_module_idx),
            ActorStateGuard::Exclusive,
        );

        let prev_in_receive_fn = self.in_receive_fn;
        self.in_receive_fn = true;
        let prev_actor_handler_context = self.in_actor_handler_context;
        self.in_actor_handler_context = true;
        self.env.push_scope();

        // Set current_function so calls within this receive fn are recorded
        // in the call graph (enables dead-code reachability analysis).
        let qualified_name = format!("{}::{}", actor_name, rf.name);
        let prev_function = self.current_function.take();
        self.current_function = Some(qualified_name.clone());
        let declaration = self
            .current_actor_type
            .as_ref()
            .and_then(Ty::head)
            .and_then(|head| {
                self.actor_member(
                    head,
                    rf.name.name.as_str(),
                    crate::DeclarationKind::ActorReceive,
                )
            });
        let effect_body = declaration.map(super::effects::EffectBody::Declaration);
        let previous_effect_body =
            std::mem::replace(&mut self.effect_graph.current_body, effect_body.clone());
        if let Some(body) = effect_body {
            if rf.attributes.iter().any(|attr| attr.name == "nowait") {
                self.require_no_wait(
                    body.clone(),
                    &rf.span,
                    super::effects::MethodContract::Nowait,
                );
            }
            self.effect_graph.bodies.entry(body).or_default();
        }

        let mut generic_bindings = rustc_hash::FxHashMap::default();
        for parameter in
            self.source_parameter_heads(rf.type_params.as_deref().unwrap_or_default(), &rf.span)
        {
            generic_bindings.insert(parameter.spelling.to_string(), Ty::param(parameter));
        }
        if !generic_bindings.is_empty() {
            self.generic_ctx.push(generic_bindings);
        }

        // Bind actor fields directly in scope (bare field access).
        self.bind_actor_fields(fields);

        // Push a separate scope for parameters so shadowing checks can
        // detect collisions with actor field names in the outer scope.
        self.env.push_scope();

        for p in &rf.params {
            self.check_shadowing(p.name, &p.name_span);
            let ty = self.resolve_type_expr(&p.ty);
            let reported = self.errors.len();
            self.require_actor_callable_send(&ty, &p.ty.1);
            self.reject_opaque_message_payload(&ty, &p.ty.1, &qualified_name);
            self.reject_dyn_message_type(&ty, &p.ty.1);
            if self.errors.len() == reported {
                self.reject_unsendable_message_type(&ty, &p.ty.1);
            }
            self.env
                .define_param_with_span(p.name, ty, p.is_mutable, p.name_span.clone());
            self.record_local_resolution(p.name, &p.name_span);
            self.record_callable_formal_candidate(p.name);
            // The receiving handler owns the delivered message. Its fields
            // may move out of an aggregate parameter just as they may from a
            // local owner; ordinary function parameters retain borrow semantics.
            if p.is_consume {
                self.env.set_parameter_consume(p.name, true);
            } else {
                self.env.set_parameter_consume_implied(p.name);
            }
        }

        // The producer sees its own error E. Only the caller sees the
        // protocol envelope ActorError<E> recorded in the signature.
        let declared_ret = declaration
            .filter(|_| !rf.is_generator)
            .and_then(|id| self.fn_sigs.get(&id))
            .map(|sig| &sig.return_type)
            .cloned()
            .unwrap_or_else(|| {
                rf.return_type
                    .as_ref()
                    .map_or(Ty::Unit, |ty| self.resolve_type_expr(ty))
            });
        if let Some((_, return_span)) = &rf.return_type {
            let reported = self.errors.len();
            self.reject_dyn_message_type(&declared_ret, return_span);
            if self.errors.len() == reported {
                self.reject_unsendable_message_type(&declared_ret, return_span);
            }
        }
        // A `fails` handler spells failure exactly as every `fails` fn does:
        // `return error e`, `?`, and a bare success tail the compiler wraps.
        // The body is checked against the success type, and the declared
        // `Result` stays in `current_return_type` for `return` and `?`.
        // A failing stream handler's edge is its item type's error, as a
        // failing `gen fn`'s is.
        let edge = failure_edge(rf.return_type.as_ref(), &declared_ret);
        let prev_failure_edge = std::mem::replace(&mut self.current_failure_edge, edge);
        let expected_ret = if rf.is_generator {
            Ty::Unit
        } else if self.current_failure_edge.is_some() {
            declared_ret
                .as_result()
                .map_or(Ty::Error, |(success, _)| success.clone())
        } else {
            declared_ret.clone()
        };
        // Store the type that drives `yield`/`return` checking inside the body.
        // For a `receive gen fn` the declared `-> T` is the yield element type;
        // the body falls off the end with Unit, so the handler value is
        // `Generator<Yield = T, Return = Unit>`. Shape `current_return_type` as
        // that generator type — exactly like a standalone `gen fn`
        // (`check_fn_decl`) — so `Stmt::Return` extracts the Unit Return
        // component (rejecting `return <T>;`, accepting bare `return;`) and
        // `synthesize_yield` extracts the `T` Yield component. Storing the bare
        // yield type instead fails open: `return <T>;` would unify against `T`
        // and a bare `return;` would be wrongly rejected.
        let current_return_type = if rf.is_generator {
            Ty::generator(declared_ret, Ty::Unit)
        } else {
            declared_ret
        };
        self.current_return_type = Some(current_return_type);
        let prev_in_generator = self.in_generator;
        self.in_generator = rf.is_generator;

        // Same as check_fn_decl: pass expected_ret so trailing literals coerce
        // correctly, but guard against Ty::Error to avoid suppressing diagnostics.
        let resolved_expected_ret = self.subst.resolve(&expected_ret);
        let block_expected = if matches!(resolved_expected_ret, Ty::Error) {
            None
        } else {
            Some(&expected_ret)
        };
        let actual = if signature_only {
            Ty::Never
        } else {
            self.check_block(&rf.body, block_expected)
        };
        if self.current_failure_edge.is_some()
            && !rf.is_generator
            && !matches!(self.subst.resolve(&actual), Ty::Never | Ty::Error)
        {
            if let Some(tail) = &rf.body.trailing_expr {
                self.tail_ok_coercions
                    .insert(SpanKey::in_module(&tail.1, self.current_module_idx));
            } else if actual == Ty::Unit {
                if let Some(annotation) = &rf.return_type {
                    self.result_return_coercions.insert(
                        SpanKey::in_module(&annotation.1, self.current_module_idx),
                        super::ResultReturnKind::Success,
                    );
                }
            }
        }
        if rf.body.trailing_expr.is_none()
            && !matches!(self.subst.resolve(&expected_ret), Ty::Error)
        {
            self.expect_type(
                &expected_ret,
                &actual,
                &(rf.body
                    .stmts
                    .last()
                    .map_or(rf.span.clone(), |(_, s)| s.clone())),
            );
        }

        if let Some(declaration) = declaration {
            self.record_declared_callable_formals(declaration, &rf.params);
        }

        self.current_failure_edge = prev_failure_edge;
        self.in_generator = prev_in_generator;
        self.in_receive_fn = prev_in_receive_fn;
        self.in_actor_handler_context = prev_actor_handler_context;
        self.current_return_type = None;
        self.current_function = prev_function;
        self.record_scope_cleanup_effects();
        self.effect_graph.current_body = previous_effect_body;
        if rf.type_params.as_ref().is_some_and(|tp| !tp.is_empty()) {
            self.generic_ctx.pop();
        }
        self.env.pop_scope(); // params scope
        self.reject_unplugged_actor_state_fields(fields, Some(rf.name.name.as_str()), &actual);
        self.env.pop_scope(); // fields scope
    }

    pub(super) fn check_const(&mut self, cd: &ConstDecl, span: &Span) {
        let def_id = self.constant_declaration(cd.name);
        if def_id.is_some_and(|id| self.checked_constants.contains(&id)) {
            return;
        }
        self.check_and_evaluate_const(cd, span, def_id, Vec::new(), false);
    }

    /// A trait's supertraits are part of its obligation: `trait Error: Display`
    /// means `impl Error for X` promises `X` renders. Report the missing impl
    /// where the promise is made, not at some later call that needs it.
    fn require_supertrait_impls(
        &mut self,
        type_name: &str,
        target: &Ty,
        trait_id: crate::DefId,
        span: &Span,
    ) {
        let type_name = if Self::is_blanket_target(target) {
            target.user_facing().to_string()
        } else {
            type_name.to_string()
        };
        let trait_display = self.defs.display(trait_id).to_string();
        let target = self.normalize_for_use(target);
        for super_trait in self.trait_closure(trait_id).into_iter().skip(1) {
            let super_display = self.defs.display(super_trait).to_string();
            // A compiler predicate supertrait holds exactly when the type
            // would satisfy it as a bound, under the impl's own bounds: the
            // call through the subtrait relies on it.
            if crate::DefTable::as_predicate(super_trait).is_some() {
                if !self.type_satisfies_bound(&target, &TraitRef::bare(super_trait)) {
                    self.report_error(
                        TypeErrorKind::BoundsNotSatisfied,
                        span,
                        format!(
                            "`impl {trait_display} for {type_name}` requires its supertrait \
                             `{super_display}`, which `{type_name}` does not satisfy"
                        ),
                    );
                }
                continue;
            }
            if self.has_trait_impl(&target, super_trait)
                || (Self::is_blanket_target(&target)
                    && self.type_satisfies_bound(&target, &TraitRef::bare(super_trait)))
            {
                continue;
            }
            self.report_error_with_suggestions(
                TypeErrorKind::BoundsNotSatisfied,
                span,
                format!(
                    "`impl {trait_display} for {type_name}` requires its supertrait \
                     `{super_display}`, which `{type_name}` does not implement"
                ),
                vec![if Self::is_blanket_target(&target) {
                    format!("add the bound `{type_name}: {super_display}`")
                } else {
                    format!("write `impl {super_display} for {type_name}` as well")
                }],
            );
        }
    }

    /// A trait default whose `where Self: ..` clause this impl's receiver
    /// does not satisfy is never callable on it; its body, checked only under
    /// that clause, is not lowered. A receiver that names the impl's own
    /// parameters may satisfy a derived predicate or a conditional impl at
    /// some arguments, and a clause on one of those parameters holds where the
    /// argument meets it, so both are decided per call instead; with no impl of
    /// a written trait for its type at all, it satisfies the clause at none.
    fn withhold_unsatisfiable_defaults(&mut self, span: &Span) {
        let Some(implementation) = self.source_impl_declaration(span) else {
            return;
        };
        for body in self.defs.default_impl_bodies_in(implementation) {
            let Some(obligations) = self
                .fn_sigs
                .get(&body)
                .map(|sig| sig.receiver_obligations.clone())
            else {
                continue;
            };
            let unsatisfied = obligations.iter().any(|obligation| {
                let subject = self.normalize_for_use(&obligation.arg);
                !self.type_satisfies_bound(&subject, &obligation.bound)
                    && (!subject.has_type_parameters()
                        || (crate::DefTable::as_predicate(obligation.bound.trait_id).is_none()
                            && !Self::is_abstract_leaf(&subject)
                            && !self.has_trait_impl(&subject, obligation.bound.trait_id)))
            });
            if unsatisfied {
                self.unavailable_default_bodies.insert(body);
            }
        }
    }

    /// Whether `bound` names the prelude `From` trait, by the same trait
    /// identity impl registration files the impl's methods under.
    fn trait_bound_is_from(&mut self, bound: &TraitBound) -> bool {
        let from = self
            .lang_items
            .get(crate::LangItem::From.key())
            .and_then(|binding| binding.trait_id);
        from.is_some() && self.resolve_trait_path(&bound.path) == from
    }

    /// Refuse an impl for a type that methods cannot be attached to yet: a
    /// function, unit or trait-object type. Returns whether it was refused.
    fn refuse_impl_receiver(&mut self, id: &ImplDecl) -> bool {
        let resolved = self.resolve_impl_target(id);
        let target = self.normalize_for_use(&resolved);
        let shown = target.user_facing().to_string();
        let (kind, record) = match &target {
            Ty::Slice(_) => ("slice types", format!("type Row {{ items: {shown}; }}")),
            Ty::Function { .. } | Ty::Closure { .. } | Ty::GenericCallable { .. } => (
                "function types",
                format!("type Callback {{ call: {shown}; }}"),
            ),
            Ty::TraitObject { .. } => (
                "trait object types",
                format!("type Holder {{ value: {shown}; }}"),
            ),
            Ty::Unit => ("the unit type", "type Marker {}".to_string()),
            _ => return false,
        };
        let (subject, action) = if id.trait_bound.is_some() {
            ("trait impls", "implement the trait for it")
        } else {
            ("impls", "write the impl for it")
        };
        self.report_error(
            TypeErrorKind::ImplReceiver,
            &id.target_type.1,
            format!(
                "{subject} for {kind} are not supported yet; declare a named record such as \
                 `{record}` and {action}"
            ),
        );
        true
    }

    /// Refuse a `From` impl the failure-edge rule cannot use: the
    /// identity conversion, a trait-object target (erasure owns that edge)
    /// and a blanket impl over a bare type parameter.
    fn check_from_impl(&mut self, id: &ImplDecl, span: &Span) {
        if !id
            .trait_bound
            .as_ref()
            .is_some_and(|bound| self.trait_bound_is_from(bound))
        {
            return;
        }
        let reason = if matches!(id.target_type.0, TypeExpr::TraitObject(_)) {
            Some("a `From` impl cannot target a trait object; erasure into `dyn Error` needs no impl")
        } else {
            let row = id.methods.iter().find_map(|method| {
                let declaration = self.impl_method_declaration(method)?;
                self.from_impls
                    .iter()
                    .position(|row| row.method == declaration)
            });
            row.and_then(|index| {
                let row = &self.from_impls[index];
                let reason = if matches!(
                    row.source,
                    Ty::Named {
                        head: crate::TypeHead::Param(_),
                        ..
                    }
                ) {
                    Some("a `From` impl cannot convert from a bare type parameter; name the source type")
                } else if row.source == row.target {
                    Some("a type converts into itself without an impl; the identity `From` is never used")
                } else {
                    None
                };
                if reason.is_some() {
                    self.from_impls.remove(index);
                }
                reason
            })
        };
        if let Some(reason) = reason {
            self.report_error(
                TypeErrorKind::FromInvalid,
                span,
                format!("{}: {reason}", TypeErrorKind::FromInvalid.as_kind_str()),
            );
        }
    }

    pub(super) fn check_impl(
        &mut self,
        id: &ImplDecl,
        span: &Span,
        requested: Option<&rustc_hash::FxHashSet<crate::DefId>>,
    ) {
        if self.source_impl_is_rejected(span) {
            return;
        }
        if Self::impl_decl_is_drop_impl(id) {
            // The registration pass already emitted the fail-closed diagnostic.
            // Do not body-check an unsupported destructor and risk cascading
            // errors after its method symbols were deliberately withheld.
            return;
        }
        let reported = self.errors.len();
        self.check_from_impl(id, span);
        if self.errors.len() == reported && self.refuse_impl_receiver(id) {
            return;
        }
        if id.target_type.0.is_impl_target() {
            // Resolve the whole target once, with the impl's parameters and
            // their bounds in scope: the bounds satisfy the target's declared
            // bounds (`impl<T: Clone> St<T>` for `St<T: Clone>`), and the
            // resolved type keeps the receiver's identity (a source `Option<T>`
            // is never rebuilt as the builtin).
            let self_ty = self.resolve_impl_target(id);
            let type_name = &match &id.target_type.0 {
                // A blanket impl's parameter can share its name with a type.
                TypeExpr::Named { path, .. } if !Self::is_blanket_target(&self_ty) => self
                    .canonical_impl_target_identity(path)
                    .unwrap_or_else(|| path.to_string()),
                _ => self.impl_target_identity(&self_ty),
            };
            let trait_id = id
                .trait_bound
                .as_ref()
                .and_then(|tb| self.resolve_trait_path(&tb.path));
            if let Some(trait_id) = trait_id {
                let bounds = self.collect_type_param_bounds(
                    id.type_params.as_ref(),
                    id.where_clause.as_ref(),
                    &mut Vec::new(),
                );
                self.current_type_param_bounds.push(bounds);
                self.require_supertrait_impls(type_name, &self_ty, trait_id, span);
                self.withhold_unsatisfiable_defaults(span);
                self.current_type_param_bounds.pop();
            }

            // Bind impl-level type params (e.g. T in `impl<T> Wrapper<T>`)
            // so method bodies can reference them.
            let mut generic_bindings = rustc_hash::FxHashMap::default();
            for parameter in
                self.source_parameter_heads(id.type_params.as_deref().unwrap_or_default(), span)
            {
                generic_bindings.insert(parameter.spelling.to_string(), Ty::param(parameter));
            }
            let pushed_generic = !generic_bindings.is_empty();
            if pushed_generic {
                self.generic_ctx.push(generic_bindings);
            }

            let prev_self_type = self.current_self_type.replace((type_name.clone(), self_ty));
            let scope_pushed = self.enter_impl_scope(id, span, Some(type_name.as_str()), true);

            for method in &id.methods {
                let declaration = self.impl_method_declaration(method);
                if let Some(requested) = requested {
                    if !declaration.is_some_and(|id| requested.contains(&id)) {
                        continue;
                    }
                } else if declaration.is_some_and(|id| self.defs.std_body(id).is_some()) {
                    // FnSig stores the receiver separately. HIR also needs
                    // the source type of the implicit Self parameter.
                    if let Some(receiver) = method.params.first().filter(|p| p.is_receiver) {
                        self.resolve_type_expr(&receiver.ty);
                    }
                    continue;
                }
                self.env.push_scope();
                // Check the body against its own declaration's signature: an
                // inherent method and trait methods of one name on one type
                // are distinct declarations (R1).
                let declaration = self
                    .impl_method_declaration_id(type_name, method, id.trait_bound.as_ref())
                    .filter(|declaration| self.fn_sigs.contains_key(declaration));
                if let Some(declaration) = declaration {
                    self.check_cleanup_contract(declaration, method);
                    if trait_id
                        .is_some_and(|id| self.is_runtime_hook(id, method.name.name.as_str()))
                    {
                        self.require_no_wait(
                            super::effects::EffectBody::Declaration(declaration),
                            &method.decl_span,
                            super::effects::MethodContract::RuntimeHook,
                        );
                    }
                }
                let previous_declaration =
                    std::mem::replace(&mut self.checking_declaration, declaration);
                let qualified = format!("{type_name}::{}", method.name);
                self.check_function_as(method, &qualified);
                self.checking_declaration = previous_declaration;
                self.env.pop_scope();
            }

            self.current_self_type = prev_self_type;
            if scope_pushed {
                self.exit_impl_scope();
            }
            if pushed_generic {
                self.generic_ctx.pop();
            }
        }
    }
}

impl Checker {
    fn check_cleanup_contract(&mut self, declaration: crate::DefId, method: &FnDecl) {
        let Some(origin) = self.fn_sigs[&declaration].impl_method.as_ref() else {
            return;
        };
        let Some(receiver) = origin.receiver.map(crate::NominalId::of_declaration) else {
            return;
        };
        let is_close = method.name.name.as_str() == "close"
            && (self.registry.is_resource(receiver)
                || self.registry.is_linear(receiver)
                || self.opaque_type_ids.contains(&receiver));
        if is_close || self.linear_abandon.get(&receiver) == Some(&declaration) {
            if origin.is_inherent {
                self.require_no_wait(
                    super::effects::EffectBody::Declaration(declaration),
                    &method.decl_span,
                    super::effects::MethodContract::ResourceClose,
                );
            } else {
                self.report_error(
                    TypeErrorKind::ResourceTraitClose,
                    &method.decl_span,
                    "a trait impl cannot supply `close` on a `#[resource]`, `#[opaque]` or `#[linear]` type. Declare `close` in an inherent impl".into(),
                );
            }
        }
    }

    fn resolve_param_binding_ty(&mut self, index: usize, param: &Param) -> (Ty, bool) {
        let is_receiver = index == 0 && param.is_receiver;
        let ty = self.resolve_type_expr(&param.ty);
        if is_receiver {
            if let Some((_, self_ty)) = &self.current_self_type {
                return (self_ty.clone(), true);
            }
        }
        (ty, is_receiver)
    }
}

/// Whether `ty` is a canonical stdlib nominal used by a lifecycle hook.
///
/// Some compilation surfaces attach the compiler builtin discriminator, while
/// module-graph resolution retains the exact source-owned identity instead.
/// Both denote the same std type; a bare or foreign same-short-name user type
/// denotes a different type and must remain rejected.
fn is_canonical_std_named_type(
    ty: &Ty,
    builtin: crate::BuiltinType,
    source_identity: &str,
) -> bool {
    matches!(
        ty,
        Ty::Named { head, args }
            if args.is_empty()
                && (head.builtin() == Some(builtin)
                    || (head.is_user() && head.registry_key() == source_identity))
    )
}

/// Lifecycle payload records are source-owned: after resolution, only their
/// canonical owner-qualified source identity proves the hook ABI.  Unlike
/// compiler-intrinsic carriers, a bare builtin discriminator is not authority
/// for these records because it has no accompanying source layout.
fn is_canonical_lifecycle_source_type(ty: &Ty, source_identity: &str) -> bool {
    matches!(
        ty,
        Ty::Named { head, args }
            if args.is_empty() && !head.is_param() && head.registry_key() == source_identity
    )
}

/// The failure edge a callable's return annotation declares: the `E` of
/// `-> T fails E`, or `None` for a value return. An annotation whose types
/// failed to resolve keeps an edge of `Ty::Error`, so its body's exits are
/// not refused a second time.
pub(super) fn failure_edge(
    annotation: Option<&hew_parser::ast::Spanned<TypeExpr>>,
    declared: &Ty,
) -> Option<Ty> {
    matches!(annotation.map(|ty| &ty.0), Some(TypeExpr::Fallible { .. })).then(|| {
        declared
            .as_result()
            .map_or(Ty::Error, |(_, error)| error.clone())
    })
}

/// The machine whose generated body `fd` is, if any.
fn machine_body_owner(fd: &FnDecl, fn_name: &str) -> Option<String> {
    matches!(
        fd.origin,
        hew_parser::ast::DeclarationOrigin::MachineStep
            | hew_parser::ast::DeclarationOrigin::MachineCompanion
    )
    .then(|| fn_name.split_once("::").map(|(owner, _)| owner.to_string()))
    .flatten()
}

const IF_WITHOUT_ELSE_HELP: &str = "an `if` without `else` produces `()` when its condition \
     is false; add an `else` branch, or end the function with a value or `return`";

/// Why a body whose declared result is not `()` produced `()`: the shape of
/// its last statement says which fix applies.
fn missing_tail_value_help(fd: &FnDecl) -> Option<String> {
    let (last, _) = fd.body.stmts.last()?;
    let help = match last {
        Stmt::If {
            else_block: None, ..
        }
        | Stmt::IfLet {
            else_body: None, ..
        }
        | Stmt::Expression((
            Expr::If {
                else_block: None, ..
            },
            _,
        )) => IF_WITHOUT_ELSE_HELP,
        Stmt::Expression((
            Expr::Binary { .. }
            | Expr::Unary { .. }
            | Expr::Clone(_)
            | Expr::Literal(_)
            | Expr::Ident(_)
            | Expr::Tuple(_)
            | Expr::Array(_)
            | Expr::Call { .. }
            | Expr::MethodCall { .. }
            | Expr::FieldAccess { .. }
            | Expr::Index { .. }
            | Expr::Cast { .. },
            _,
        )) => "the `;` after the last expression discards its value; remove the `;` to return it",
        Stmt::If { .. }
        | Stmt::IfLet { .. }
        | Stmt::Match { .. }
        | Stmt::Loop { .. }
        | Stmt::For { .. }
        | Stmt::While { .. }
        | Stmt::WhileLet { .. }
        | Stmt::Let { .. }
        | Stmt::Var { .. }
        | Stmt::Assign { .. }
        | Stmt::Defer { .. }
        | Stmt::Expression(_) => {
            "the function ends without producing a value; end it with the value to return"
        }
        Stmt::Break { .. } | Stmt::Continue { .. } | Stmt::Return(_) => return None,
    };
    Some(help.to_string())
}

#[cfg(test)]
mod lifecycle_std_identity_tests {
    use super::*;

    fn named(name: &str, builtin: Option<crate::BuiltinType>) -> Ty {
        match builtin {
            Some(builtin) => Ty::named_head(crate::TypeHead::Builtin(builtin), Vec::new()),
            None => Ty::user_for_test(name, Vec::new()),
        }
    }

    #[test]
    fn canonical_lifecycle_type_requires_marker_or_exact_source_owner() {
        let builtin = crate::BuiltinType::CrashNotification;
        let source_identity = "failure.CrashNotification";

        assert!(is_canonical_std_named_type(
            &named("CrashNotification", Some(builtin)),
            builtin,
            source_identity,
        ));
        assert!(is_canonical_std_named_type(
            &named(source_identity, None),
            builtin,
            source_identity,
        ));
        assert!(!is_canonical_std_named_type(
            &named("CrashNotification", None),
            builtin,
            source_identity,
        ));
        assert!(!is_canonical_std_named_type(
            &named("foreign.CrashNotification", None),
            builtin,
            source_identity,
        ));
    }
}
