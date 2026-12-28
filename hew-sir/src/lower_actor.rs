//! Checked actor declarations and exclusive state bindings.

use hew_types::actor_protocol::{CoalesceFallback, OverflowContract};

use crate::SirLoweringError;
use hew_hir::HirActorDecl;

use super::{
    function_source_origin, is_supported_instance_type_arg, lower_initial_value_transfer, Binding,
    BindingTarget, BlockArg, BodySource, Builder, CallResult, CallUnwind, CallableId,
    CallableInstance, CallableState, DefId, Edge, HirBinding, HirBlock, HirExpr, HirExprKind,
    HirFn, HirItem, HirModule, InstanceService, OpId, Operand, OwnKind, OwnedBindingUse, PlaceId,
    PlaceOrigin, Provenance, ResolvedTy, SemAbiParam, SemCallConv, SemCallable, SemCallableKind,
    SemOpKind, SemParamPassing, SemSignature, SemTerminator, TypeSubstitution, ValueDef, ValueId,
    SIR_GENERIC_INSTANCE_CAP,
};

/// The one HIR actor declaration that carries `declaration`. A second item
/// with the same identity would let whichever comes first stand in for the
/// other's body and state, so the lookup refuses it rather than choosing.
pub(super) fn actor_item(
    module: &HirModule,
    declaration: DefId,
) -> Result<&HirActorDecl, SirLoweringError> {
    let mut items = module.items.iter().filter_map(|item| match item {
        HirItem::Actor(actor) if actor.declaration == declaration => Some(actor),
        _ => None,
    });
    let path = || module.defs.path(declaration);
    let Some(actor) = items.next() else {
        return Err(format!("actor `{}` has no lowered declaration", path()).into());
    };
    if items.next().is_some() {
        return Err(format!(
            "two lowered actor declarations share the identity `{}`",
            path()
        )
        .into());
    }
    Ok(actor)
}

/// The declaration an actor handle type addresses.
///
/// A named actor's handle carries its declaration. An anonymous actor's
/// handle is spelled `actor(M) -> R`, and several lambda actors can share
/// one: any of them answers for the handle, because the handle type fixes the
/// message and reply glue they share. Anything that needs one lambda's body
/// or state selects it by identity through [`actor_item`].
pub(super) fn declaration<'a>(module: &'a HirModule, ty: &ResolvedTy) -> Option<&'a HirActorDecl> {
    if matches!(
        ty,
        ResolvedTy::Named {
            head: hew_types::TypeHead::Builtin(hew_types::BuiltinType::ActorFn),
            ..
        }
    ) {
        return module.items.iter().find_map(|item| match item {
            HirItem::Actor(actor)
                if actor.type_params.is_empty()
                    && actor.lambda_handle_ty.as_deref() == Some(ty) =>
            {
                Some(actor)
            }
            _ => None,
        });
    }
    let instance = crate::actor::local_actor_instance(ty)?;
    module.items.iter().find_map(|item| match item {
        HirItem::Actor(actor)
            if actor.declaration == instance.nominal.declaration()
                && actor.type_params.len() == instance.args.len() =>
        {
            Some(actor)
        }
        _ => None,
    })
}

fn actor_substitution(
    facts: &hew_types::TypeFactService,
    source: &HirActorDecl,
    ty: &ResolvedTy,
) -> Result<TypeSubstitution, SirLoweringError> {
    let args = if source.lambda_handle_ty.is_some() {
        Vec::new()
    } else {
        crate::actor::local_actor_instance(ty)
            .ok_or(SirLoweringError::from(
                "actor instance lacks its nominal identity",
            ))?
            .args
    };
    if args.len() != source.type_params.len() {
        return Err("actor instance type arguments differ from its declared parameters".into());
    }
    TypeSubstitution::for_declaration(facts, &source.type_params, &args)
}

fn actor_coalesce(
    source: &hew_types::ActorProtocolDescriptor,
    handlers: &[crate::SemActorHandler],
) -> Result<Option<crate::SemActorCoalesce>, SirLoweringError> {
    let OverflowContract::Coalesce { fallback } = source.mailbox.overflow() else {
        return Ok(None);
    };
    let fallback = match fallback {
        CoalesceFallback::DropNew => crate::SemCoalesceFallback::DropNew,
        CoalesceFallback::DropOld => crate::SemCoalesceFallback::DropOld,
        CoalesceFallback::Fail => crate::SemCoalesceFallback::Fail,
    };
    let keys = source
        .handlers
        .iter()
        .filter_map(|member| member.coalesce_key.map(|key| (member, key)))
        .map(|(member, key)| {
            let param = key.param;
            let handler = handlers
                .iter()
                .find(|handler| handler.declaration == member.declaration)
                .ok_or(SirLoweringError::from(
                    "checked coalesce member has no registered handler",
                ))?;
            if handler.params.get(param as usize).is_none() {
                return Err("coalesce key parameter is absent from the message payload".into());
            }
            Ok(crate::SemCoalesceKey {
                message: handler.message_id,
                param,
                equality: key.equality,
            })
        })
        .collect::<Result<Vec<_>, SirLoweringError>>()?;
    if keys.is_empty() {
        return Err("checked coalescing mailbox has no keyed handler".into());
    }
    Ok(Some(crate::SemActorCoalesce { fallback, keys }))
}

impl InstanceService<'_> {
    /// The descriptor an actor handle or supervised role addresses.
    pub(super) fn require_actor(
        &mut self,
        ty: &ResolvedTy,
    ) -> Result<crate::ActorId, SirLoweringError> {
        self.require_actor_declaration(ty, None)
    }

    /// The descriptor for one actor, selected by an exact declaration when the
    /// handle type alone cannot name it.
    ///
    /// Two lambda actors with the same signature share one `actor(M) -> R`
    /// handle, so a spawn — which must start the actor whose body it is — names its
    /// declaration. A call site does not: it reaches whichever lambda the
    /// handle addresses, and every actor answering to that handle carries the
    /// same message and reply glue.
    pub(super) fn require_actor_declaration(
        &mut self,
        ty: &ResolvedTy,
        exact: Option<DefId>,
    ) -> Result<crate::ActorId, SirLoweringError> {
        self.require_actor_intercepted(ty, exact, &[])
    }

    pub(super) fn require_actor_intercepted(
        &mut self,
        ty: &ResolvedTy,
        exact: Option<DefId>,
        chain: &[ResolvedTy],
    ) -> Result<crate::ActorId, SirLoweringError> {
        if let Some(actor) = self.actors.iter().find(|actor| {
            actor.interceptor_chain == chain
                && exact.map_or_else(
                    || actor.admits_target(ty),
                    |declaration| actor.declaration == declaration,
                )
        }) {
            return Ok(actor.id);
        }
        let source = match exact {
            Some(declaration) => Some(actor_item(self.module, declaration)?),
            None => declaration(self.module, ty),
        };
        let Some(source) = source else {
            self.awaiting_lambda = ty.is_builtin(hew_types::BuiltinType::ActorFn)
                && self.lambda_templates().next().is_some();
            return Err("local actor handle lacks its exact declaration".into());
        };
        self.admit_actor(source, ty, chain, Vec::new())
    }

    /// The instance of one lambda actor template at the enclosing binders'
    /// arguments. Instances of one template may share a handle type while
    /// their state and bodies differ, so the arguments select them.
    pub(super) fn require_lambda_instance(
        &mut self,
        source: &HirActorDecl,
        args: Vec<ResolvedTy>,
    ) -> Result<crate::ActorId, SirLoweringError> {
        if let Some(id) = self
            .lambda_instances
            .get(&(source.declaration, args.clone()))
        {
            return Ok(*id);
        }
        let template = source
            .lambda_handle_ty
            .as_deref()
            .ok_or(SirLoweringError::from("lambda actor lost its handle type"))?;
        let handle =
            TypeSubstitution::for_declaration(&self.checked_facts, &source.type_params, &args)?
                .apply(template);
        self.admit_actor(source, &handle, &[], args)
    }

    #[expect(
        clippy::too_many_lines,
        reason = "generic actor admission checks specialization bounds before type-fact materialization"
    )]
    fn admit_actor(
        &mut self,
        source: &HirActorDecl,
        ty: &ResolvedTy,
        chain: &[ResolvedTy],
        lambda_args: Vec<ResolvedTy>,
    ) -> Result<crate::ActorId, SirLoweringError> {
        let source = source.clone();
        // All references share the actor's own descriptor identity.
        let handle_ty = if source.lambda_handle_ty.is_some() {
            ty.clone()
        } else {
            let instance = crate::actor::local_actor_instance(ty).ok_or(SirLoweringError::from(
                "declaration() matched a local actor reference",
            ))?;
            ResolvedTy::Named {
                head: hew_types::TypeHead::Actor(hew_types::NominalHead::new(
                    instance.nominal,
                    self.module.defs.path(instance.nominal.declaration()),
                )),
                args: instance.args.clone(),
                is_opaque: false,
            }
        };
        let ty = &handle_ty;
        // A lambda's arguments come from the body that spawns it: its handle
        // type names the protocol, not the binders.
        let substitution = if source.lambda_handle_ty.is_some() {
            TypeSubstitution::for_declaration(
                &self.checked_facts,
                &source.type_params,
                &lambda_args,
            )?
        } else {
            actor_substitution(&self.checked_facts, &source, ty)?
        };
        if !substitution.args.is_empty() {
            let actor_name = self.module.defs.path(source.declaration);
            for argument in &substitution.args {
                super::check_type_specialization_bounds(argument, actor_name)?;
            }
            let generic_actors = self
                .actors
                .iter()
                .filter(|actor| {
                    matches!(&actor.handle_ty, ResolvedTy::Named { args, .. } if !args.is_empty())
                })
                .count();
            if generic_actors >= SIR_GENERIC_INSTANCE_CAP {
                return Err(SirLoweringError::Limit(format!(
                    "SIR generic actor specialization cap ({SIR_GENERIC_INSTANCE_CAP}) exceeded while specializing `{actor_name}`; refuse unbounded semantic specialization"
                )));
            }
        }
        for argument in &substitution.args {
            self.require_type_facts(argument)?;
        }
        let protocol = &source.protocol_descriptor;
        let overflow = match protocol.mailbox.overflow() {
            OverflowContract::Block => crate::SemActorOverflow::Block,
            OverflowContract::DropNew => crate::SemActorOverflow::DropNew,
            OverflowContract::DropOld => crate::SemActorOverflow::DropOld,
            OverflowContract::Fail => crate::SemActorOverflow::Fail,
            OverflowContract::Coalesce { .. } => crate::SemActorOverflow::Coalesce,
        };
        let fields: Vec<_> = source
            .state_fields
            .iter()
            .map(|field| crate::SemActorField {
                ty: substitution.apply(&field.ty),
                mutable: field.is_mutable,
                deferred: field.deferred,
            })
            .collect();
        let state_ty = ResolvedTy::Tuple(fields.iter().map(|field| field.ty.clone()).collect());
        self.require_type_facts(ty)?;
        self.require_type_facts(&state_ty)?;
        if source.max_heap_bytes.is_some() {
            // The state's shape closure is registered above; a view of it is
            // enough to classify what each field retains.
            let shapes = crate::SemModule {
                aggregate_shapes: self.aggregate_shapes.clone(),
                variant_shapes: self.variant_shapes.clone(),
                ..crate::SemModule::default()
            };
            for (field, lowered) in source.state_fields.iter().zip(&fields) {
                if let Some(opaque) =
                    crate::managed_storage::undescribed_opaque(&shapes, &lowered.ty)
                {
                    return Err(SirLoweringError::Ownership {
                        kind: crate::SirOwnershipError::BudgetUndescribed,
                        message: format!(
                            "`#[max_heap]` actor `{}` cannot hold field `{}`: `{}` keeps Hew values its heap budget cannot see",
                            self.module.defs.path(source.declaration),
                            field.name,
                            opaque.user_facing(),
                        ),
                        span: Some(field.span.clone()),
                        detail: None,
                    });
                }
            }
        }
        let id = crate::ActorId(
            u32::try_from(self.actors.len())
                .map_err(|_| SirLoweringError::from("actor count exceeds u32"))?,
        );
        self.actors.push(crate::SemActor {
            id,
            declaration: source.declaration,
            handle_ty: ty.clone(),
            lambda_args: lambda_args.clone(),
            service_interface: protocol.service_interface.as_ref().map(|(owner, args)| {
                hew_types::NominalInstance {
                    nominal: *owner,
                    args: args.iter().map(|arg| substitution.apply(arg)).collect(),
                }
            }),
            interceptor_chain: chain.to_vec(),
            state_ty,
            fields,
            init: None,
            start: None,
            stop: Vec::new(),
            crash: None,
            exit: None,
            down: None,
            methods: Vec::new(),
            method_fields: std::collections::BTreeMap::new(),
            handlers: Vec::new(),
            service_contract: None,
            mailbox_dynamic: source.mailbox_bounds.is_some(),
            mailbox_capacity: protocol.mailbox.capacity(),
            mailbox_waiters: protocol.mailbox.waiters(),
            overflow,
            coalesce: None,
            max_heap_bytes: source.max_heap_bytes,
            is_background: source.is_background,
        });
        if !lambda_args.is_empty() {
            // Recorded before the bodies, which demand the enclosing instance.
            self.lambda_instances
                .insert((source.declaration, lambda_args), id);
        }
        self.register_actor_bodies(id, &source, &substitution)?;
        // The key projection names message ids, so it is resolved once the
        // handlers exist.
        let coalesce = actor_coalesce(protocol, &self.actors[id.0 as usize].handlers)?;
        self.actors[id.0 as usize].coalesce = coalesce;
        Ok(id)
    }

    fn register_actor_lifecycle(
        &mut self,
        id: crate::ActorId,
        source: &HirActorDecl,
        substitution: &TypeSubstitution,
    ) -> Result<(), SirLoweringError> {
        for hook in &source.lifecycle_hooks {
            let (params, return_ty) = match hook.kind {
                hew_hir::HirLifecycleHookKind::Start | hew_hir::HirLifecycleHookKind::Stop => {
                    if !hook.params.is_empty() || hook.return_ty != ResolvedTy::Unit {
                        return Err("lifecycle hook takes no parameters and returns unit".into());
                    }
                    (Vec::new(), ResolvedTy::Unit)
                }
                hew_hir::HirLifecycleHookKind::Crash => (
                    vec![ResolvedTy::named_builtin(
                        hew_types::BuiltinType::CrashInfo,
                        Vec::new(),
                    )],
                    ResolvedTy::named_builtin(hew_types::BuiltinType::CrashAction, Vec::new()),
                ),
                hew_hir::HirLifecycleHookKind::Link => (
                    vec![ResolvedTy::named_builtin(
                        hew_types::BuiltinType::CrashNotification,
                        Vec::new(),
                    )],
                    ResolvedTy::Unit,
                ),
                hew_hir::HirLifecycleHookKind::Down => (
                    vec![ResolvedTy::named_builtin(
                        hew_types::BuiltinType::DownNotification,
                        Vec::new(),
                    )],
                    ResolvedTy::Unit,
                ),
            };
            if hook.params.len() != params.len()
                || hook
                    .params
                    .iter()
                    .zip(&params)
                    .any(|(param, expected)| !lifecycle_types_match(&param.ty, expected))
                || !lifecycle_types_match(&hook.return_ty, &return_ty)
            {
                return Err(format!(
                    "#[on({:?})] has the wrong signature; expected ({}) -> {}",
                    hook.kind,
                    params
                        .iter()
                        .map(|ty| ty.user_facing().to_string())
                        .collect::<Vec<_>>()
                        .join(", "),
                    return_ty.user_facing()
                )
                .into());
            }
            let body = self.register_actor_body(
                id,
                source,
                substitution,
                hook.declaration,
                &hook.state_bindings,
                &hook.params,
                return_ty,
                &hook.body,
                &format!("hook_{}", hook.name),
                matches!(hook.kind, hew_hir::HirLifecycleHookKind::Crash),
                None,
            )?;
            match hook.kind {
                hew_hir::HirLifecycleHookKind::Start => {
                    self.actors[id.0 as usize].start = Some(body);
                }
                hew_hir::HirLifecycleHookKind::Stop => self.actors[id.0 as usize].stop.push(body),
                hew_hir::HirLifecycleHookKind::Crash => {
                    self.actors[id.0 as usize].crash = Some(body);
                }
                hew_hir::HirLifecycleHookKind::Link => self.actors[id.0 as usize].exit = Some(body),
                hew_hir::HirLifecycleHookKind::Down => self.actors[id.0 as usize].down = Some(body),
            }
        }
        Ok(())
    }

    fn register_actor_bodies(
        &mut self,
        id: crate::ActorId,
        source: &HirActorDecl,
        substitution: &TypeSubstitution,
    ) -> Result<(), SirLoweringError> {
        if let Some(init) = &source.init {
            let body = self.register_actor_body(
                id,
                source,
                substitution,
                init.declaration,
                &init.state_bindings,
                &init.params,
                ResolvedTy::Unit,
                &init.body,
                "init",
                true,
                None,
            )?;
            self.actors[id.0 as usize].init = Some(body);
        }
        self.register_actor_lifecycle(id, source, substitution)?;
        for method in &source.methods {
            // A generic method has one body per argument list its calls select.
            if !method.type_params.is_empty() {
                continue;
            }
            let body = self.register_actor_body(
                id,
                source,
                substitution,
                method.declaration,
                &method.state_bindings,
                &method.params,
                substitution.apply(&method.return_ty),
                &method.body,
                &format!("method_{}", method.name),
                source.protocol_descriptor.interceptor == Some(method.declaration),
                None,
            )?;
            // Internal calls select a method from this actor's descriptor;
            // generic actor instances never overwrite a declaration-wide row.
            let actor = &mut self.actors[id.0 as usize];
            actor.methods.push(body);
            // An interceptor may forward the whole state to the next handler.
            if source.protocol_descriptor.interceptor != Some(method.declaration) {
                if let Some(fields) = &method.state_inputs {
                    actor.method_fields.insert(body, fields.clone());
                }
            }
        }
        self.register_actor_handlers(id, source, substitution)?;
        self.weave_actor_interceptor(id, source, substitution)
    }

    #[expect(
        clippy::too_many_lines,
        reason = "each protocol member is registered together with its concrete body and failure contract"
    )]
    fn register_actor_handlers(
        &mut self,
        id: crate::ActorId,
        source: &HirActorDecl,
        substitution: &TypeSubstitution,
    ) -> Result<(), SirLoweringError> {
        self.actors[id.0 as usize].service_contract = source
            .protocol_descriptor
            .service_contracts
            .get(&substitution.args)
            .cloned();
        for handler in &source.receive_handlers {
            let row = source
                .protocol_descriptor
                .handlers
                .iter()
                .find(|row| row.declaration == handler.declaration)
                .ok_or(SirLoweringError::from(
                    "receive body lacks its checker-selected protocol member",
                ))?;
            let mut params: Vec<_> = handler
                .params
                .iter()
                .map(|param| substitution.apply(&param.ty))
                .collect();
            // The protocol names a generator receive by its stream type; the
            // body is checked against the element it yields.
            let checked_return = if handler.is_generator {
                ResolvedTy::named_builtin(
                    hew_types::BuiltinType::Stream,
                    vec![substitution.apply(&handler.return_ty)],
                )
            } else {
                substitution.apply(&handler.return_ty)
            };
            if params.len() != row.param_tys.len()
                || params.iter().zip(&row.param_tys).any(|(param, row)| {
                    !crate::call_boundary_types_match(param, &substitution.apply(row))
                })
                || !crate::call_boundary_types_match(
                    &checked_return,
                    &substitution.apply(&row.return_ty),
                )
            {
                return Err(format!(
                    "actor protocol member `{}` ({:?} -> {}) differs from its checked body ({:?} -> {})",
                    handler.name,
                    row.param_tys,
                    row.return_ty.user_facing(),
                    params,
                    handler.return_ty.user_facing()
                ).into());
            }
            // A stream producer's request carries the consumer's sink and
            // replies through it, so its body returns unit.
            let stream = handler
                .is_generator
                .then(|| substitution.apply(&handler.return_ty));
            let sink = stream.clone().map(|element| {
                ResolvedTy::named_builtin(hew_types::BuiltinType::Sink, vec![element])
            });
            let return_ty = if stream.is_some() {
                ResolvedTy::Unit
            } else {
                substitution.apply(&handler.return_ty)
            };
            let callable = self.register_actor_body(
                id,
                source,
                substitution,
                handler.declaration,
                &handler.state_bindings,
                &handler.params,
                return_ty.clone(),
                &handler.body,
                &row.symbol,
                true,
                sink.as_ref(),
            )?;
            params.extend(sink);
            // A one-way submission leaves a `fails` handler's error with no
            // caller, so its rendering is demanded here — the same demand the
            // process entry's error Display makes.
            let failure_display = match &row.failure_display {
                None => None,
                Some(hew_types::ReceiveFailureDisplay::Identity) => {
                    Some(crate::SemFailureDisplay::Identity)
                }
                Some(hew_types::ReceiveFailureDisplay::Declared {
                    declaration,
                    instance,
                }) => {
                    let instance = match instance {
                        hew_types::EntryCallableInstance::Declared => instance.clone(),
                        hew_types::EntryCallableInstance::Generic { type_args } => {
                            hew_types::EntryCallableInstance::Generic {
                                type_args: type_args
                                    .iter()
                                    .map(|argument| substitution.apply(argument))
                                    .collect(),
                            }
                        }
                    };
                    Some(crate::SemFailureDisplay::Callable(
                        self.resolve_entry_display(*declaration, &instance)?.id,
                    ))
                }
            };
            let codec = if row
                .remote_receivers
                .iter()
                .any(|receiver| receiver.matches(&substitution.args))
                && self.actor_codec_eligible(&params, &return_ty)
            {
                Some(self.resolve_actor_codec(&params, &return_ty)?)
            } else {
                None
            };
            self.actors[id.0 as usize]
                .handlers
                .push(crate::SemActorHandler {
                    declaration: handler.declaration,
                    name: handler.name.clone(),
                    message_id: row.msg_id,
                    wire_declaration: row.wire_declaration.clone(),
                    every_ns: handler.every_ns,
                    callable,
                    params,
                    return_ty,
                    declared_failure: row.declared_failure,
                    stream,
                    failure_display,
                    codec,
                });
        }
        Ok(())
    }

    /// The body a call in `actor` selects for one of the actor's own methods,
    /// and `None` for a callee the actor does not declare. `type_args` are the
    /// call's arguments for the method's own parameters.
    pub(super) fn request_actor_method(
        &mut self,
        actor: crate::ActorId,
        declaration: DefId,
        type_args: Vec<ResolvedTy>,
    ) -> Result<Option<SemCallable>, SirLoweringError> {
        let owner = &self.actors[actor.0 as usize];
        let existing = owner
            .methods
            .iter()
            .filter_map(|id| self.callable(*id))
            .find(|method| {
                method.declaration == declaration
                    && matches!(
                        &method.instance,
                        CallableInstance::ActorMember { type_args: args } if *args == type_args
                    )
            });
        if existing.is_some() {
            return Ok(existing.cloned());
        }
        if type_args.is_empty() {
            return Ok(None);
        }
        let source = self.module.items.iter().find_map(|item| match item {
            HirItem::Actor(source) if source.declaration == owner.declaration => Some(source),
            _ => None,
        });
        let Some((source, method)) = source.and_then(|source| {
            let mut methods = source.methods.iter();
            let method = methods.find(|method| method.declaration == declaration)?;
            Some((source.clone(), method.clone()))
        }) else {
            return Ok(None);
        };
        let mut substitution =
            actor_substitution(&self.checked_facts, &source, &owner.handle_ty.clone())?;
        let name = self.module.defs.path(declaration);
        if method.type_params.len() != type_args.len() {
            return Err(format!(
                "generic actor method `{name}` expects {} type argument(s), HIR supplied {}",
                method.type_params.len(),
                type_args.len()
            )
            .into());
        }
        for argument in &type_args {
            super::check_type_specialization_bounds(argument, name)?;
        }
        let instances = self
            .table
            .callables
            .iter()
            .filter(|callable| {
                matches!(
                    &callable.instance,
                    CallableInstance::ActorMember { type_args } if !type_args.is_empty()
                )
            })
            .count();
        if instances >= SIR_GENERIC_INSTANCE_CAP {
            return Err(SirLoweringError::Limit(format!(
                "SIR generic instance cap ({SIR_GENERIC_INSTANCE_CAP}) exceeded while specializing \
                 `{name}`; refuse unbounded semantic specialization"
            )));
        }
        for (index, argument) in type_args.iter().enumerate() {
            if !is_supported_instance_type_arg(self.module, &self.checked_facts, argument) {
                return Err(format!(
                    "generic actor method `{name}` type argument {index} is `{}`; SIR generic \
                     instances require a concrete semantic value contract",
                    argument.user_facing()
                )
                .into());
            }
            if !matches!(argument, ResolvedTy::Unit | ResolvedTy::Never) {
                self.require_type_facts(argument)?;
            }
        }
        substitution
            .params
            .extend(method.type_params.iter().copied());
        substitution.args.extend(type_args.iter().cloned());
        let symbol = format!(
            "method_{}$instance${}",
            method.name,
            self.table.callables.len()
        );
        let body = self.register_actor_body(
            actor,
            &source,
            &substitution,
            declaration,
            &method.state_bindings,
            &method.params,
            substitution.apply(&method.return_ty),
            &method.body,
            &symbol,
            false,
            None,
        )?;
        self.table.callables[body.0 as usize].instance =
            CallableInstance::ActorMember { type_args };
        self.actors[actor.0 as usize].methods.push(body);
        Ok(self.callable(body).cloned())
    }

    #[allow(
        clippy::too_many_arguments,
        reason = "one checked actor body supplies its complete callable contract"
    )]
    pub(super) fn register_actor_body(
        &mut self,
        actor: crate::ActorId,
        source: &HirActorDecl,
        substitution: &TypeSubstitution,
        declaration: DefId,
        state_bindings: &[HirBinding],
        params: &[HirBinding],
        return_ty: ResolvedTy,
        body: &HirBlock,
        symbol: &str,
        transfers_arguments: bool,
        implicit_owned: Option<&ResolvedTy>,
    ) -> Result<CallableId, SirLoweringError> {
        let function = HirFn {
            failure_domain: hew_types::CallableFailureDomain::HewFault,
            id: source.id,
            node: body.node,
            declaration,
            name: symbol.to_string(),
            type_params: Vec::new(),
            params: params.to_vec(),
            var_self_receiver: None,
            terminal_receiver: None,
            return_ty: return_ty.clone(),
            body: body.clone(),
            span: body.span.clone(),
            is_generator: false,
            intrinsic_id: None,
        };
        let mut signature = SemSignature {
            failure_domain: hew_types::CallableFailureDomain::HewFault,
            params: vec![SemAbiParam {
                ty: self.actors[actor.0 as usize].state_ty.clone(),
                passing: SemParamPassing::BorrowMut,
                caller_visible_projection: true,
            }],
            return_ty,
        };
        for parameter in params {
            let ty = substitution.apply(&parameter.ty);
            self.require_type_facts(&ty)?;
            // Messages and spawn arguments transfer every owning field.
            // Private methods start with the declared contract for inference.
            let owned = OwnKind::of_ty(&ty, self.checked_facts.rows())? == OwnKind::Owned;
            signature.params.push(SemAbiParam {
                ty,
                caller_visible_projection: false,
                passing: if !owned {
                    SemParamPassing::ReadOnly
                } else if transfers_arguments || parameter.is_consume {
                    SemParamPassing::Consume
                } else {
                    SemParamPassing::Borrow
                },
            });
        }
        if let Some(ty) = implicit_owned {
            self.require_type_facts(ty)?;
            signature.params.push(SemAbiParam {
                ty: ty.clone(),
                caller_visible_projection: false,
                passing: SemParamPassing::Consume,
            });
        }
        self.require_signature_shapes(&signature)?;
        // Admitting a parameter's facts can admit its authored Clone first,
        // so the id is the table position after every requirement.
        let id = CallableId(
            u32::try_from(self.table.callables.len())
                .map_err(|_| SirLoweringError::from("callable count exceeds u32"))?,
        );
        self.table.callables.push(SemCallable {
            id,
            function: source.id,
            declaration,
            instance: CallableInstance::ActorMember {
                type_args: Vec::new(),
            },
            symbol: format!("__hew_actor_{}_{}", actor.0, symbol),
            source_origin: function_source_origin(self.module, &function),
            signature,
            call_conv: SemCallConv::Default,
            kind: SemCallableKind::HewActor(actor),
        });
        self.actor_sources.insert(
            id,
            super::ActorBodySource {
                function,
                state_bindings: state_bindings.to_vec(),
                substitution: substitution.clone(),
                stream: implicit_owned.and_then(|ty| match ty {
                    ResolvedTy::Named { args, .. } => args.first().cloned(),
                    _ => None,
                }),
                weave: source
                    .protocol_descriptor
                    .is_interface
                    .then_some(super::ActorWeave::Interface),
            },
        );
        self.states.push(CallableState::Unreached);
        self.statuses.push(None);
        self.apply_passing(id, &substitution.args);
        self.request_body(id);
        Ok(id)
    }
}

fn lifecycle_types_match(actual: &ResolvedTy, expected: &ResolvedTy) -> bool {
    match (actual, expected) {
        (
            ResolvedTy::Named {
                head: hew_types::TypeHead::Builtin(actual_builtin),
                args: actual_args,
                ..
            },
            ResolvedTy::Named {
                head: hew_types::TypeHead::Builtin(expected_builtin),
                args: expected_args,
                ..
            },
        ) => actual_builtin == expected_builtin && actual_args == expected_args,
        _ => actual == expected,
    }
}

enum ActorRequestPreparation {
    Ready {
        protocol: crate::ActorCallProtocol,
        inputs: Vec<crate::BoundaryOperand>,
    },
    Diverged(ValueId),
}

pub(super) struct StartedActorCall {
    pub protocol: crate::ActorCallProtocol,
    pub target: ValueId,
    pub operation: ValueId,
    pub site: hew_hir::SiteId,
}

impl Builder<'_, '_> {
    fn supervised_spawn_role(&self, expression: &HirExpr) -> Option<crate::SemSupervisedRole> {
        if expression.node != self.function.node {
            return None;
        }
        let instance = match self.callable.instance {
            CallableInstance::ActorConstruction { enclosing, .. } => {
                &self.service.callable(enclosing)?.instance
            }
            _ => &self.callable.instance,
        };
        let (CallableInstance::SupervisorChild { supervisor, child }
        | CallableInstance::SupervisorMember {
            supervisor, child, ..
        }) = instance
        else {
            return None;
        };
        self.service
            .supervisors
            .get(supervisor.0 as usize)?
            .children
            .get(*child as usize)
            .map(|child| child.role)
    }

    /// Evaluate payloads in the call's evaluation order, applying the same
    /// value coercions as ordinary calls, and return the owners in protocol
    /// order. Earlier owners stay live until all later arguments have
    /// succeeded.
    pub(super) fn lower_actor_payload(
        &mut self,
        args: &[HirExpr],
        parameters: &[ResolvedTy],
        evaluation_order: &[usize],
    ) -> Result<std::ops::ControlFlow<ValueId, Vec<ValueId>>, SirLoweringError> {
        if parameters.len() != args.len() {
            return Err("actor payload differs from its protocol".into());
        }
        let mut values = vec![None; args.len()];
        for index in crate::lower::evaluation_sequence(evaluation_order, args.len()) {
            let source = &args[index];
            let value = lower_initial_value_transfer(
                self,
                source,
                "actor payload argument",
                OwnedBindingUse::Copy,
            )?;
            if !self.is_open() {
                return Ok(std::ops::ControlFlow::Break(value));
            }
            values[index] = Some(self.coerce_value(
                value,
                &parameters[index],
                crate::Provenance::Site(source.site),
            )?);
        }
        Ok(std::ops::ControlFlow::Continue(
            values.into_iter().flatten().collect(),
        ))
    }

    #[allow(
        clippy::too_many_lines,
        reason = "one ask boundary evaluates its request and constructs normal, cancellation and fault cleanup edges"
    )]
    fn prepare_actor_request(
        &mut self,
        expression: &HirExpr,
        mut loans: Option<&mut Vec<ValueId>>,
    ) -> Result<ActorRequestPreparation, SirLoweringError> {
        let HirExprKind::ActorAsk {
            receiver,
            handler,
            args,
            evaluation_order,
            reply_ty: _,
            policy,
        } = &expression.kind
        else {
            unreachable!()
        };
        // A `policy(..)` view is a handle wrapper: the ask addresses the actor
        // it names, and the view itself carries no runtime operand.
        let target_ty =
            hew_types::actor_delivery::policy_view_parts(&self.ty(&receiver.ty).to_ty())
                .and_then(|(target, _)| ResolvedTy::from_ty(target).ok())
                .unwrap_or_else(|| self.ty(&receiver.ty));
        let actor = self.service.require_actor(&target_ty)?;
        let descriptor = &self.service.actors[actor.0 as usize];
        // A lambda handle carries the shared request-protocol declaration;
        // every named actor carries its exact receive declaration.
        let handler = if self.service.module.defs.kind(*handler)
            == hew_types::DeclarationKind::RequestProtocol
        {
            match descriptor.handlers.as_slice() {
                [only] if descriptor.is_lambda() => only,
                _ => return Err("a lambda actor declares exactly one handler".into()),
            }
        } else {
            descriptor
                .handlers
                .iter()
                .find(|candidate| candidate.declaration == *handler)
                .ok_or(SirLoweringError::from(
                    "ask has no exact receive protocol member",
                ))?
        };
        let protocol = crate::ActorCallProtocol {
            actor,
            message: handler.message_id,
            target: target_ty,
            result: self.ty(&expression.ty),
            policy: *policy,
            sealed: false,
            metadata: self.metadata.is_some(),
        };
        let signature = descriptor.ask_signature(&self.service.module.defs, &protocol)?;
        if signature.return_ty != protocol.result
            || signature.params.len() != args.len() + 1 + usize::from(protocol.metadata)
        {
            return Err("ask must return its complete checked Result".into());
        }
        let parameters = signature.params[1..=args.len()]
            .iter()
            .map(|param| param.ty.clone())
            .collect::<Vec<_>>();
        let mut inputs = Vec::new();
        // Ordinary completion keeps a receiver loan until it settles. A select
        // stores its addressed target beyond preparation, so it takes a snapshot.
        let (target, _) = if let Some(loans) = loans.as_deref_mut() {
            let stable_tail =
                self.later_arguments_leave(receiver, args.iter().map(|arg| (arg, false)))?;
            self.borrow_delivery_target(receiver, loans, stable_tail)?
        } else {
            self.delivery_target(receiver)?
        };
        if !self.is_open() {
            return Ok(ActorRequestPreparation::Diverged(target));
        }
        // The call reads its target to address the actor and returns before
        // the handle could be needed again: it retains nothing, so the target
        // is a borrow. A handle read out of a collection is borrowed itself,
        // and a call on it must not be a transfer it cannot make.
        inputs.push(crate::BoundaryOperand {
            operand: Operand { value: target },
            decision: crate::BoundaryDecision::Borrow,
        });
        let loan_depth = self.argument_receiver_loans.len();
        if let Some(loans) = loans.as_deref() {
            self.argument_receiver_loans.extend_from_slice(loans);
        }
        let payload = self.lower_actor_payload(args, &parameters, evaluation_order);
        self.argument_receiver_loans.truncate(loan_depth);
        let values = match payload? {
            std::ops::ControlFlow::Continue(values) => values,
            std::ops::ControlFlow::Break(value) => {
                return Ok(ActorRequestPreparation::Diverged(value));
            }
        };
        inputs.extend(values.into_iter().map(|value| crate::BoundaryOperand {
            operand: Operand { value },
            decision: crate::BoundaryDecision::Move,
        }));
        // Materializing the snapshot can fail. Retain the payload's cleanup
        // roots until the whole request is ready to transfer.
        if protocol.metadata {
            inputs.push(crate::BoundaryOperand {
                operand: Operand {
                    value: self.metadata_snapshot()?,
                },
                decision: crate::BoundaryDecision::Borrow,
            });
        }
        for input in &inputs {
            if input.decision == crate::BoundaryDecision::Move {
                self.owned_live.remove(&input.operand.value);
            }
        }
        Ok(ActorRequestPreparation::Ready { protocol, inputs })
    }

    pub(super) fn lower_actor_ask(
        &mut self,
        expression: &HirExpr,
    ) -> Result<ValueId, SirLoweringError> {
        let mut loans = Vec::new();
        match self.prepare_actor_request(expression, Some(&mut loans))? {
            ActorRequestPreparation::Diverged(value) => Ok(value),
            ActorRequestPreparation::Ready { protocol, inputs } => {
                self.finish_actor_ask(expression, protocol, inputs, &loans)
            }
        }
    }

    fn destroy_actor_temporaries(
        &mut self,
        mut retained: std::collections::BTreeMap<ValueId, ResolvedTy>,
        result: Option<ValueId>,
    ) -> Result<(), SirLoweringError> {
        if self.is_open() {
            if let Some(value) = result {
                if let Some(ty) = self.owned_live.get(&value) {
                    retained.insert(value, ty.clone());
                }
            }
            self.destroy_live_since(&retained)?;
        }
        Ok(())
    }

    pub(super) fn lower_actor_select_start(
        &mut self,
        expression: &HirExpr,
    ) -> Result<Option<StartedActorCall>, SirLoweringError> {
        if !matches!(expression.kind, HirExprKind::ActorAsk { .. }) {
            return Err("native selection requires a checked local actor completion".into());
        }
        let ActorRequestPreparation::Ready { protocol, inputs } =
            self.prepare_actor_request(expression, None)?
        else {
            return Ok(None);
        };
        self.service.require_type_facts(&protocol.result)?;
        self.service.require_type_facts(&protocol.operation_ty())?;
        let target = inputs[0].operand.value;
        let operation = crate::ActorOperation::CallStart(protocol.clone());
        let signature = self.actor_signature(&operation)?;
        let prev_site = self.current_site.replace(expression.site);
        let emitted = self.emit_actor_call(
            operation,
            signature,
            inputs.iter().map(|input| input.operand.value).collect(),
        );
        self.current_site = prev_site;
        let operation = emitted?.ok_or(SirLoweringError::from(
            "completion start must return its operation owner",
        ))?;
        self.value_authored_sites.insert(operation, expression.site);
        Ok(Some(StartedActorCall {
            protocol,
            target,
            operation,
            site: expression.site,
        }))
    }

    fn finish_actor_ask(
        &mut self,
        expression: &HirExpr,
        protocol: crate::ActorCallProtocol,
        inputs: Vec<crate::BoundaryOperand>,
        loans: &[ValueId],
    ) -> Result<ValueId, SirLoweringError> {
        let output = protocol.result;
        self.service.require_type_facts(&output)?;
        let own = OwnKind::of_ty(&output, self.service.checked_facts.rows())?;
        let raw = self.fresh_value();
        let value = self.fresh_value();
        let resumed = self.new_block(vec![BlockArg {
            value,
            ty: output.clone(),
            own,
        }]);
        let cancel = self.new_block(Vec::new());
        let unwind = self.new_block(Vec::new());
        let edge = |target| Edge {
            target,
            args: Vec::new(),
        };
        self.set_terminator_with_provenance(
            SemTerminator::Suspend {
                kind: crate::SuspendKind::Ask {
                    actor: protocol.actor,
                    message: protocol.message,
                    policy: protocol.policy,
                    sealed: protocol.sealed,
                },
                inputs,
                result: CallResult::Value(ValueDef {
                    id: raw,
                    ty: output.clone(),
                    own,
                }),
                resumes: vec![Edge {
                    target: resumed,
                    args: vec![Operand { value: raw }],
                }],
                cancel: edge(cancel),
                unwind: edge(unwind),
            },
            Provenance::Site(expression.site),
        )?;
        let saved = self.control_state();
        for cleanup in [cancel, unwind] {
            self.restore_control_state(&saved);
            self.current = cleanup;
            self.end_call_loans(loans)?;
            self.finish_fault_exit()?;
        }
        self.restore_control_state(&saved);
        self.current = resumed;
        self.end_call_loans(loans)?;
        if own == OwnKind::Owned {
            self.owned_live.insert(value, output);
        }
        self.cleanup_may_fail = true;
        self.dispatch_value_cleanup()?;
        Ok(value)
    }

    #[expect(
        clippy::too_many_lines,
        reason = "checked actor operation argument selection"
    )]
    fn actor_arguments(
        &mut self,
        expression: &HirExpr,
    ) -> Result<(crate::ActorOperation, Vec<HirExpr>, Vec<usize>), SirLoweringError> {
        match &expression.kind {
            HirExprKind::ActorDelivery {
                receiver,
                args,
                operation,
            } if matches!(
                operation,
                hew_types::actor_delivery::ActorDeliveryCall::Stop
                    | hew_types::actor_delivery::ActorDeliveryCall::Terminate
                    | hew_types::actor_delivery::ActorDeliveryCall::AwaitStopped
                    | hew_types::actor_delivery::ActorDeliveryCall::AwaitRestarted
            ) =>
            {
                if !args.is_empty() {
                    return Err("actor lifecycle boundary has unexpected arguments".into());
                }
                let target_ty = self.ty(&receiver.ty);
                let target = if super::supervisor::declaration(self.service.module, &target_ty)
                    .is_some()
                {
                    crate::LifecycleTarget::Supervisor(self.service.require_supervisor(&target_ty)?)
                } else {
                    crate::LifecycleTarget::Actor(self.service.require_actor(&target_ty)?)
                };
                let boundary = match operation {
                    hew_types::actor_delivery::ActorDeliveryCall::Stop => {
                        crate::ActorOperation::Stop(target)
                    }
                    hew_types::actor_delivery::ActorDeliveryCall::Terminate => {
                        crate::ActorOperation::Terminate(target)
                    }
                    hew_types::actor_delivery::ActorDeliveryCall::AwaitStopped => {
                        // The end `stopped` returns is built by the boundary
                        // itself, even where the source never names its type.
                        // A module lowered without `std.link_monitor` has no
                        // `DownReason` to build; its waits return nothing.
                        let end = self.ty(&expression.ty);
                        let returns_end = end != ResolvedTy::Unit
                            && super::is_supported_call_value(
                                self.service.module,
                                &self.service.checked_facts,
                                &end,
                            );
                        if returns_end {
                            self.service.require_type_facts(&end)?;
                            self.service.require_variant_shape(&end)?;
                        }
                        crate::ActorOperation::AwaitStopped(target, returns_end)
                    }
                    hew_types::actor_delivery::ActorDeliveryCall::AwaitRestarted => {
                        crate::ActorOperation::AwaitRestarted(target)
                    }
                    _ => return Err("restart wait requires a supervised role".into()),
                };
                Ok((boundary, vec![(**receiver).clone()], vec![0]))
            }
            HirExprKind::ActorDelivery {
                receiver,
                args,
                operation: hew_types::actor_delivery::ActorDeliveryCall::MailboxLimits,
            } if args.len() == 2 => Ok((
                crate::ActorOperation::MailboxLimits,
                vec![(**receiver).clone(), args[0].clone(), args[1].clone()],
                vec![0, 1, 2],
            )),
            HirExprKind::ActorSelf => {
                let actor = self.service.require_actor(&self.ty(&expression.ty))?;
                Ok((
                    crate::ActorOperation::SelfHandle(actor),
                    Vec::new(),
                    Vec::new(),
                ))
            }
            HirExprKind::Spawn { args, slots, .. }
                if super::supervisor::declaration(
                    self.service.module,
                    &self.ty(&expression.ty),
                )
                .is_some() =>
            {
                let ty = self.ty(&expression.ty);
                let id = match self.supervised_spawn_role(expression) {
                    Some(crate::SemSupervisedRole::Supervisor(id)) => id,
                    Some(crate::SemSupervisedRole::Actor(_)) => {
                        return Err("supervisor spawn has an actor child role".into())
                    }
                    None => self.service.require_supervisor(&ty)?,
                };
                let source = super::supervisor::declaration(self.service.module, &ty).ok_or(
                    SirLoweringError::from("spawn lost its supervisor declaration"),
                )?;
                if slots.len() != source.params.len() {
                    return Err("supervisor spawn binding does not cover its parameters".into());
                }
                let argument_order = slots
                    .iter()
                    .map(|slot| match slot {
                        hew_hir::node::HirSpawnSlot::Written(index)
                        | hew_hir::node::HirSpawnSlot::ArgumentDefault(index) => Ok(*index),
                        hew_hir::node::HirSpawnSlot::Default => {
                            Err("a supervisor parameter has no default".to_string().into())
                        }
                    })
                    .collect::<Result<Vec<_>, SirLoweringError>>()?;
                let values: Vec<_> = args.iter().map(|(_, value)| value.clone()).collect();
                Ok((
                    crate::ActorOperation::SupervisorSpawn(id),
                    values,
                    argument_order,
                ))
            }
            HirExprKind::Spawn {
                actor_name,
                args,
                slots,
            } => {
                let ty = self.ty(&expression.ty);
                // A spawn starts one exact declaration's body, so it selects
                // by the declaration it names rather than by handle type.
                let exact = if ty.is_builtin(hew_types::BuiltinType::ActorFn) {
                    Some(
                        self.service
                            .module
                            .defs
                            .lookup_path(actor_name)
                            .ok_or_else(|| {
                                SirLoweringError::from(format!(
                                    "lambda actor spawn names no declared actor `{actor_name}`"
                                ))
                            })?,
                    )
                } else {
                    None
                };
                let template = match exact {
                    Some(declaration) => self.service.lambda_template(declaration)?,
                    None => None,
                };
                let id = match self.supervised_spawn_role(expression) {
                    Some(crate::SemSupervisedRole::Actor(id)) => id,
                    Some(crate::SemSupervisedRole::Supervisor(_)) => {
                        return Err("actor spawn has a supervisor child role".into())
                    }
                    None => match template {
                        Some(template) => {
                            let args = template
                                .type_params
                                .iter()
                                .map(|parameter| self.ty(&ResolvedTy::param(*parameter)))
                                .collect();
                            self.service.require_lambda_instance(template, args)?
                        }
                        None => self.service.require_actor_declaration(&ty, exact)?,
                    },
                };
                let declaration = self.service.actors[id.0 as usize].declaration;
                let source = actor_item(self.service.module, declaration)?;
                // The checker bound one slot per spawn key: each state field
                // init does not initialize (D447), then each init parameter.
                // Written values evaluate in source order; defaults follow.
                let fields = source.state_fields.iter().filter(|field| !field.deferred);
                let parameters = source.init.iter().flat_map(|init| init.params.iter());
                if slots.len() != fields.clone().count() + parameters.count() {
                    return Err("spawn binding does not cover the actor's keys".into());
                }
                // HIR appends provider calls after all written operands. Keep
                // them out of the initial evaluation prefix so field defaults
                // still run before omitted init parameters.
                let default_count = slots
                    .iter()
                    .filter(|slot| matches!(slot, hew_hir::node::HirSpawnSlot::ArgumentDefault(_)))
                    .count();
                let mut values: Vec<_> = args[..args.len() - default_count]
                    .iter()
                    .map(|(_, value)| value.clone())
                    .collect();
                let mut argument_order = Vec::with_capacity(slots.len());
                let mut fields = fields;
                for slot in slots {
                    let field = fields.next();
                    match slot {
                        hew_hir::node::HirSpawnSlot::Written(index) => argument_order.push(*index),
                        hew_hir::node::HirSpawnSlot::ArgumentDefault(index) => {
                            argument_order.push(values.len());
                            values.push(args[*index].1.clone());
                        }
                        hew_hir::node::HirSpawnSlot::Default => {
                            let default = field.and_then(|field| field.default.as_ref()).ok_or(
                                SirLoweringError::from(
                                    "a spawn default names a key with no default",
                                ),
                            )?;
                            argument_order.push(values.len());
                            values.push(default.clone());
                        }
                    }
                }
                Ok((crate::ActorOperation::Spawn(id), values, argument_order))
            }
            HirExprKind::ActorDelivery {
                receiver,
                args,
                operation:
                    hew_types::actor_delivery::ActorDeliveryCall::Submit { policy, admission },
            } => {
                if !args.is_empty() {
                    return Err("submission has unexpected operands".into());
                }
                let message_ty = self.ty(&receiver.ty);
                let ResolvedTy::Named {
                    args: type_args, ..
                } = &message_ty
                else {
                    return Err("submission has no message type arguments".into());
                };
                let target = type_args
                    .first()
                    .ok_or(SirLoweringError::from("message has no target type"))?;
                let actor = self.service.require_actor(target)?;
                let result_ty = self.ty(&expression.ty);
                self.service.require_type_facts(&result_ty)?;
                Ok((
                    crate::ActorOperation::Submit {
                        actor,
                        admission: *admission,
                        policy: *policy,
                        message_ty,
                        result_ty,
                    },
                    vec![(**receiver).clone()],
                    vec![0],
                ))
            }
            _ => Err("actor boundary requires a checked spawn or send".into()),
        }
    }

    #[expect(
        clippy::too_many_lines,
        reason = "actor boundary keeps source evaluation and ownership transfers together"
    )]
    pub(super) fn lower_actor_boundary(
        &mut self,
        expression: &HirExpr,
    ) -> Result<Option<ValueId>, SirLoweringError> {
        if let HirExprKind::Spawn { args, slots, .. } = &expression.kind {
            if !matches!(self.callable.instance, CallableInstance::ActorConstruction { site, .. } if site == expression.node)
                && super::supervisor::declaration(self.service.module, &self.ty(&expression.ty))
                    .is_none()
            {
                let defaults = slots
                    .iter()
                    .filter(|slot| matches!(slot, hew_hir::node::HirSpawnSlot::ArgumentDefault(_)))
                    .count();
                return self.lower_actor_construction(expression, &args[..args.len() - defaults]);
            }
        }
        let (operation, sources, argument_order) = self.actor_arguments(expression)?;
        let signature = self.actor_signature(&operation)?;
        let mut values = Vec::new();
        // Evaluate explicit arguments in source order, then defaults. Only the
        // completed values are rearranged into state and init parameter order.
        for (index, source) in sources.iter().enumerate() {
            let owner_substitution = match (&operation, &expression.kind) {
                (crate::ActorOperation::Spawn(actor), HirExprKind::Spawn { args, slots, .. })
                    if {
                        let parameter_defaults = slots
                            .iter()
                            .filter(|slot| {
                                matches!(slot, hew_hir::node::HirSpawnSlot::ArgumentDefault(_))
                            })
                            .count();
                        let field_defaults = slots
                            .iter()
                            .filter(|slot| matches!(slot, hew_hir::node::HirSpawnSlot::Default))
                            .count();
                        let start = args.len() - parameter_defaults;
                        (start..start + field_defaults).contains(&index)
                    } =>
                {
                    let actor = &self.service.actors[actor.0 as usize];
                    let declaration = declaration(self.service.module, &actor.handle_ty).ok_or(
                        SirLoweringError::from("spawn default lacks its actor declaration"),
                    )?;
                    Some(actor_substitution(
                        &self.service.checked_facts,
                        declaration,
                        &actor.handle_ty,
                    )?)
                }
                _ => None,
            };
            let previous = owner_substitution
                .map(|substitution| std::mem::replace(&mut self.substitution, substitution));
            let value = lower_initial_value_transfer(
                self,
                source,
                "actor message boundary",
                OwnedBindingUse::Copy,
            );
            if let Some(previous) = previous {
                self.substitution = previous;
            }
            let value = value?;
            if !self.is_open() {
                return Ok(None);
            }
            values.push(value);
        }
        // Argument temporaries end with their evaluation (D634(2)); the
        // copies and configuration values made below are this operation's.
        let retained = self.owned_live.clone();
        // The supervisor's policy first, then each child's override, each
        // evaluated once. Every child with an effective policy then receives
        // its `(initial, maximum)` pair in declaration order, and every child
        // with an evaluated stop bound its bound.
        let (backoff, child_backoffs, stop_bounds) = match &operation {
            crate::ActorOperation::SupervisorSpawn(id) => {
                let supervisor = &self.service.supervisors[id.0 as usize];
                (
                    supervisor.backoff,
                    supervisor
                        .backoff_children()
                        .map(|child| supervisor.children[child].backoff)
                        .collect::<Vec<_>>(),
                    supervisor
                        .stop_bound_children()
                        .map(|(_, bound)| bound)
                        .collect::<Vec<_>>(),
                )
            }
            _ => (None, Vec::new(), Vec::new()),
        };
        let sizes: Vec<_> = match &operation {
            crate::ActorOperation::SupervisorSpawn(id) => self.service.supervisors[id.0 as usize]
                .children
                .iter()
                .filter(|c| c.is_set)
                // The declaration distinguishes an omitted maximum from an
                // explicit expression that evaluates to the zero placeholder.
                .flat_map(|c| [(c.count, -1), (c.max, 0)])
                .collect(),
            _ => Vec::new(),
        };
        let mailbox = match &operation {
            crate::ActorOperation::Spawn(id)
                if self.service.actors[id.0 as usize].mailbox_dynamic =>
            {
                Some(*id)
            }
            _ => None,
        };
        let intensity = match &operation {
            crate::ActorOperation::SupervisorSpawn(id) => {
                let supervisor = &self.service.supervisors[id.0 as usize];
                Some((supervisor.max_restarts, supervisor.window_ns))
            }
            _ => None,
        };
        if argument_order.len()
            + 2 * usize::from(intensity.is_some())
            + 2 * usize::from(mailbox.is_some())
            + 2 * child_backoffs.len()
            + stop_bounds.len()
            + sizes.len()
            != signature.params.len()
        {
            return Err("actor argument count differs from its protocol".into());
        }
        let mut args = Vec::new();
        let mut remaining = vec![0usize; values.len()];
        for &index in &argument_order {
            remaining[index] += 1;
        }
        for (index, parameter) in argument_order.into_iter().zip(&signature.params) {
            let source_ty = self.value_ty(values[index]).ok_or(SirLoweringError::from(
                "actor argument has no concrete type",
            ))?;
            remaining[index] -= 1;
            let value = if remaining[index] != 0
                && OwnKind::of_ty(&source_ty, self.service.checked_facts.rows())? == OwnKind::Owned
            {
                // One evaluated spawn argument may initialize both state and
                // an init parameter. Each owning destination needs its own
                // copy, created before either owner crosses the boundary.
                if self.service.checked_facts.rows()[&hew_types::TypeInstanceKey(source_ty.clone())]
                    .clone
                    == hew_types::CloneKind::None
                {
                    return Err(
                        "a non-cloneable spawn argument cannot initialize both state and an init parameter"
                            .into(),
                    );
                }
                self.emit_typed(
                    Provenance::Site(expression.site),
                    &source_ty,
                    SemOpKind::CopyValue {
                        source: Operand {
                            value: values[index],
                        },
                    },
                )?
            } else {
                values[index]
            };
            args.push(self.coerce_value(
                value,
                &parameter.ty,
                Provenance::Site(expression.site),
            )?);
        }
        if let Some(id) = mailbox {
            let Some(bounds) = self.lower_mailbox_bounds(id, &args)? else {
                return Ok(None);
            };
            args.extend(bounds);
        }
        let config_count = args.len();
        let inherited = backoff
            .map(|policy| {
                self.lower_supervisor_configuration(expression, policy, &args[..config_count])
            })
            .transpose()?;
        for own in child_backoffs {
            let value = match own {
                Some(policy) => {
                    self.lower_supervisor_configuration(expression, policy, &args[..config_count])?
                }
                None => inherited.ok_or(SirLoweringError::from("backoff child has no policy"))?,
            };
            let ty = self
                .value_ty(value)
                .ok_or(SirLoweringError::from("backoff value has no type"))?;
            let shape = self.service.require_aggregate_shape(&ty)?;
            for field in 0..2 {
                args.push(self.emit_typed(
                    Provenance::Site(expression.site),
                    &ResolvedTy::Duration,
                    SemOpKind::AggregateProjectCopy {
                        shape,
                        aggregate: crate::Operand { value },
                        field,
                    },
                )?);
            }
        }
        for bound in stop_bounds {
            args.push(self.lower_supervisor_configuration(
                expression,
                bound,
                &args[..config_count],
            )?);
        }
        for (size, default) in sizes {
            args.push(if let Some(size) = size {
                self.lower_supervisor_configuration(expression, size, &args[..config_count])?
            } else {
                self.emit_typed(
                    Provenance::Site(expression.site),
                    &ResolvedTy::I64,
                    SemOpKind::ConstInteger(default),
                )?
            });
        }
        if let Some((restarts, window)) = intensity {
            use hew_hir::node::SupervisorBound;
            for (bound, ty) in [(restarts, ResolvedTy::I64), (window, ResolvedTy::Duration)] {
                args.push(match bound {
                    SupervisorBound::Evaluated(id) => {
                        self.lower_supervisor_configuration(expression, id, &args[..config_count])?
                    }
                    SupervisorBound::Fixed(value) => self.emit_typed(
                        Provenance::Site(expression.site),
                        &ty,
                        if ty == ResolvedTy::Duration {
                            SemOpKind::ConstDuration(value)
                        } else {
                            SemOpKind::ConstInteger(i128::from(value))
                        },
                    )?,
                });
            }
        }
        self.current_site = Some(expression.site);
        let result = self.emit_actor_call(operation, signature, args)?;
        self.destroy_actor_temporaries(retained, result)?;
        Ok(result)
    }

    /// Bind the completed spawn values, including defaults. Re-evaluating
    /// their source expressions here would repeat caller effects on restart.
    fn lower_mailbox_bounds(
        &mut self,
        id: crate::ActorId,
        args: &[ValueId],
    ) -> Result<Option<[ValueId; 2]>, SirLoweringError> {
        let actor = &self.service.actors[id.0 as usize];
        let source = declaration(self.service.module, &actor.handle_ty)
            .ok_or(SirLoweringError::from("missing mailbox declaration"))?;
        let substitution =
            actor_substitution(&self.service.checked_facts, source, &actor.handle_ty)?;
        let bounds = source
            .mailbox_bounds
            .as_ref()
            .filter(|b| b.inputs.len() == args.len())
            .ok_or(SirLoweringError::from(
                "mailbox bindings differ from spawn keys",
            ))?;
        let previous = std::mem::replace(&mut self.substitution, substitution);
        for (binding, value) in bounds.inputs.iter().zip(args) {
            if let Some(binding) = binding {
                self.bindings.insert(*binding, BindingTarget::Value(*value));
            }
        }
        let capacity = self.lower_expr(&bounds.capacity)?;
        let waiters = if let Some(expr) = &bounds.waiters {
            if !self.is_open() {
                return Ok(None);
            }
            self.lower_expr(expr)?
        } else {
            capacity
        };
        for binding in bounds.inputs.iter().flatten() {
            self.bindings.remove(binding);
        }
        self.substitution = previous;
        Ok(self.is_open().then_some([capacity, waiters]))
    }

    /// Materialize defaults/init/start as one ordinary checked initializer.
    pub(super) fn bound_actor_spawn(
        &self,
        expression: &HirExpr,
        parameters: &[HirBinding],
    ) -> HirExpr {
        let mut spawn = expression.clone();
        spawn.ty = self.ty(&expression.ty);
        let HirExprKind::Spawn { args, .. } = &mut spawn.kind else {
            unreachable!()
        };
        for ((_, argument), parameter) in args.iter_mut().zip(parameters) {
            argument.ty = parameter.ty.clone();
            argument.kind = HirExprKind::BindingRef {
                name: parameter.name.clone(),
                resolved: hew_hir::ResolvedRef::Binding(parameter.id),
            };
            argument.intent = hew_hir::IntentKind::Consume;
        }
        spawn
    }

    fn actor_construction_function(
        &self,
        expression: &HirExpr,
        parameters: &[HirBinding],
    ) -> HirFn {
        let spawn = self.bound_actor_spawn(expression, parameters);
        HirFn {
            failure_domain: hew_types::CallableFailureDomain::HewFault,
            id: self.function.id,
            node: self.function.node,
            declaration: self.function.declaration,
            name: format!("{}::construction{}", self.function.name, expression.node.0),
            type_params: Vec::new(),
            params: parameters.to_vec(),
            var_self_receiver: None,
            terminal_receiver: None,
            return_ty: spawn.ty.clone(),
            body: HirBlock {
                node: expression.node,
                scope: hew_hir::ScopeId(0),
                statements: Vec::new(),
                tail: Some(Box::new(spawn)),
                ty: self.ty(&expression.ty),
                span: expression.span.clone(),
                exit: None,
                continues: false,
            },
            span: expression.span.clone(),
            is_generator: false,
            intrinsic_id: None,
        }
    }

    fn require_actor_construction(
        &mut self,
        expression: &HirExpr,
        parameters: &[HirBinding],
    ) -> Result<CallableId, SirLoweringError> {
        let instance = CallableInstance::ActorConstruction {
            enclosing: self.callable.id,
            site: expression.node,
        };
        if let Some(callable) = self
            .service
            .table
            .callables
            .iter()
            .find(|callable| callable.instance == instance)
        {
            return Ok(callable.id);
        }
        let function = self.actor_construction_function(expression, parameters);
        let signature = SemSignature {
            failure_domain: hew_types::CallableFailureDomain::HewFault,
            params: parameters
                .iter()
                .map(|parameter| {
                    Ok(SemAbiParam {
                        ty: parameter.ty.clone(),
                        passing: if OwnKind::of_ty(
                            &parameter.ty,
                            self.service.checked_facts.rows(),
                        )? == OwnKind::Owned
                        {
                            SemParamPassing::Consume
                        } else {
                            SemParamPassing::ReadOnly
                        },
                        caller_visible_projection: false,
                    })
                })
                .collect::<Result<Vec<_>, SirLoweringError>>()?,
            return_ty: function.return_ty.clone(),
        };
        self.service.require_signature_shapes(&signature)?;
        // Admitting a parameter's shape can admit its authored Clone first.
        let id = CallableId(
            u32::try_from(self.service.table.callables.len())
                .map_err(|_| SirLoweringError::from("too many callables"))?,
        );
        self.service.table.callables.push(SemCallable {
            id,
            function: function.id,
            declaration: function.declaration,
            instance,
            symbol: format!("__hew_construction_{}", id.0),
            source_origin: function_source_origin(self.service.module, &function),
            signature,
            call_conv: SemCallConv::Default,
            kind: SemCallableKind::HewDirect,
        });
        self.service
            .synthetic_sources
            .insert(id, (function, self.substitution.clone()));
        self.service.states.push(CallableState::Unreached);
        self.service.statuses.push(None);
        self.service.request_body(id);
        Ok(id)
    }

    /// A template runs once per initial member. Save its bound arguments
    /// before entering init, so a restart never repeats key side effects.
    fn capture_member_template(
        &mut self,
        expression: &HirExpr,
        parameters: &[HirBinding],
        values: &[crate::BoundaryOperand],
    ) -> Result<(), SirLoweringError> {
        let CallableInstance::SupervisorChild { supervisor, child } = self.callable.instance else {
            return Ok(());
        };
        let descriptor = &self.service.supervisors[supervisor.0 as usize];
        let declaration = &descriptor.children[child as usize];
        if expression.node != self.function.node
            || !declaration.is_set
            || declaration.restart == crate::SemRestartPolicy::Temporary
            || parameters.is_empty()
        {
            return Ok(());
        }
        let mut source = super::supervisor::declaration(self.service.module, &descriptor.handle_ty)
            .ok_or(SirLoweringError::from("template lost its supervisor"))?
            .clone();
        let owner = HirExpr {
            node: expression.node,
            site: expression.site,
            ty: source.owner.ty.clone(),
            intent: hew_hir::IntentKind::Read,
            span: expression.span.clone(),
            kind: HirExprKind::BindingRef {
                name: source.owner.name.clone(),
                resolved: hew_hir::ResolvedRef::Binding(source.owner.id),
            },
        };
        let mut args = vec![lower_initial_value_transfer(
            self,
            &owner,
            "template owner",
            OwnedBindingUse::Copy,
        )?];
        for (param, value) in parameters.iter().zip(values) {
            args.push(if value.decision == crate::BoundaryDecision::Move {
                self.emit_typed(
                    Provenance::Site(expression.site),
                    &param.ty,
                    SemOpKind::CopyValue {
                        source: value.operand.clone(),
                    },
                )?
            } else {
                value.operand.value
            });
        }
        source.params = parameters.to_vec();
        for param in &mut source.params {
            param.is_consume = false;
        }
        let spawn = self.bound_actor_spawn(expression, &source.params);
        let spawn = self.service.register_supervisor_expression(
            supervisor,
            &source,
            spawn,
            CallableInstance::SupervisorMember {
                supervisor,
                child,
                enclosing: self.callable.id,
                site: expression.node,
            },
            &format!("replay_{child}"),
            &self.substitution,
        )?;
        let keys = parameters.iter().map(|p| p.ty.clone()).collect();
        let operation = crate::ActorOperation::SupervisorReplay {
            supervisor,
            child,
            spawn,
            keys,
        };
        let signature = self.actor_signature(&operation)?;
        self.emit_actor_call(operation, signature, args)?;
        Ok(())
    }

    /// Copied defaults retain their HIR bindings. Constructor parameters must
    /// be distinct from every nested binding inside those defaults.
    pub(super) fn constructor_parameter(
        &self,
        index: usize,
        argument: &HirExpr,
        is_consume: bool,
    ) -> Result<HirBinding, SirLoweringError> {
        let base = self.service.module.first_synthetic_binding.0;
        let binding = u32::try_from(index)
            .ok()
            .and_then(|i| base.checked_add(i))
            .ok_or(SirLoweringError::from("too many constructor arguments"))?;
        Ok(HirBinding {
            id: hew_hir::BindingId(binding),
            name: format!("argument{index}"),
            ty: self.ty(&argument.ty),
            mutable: false,
            span: argument.span.clone(),
            is_consume,
            origin: hew_hir::BindingOrigin::Synthetic,
        })
    }

    fn lower_actor_construction(
        &mut self,
        expression: &HirExpr,
        written: &[(String, HirExpr)],
    ) -> Result<Option<ValueId>, SirLoweringError> {
        let mut values = Vec::new();
        let mut parameters = Vec::new();
        for (index, (_, argument)) in written.iter().enumerate() {
            let value = lower_initial_value_transfer(
                self,
                argument,
                "actor construction argument",
                if argument.intent == hew_hir::IntentKind::Consume {
                    OwnedBindingUse::Move
                } else {
                    OwnedBindingUse::Copy
                },
            )?;
            if !self.is_open() {
                return Ok(None);
            }
            let ty = self.ty(&argument.ty);
            values.push(crate::BoundaryOperand {
                operand: Operand { value },
                decision: if OwnKind::of_ty(&ty, self.service.checked_facts.rows())?
                    == OwnKind::Owned
                {
                    crate::BoundaryDecision::Move
                } else {
                    crate::BoundaryDecision::Copy
                },
            });
            parameters.push(self.constructor_parameter(index, argument, true)?);
        }
        self.capture_member_template(expression, &parameters, &values)?;
        let target = self.require_actor_construction(expression, &parameters)?;
        let signature = self
            .service
            .callable(target)
            .ok_or(SirLoweringError::from("missing construction callable"))?
            .signature
            .clone();
        self.finish_user_call(
            super::PreparedCallee::Direct { target, site: None },
            signature,
            values,
            &[],
            &[],
            true,
            None,
        )
    }

    pub(super) fn actor_signature(
        &self,
        operation: &crate::ActorOperation,
    ) -> Result<SemSignature, SirLoweringError> {
        operation
            .signature(
                &self.service.module.defs,
                &self.service.actors,
                &self.service.supervisors,
                |id| {
                    self.service
                        .callable(id)
                        .map(|callable| (&callable.instance, callable.signature.clone()))
                },
            )
            .map_err(SirLoweringError::from)
    }

    /// Transfer evaluated operands across one actor boundary and continue
    /// with its typed result.
    pub(super) fn emit_actor_call(
        &mut self,
        operation: crate::ActorOperation,
        signature: SemSignature,
        args: Vec<ValueId>,
    ) -> Result<Option<ValueId>, SirLoweringError> {
        let retains_cleanup_fault = operation.retains_cleanup_fault();
        let args: Vec<_> = args
            .into_iter()
            .zip(&signature.params)
            .map(|(value, parameter)| crate::BoundaryOperand {
                operand: Operand { value },
                decision: match parameter.passing {
                    SemParamPassing::Borrow => crate::BoundaryDecision::Borrow,
                    _ => crate::BoundaryDecision::Move,
                },
            })
            .collect();
        for arg in &args {
            if arg.decision == crate::BoundaryDecision::Move {
                self.owned_live.remove(&arg.operand.value);
            }
        }
        let (result, normal, continuation) = if signature.return_ty == ResolvedTy::Unit {
            (
                CallResult::Unit,
                Edge {
                    target: self.new_block(Vec::new()),
                    args: Vec::new(),
                },
                None,
            )
        } else {
            let ty = signature.return_ty;
            let own = OwnKind::of_ty(&ty, self.service.checked_facts.rows())?;
            let raw = self.fresh_value();
            let continuation = self.fresh_value();
            let target = self.new_block(vec![BlockArg {
                value: continuation,
                ty: ty.clone(),
                own,
            }]);
            (
                CallResult::Value(ValueDef { id: raw, ty, own }),
                Edge {
                    target,
                    args: vec![Operand { value: raw }],
                },
                Some(continuation),
            )
        };
        let failure = self.new_block(Vec::new());
        let normal_target = normal.target;
        let id = OpId(self.ops);
        self.ops += 1;
        if let (Some(value), Some(site)) = (continuation, self.current_site) {
            self.value_authored_sites.insert(value, site);
        }
        self.set_terminator(SemTerminator::ActorCall {
            id,
            operation,
            args,
            result,
            normal,
            unwind: CallUnwind::Cleanup(Edge {
                target: failure,
                args: Vec::new(),
            }),
        })?;
        let saved = self.control_state();
        self.current = failure;
        self.finish_fault_exit()?;
        self.restore_control_state(&saved);
        self.current = normal_target;
        if let Some(value) = continuation {
            if self.value_own_kind(value) == Some(OwnKind::Owned) {
                self.owned_live.insert(
                    value,
                    self.value_ty(value)
                        .ok_or(SirLoweringError::from("actor result lacks its type"))?,
                );
            }
        }
        if retains_cleanup_fault {
            self.cleanup_may_fail = true;
            self.dispatch_value_cleanup()?;
        }
        Ok(continuation)
    }

    pub(super) fn bind_actor_state(&mut self, source: &BodySource) -> Result<(), SirLoweringError> {
        let BodySource::Actor {
            actor,
            state_bindings,
            ..
        } = source
        else {
            return Ok(());
        };
        let descriptor = self
            .service
            .actors
            .get(actor.0 as usize)
            .ok_or_else(|| {
                SirLoweringError::from("actor body has no state descriptor".to_string())
            })?
            .clone();
        let abi = &self.callable.signature.params[0];
        if abi.ty != descriptor.state_ty || abi.passing != SemParamPassing::BorrowMut {
            return Err("actor body requires its exclusive state receiver".into());
        }
        self.params.insert(
            0,
            BlockArg {
                value: ValueId(0),
                ty: abi.ty.clone(),
                own: OwnKind::Guaranteed,
            },
        );
        // A supervisor layer forwards the child's state seat to proceed(),
        // but its source body has no bindings for the child's private fields.
        if matches!(
            self.callable.instance,
            CallableInstance::ActorSupervisorIntercept { .. }
        ) {
            if !state_bindings.is_empty() {
                return Err("supervisor interceptor unexpectedly binds actor fields".into());
            }
            return Ok(());
        }
        if state_bindings.len() != descriptor.fields.len() {
            return Err("actor body bindings differ from its complete state".into());
        }
        for (index, (binding, field)) in state_bindings.iter().zip(&descriptor.fields).enumerate() {
            if self.ty(&binding.ty) != field.ty {
                return Err("actor field binding changes its declared type".into());
            }
            let place = PlaceId(
                u32::try_from(self.places.len())
                    .map_err(|_| SirLoweringError::from("place count exceeds u32"))?,
            );
            self.places.push(crate::PlaceDecl {
                id: place,
                ty: field.ty.clone(),
                origin: PlaceOrigin::ActorState {
                    actor: *actor,
                    state: ValueId(0),
                    field: u32::try_from(index)
                        .map_err(|_| SirLoweringError::from("state field count exceeds u32"))?,
                    initialized: !(field.deferred && descriptor.init == Some(self.callable.id)),
                },
            });
            self.bindings
                .insert(binding.id, BindingTarget::Place(place));
            let declaration = self.source_bindings.len();
            self.source_bindings.push(Binding {
                id: crate::BindingId(
                    u32::try_from(declaration)
                        .map_err(|_| SirLoweringError::from("binding count exceeds u32"))?,
                ),
                name: binding.name.clone(),
                span: binding.span.clone(),
                mutable: field.mutable || descriptor.init == Some(self.callable.id),
                target: BindingTarget::Place(place),
                origin: binding.origin,
            });
            self.binding_declarations.insert(binding.id, declaration);
            // The actor owns these seats beyond this body's lexical scope.
            // No EndLifetime or implicit extraction belongs to the handler.
        }
        Ok(())
    }
}

impl Builder<'_, '_> {
    fn delivery_target(
        &mut self,
        receiver: &HirExpr,
    ) -> Result<(ValueId, ResolvedTy), SirLoweringError> {
        let ty = self.ty(&receiver.ty);
        let value =
            lower_initial_value_transfer(self, receiver, "sender target", OwnedBindingUse::Copy)?;
        if hew_types::actor_delivery::sender_parts(&ty.to_ty()).is_none()
            && hew_types::actor_delivery::policy_view_parts(&ty.to_ty()).is_none()
        {
            return Ok((value, ty));
        }
        let ResolvedTy::Named { args, .. } = &ty else {
            unreachable!()
        };
        let target_ty = args[0].clone();
        let shape = self.service.require_aggregate_shape(&ty)?;
        let target = self.emit_typed(
            crate::Provenance::Site(receiver.site),
            &target_ty,
            crate::SemOpKind::AggregateProjectCopy {
                shape,
                aggregate: Operand { value },
                field: 0,
            },
        )?;
        Ok((target, target_ty))
    }

    fn borrow_delivery_target(
        &mut self,
        receiver: &HirExpr,
        loans: &mut Vec<ValueId>,
        stable_tail: bool,
    ) -> Result<(ValueId, ResolvedTy), SirLoweringError> {
        let ty = self.ty(&receiver.ty);
        let value = self
            .lower_call_read(receiver, loans, stable_tail, true)?
            .value;
        if hew_types::actor_delivery::sender_parts(&ty.to_ty()).is_none()
            && hew_types::actor_delivery::policy_view_parts(&ty.to_ty()).is_none()
        {
            return Ok((value, ty));
        }
        let ResolvedTy::Named { args, .. } = &ty else {
            unreachable!()
        };
        let target_ty = args[0].clone();
        let shape = self.service.require_aggregate_shape(&ty)?;
        let target = self.emit_typed(
            crate::Provenance::Site(receiver.site),
            &target_ty,
            crate::SemOpKind::AggregateProjectBorrow {
                shape,
                aggregate: Operand { value },
                field: 0,
            },
        )?;
        loans.push(target);
        Ok((target, target_ty))
    }

    pub(super) fn lower_actor_message(
        &mut self,
        expression: &HirExpr,
    ) -> Result<ValueId, SirLoweringError> {
        let HirExprKind::ActorMessage {
            receiver,
            handler,
            args,
            evaluation_order,
            policy,
        } = &expression.kind
        else {
            unreachable!()
        };
        let (target, target_ty) = self.delivery_target(receiver)?;
        if !self.is_open() {
            return Ok(target);
        }
        let actor = self.service.require_actor(&target_ty)?;
        // A lambda actor declares one unnamed handler, so its message
        // selects that member. Every other actor selects by exact identity.
        let descriptor = &self.service.actors[actor.0 as usize];
        let handler = if self.service.module.defs.kind(*handler)
            == hew_types::DeclarationKind::RequestProtocol
        {
            match descriptor.handlers.as_slice() {
                [only] if descriptor.is_lambda() => only,
                _ => return Err("a lambda actor declares exactly one handler".into()),
            }
        } else {
            descriptor
                .handlers
                .iter()
                .find(|candidate| candidate.declaration == *handler)
                .ok_or(SirLoweringError::from(
                    "message description has no exact receive member",
                ))?
        }
        .clone();
        if !handler.owes_no_reply() {
            return Err("message description disagrees with its receive protocol".into());
        }
        let ty = self.ty(&expression.ty);
        let expected = hew_types::actor_delivery::message_type(
            target_ty.to_ty(),
            hew_types::Ty::Tuple(handler.params.iter().map(ResolvedTy::to_ty).collect()),
            *policy,
        );
        if ty.to_ty() != expected {
            return Err("message description changes its checked value type".into());
        }
        let values = match self.lower_actor_payload(args, &handler.params, evaluation_order)? {
            std::ops::ControlFlow::Continue(values) => values,
            std::ops::ControlFlow::Break(value) => return Ok(value),
        };
        let payload_ty = ResolvedTy::Tuple(handler.params);
        let fields = values
            .iter()
            .map(|value| Operand { value: *value })
            .collect();
        let shape = self.service.require_aggregate_shape(&payload_ty)?;
        let payload = self.emit_typed(
            crate::Provenance::Site(expression.site),
            &payload_ty,
            crate::SemOpKind::AggregateMake { shape, fields },
        )?;
        for value in values {
            self.owned_live.remove(&value);
        }
        let message = self.emit_typed(
            crate::Provenance::Site(expression.site),
            &ResolvedTy::U32,
            crate::SemOpKind::ConstInteger(i128::from(handler.message_id)),
        )?;
        let metadata = self.metadata_snapshot()?;
        self.make_delivery_record(expression, vec![target, message, payload, metadata])
    }

    fn lower_actor_timer(
        &mut self,
        expression: &HirExpr,
        receiver: &HirExpr,
        args: &[HirExpr],
        method: hew_types::DefId,
        policy: hew_types::actor_delivery::SendPolicy,
        evaluation_order: &[usize],
    ) -> Result<ValueId, SirLoweringError> {
        let view_ty = self.ty(&receiver.ty);
        let source_ty = view_ty.to_ty();
        let (target_ty, selected) = hew_types::actor_delivery::timer_view_parts(&source_ty).ok_or(
            SirLoweringError::from("timer schedule has no checked timer view"),
        )?;
        if policy != selected {
            return Err("timer schedule changes its admission policy".into());
        }
        let target_ty = ResolvedTy::from_ty(target_ty)
            .map_err(|error| SirLoweringError::from(error.to_string()))?;
        let actor = self.service.require_actor(&target_ty)?;
        let handler = self.service.actors[actor.0 as usize]
            .handlers
            .iter()
            .find(|handler| handler.declaration == method && handler.owes_no_reply())
            .cloned()
            .ok_or(SirLoweringError::from(
                "timer schedule has no exact one-way handler",
            ))?;
        let view =
            lower_initial_value_transfer(self, receiver, "timer view", OwnedBindingUse::Copy)?;
        if !self.is_open() {
            return Ok(view);
        }
        let shape = self.service.require_aggregate_shape(&view_ty)?;
        let mut inputs = Vec::new();
        for (field, ty) in [
            target_ty,
            ResolvedTy::Duration,
            ResolvedTy::Duration,
            ResolvedTy::Bool,
        ]
        .iter()
        .enumerate()
        {
            inputs.push(
                self.emit_typed(
                    crate::Provenance::Site(expression.site),
                    ty,
                    crate::SemOpKind::AggregateProjectCopy {
                        shape,
                        aggregate: Operand { value: view },
                        field: u32::try_from(field)
                            .map_err(|_| SirLoweringError::from("timer field index"))?,
                    },
                )?,
            );
        }
        let values = match self.lower_actor_payload(args, &handler.params, evaluation_order)? {
            std::ops::ControlFlow::Continue(values) => values,
            std::ops::ControlFlow::Break(value) => return Ok(value),
        };
        let payload_ty = ResolvedTy::Tuple(handler.params);
        let shape = self.service.require_aggregate_shape(&payload_ty)?;
        let payload = self.emit_typed(
            crate::Provenance::Site(expression.site),
            &payload_ty,
            crate::SemOpKind::AggregateMake {
                shape,
                fields: values
                    .iter()
                    .map(|value| Operand { value: *value })
                    .collect(),
            },
        )?;
        for value in values {
            self.owned_live.remove(&value);
        }
        inputs.push(payload);
        if self.metadata.is_some() {
            inputs.push(self.metadata_snapshot()?);
        }
        let operation = crate::ActorOperation::TimerSchedule {
            metadata: self.metadata.is_some(),
            actor,
            message: handler.message_id,
            policy,
        };
        let signature = self.actor_signature(&operation)?;
        self.service.require_signature_shapes(&signature)?;
        self.current_site = Some(expression.site);
        self.emit_actor_call(operation, signature, inputs)?
            .ok_or_else(|| SirLoweringError::from("timer schedule has no cancellation handle"))
    }

    fn make_delivery_record(
        &mut self,
        expression: &HirExpr,
        fields: Vec<ValueId>,
    ) -> Result<ValueId, SirLoweringError> {
        let shape = self
            .service
            .require_aggregate_shape(&self.ty(&expression.ty))?;
        let value = self.emit(
            expression,
            crate::SemOpKind::AggregateMake {
                shape,
                fields: fields
                    .iter()
                    .map(|value| Operand { value: *value })
                    .collect(),
            },
        )?;
        for field in fields {
            self.owned_live.remove(&field);
        }
        Ok(value)
    }

    #[expect(
        clippy::too_many_lines,
        reason = "delivery lowering keeps sealed-owner transfer and admission in one operation"
    )]
    pub(super) fn lower_actor_delivery(
        &mut self,
        expression: &HirExpr,
    ) -> Result<ValueId, SirLoweringError> {
        use hew_types::actor_delivery::ActorDeliveryCall;
        let HirExprKind::ActorDelivery {
            receiver,
            args,
            operation,
        } = &expression.kind
        else {
            unreachable!()
        };
        match operation {
            ActorDeliveryCall::Intercept(operation) => {
                self.lower_interceptor_operation(expression, receiver, args, *operation)
            }
            ActorDeliveryCall::Resume {
                policy,
                source_method: expected_source_method,
                method,
                redirect,
            } => {
                let mut request_ty = self.ty(&receiver.ty);
                let mut request = lower_initial_value_transfer(
                    self,
                    receiver,
                    "sealed request recovery",
                    OwnedBindingUse::Move,
                )?;
                if !self.is_open() {
                    return Ok(request);
                }
                if matches!(&request_ty, ResolvedTy::Named { head, .. } if *head == hew_types::KnownDecl::SendFailure.head())
                {
                    let shape = self.service.require_aggregate_shape(&request_ty)?;
                    let fields = self.emit_destructure_value(
                        request,
                        &request_ty,
                        shape,
                        crate::Provenance::Site(expression.site),
                    )?;
                    let [_, message] = fields.as_slice() else {
                        return Err("rejection lacks its sealed request".into());
                    };
                    request = message.id;
                    request_ty = message.ty.clone();
                }
                let destination = if *redirect {
                    let [destination] = args.as_slice() else {
                        return Err("request redirection requires its checked target".into());
                    };
                    Some(self.delivery_target(destination)?)
                } else {
                    None
                };
                let shape = self.service.require_aggregate_shape(&request_ty)?;
                let fields = self.emit_destructure_value(
                    request,
                    &request_ty,
                    shape,
                    crate::Provenance::Site(expression.site),
                )?;
                let [original, _, payload, metadata] = fields.as_slice() else {
                    return Err("sealed request lacks its address and payload owner".into());
                };
                // Completion requests keep the snapshot inside the envelope.
                self.emit_destroy(metadata.id)?;
                let (target, target_ty) = destination.unwrap_or((original.id, original.ty.clone()));
                let actor = self.service.require_actor(&target_ty)?;
                let handler = self.service.actors[actor.0 as usize]
                    .handlers
                    .iter()
                    .find(|handler| {
                        handler.declaration == *method
                            || self.service.module.defs.kind(*method)
                                == hew_types::DeclarationKind::RequestProtocol
                    })
                    .ok_or(SirLoweringError::from(
                        "request recovery lacks its checked handler",
                    ))?;
                let source_ty = request_ty.to_ty();
                let (_, payload_ty, source_policy) =
                    hew_types::actor_delivery::message_parts(&source_ty).ok_or(
                        SirLoweringError::from("recovery input is not a checked message"),
                    )?;
                let (source_method, params, _, _) = hew_types::actor_delivery::request_parts(
                    payload_ty,
                )
                .ok_or(SirLoweringError::from(
                    "recovery input lacks its sealed completion protocol",
                ))?;
                let source_handler = source_method.id.declaration();
                if source_policy != *policy
                    || source_handler != *expected_source_method
                    || *params
                        != hew_types::Ty::Tuple(
                            handler.params.iter().map(ResolvedTy::to_ty).collect(),
                        )
                {
                    return Err("request recovery changes its checked protocol".into());
                }
                let protocol = crate::ActorCallProtocol {
                    actor,
                    message: handler.message_id,
                    target: target_ty,
                    result: self.ty(&expression.ty),
                    policy: *policy,
                    sealed: true,
                    metadata: false,
                };
                self.service.actors[actor.0 as usize]
                    .ask_signature(&self.service.module.defs, &protocol)?;
                let shape = self.service.require_aggregate_shape(&payload.ty)?;
                let payload = self.emit_destructure_value(
                    payload.id,
                    &payload.ty,
                    shape,
                    crate::Provenance::Site(expression.site),
                )?;
                let [owner] = payload.as_slice() else {
                    return Err("sealed request must contain one runtime owner".into());
                };
                self.owned_live.remove(&owner.id);
                let inputs = vec![
                    crate::BoundaryOperand {
                        operand: Operand { value: target },
                        decision: crate::BoundaryDecision::Borrow,
                    },
                    crate::BoundaryOperand {
                        operand: Operand { value: owner.id },
                        decision: crate::BoundaryDecision::Move,
                    },
                ];
                self.finish_actor_ask(expression, protocol, inputs, &[])
            }
            ActorDeliveryCall::TimerView { after, overdue, .. } => {
                let (target, _) = self.delivery_target(receiver)?;
                let mut timing = Vec::new();
                for arg in args {
                    timing.push(lower_initial_value_transfer(
                        self,
                        arg,
                        "timer timing",
                        OwnedBindingUse::Copy,
                    )?);
                }
                let after_index = usize::from(overdue.is_some_and(|index| index < *after));
                let after_value = *timing
                    .get(after_index)
                    .ok_or(SirLoweringError::from("timer view lacks its delay"))?;
                let overdue_value = if overdue.is_some() {
                    *timing.get(1 - after_index).ok_or(SirLoweringError::from(
                        "timer view lacks its overdue duration",
                    ))?
                } else {
                    self.emit_typed(
                        crate::Provenance::Site(expression.site),
                        &ResolvedTy::Duration,
                        crate::SemOpKind::ConstDuration(0),
                    )?
                };
                let has_overdue = self.emit_typed(
                    crate::Provenance::Site(expression.site),
                    &ResolvedTy::Bool,
                    crate::SemOpKind::ConstBool(overdue.is_some()),
                )?;
                self.make_delivery_record(
                    expression,
                    vec![target, after_value, overdue_value, has_overdue],
                )
            }
            ActorDeliveryCall::TimerSchedule {
                method,
                policy,
                evaluation_order,
            } => self.lower_actor_timer(
                expression,
                receiver,
                args,
                *method,
                *policy,
                evaluation_order,
            ),
            ActorDeliveryCall::Policy { .. } => {
                let (target, _) = self.delivery_target(receiver)?;
                self.make_delivery_record(expression, vec![target])
            }
            ActorDeliveryCall::Readdress { .. } => {
                let [destination] = args.as_slice() else {
                    return Err("readdressing requires one destination".into());
                };
                // Keep the original description alive through destination evaluation.
                let message = lower_initial_value_transfer(
                    self,
                    receiver,
                    "readdressed message",
                    OwnedBindingUse::Move,
                )?;
                let (target, _) = self.delivery_target(destination)?;
                let ty = self.ty(&receiver.ty);
                let shape = self.service.require_aggregate_shape(&ty)?;
                let fields = self.emit_destructure_value(
                    message,
                    &ty,
                    shape,
                    crate::Provenance::Site(expression.site),
                )?;
                let [_, message, payload, metadata] = fields.as_slice() else {
                    return Err(
                        "message description must contain its target, member and payload".into(),
                    );
                };
                self.make_delivery_record(
                    expression,
                    vec![target, message.id, payload.id, metadata.id],
                )
            }
            ActorDeliveryCall::Submit { .. } => self
                .lower_actor_boundary(expression)?
                .ok_or_else(|| SirLoweringError::from("submission has no result")),
            ActorDeliveryCall::AwaitStopped => match self.lower_actor_boundary(expression)? {
                Some(end) => Ok(end),
                None => self.emit(expression, SemOpKind::ConstUnit),
            },
            ActorDeliveryCall::MailboxLimits => self
                .lower_actor_boundary(expression)?
                .ok_or_else(|| SirLoweringError::from("mailbox operation has no result")),
            ActorDeliveryCall::Stop
            | ActorDeliveryCall::Terminate
            | ActorDeliveryCall::AwaitRestarted => {
                self.lower_actor_boundary(expression)?;
                self.emit(expression, SemOpKind::ConstUnit)
            }
        }
    }

    /// `pid.stream()`: create a bounded pipe, start the producer turn with
    /// the request and its sink, and continue with the stream half.
    pub(super) fn lower_actor_stream(
        &mut self,
        expression: &HirExpr,
    ) -> Result<ValueId, SirLoweringError> {
        let HirExprKind::ActorGenStream {
            receiver,
            handler,
            args,
            evaluation_order,
        } = &expression.kind
        else {
            unreachable!()
        };
        let (target, target_ty) = self.delivery_target(receiver)?;
        if !self.is_open() {
            return Ok(target);
        }
        let actor = self.service.require_actor(&target_ty)?;
        let handler = self.service.actors[actor.0 as usize]
            .handlers
            .iter()
            .find(|candidate| candidate.declaration == *handler && candidate.stream.is_some())
            .ok_or(SirLoweringError::from(
                "stream request has no exact producer member",
            ))?
            .clone();
        let stream_ty = self.ty(&expression.ty);
        let Some(sink_ty) = handler.params.last() else {
            return Err("stream producer lacks its sink parameter".into());
        };
        if crate::pipe_parts(&stream_ty, sink_ty) != handler.stream.as_ref()
            || handler.params.len() != args.len() + 1
        {
            return Err("stream request disagrees with its producer protocol".into());
        }
        let mut values = match self.lower_actor_payload(
            args,
            &handler.params[..args.len()],
            evaluation_order,
        )? {
            std::ops::ControlFlow::Continue(values) => values,
            std::ops::ControlFlow::Break(value) => return Ok(value),
        };
        let provenance = crate::Provenance::Site(expression.site);
        let (stream, sink) = self.emit_stream_pipe(&stream_ty, sink_ty, provenance.clone())?;
        values.push(sink);
        let payload_ty = ResolvedTy::Tuple(handler.params.clone());
        let shape = self.service.require_aggregate_shape(&payload_ty)?;
        let payload = self.emit_typed(
            provenance.clone(),
            &payload_ty,
            crate::SemOpKind::AggregateMake {
                shape,
                fields: values
                    .iter()
                    .map(|value| Operand { value: *value })
                    .collect(),
            },
        )?;
        for value in values {
            self.owned_live.remove(&value);
        }
        let operation = crate::ActorOperation::StreamStart {
            metadata: self.metadata.is_some(),
            actor,
            message: handler.message_id,
            target: target_ty,
        };
        let signature = self.actor_signature(&operation)?;
        let mut inputs = vec![target, payload];
        if self.metadata.is_some() {
            inputs.push(self.metadata_snapshot()?);
        }
        self.current_site = Some(expression.site);
        if self
            .emit_actor_call(operation, signature, inputs)?
            .is_some()
        {
            return Err("stream start has no result".into());
        }
        Ok(stream)
    }

    /// Both pipe halves are owned; the stream stays live for the caller and
    /// the sink transfers into the producer's request.
    fn emit_stream_pipe(
        &mut self,
        stream_ty: &ResolvedTy,
        sink_ty: &ResolvedTy,
        provenance: crate::Provenance,
    ) -> Result<(ValueId, ValueId), SirLoweringError> {
        self.service.require_type_facts(stream_ty)?;
        self.service.require_type_facts(sink_ty)?;
        let stream = self.fresh_value();
        let sink = self.fresh_value();
        let id = OpId(self.ops);
        self.append_op(crate::SemOp {
            id,
            results: vec![
                ValueDef {
                    id: stream,
                    ty: stream_ty.clone(),
                    own: OwnKind::Owned,
                },
                ValueDef {
                    id: sink,
                    ty: sink_ty.clone(),
                    own: OwnKind::Owned,
                },
            ],
            kind: crate::SemOpKind::StreamPipe {
                capacity: STREAM_PIPE_CAPACITY,
            },
            provenance,
        })?;
        self.ops += 1;
        self.owned_live.insert(stream, stream_ty.clone());
        Ok((stream, sink))
    }
}

/// Elements a producer may run ahead of its consumer before it parks.
const STREAM_PIPE_CAPACITY: u32 = 16;
