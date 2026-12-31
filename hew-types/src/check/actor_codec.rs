//! The receive members an imported actor handle addresses and whether their payloads cross
//! the wire. A remote payload is data whose every record and enum is
//! `#[wire]`.

use super::Checker;
use crate::runtime_call::ServiceOp;
use crate::{ResolvedTy, Ty};

/// Every actor type `ty` names, outermost first.
fn collect_actors(ty: &Ty, actors: &mut Vec<Ty>) {
    if matches!(
        ty,
        Ty::Named {
            head: crate::TypeHead::Actor(_),
            ..
        }
    ) {
        actors.push(ty.clone());
    }
    ty.map_children(&mut |child| {
        collect_actors(child, actors);
        child.clone()
    });
}

/// The generic binders `ty` names, in first-seen order.
fn collect_params(ty: &Ty, parameters: &mut Vec<crate::ParamHead>) {
    if let Ty::Named {
        head: crate::TypeHead::Param(parameter),
        args,
    } = ty
    {
        if args.is_empty() && !parameters.contains(parameter) {
            parameters.push(*parameter);
        }
    }
    ty.map_children(&mut |child| {
        collect_params(child, parameters);
        child.clone()
    });
}

impl Checker {
    pub(super) fn select_wire_actor_codecs(&mut self) {
        let mut instances = Vec::new();
        for (site, ty) in &self.expr_types {
            let mut actors = Vec::new();
            collect_actors(&self.subst.resolve(ty), &mut actors);
            instances.extend(actors.into_iter().map(|actor| (actor, site.clone())));
        }
        // A concrete actor can occur at both an argument and its enclosing
        // Export<A> result. Attribute each instance to its first source site,
        // independently of the expression table's hash iteration order.
        instances.sort_by_key(|(_, site)| (site.module_idx, site.start, site.end));
        let indices = std::sync::Arc::clone(&self.file_span_indices);
        let mut seen = std::collections::HashSet::new();
        for (instance, site) in instances {
            if instance.has_inference_var() {
                continue;
            }
            // A generic instance is reported only where it is offered or
            // received; elsewhere it is ordinary local use of a generic actor.
            let generic = instance.has_type_parameters();
            let report = !generic
                || matches!(
                    self.method_call_rewrites.get(&site),
                    Some(super::MethodCallRewrite::RewriteToFunction {
                        target: super::CallTarget::Runtime(crate::RuntimeCallFamily::Service(
                            ServiceOp::Export | ServiceOp::Receive
                        )),
                        ..
                    })
                );
            if !seen.insert((instance.clone(), report)) {
                continue;
            }
            self.select_wire_actor_instance(&instance, &site, &indices, report);
        }
    }

    /// Discharge a known actor at its use, and an abstract actor at the
    /// application that fixes its identity, including through wrapper calls.
    pub(super) fn require_service_interface(
        &mut self,
        actor: &Ty,
        operation: ServiceOp,
        span: &super::Span,
    ) {
        if !matches!(
            operation,
            ServiceOp::Receive | ServiceOp::Export | ServiceOp::Publish | ServiceOp::Lookup
        ) {
            return;
        }
        self.record_generic_requirement(
            super::types::GenericRequirementKind::Service(operation),
            actor,
            span,
        );
    }

    /// Intern the exact descriptor checked at this concrete acquisition.
    pub(super) fn check_service_contract(
        &mut self,
        actor: &Ty,
        operation: ServiceOp,
        span: &super::Span,
        facts: &crate::TypeFactService,
    ) -> Option<crate::TypeError> {
        // Local publications need no codec. Absence of a complete remote
        // interface leaves the local handle usable but cannot mint a peer grant.
        if matches!(operation, ServiceOp::Publish | ServiceOp::Lookup) {
            let (head, _) = actor.actor_handle_identity()?;
            let protocol = self
                .actor_protocol_descriptors
                .get(self.defs.path(head.id.declaration()))?;
            if !protocol.handlers.iter().any(|handler| handler.wire) {
                return None;
            }
        } else if let Some(error) = self.service_interface_error(actor, operation, span) {
            return Some(error);
        }
        let (head, args) = actor.actor_handle_identity()?;
        let args = args
            .iter()
            .map(ResolvedTy::from_ty)
            .collect::<Result<Vec<_>, _>>()
            .ok()?;
        let parameters = &self.type_defs.get(&head.id)?.type_params;
        let protocol = self
            .actor_protocol_descriptors
            .get_mut(self.defs.path(head.id.declaration()))?;
        if protocol.service_contracts.contains_key(&args) || parameters.len() != args.len() {
            return None;
        }
        match facts.service_descriptor(protocol, parameters, &args, self.pointer_width) {
            Ok(bytes) => {
                protocol.service_contracts.insert(args, bytes.into());
                None
            }
            Err(reason) => {
                let suggestion = if reason.starts_with(crate::service_contract::AMBIGUOUS_NAME) {
                    crate::service_contract::AMBIGUOUS_NAME_HELP
                } else {
                    "expose a smaller interface or split the service into separate interfaces"
                };
                Some(
                    crate::TypeError::new(
                        super::TypeErrorKind::WireServiceContract,
                        span.clone(),
                        format!(
                            "cannot exchange service `{}`: {reason}",
                            actor.user_facing()
                        ),
                    )
                    .with_suggestion(suggestion),
                )
            }
        }
    }

    /// An export exposes only the wire operations. An imported handle must
    /// be callable through every receive member of its requested type.
    pub(super) fn service_interface_error(
        &self,
        actor: &Ty,
        operation: ServiceOp,
        span: &super::Span,
    ) -> Option<crate::TypeError> {
        let Some(protocol) = actor.actor_handle_identity().and_then(|(head, _)| {
            self.actor_protocol_descriptors
                .get(self.defs.path(head.id.declaration()))
        }) else {
            return (!actor.contains_error()).then(|| {
                crate::TypeError::new(
                    super::TypeErrorKind::ActorRequired,
                    span.clone(),
                    format!(
                        "a service requires an actor or interface, found `{}`",
                        actor.user_facing()
                    ),
                )
            });
        };
        if operation == ServiceOp::Export && protocol.handlers.iter().any(|handler| handler.wire) {
            return None;
        }
        let unwired: Vec<String> = protocol
            .handlers
            .iter()
            .filter(|handler| !handler.wire)
            .map(|handler| format!("`{}`", handler.name))
            .collect();
        let actor = crate::short_name(&protocol.actor_name);
        let (message, help) = if protocol.handlers.is_empty() {
            (
                format!("actor `{actor}` cannot cross nodes: it has no receive handlers"),
                format!("declare a `#[wire] receive fn` on `{actor}` for peers to call"),
            )
        } else if unwired.is_empty() {
            return None;
        } else {
            let (noun, verb) = if unwired.len() == 1 {
                ("handler", "lacks")
            } else {
                ("handlers", "lack")
            };
            (
                format!(
                    "actor `{actor}` cannot cross nodes: receive {noun} {} {verb} `#[wire]`",
                    unwired.join(", ")
                ),
                format!(
                    "receive the published interface or mark each public handler of `{actor}` with `#[wire]`"
                ),
            )
        };
        Some(
            crate::TypeError::new(super::TypeErrorKind::ServiceWire, span.clone(), message)
                .with_suggestion(help),
        )
    }

    /// Record which instance of an actor's wire handlers crosses nodes. A
    /// generic instance records its binders, so each instantiation that
    /// satisfies the payload check at its binders' bounds is admitted.
    fn select_wire_actor_instance(
        &mut self,
        instance: &Ty,
        site: &crate::SpanKey,
        indices: &hew_parser::module::FileSpanIndices,
        report: bool,
    ) {
        let Ty::Named {
            head: crate::TypeHead::Actor(head),
            args,
        } = instance
        else {
            return;
        };
        let Some(definition) = self.head_type_def(crate::TypeHead::Actor(*head)) else {
            return;
        };
        let type_params = definition.type_params.clone();
        let actor_key = self.defs.path(head.id.declaration()).to_owned();
        let Some(protocol) = self.actor_protocol_descriptors.get(&actor_key) else {
            return;
        };
        let mut valid = protocol.handlers.iter().any(|handler| handler.wire);
        if !valid {
            return;
        }
        let facts = self.data_facts();
        let mut unsettled = None;
        for handler in protocol.handlers.iter().filter(|handler| handler.wire) {
            for ty in handler
                .param_tys
                .iter()
                .chain(std::iter::once(&handler.return_ty))
            {
                let Some(ty) = self.instantiate_handler_type(ty, &type_params, args) else {
                    valid = false;
                    unsettled = Some(ty.to_ty());
                    continue;
                };
                if let Some(reason) = self.remote_payload_error(&facts, &ty) {
                    valid = false;
                    if !report {
                        continue;
                    }
                    let message = Self::not_data_message(
                        &format!("wire handler `{}`", handler.wire_declaration),
                        &reason,
                    );
                    let mut error = crate::TypeError::new(
                        super::TypeErrorKind::BoundsNotSatisfied,
                        site.start..site.end,
                        message,
                    );
                    error.source_module = indices.module_name(site.module_idx).map(str::to_owned);
                    self.errors.push(error);
                }
            }
        }
        if let Some(ty) = unsettled {
            let module = indices.module_name(site.module_idx).map(str::to_owned);
            self.report_unsettled_type(&ty, site.start..site.end, module);
        }
        if !valid {
            return;
        }
        let mut parameters = Vec::new();
        for arg in args {
            collect_params(arg, &mut parameters);
        }
        let Ok(args) = args
            .iter()
            .map(ResolvedTy::from_ty)
            .collect::<Result<Vec<_>, _>>()
        else {
            let module = indices.module_name(site.module_idx).map(str::to_owned);
            self.report_unsettled_type(instance, site.start..site.end, module);
            return;
        };
        let protocol = self
            .actor_protocol_descriptors
            .get_mut(&actor_key)
            .expect("selected actor protocol");
        for handler in protocol.handlers.iter_mut().filter(|handler| handler.wire) {
            let receiver = crate::actor_protocol::ActorRemoteReceiver {
                parameters: parameters.clone(),
                args: args.clone(),
            };
            if !handler.remote_receivers.contains(&receiver) {
                handler.remote_receivers.push(receiver);
            }
        }
    }
}

impl Checker {
    /// Report a type the compiler failed to settle. A program that already has
    /// an error can leave one unsettled.
    fn report_unsettled_type(
        &mut self,
        ty: &Ty,
        span: hew_parser::ast::Span,
        module: Option<String>,
    ) {
        if self
            .errors
            .iter()
            .any(|error| error.severity == crate::error::Severity::Error)
        {
            return;
        }
        let mut error = crate::TypeError::new(
            super::TypeErrorKind::CheckerInvariant,
            span,
            format!(
                "`{}` was not settled for the wire protocol",
                ty.user_facing()
            ),
        );
        error.source_module = module;
        self.errors.push(error);
    }

    /// A published handler type at the actor instance `args` select.
    fn instantiate_handler_type(
        &self,
        ty: &ResolvedTy,
        parameters: &[crate::ParamHead],
        args: &[Ty],
    ) -> Option<ResolvedTy> {
        // A protocol names an associated type by its binder, which an instance
        // of the parameter it projects from does not reach.
        let projected = self.project_assoc_types(&ty.to_ty());
        let instance = self.instantiate_type_def_member(&projected, parameters, args);
        ResolvedTy::from_ty(&self.finalize_type_for_handoff(&instance)).ok()
    }

    /// An actor can publish a composed interface without forwarding its
    /// messages. Keep the implementation's local indices and private members.
    pub(super) fn bind_service_interface(
        &mut self,
        actor: &hew_parser::ast::ActorDecl,
        identity: &str,
    ) {
        let Some(bounds) = &actor.super_traits else {
            return;
        };
        for bound in bounds {
            let Some((_, span)) = bound.path.segments.last() else {
                continue;
            };
            // Trait bounds share the actor header but grant no wire access.
            if self.resolve_trait_path(&bound.path).is_some() {
                continue;
            }
            let Some((owner, contract, arguments)) = self.resolve_service_interface(bound, span)
            else {
                continue;
            };
            let parameters = &self.type_defs[&owner].type_params;
            let actuals: Vec<_> = arguments.iter().map(ResolvedTy::to_ty).collect();
            let signatures: Vec<_> = contract
                .handlers
                .iter()
                .map(|required| {
                    let instantiate =
                        |ty: &ResolvedTy| self.instantiate_handler_type(ty, parameters, &actuals);
                    let params: Option<Vec<_>> =
                        required.param_tys.iter().map(instantiate).collect();
                    params.zip(instantiate(&required.return_ty))
                })
                .collect();
            let Some(provider) = self.actor_protocol_descriptors.get_mut(identity) else {
                continue;
            };
            if provider.service_interface.is_some() {
                self.report_error(
                    super::TypeErrorKind::ServiceInterface,
                    span,
                    "combine the service interfaces in a single interface declaration".to_owned(),
                );
                return;
            }
            let mut errors = Vec::new();
            for handler in &mut provider.handlers {
                handler.wire = false;
            }
            for (required, signature) in contract.handlers.iter().zip(signatures) {
                let Some(handler) = provider
                    .handlers
                    .iter_mut()
                    .find(|h| h.name == required.name)
                else {
                    errors.push(format!(
                        "actor `{identity}` lacks receive handler `{}` required by `{}`. Add a matching `receive fn`",
                        required.name, bound.path
                    ));
                    continue;
                };
                if signature.is_none_or(|(params, return_ty)| {
                    handler.param_tys != params || handler.return_ty != return_ty
                }) || self.receive_fails_methods.contains(&handler.declaration)
                    != self.receive_fails_methods.contains(&required.declaration)
                {
                    errors.push(format!(
                        "receive handler `{identity}.{}` has a different signature from `{}`. Match its parameter types, reply and `fails` clause",
                        handler.name, required.wire_declaration
                    ));
                    continue;
                }
                handler.wire = true;
                handler
                    .wire_declaration
                    .clone_from(&required.wire_declaration);
            }
            provider.wire_owner.clone_from(&contract.wire_owner);
            provider.service_interface = Some((owner, arguments));
            for error in errors {
                self.report_error(super::TypeErrorKind::ServiceHandler, span, error);
            }
        }
    }

    fn resolve_service_interface(
        &mut self,
        bound: &hew_parser::ast::TraitBound,
        span: &hew_parser::ast::Span,
    ) -> Option<(
        crate::NominalId,
        crate::ActorProtocolDescriptor,
        Vec<ResolvedTy>,
    )> {
        if !bound.assoc_type_bindings.is_empty() {
            self.report_error(
                super::TypeErrorKind::ServiceInterface,
                span,
                "remove associated type bindings from the service interface".to_owned(),
            );
            return None;
        }
        let Some(super::scope::Resolution::Nominal(owner)) = self.resolve_type_path(&bound.path)
        else {
            self.report_error(
                super::TypeErrorKind::UndefinedType,
                span,
                format!(
                    "unknown service interface `{}`. Check its spelling or import the interface",
                    bound.path
                ),
            );
            return None;
        };
        if !self.check_declaration_visible(owner.declaration(), span) {
            return None;
        }
        let key = self.defs.path(owner.declaration());
        let Some(contract) = self
            .actor_protocol_descriptors
            .get(key)
            .filter(|d| d.is_interface)
            .cloned()
        else {
            self.report_error(
                super::TypeErrorKind::ServiceInterface,
                span,
                format!("expected a service interface, found `{key}`. Name an `interface` declaration in the actor header"),
            );
            return None;
        };
        let parameters = self.type_defs.get(&owner)?.type_params.clone();
        let arguments: Vec<_> = bound
            .type_args
            .iter()
            .flatten()
            .map(|arg| self.resolve_type_expr(arg))
            .collect();
        if arguments.len() != parameters.len() {
            self.report_error(
                super::TypeErrorKind::ArityMismatch,
                span,
                format!(
                    "interface `{}` expects {} type arguments",
                    bound.path,
                    parameters.len()
                ),
            );
            return None;
        }
        self.enforce_nominal_instantiation_bounds(owner, &arguments, span);
        let mut resolved = Vec::with_capacity(arguments.len());
        for argument in &arguments {
            let argument = self.intern_associated_schema_type(argument);
            let Ok(argument) = ResolvedTy::from_ty(&argument) else {
                self.report_unsettled_type(&argument, span.clone(), self.current_module.clone());
                return None;
            };
            resolved.push(argument);
        }
        Some((owner, contract, resolved))
    }
}
