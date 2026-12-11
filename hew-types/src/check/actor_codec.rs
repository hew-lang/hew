//! The receive members an imported actor handle addresses and whether their payloads cross
//! the wire. A remote payload is data whose every record and enum is
//! `#[wire]` (D524).

use super::Checker;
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
        self.reject_unwired_service_interfaces();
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
        let services = self.service_sites();
        let mut seen = std::collections::HashSet::new();
        for (instance, site) in instances {
            if instance.has_inference_var() {
                continue;
            }
            // A generic instance is reported only where it is offered or
            // received; elsewhere it is ordinary local use of a generic actor.
            let generic = instance.has_type_parameters();
            let report = !generic || services.contains(&site);
            if !seen.insert((instance.clone(), report)) {
                continue;
            }
            self.select_wire_actor_instance(&instance, &site, &indices, report);
        }
    }

    /// The `peer.export` and `peer.receive_service` call sites.
    fn service_sites(&self) -> std::collections::HashSet<crate::SpanKey> {
        self.method_call_rewrites
            .iter()
            .filter(|(_, rewrite)| {
                matches!(
                    rewrite,
                    super::MethodCallRewrite::RewriteToFunction {
                        target: super::CallTarget::Runtime(crate::RuntimeCallFamily::Service(
                            crate::runtime_call::ServiceOp::Export
                                | crate::runtime_call::ServiceOp::Receive
                        )),
                        ..
                    }
                )
            })
            .map(|(site, _)| site.clone())
            .collect()
    }

    /// An exported or received actor crosses nodes through every one of its
    /// receive handlers, so each must declare `#[wire]`. Refuse the offer or
    /// import at its call rather than leaving the gap for lowering.
    fn reject_unwired_service_interfaces(&mut self) {
        let mut sites: Vec<crate::SpanKey> = self.service_sites().into_iter().collect();
        sites.sort_by_key(|site| (site.module_idx, site.start, site.end));
        let indices = std::sync::Arc::clone(&self.file_span_indices);
        for site in sites {
            let Some(ty) = self.expr_types.get(&site) else {
                continue;
            };
            let mut actors = Vec::new();
            collect_actors(&self.subst.resolve(ty), &mut actors);
            let Some(Ty::Named {
                head: crate::TypeHead::Actor(head),
                ..
            }) = actors.first()
            else {
                continue;
            };
            let actor_key = self.defs.path(head.id.declaration()).to_owned();
            let Some(protocol) = self.actor_protocol_descriptors.get(&actor_key) else {
                continue;
            };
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
                continue;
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
                        "mark every receive handler of `{actor}` with `#[wire]`, or offer a smaller actor that forwards to it"
                    ),
                )
            };
            let mut error = crate::TypeError::new(
                super::TypeErrorKind::InvalidOperation,
                site.start..site.end,
                message,
            )
            .with_suggestion(help);
            error.source_module = indices.module_name(site.module_idx).map(str::to_owned);
            self.errors.push(error);
        }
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
            if !instance.has_inference_var() && !instance.has_type_parameters() {
                let mut error = crate::TypeError::new(
                    super::TypeErrorKind::InvalidOperation,
                    site.start..site.end,
                    "a supplied service names a concrete actor interface",
                );
                error.source_module = indices.module_name(site.module_idx).map(str::to_owned);
                self.errors.push(error);
            }
            return;
        };
        let Some(definition) = self.head_type_def(crate::TypeHead::Actor(*head)) else {
            return;
        };
        let substitutions = definition
            .type_params
            .iter()
            .copied()
            .zip(args.iter().cloned())
            .collect();
        let actor_key = self.defs.path(head.id.declaration()).to_owned();
        let Some(protocol) = self.actor_protocol_descriptors.get(&actor_key) else {
            return;
        };
        let mut valid = protocol.handlers.iter().any(|handler| handler.wire);
        for handler in protocol.handlers.iter().filter(|handler| handler.wire) {
            for ty in handler
                .param_tys
                .iter()
                .chain(std::iter::once(&handler.return_ty))
            {
                let ty = self
                    .normalize_for_use(&ty.to_ty().substitute_type_params_parallel(&substitutions));
                let Ok(ty) = ResolvedTy::from_ty(&ty) else {
                    valid = false;
                    continue;
                };
                if let Some(reason) = self.remote_payload_error(&ty) {
                    valid = false;
                    if !report {
                        continue;
                    }
                    let message = Self::not_data_message(
                        &format!("wire handler `{}`", handler.wire_identity),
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
