//! Actor, supervisor and machine lowering.

use super::*;
use hew_types::check::effects::ActorMethodFields;

pub(super) fn lower_supervisor_strategy(strategy: SupervisorStrategy) -> HirSupervisorStrategy {
    match strategy {
        SupervisorStrategy::OneForOne => HirSupervisorStrategy::OneForOne,
        SupervisorStrategy::OneForAll => HirSupervisorStrategy::OneForAll,
        SupervisorStrategy::RestForOne => HirSupervisorStrategy::RestForOne,
    }
}

impl LowerCtx<'_> {
    /// Supply checked read-only actor methods with the exact same field
    /// bindings as explicit reads. In a closure these become snapshot captures.
    pub(super) fn supply_actor_method_fields(&mut self, expression: &mut HirExpr) {
        let HirExprKind::Call {
            target: CallTarget::User(declaration),
            args,
            evaluation_order,
            ..
        } = &mut expression.kind
        else {
            return;
        };
        let Some(fields) = self
            .actor_method_inputs
            .get(declaration)
            .and_then(|inputs| inputs.snapshots())
        else {
            return;
        };
        let Some(owner) = self
            .defs
            .owner(*declaration)
            .map(hew_types::NominalId::of_declaration)
        else {
            return;
        };
        for &index in fields {
            let Some((binding, ty)) = self.lookup_checked_field(owner, index) else {
                self.diagnostics.push(HirDiagnostic::new(
                    HirDiagnosticKind::CheckerBoundaryViolation {
                        name: self.defs.path(*declaration).to_string(),
                        reason: format!("missing state field {index} at actor method call"),
                    },
                    expression.span.clone(),
                    "actor method input has no lexical binding",
                ));
                return;
            };
            if !evaluation_order.is_empty() {
                evaluation_order.push(args.len());
            }
            args.push(HirExpr {
                node: self.ids.node(),
                site: self.ids.site(),
                ty,
                intent: IntentKind::Read,
                kind: HirExprKind::BindingRef {
                    name: self
                        .checked_type_defs
                        .get(&owner)
                        .and_then(|actor| actor.field_order.get(index as usize))
                        .cloned()
                        .unwrap_or_else(|| format!("field {index}")),
                    resolved: ResolvedRef::Binding(binding),
                },
                span: expression.span.clone(),
            });
        }
        if let Some((_, _, parameters)) = self.declaration_type_parameters.get(&owner.declaration())
        {
            if !parameters.is_empty() {
                let args = self.call_site_type_args.entry(expression.site).or_default();
                args.splice(0..0, parameters.iter().copied().map(ResolvedTy::param));
            }
        }
    }

    pub(super) fn source_supervisor_declarations(
        &mut self,
        span: &Span,
    ) -> Option<(hew_types::DefId, hew_types::DefId)> {
        Some((
            self.source_declaration(span, hew_types::DeclarationKind::Supervisor, 0)?,
            self.source_declaration(span, hew_types::DeclarationKind::SupervisorBootstrap, 0)?,
        ))
    }

    /// Lower a `supervisor` declaration to `HirSupervisorDecl`.
    ///
    /// Lift configuration, child slots and interceptor declarations into HIR.
    pub(super) fn lower_supervisor(
        &mut self,
        decl: &SupervisorDecl,
        span: Span,
    ) -> Option<HirSupervisorDecl> {
        let (declaration, bootstrap_declaration) = self.source_supervisor_declarations(&span)?;
        self.lower_item(
            declaration,
            |items| &items.supervisors,
            |ctx| ctx.build_supervisor(decl, span, declaration, bootstrap_declaration),
        )
    }

    #[expect(
        clippy::too_many_lines,
        reason = "keeps supervisor scope, child slots and interceptor facts in one lowering transaction"
    )]
    fn build_supervisor(
        &mut self,
        decl: &SupervisorDecl,
        span: Span,
        declaration: hew_types::DefId,
        bootstrap_declaration: hew_types::DefId,
    ) -> Option<HirSupervisorDecl> {
        let strategy = decl.strategy.map(lower_supervisor_strategy);
        let previous_type_params = std::mem::replace(
            &mut self.current_fn_type_params,
            self.declaration_type_parameters
                .get(&declaration)
                .into_iter()
                .flat_map(|(_, _, parameters)| parameters.iter().copied())
                .collect(),
        );

        // Bind the construction-time config params in a fresh scope so the child
        // init-arg exprs lowered below can reference them (`config.field`). Mirror
        // the function/actor param-binding shape. The scope is popped after the
        // children are lowered.
        self.push_scope();
        let params: Vec<HirBinding> = decl
            .params
            .iter()
            .map(|param| self.bind_param(param))
            .collect();
        let backoff = decl
            .backoff
            .as_ref()
            .map(|value| Box::new(self.lower_expr(value, IntentKind::Read)));

        let owner = HirBinding {
            id: self.ids.binding(),
            name: "supervisor".into(),
            ty: self.checked_ty(&span)?.into_owned(),
            mutable: false,
            span: span.clone(),
            is_consume: true,
            origin: crate::BindingOrigin::Synthetic,
        };
        let startup_order = self
            .supervisor_startup_order
            .get(&self.mk_key(&span))?
            .clone();
        let children = decl
            .children
            .iter()
            .enumerate()
            .map(|(index, child)| {
                let slot_index = u32::try_from(index).expect("checked child index fits u32");
                let is_set = child.kind == hew_parser::ast::ChildKind::Set;
                let child_ty = self.checked_ty(&child.span).map_or_else(
                    || {
                        self.diagnostics.push(
                            HirDiagnostic::new(
                                HirDiagnosticKind::CheckerBoundaryViolation {
                                    name: child.actor_type.to_string(),
                                    reason: "supervisor child has no checked handle type"
                                        .to_string(),
                                },
                                child.span.clone(),
                                "supervisor child types must survive checker resolution",
                            )
                            .with_source_module(self.current_module_name.clone()),
                        );
                        ResolvedTy::Unit
                    },
                    Cow::into_owned,
                );
                let mut init_args: Vec<_> = child
                    .args
                    .iter()
                    .map(|(name, expr)| (name.to_string(), self.lower_expr(expr, IntentKind::Read)))
                    .collect();
                let mut wiring = Vec::new();
                for (key, sibling_index) in self
                    .supervisor_wiring
                    .get(&self.mk_key(&child.span))
                    .cloned()
                    .unwrap_or_default()
                {
                    wiring.push((init_args.len(), sibling_index));
                    let sibling = &decl.children[sibling_index];
                    let site = self.ids.site();
                    self.supervisor_child_slots.insert(
                        site,
                        hew_types::ChildSlot {
                            kind: sibling.kind,
                            index: u32::try_from(sibling_index).expect("child count fits u32"),
                            child_ty: sibling.actor_type.to_string(),
                            child_name: sibling.name.to_string(),
                            supervisor: decl.name.to_string(),
                        },
                    );
                    init_args.push((
                        key,
                        HirExpr {
                            node: self.ids.node(),
                            site,
                            ty: {
                                let ty = self.checked_ty(&sibling.span)?.into_owned();
                                if sibling.kind == hew_parser::ast::ChildKind::Set {
                                    ResolvedTy::named_builtin(
                                        hew_types::BuiltinType::Children,
                                        vec![ty],
                                    )
                                } else {
                                    ty
                                }
                            },
                            intent: IntentKind::Read,
                            kind: HirExprKind::FieldAccess {
                                object: Box::new(HirExpr {
                                    node: self.ids.node(),
                                    site: self.ids.site(),
                                    ty: owner.ty.clone(),
                                    intent: IntentKind::Read,
                                    kind: HirExprKind::BindingRef {
                                        name: owner.name.clone(),
                                        resolved: ResolvedRef::Binding(owner.id),
                                    },
                                    span: child.span.clone(),
                                }),
                                field: sibling.name.to_string(),
                            },
                            span: child.span.clone(),
                        },
                    ));
                }
                let init_slots = if is_set && child.count.is_none() {
                    Vec::new()
                } else {
                    self.checked_spawn_slots(&child.span, child.name.name.as_str(), &mut init_args)
                };
                Some(HirSupervisorChild {
                    name: child.name.to_string(),
                    wiring,
                    ty: child_ty,
                    restart_policy: child.restart.map(|r| match r {
                        RestartPolicy::Permanent => HirRestartPolicy::Permanent,
                        RestartPolicy::Transient => HirRestartPolicy::Transient,
                        RestartPolicy::Temporary => HirRestartPolicy::Temporary,
                    }),
                    is_set,
                    slot_index,
                    init_args,
                    init_slots,
                    count: child
                        .count
                        .as_ref()
                        .map(|expr| self.lower_expr(expr, IntentKind::Read)),
                    max: child
                        .max
                        .as_ref()
                        .map(|expr| self.lower_expr(expr, IntentKind::Read)),
                    stop: child
                        .stop
                        .as_ref()
                        .and_then(|stop| match stop {
                            hew_parser::ast::StopBound::Within(duration) => Some(duration),
                            // The checker publishes each `none` that sets no
                            // limit; any other names the bound.
                            hew_parser::ast::StopBound::Unbounded(word) => {
                                (!self.unbounded_stops.contains(&self.mk_key(&word.1)))
                                    .then_some(word)
                            }
                        })
                        .map(|duration| self.lower_expr(duration, IntentKind::Read)),
                    backoff: child
                        .backoff
                        .as_ref()
                        .map(|policy| self.lower_expr(policy, IntentKind::Read)),
                    // Real site for this child declaration, registered below
                    // by `verify.rs` so MIR diagnostics with no specific
                    // argument to blame (a missing required field) carry a
                    // caret at the declaration instead of a sentinel.
                    site: self.ids.site(),
                    span: child.span.clone(),
                })
            })
            .collect::<Option<Vec<_>>>()?;

        let restart_budget = self
            .supervisor_restart_budgets
            .get(&declaration)
            .copied()
            .unwrap_or_else(|| {
                self.diagnostics.push(
                    HirDiagnostic::new(
                        HirDiagnosticKind::CheckerBoundaryViolation {
                            name: decl.name.to_string(),
                            reason: "supervisor declaration has no checked restart budget"
                                .to_string(),
                        },
                        span.clone(),
                        "supervisor restart budgets must survive checker resolution",
                    )
                    .with_source_module(self.current_module_name.clone()),
                );
                hew_types::SupervisorRestartBudget::DEFAULT
            });
        let mut bound = |value, expr: Option<&hew_parser::ast::Spanned<hew_parser::ast::Expr>>| {
            use crate::node::SupervisorBound;
            match value {
                Some(value) => SupervisorBound::Fixed(value),
                None => SupervisorBound::Evaluated(Box::new(self.lower_expr(
                    expr.expect("dynamic supervisor limit has a checked expression"),
                    IntentKind::Read,
                ))),
            }
        };
        let max_restarts = bound(
            restart_budget.max_restarts,
            decl.intensity.as_ref().map(|i| &i.restarts),
        );
        let window_ns = bound(
            restart_budget.window_ns,
            decl.intensity.as_ref().map(|i| &i.window),
        );

        // Pop the param scope now that every child's init-arg expr is lowered.
        self.pop_scope();
        self.current_fn_type_params = previous_type_params;

        let interceptor = decl.methods.first().and_then(|method| {
            let member = self.defs.member_of_kind(
                declaration,
                method.name.name,
                hew_types::DeclarationKind::SupervisorMethod,
            )?;
            let name = self.defs.path(member).to_string();
            self.lower_fn_with_name_and_impl_params(
                method,
                &name,
                method.fn_span.clone(),
                &self
                    .declaration_type_parameters
                    .get(&declaration)
                    .map_or_else(Vec::new, |(_, _, parameters)| parameters.clone()),
                Some(member),
            )
            .map(Arc::unwrap_or_clone)
        });
        Some(HirSupervisorDecl {
            owner,
            startup_order,
            interceptor,
            id: self.mint_body_item(),
            node: self.ids.node(),
            declaration,
            bootstrap_declaration,
            name: self.defs.linkage_name(declaration, decl.name.name.as_str()),
            type_params: self
                .declaration_type_parameters
                .get(&declaration)
                .map_or_else(Vec::new, |(_, _, parameters)| parameters.clone()),
            params,
            strategy,
            max_restarts,
            window_ns,
            backoff,
            children,
            span,
        })
    }

    pub(super) fn lower_actor_intercept_types(&mut self) -> Vec<HirTypeDecl> {
        let mut protocols: Vec<_> = self.actor_protocol_descriptors.values().cloned().collect();
        protocols.sort_by(|left, right| left.actor_name.cmp(&right.actor_name));
        let mut declarations = Vec::new();
        for protocol in protocols {
            let Some(owner) = self.defs.lookup_path(&protocol.actor_name) else {
                continue;
            };
            for (kind, suffix) in [
                (hew_types::DeclarationKind::ActorRequestType, "Request"),
                (hew_types::DeclarationKind::ActorResponseType, "Response"),
                (hew_types::DeclarationKind::ActorStreamType, "<Stream>"),
            ] {
                let Some(declaration) =
                    self.defs
                        .member_of_kind(owner, hew_parser::ast::Symbol::intern(suffix), kind)
                else {
                    continue;
                };
                let span = 0..0;
                let Some(definition) = self.checked_member_definition(declaration, &span) else {
                    continue;
                };
                let variants: Vec<_> = protocol
                    .handlers
                    .iter()
                    .filter_map(|handler| {
                        Some(HirVariant {
                            name: handler.name.clone(),
                            kind: self.checked_variant_kind(&definition, &handler.name, &span)?,
                        })
                    })
                    .collect();
                let name = self.defs.path(declaration).to_string();
                let id = self.ids.item();
                self.enum_variants_by_name
                    .insert(name.clone(), variants.clone());
                self.enum_type_params
                    .insert(name.clone(), definition.type_params.clone());

                declarations.push(HirTypeDecl {
                    kind: HirTypeDeclKind::Enum,
                    id,
                    node: self.ids.node(),
                    declaration,
                    name,
                    defining_module: None,
                    marker: ResourceMarker::None,
                    is_opaque: false,
                    is_indirect: false,
                    open_wire: false,
                    type_params: definition.type_params,
                    fields: Vec::new(),
                    variants,
                    span,
                });
            }
        }
        declarations
    }

    pub(super) fn register_machine_ctor_variant_metadata(
        &mut self,
        module: Option<&str>,
        decl: &MachineDecl,
        span: &Span,
    ) {
        let state_names: Vec<&str> = decl
            .states
            .iter()
            .map(|state| state.name.name.as_str())
            .collect();
        let event_names: Vec<&str> = decl
            .events
            .iter()
            .map(|event| event.name.name.as_str())
            .collect();
        for (name, variants) in [
            (decl.name.to_string(), state_names),
            (format!("{}.Event", decl.name), event_names),
        ] {
            let canonical =
                module.map_or_else(|| name.clone(), |module| format!("{module}.{name}"));
            let Some(declaration) = self.defs.lookup_path(&canonical) else {
                self.diagnostics.push(HirDiagnostic::new(
                    HirDiagnosticKind::CheckerBoundaryViolation {
                        name: canonical,
                        reason: "missing machine member declaration identity".to_string(),
                    },
                    span.clone(),
                    "machine members require a checker declaration identity",
                ));
                continue;
            };
            let Some(definition) = self.checked_member_definition(declaration, span) else {
                continue;
            };
            let variants = variants
                .into_iter()
                .filter_map(|name| {
                    Some(HirVariant {
                        name: name.to_string(),
                        kind: self.checked_variant_kind(&definition, name, span)?,
                    })
                })
                .collect();
            self.enum_variants_by_name.insert(canonical, variants);
        }
    }

    /// Lower an `actor` declaration into `HirActorDecl`, including executable
    /// bodies for init blocks, receive handlers, methods, and lifecycle hooks.
    ///
    /// `decl_module` is `None` for a root actor and `Some(module_short)` for
    /// an imported actor.
    pub(super) fn lower_actor(
        &mut self,
        decl: &ActorDecl,
        span: Span,
        decl_module: Option<&str>,
    ) -> Option<HirActorDecl> {
        let declaration = self.source_declaration(&span, hew_types::DeclarationKind::Actor, 0)?;
        self.lower_item(
            declaration,
            |items| &items.actors,
            |ctx| ctx.build_actor(decl, span, decl_module, declaration),
        )
    }

    #[expect(
        clippy::too_many_lines,
        reason = "the actor declaration owns one generic scope across all of its members"
    )]
    fn build_actor(
        &mut self,
        decl: &ActorDecl,
        span: Span,
        decl_module: Option<&str>,
        declaration: hew_types::DefId,
    ) -> Option<HirActorDecl> {
        let init_declaration = if decl.init.is_some() {
            Some(self.source_declaration(&span, hew_types::DeclarationKind::ActorInit, 0)?)
        } else {
            None
        };
        let receive_declarations = (0..decl.receive_fns.len())
            .map(|index| {
                self.source_declaration(&span, hew_types::DeclarationKind::ActorReceive, index)
            })
            .collect::<Option<Vec<_>>>()?;
        let method_declarations = (0..decl.methods.len())
            .map(|index| {
                self.source_declaration(&span, hew_types::DeclarationKind::ActorMethod, index)
            })
            .collect::<Option<Vec<_>>>()?;
        // An actor's plain `fn` is called from its own handlers, hooks, `init`
        // and sibling methods, so register its body before any caller is
        // lowered. `#[on(...)]` hooks are excluded: the runtime enters them.
        let registry_owner = decl_module.map_or_else(
            || decl.name.to_string(),
            |module| format!("{module}.{}", decl.name),
        );
        for (method, method_declaration) in decl.methods.iter().zip(&method_declarations) {
            if method.attributes.iter().any(|a| a.name == "on") {
                continue;
            }
            let key = crate::mangle_dotted_name(&format!("{registry_owner}::{}", method.name));
            self.register_fn_entry(&key, method);
            if let Some(entry) = self.fn_registry.get(&key).cloned() {
                self.source_fn_entries
                    .insert(*method_declaration, (key, entry));
            }
        }
        let previous_type_params = std::mem::replace(
            &mut self.current_fn_type_params,
            self.declaration_type_parameters
                .get(&declaration)
                .into_iter()
                .flat_map(|(_, _, parameters)| parameters.iter().copied())
                .collect(),
        );
        let previous_actor_nominal = self
            .current_actor_nominal
            .replace(hew_types::NominalId::of_declaration(declaration));
        let state_fields: Vec<HirField> = decl
            .fields
            .iter()
            .map(|f| {
                let lowered_ty = self.lower_type(&f.ty);
                HirField {
                    name: f.name.to_string(),
                    ty: lowered_ty,
                    default: f
                        .default
                        .as_ref()
                        .map(|default| self.lower_expr(default, IntentKind::Read)),
                    // Surface `var` vs `let`/bare declaration — the checker
                    // already rejected writes to immutable fields outside
                    // `init`, so this is the enforced mutability.
                    is_mutable: f.is_mutable,
                    deferred: self
                        .actor_deferred_field_decls
                        .contains(&self.mk_key(&f.ty.1)),
                    span: f.name_span.clone(),
                }
            })
            .collect();

        let init = decl.init.as_ref().map(|init| {
            let (state_bindings, params, body) = self.lower_actor_body(
                &state_fields,
                &init.params,
                &init.body,
                &ResolvedTy::Unit,
                Some(&init.span),
            );
            HirActorInit {
                declaration: init_declaration.expect("actor init identity preflighted above"),
                state_bindings,
                params,
                body,
                span: init.span.clone(),
            }
        });

        let receive_handlers: Vec<HirActorReceiveFn> = decl
            .receive_fns
            .iter()
            .zip(receive_declarations)
            .map(|(rf, declaration)| self.lower_actor_receive_fn(rf, &state_fields, declaration))
            .collect();

        let (methods, lifecycle_hooks) =
            self.partition_actor_methods(&decl.methods, &state_fields, &method_declarations);

        // Checker actor side-tables and every downstream layout registry share
        // the declaration's complete nominal identity. File-import flattening
        // supplies `decl_module` from the original module graph; root actors
        // use the bare name. Never retry a module actor by leaf name because
        // two nested modules may legitimately export the same actor leaf.
        let actor_identity = self.defs.path(declaration).to_string();
        let protocol_descriptor = self
            .actor_protocol_descriptors
            .get(actor_identity.as_str())
            .cloned();
        let cycle_capable = self.cycle_capable_actors.contains(actor_identity.as_str());
        let mailbox_bounds = protocol_descriptor.as_ref().and_then(|protocol| {
            if matches!(
                protocol.mailbox,
                hew_types::actor_protocol::MailboxContract::Construction { .. }
            ) {
                self.lower_mailbox_bounds(decl)
            } else {
                None
            }
        });

        self.current_fn_type_params = previous_type_params;
        self.current_actor_nominal = previous_actor_nominal;

        let Some(protocol_descriptor) = protocol_descriptor else {
            self.diagnostics.push(
                HirDiagnostic::new(
                    HirDiagnosticKind::CheckerBoundaryViolation {
                        name: actor_identity,
                        reason: "actor lacks its checked mailbox protocol".to_string(),
                    },
                    span,
                    "actor mailbox contracts must survive checker resolution",
                )
                .with_source_module(self.current_module_name.clone()),
            );
            return None;
        };

        Some(HirActorDecl {
            id: self.mint_body_item(),
            node: self.ids.node(),
            declaration,
            name: self.defs.linkage_name(declaration, decl.name.name.as_str()),
            // File-import items are flattened for source-order lowering, but
            // flattening does not erase declaration ownership.  The third
            // pass supplies their checker-aligned module identity here; a
            // genuine root actor still carries `None`. Package-module actors
            // use the same identity through `lower_imported_actor`.
            defining_module: decl_module.map(str::to_string),
            type_params: self
                .declaration_type_parameters
                .get(&declaration)
                .map_or_else(Vec::new, |(_, _, parameters)| parameters.clone()),
            state_fields,
            init,
            mailbox_bounds,
            receive_handlers,
            methods,
            lifecycle_hooks,
            max_heap_bytes: decl.max_heap_bytes,
            is_background: decl.is_background,
            is_isolated: decl.is_isolated,
            cycle_capable,
            protocol_descriptor,
            lambda_handle_ty: None,
            span,
        })
    }

    fn lower_mailbox_bounds(
        &mut self,
        decl: &ActorDecl,
    ) -> Option<Box<crate::node::HirMailboxBounds>> {
        let Some(hew_parser::ast::MailboxDecl::Bounded {
            capacity, waiters, ..
        }) = &decl.mailbox
        else {
            return None;
        };
        self.push_scope();
        let keys: Vec<_> = decl
            .mailbox_inputs(|f| {
                self.actor_deferred_field_decls
                    .contains(&self.mk_key(&f.ty.1))
            })
            .collect();
        let inputs = keys
            .into_iter()
            .map(|(name, annotation, span, visible)| {
                visible.then(|| {
                    let ty = self.lower_type(annotation);
                    self.bind_checked(name.to_string(), ty, false, span).id
                })
            })
            .collect();
        let capacity = self.lower_expr(capacity, IntentKind::Read);
        let waiters = waiters
            .as_ref()
            .map(|expr| self.lower_expr(expr, IntentKind::Read));
        self.pop_scope();
        Some(Box::new(crate::node::HirMailboxBounds {
            inputs,
            capacity,
            waiters,
        }))
    }

    pub(super) fn lower_actor_body(
        &mut self,
        state_fields: &[HirField],
        params: &[Param],
        body: &Block,
        expected_ty: &ResolvedTy,
        enclosing_span: Option<&Span>,
    ) -> (Vec<HirBinding>, Vec<HirBinding>, HirBlock) {
        let saved_scope_depth = self.scope_depth;
        self.scope_depth = 0;
        self.push_scope();
        let state_bindings = state_fields
            .iter()
            .enumerate()
            .map(|(index, field)| self.bind_actor_state_field(field, index))
            .collect();
        let params = params.iter().map(|p| self.bind_actor_param(p)).collect();
        let close_span = enclosing_span.and_then(|span| self.closing_brace_span(span));
        let body = self.with_current_return_type(expected_ty.clone(), |ctx| {
            ctx.lower_block_with_close(body, expected_ty, close_span)
        });
        self.pop_scope();
        self.scope_depth = saved_scope_depth;
        (state_bindings, params, body)
    }

    /// Lower a handler's or method's body. A `fails` body that falls off its end
    /// with unit returns the declared `Ok(())`, exactly as a `fails` fn does.
    fn lower_actor_fn_body(
        &mut self,
        state_fields: &[HirField],
        params: &[Param],
        body: &Block,
        annotation: Option<&Spanned<hew_parser::ast::TypeExpr>>,
        return_ty: &ResolvedTy,
        enclosing_span: Option<&Span>,
    ) -> (Vec<HirBinding>, Vec<HirBinding>, HirBlock) {
        let (state_bindings, params, mut body) =
            self.lower_actor_body(state_fields, params, body, return_ty, enclosing_span);
        if let Some(annotation) = annotation.filter(|annotation| {
            self.result_return_coercions
                .contains_key(&self.mk_key(&annotation.1))
        }) {
            let span = annotation.1.clone();
            let value = self.make_unit_expr(span.clone());
            body.tail = Some(Box::new(
                self.with_current_return_type(return_ty.clone(), |ctx| {
                    ctx.wrap_tail_ok(value, &span)
                }),
            ));
        }
        (state_bindings, params, body)
    }

    pub(super) fn lower_actor_receive_fn(
        &mut self,
        rf: &ReceiveFnDecl,
        state_fields: &[HirField],
        declaration: hew_types::DefId,
    ) -> HirActorReceiveFn {
        let return_ty = if rf.is_generator {
            self.fn_sigs
                .get(&declaration)
                .and_then(|sig| sig.return_type.as_stream())
                .and_then(|item| ResolvedTy::from_ty(item).ok())
                .unwrap_or_else(|| {
                    self.missing_checked_fact(rf.span.clone(), "actor stream item", "actor-stream");
                    ResolvedTy::Unit
                })
        } else {
            rf.return_type
                .as_ref()
                .map_or(ResolvedTy::Unit, |ty| self.lower_type(ty))
        };
        let (state_bindings, params, body) = if rf.is_generator {
            // A producer is an exclusive actor turn. Its body uses the same
            // live state bindings as an ordinary receive; yields send through
            // the turn's sink instead of constructing a capture environment.
            let previous = self
                .failing_generator_item
                .replace(super::recovery::FailingGenerator::Actor(return_ty.clone()));
            self.generator_yield_tys.push(return_ty.clone());
            let lowered = self.lower_actor_body(
                state_fields,
                &rf.params,
                &rf.body,
                &ResolvedTy::Unit,
                Some(&rf.span),
            );
            self.generator_yield_tys.pop();
            self.failing_generator_item = previous;
            lowered
        } else {
            self.lower_actor_fn_body(
                state_fields,
                &rf.params,
                &rf.body,
                rf.return_type.as_ref(),
                &return_ty,
                Some(&rf.span),
            )
        };
        let state_guard = match self
            .actor_handler_state_guards
            .get(&self.mk_key(&rf.span))
            .copied()
        {
            Some(ActorStateGuard::Exclusive) => HirActorStateGuard::Exclusive,
            None => {
                self.diagnostics.push(HirDiagnostic::new(
                    HirDiagnosticKind::ActorStateGuardMissing {
                        handler: rf.name.to_string(),
                    },
                    rf.span.clone(),
                    "missing checker-owned actor-state guard fact",
                ));
                HirActorStateGuard::Exclusive
            }
        };
        let every_ns = rf
            .attributes
            .iter()
            .find(|a| a.name == "every")
            .and_then(|a| a.args.first())
            .and_then(AttributeArg::as_duration_ns);
        HirActorReceiveFn {
            declaration,
            state_bindings,
            name: rf.name.to_string(),
            is_generator: rf.is_generator,
            params,
            return_ty,
            body,
            state_guard,
            every_ns,
            span: rf.span.clone(),
        }
    }

    /// Partition an actor's `methods` vec into plain methods and lifecycle
    /// hooks (`#[on(start|stop|crash|exit|down|upgrade)]`). The checker has already
    /// validated hook-kind spellings and uniqueness; HIR consumes the
    /// post-validation shape and silently ignores methods whose `#[on(...)]`
    /// attribute is malformed (the checker has emitted a diagnostic and the
    /// HIR consumer should not see the entry as a lifecycle hook).
    pub(super) fn partition_actor_methods(
        &mut self,
        methods: &[FnDecl],
        state_fields: &[HirField],
        declarations: &[hew_types::DefId],
    ) -> (Vec<HirActorMethod>, Vec<HirLifecycleHook>) {
        let mut plain = Vec::new();
        let mut hooks = Vec::new();
        for (method, declaration) in methods.iter().zip(declarations) {
            let type_params = self
                .source_fn_entries
                .get(declaration)
                .map_or_else(Vec::new, |(_, entry)| entry.type_params.clone());
            let actor_type_params = self.current_fn_type_params.clone();
            self.current_fn_type_params
                .extend(type_params.iter().copied());
            let return_ty = method
                .return_type
                .as_ref()
                .map_or(ResolvedTy::Unit, |ty| self.lower_type(ty));
            let (state_bindings, params, body) = self.lower_actor_fn_body(
                state_fields,
                &method.params,
                &method.body,
                method.return_type.as_ref(),
                &return_ty,
                Some(&method.fn_span),
            );
            self.current_fn_type_params = actor_type_params;
            let hook_attr = method.attributes.iter().find(|a| a.name == "on");
            let hook_kind = hook_attr
                .and_then(|a| a.args.first())
                .map(AttributeArg::as_str)
                .and_then(|k| match k {
                    "start" => Some(HirLifecycleHookKind::Start),
                    "stop" => Some(HirLifecycleHookKind::Stop),
                    "crash" => Some(HirLifecycleHookKind::Crash),
                    "link" => Some(HirLifecycleHookKind::Link),
                    "down" => Some(HirLifecycleHookKind::Down),
                    _ => None,
                });
            let method_inputs = self.actor_method_inputs.get(declaration);
            match (hook_kind, method_inputs) {
                (Some(kind), _) => hooks.push(HirLifecycleHook {
                    declaration: *declaration,
                    state_bindings,
                    kind,
                    name: method.name.to_string(),
                    params,
                    return_ty,
                    body,
                    span: method.fn_span.clone(),
                }),
                (None, Some(ActorMethodFields::Snapshot(fields))) => {
                    let (name, entry) = &self.source_fn_entries[declaration];
                    let mut params = params;
                    for field in fields {
                        let mut snapshot = state_bindings[*field as usize].clone();
                        snapshot.mutable = false;
                        params.push(snapshot);
                    }
                    let mut type_params = self
                        .current_actor_nominal
                        .and_then(|id| self.declaration_type_parameters.get(&id.declaration()))
                        .map_or_else(Vec::new, |(_, _, params)| params.clone());
                    type_params.extend(entry.type_params.iter().copied());
                    self.snapshot_methods.push(HirFn {
                        failure_domain: hew_types::CallableFailureDomain::HewFault,
                        id: entry.id,
                        declaration: *declaration,
                        name: name.clone(),
                        node: self.ids.node(),
                        type_params,
                        params,
                        var_self_receiver: None,
                        terminal_receiver: None,
                        return_ty,
                        body,
                        span: method.fn_span.clone(),
                        is_generator: false,
                        intrinsic_id: None,
                    });
                }
                (None, inputs) => plain.push(HirActorMethod {
                    state_inputs: inputs.map(|inputs| inputs.fields().to_vec()),
                    declaration: *declaration,
                    type_params,
                    state_bindings,
                    name: method.name.to_string(),
                    params,
                    return_ty,
                    body,
                    span: method.fn_span.clone(),
                }),
            }
        }
        (plain, hooks)
    }
}
