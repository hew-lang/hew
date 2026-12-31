//! Checker methods grouped by responsibility: functions.
//! Split from `registration.rs`: checker methods, part 1 of 6.
#![allow(
    unused_imports,
    redundant_imports,
    clippy::wildcard_imports,
    reason = "chunk files share the parent module's import header"
)]
use super::super::types::ImportBindingKey;
#[allow(
    clippy::wildcard_imports,
    reason = "submodules mirror the legacy check namespace during the split"
)]
use super::super::*;
use super::*;
use crate::BuiltinType;
use hew_parser::ast::Ident;
use hew_parser::ast::WireMetadata;

impl Checker {
    /// Resolve source binders through the declaration scopes that own them.
    pub(in crate::check) fn source_parameter_heads(
        &mut self,
        parameters: &[TypeParam],
        span: &Span,
    ) -> Vec<crate::ParamHead> {
        let Some(module) = self.current_declaration_module() else {
            return Vec::new();
        };
        parameters.iter().filter_map(|parameter| {
            if let Some(id) = self.scopes.source_type_parameter(module, span, parameter.name) {
                Some(crate::ParamHead::new(id, parameter.name.name))
            } else {
                self.report_error(TypeErrorKind::CheckerInvariant, span,
                    format!("internal compiler error: generic parameter `{}` has no declaration identity in {} at {span:?}. Report this compiler bug", parameter.name, self.defs.module_path(module)));
                None
            }
        }).collect()
    }

    /// Read the binder inventory when registering a named source declaration.
    pub(in crate::check) fn declaration_parameter_heads(
        &mut self,
        name: hew_parser::ast::Ident,
    ) -> Vec<crate::ParamHead> {
        let ident = name;
        if let Some(owner) = self.named_item_declaration(ident) {
            return self.scopes.declaration_parameters(owner);
        }
        let name = ident.name.as_str();
        let path = self.declaration_identity(Ident::new(name));
        let Some(owner) = self
            .lookup_declaration(&path)
            .or_else(|| self.lookup_declaration(name))
        else {
            self.report_error(
                TypeErrorKind::CheckerInvariant,
                &(0..0),
                format!("internal compiler error: generic declaration `{name}` has no identity. Report this compiler bug"),
            );
            return Vec::new();
        };
        self.scopes.declaration_parameters(owner)
    }

    /// Populate `declared_type_param_names` with every type-parameter name
    /// declared anywhere in the program and its modules — on type / record /
    /// trait / impl / machine / actor declarations and on every generic method
    /// (impl method, trait method, actor receive-fn) or free function — and
    /// `declared_nominal_type_names` with every declared NOMINAL type name
    /// (type / type-alias / record / trait / actor / supervisor / machine, plus
    /// the synthesized `<Machine>Event` companion).
    ///
    /// The undefined-named-type guard consults both sets. A name declared as a
    /// type parameter somewhere is intentionally left opaque (`Ty::named`) by
    /// the resolver and re-resolved at several secondary sites (signature
    /// rebuilds, receiver probes, trait-conformance checks) WITHOUT its scope
    /// re-pushed, so it must never be reported as undefined. A nominal type
    /// declared in an imported `module_graph` module is likewise resolvable even
    /// while that module's signatures are registered in a pass where the global
    /// `trait_defs` / `known_types` still hold only the root module's
    /// declarations. A genuinely undefined type (`Bogus`) is in neither set, so
    /// it is still caught.
    pub(in crate::check) fn collect_declared_type_param_names(&mut self, program: &Program) {
        for (item, _) in &program.items {
            self.collect_item_type_param_names(item);
            self.collect_item_nominal_type_name(item);
        }
        if let Some(mg) = &program.module_graph {
            for module in mg.modules.values() {
                for (item, _) in module.items.iter() {
                    self.collect_item_type_param_names(item);
                    self.collect_item_nominal_type_name(item);
                }
            }
        }
        // Harvest trait-level type parameters from every registered trait def.
        // Built-in and stdlib traits (e.g. `Index<Idx>` from std/builtins.hew)
        // are registered into `trait_defs` by `register_builtins` rather than
        // appearing in the walked program AST; their parameter names surface in
        // user code when a `dyn Trait<...>` annotation pulls the trait's method
        // signatures through resolution without the trait scope re-pushed.
        let trait_param_names: Vec<String> = self
            .trait_defs
            .values()
            .flat_map(|trait_def| {
                trait_def
                    .type_params
                    .iter()
                    .map(|parameter| parameter.spelling.to_string())
            })
            .collect();
        self.declared_type_param_names.extend(trait_param_names);
    }

    pub(super) fn collect_item_type_param_names(&mut self, item: &Item) {
        match item {
            Item::Supervisor(sd) => {
                self.insert_type_param_names(&sd.type_params);
                for method in &sd.methods {
                    self.insert_opt_type_param_names(method.type_params.as_ref());
                }
            }
            Item::Function(fd) => self.insert_opt_type_param_names(fd.type_params.as_ref()),
            Item::TypeDecl(td) => self.insert_opt_type_param_names(td.type_params.as_ref()),
            Item::Record(rd) => self.insert_opt_type_param_names(rd.type_params.as_ref()),
            Item::Trait(tr) => {
                self.insert_opt_type_param_names(tr.type_params.as_ref());
                for trait_item in &tr.items {
                    if let TraitItem::Method(method) = trait_item {
                        self.insert_opt_type_param_names(method.type_params.as_ref());
                    }
                }
            }
            Item::Impl(id) => {
                self.insert_opt_type_param_names(id.type_params.as_ref());
                for method in &id.methods {
                    self.insert_opt_type_param_names(method.type_params.as_ref());
                }
            }
            Item::Actor(ad) => {
                self.insert_type_param_names(&ad.type_params);
                for receive_fn in &ad.receive_fns {
                    self.insert_opt_type_param_names(receive_fn.type_params.as_ref());
                }
                for method in &ad.methods {
                    self.insert_opt_type_param_names(method.type_params.as_ref());
                }
            }
            _ => {}
        }
    }

    pub(super) fn insert_opt_type_param_names(&mut self, tps: Option<&Vec<TypeParam>>) {
        if let Some(tps) = tps {
            self.insert_type_param_names(tps);
        }
    }

    pub(super) fn insert_type_param_names(&mut self, tps: &[TypeParam]) {
        for tp in tps {
            self.declared_type_param_names.insert(tp.name.to_string());
        }
    }

    #[expect(
        clippy::too_many_lines,
        reason = "signature collection maintains one ordered registration walk"
    )]
    pub(in crate::check) fn collect_function_signatures(
        &mut self,
        program: &Program,
        generated: Option<&[(Span, Span)]>,
    ) {
        let selected = |span: &Span| {
            generated.is_none_or(|ranges| ranges.iter().any(|(range, _)| range == span))
        };
        // Process module graph items first (if multi-module).
        // Skip the root module — its items are already in program.items and
        // will be processed below with current_module = None (bare names).
        if let Some(ref mg) = program.module_graph {
            let span_indices = std::sync::Arc::clone(&self.file_span_indices);
            for mod_id in &mg.topo_order {
                if *mod_id == mg.root {
                    continue;
                }
                if let Some(module) = mg.modules.get(mod_id) {
                    let module_name = mod_id.dotted();
                    self.current_module_is_canonical_std =
                        self.record_canonical_std_module_source(&module_name, &module.source_paths);
                    self.current_module = Some(module_name.clone());
                    self.current_module_direct_imports = module
                        .imports
                        .iter()
                        .map(|import| import.target.dotted())
                        .collect();
                    self.current_module_direct_import_bindings = module
                        .imports
                        .iter()
                        .map(|import| (import.target.dotted(), import.spec.clone()))
                        .collect();
                    // Scope local declarations to the module being registered.
                    let saved_local_type_defs = std::mem::take(&mut self.local_type_defs);
                    let saved_source_type_defs = std::mem::take(&mut self.source_type_defs);
                    for (item, _) in module.items.iter() {
                        match item {
                            Item::TypeDecl(td) => {
                                self.local_type_defs.insert(td.name.to_string());
                                self.source_type_defs.insert(td.name.to_string());
                            }
                            Item::Machine(md) => {
                                self.local_type_defs.insert(md.name.to_string());
                                self.source_type_defs.insert(md.name.to_string());
                                let event_type_name = format!("{}.Event", md.name);
                                self.local_type_defs.insert(event_type_name.clone());
                                self.source_type_defs.insert(event_type_name);
                            }
                            _ => {}
                        }
                    }

                    // Snapshot error/warning counts before signature registration
                    // for this module.  Diagnostics emitted during collect_function_item
                    // (e.g. duplicate-definition errors, import errors) are tagged with
                    // the module name below so the CLI renders them against the correct
                    // source file rather than the root compilation unit.
                    let err_before = self.errors.len();
                    let warn_before = self.warnings.len();

                    let item_sources = self.module_item_sources.get(&module_name).cloned();
                    for (item_idx, (item, span)) in module.items.iter().enumerate() {
                        if !selected(span) {
                            continue;
                        }
                        // Per-item defining-file identity:
                        // registration-time facts (extern contracts, their
                        // conflict diagnostics) attribute to the item's own
                        // source file, not the assembled module's primary.
                        self.current_item_source = item_sources
                            .as_ref()
                            .and_then(|sources| sources.get(item_idx))
                            .cloned();
                        self.current_item_ordinal = item_idx;
                        self.current_module_idx = span_indices
                            .item_index(mod_id, item_idx)
                            .unwrap_or_default();
                        self.collect_function_item(item, span);
                    }
                    self.current_item_source = None;
                    self.current_item_ordinal = 0;

                    for e in &mut self.errors[err_before..] {
                        if e.source_module.is_none() {
                            e.source_module = Some(module_name.clone());
                        }
                    }
                    for w in &mut self.warnings[warn_before..] {
                        if w.source_module.is_none() {
                            w.source_module = Some(module_name.clone());
                        }
                    }

                    self.local_type_defs = saved_local_type_defs;
                    self.source_type_defs = saved_source_type_defs;
                }
            }
        }

        // Process main module items.
        self.current_module = None;
        self.current_module_idx = 0;
        self.current_module_direct_imports = program
            .module_graph
            .as_ref()
            .and_then(|graph| graph.modules.get(&graph.root))
            .map(|root| {
                root.imports
                    .iter()
                    .map(|import| import.target.dotted())
                    .collect()
            })
            .unwrap_or_default();
        self.current_module_direct_import_bindings = program
            .module_graph
            .as_ref()
            .and_then(|graph| graph.modules.get(&graph.root))
            .map(|root| {
                root.imports
                    .iter()
                    .map(|import| (import.target.dotted(), import.spec.clone()))
                    .collect()
            })
            .unwrap_or_default();
        for (item_ordinal, (item, span)) in program.items.iter().enumerate() {
            if !selected(span) {
                continue;
            }
            self.current_item_ordinal = item_ordinal;
            self.collect_function_item(item, span);
        }
        self.current_module_direct_imports.clear();
        self.current_module_direct_import_bindings.clear();
    }

    #[expect(
        clippy::too_many_lines,
        reason = "expression type checking requires many cases"
    )]
    pub(in crate::check) fn collect_function_item(&mut self, item: &Item, span: &Span) {
        match item {
            Item::Function(fd) => {
                if self.reject_protected_prelude_declaration(fd.name.name.as_str(), span) {
                    return;
                }
                let scoped_name = self.named_item_declaration(fd.name).map_or_else(
                    || Self::declared_fn_identity(self.canonical_fn_owner(), fd.name.name.as_str()),
                    |id| self.defs.path(id).to_string(),
                );
                if let Some((prev_span, _)) = self.fn_def_spans.get(&scoped_name) {
                    // The inventory already named both defining files for a peer collision.
                    if self.reported_declaration_collisions.contains(&scoped_name) {
                        return;
                    }
                    let display_name = if self.current_module.is_none() {
                        fd.name.name.as_str()
                    } else {
                        &scoped_name
                    };
                    self.errors.push(TypeError::duplicate_definition(
                        span.clone(),
                        display_name,
                        prev_span.clone(),
                    ));
                } else {
                    self.fn_def_spans.insert(
                        scoped_name.clone(),
                        (span.clone(), self.current_module.clone()),
                    );
                    if fd
                        .attributes
                        .iter()
                        .any(|a| matches!(a.name.as_str(), "test" | "bench"))
                    {
                        self.test_fn_names.insert(scoped_name.clone());
                    }
                    self.fn_visibility.insert(scoped_name, fd.visibility);
                }
                self.register_fn_sig(fd);
                self.record_root_value_binding(fd.name.name.as_str());
            }
            Item::Actor(ad) => {
                // Module actors are identified by their full dotted source
                // owner (`{module_path}.{name}`); root actors stay bare.
                // Registering the full declaration here (not only the
                // signatures) covers PRIVATE module actors, which never pass
                // through the pub-only import paths but still need a type def
                // for in-module spawn checking. A root actor is normally
                // already registered; restore it only if import registration
                // replaced its bare compatibility slot with a non-actor type.
                let module_identity = self.current_module.clone();
                let identity = self.declaration_identity(ad.name);
                let local_actor_needs_restore = self
                    .nominal_in_scope(ad.name)
                    .and_then(|id| self.type_defs.get(&id))
                    .is_none_or(|definition| definition.kind != TypeDefKind::Actor);
                if module_identity.is_some() || local_actor_needs_restore {
                    self.register_actor_decl_as(ad, &identity);
                }
                // The actor's own generics (`actor Worker<T>`) are in scope for
                // every receive fn and method signature; push them and resolve
                // those signatures scope-locally so an out-of-scope generic name
                // is rejected at the annotation while the actor's legitimate
                // `<T>` still resolves.
                let actor_sig_scope =
                    self.enter_primary_sig_scope(&[(Some(&ad.type_params), None)]);
                let actor_decl = self
                    .named_item_declaration(ad.name)
                    .or_else(|| self.lookup_declaration(&identity));
                for (index, rf) in ad.receive_fns.iter().enumerate() {
                    let kind = crate::DeclarationKind::ActorReceive;
                    if let Some(handler) = self.actor_member_at(actor_decl, rf.name, kind, index) {
                        self.register_receive_fn(handler, &identity, rf);
                    }
                }
                let actor_parameters = self
                    .declaration_parameter_heads(ad.name)
                    .into_iter()
                    .map(Ty::param)
                    .collect();
                let actor_self = actor_decl.map_or(Ty::Error, |id| {
                    let head = self.head_of_declaration(crate::NominalId::of_declaration(id));
                    Ty::named_head(head, actor_parameters)
                });
                let previous_self = self
                    .current_self_type
                    .replace((identity.clone(), actor_self));
                for (index, method) in ad.methods.iter().enumerate() {
                    let kind = crate::DeclarationKind::ActorMethod;
                    let Some(declaration) =
                        self.actor_member_at(actor_decl, method.name, kind, index)
                    else {
                        continue;
                    };
                    let method_name = format!("{identity}::{}", method.name);
                    self.register_fn_sig_with_name(&method_name, method, Some(declaration));
                    // An actor-body plain `fn` is a callable declaration, so it
                    // needs the same declaration row every other source-declared
                    // callable has: `call_target_for_signature` reads
                    // `fn_def_spans` to publish `CallTarget::User`, and without a
                    // row the checker admits `Counter.helper()` and then hands
                    // HIR an `Unsupported` target. The key is the same
                    // `{owner}::{name}` string the identity table mints
                    // (`Kind::ActorMethod`), so `user_call_target_for_declared_fn`
                    // resolves it by path under both the bare and the module
                    // spelling. Widening this table is side-effect free for the
                    // visibility rung, which only fires for keys containing `.`
                    // and no `::`.
                    //
                    // A `#[on(...)]` lifecycle hook shares the `methods` list
                    // and the `ActorMethod` identity kind but is not a
                    // callable: the runtime enters it through its own
                    // trampoline and MIR emits it under a hook symbol. It gets
                    // no declaration row, so a call naming one still fails the
                    // way it does today.
                    if !method
                        .attributes
                        .iter()
                        .any(|a| matches!(a.name.as_str(), "on" | "intercept"))
                    {
                        self.fn_def_spans.insert(
                            method_name,
                            (method.fn_span.clone(), self.current_module.clone()),
                        );
                    }
                }
                self.current_self_type = previous_self;
                self.exit_primary_sig_scope(actor_sig_scope);
            }
            Item::Impl(id) => {
                if Self::impl_decl_is_drop_impl(id) {
                    self.report_unsupported_impl_drop(span);
                    return;
                }
                if id.target_type.0.is_impl_target() {
                    // Do NOT push generic_ctx here — type params like T should remain
                    // as Ty::Named so that substitute_type_param can replace them
                    // at method call sites with concrete type arguments.

                    // Set current_self_type for resolving `Self` in method parameters
                    let prev_self_type = self.current_self_type.take();
                    let self_ty = self.resolve_impl_target(id);
                    let type_name = self.impl_target_identity(&self_ty);
                    let type_name = type_name.as_str();
                    let primitive_key = id
                        .trait_bound
                        .as_ref()
                        .and_then(|_| Self::canonical_primitive_or_builtin_key(&self_ty));
                    self.current_self_type = Some((type_name.to_string(), self_ty));
                    if !self.admit_source_impl(id, span, SourceImplOrigin::Source) {
                        self.current_self_type = prev_self_type;
                        return;
                    }
                    let scope_pushed = self.enter_impl_scope(id, span, Some(type_name), false);
                    let impl_trait = self.impl_trait_ref(id);

                    // Validate the impl provides EXACTLY the trait's method set
                    // (every required method present, no extraneous method),
                    // resolved through the trait's owner-qualified identity. Runs
                    // ONCE per impl, before the per-method loop, so an impl with
                    // ZERO methods (an empty `impl A for W { }` missing every
                    // required method) is still validated. Per-method signature
                    // equivalence is checked separately inside the loop.
                    if let Some(tb) = id.trait_bound.as_ref() {
                        let missing = self.check_impl_method_set_against_trait(
                            type_name,
                            tb,
                            &id.methods,
                            span,
                        );
                        match (missing, &impl_trait) {
                            (Some(missing), Some(trait_ref)) => {
                                self.note_omitted_methods(id, trait_ref, span, missing);
                            }
                            (Some(missing), None) if !missing.is_empty() => {
                                let type_name = self.impl_type_display(type_name);
                                self.report_missing_impl_methods(
                                    &tb.path.to_string(),
                                    &type_name,
                                    missing,
                                    span,
                                );
                            }
                            _ => {}
                        }
                    }

                    for method in &id.methods {
                        let sig = self.register_impl_method(
                            type_name,
                            method,
                            id.type_params.as_ref(),
                            id.where_clause.as_ref(),
                            id.trait_bound.as_ref(),
                        );
                        // Enforce impl-vs-trait signature equivalence at
                        // the impl site so mismatches surface where the user
                        // wrote them, not as a confusing "type does not satisfy
                        // trait" downstream.
                        if let (Some(tb), Some(trait_ref)) =
                            (id.trait_bound.as_ref(), impl_trait.as_ref())
                        {
                            self.check_impl_method_against_trait(
                                type_name, tb, trait_ref, method, &sig,
                            );
                        }
                        if let (Some(canonical), Some(trait_ref)) =
                            (primitive_key.clone(), impl_trait.as_ref())
                        {
                            self.record_primitive_trait_impl_method(
                                canonical,
                                trait_ref.trait_id,
                                method.name.to_string(),
                                sig,
                            );
                        }
                    }

                    // Register default trait methods not overridden in this impl
                    if let Some(trait_ref) = &impl_trait {
                        let trait_id = trait_ref.trait_id;
                        let target = self
                            .current_impl_target()
                            .expect("impl registration publishes its resolved target");
                        self.record_trait_impl_from_decl(id, trait_ref, span);

                        let overridden: HashSet<&str> =
                            id.methods.iter().map(|m| m.name.name.as_str()).collect();
                        if let Some(trait_methods) = self.trait_info(trait_id) {
                            let defaults: Vec<_> = trait_methods
                                .methods
                                .iter()
                                .filter(|m| {
                                    m.body.is_some() && !overridden.contains(m.name.name.as_str())
                                })
                                .cloned()
                                .collect();
                            // What the trait's own binders mean in this impl.
                            let mut bindings: HashMap<_, _> = trait_methods
                                .type_params
                                .iter()
                                .copied()
                                .zip(trait_ref.args.iter().cloned())
                                .collect();
                            bindings.insert(crate::ParamHead::receiver(trait_id), target.clone());
                            for m in defaults {
                                let skip =
                                    usize::from(m.params.first().is_some_and(|p| p.is_receiver));
                                let param_names: Vec<String> = m
                                    .params
                                    .iter()
                                    .skip(skip)
                                    .map(|p| p.name.to_string())
                                    .collect();
                                self.register_trait_method_sig(trait_id, &m, span);
                                let consumes_receiver = m.consumes_self;
                                let registered = self
                                    .trait_method_ids_of(trait_id, m.name.name.as_str())
                                    .and_then(|(_, method)| self.fn_sigs.get(&method).cloned());
                                let method_parameters =
                                    registered.as_ref().map_or_else(Vec::new, |signature| {
                                        signature.type_params.clone()
                                    });
                                let mut default_bounds = self.collect_type_param_bounds(
                                    id.type_params.as_ref(),
                                    id.where_clause.as_ref(),
                                    &mut Vec::new(),
                                );
                                let row_bounds = default_bounds.clone();
                                if let Some(signature) = &registered {
                                    default_bounds.extend(&signature.bounds);
                                }
                                let obligations = self.value_bound_obligations(&default_bounds);
                                let impl_parameters = self.source_parameter_heads(
                                    id.type_params.as_deref().unwrap_or_default(),
                                    span,
                                );
                                let default_binders = crate::type_facts::ImplMethodBinders {
                                    receiver: self.normalize_for_use(&target),
                                    impl_params: impl_parameters,
                                    method_params: method_parameters,
                                    obligations,
                                    checked_receivers: HashSet::new(),
                                    implemented_trait: Some(trait_ref.clone()),
                                    default_bindings: Vec::new(),
                                };
                                let type_parameters = default_binders.source_parameters();
                                let requires_mutable_receiver = registered
                                    .as_ref()
                                    .is_some_and(|sig| sig.requires_mutable_receiver);
                                let (params, return_type) = if let Some(sig) = registered {
                                    // Qualified trait signatures registered outside an impl
                                    // scope can still include a concrete receiver
                                    // (`fn bump(box: CounterBox)`) because receiver
                                    // detection there only knows about `Self`.
                                    // When copying defaults onto a concrete impl,
                                    // drop that leading receiver iff the trait sig
                                    // still has it.
                                    let sig_skip = usize::from(
                                        skip == 1 && sig.params.len() == m.params.len(),
                                    );
                                    (
                                        sig.params
                                            .iter()
                                            .skip(sig_skip)
                                            .map(|parameter| {
                                                parameter.map(|ty| {
                                                    ty.substitute_type_params_parallel(&bindings)
                                                })
                                            })
                                            .collect::<Vec<_>>(),
                                        sig.return_type.substitute_type_params_parallel(&bindings),
                                    )
                                } else {
                                    (
                                        m.params
                                            .iter()
                                            .skip(skip)
                                            .map(|p| crate::CallableParameter {
                                                ty: self.resolve_registered_annotation_ty_no_holes(
                                                    &p.ty,
                                                ),
                                                ownership: crate::ParameterOwnership::from_consume(
                                                    p.is_consume,
                                                ),
                                            })
                                            .collect(),
                                        m.return_type.as_ref().map_or(Ty::Unit, |ret| {
                                            self.resolve_registered_annotation_ty_no_holes(ret)
                                        }),
                                    )
                                };
                                // The materialized default belongs to the impl's
                                // receiver identity.
                                let receiver = ResolvedTy::from_ty(&target)
                                    .ok()
                                    .and_then(|ty| ty.impl_receiver_instance());
                                let default_body = if let (
                                    Some(implementation),
                                    Some(receiver),
                                    Some((_, slot)),
                                ) = (
                                    self.source_impl_declaration(span),
                                    receiver,
                                    self.trait_method_ids_of(trait_id, m.name.name.as_str()),
                                ) {
                                    Some(self.defs.mint_default_impl_body(
                                        implementation,
                                        slot,
                                        &receiver,
                                        &trait_ref.args,
                                    ))
                                } else {
                                    None
                                };
                                if let (Some(declaration), Some((_, slot))) = (
                                    default_body,
                                    self.trait_method_ids_of(trait_id, m.name.name.as_str()),
                                ) {
                                    self.record_default_effect(
                                        declaration,
                                        slot,
                                        &target,
                                        trait_ref,
                                    );
                                    self.record_trait_method_body(
                                        &target,
                                        trait_ref,
                                        default_binders.impl_params.clone(),
                                        row_bounds,
                                        crate::type_facts::ImplMethodSlot::Declared(slot),
                                        declaration,
                                    );
                                }
                                let mut sig = FnSig {
                                    impl_method: default_body.map(|declaration| {
                                        super::types::ImplMethodProvenance {
                                            declaration,
                                            trait_method: self.trait_method_ids_of(
                                                trait_id,
                                                m.name.name.as_str(),
                                            ),
                                            receiver: self.lookup_declaration(
                                                &self
                                                    .canonical_nominal_name(type_name)
                                                    .unwrap_or_else(|| {
                                                        self.trait_impl_type_identity(type_name)
                                                    }),
                                            ),
                                            receiver_args: target.impl_receiver_args().to_vec(),
                                            receiver_parameters: default_binders
                                                .impl_params
                                                .clone(),
                                            name: m.name.to_string(),
                                            is_inherent: false,
                                            span: span.clone(),
                                            on_hook: None,
                                        }
                                    }),
                                    type_params: type_parameters,
                                    bounds: default_bounds,
                                    param_names,
                                    params,
                                    return_type,
                                    requires_mutable_receiver,
                                    consumes_receiver,
                                    ..FnSig::default()
                                };
                                self.inherit_trait_declaration(&mut sig, Some(trait_id), &target);
                                // The trait's binders are fixed in this impl: a
                                // `where Self: ..` on the default becomes an
                                // obligation each call on the receiver proves.
                                let clauses = sig.bounds.clone();
                                let mut sig =
                                    crate::method_resolution::apply_method_receiver_substitution(
                                        sig, &bindings,
                                    );
                                sig.receiver_obligations
                                    .extend(self.associated_type_obligations(&clauses, &bindings));
                                sig.default_supertraits = self
                                    .trait_method_ids_of(trait_id, m.name.name.as_str())
                                    .map(|(declaring, _)| ReceiverObligation {
                                        param: crate::ParamHead::receiver(declaring),
                                        arg: target.clone(),
                                        bound: if declaring == trait_id {
                                            trait_ref.clone()
                                        } else {
                                            TraitRef::bare(declaring)
                                        },
                                    });
                                if let Some(declaration) = default_body {
                                    self.insert_fn_sig(declaration, sig.clone());
                                    self.impl_method_binders
                                        .insert(declaration, default_binders);
                                    if let Some((declaring_trait, slot)) =
                                        self.trait_method_ids_of(trait_id, m.name.name.as_str())
                                    {
                                        // The impl instantiates the default,
                                        // so it answers for what the body
                                        // demands of the trait's binders.
                                        let mut substitution = bindings.clone();
                                        if let Some(signature) = self.fn_sigs.get(&slot) {
                                            substitution.extend(signature.type_params.iter().map(
                                                |parameter| (*parameter, Ty::param(*parameter)),
                                            ));
                                        }
                                        self.record_generic_instantiation_site(
                                            Some(declaration),
                                            slot,
                                            substitution,
                                            &id.target_type.1,
                                        );
                                        self.file_dispatch_method(
                                            &target,
                                            id.type_params
                                                .as_ref()
                                                .is_some_and(|params| !params.is_empty()),
                                            crate::check::dispatch_table::MethodOwner::Trait(
                                                declaring_trait,
                                            ),
                                            m.name.name,
                                            declaration,
                                        );
                                    }
                                    // A materialized default is keyed exactly
                                    // like an explicit impl method: the
                                    // `Box<i64>` specialization takes its own
                                    // mangled keys and leaves the generic
                                    // `impl<T> … Box<T>` default owning the
                                    // shared dispatch key.
                                    let keys = self.impl_method_declaration_keys(
                                        type_name,
                                        m.name.name.as_str(),
                                        id.type_params.as_deref(),
                                    );
                                    self.publish_impl_method_declaration_id(&keys, declaration);
                                }
                                // A primitive receiver dispatches through the
                                // receiver-kind table, defaults included.
                                if let Some(canonical) = primitive_key.clone() {
                                    self.record_primitive_trait_impl_method(
                                        canonical,
                                        trait_id,
                                        m.name.to_string(),
                                        sig.clone(),
                                    );
                                }
                            }
                        }
                    }

                    self.current_self_type = prev_self_type;
                    if scope_pushed {
                        self.exit_impl_scope();
                    }
                }
            }
            Item::Trait(td) => {
                let trait_path = self.declaration_identity(td.name);
                let Some(trait_id) = self.require_declaration_path(&trait_path, span) else {
                    return;
                };
                // A generic trait's own params (`trait Foo<T>`) are in scope for
                // every method signature; push them and resolve those signatures
                // scope-locally so an out-of-scope generic name is rejected at
                // the annotation while the trait's legitimate `<T>` resolves.
                // (`register_trait_method_sig` pushes each method's own params.)
                let trait_sig_scope =
                    self.enter_primary_sig_scope(&[(td.type_params.as_ref(), None)]);
                for trait_item in &td.items {
                    if let TraitItem::Method(method) = trait_item {
                        self.register_trait_method_sig(trait_id, method, span);
                    }
                }
                self.exit_primary_sig_scope(trait_sig_scope);
            }
            Item::ExternBlock(eb) => {
                self.register_extern_block(eb, span);
            }
            Item::Import(id) => {
                // Always track the import span. For non-root modules the span is a byte
                // offset into the sub-module's own source file; the reportable import's
                // `source_module` tells the diagnostic renderer which file owns the span.
                self.register_import(id, Some(span));
            }
            Item::Supervisor(supervisor) => {
                let identity = self.declaration_identity(supervisor.name);
                let supervisor_decl = self.lookup_declaration(&identity);
                let scope = self.enter_primary_sig_scope(&[(Some(&supervisor.type_params), None)]);
                for method in &supervisor.methods {
                    let method_decl = supervisor_decl.and_then(|owner| {
                        self.defs.member_of_kind(
                            owner,
                            method.name.name,
                            crate::DeclarationKind::SupervisorMethod,
                        )
                    });
                    self.register_fn_sig_with_name(
                        &format!("{identity}::{}", method.name),
                        method,
                        method_decl,
                    );
                }
                self.exit_primary_sig_scope(scope);
            }
            Item::Const(declaration) => {
                let ty = self.resolve_registered_annotation_ty_no_holes(&declaration.ty);
                let owner = self.current_module.clone();
                self.register_source_constant(owner.as_deref(), declaration, ty);
            }
            Item::Macro(_)
            | Item::MacroCall(_)
            | Item::TypeDecl(_)
            | Item::TypeAlias(_)
            | Item::Machine(_)
            | Item::Record(_) => {}
        }
    }

    pub(in crate::check) fn impl_decl_is_drop_impl(id: &ImplDecl) -> bool {
        id.trait_bound.as_ref().is_some_and(|trait_bound| {
            trait_bound
                .path
                .as_single()
                .is_some_and(|ident| ident.name.as_str() == "Drop")
        })
    }

    pub(in crate::check) fn register_fn_sig(&mut self, fd: &FnDecl) {
        // A top-level free function's signature is the primary resolution of its
        // own annotations: its type-param bounds frame is pushed before the
        // params/return resolve (see `register_fn_sig_with_name`), so the
        // in-scope checks alone prove its legitimate type params resolvable. A
        // free function has no enclosing generic scope, so no extra frame is
        // pushed — the scope-local guard only suppresses the program-wide
        // type-param fallback so an out-of-scope generic name (one declared only
        // on a *different* item) is reported as unknown rather than silently
        // exempted.
        let guard = self.enter_primary_sig_scope(&[]);
        self.register_fn_sig_with_name(
            fd.name.name.as_str(),
            fd,
            self.named_item_declaration(fd.name),
        );
        self.exit_primary_sig_scope(guard);
    }

    /// Open a primary item-signature registration block: resolve the item's
    /// signature annotations in scope-LOCAL mode, where a type-parameter name is
    /// proven resolvable ONLY through the in-scope frames (the enclosing item's
    /// generics pushed here, plus the item's own generics pushed by
    /// `register_fn_sig_with_name` / `register_receive_fn` while it resolves),
    /// NOT the program-wide `declared_type_param_names` fallback.
    ///
    /// This is the totality boundary for type-param names: an out-of-scope
    /// generic (declared only on a *different* item) fails closed AT the
    /// annotation with `unknown type` instead of leaking an opaque `Ty::named`
    /// that only aborts downstream as `E_MIR: unknown type` at the MIR boundary.
    /// The program-wide fallback is too broad to prove a SOURCE annotation valid
    /// — it would exempt `fn bad(x: T)` merely because some unrelated `fn id<T>`
    /// declared `T` somewhere — so suppressing it here makes the in-scope frames
    /// authoritative for the names a signature is allowed to spell.
    ///
    /// `scopes` lists the enclosing type-param sets to push as ONE names-only
    /// bounds frame (e.g. an actor or trait's `<T>`). Pass `&[]` for items with no
    /// enclosing generics (free functions) or where the enclosing frame is
    /// already on the stack (impl methods, whose impl params `register_impl_method`
    /// pushes itself) — then only the scope-local flag is armed. Pair every
    /// call with [`Self::exit_primary_sig_scope`].
    pub(in crate::check) fn enter_primary_sig_scope(
        &mut self,
        scopes: &[(Option<&Vec<TypeParam>>, Option<&WhereClause>)],
    ) -> PrimarySigScope {
        let mut bounds = ParamBounds::default();
        for (type_params, where_clause) in scopes {
            let frame =
                self.collect_type_param_bounds(*type_params, *where_clause, &mut Vec::new());
            bounds.extend(&frame);
        }
        let pushed_frame = !bounds.is_empty();
        if pushed_frame {
            self.current_type_param_bounds.push(bounds);
        }
        let prev_scope_local = self.scope_local_type_params_only;
        self.scope_local_type_params_only = true;
        PrimarySigScope {
            prev_scope_local,
            pushed_frame,
        }
    }

    /// Close a block opened by [`Self::enter_primary_sig_scope`], restoring the
    /// previous scope-local flag and popping the enclosing-generics frame.
    #[allow(
        clippy::needless_pass_by_value,
        reason = "the by-value parameter is the contract: consuming this one-shot \
                  guard makes a double exit_primary_sig_scope a use-after-move \
                  compile error, which is what stops the enclosing-generics frame \
                  from being popped twice. Taking it by reference would defeat that."
    )]
    pub(in crate::check) fn exit_primary_sig_scope(&mut self, scope: PrimarySigScope) {
        self.scope_local_type_params_only = scope.prev_scope_local;
        if scope.pushed_frame {
            self.current_type_param_bounds.pop();
        }
    }

    /// Declaration identity for the shadow-report dedup key: a module-qualified
    /// owner plus the method name. Built in one place so the three registration
    /// paths cannot drift into three spellings of the same identity.
    pub(super) fn method_declaration_key(owner: &str, method_name: &str) -> String {
        format!("{owner}::{method_name}")
    }

    /// `["a"]` -> `a`; `["a", "b"]` -> `a and b`; `["a", "b", "c"]` -> `a, b and c`.
    pub(super) fn and_list(items: &[&str]) -> String {
        match items {
            [] => String::new(),
            [only] => (*only).to_string(),
            [head @ .., last] => format!("{} and {last}", head.join(", ")),
        }
    }

    pub(in crate::check) fn reject_shadowing_method_type_params(
        &mut self,
        method_type_params: Option<&Vec<TypeParam>>,
        enclosing: &[(Vec<String>, String)],
        declaration_owner: &str,
        decl_span: &Span,
    ) {
        let Some(method_tps) = method_type_params else {
            return;
        };
        let mut shadowed: Vec<&str> = method_tps.iter().map(|tp| tp.name.name.as_str()).collect();
        shadowed.sort_unstable();
        shadowed.dedup();
        for name in shadowed {
            // A method can shadow more than one enclosing owner at once — an
            // `impl<T> Trait<T> for X<T>` block and the trait both declare `T`.
            // That is ONE mistake at ONE span, so it is one diagnostic naming
            // every owner, not one diagnostic per owner.
            let owners: Vec<&str> = enclosing
                .iter()
                .filter(|(params, _)| params.iter().any(|outer| outer == name))
                .map(|(_, description)| description.as_str())
                .collect();
            if owners.is_empty() {
                continue;
            }
            // Registration visits a declaration more than once — trait method
            // signatures repeatedly, and an inherited default once per
            // implementing module. The key is the DECLARATION's identity
            // (module-qualified owner, method, span, parameter), never the
            // registering module's: a span alone collides across files that
            // happen to place a method at the same byte offset.
            if !self.shadowed_method_type_param_reports.insert((
                declaration_owner.to_string(),
                decl_span.start,
                decl_span.end,
                name.to_string(),
            )) {
                continue;
            }
            self.report_error_with_suggestions(
                TypeErrorKind::DuplicateDefinition,
                decl_span,
                format!(
                    "method type parameter `{name}` shadows the type parameter `{name}` \
                     declared by {}; the two cannot be told apart once the enclosing type \
                     arguments are substituted",
                    Self::and_list(&owners)
                ),
                vec![format!(
                    "rename the method's parameter so it is distinct from the enclosing `{name}`"
                )],
            );
        }
    }

    /// Register the signature of an inventoried function.
    pub(in crate::check) fn register_fn_sig_with_name(
        &mut self,
        name: &str,
        fd: &FnDecl,
        declaration: Option<crate::DefId>,
    ) {
        let Some(declaration) = declaration else {
            self.report_error(
                TypeErrorKind::CheckerInvariant,
                &fd.fn_span,
                format!("internal: function `{name}` has no declaration. Report this compiler bug"),
            );
            return;
        };
        let skip = usize::from(fd.params.first().is_some_and(|p| p.is_receiver));
        // Push the bounds BEFORE resolving the signature so the resolver can
        // validate `T.Bar` projections that appear in param/return types.
        let mut hole_vars = Vec::new();
        let bounds = self.collect_type_param_bounds(
            fd.type_params.as_ref(),
            fd.where_clause.as_ref(),
            &mut hole_vars,
        );
        let pushed_bounds = !bounds.is_empty();
        if pushed_bounds {
            self.current_type_param_bounds.push(bounds.clone());
        }
        let param_names = fd
            .params
            .iter()
            .skip(skip)
            .map(|p| p.name.to_string())
            .collect();
        let params: Vec<Ty> = fd
            .params
            .iter()
            .skip(skip)
            .map(|p| {
                let ty = self.resolve_registered_annotation_ty(&p.ty, &mut hole_vars);
                self.callable_parameter_type(ty, &p.ty.1, fd)
            })
            .collect();
        let declared_return = fd.return_type.as_ref().map_or(Ty::Unit, |ret| {
            self.resolve_registered_annotation_ty(ret, &mut hole_vars)
        });
        if pushed_bounds {
            self.current_type_param_bounds.pop();
        }
        // E_GEN_RETURN_SPELLING recovery + generator/async-generator wrap.
        let return_type = self.wrap_fn_return_type(
            fd,
            declared_return,
            fd.return_type.as_ref().map(|(_, s)| s),
            Some(declaration),
        );

        let default_owner = self.defs.path(declaration).to_string();
        let param_defaults = self.register_default_parameters(&default_owner, &fd.params, skip);
        let sig = FnSig {
            inferred_return: fd
                .return_type
                .as_ref()
                .is_some_and(|r| matches!(r.0, TypeExpr::Infer)),
            param_defaults,
            type_params: self
                .source_parameter_heads(fd.type_params.as_deref().unwrap_or_default(), &fd.fn_span),
            bounds,
            param_names,
            params: params
                .into_iter()
                .zip(fd.params.iter().skip(skip))
                .map(|(ty, parameter)| crate::CallableParameter {
                    ty,
                    ownership: crate::ParameterOwnership::from_consume(parameter.is_consume),
                })
                .collect(),
            return_type,
            doc_comment: fd.doc_comment.clone(),
            io_timeout: self.declares_io_timeout(declaration, fd),
            extern_symbol: self.ingest_extern_symbol_attrs(&fd.attributes),
            // Receiver mutability flag — see `FnSig::requires_mutable_receiver`.
            requires_mutable_receiver: fd
                .params
                .first()
                .is_some_and(|p| p.is_receiver && p.is_mutable),
            receiver_update: if fd.origin == hew_parser::ast::DeclarationOrigin::MachineStep {
                super::ReceiverUpdate::Staged
            } else {
                super::ReceiverUpdate::Replace
            },
            consumes_receiver: fd.consumes_self,
            ..FnSig::default()
        };

        self.insert_fn_sig(declaration, sig);
        self.record_fn_sig_inference_holes(declaration, hole_vars);
        // If the declaration carries `#[intrinsic("name")]`, validate its
        // placement and (if accepted) record the mapping so HIR lowering can
        // skip the body and wire to the catalog.
        if let Some(intrinsic_key) = &fd.intrinsic {
            self.register_intrinsic_declaration(declaration, intrinsic_key, name, fd);
        }
    }

    /// Validate source declarations against the shared semantic contract before
    /// publishing runtime authority. Other floor operations retain their own
    /// catalogue validation in HIR.
    pub(super) fn validate_intrinsic_signature(
        &mut self,
        declaration: crate::DefId,
        intrinsic_key: &str,
        fd: &FnDecl,
    ) -> bool {
        let key = self.defs.path(declaration);
        let Some(family) =
            crate::runtime_call::RuntimeCallFamily::from_catalog_endpoint(intrinsic_key)
        else {
            return true;
        };
        let Some(contract) = family.semantic_contract() else {
            return true;
        };
        let signature_matches = self.fn_sigs.get(&declaration).is_some_and(|signature| {
            let resolve = |ty: &Ty| {
                crate::ResolvedTy::from_ty(ty).map(|ty| {
                    super::restore_member_opacity(ty, &self.defs, &|name| {
                        self.opaque_type_ids.contains(&name)
                    })
                })
            };
            let Ok(params) = signature
                .params
                .iter()
                .map(|parameter| resolve(&parameter.ty))
                .collect::<Result<Vec<_>, _>>()
            else {
                return false;
            };
            let Ok(result) = resolve(&signature.return_type) else {
                return false;
            };
            signature
                .type_params
                .iter()
                .map(|parameter| parameter.spelling.as_str())
                .eq(family.source_intrinsic_type_params().iter().copied())
                && !fd.is_generator
                && (family != crate::RuntimeCallFamily::WatchStateReader || !fd.visibility.is_pub())
                // A parameter is consumed exactly when the contract moves it.
                && fd.params.len() == contract.arguments.len()
                && fd.params.iter().zip(contract.arguments).all(|(param, argument)| {
                    !param.is_mutable
                        && param.is_consume
                            == (argument.effect == crate::runtime_call::RuntimeArgumentEffect::Move)
                })
                && family
                    .source_intrinsic_declaration()
                    .is_none_or(|expected| expected == key)
                && contract.matches_signature(&self.defs, &params, &result)
        });
        if !signature_matches {
            self.errors.push(TypeError {
                fixes: Vec::new(),
                severity: crate::error::Severity::Error,
                kind: TypeErrorKind::IntrinsicSignatureMismatch {
                    intrinsic_key: intrinsic_key.to_string(),
                },
                span: fd.decl_span.clone(),
                message: format!(
                    "canonical intrinsic `{intrinsic_key}` has a source declaration that \
                     does not match its semantic runtime contract"
                ),
                notes: vec![],
                suggestions: vec![
                    "restore the canonical standard-library declaration's name, parameters and \
                     return type"
                        .to_string(),
                ],
                source_module: self.current_module.clone(),
            });
        }
        signature_matches
    }

    /// Validate a `#[intrinsic("…")]` declaration's placement and, if it lives
    /// in a stdlib-floor module **and** is a top-level free function, record
    /// the name→key mapping consumed by HIR lowering.
    ///
    /// The `#[intrinsic]` surface is compiler-internal-only: any declaration
    /// outside the stdlib-floor modules, including the root module, is a hard
    /// `E_INTRINSIC_OUTSIDE_FLOOR` error.
    ///
    /// **Two-axis gate** — this is the single complete enforcement point:
    ///
    /// * **(a) Module axis**: the current module must be on the floor allowlist.
    ///   `#[intrinsic]` in the root/user module or any non-floor module is
    ///   rejected with `E_INTRINSIC_OUTSIDE_FLOOR`.
    ///
    /// * **(b) Shape axis**: the `key` must be a top-level free-function name
    ///   (no `::` separator). A method key of the form `"Type::method"` — which
    ///   arises for impl methods, actor methods, and trait-impl methods that flow
    ///   through `register_fn_sig_with_name` — is rejected with
    ///   `E_INTRINSIC_ON_METHOD`, regardless of module. Compiler intrinsics are
    ///   wired to standalone catalog entries; they are never method dispatch
    ///   slots.
    ///
    /// A declaration that passes both axes is inserted into
    /// `intrinsic_declarations`. A rejected declaration is never inserted, so
    /// it cannot become a live intrinsic dispatch target.
    pub(super) fn register_intrinsic_declaration(
        &mut self,
        declaration: crate::DefId,
        intrinsic_key: &str,
        name: &str,
        fd: &FnDecl,
    ) {
        // Non-stdlib modules are rejected up-front with `E_UNKNOWN_ATTRIBUTE`
        // by the unified substrate-attribute gate; never register them here or
        // layer a duplicate intrinsic diagnostic on top.
        if !self.current_module_is_canonical_std {
            return;
        }
        let key = self.defs.path(declaration).to_string();
        // Shape axis (b): a key containing `::` is a method (e.g. `"Type::method"`).
        // Impl methods, actor methods, and trait-impl methods all reach here with
        // such a key via `register_fn_sig_with_name`.  Methods are never valid
        // intrinsic declarations, regardless of which module they live in.
        // Reject early and do NOT insert into `intrinsic_declarations`.
        if key.contains("::") {
            self.errors.push(TypeError {
                fixes: Vec::new(),
                severity: crate::error::Severity::Error,
                kind: TypeErrorKind::IntrinsicOnMethod {
                    intrinsic_key: intrinsic_key.to_string(),
                    method_key: key.clone(),
                },
                span: fd.decl_span.clone(),
                message: format!(
                    "`#[intrinsic(\"{intrinsic_key}\")]` on \
                     `{name}` (key `{key}`) is declared on an impl method — \
                     the `#[intrinsic]` surface is valid only on top-level free \
                     functions inside a stdlib-floor module; method dispatch \
                     slots are never wired to compiler intrinsics (A605)"
                ),
                notes: vec![(
                    fd.decl_span.clone(),
                    "Compiler intrinsics are catalog entries keyed on bare function \
                     names; they cannot be dispatched through a receiver. Expose the \
                     intrinsic as a top-level free function in the floor module and \
                     call it from the impl method body if needed."
                        .to_string(),
                    self.current_module.clone(),
                )],
                suggestions: vec![
                    "remove the `#[intrinsic(\"…\")]` attribute from this method".to_string(),
                    "if a new intrinsic is genuinely needed, declare it as a top-level \
                     free function in the appropriate stdlib-floor module"
                        .to_string(),
                ],
                source_module: self.current_module.clone(),
            });
            // Deliberately do NOT record the intrinsic mapping: a rejected
            // declaration must not become a live intrinsic dispatch target.
            return;
        }
        // Module axis (a): the declaration must live in an allowlisted floor
        // module selected from the shipped stdlib source. A user package may
        // spell itself `std.math`, so the module name alone is never authority.
        if is_intrinsic_floor_module(self.current_module.as_deref())
            && self
                .current_module
                .as_ref()
                .is_some_and(|module| self.canonical_std_module_sources.contains(module))
        {
            if !self.validate_intrinsic_signature(declaration, intrinsic_key, fd) {
                return;
            }
            self.intrinsic_declarations
                .insert(key, intrinsic_key.to_string());
            return;
        }
        let module_label = self
            .current_module
            .clone()
            .unwrap_or_else(|| "(root)".to_string());
        self.errors.push(TypeError {
            fixes: Vec::new(),
            severity: crate::error::Severity::Error,
            kind: TypeErrorKind::IntrinsicOutsideFloor {
                intrinsic_key: intrinsic_key.to_string(),
                module: module_label.clone(),
            },
            span: fd.decl_span.clone(),
            message: format!(
                "`#[intrinsic(\"{intrinsic_key}\")]` on \
                 `{name}` is declared in `{module_label}`, which is not a \
                 stdlib-floor module — the `#[intrinsic]` surface is \
                 compiler-internal-only and cannot be declared by user code"
            ),
            notes: vec![(
                fd.decl_span.clone(),
                "Memory and math intrinsics are wired by the compiler; user \
                 programs call the stdlib functions that the floor exposes, \
                 they never declare `#[intrinsic]` themselves. There is no \
                 user-visible `unsafe`/`@unsafe` surface (A605)."
                    .to_string(),
                self.current_module.clone(),
            )],
            suggestions: vec!["remove the `#[intrinsic(\"…\")]` attribute and call the \
                 corresponding stdlib function instead"
                .to_string()],
            source_module: self.current_module.clone(),
        });
        // Deliberately do NOT record the intrinsic mapping: a rejected
        // declaration must not become a live intrinsic dispatch target.
    }

    /// What `clauses` ask of the associated types of the trait binders that
    /// `bindings` fixes (`where Self.Item: Display`).
    fn associated_type_obligations(
        &self,
        clauses: &ParamBounds,
        bindings: &HashMap<crate::ParamHead, Ty>,
    ) -> Vec<ReceiverObligation> {
        let clauses = clauses.map_types(|ty| self.instantiate_schema_type(ty, bindings));
        let mut supplied: Vec<_> = bindings.keys().copied().collect();
        supplied.sort_unstable_by_key(|parameter| parameter.id);
        let binders = self.registry.associated_types.binders(&supplied);
        let mut obligations = Vec::new();
        for param in binders {
            if bindings.contains_key(&param) {
                continue;
            }
            obligations.extend(clauses.of(param.id).map(|bound| ReceiverObligation {
                param,
                arg: self.instantiate_schema_type(&Ty::param(param), bindings),
                bound: bound.clone(),
            }));
        }
        obligations
    }

    /// What the trait declaration of a method this impl writes asks of the
    /// impl's receiver and trait arguments (`where Self: Send`,
    /// `where Self.Item: Display`). A written body answers to the trait's
    /// clauses exactly as an inherited default does: each call on the
    /// receiver, and each trait object whose table holds the body, proves
    /// them.
    pub(in crate::check) fn written_method_trait_obligations(
        &self,
        implemented: &TraitRef,
        receiver: &Ty,
        method: &str,
    ) -> Vec<ReceiverObligation> {
        let Some((declaring, slot)) = self.trait_method_ids_of(implemented.trait_id, method) else {
            return Vec::new();
        };
        let Some(clauses) = self
            .fn_sigs
            .get(&slot)
            .map(|sig| sig.bounds.clone())
            .filter(|clauses| !clauses.is_empty())
        else {
            return Vec::new();
        };
        let mut bindings: HashMap<crate::ParamHead, Ty> = HashMap::new();
        if declaring == implemented.trait_id {
            if let Some(info) = self.trait_info(declaring) {
                bindings.extend(
                    info.type_params
                        .iter()
                        .copied()
                        .zip(implemented.args.iter().cloned()),
                );
            }
        }
        bindings.insert(crate::ParamHead::receiver(declaring), receiver.clone());
        let mut obligations = Vec::new();
        for (parameter, bound) in clauses.iter() {
            let Some((head, arg)) = bindings.iter().find(|(head, _)| head.id == *parameter) else {
                continue;
            };
            let mut bound = bound.clone();
            for argument in &mut bound.args {
                *argument = argument.substitute_type_params_parallel(&bindings);
            }
            for (_, ty) in &mut bound.assoc {
                *ty = ty.substitute_type_params_parallel(&bindings);
            }
            obligations.push(ReceiverObligation {
                param: *head,
                arg: arg.clone(),
                bound,
            });
        }
        obligations.extend(self.associated_type_obligations(&clauses, &bindings));
        obligations
    }

    /// Bounds outside the immutable capability services need a live proof.
    fn value_bound_obligations(
        &self,
        bounds: &ParamBounds,
    ) -> Vec<(crate::TypeParamId, crate::type_facts::ImplMethodObligation)> {
        bounds
            .iter()
            .map(|(param, bound)| {
                if !bound.args.is_empty() || !bound.assoc.is_empty() {
                    return (*param, crate::type_facts::ImplMethodObligation::Checked);
                }
                let obligation = match self.trait_marker(bound.trait_id) {
                    Some(MarkerTrait::Display) => crate::type_facts::ImplMethodObligation::Display,
                    Some(MarkerTrait::Serializable) => {
                        crate::type_facts::ImplMethodObligation::Serializable
                    }
                    Some(marker) => crate::type_facts::ImplMethodObligation::Marker(marker),
                    None => crate::type_facts::ImplMethodObligation::Checked,
                };
                (*param, obligation)
            })
            .collect()
    }

    /// Register an impl method on its declaration and file it for dispatch.
    ///
    /// `impl_type_params` carries the enclosing `impl<T, U, …>` type
    /// parameter names so they are included in the resulting `FnSig`.
    ///
    /// `impl_where_clause` carries the enclosing impl block's where-clause so
    /// that bounds of the form `impl<T> Holder<T> where T: Display` are
    /// propagated into the method signature consulted by `type_param_carries_bound`.
    ///
    /// **Important**: the caller must have already pushed the impl-level type
    /// params into `self.generic_ctx` so that type resolution sees them.
    ///
    /// Returns the built `FnSig` for callers that need to insert it
    /// on additional type names (e.g., qualified aliases).
    #[allow(
        clippy::too_many_lines,
        reason = "single-source-of-truth for impl-method registration; \
                  factoring sub-passes would obscure the ordering invariants \
                  the surrounding code relies on (bounds push/pop, \
                  receiver-skip, \
                  W3.001 Stage-2 extern_symbol mirror)"
    )]
    pub(in crate::check) fn register_impl_method(
        &mut self,
        type_name: &str,
        method: &FnDecl,
        impl_type_params: Option<&Vec<TypeParam>>,
        impl_where_clause: Option<&WhereClause>,
        trait_bound: Option<&TraitBound>,
    ) -> FnSig {
        let method_key = format!("{type_name}::{}", method.name);
        let Some(declaration_id) = self.impl_method_declaration_id(type_name, method, trait_bound)
        else {
            return FnSig::default();
        };
        if trait_bound.is_none() && method.origin == hew_parser::ast::DeclarationOrigin::Authored {
            self.defs.set_visibility(declaration_id, method.visibility);
        }
        let receiver = self
            .current_impl_target()
            .expect("impl registration publishes its resolved target");
        // Only the standard library gives a built-in type inherent methods.
        let reserved = trait_bound.is_none()
            && matches!(receiver.head(), Some(crate::TypeHead::Builtin(_)))
            && self.declaration_package(declaration_id)
                != crate::def_table::PackageOrigin::StandardLibrary;
        if let Some(owner) = self.impl_method_owner(trait_bound).filter(|_| !reserved) {
            self.file_dispatch_method(
                &receiver,
                impl_type_params.is_some_and(|params| !params.is_empty()),
                owner,
                method.name.name,
                declaration_id,
            );
        }
        if method.consumes_self {
            self.consuming_methods.insert(declaration_id);
        }
        // Preserve the exact trait declaration selected while this impl's
        // source scope is active. A bare module import can make a trait
        // unambiguous without publishing it as an ordinary named import; HIR
        // still needs the checker-owned identity for static dispatch and must
        // not reconstruct it from the trait's leaf spelling.
        let implemented_trait = trait_bound.and_then(|bound| self.resolve_trait_path(&bound.path));
        let impl_parameters = self
            .source_parameter_heads(impl_type_params.map_or(&[], Vec::as_slice), &method.fn_span);
        let method_parameters = self.source_parameter_heads(
            method.type_params.as_deref().unwrap_or_default(),
            &method.fn_span,
        );
        let implemented_trait_ref =
            trait_bound.and_then(|bound| self.resolve_written_bound(method.name.name, bound));
        if let Some(bound) = trait_bound {
            if let Some(owner) = self.impl_method_owner(trait_bound) {
                self.record_from_impl(owner, bound, &receiver, &impl_parameters, declaration_id);
            }
        }
        // Push impl-level bounds onto the resolver's stack so the method
        // signature can reference `T.Bar` where `T` is an impl type param
        // (e.g. `impl<I: Iterator> Foo for X { fn next() -> I.Item }`).
        let impl_bounds =
            self.collect_type_param_bounds(impl_type_params, impl_where_clause, &mut Vec::new());
        if let Some(implemented) = implemented_trait_ref.as_ref() {
            if let Some(slot) =
                self.impl_method_slot(implemented.trait_id, method.name.name.as_str())
            {
                self.record_trait_method_body(
                    &receiver,
                    implemented,
                    impl_parameters.clone(),
                    impl_bounds.clone(),
                    slot,
                    declaration_id,
                );
            }
        }
        let pushed_impl_bounds = !impl_bounds.is_empty();
        if pushed_impl_bounds {
            self.current_type_param_bounds.push(impl_bounds.clone());
        }
        // The impl's own params are already pushed above; `register_fn_sig_with_name`
        // pushes the method's own params internally. Enable scope-local resolution
        // for this primary signature registration so an out-of-scope generic name is
        // rejected at the annotation. The secondary resolution below stays on the
        // program-wide fallback: out-of-scope names are already rejected here, and
        // the impl/method's legitimate params are in `declared_type_param_names`.
        let impl_method_sig_scope = self.enter_primary_sig_scope(&[]);
        self.register_fn_sig_with_name(&method_key, method, Some(declaration_id));
        self.exit_primary_sig_scope(impl_method_sig_scope);
        if pushed_impl_bounds {
            self.current_type_param_bounds.pop();
        }

        // Patch the fn_sigs entry to include impl-level type params and their
        // bounds. `register_fn_sig_with_name` only records method-level params,
        // so a body would otherwise miss impl-level bounds such as `T: Display`
        // in `impl<T: Display> Holder<T>`.
        if let Some(impl_tps) = impl_type_params {
            let impl_parameters = self.source_parameter_heads(impl_tps, &method.fn_span);
            if let Some(sig) = self.fn_sigs.get_mut(&declaration_id) {
                for parameter in impl_parameters {
                    if !sig.type_params.contains(&parameter) {
                        sig.type_params.push(parameter);
                    }
                }
                sig.bounds.extend(&impl_bounds);
            }
        }

        let skip = usize::from(method.params.first().is_some_and(|p| p.is_receiver));
        let param_names: Vec<String> = method
            .params
            .iter()
            .skip(skip)
            .map(|p| p.name.to_string())
            .collect();

        // A method type parameter that shadows an enclosing one is REFUSED.
        // See `reject_shadowing_method_type_params` for the decision and why
        // scoping the two apart is not the fix.
        // Every owner whose parameters this method could shadow: the `impl`
        // block's own, and — for a trait impl — the trait's, which the impl
        // block never mentions. Collected together so a method shadowing both
        // reports once, naming both.
        let mut shadow_owners: Vec<(Vec<String>, String)> = Vec::new();
        if let Some(impl_tps) = impl_type_params {
            let params: Vec<String> = impl_tps.iter().map(|tp| tp.name.to_string()).collect();
            if !params.is_empty() {
                shadow_owners.push((
                    params,
                    format!(
                        "the `impl` block on `{}`",
                        self.impl_type_display(type_name)
                    ),
                ));
            }
        }
        if let Some(trait_id) = implemented_trait {
            let params = self.trait_type_param_names(trait_id);
            if !params.is_empty() {
                shadow_owners.push((params, format!("trait `{}`", self.defs.display(trait_id))));
            }
        }
        if !shadow_owners.is_empty() {
            // The declaration is the impl METHOD, so its identity is the
            // implementing module's type and method name — not the trait's key,
            // which every file implementing that trait would share.
            let owner = Self::method_declaration_key(
                &self.declaration_owner_key(type_name),
                method.name.name.as_str(),
            );
            self.reject_shadowing_method_type_params(
                method.type_params.as_ref(),
                &shadow_owners,
                &owner,
                &method.decl_span,
            );
        }

        // Collect type param names: impl-level + method-level.
        let mut all_type_params = self
            .source_parameter_heads(impl_type_params.map_or(&[], Vec::as_slice), &method.fn_span);
        all_type_params.extend(self.source_parameter_heads(
            method.type_params.as_deref().unwrap_or_default(),
            &method.fn_span,
        ));

        // Re-use the primary signature registered above. Besides keeping
        // `extern_symbol` validation single-shot, this preserves the exact
        // tracked inference variables shared with body checking. Every method
        // table must mirror this carrier rather than re-resolving annotations
        // into unrelated `Ty::Var`s.
        let registered = self
            .fn_sigs
            .get(&declaration_id)
            .expect("register_fn_sig_with_name must publish the impl method");
        let params = registered.params.clone();
        let return_type = registered.return_type.clone();
        let extern_symbol = registered.extern_symbol.clone();
        self.impl_method_binders.insert(
            declaration_id,
            crate::type_facts::ImplMethodBinders {
                receiver: self.normalize_for_use(&receiver),
                obligations: self.value_bound_obligations(&registered.bounds),
                impl_params: impl_parameters,
                method_params: method_parameters,
                checked_receivers: HashSet::new(),
                implemented_trait: implemented_trait_ref.clone(),
                default_bindings: Vec::new(),
            },
        );

        let mut sig = FnSig {
            impl_method: Some(super::types::ImplMethodProvenance {
                declaration: declaration_id,
                trait_method: implemented_trait.and_then(|trait_id| {
                    self.trait_method_ids_of(trait_id, method.name.name.as_str())
                }),
                receiver: self.lookup_declaration(
                    &self
                        .canonical_nominal_name(type_name)
                        .unwrap_or_else(|| self.trait_impl_type_identity(type_name)),
                ),
                receiver_args: receiver.impl_receiver_args().to_vec(),
                receiver_parameters: all_type_params
                    .iter()
                    .take(impl_type_params.map_or(0, Vec::len))
                    .copied()
                    .collect(),
                name: method.name.to_string(),
                is_inherent: trait_bound.is_none(),
                span: if method.decl_span.is_empty() {
                    method.fn_span.clone()
                } else {
                    method.decl_span.clone()
                },
                on_hook: method
                    .attributes
                    .iter()
                    .find(|attribute| attribute.name == "on")
                    .map(|attribute| {
                        (
                            attribute
                                .args
                                .first()
                                .map(hew_parser::ast::AttributeArg::as_str)
                                .unwrap_or_default()
                                .to_string(),
                            attribute.span.clone(),
                        )
                    }),
            }),
            io_timeout: registered.io_timeout,
            inferred_return: registered.inferred_return,
            param_defaults: registered.param_defaults.clone(),
            bounds: registered.bounds.clone(),
            type_params: all_type_params,
            param_names,
            params,
            return_type,
            extern_symbol,
            requires_mutable_receiver: method
                .params
                .first()
                .is_some_and(|p| p.is_receiver && p.is_mutable),
            receiver_update: if method.origin == hew_parser::ast::DeclarationOrigin::MachineStep {
                super::ReceiverUpdate::Staged
            } else {
                super::ReceiverUpdate::Replace
            },
            consumes_receiver: method.consumes_self,
            associated: !method.params.first().is_some_and(|p| p.is_receiver),
            doc_comment: method.doc_comment.clone(),
            ..FnSig::default()
        };
        self.inherit_trait_declaration(&mut sig, implemented_trait, &receiver);
        if let Some(implemented) = implemented_trait_ref.as_ref() {
            sig.receiver_obligations = self.written_method_trait_obligations(
                implemented,
                &receiver,
                method.name.name.as_str(),
            );
        }
        // Keep the primary signature's tracked inference variables. In
        // particular, an impl return annotation `-> _` must share the same
        // `Ty::Var` with body checking and every method-table mirror. Rebuilding
        // and reinserting the annotation here would create an unrelated hole
        // that can never be resolved by the method body.
        self.insert_fn_sig(declaration_id, sig.clone());
        if method
            .attributes
            .iter()
            .any(|attribute| attribute.name == "runtime")
            && self
                .defs
                .module(declaration_id)
                .is_some_and(|module| self.defs.is_standard_library(module))
        {
            if let Some(contract) = receiver
                .head()
                .and_then(crate::TypeHead::nominal)
                .and_then(crate::KnownDecl::of)
                .and_then(|receiver| {
                    crate::runtime_call::actor_ingress_runtime_contract(
                        receiver,
                        method.name.name.as_str(),
                    )
                })
            {
                self.extern_table
                    .bind_actor_ingress(declaration_id, contract);
            }
        }
        if sig.extern_symbol.is_some() {
            let declaring_module = self
                .registration_origin_module
                .clone()
                .or_else(|| self.current_module.clone());
            let trusted_compiled_stdlib = self.registration_origin_module.is_some()
                || declaring_module
                    .as_deref()
                    .is_some_and(|module| self.checking_canonical_stdlib_source(module));
            let origin = (declaring_module, trusted_compiled_stdlib);
            self.extern_method_origins.insert(declaration_id, origin);
            if trait_bound.is_none() && trusted_compiled_stdlib {
                self.bind_std_runtime_extern_method(
                    declaration_id,
                    &receiver,
                    &sig,
                    &method.decl_span,
                );
            }
        }
        // Concrete-specialized-impl dual registration.
        //
        // When two `impl Trait for Wrapper<i64>` and `impl Trait for Wrapper<string>`
        // blocks are present, both produce `method_key = "Wrapper::describe"`.  The
        // second call clobbers the first in `fn_sigs`, and codegen later emits two
        // LLVM functions under the same name → linkage crash.
        //
        // `impl_method_declaration_keys` owns the whole decision: a generic
        // declaration keeps the shared dispatch key, a concrete specialization
        // takes only its mangled `"Wrapper$$i64::describe"` keys.  The bare key
        // entry in `fn_sigs` is kept as a fallback for lookup paths that have
        // not yet been updated (e.g. method-set validation, external lookup).
        let keys = self.impl_method_declaration_keys(
            type_name,
            method.name.name.as_str(),
            impl_type_params.map(Vec::as_slice),
        );
        self.publish_impl_method_declaration_id(&keys, declaration_id);

        sig
    }

    /// File a source method in the dispatch table under the receiver its impl
    /// names: every instance for a generic impl or a plain type, one instance
    /// for a concrete specialization (`impl Show for Box<i64>`).
    pub(super) fn file_dispatch_method(
        &mut self,
        receiver: &Ty,
        impl_is_generic: bool,
        owner: crate::check::dispatch_table::MethodOwner,
        name: Symbol,
        method: crate::DefId,
    ) {
        let receiver = match receiver {
            Ty::Named { head, .. }
                if impl_is_generic
                    && owner == crate::check::dispatch_table::MethodOwner::Inherent =>
            {
                Ty::named_head(*head, Vec::new())
            }
            receiver => receiver.clone(),
        };
        let Some(instance) = ResolvedTy::from_ty(&receiver)
            .ok()
            .and_then(|ty| ty.impl_receiver_instance())
        else {
            return;
        };
        if instance.args.is_empty() || instance.head == crate::ReceiverHead::Any {
            self.dispatch
                .insert_generic(instance.head, owner, name, method);
        } else {
            self.dispatch
                .insert_specialized(instance, owner, name, method);
        }
    }

    /// The type the active impl block's target resolved to.
    pub(in crate::check) fn current_impl_target(&self) -> Option<Ty> {
        self.current_self_type
            .as_ref()
            .map(|(_, self_ty)| self_ty.clone())
    }

    /// The dispatch owner of an impl's methods.
    pub(super) fn impl_method_owner(
        &mut self,
        trait_bound: Option<&TraitBound>,
    ) -> Option<crate::check::dispatch_table::MethodOwner> {
        match trait_bound {
            None => Some(crate::check::dispatch_table::MethodOwner::Inherent),
            Some(bound) => self
                .resolve_trait_path(&bound.path)
                .map(crate::check::dispatch_table::MethodOwner::Trait),
        }
    }

    /// Derive the canonical impl-target key from a resolved `self_ty` so
    /// registration paths use Scope-resolved identities instead of AST path
    /// spellings.
    pub(in crate::check) fn impl_target_identity(&self, self_ty: &Ty) -> String {
        match self_ty {
            Ty::Named { head, .. } => match head {
                crate::TypeHead::Nominal(nominal) | crate::TypeHead::Actor(nominal) => {
                    self.defs.path(nominal.id.declaration()).to_string()
                }
                crate::TypeHead::Builtin(builtin) => builtin.canonical_name().to_string(),
                crate::TypeHead::Param(_) => crate::resolved_ty::ANY_RECEIVER.to_string(),
            },
            Ty::Generator { .. } => crate::BuiltinType::Generator.canonical_name().to_string(),
            // The elements are the identity, so they keep their full paths.
            Ty::Tuple(_) | Ty::Array(..) => self_ty.to_string(),
            _ => self_ty.user_facing().to_string(),
        }
    }

    /// Derive every key one impl method's declaration identity is published
    /// under, from the shape of the enclosing impl block.
    ///
    /// A generic declaration (`impl<T> Render for Box<T>`) owns the shared
    /// `Type::method` dispatch key and its module-canonical form. A concrete
    /// specialization (`impl Render for Box<i64>`) owns ONLY the mangled
    /// `Type$$i64::method` keys, so it cannot overwrite the generic
    /// declaration's identity for a different receiver instance.
    ///
    /// Explicit impl methods and materialized trait defaults both publish
    /// through this one derivation. When the two producers keyed the same
    /// declaration differently, a specialization's materialized default
    /// overwrote the generic impl's entry under the shared key, HIR's impl
    /// block then advertised a declaration its emitted body did not carry, and
    /// the generic default lost its monomorphization entirely.
    pub(super) fn impl_method_declaration_keys(
        &self,
        type_name: &str,
        method_name: &str,
        impl_type_params: Option<&[TypeParam]>,
    ) -> ImplMethodDeclarationKeys {
        let canonical_shared = format!("{type_name}::{method_name}");
        // Within a type's own declaring module, legacy callers still query
        // the unqualified `Type::method` shared key alongside the
        // owner-qualified canonical entry. External impls on imported types
        // keep only the canonical owner-qualified key.
        let shared = self
            .current_module
            .as_deref()
            .and_then(|owner| type_name.strip_prefix(owner))
            .and_then(|rest| rest.strip_prefix('.'))
            .filter(|local| !local.contains('.'))
            .map_or_else(
                || canonical_shared.clone(),
                |local| format!("{local}::{method_name}"),
            );
        // `scoped_module_item_name` deliberately rejects presentation names
        // containing `::`; an impl method key necessarily has that separator.
        // Build the module-owned form directly.
        let module_owned = |key: &str, owner: &str| -> String {
            if owner.contains('.') {
                key.to_string()
            } else {
                self.current_module
                    .as_ref()
                    .map_or_else(|| key.to_string(), |module| format!("{module}.{key}"))
            }
        };
        let canonical = module_owned(&canonical_shared, type_name);
        // No impl-level type params means this impl block is concrete; it is a
        // specialization only when its self type also carries concrete args.
        let is_concrete_specialised_impl = impl_type_params.is_none_or(<[TypeParam]>::is_empty);
        let concrete_receiver_args = self
            .current_self_type
            .as_ref()
            .filter(|(self_type_name, _)| self_type_name == type_name)
            .filter(|(_, self_ty)| !self_ty.is_structural_impl_receiver())
            .map(|(_, self_ty)| self_ty.impl_receiver_args().to_vec())
            .filter(|args| !args.is_empty());
        let Some(self_type_args) = concrete_receiver_args.filter(|_| is_concrete_specialised_impl)
        else {
            return ImplMethodDeclarationKeys {
                shared: Some(shared),
                canonical: Some(canonical),
                mangled: Vec::new(),
            };
        };
        // Resolve each type arg to a concrete `ResolvedTy` before mangling.
        // An arg carrying an inference variable or error node cannot appear for
        // a concrete specialized impl; if one does, the specialization
        // publishes nothing rather than falling back onto the generic
        // declaration's shared key.
        let mangled = self_type_args
            .iter()
            .map(|ty| ResolvedTy::from_ty(ty).ok())
            .collect::<Option<Vec<_>>>()
            .and_then(|resolved_args| {
                crate::resolved_ty::mangle_impl_self_name(type_name, &resolved_args)
            })
            .map(|mangled_self| {
                let key = format!("{mangled_self}::{method_name}");
                let canonical_key = module_owned(&key, &mangled_self);
                vec![key, canonical_key]
            })
            .unwrap_or_default();
        ImplMethodDeclarationKeys {
            shared: None,
            canonical: None,
            mangled,
        }
    }

    /// Publish one impl method's declaration identity under the keys
    /// [`Self::impl_method_declaration_keys`] derived for it.
    pub(super) fn publish_impl_method_declaration_id(
        &mut self,
        keys: &ImplMethodDeclarationKeys,
        declaration_id: crate::DefId,
    ) {
        if let Some(shared) = &keys.shared {
            self.impl_method_declaration_ids
                .entry(shared.clone())
                .or_insert_with(|| declaration_id);
        }
        for key in keys.canonical.iter().chain(&keys.mangled) {
            self.impl_method_declaration_ids
                .insert(key.clone(), declaration_id);
        }
    }

    /// The receiver spelling of an impl whose target has no declaration of its
    /// own in scope.
    fn undeclared_impl_receiver(&self, type_name: &str) -> String {
        let structural = self
            .current_self_type
            .as_ref()
            .is_some_and(|(_, self_ty)| self_ty.is_structural_impl_receiver());
        if structural {
            self.current_module.as_ref().map_or_else(
                || type_name.to_string(),
                |module| format!("{module}.{type_name}"),
            )
        } else if type_name.contains('.') {
            type_name.to_string()
        } else {
            self.canonical_nominal_name(type_name).unwrap_or_else(|| {
                self.current_module.as_ref().map_or_else(
                    || type_name.to_string(),
                    |module| format!("{module}.{type_name}"),
                )
            })
        }
    }

    /// Allocate an implementation-method declaration identity while its source
    /// impl is in scope. The declared self pattern distinguishes a generic
    /// `impl<T> Trait for Box<T>` from `impl Trait for Box<i64>`; concrete call
    /// arguments deliberately do not participate.
    pub(in crate::check) fn impl_method_declaration_id(
        &mut self,
        type_name: &str,
        method: &FnDecl,
        trait_bound: Option<&TraitBound>,
    ) -> Option<crate::DefId> {
        // The receiver and trait are named by their declarations, so every
        // registration route of one impl method reaches one row.
        let receiver_id = self
            .nominal_in_scope(Ident::new(type_name))
            .or_else(|| self.nominal_at_path(type_name));
        let declared_type = receiver_id.map(|id| self.defs.path(id.declaration()).to_string());
        let receiver = declared_type.unwrap_or_else(|| self.undeclared_impl_receiver(type_name));
        let declared_args = self
            .current_self_type
            .as_ref()
            .filter(|(self_type_name, _)| self_type_name == type_name)
            .filter(|(_, self_ty)| !self_ty.is_structural_impl_receiver())
            .map(|(_, self_ty)| self_ty.impl_receiver_args().to_vec())
            .filter(|args| !args.is_empty())
            .map(|args| {
                args.iter()
                    .map(ToString::to_string)
                    .collect::<Vec<_>>()
                    .join(", ")
            });
        let declared_receiver =
            declared_args.map_or_else(|| receiver.clone(), |args| format!("{receiver}<{args}>"));
        // The method-set check diagnoses an unresolved trait. Such an impl
        // has no owner under which a method declaration can be registered.
        let trait_identity = match self.impl_method_owner(trait_bound)? {
            super::dispatch_table::MethodOwner::Inherent => "inherent".to_string(),
            super::dispatch_table::MethodOwner::Trait(declared) => {
                self.defs.path(declared).to_string()
            }
        };
        // A type may implement one generic trait at several arguments
        // (`impl From<A> for E` beside `impl From<B> for E`); the trait
        // arguments name which impl this method belongs to.
        let trait_args = trait_bound
            .and_then(|bound| bound.type_args.as_ref())
            .filter(|args| !args.is_empty())
            .map_or_else(String::new, |args| {
                let rendered: Vec<String> = args
                    .iter()
                    .map(|arg| self.resolve_type_expr(arg).to_string())
                    .collect();
                format!("<{}>", rendered.join(", "))
            });
        // A foreign receiver's owner does not identify the source impl;
        // in particular, a user override must not reuse its prelude method.
        let receiver_declaration = receiver_id.map(crate::NominalId::declaration);
        let source_owner = self.current_declaration_module().filter(|source| {
            receiver_declaration
                .and_then(|receiver| self.defs.module(receiver))
                .is_some_and(|owner| owner != *source)
        });
        let source_prefix = source_owner.map_or_else(String::new, |module| {
            format!("{}.", self.defs.module_path(module))
        });
        let path = format!(
            "{source_prefix}{receiver}::<impl {trait_identity}{trait_args} for {declared_receiver}>::{}",
            method.name
        );
        let occurrence = crate::DeclarationOccurrence::new_with_synthetic_ordinal(
            self.current_declaration_module(),
            &method.fn_span,
            self.current_item_ordinal,
            crate::DeclarationKind::ImplMethod,
            0,
        );
        // Rechecking an admitted source body keeps its declaration even when
        // the body is presented through a different lexical import surface.
        let declaration = self.defs.declaration(occurrence).map_or_else(
            || {
                self.defs
                    .declare(occurrence, method.name, receiver_declaration, path)
            },
            Ok,
        );
        let declaration = match declaration {
            Ok(declaration) => declaration,
            // An embedded stdlib declaration can be revisited through the
            // module graph. Coherence checking diagnoses authored duplicates.
            Err(crate::def_table::DeclarationIdentityError::PathAlreadyDeclared {
                established_occurrence,
                ..
            }) => {
                let established = self.defs.declaration(established_occurrence)?;
                return Some(self.defs.bind_redeclaration(occurrence, established));
            }
            Err(crate::def_table::DeclarationIdentityError::SecondSpelling { .. }) => return None,
        };
        if let Some(module) = self.current_declaration_module() {
            self.scopes.declare_type_parameters(
                module,
                declaration,
                method.fn_span.clone(),
                method
                    .type_params
                    .as_deref()
                    .unwrap_or_default()
                    .iter()
                    .map(|param| (param.name, param.span.clone())),
            );
            self.declare_default_body_parameters(module, declaration, method);
        }
        Some(declaration)
    }

    /// Rename method-level type parameter names in `ty` from the trait's
    /// declared names to the impl's declared names, paired positionally.
    ///
    /// Accepts the legitimate case where an impl renames a trait's method
    /// type param (`fn map<T>` in the trait, `fn map<U>` in the impl): after
    /// renaming, `Ty::Named { name: "T" }` becomes `Ty::Named { name: "U" }`
    /// in the expected sig so structural equality with the impl sig holds.
    ///
    /// Only renames when both sides declare the same number of method-level
    /// type params. Skips otherwise so a separate arity-of-type-params
    /// diagnostic (future) is not preempted.
    pub(super) fn rename_method_type_params(
        ty: &Ty,
        trait_parameters: &[crate::ParamHead],
        impl_parameters: &[crate::ParamHead],
    ) -> Ty {
        if trait_parameters.len() != impl_parameters.len() {
            return ty.clone();
        }
        let substitutions = trait_parameters
            .iter()
            .copied()
            .zip(impl_parameters.iter().copied().map(Ty::param))
            .collect();
        ty.substitute_type_params_parallel(&substitutions)
    }

    fn declare_default_body_parameters(
        &mut self,
        module: crate::ModuleId,
        declaration: crate::DefId,
        method: &FnDecl,
    ) {
        if let hew_parser::ast::DeclarationOrigin::DefaultArgument {
            body_start,
            body_end,
        } = method.origin
        {
            self.scopes.declare_type_parameters(
                module,
                declaration,
                body_start..body_end,
                method
                    .type_params
                    .as_deref()
                    .unwrap_or_default()
                    .iter()
                    .map(|param| (param.name, param.span.clone())),
            );
        }
    }

    pub(super) fn register_constructor_signature(
        &mut self,
        owner: &str,
        params: &[hew_parser::ast::Param],
    ) {
        let Some(declaration) = self.lookup_declaration(owner) else {
            return;
        };
        let signature = FnSig {
            type_params: self.scopes.declaration_parameters(declaration),
            param_names: params.iter().map(|param| param.name.to_string()).collect(),
            params: params
                .iter()
                .map(|param| crate::CallableParameter {
                    ty: self.resolve_registered_annotation_ty_no_holes(&param.ty),
                    ownership: crate::ParameterOwnership::from_consume(param.is_consume),
                })
                .collect(),
            param_defaults: self.register_default_parameters(owner, params, 0),
            ..FnSig::default()
        };
        self.constructor_signatures.insert(declaration, signature);
    }

    pub(in crate::check) fn register_receive_fn(
        &mut self,
        handler: crate::DefId,
        actor_name: &str,
        rf: &ReceiveFnDecl,
    ) {
        let mut generic_bindings = std::collections::HashMap::new();
        for parameter in
            self.source_parameter_heads(rf.type_params.as_deref().unwrap_or_default(), &rf.span)
        {
            generic_bindings.insert(parameter.spelling.to_string(), Ty::param(parameter));
        }
        if !generic_bindings.is_empty() {
            self.generic_ctx.push(generic_bindings);
        }

        let mut hole_vars = Vec::new();
        let bounds = self.collect_type_param_bounds(
            rf.type_params.as_ref(),
            rf.where_clause.as_ref(),
            &mut hole_vars,
        );
        let pushed_rf_bounds = !bounds.is_empty();
        let param_defaults = self.register_default_parameters(actor_name, &rf.params, 0);
        if pushed_rf_bounds {
            self.current_type_param_bounds.push(bounds.clone());
        }

        let param_names = rf.params.iter().map(|p| p.name.to_string()).collect();
        let params = rf
            .params
            .iter()
            .map(|p| crate::CallableParameter {
                ty: self.resolve_registered_annotation_ty(&p.ty, &mut hole_vars),
                ownership: crate::ParameterOwnership::from_consume(p.is_consume),
            })
            .collect();
        let declared_return_type = rf.return_type.as_ref().map_or(Ty::Unit, |ret| {
            self.resolve_registered_annotation_ty(ret, &mut hole_vars)
        });
        let fails =
            super::super::items::failure_edge(rf.return_type.as_ref(), &declared_return_type)
                .is_some();
        if fails {
            self.receive_fails_methods.insert(handler);
        }
        let return_type = if rf.is_generator {
            self.receive_generator_methods.insert(handler);
            // Delivery and producer faults are possible even without a
            // declared failure. An explicit Result yield stays nested data.
            Ty::stream(self.completion_call_type(handler, &declared_return_type))
        } else {
            declared_return_type
        };

        if pushed_rf_bounds {
            self.current_type_param_bounds.pop();
        }
        if rf.type_params.as_ref().is_some_and(|tp| !tp.is_empty()) {
            self.generic_ctx.pop();
        }

        let sig = FnSig {
            param_defaults,
            type_params: self
                .source_parameter_heads(rf.type_params.as_deref().unwrap_or_default(), &rf.span),
            bounds,
            param_names,
            params,
            return_type,
            doc_comment: rf.doc_comment.clone(),
            ..FnSig::default()
        };

        self.actor_receive_methods.insert(handler);
        self.record_fn_sig_inference_holes(handler, hole_vars);
        self.insert_fn_sig(handler, sig);
    }

    fn declares_io_timeout(&self, declaration: crate::DefId, fd: &FnDecl) -> bool {
        fd.attributes.iter().any(|attr| attr.name == "io_timeout")
            && self
                .defs
                .module(declaration)
                .is_some_and(|module| self.defs.is_standard_library(module))
    }

    /// Build a `FnSig` from a function declaration (used for user module registration).
    pub(in crate::check) fn build_fn_sig_from_decl(
        &mut self,
        declaration: crate::DefId,
        fd: &FnDecl,
    ) -> FnSig {
        let mut hole_vars = Vec::new();
        let bounds = self.collect_type_param_bounds(
            fd.type_params.as_ref(),
            fd.where_clause.as_ref(),
            &mut hole_vars,
        );
        let pushed_bounds = !bounds.is_empty();
        if pushed_bounds {
            self.current_type_param_bounds.push(bounds.clone());
        }
        let param_names = fd.params.iter().map(|p| p.name.to_string()).collect();
        let params: Vec<Ty> = fd
            .params
            .iter()
            .map(|p| {
                let ty = self.resolve_registered_annotation_ty(&p.ty, &mut hole_vars);
                self.callable_parameter_type(ty, &p.ty.1, fd)
            })
            .collect();
        let declared_return = fd.return_type.as_ref().map_or(Ty::Unit, |ret| {
            self.resolve_registered_annotation_ty(ret, &mut hole_vars)
        });
        if pushed_bounds {
            self.current_type_param_bounds.pop();
        }
        let type_params =
            self.source_parameter_heads(fd.type_params.as_deref().unwrap_or_default(), &fd.fn_span);
        // E_GEN_RETURN_SPELLING recovery + generator/async-generator wrap.
        let return_type = self.wrap_fn_return_type(
            fd,
            declared_return,
            fd.return_type.as_ref().map(|(_, s)| s),
            None,
        );
        let param_defaults = self.register_default_parameters(fd.name.name.as_str(), &fd.params, 0);
        FnSig {
            io_timeout: self.declares_io_timeout(declaration, fd),
            param_defaults,
            type_params,
            bounds,
            param_names,
            params: params
                .into_iter()
                .zip(fd.params.iter())
                .map(|(ty, parameter)| crate::CallableParameter {
                    ty,
                    ownership: crate::ParameterOwnership::from_consume(parameter.is_consume),
                })
                .collect(),
            return_type,
            doc_comment: fd.doc_comment.clone(),
            ..FnSig::default()
        }
    }
}
