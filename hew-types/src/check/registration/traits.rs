//! Checker methods grouped by responsibility: traits.
//! Split from `registration.rs`: checker methods, part 1 of 6.
#![allow(
    unused_imports,
    redundant_imports,
    clippy::wildcard_imports,
    reason = "chunk files share the parent module's import header"
)]
use super::super::types::{ImportBindingKey, SpawnKey};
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
    /// Register a supervisor declaration under an explicit identity key.
    ///
    /// `identity` is the bare name for a root or flat-file supervisor and the
    /// dotted `{module}.{name}` form for one declared inside a module, matching
    /// what the resolver mints for the same declaration and what
    /// [`Self::register_actor_decl_as`] does for an actor. `type_defs` and
    /// `supervisor_children` are keyed by it, so two modules may each declare a
    /// supervisor of the same name without one clobbering the other.
    pub(in crate::check) fn register_supervisor_decl_as(
        &mut self,
        sd: &SupervisorDecl,
        identity: &str,
    ) {
        let Some(declaration) = self.named_item_declaration(sd.name) else {
            return;
        };
        let type_params = self.declaration_parameter_heads(Ident::new(identity));
        let scope = self.enter_primary_sig_scope(&[(Some(&sd.type_params), None)]);
        let fields = sd
            .params
            .iter()
            .map(|param| (param.name.to_string(), self.resolve_type_expr(&param.ty)))
            .collect();
        let mut bounds =
            self.collect_type_param_bounds(Some(&sd.type_params), None, &mut Vec::new());
        let send = TraitRef::bare(crate::DefTable::predicate(crate::Predicate::Send));
        for parameter in &type_params {
            bounds.push(parameter.id, send.clone());
        }
        self.file_type_def(
            crate::NominalId::of_declaration(declaration),
            TypeDef {
                kind: TypeDefKind::Supervisor,
                name: identity.to_string(),
                type_params,
                bounds,
                fields,
                field_order: sd
                    .params
                    .iter()
                    .map(|param| param.name.to_string())
                    .collect(),
                variants: HashMap::default(),
                implicit_variant_fields: HashMap::default(),
                methods: HashMap::default(),
                doc_comment: None,
                is_indirect: false,
            },
        );
        let mut children = Vec::new();
        for c in &sd.children {
            let type_args = c
                .type_args
                .iter()
                .map(|arg| self.resolve_type_expr(arg))
                .collect();
            let actor_ty = if let Some(super::scope::Resolution::Nominal(actor)) =
                self.resolve_type_path(&c.actor_type)
            {
                let child_span = c
                    .actor_type
                    .segments
                    .last()
                    .map_or(&c.span, |(_, span)| span);
                if c.actor_type.segments.len() > 1
                    && !self.check_declaration_visible(actor.declaration(), child_span)
                {
                    Ty::Error
                } else {
                    Ty::named_head(self.head_of_declaration(actor), type_args)
                }
            } else {
                Ty::Error
            };
            let wiring = c
                .wired_to
                .iter()
                .flatten()
                .filter_map(|(key, sibling)| {
                    let index = sd
                        .children
                        .iter()
                        .position(|child| child.name.name.as_str() == sibling)?;
                    Some((key.clone(), index))
                })
                .collect();
            children.push(crate::check::types::SupervisorChild {
                kind: c.kind,
                name: c.name.to_string(),
                ty: Ty::actor_handle_of(&actor_ty),
                wiring,
            });
        }
        self.supervisor_children
            .insert(identity.to_string(), children);
        self.actor_spawn_args.insert(
            identity.to_string(),
            sd.params
                .iter()
                .map(|param| SpawnKey {
                    name: param.name.name,
                    required: param.default.is_none(),
                })
                .collect(),
        );
        self.register_constructor_signature(identity, &sd.params);
        self.exit_primary_sig_scope(scope);
        self.known_types.insert(identity.to_string());
    }

    /// Refuse an actor member whose name another member holds. A field and a
    /// method are both bare names in the actor's bodies; a handler is reached
    /// through a handle, so it may share a field's name but not a method's.
    pub(in crate::check) fn report_actor_member_collisions(
        &mut self,
        module: Option<crate::ModuleId>,
        actor: &ActorDecl,
    ) {
        let mut fields: HashMap<Symbol, &Span> = HashMap::default();
        let mut members: HashMap<Symbol, &Span> = HashMap::default();
        let mut collisions = Vec::new();
        for field in &actor.fields {
            if let Some(previous) = fields.insert(field.name.name, &field.name_span) {
                collisions.push((field.name, &field.name_span, previous, false));
            }
        }
        let handlers = actor
            .receive_fns
            .iter()
            .map(|handler| (handler.name, &handler.span));
        let methods = actor
            .methods
            .iter()
            .map(|method| (method.name, &method.fn_span));
        for (name, span) in handlers.chain(methods) {
            if let Some(previous) = members.insert(name.name, span) {
                collisions.push((name, span, previous, false));
            }
        }
        for method in &actor.methods {
            let entered_by_runtime = method
                .attributes
                .iter()
                .any(|attribute| matches!(attribute.name.as_str(), "on" | "intercept"));
            if let Some(field) = fields
                .get(&method.name.name)
                .filter(|_| !entered_by_runtime)
            {
                collisions.push((method.name, &method.fn_span, *field, true));
            }
        }
        let source = module
            .filter(|_| module != self.defs.root_module())
            .and_then(|module| self.defs.module_source(module))
            .map(|source| source.display().to_string());
        for (name, span, previous, names_field) in collisions {
            let (message, note) = if names_field {
                (
                    format!(
                        "method `{name}` has the name of a field of actor `{}`",
                        actor.name
                    ),
                    "the field is declared here",
                )
            } else {
                (
                    format!(
                        "`{name}` is defined multiple times in actor `{}`",
                        actor.name
                    ),
                    "previous definition here",
                )
            };
            let mut error =
                TypeError::new(TypeErrorKind::DuplicateDefinition, span.clone(), message)
                    .with_note_source(previous.clone(), note, source.clone());
            error.source_module.clone_from(&source);
            // A module reached over several import paths is inventoried again.
            if !self.errors.iter().any(|reported| {
                reported.span == error.span
                    && reported.source_module == error.source_module
                    && reported.message == error.message
            }) {
                self.errors.push(error);
            }
        }
    }

    pub(in crate::check) fn register_actor_decl(&mut self, ad: &ActorDecl) {
        let identity = self.declaration_identity(ad.name);
        self.register_actor_decl_as(ad, &identity);
    }

    /// Register an actor declaration under an explicit identity key.
    ///
    /// `identity` is the bare name for root/flat actors and the dotted
    /// `{module_short}.{name}` form for module actors (see
    /// [`Self::actor_identity`]). Every per-actor side table — `type_defs`,
    /// the Send registry, type-param bounds, init params — is keyed by this
    /// identity so two same-named actors from different modules occupy
    /// distinct entries instead of last-write-wins clobbering.
    pub(in crate::check) fn register_actor_decl_as(&mut self, ad: &ActorDecl, identity: &str) {
        let Some(declaration) = self.named_item_declaration(ad.name) else {
            return;
        };
        let nominal = crate::NominalId::of_declaration(declaration);
        // Extract type-param names from the declaration so the TypeDef's
        // positional `type_params` vector and ordinary nominal bounds share
        // one declaration authority. Actor arguments must also be Send.
        //
        // Computed and pushed into scope before field/init-param resolution
        // below: an actor's own type parameters (`actor Cache<K: Hash + Eq,
        // V: Clone>`) must already be in scope while its state fields and
        // init parameters are resolved, or a field's `HashMap<K, V>` key
        // admission cannot see K's declared bounds and is rejected as if K
        // had none.
        let type_param_names = self.declaration_parameter_heads(Ident::new(identity));
        let mut type_param_bounds =
            self.collect_type_param_bounds(Some(&ad.type_params), None, &mut Vec::new());
        let send = TraitRef::bare(crate::DefTable::predicate(crate::Predicate::Send));
        for parameter in &type_param_names {
            type_param_bounds.push(parameter.id, send.clone());
        }
        let has_type_params = !type_param_names.is_empty();
        if has_type_params {
            self.current_type_param_bounds
                .push(type_param_bounds.clone());
        }

        let mut fields = HashMap::default();
        let mut field_order: Vec<String> = Vec::new();
        let mut hole_vars = Vec::new();
        for field in &ad.fields {
            let field_ty = self.resolve_registered_annotation_ty(&field.ty, &mut hole_vars);
            field_order.push(field.name.to_string());
            fields.insert(field.name.to_string(), field_ty);
        }

        let type_def = TypeDef {
            kind: TypeDefKind::Actor,
            name: identity.to_string(),
            type_params: type_param_names,
            bounds: type_param_bounds.clone(),
            fields,
            field_order,
            variants: HashMap::default(),
            implicit_variant_fields: HashMap::default(),
            methods: HashMap::default(),
            doc_comment: ad.doc_comment.clone(),
            is_indirect: false,
        };

        // Actors are always Send
        self.registry
            .register_actor(self.head_of_declaration(nominal));

        self.file_type_def(nominal, type_def);
        // A new handle-bearing candidate entered `type_defs`; invalidate the
        // cached handle-bearing classification the same way the qualified
        // type-alias path does.
        self.handle_bearing_dirty = true;

        // Collect resolved init() parameter types for supervisor checks.  The
        // byte-copy wall is fail-closed: any shape that does not resolve to a
        // scalar `Ty` is rejected at the parameter type span.
        //
        // Always insert — actors with no init block get an empty vec so that a
        // `wired_to:` reference to such an actor correctly fires
        // "no parameter named X" (`E_SUPERVISOR_WIRED_TO_TYPE_MISMATCH`) rather
        // than silently passing through the "unknown actor" early-return.
        self.register_constructor_signature(
            identity,
            ad.init.as_ref().map_or(&[], |init| init.params.as_slice()),
        );
        if has_type_params {
            self.current_type_param_bounds.pop();
        }
        // A field without a default that init assigns is init's to
        // initialize. An init parameter sharing a field's name is
        // refused outright, so it never reaches this computation as
        // a legitimate source of the field's value.
        let deferred = ad.init.as_ref().map_or_else(Vec::new, |init| {
            let assigned = hew_parser::init_analysis::assigned_bare_names(&init.body);
            ad.fields
                .iter()
                .filter(|field| field.default.is_none() && assigned.contains(&field.name.name))
                .map(|field| field.name.to_string())
                .collect()
        });
        self.actor_deferred_fields
            .insert(identity.to_string(), deferred.clone());
        let mut spawn_args = ad
            .fields
            .iter()
            .filter(|field| !deferred.iter().any(|name| name == field.name.name.as_str()))
            .map(|field| SpawnKey {
                name: field.name.name,
                required: field.default.is_none(),
            })
            .collect::<Vec<_>>();
        if let Some(init) = &ad.init {
            spawn_args.extend(init.params.iter().map(|parameter| SpawnKey {
                name: parameter.name.name,
                required: parameter.default.is_none(),
            }));
        }
        self.actor_spawn_args
            .insert(identity.to_string(), spawn_args);
        self.record_type_def_inference_holes(identity, hole_vars);
    }

    pub(in crate::check) fn trait_info_from_decl(
        &mut self,
        tr: &TraitDecl,
        source_module: Option<String>,
        file_index: u32,
    ) -> TraitInfo {
        self.trait_info_from_decl_with_diagnostics(tr, source_module, file_index, &mut Vec::new())
    }

    pub(in crate::check) fn trait_shell_from_decl(
        &mut self,
        tr: &TraitDecl,
        source_module: Option<String>,
        file_index: u32,
    ) -> TraitInfo {
        self.trait_info_from_decl_inner(tr, source_module, file_index, false, &mut Vec::new())
    }

    pub(in crate::check) fn trait_shell_from_decl_with_diagnostics(
        &mut self,
        tr: &TraitDecl,
        source_module: Option<String>,
        file_index: u32,
        errors: &mut Vec<TypeError>,
    ) -> TraitInfo {
        self.trait_info_from_decl_inner(tr, source_module, file_index, false, errors)
    }

    /// Idempotently seed `#[lang_item("…")]` bindings from a compiled-in
    /// `std/builtins.hew` trait declaration WITHOUT claiming `lang_item_spans`.
    ///
    /// Mirrors the `trait_defs` pre-registration in `register_builtins_hew_impls`
    /// that deliberately skips `type_def_spans`: the user-redeclare path — which
    /// includes type-checking `std/builtins.hew` itself, where the same `Display`
    /// trait is processed a second time through the normal source-registration
    /// pass — must register cleanly without a `duplicate_definition` error.
    /// Genuine collisions between two source traits both tagging the same key
    /// are still caught: that path runs through `register_trait_lang_items`,
    /// which owns `lang_item_spans`.
    pub(in crate::check) fn seed_trait_lang_items(&mut self, td: &TraitDecl, span: &Span) {
        let trait_path = format!("std.builtins.{}", td.name);
        let Some(trait_id) = self.require_declaration_path(&trait_path, span) else {
            return;
        };
        if let Some(key) = &td.lang_item {
            if self.lang_items.get(key).is_none() {
                self.lang_items.insert(
                    key.clone(),
                    crate::LangItemBinding {
                        trait_name: td.name.to_string(),
                        trait_id: Some(trait_id),
                        method_name: None,
                        method_id: None,
                    },
                );
            }
        }
        for item in &td.items {
            if let TraitItem::Method(m) = item {
                if let Some(key) = &m.lang_item {
                    if self.lang_items.get(key).is_none() {
                        let method_id = self.require_declaration_path(
                            &format!("{}::{}", self.defs.path(trait_id), m.name),
                            &m.span,
                        );
                        self.lang_items.insert(
                            key.clone(),
                            crate::LangItemBinding {
                                trait_name: td.name.to_string(),
                                trait_id: Some(trait_id),
                                method_name: Some(m.name.to_string()),
                                method_id,
                            },
                        );
                    }
                }
            }
        }
    }

    /// Harvest `#[lang_item("…")]` tags from a trait declaration into
    /// [`Checker::lang_items`].
    ///
    /// Two kinds of entries are produced:
    ///
    /// * Trait-level (`#[lang_item("display")]` on the `trait` itself) →
    ///   `LangItemBinding { trait_name: <td.name>, method_name: None }`.
    /// * Method-level (`#[lang_item("display_fmt")]` on a `TraitItem::Method`)
    ///   → `LangItemBinding { trait_name: <td.name>, method_name:
    ///   Some(<m.name>) }`. The enclosing trait name is propagated so HIR
    ///   lowering can derive `<SelfType>::<method_name>` impl symbols.
    ///
    /// Duplicate keys raise `TypeError::duplicate_definition` against the
    /// trait's span so the registry remains one-binding-per-key.
    pub(in crate::check) fn register_trait_lang_items(&mut self, td: &TraitDecl, span: Span) {
        if !self.current_module_is_canonical_std {
            return;
        }
        let trait_path = self.declaration_identity(td.name);
        let Some(trait_id) = self.require_declaration_path(&trait_path, &span) else {
            return;
        };
        if let Some(key) = &td.lang_item {
            if let Some(prev) = self.lang_item_spans.insert(key.clone(), span.clone()) {
                self.errors
                    .push(TypeError::duplicate_definition(span.clone(), key, prev));
            } else {
                self.lang_items.insert(
                    key.clone(),
                    crate::LangItemBinding {
                        trait_name: td.name.to_string(),
                        trait_id: Some(trait_id),
                        method_name: None,
                        method_id: None,
                    },
                );
            }
        }
        for item in &td.items {
            if let TraitItem::Method(m) = item {
                if let Some(key) = &m.lang_item {
                    let method_span = m.span.clone();
                    if let Some(prev) = self
                        .lang_item_spans
                        .insert(key.clone(), method_span.clone())
                    {
                        self.errors
                            .push(TypeError::duplicate_definition(method_span, key, prev));
                    } else {
                        let method_id = self.require_declaration_path(
                            &format!("{}::{}", self.defs.path(trait_id), m.name),
                            &m.span,
                        );
                        self.lang_items.insert(
                            key.clone(),
                            crate::LangItemBinding {
                                trait_name: td.name.to_string(),
                                trait_id: Some(trait_id),
                                method_name: Some(m.name.to_string()),
                                method_id,
                            },
                        );
                    }
                }
            }
        }
    }

    /// Build `TraitInfo` and surface trait-body diagnostics. Duplicate
    /// `type Bar; type Bar;` declarations are reported here (the impl-side
    /// duplicate-detection is handled separately in `build_impl_alias_entries`).
    pub(in crate::check) fn trait_info_from_decl_with_diagnostics(
        &mut self,
        tr: &TraitDecl,
        source_module: Option<String>,
        file_index: u32,
        errors: &mut Vec<TypeError>,
    ) -> TraitInfo {
        self.trait_info_from_decl_inner(tr, source_module, file_index, true, errors)
    }

    pub(super) fn trait_info_from_decl_inner(
        &mut self,
        tr: &TraitDecl,
        source_module: Option<String>,
        file_index: u32,
        resolve_bounds: bool,
        errors: &mut Vec<TypeError>,
    ) -> TraitInfo {
        let mut methods = Vec::new();
        let mut associated_types: Vec<TraitAssociatedTypeInfo> = Vec::new();
        let mut seen_assoc: HashMap<String, Span> = HashMap::default();
        for item in &tr.items {
            match item {
                TraitItem::Method(m) => methods.push(m.clone()),
                TraitItem::AssociatedType {
                    name,
                    bounds,
                    default,
                    span,
                } => {
                    if let Some(prev_span) = seen_assoc.insert(name.to_string(), span.clone()) {
                        errors.push(TypeError::duplicate_definition(
                            span.clone(),
                            name.name.as_str(),
                            prev_span,
                        ));
                        continue;
                    }
                    let bounds = if resolve_bounds {
                        bounds
                            .iter()
                            .filter_map(|bound| self.resolve_written_bound(name.name, bound))
                            .collect()
                    } else {
                        Vec::new()
                    };
                    associated_types.push(TraitAssociatedTypeInfo {
                        name: name.to_string(),
                        bounds,
                        default: default.clone(),
                        span: span.clone(),
                    });
                }
            }
        }
        let declaration_name = source_module.as_ref().map_or_else(
            || tr.name.to_string(),
            |module| format!("{module}.{}", tr.name),
        );
        let type_params = if tr.type_params.as_ref().is_none_or(Vec::is_empty) {
            Vec::new()
        } else {
            self.declaration_parameter_heads(Ident::new(&declaration_name))
        };
        TraitInfo {
            source_module,
            file_index,
            methods,
            associated_types,
            type_params,
            bounds: ParamBounds::default(),
        }
    }

    pub(in crate::check) fn enter_impl_scope(
        &mut self,
        id: &ImplDecl,
        span: &Span,
        type_name: Option<&str>,
        enforce: bool,
    ) -> bool {
        let Some(target_name) = type_name else {
            return false;
        };
        let entries = self.build_impl_alias_entries(id);
        let impl_bounds = self.collect_type_param_bounds(
            id.type_params.as_ref(),
            id.where_clause.as_ref(),
            &mut Vec::new(),
        );
        if let Some(implementation) = self.source_impl_declaration(span) {
            self.impl_bounds.insert(implementation, impl_bounds.clone());
        }
        let pushed_impl_bounds = !impl_bounds.is_empty();
        if pushed_impl_bounds {
            self.current_type_param_bounds.push(impl_bounds);
        }
        let target = self.current_impl_target();
        self.impl_alias_scopes.push(ImplAliasScope {
            span: span.clone(),
            entries,
            missing_reported: HashSet::default(),
            report_missing: enforce,
        });
        let implemented_trait = self.impl_trait_ref_in_scope(id);
        if enforce && id.trait_bound.is_none() {
            for alias in &id.type_aliases {
                self.report_error(
                    TypeErrorKind::UndefinedType,
                    &alias.span,
                    format!(
                        "`{}` is an associated type, and this impl implements no trait. Declare the type outside the impl",
                        alias.name
                    ),
                );
            }
        }
        // Populate AssociatedTypeSchemas on every enter (not gated on
        // `enforce`) so projection collapse can find bindings during
        // call-site monomorphization even when this scope was entered by
        // a non-enforcing registration sweep. The first writer wins;
        // subsequent calls with the same impl idempotently re-resolve.
        if let (Some(trait_ref), Some(key)) = (
            &implemented_trait,
            target.as_ref().and_then(Self::impl_self_key),
        ) {
            let trait_id = trait_ref.trait_id;
            let trait_args: Vec<_> = trait_ref
                .args
                .iter()
                .map(|arg| self.normalize_for_use(arg))
                .collect();
            let assoc_names: Vec<Symbol> = self
                .trait_info(trait_id)
                .map(|info| {
                    info.associated_types
                        .iter()
                        .map(|a| Symbol::intern(&a.name))
                        .collect()
                })
                .unwrap_or_default();
            for assoc_name in assoc_names {
                let binding_key = (key.clone(), trait_id, assoc_name);
                let has_entry = self
                    .impl_alias_scopes
                    .last()
                    .is_some_and(|scope| scope.entries.contains_key(assoc_name.as_str()));
                if has_entry {
                    if let Some(resolved) = self.resolve_impl_associated_type(assoc_name.as_str()) {
                        if !matches!(resolved, Ty::Error) {
                            let parameters = self.source_parameter_heads(
                                id.type_params.as_deref().unwrap_or_default(),
                                &id.target_type.1,
                            );
                            let receiver = self.resolve_impl_target_type(id);
                            let bindings = self
                                .registry
                                .associated_types
                                .implementations
                                .entry(binding_key)
                                .or_default();
                            if !bindings.iter().any(|binding| {
                                binding.receiver == receiver && binding.trait_args == trait_args
                            }) {
                                bindings.push(super::super::types::ImplAssociatedType {
                                    ty: resolved,
                                    receiver,
                                    trait_args: trait_args.clone(),
                                    parameters,
                                });
                            }
                        }
                    }
                }
            }
        }
        if let (true, Some(trait_ref)) = (enforce, implemented_trait) {
            self.check_impl_associated_types(id, trait_ref.trait_id, target_name, span);
        }
        if pushed_impl_bounds {
            self.current_type_param_bounds.pop();
        }
        true
    }

    fn check_impl_associated_types(
        &mut self,
        id: &ImplDecl,
        trait_id: crate::DefId,
        target_name: &str,
        span: &Span,
    ) {
        let Some(associated_types) = self
            .trait_info(trait_id)
            .map(|info| info.associated_types.clone())
        else {
            return;
        };
        let trait_display = self.defs.display(trait_id).to_string();
        for alias in &id.type_aliases {
            let written = alias.name.name.as_str();
            if associated_types.iter().any(|assoc| assoc.name == written) {
                continue;
            }
            let declared = associated_types.iter().map(|assoc| assoc.name.as_str());
            self.report_error_with_suggestions(
                TypeErrorKind::UndefinedType,
                &alias.span,
                format!("trait `{trait_display}` has no associated type `{written}`"),
                crate::error::find_similar(written, declared),
            );
        }
        let missing: Vec<_> = associated_types
            .iter()
            .filter(|assoc| {
                !self
                    .impl_alias_scopes
                    .last()
                    .is_some_and(|scope| scope.entries.contains_key(&assoc.name))
            })
            .collect();
        for assoc in missing {
            self.report_error_with_note(
                TypeErrorKind::UndefinedType,
                span,
                format!(
                    "impl `{trait_display}` for `{target_name}` must define associated type `{}`",
                    assoc.name
                ),
                &assoc.span,
                "required associated type declared here".to_string(),
            );
        }
        let trait_args: Vec<Spanned<Ty>> = id
            .trait_bound
            .as_ref()
            .into_iter()
            .flat_map(|bound| bound.type_args.iter().flatten())
            .map(|arg| (self.resolve_type_expr(arg), arg.1.clone()))
            .collect();
        self.check_trait_argument_bounds(trait_id, target_name, &trait_args);
        let trait_args: Vec<Ty> = trait_args.into_iter().map(|(ty, _)| ty).collect();
        self.check_assoc_type_bounds(&associated_types, trait_id, target_name, &trait_args);
    }

    pub(in crate::check) fn exit_impl_scope(&mut self) {
        self.impl_alias_scopes.pop();
    }

    /// Resolve an impl's written target (`Filter<I, A>`) through `Scope` with
    /// the impl's own type parameters in scope, so `A` names the impl's binder
    /// and the head names the declaration the file sees, never a same-spelled
    /// type another module declares.
    pub(in crate::check) fn resolve_impl_target(&mut self, id: &ImplDecl) -> Ty {
        let bounds = self.collect_type_param_bounds(
            id.type_params.as_ref(),
            id.where_clause.as_ref(),
            &mut Vec::new(),
        );
        self.current_type_param_bounds.push(bounds);
        let resolved = self.resolve_impl_target_type(id);
        self.current_type_param_bounds.pop();
        resolved
    }

    fn resolve_impl_target_type(&mut self, id: &ImplDecl) -> Ty {
        let implemented = id
            .trait_bound
            .as_ref()
            .map_or_else(String::new, |bound| format!("{} for ", bound.path));
        self.impl_target = Some((id.target_type.1.clone(), implemented));
        let resolved = self.resolve_type_expr(&id.target_type);
        self.impl_target = None;
        resolved
    }

    /// The trait an impl implements, with its arguments resolved like the
    /// target's (`From<Low>` in `impl From<Low> for Wrapped`). `None` when the
    /// impl is inherent or its trait path names no trait, which the method-set
    /// check reports.
    pub(in crate::check) fn impl_trait_ref(&mut self, id: &ImplDecl) -> Option<TraitRef> {
        id.trait_bound.as_ref()?;
        let bounds = self.collect_type_param_bounds(
            id.type_params.as_ref(),
            id.where_clause.as_ref(),
            &mut Vec::new(),
        );
        self.current_type_param_bounds.push(bounds);
        let implemented = self.impl_trait_ref_in_scope(id);
        self.current_type_param_bounds.pop();
        implemented
    }

    fn impl_trait_ref_in_scope(&mut self, id: &ImplDecl) -> Option<TraitRef> {
        let bound = id.trait_bound.as_ref()?;
        let trait_id = self.resolve_trait_path(&bound.path)?;
        let args = bound
            .type_args
            .iter()
            .flatten()
            .map(|arg| self.resolve_type_expr(arg))
            .collect();
        Some(TraitRef {
            trait_id,
            args,
            assoc: Vec::new(),
        })
    }

    /// What a trait's `Self` and type parameters mean in the impl being
    /// entered, whose trait arguments are `trait_args`.
    fn impl_bound_substitutions(
        &self,
        trait_id: crate::DefId,
        trait_args: &[Ty],
    ) -> HashMap<crate::ParamHead, Ty> {
        let mut substitutions: HashMap<_, _> = self
            .trait_info(trait_id)
            .into_iter()
            .flat_map(|info| info.type_params.iter().copied())
            .zip(trait_args.iter().cloned())
            .collect();
        if let Some(target) = self.current_impl_target() {
            substitutions.insert(crate::ParamHead::receiver(trait_id), target);
        }
        substitutions
    }

    /// A bound the trait declares, at the impl's own types.
    fn instantiate_impl_bound(
        &self,
        bound: &TraitRef,
        substitutions: &HashMap<crate::ParamHead, Ty>,
    ) -> TraitRef {
        let instantiate =
            |ty: &Ty| self.normalize_for_use(&ty.substitute_type_params_parallel(substitutions));
        TraitRef {
            trait_id: bound.trait_id,
            args: bound.args.iter().map(instantiate).collect(),
            assoc: bound
                .assoc
                .iter()
                .map(|(name, ty)| (*name, instantiate(ty)))
                .collect(),
        }
    }

    /// Enforce the bounds a trait declares on its own type parameters
    /// (`trait K<T: Display>`) on an impl's trait arguments. The trait's
    /// default bodies rely on them.
    fn check_trait_argument_bounds(
        &mut self,
        trait_id: crate::DefId,
        target_name: &str,
        trait_args: &[Spanned<Ty>],
    ) {
        let Some((parameters, declared)) = self
            .trait_info(trait_id)
            .map(|info| (info.type_params.clone(), info.bounds.clone()))
        else {
            return;
        };
        let arguments: Vec<_> = trait_args.iter().map(|(ty, _)| ty.clone()).collect();
        let substitutions = self.impl_bound_substitutions(trait_id, &arguments);
        let trait_display = self.defs.display(trait_id).to_string();
        for (parameter, (argument, span)) in parameters.iter().zip(trait_args) {
            if argument.contains_error() {
                continue;
            }
            for bound in declared.of(parameter.id) {
                let bound = self.instantiate_impl_bound(bound, &substitutions);
                if self.type_satisfies_bound(argument, &bound)
                    && self.bound_associated_types_agree(argument, &bound)
                {
                    continue;
                }
                let bound_display = self.trait_ref_display(&bound);
                let (reason, suggestions) = self.instant_bound_advice(argument, &bound);
                self.report_error_with_suggestions(
                    TypeErrorKind::BoundsNotSatisfied,
                    span,
                    format!(
                        "type parameter `{}` of trait `{trait_display}` in impl for \
                         `{target_name}` is bound by trait `{bound_display}` but `{}` does not \
                         implement `{bound_display}`{reason}",
                        parameter.spelling,
                        argument.user_facing(),
                    ),
                    suggestions,
                );
            }
        }
    }

    /// Why a type that holds an `instant` does not meet an arithmetic `bound`,
    /// and what to write instead. Empty when the `instant` is not the reason.
    pub(in crate::check) fn instant_bound_advice(
        &mut self,
        ty: &Ty,
        bound: &TraitRef,
    ) -> (String, Vec<String>) {
        use crate::check::types::INSTANT_OPERATOR_HELP;
        if !ty.contains_instant() {
            return (String::new(), Vec::new());
        }
        let condition = self.unmet_impl_condition(ty, bound);
        if let Some((part, condition)) = &condition {
            if part.is_instant() && self.arithmetic_trait(condition.trait_id) {
                return (
                    format!(
                        "; its impl needs `instant: {}`",
                        self.trait_ref_display(condition)
                    ),
                    vec![INSTANT_OPERATOR_HELP.to_string()],
                );
            }
        }
        if ty.is_instant() && self.trait_marker(bound.trait_id) == Some(MarkerTrait::Num) {
            return (
                "; `instant + instant` and the other scalar operations are refused".to_string(),
                vec!["pick the later of two instants with a comparison, \
                     `if a > b { a } else { b }`, and measure between them with `b - a`, \
                     a `duration`"
                    .to_string()],
            );
        }
        if ty.is_instant() && self.arithmetic_trait(bound.trait_id) {
            (String::new(), vec![INSTANT_OPERATOR_HELP.to_string()])
        } else {
            (String::new(), Vec::new())
        }
    }

    /// Enforce trait-side bounds on each impl-side associated-type binding.
    ///
    /// For `trait Foo { type Out: Display; }` and `impl Foo for X { type Out = Y; }`,
    /// verifies `Y: Display`. A `Y` that is one of the impl's own binders
    /// satisfies the bound through the impl's bounds, which are in scope.
    pub(super) fn check_assoc_type_bounds(
        &mut self,
        associated_types: &[TraitAssociatedTypeInfo],
        trait_id: crate::DefId,
        target_name: &str,
        trait_args: &[Ty],
    ) {
        let substitutions = self.impl_bound_substitutions(trait_id, trait_args);
        let trait_display = self.defs.display(trait_id).to_string();
        for assoc in associated_types {
            let Some(entry_span) = self
                .impl_alias_scopes
                .last()
                .and_then(|scope| scope.entries.get(&assoc.name))
                .map(|entry| entry.expr.1.clone())
            else {
                continue;
            };
            let Some(resolved) = self.resolve_impl_associated_type(&assoc.name) else {
                continue;
            };
            // Skip bounds checking when the RHS itself failed to resolve.
            // `resolve_type_expr` already emitted the primary diagnostic.
            if matches!(resolved, Ty::Error) {
                continue;
            }
            let settled = self.normalize_for_use(&resolved);
            if (settled.contains_error() && !resolved.contains_error())
                || self.leaves_supplied_projection(&settled)
            {
                self.report_error(
                    TypeErrorKind::RecursiveAlias,
                    &entry_span,
                    format!(
                        "associated type `Self.{}` recursively references itself. Choose a type that does not depend on this associated type",
                        assoc.name
                    ),
                );
                continue;
            }
            for bound in &assoc.bounds {
                let bound = self.instantiate_impl_bound(bound, &substitutions);
                if self.type_satisfies_bound(&resolved, &bound)
                    && self.bound_associated_types_agree(&resolved, &bound)
                {
                    continue;
                }
                let bound_display = self.trait_ref_display(&bound);
                let (reason, suggestions) = self.instant_bound_advice(&settled, &bound);
                self.report_error_with_suggestions(
                    TypeErrorKind::BoundsNotSatisfied,
                    &entry_span,
                    format!(
                        "associated type `{trait_display}.{}` in impl for `{target_name}` is bound by trait \
                         `{bound_display}` but `{}` does not implement `{bound_display}`{reason}",
                        assoc.name,
                        resolved.user_facing(),
                    ),
                    suggestions,
                );
            }
        }
    }

    /// Whether a settled type still projects a type that an impl supplies,
    /// which only a definition that comes back to itself leaves.
    fn leaves_supplied_projection(&self, ty: &Ty) -> bool {
        if let Ty::AssocType {
            base,
            trait_id,
            trait_args,
            assoc_name,
            ..
        } = ty
        {
            let supplied = self.registry.associated_types.implementation(
                base,
                *trait_id,
                (!trait_args.is_empty()).then_some(trait_args),
                Symbol::intern(assoc_name),
            );
            if Checker::bare_param(base).is_none() && supplied.is_some() {
                return true;
            }
        }
        ty.any_child(&|child| self.leaves_supplied_projection(child))
    }

    pub(in crate::check) fn resolve_impl_associated_type(&mut self, alias: &str) -> Option<Ty> {
        let scope_index = self.impl_alias_scopes.len().checked_sub(1)?;
        let expr = {
            let scope = &mut self.impl_alias_scopes[scope_index];
            if let Some(entry) = scope.entries.get_mut(alias) {
                if let Some(resolved) = &entry.resolved {
                    return Some(resolved.clone());
                }
                if entry.resolving {
                    let should_report =
                        scope.report_missing && scope.missing_reported.insert(alias.to_string());
                    let err_span = entry.expr.1.clone();
                    if should_report {
                        self.report_error(
                            TypeErrorKind::RecursiveAlias,
                            &err_span,
                            format!("associated type `Self.{alias}` recursively references itself. Choose a type that does not depend on this associated type"),
                        );
                    }
                    return Some(Ty::Error);
                }
                entry.resolving = true;
                entry.expr.clone()
            } else {
                let should_report =
                    scope.report_missing && scope.missing_reported.insert(alias.to_string());
                let err_span = scope.span.clone();
                if should_report {
                    self.report_error(
                        TypeErrorKind::UndefinedType,
                        &err_span,
                        format!("type alias `Self.{alias}` is not defined in this impl"),
                    );
                }
                return Some(Ty::Error);
            }
        };
        let ty = self.resolve_type_expr(&expr);
        if let Some(scope) = self.impl_alias_scopes.get_mut(scope_index) {
            if let Some(entry) = scope.entries.get_mut(alias) {
                entry.resolving = false;
                entry.resolved = Some(ty.clone());
            }
        }
        Some(ty)
    }

    /// Refuse each cycle in the supertrait graph once. Every strongly
    /// connected group of traits that holds a cycle is reported at its
    /// earliest-declared member, naming one cycle through that member in
    /// order (`A → B → A`). The graph is over trait declarations, so a cycle
    /// through generic supertraits (`trait A<T>: B<T>`) counts as well.
    pub(in crate::check) fn report_supertrait_cycles(&mut self) {
        // A cycle cannot reach a new trait from a frozen declaration.
        // The library already reported cycles among its own declarations.
        if self.trait_super.local().is_empty() {
            return;
        }
        let mut traits: Vec<crate::DefId> = self.trait_super.keys().copied().collect();
        traits.sort_unstable();
        for component in self.supertrait_components(&traits) {
            let declaration = *component.iter().min().expect("a component has a member");
            let Some(cycle) = self.supertrait_cycle_through(declaration, &component) else {
                continue;
            };
            let names = cycle
                .iter()
                .chain(std::iter::once(&declaration))
                .map(|id| self.defs.name(*id).to_string())
                .collect::<Vec<_>>();
            // A long cycle names its first and last few traits and counts
            // the rest, so the message stays one readable line.
            let path = if names.len() > 10 {
                format!(
                    "{} → … {} more … → {}",
                    names[..4].join(" → "),
                    names.len() - 7,
                    names[names.len() - 3..].join(" → ")
                )
            } else {
                names.join(" → ")
            };
            let span = self
                .defs
                .site(declaration)
                .map(crate::def_table::DeclarationOccurrence::span)
                .unwrap_or_default();
            let mut error = TypeError::new(
                TypeErrorKind::SupertraitCycle,
                span,
                format!(
                    "trait `{}` is its own supertrait ({path}); supertraits cannot \
                     form a cycle",
                    self.defs.name(declaration)
                ),
            );
            error.source_module = self.declaration_diagnostic_source(declaration);
            self.errors.push(error);
        }
    }

    /// The strongly connected components of the supertrait graph over
    /// `traits` (Tarjan's algorithm, without recursion).
    fn supertrait_components(&self, traits: &[crate::DefId]) -> Vec<Vec<crate::DefId>> {
        let mut index: HashMap<crate::DefId, (usize, usize)> = HashMap::default();
        let mut on_stack: HashSet<crate::DefId> = HashSet::default();
        let mut stack: Vec<crate::DefId> = Vec::new();
        let mut components = Vec::new();
        for &root in traits {
            if index.contains_key(&root) {
                continue;
            }
            let mut work: Vec<(crate::DefId, Vec<crate::DefId>)> = Vec::new();
            let visit =
                |node: crate::DefId,
                 index: &mut HashMap<crate::DefId, (usize, usize)>,
                 stack: &mut Vec<crate::DefId>,
                 on_stack: &mut HashSet<crate::DefId>,
                 work: &mut Vec<(crate::DefId, Vec<crate::DefId>)>| {
                    let next = index.len();
                    index.insert(node, (next, next));
                    stack.push(node);
                    on_stack.insert(node);
                    let mut supers: Vec<_> = self.trait_supers(node).collect();
                    supers.reverse();
                    work.push((node, supers));
                };
            visit(root, &mut index, &mut stack, &mut on_stack, &mut work);
            while let Some((node, pending)) = work.last_mut() {
                let node = *node;
                if let Some(next) = pending.pop() {
                    match index.get(&next).copied() {
                        None => visit(next, &mut index, &mut stack, &mut on_stack, &mut work),
                        Some((next_index, _)) if on_stack.contains(&next) => {
                            let entry = index.get_mut(&node).expect("visited");
                            entry.1 = entry.1.min(next_index);
                        }
                        Some(_) => {}
                    }
                    continue;
                }
                work.pop();
                let (own, low) = index[&node];
                if let Some((parent, _)) = work.last() {
                    let parent = *parent;
                    let entry = index.get_mut(&parent).expect("visited");
                    entry.1 = entry.1.min(low);
                }
                if own == low {
                    let mut component = Vec::new();
                    while let Some(member) = stack.pop() {
                        on_stack.remove(&member);
                        component.push(member);
                        if member == node {
                            break;
                        }
                    }
                    components.push(component);
                }
            }
        }
        components
    }

    /// The shortest supertrait path from `start` back to itself within
    /// `component`, starting at `start`; `None` for a lone trait that does
    /// not name itself.
    fn supertrait_cycle_through(
        &self,
        start: crate::DefId,
        component: &[crate::DefId],
    ) -> Option<Vec<crate::DefId>> {
        let mut previous: HashMap<crate::DefId, crate::DefId> = HashMap::default();
        let mut queue = std::collections::VecDeque::from([start]);
        while let Some(node) = queue.pop_front() {
            for next in self.trait_supers(node) {
                if next == start {
                    let mut path = vec![node];
                    while let Some(&before) = previous.get(path.last().expect("non-empty")) {
                        path.push(before);
                    }
                    path.reverse();
                    return Some(path);
                }
                if component.contains(&next) && !previous.contains_key(&next) {
                    previous.insert(next, node);
                    queue.push_back(next);
                }
            }
        }
        None
    }

    /// Record trait `trait_id`'s super-traits and the bounds on its type
    /// parameters and associated types, resolved where `td` declares them.
    pub(in crate::check) fn register_trait_supers(
        &mut self,
        trait_id: crate::DefId,
        td: &TraitDecl,
    ) {
        // Resolve super-trait bindings and associated bounds after the trait's
        // members have identities, so `Self.Item` in super-trait arguments
        // (`trait Sub: Super<Item = Self.Item>`) and associated bounds refers
        // to this declaration rather than an enclosing impl.
        let parameter_bounds =
            self.collect_type_param_bounds(td.type_params.as_ref(), None, &mut Vec::new());
        let scope = self.enter_primary_sig_scope(&[(td.type_params.as_ref(), None)]);
        let previous = self.current_trait_for_self_projection.replace(trait_id);
        let previous_self_type = self.current_self_type.take();
        let supers: Vec<TraitRef> = td
            .super_traits
            .iter()
            .flatten()
            .filter_map(|bound| {
                let mut resolved = self.resolve_written_bound(td.name.name, bound)?;
                resolved.assoc = bound
                    .assoc_type_bindings
                    .iter()
                    .map(|binding| (binding.name.name, self.resolve_type_expr(&binding.ty)))
                    .collect();
                Some(resolved)
            })
            .collect();
        self.trait_super.insert(trait_id, supers);
        let mut resolved = Vec::new();
        for item in &td.items {
            let TraitItem::AssociatedType { name, bounds, .. } = item else {
                continue;
            };
            let bounds = bounds
                .iter()
                .filter_map(|bound| {
                    let mut resolved = self.resolve_written_bound(name.name, bound)?;
                    resolved.assoc = bound
                        .assoc_type_bindings
                        .iter()
                        .map(|binding| (binding.name.name, self.resolve_type_expr(&binding.ty)))
                        .collect();
                    Some(resolved)
                })
                .collect();
            resolved.push((name.to_string(), bounds));
        }
        self.current_trait_for_self_projection = previous;
        self.current_self_type = previous_self_type;
        self.exit_primary_sig_scope(scope);
        if let Some(info) = self.trait_defs.get_mut(&trait_id) {
            info.bounds = parameter_bounds;
            for associated in &mut info.associated_types {
                if let Some((_, bounds)) =
                    resolved.iter().find(|(name, _)| name == &associated.name)
                {
                    associated.bounds.clone_from(bounds);
                }
            }
        }
    }

    /// Type-parameter names declared by trait `trait_id`.
    pub(super) fn trait_type_param_names(&self, trait_id: crate::DefId) -> Vec<String> {
        self.trait_info(trait_id)
            .map(|info| {
                info.type_params
                    .iter()
                    .map(|parameter| parameter.spelling.to_string())
                    .collect()
            })
            .unwrap_or_default()
    }

    /// Register one trait method's signature under its declaration and mint
    /// the trait's method identities. The first registration wins: an impl
    /// materializing an inherited default reaches here again.
    pub(super) fn register_trait_method_sig(
        &mut self,
        trait_id: crate::DefId,
        method: &hew_parser::ast::TraitMethod,
        span: &Span,
    ) {
        let trait_display = self.defs.display(trait_id).to_string();
        let trait_params = self.trait_type_param_names(trait_id);
        if !trait_params.is_empty() {
            let owner =
                Self::method_declaration_key(self.defs.path(trait_id), method.name.name.as_str());
            self.reject_shadowing_method_type_params(
                method.type_params.as_ref(),
                &[(trait_params, format!("trait `{trait_display}`"))],
                &owner,
                &method.span,
            );
        }
        let method_path = format!("{}::{}", self.defs.path(trait_id), method.name);
        let Some(method_id) = self.require_declaration_path(&method_path, &method.span) else {
            return;
        };
        let ids = (trait_id, method_id);
        self.trait_method_ids
            .insert(self.defs.path(method_id).to_string(), ids);
        if self.fn_sigs.contains_key(&method_id) {
            return;
        }

        // `Self.Bar` projection is active while the signature resolves so
        // `Self.Item` becomes a deferred `Ty::AssocType` carrier instead of an
        // opaque named type.
        let decl = FnDecl {
            origin: hew_parser::ast::DeclarationOrigin::Authored,
            attributes: method.attributes.clone(),
            is_generator: false,
            visibility: hew_parser::ast::Visibility::Private,
            name: method.name,
            type_params: method.type_params.clone(),
            params: method.params.clone(),
            return_type: method.return_type.clone(),
            where_clause: method.where_clause.clone(),
            body: hew_parser::ast::Block {
                stmts: vec![],
                trailing_expr: None,
            },
            doc_comment: method.doc_comment.clone(),
            decl_span: span.clone(),
            fn_span: method.span.clone(),
            intrinsic: None,
            consumes_self: method.consumes_self,
        };
        let prev_trait_self = self.current_trait_for_self_projection.replace(trait_id);
        self.register_fn_sig_with_name(&method_path, &decl, Some(method_id));
        // Free-function registration has no containing-type distinction.
        // Publish it here for every consumer of the canonical trait signature.
        if let Some(signature) = self.fn_sigs.get_mut(&method_id) {
            signature.associated = !method.params.first().is_some_and(|param| param.is_receiver);
        }
        self.current_trait_for_self_projection = prev_trait_self;
    }

    /// Substitute trait-side type references into impl-side concrete types.
    ///
    /// Walks `ty` recursively and replaces:
    /// * `Ty::Named { name: "Self", args: [] }` → `impl_self`
    /// * `Ty::Named { name: <trait type param>, args: [] }` → the impl-supplied
    ///   type arg from `trait_param_map`
    /// * `Ty::AssocType { base: Self, .. }` → a concrete projection carrier
    ///   over `impl_self`, then resolves it through `project_assoc_types`
    ///
    /// Used by [`Self::check_impl_method_against_trait`] to project the trait
    /// method's declared signature into the concrete shape the impl method
    /// must match. Returns the input unchanged for any subterm the
    /// substitution cannot resolve, so the later structural comparison remains
    /// fail-closed instead of guessing from presentation spellings.
    pub(super) fn substitute_trait_sig_for_impl(
        &self,
        ty: &Ty,
        impl_self: &Ty,
        trait_param_map: &HashMap<crate::ParamHead, Ty>,
        index_shorthand: bool,
    ) -> Ty {
        match ty {
            Ty::Named { head, args }
                if args.is_empty()
                    && matches!(head, crate::TypeHead::Param(parameter) if parameter.is_receiver()) =>
            {
                impl_self.clone()
            }
            Ty::Named {
                head: crate::TypeHead::Param(param),
                args,
            } if args.is_empty() => {
                if let Some(mapped) = trait_param_map.get(param) {
                    return mapped.clone();
                }
                ty.clone()
            }
            Ty::AssocType {
                base,
                trait_id,
                assoc_name,
                ..
            } => {
                // The shorthand's method parameter supplies Idx for signature
                // comparison. Its associated binding is registered under the
                // omitted application on the impl header.
                if index_shorthand
                    && self.lang_trait(crate::LangItem::Index) == Some(*trait_id)
                    && **base == Ty::param(crate::ParamHead::receiver(*trait_id))
                {
                    if let Some(binding) = self.registry.associated_types.implementation(
                        impl_self,
                        *trait_id,
                        Some(&[]),
                        Symbol::intern(assoc_name),
                    ) {
                        return self.project_assoc_types(&binding);
                    }
                }
                self.project_assoc_types(&ty.map_children_pub(&|child| {
                    self.substitute_trait_sig_for_impl(
                        child,
                        impl_self,
                        trait_param_map,
                        index_shorthand,
                    )
                }))
            }
            _ => ty.map_children_pub(&|child| {
                self.substitute_trait_sig_for_impl(
                    child,
                    impl_self,
                    trait_param_map,
                    index_shorthand,
                )
            }),
        }
    }

    pub(in crate::check) fn resolved_trait_defaults(
        &mut self,
    ) -> HashMap<crate::DefId, Vec<super::types::ResolvedTraitDefault>> {
        let saved_module = self.current_module.clone();
        let saved_file = self.current_module_idx;
        let mut declarations: Vec<(crate::DefId, TraitInfo)> = self
            .trait_defs
            .iter()
            .map(|(id, info)| (*id, info.clone()))
            .collect();
        declarations
            .sort_by(|(left, _), (right, _)| self.defs.path(*left).cmp(self.defs.path(*right)));
        let mut defaults = HashMap::default();
        for (trait_id, info) in declarations {
            self.current_module.clone_from(&info.source_module);
            self.current_module_idx = info.file_index;
            // Every method the trait reaches, inherited ones included, is
            // reachable under the trait's own path.
            let mut names: HashSet<String> =
                info.methods.iter().map(|m| m.name.to_string()).collect();
            self.collect_super_trait_method_names(trait_id, &mut names);
            for name in names {
                let Some(owner_id) = self.declaring_trait_of(trait_id, &name) else {
                    continue;
                };
                let Some(ids) = self.trait_method_ids_of(owner_id, &name) else {
                    continue;
                };
                self.trait_method_ids
                    .insert(format!("{}::{name}", self.defs.path(trait_id)), ids);
            }
            let bodies = info
                .methods
                .into_iter()
                .filter(|method| method.body.is_some())
                .filter_map(|method| {
                    let (_, method_id) =
                        self.trait_method_ids_of(trait_id, method.name.name.as_str())?;
                    Some(super::types::ResolvedTraitDefault {
                        trait_id,
                        method_id,
                        method,
                        source_module: info.source_module.clone(),
                        file_index: info.file_index,
                    })
                })
                .collect();
            defaults.insert(trait_id, bodies);
        }
        self.current_module = saved_module;
        self.current_module_idx = saved_file;
        defaults
    }

    /// The set of method names a trait requires an impl to provide. A method
    /// with a default body is optional (impls may omit it), so only bodyless
    /// methods of the trait ITSELF are "required". The "known" set
    /// additionally includes the trait's whole super-trait chain: an impl of
    /// a sub-trait may legitimately provide a super-trait method inline
    /// (`trait Sub: Super` → `impl Sub for T { fn <super-method> … }`), so
    /// such a method must not be flagged as extraneous. Super-trait REQUIRED
    /// methods are NOT folded into `required` here — they are satisfied by a
    /// separate `impl Super for T` (the idiomatic form) or enforced at the
    /// bound site, and folding them in would falsely reject that
    /// separate-impl pattern.
    ///
    /// Returns `(required, known)`, or `None` when the trait is not
    /// registered.
    pub(super) fn trait_required_and_known_methods(
        &self,
        trait_id: crate::DefId,
    ) -> Option<(HashSet<String>, HashSet<String>)> {
        if matches!(
            crate::DefTable::as_predicate(trait_id),
            Some(crate::Predicate::Ord | crate::Predicate::PartialOrd)
        ) {
            let methods = ["ge", "gt", "le", "lt"]
                .into_iter()
                .map(str::to_string)
                .collect::<HashSet<_>>();
            return Some((methods.clone(), methods));
        }
        let info = self.trait_info(trait_id)?;
        let mut required = HashSet::default();
        let mut known = HashSet::default();
        for m in &info.methods {
            known.insert(m.name.to_string());
            if m.body.is_none() {
                required.insert(m.name.to_string());
            }
        }
        self.collect_super_trait_method_names(trait_id, &mut known);
        Some((required, known))
    }

    /// Insert every method name `trait_id`'s (transitive) super-traits
    /// declare into `known`.
    pub(super) fn collect_super_trait_method_names(
        &self,
        trait_id: crate::DefId,
        known: &mut HashSet<String>,
    ) {
        for super_trait in self.trait_closure(trait_id).into_iter().skip(1) {
            if let Some(info) = self.trait_info(super_trait) {
                known.extend(info.methods.iter().map(|m| m.name.to_string()));
            }
        }
    }

    /// The trait in `trait_id`'s chain that declares `method_name`: the
    /// trait itself, or the supertrait an inline impl method is inherited
    /// from.
    pub(in crate::check) fn declaring_trait_of(
        &self,
        trait_id: crate::DefId,
        method_name: &str,
    ) -> Option<crate::DefId> {
        self.trait_closure(trait_id).into_iter().find(|candidate| {
            self.trait_info(*candidate).is_some_and(|info| {
                info.methods
                    .iter()
                    .any(|m| m.name.name.as_str() == method_name)
            })
        })
    }

    /// How a diagnostic names the receiver of the impl being checked: a blanket
    /// impl's by its own parameter.
    pub(in crate::check) fn impl_type_display(&self, identity: &str) -> String {
        match self.current_impl_target() {
            Some(target) if identity == crate::ANY_RECEIVER => target.user_facing().to_string(),
            _ => identity.to_string(),
        }
    }

    /// Refuse a method the trait does not declare, and return the required
    /// (bodyless) methods the block leaves out: the type's own methods can still
    /// supply those (`fill_omitted_methods`). `None` means the block needs no
    /// further look. The trait is the declaration the
    /// written path resolves to in the impl's scope. Per-method signature
    /// equivalence is enforced separately by `check_impl_method_against_trait`.
    pub(in crate::check) fn check_impl_method_set_against_trait(
        &mut self,
        type_name: &str,
        trait_bound: &TraitBound,
        impl_methods: &[FnDecl],
        impl_span: &Span,
    ) -> Option<Vec<String>> {
        let type_name = self.impl_type_display(type_name);
        let trait_name = &trait_bound.path.to_string();
        let trait_id = self.resolve_trait_path(&trait_bound.path);
        let ordering_predicate = matches!(
            trait_id.and_then(crate::DefTable::as_predicate),
            Some(crate::Predicate::Ord | crate::Predicate::PartialOrd)
        );
        if !ordering_predicate
            && trait_id.is_some_and(|id| crate::DefTable::as_predicate(id).is_some())
        {
            // The remaining compiler predicates carry no user method set.
            return None;
        }
        let method_set = trait_id.and_then(|id| self.trait_required_and_known_methods(id));
        let Some((required, known)) = method_set else {
            // No declaration in scope defines this trait, so there is no
            // method set to check the impl against. Accepting it would register
            // the impl's methods under a contract that does not exist.
            let similar = self.similar_traits(trait_name);
            self.report_error_with_suggestions(
                TypeErrorKind::UndefinedType,
                impl_span,
                format!("cannot find trait `{trait_name}` in this scope"),
                similar,
            );
            return None;
        };

        let trait_id = trait_id.expect("a trait with a method set resolved");
        let provided: HashSet<String> = impl_methods.iter().map(|m| m.name.to_string()).collect();

        // INHERITED method names: every method declared by a (transitively
        // reachable) SUPERTRAIT of this trait. A sub-trait may REDECLARE its
        // supertrait's methods (`trait Sub: Base { fn base(self); ... }`), which
        // makes them bodyless-required on `Sub` even though they belong to
        // `Base`. Such an inherited requirement is satisfied by a SEPARATE
        // `impl Base for T` block (not the `impl Sub for T` block), exactly as a
        // non-redeclared inherited method is — supertrait conformance is resolved
        // lazily at the call site (`no method X on T` if no impl supplies it),
        // never eagerly forced onto the sub-trait's own impl block. Dropping an
        // inherited method from `missing` here keeps redeclared and non-redeclared
        // inherited methods behaving identically; the per-method signature check
        // (`declaring_trait_of`) still validates any inline copy.
        let mut inherited: HashSet<String> = HashSet::default();
        if !ordering_predicate {
            self.collect_super_trait_method_names(trait_id, &mut inherited);
        }

        // Missing: a required (bodyless) trait method the impl never provided AND
        // that is not inherited from a supertrait (the supertrait's own impl
        // block carries that obligation).
        let mut missing: Vec<String> = required
            .iter()
            .filter(|name| !provided.contains(*name))
            .filter(|name| !inherited.contains(name.as_str()))
            .cloned()
            .collect();
        missing.sort_unstable();
        // Extra: an impl method that is not declared on the trait at all.
        let mut extra: Vec<String> = impl_methods
            .iter()
            .map(|m| m.name.to_string())
            .filter(|name| !known.contains(name.as_str()))
            .collect();
        extra.sort_unstable();
        extra.dedup();
        // A single renamed method accounts for both differences. Anchor
        // the diagnostic on the old name and show the required one.
        if let ([required], [written]) = (missing.as_slice(), extra.as_slice()) {
            let method = impl_methods
                .iter()
                .find(|m| m.name.name.as_str() == written)
                .expect("extra method comes from this impl");
            self.report_error_with_suggestions(
                TypeErrorKind::TraitImplExtraMethods {
                    trait_name: trait_name.clone(),
                    type_name: type_name.clone(),
                    methods: extra.clone(),
                },
                &method.decl_span,
                format!("trait `{trait_name}` has no method `{written}` and the impl for `{type_name}` is missing `{required}`"),
                vec![required.clone()],
            );
            return None;
        }

        if !extra.is_empty() {
            self.report_error_with_note(
                TypeErrorKind::TraitImplExtraMethods {
                    trait_name: trait_name.clone(),
                    type_name: type_name.clone(),
                    methods: extra.clone(),
                },
                impl_span,
                format!(
                    "impl `{trait_name}` for `{type_name}` declares method(s) not on the trait: {}",
                    extra.join(", ")
                ),
                impl_span,
                format!("trait `{trait_name}` declares no such method(s)"),
            );
            if let ([name], Some(error)) = (extra.as_slice(), self.errors.last_mut()) {
                error.suggestions =
                    crate::error::find_similar(name, missing.iter().map(String::as_str));
            }
        }
        if ordering_predicate && !missing.is_empty() {
            // The compiler calls an ordering's methods itself, so they are
            // written in the impl.
            self.report_missing_impl_methods(trait_name, &type_name, missing, impl_span);
            return None;
        }
        Some(missing)
    }

    pub(super) fn report_missing_impl_methods(
        &mut self,
        trait_name: &str,
        type_name: &str,
        missing: Vec<String>,
        impl_span: &Span,
    ) {
        let message = format!(
            "impl `{trait_name}` for `{type_name}` is missing required method(s): {}",
            missing.join(", ")
        );
        let note = match missing.as_slice() {
            [method] => format!("trait `{trait_name}` requires method `{method}`"),
            methods => format!(
                "trait `{trait_name}` requires methods {}",
                methods.join(", ")
            ),
        };
        self.report_error_with_note(
            TypeErrorKind::TraitImplMissingMethods {
                trait_name: trait_name.to_string(),
                type_name: type_name.to_string(),
                methods: missing,
            },
            impl_span,
            message,
            impl_span,
            note,
        );
    }

    /// Check a method of a predicate trait's impl against the one signature the
    /// compiler and the collections call it with. Returns `false` when
    /// `primary` gives the method no such signature.
    fn check_predicate_impl_signature(
        &mut self,
        type_name: &str,
        trait_name: &str,
        primary: crate::DefId,
        method: &FnDecl,
        impl_sig: &FnSig,
    ) -> bool {
        let type_name = self.impl_type_display(type_name);
        let expected = match (
            crate::DefTable::as_predicate(primary),
            method.name.name.as_str(),
        ) {
            (Some(crate::Predicate::Ord | crate::Predicate::PartialOrd), _) => Some((
                1,
                Some(Ty::Bool),
                "(self, other: Self) -> bool",
                "ordering predicate signature",
            )),
            (Some(crate::Predicate::Eq), "eq") => Some((
                1,
                Some(Ty::Bool),
                "(self, other: Self) -> bool",
                "equality signature",
            )),
            (Some(crate::Predicate::Hash), "hash") => {
                Some((0, Some(Ty::I64), "(self) -> i64", "hash signature"))
            }
            (Some(crate::Predicate::Clone), "clone") => {
                Some((0, None, "(self) -> Self", "clone signature"))
            }
            _ => None,
        };
        if let Some((arity, result, signature, detail)) = expected {
            let Some(receiver) = self.current_impl_target() else {
                return true;
            };
            let receiver = self.normalize_for_use(&receiver);
            let result = result.unwrap_or_else(|| receiver.clone());
            let valid = !impl_sig.associated
                && !impl_sig.requires_mutable_receiver
                && !impl_sig.consumes_receiver
                && method.type_params.as_ref().is_none_or(Vec::is_empty)
                && impl_sig.params.len() == arity
                && impl_sig.params.iter().all(|other| {
                    self.normalize_for_use(&other.ty) == receiver
                        && other.ownership == crate::ParameterOwnership::Borrow
                })
                && self.normalize_for_use(&impl_sig.return_type) == result;
            if !valid {
                let report_span = if method.decl_span.start == method.decl_span.end {
                    &method.fn_span
                } else {
                    &method.decl_span
                };
                self.report_error(
                    TypeErrorKind::TraitImplSignatureMismatch {
                        trait_name: trait_name.to_string(),
                        method_name: method.name.to_string(),
                        detail,
                    },
                    report_span,
                    format!(
                        "impl method `{type_name}.{}` must have signature `{signature}`",
                        method.name
                    ),
                );
            }
            return true;
        }
        false
    }

    /// Enforce that an impl method's signature matches the declared trait
    /// method's signature, after substituting `Self`, trait type parameters,
    /// and the impl's associated-type aliases. Emits at the impl method's
    /// local span so the user
    /// sees the actual divergence instead of a confusing
    /// "type does not satisfy trait" cascaded from a later call site.
    ///
    /// Silent (no diagnostic) when:
    /// * the trait method is not declared (the impl-site method-SET check in
    ///   `check_impl_method_set_against_trait` reports an extra method; this
    ///   per-method check only enforces equivalence of methods the trait
    ///   declares);
    /// * the trait signature was not registered (already produced a
    ///   diagnostic, would double-fire);
    /// * any side of the comparison contains `Ty::Error` (cascading
    ///   suppression — see the `cascading-Ty::Error` invariant);
    /// * the receiver-skip stripped a different number of params on either
    ///   side because the impl elided the receiver (treat as receiver-kind
    ///   mismatch and report).
    pub(in crate::check) fn check_impl_method_against_trait(
        &mut self,
        type_name: &str,
        trait_bound: &TraitBound,
        implemented_trait: &TraitRef,
        method: &FnDecl,
        impl_sig: &FnSig,
    ) {
        let trait_name = trait_bound.path.to_string();
        let primary = implemented_trait.trait_id;
        if self.check_predicate_impl_signature(type_name, &trait_name, primary, method, impl_sig) {
            return;
        }
        // An `impl Sub for T` (where `trait Sub: Base`) may provide an inherited
        // SUPERTRAIT method (`base`) inline. Key the signature check off the
        // trait that actually DECLARES the method; skipping inherited methods
        // here is a fail-open: a wrong-signature inline supermethod would never
        // be compared.
        let Some(declaring) = self.declaring_trait_of(primary, method.name.name.as_str()) else {
            return;
        };
        let Some(impl_self) = self.current_impl_target() else {
            return;
        };
        // A declaration can be reached with different arguments through two
        // supertraits. An inline method must satisfy every application, rather
        // than whichever path the traversal happens to visit first.
        for declaring_bound in self
            .applied_trait_closure(implemented_trait, Some(&impl_self))
            .into_iter()
            .filter(|bound| bound.trait_id == declaring)
        {
            self.check_impl_method_against_applied_trait(
                type_name,
                trait_bound,
                &declaring_bound,
                method,
                impl_sig,
            );
        }
    }

    #[allow(
        clippy::too_many_lines,
        reason = "single-source-of-truth for the impl-vs-trait sig comparison; \
                  factoring would obscure the substitution / projection / \
                  renaming order that the comparison depends on"
    )]
    fn check_impl_method_against_applied_trait(
        &mut self,
        type_name: &str,
        trait_bound: &TraitBound,
        declaring_bound: &TraitRef,
        method: &FnDecl,
        impl_sig: &FnSig,
    ) {
        let identity = type_name;
        let type_name = self.impl_type_display(type_name);
        let trait_name = trait_bound.path.to_string();
        let declaring = declaring_bound.trait_id;
        let Some(trait_info) = self.trait_info(declaring).cloned() else {
            return;
        };
        let Some(trait_method) = trait_info
            .methods
            .iter()
            .find(|m| m.name == method.name)
            .cloned()
        else {
            return;
        };
        let Some(trait_sig) = self
            .trait_method_ids_of(declaring, method.name.name.as_str())
            .and_then(|(_, method_id)| self.fn_sigs.get(&method_id).cloned())
        else {
            return;
        };

        let Some(impl_self) = self.current_impl_target() else {
            return;
        };
        let mut trait_param_map: HashMap<crate::ParamHead, Ty> = trait_info
            .type_params
            .iter()
            .copied()
            .zip(declaring_bound.args.iter().cloned())
            .collect();
        let index_shorthand = declaring_bound.args.is_empty()
            && self.lang_trait(crate::LangItem::Index) == Some(declaring);
        if index_shorthand
            && trait_info.type_params.len() == 1
            && matches!(method.name.name.as_str(), "get" | "at")
        {
            // Legacy `impl Index for T` elides `Index<Idx>` and determines
            // `Idx` from the handler's concrete index parameter. Keep that
            // compatibility at the exact lang-item declaration only; applying
            // it to arbitrary generic traits would silently infer omitted
            // arguments from whichever method happened to be checked first.
            if let Some(actual_index_ty) = impl_sig.params.first() {
                trait_param_map.insert(
                    trait_info.type_params[0],
                    self.subst.resolve(&actual_index_ty.ty),
                );
            }
        }

        let impl_parameters = self.source_parameter_heads(
            method.type_params.as_deref().unwrap_or_default(),
            &method.fn_span,
        );

        // Materialize the expected impl-side signature.
        let expected_params: Vec<crate::CallableParameter<Ty>> = trait_sig
            .params
            .iter()
            .map(|parameter| {
                parameter.map(|p| {
                    let projected = self.substitute_trait_sig_for_impl(
                        p,
                        &impl_self,
                        &trait_param_map,
                        index_shorthand,
                    );
                    Self::rename_method_type_params(
                        &projected,
                        &trait_sig.type_params,
                        &impl_parameters,
                    )
                })
            })
            .collect();
        let expected_return = {
            let projected = self.substitute_trait_sig_for_impl(
                &trait_sig.return_type,
                &impl_self,
                &trait_param_map,
                index_shorthand,
            );
            Self::rename_method_type_params(&projected, &trait_sig.type_params, &impl_parameters)
        };

        // Cascading-Ty::Error suppression: if anything in expected or actual
        // is Error, skip — earlier diagnostics already explain the failure.
        let any_error = expected_params
            .iter()
            .any(|parameter| parameter.ty.contains_error())
            || expected_return.contains_error()
            || impl_sig
                .params
                .iter()
                .any(|parameter| parameter.ty.contains_error())
            || impl_sig.return_type.contains_error();
        if any_error {
            return;
        }

        let report_span = if method.decl_span.start != method.decl_span.end {
            method.decl_span.clone()
        } else if method.fn_span.start != method.fn_span.end {
            method.fn_span.clone()
        } else {
            // Defensive: if the parser left both blank, fall back to the trait
            // method span so the message still anchors to a real source range.
            trait_method.span.clone()
        };

        if trait_sig.consumes_receiver != impl_sig.consumes_receiver {
            self.report_error_with_note(
                TypeErrorKind::TraitImplSignatureMismatch {
                    trait_name: trait_name.clone(),
                    method_name: method.name.to_string(),
                    detail: "receiver ownership",
                },
                &report_span,
                format!(
                    "impl method `{type_name}.{}` has a different receiver ownership \
                     contract than trait `{trait_name}`; `consume self` must match exactly",
                    method.name
                ),
                &trait_method.span,
                format!("trait method `{trait_name}.{}` declared here", method.name),
            );
            return;
        }

        if expected_params.len() != impl_sig.params.len() {
            // An identity `impl From<T> for T` reads its `value: T` as the
            // receiver; `E_FROM_INVALID` already names that impl.
            let identity_from = self
                .impl_method_declaration_id(identity, method, Some(trait_bound))
                .is_some_and(|declaration| {
                    self.from_impls
                        .iter()
                        .any(|row| row.method == declaration && row.source == row.target)
                });
            if identity_from {
                return;
            }
            // Arity mismatch — also fires when the impl wrote a different
            // receiver shape (e.g. `(it: X)` vs `(self)`), because the impl's
            // non-Self first param is not detected as a receiver and so is
            // *not* skipped, producing a different post-skip arity.
            self.report_error_with_note(
                TypeErrorKind::TraitImplSignatureMismatch {
                    trait_name: trait_name.clone(),
                    method_name: method.name.to_string(),
                    detail: "arity",
                },
                &report_span,
                format!(
                    "impl method `{type_name}.{}` has {} parameter(s) but trait `{trait_name}` declares {} \
                     (after substituting `Self` and projecting associated types)",
                    method.name,
                    impl_sig.params.len(),
                    expected_params.len(),
                ),
                &trait_method.span,
                format!(
                    "trait method `{trait_name}.{}` declared here",
                    method.name
                ),
            );
            return;
        }

        let written =
            |params: &Option<Vec<hew_parser::ast::TypeParam>>| params.as_ref().map_or(0, Vec::len);
        let expected_type_params = written(&trait_method.type_params);
        let actual_type_params = written(&method.type_params);
        if expected_type_params != actual_type_params {
            self.report_error_with_note(
                TypeErrorKind::TraitImplSignatureMismatch {
                    trait_name: trait_name.clone(),
                    method_name: method.name.to_string(),
                    detail: "type parameters",
                },
                &report_span,
                format!(
                    "impl method `{type_name}.{}` has {actual_type_params} type parameter(s) but trait `{trait_name}` declares {expected_type_params}",
                    method.name,
                ),
                &trait_method.span,
                format!("trait method `{trait_name}.{}` declared here", method.name),
            );
            return;
        }

        // A parameter name is part of the method's API: a named call through
        // the trait and one on the concrete type must bind alike. An impl may
        // mark a parameter unused as `_name`; callers still label it `name`.
        if let Some((trait_param, impl_param)) = trait_sig
            .param_names
            .iter()
            .zip(&impl_sig.param_names)
            .find(|(trait_param, impl_param)| {
                trait_param != impl_param
                    && impl_param.strip_prefix('_') != Some(trait_param.as_str())
            })
        {
            self.report_error_with_note(
                TypeErrorKind::ImplParamNameMismatch,
                &report_span,
                format!(
                    "impl method `{type_name}.{}` names parameter `{impl_param}` where trait `{trait_name}` names it `{trait_param}`",
                    method.name,
                ),
                &trait_method.span,
                format!("trait method `{trait_name}.{}` declared here", method.name),
            );
            return;
        }

        // Receiver-mutability axis: when both sides declare a
        // receiver, the `is_mutable` flag must match. A trait declaring
        // `fn next(var self)` and an impl declaring `fn next(self)` (or vice
        // versa) is a hard reject — the receiver-mutability axis is part of
        // the contract, not a free parameter the impl may choose.
        //
        // Determine each side's receiver-mutability flag by checking the
        // first parameter for receiver-shape. This mirrors how
        // `register_impl_method` and `register_fn_sig_with_name` already
        // detect-and-skip receivers when building the signature's params
        // list; the receiver's `is_mutable` flag is otherwise dropped on
        // the floor, which is precisely the contract gap this check closes.
        let trait_receiver_mut = trait_method
            .params
            .first()
            .is_some_and(|p| p.is_receiver && p.is_mutable);
        let impl_receiver_mut = method
            .params
            .first()
            .is_some_and(|p| p.is_receiver && p.is_mutable);
        if trait_receiver_mut != impl_receiver_mut {
            let (trait_shape, impl_shape) = if trait_receiver_mut {
                (
                    "`var self` (mutable receiver)",
                    "`self` (by-value receiver)",
                )
            } else {
                (
                    "`self` (by-value receiver)",
                    "`var self` (mutable receiver)",
                )
            };
            self.report_error_with_note(
                TypeErrorKind::TraitImplSignatureMismatch {
                    trait_name: trait_name.clone(),
                    method_name: method.name.to_string(),
                    detail: "receiver mutability",
                },
                &report_span,
                format!(
                    "impl method `{type_name}.{}` declares {impl_shape} but trait `{trait_name}` requires {trait_shape}",
                    method.name,
                ),
                &trait_method.span,
                format!(
                    "trait method `{trait_name}.{}` declared here",
                    method.name
                ),
            );
            return;
        }

        // Each side's types carry their declarations' identities, so the two
        // signatures compare directly once aliases and projections normalize.
        let canon_expected_params: Vec<crate::CallableParameter<Ty>> = expected_params
            .iter()
            .map(|parameter| parameter.map(|ty| self.normalize_for_use(ty)))
            .collect();
        let canon_actual_params: Vec<crate::CallableParameter<Ty>> = impl_sig
            .params
            .iter()
            .map(|parameter| parameter.map(|ty| self.normalize_for_use(ty)))
            .collect();
        let canon_expected_return = self.normalize_for_use(&expected_return);
        let canon_actual_return = self.normalize_for_use(&impl_sig.return_type);

        for (i, (expected, actual)) in expected_params
            .iter()
            .zip(impl_sig.params.iter())
            .enumerate()
        {
            if expected.ownership != actual.ownership {
                let mode = |ownership| match ownership {
                    crate::ParameterOwnership::Borrow => "borrowed",
                    crate::ParameterOwnership::Consume => "consuming",
                };
                self.report_error_with_note(
                    TypeErrorKind::TraitImplSignatureMismatch {
                        trait_name: trait_name.clone(),
                        method_name: method.name.to_string(),
                        detail: "parameter ownership",
                    },
                    &report_span,
                    format!("impl method `{type_name}.{}` parameter {} is {} but trait `{trait_name}` requires {}", method.name, i + 1, mode(actual.ownership), mode(expected.ownership)),
                    &trait_method.span,
                    format!("trait method `{trait_name}.{}` declared here", method.name),
                );
                return;
            }
            if canon_expected_params[i] != canon_actual_params[i] {
                let param_label = impl_sig.param_names.get(i).map_or_else(
                    || format!("parameter {}", i + 1),
                    |n| format!("parameter `{n}`"),
                );
                self.report_error_with_note(
                    TypeErrorKind::TraitImplSignatureMismatch {
                        trait_name: trait_name.clone(),
                        method_name: method.name.to_string(),
                        detail: "parameter",
                    },
                    &report_span,
                    format!(
                        "impl method `{type_name}.{}` {param_label} has type `{}` but trait `{trait_name}` \
                         requires `{}`",
                        method.name,
                        actual.ty.user_facing(),
                        expected.ty.user_facing(),
                    ),
                    &trait_method.span,
                    format!(
                        "trait method `{trait_name}.{}` declared here",
                        method.name
                    ),
                );
                return;
            }
        }

        if canon_expected_return != canon_actual_return {
            self.report_error_with_note(
                TypeErrorKind::TraitImplSignatureMismatch {
                    trait_name: trait_name.clone(),
                    method_name: method.name.to_string(),
                    detail: "return type",
                },
                &report_span,
                format!(
                    "impl method `{type_name}.{}` returns `{}` but trait `{trait_name}` requires `{}`",
                    method.name,
                    impl_sig.return_type.user_facing(),
                    expected_return.user_facing(),
                ),
                &trait_method.span,
                format!(
                    "trait method `{trait_name}.{}` declared here",
                    method.name
                ),
            );
        }
    }

    /// The registry spelling of an impl target named `type_name`: a
    /// primitive or builtin key, a monomorphic builtin enum's catalog name, or
    /// the module-owned nominal.
    pub(in crate::check) fn trait_impl_type_identity(&self, type_name: &str) -> String {
        self.canonical_primitive_or_builtin_key_for_impl_name(type_name)
            .or_else(|| {
                crate::builtin_enums::canonical_monomorphic_builtin_enum_identity(type_name)
                    .map(ToString::to_string)
            })
            .unwrap_or_else(|| {
                if crate::lookup_builtin_type(type_name).is_some() {
                    return type_name.to_string();
                }
                if let Some(canonical) = self.canonical_nominal_name(type_name) {
                    return canonical;
                }
                self.current_module_identity()
                    .filter(|_| !type_name.contains('.'))
                    .map_or_else(
                        || type_name.to_string(),
                        |module| format!("{module}.{type_name}"),
                    )
            })
    }

    /// The slot an impl method fills: a declared trait's method, or the
    /// capability a compiler predicate's method provides.
    pub(in crate::check) fn impl_method_slot(
        &self,
        trait_id: crate::DefId,
        method_name: &str,
    ) -> Option<crate::type_facts::ImplMethodSlot> {
        use crate::type_facts::{ImplMethodSlot, ValueCapability};
        match (crate::DefTable::as_predicate(trait_id), method_name) {
            (Some(crate::Predicate::Clone), "clone") => Some(ImplMethodSlot::Clone),
            (Some(crate::Predicate::Hash), "hash") => {
                Some(ImplMethodSlot::Value(ValueCapability::Hash))
            }
            (Some(crate::Predicate::Eq), "eq") => Some(ImplMethodSlot::Value(ValueCapability::Eq)),
            (Some(crate::Predicate::Ord | crate::Predicate::PartialOrd), "lt") => {
                Some(ImplMethodSlot::Value(ValueCapability::Less))
            }
            (Some(crate::Predicate::Ord | crate::Predicate::PartialOrd), "le") => {
                Some(ImplMethodSlot::Value(ValueCapability::LessEqual))
            }
            (Some(crate::Predicate::Ord | crate::Predicate::PartialOrd), "gt") => {
                Some(ImplMethodSlot::Value(ValueCapability::Greater))
            }
            (Some(crate::Predicate::Ord | crate::Predicate::PartialOrd), "ge") => {
                Some(ImplMethodSlot::Value(ValueCapability::GreaterEqual))
            }
            _ => self
                .trait_method_ids_of(trait_id, method_name)
                .map(|(_, method)| ImplMethodSlot::Declared(method)),
        }
    }

    pub(in crate::check) fn select_display_method(
        &mut self,
        receiver: &ResolvedTy,
    ) -> Option<crate::type_facts::SelectedTraitMethod> {
        let trait_id = self.lang_trait(crate::LangItem::Display)?;
        let (_, method) = self.trait_method_ids_of(trait_id, "fmt")?;
        self.select_trait_method(trait_id, method, receiver, &[])
    }

    /// Record an `impl <Trait> for <PrimitiveOrBuiltinGeneric>` method in the
    /// side table.  `canonical_key` must come from
    /// [`Self::canonical_primitive_or_builtin_key_from_name`] so registration
    /// and dispatch agree.
    pub(in crate::check) fn record_primitive_trait_impl_method(
        &mut self,
        canonical_key: String,
        trait_id: crate::DefId,
        method_name: String,
        sig: FnSig,
    ) {
        let receiver = self
            .current_impl_target()
            .expect("registered impl has a receiver");
        let origin = Self::impl_self_key(&receiver)
            .and_then(|key| self.source_impl_declarations.get(&(key, Some(trait_id))))
            .and_then(|rows| {
                rows.iter().find(|row| {
                    row.head.target == receiver
                        && self.defs.module(row.declaration) == self.current_declaration_module()
                })
            })
            .map_or(super::super::types::SourceImplOrigin::Source, |row| {
                row.origin
            });
        // Numeric prelude impls provide operators and bound evidence. Publishing
        // their methods here would make user extensions like x.add(y) ambiguous.
        if origin == super::super::types::SourceImplOrigin::Prelude
            && receiver.is_numeric()
            && self.arithmetic_trait(trait_id)
        {
            return;
        }
        let methods = self
            .primitive_trait_impls
            .entry((canonical_key, trait_id))
            .or_default()
            .entry(method_name)
            .or_default();
        if !methods.iter().any(|entry| {
            entry.receiver == receiver
                && entry.origin == origin
                && entry
                    .signature
                    .impl_method
                    .as_ref()
                    .map(|method| method.declaration)
                    == sig.impl_method.as_ref().map(|method| method.declaration)
        }) {
            methods.push(super::super::types::PrimitiveTraitMethod {
                receiver,
                signature: sig,
                origin,
            });
        }
    }

    /// Whether a dot call in the current file may use this trait's methods on
    /// a tuple or array. Nobody declares those types, so any package can give
    /// them methods; a file sees the ones from its own package and from the
    /// traits it imports.
    pub(in crate::check) fn trait_in_reach(&self, trait_id: crate::DefId) -> bool {
        let (Some(site), Some(owner)) = (self.scope_site(), self.defs.module(trait_id)) else {
            return true;
        };
        self.declaration_is_visible_from(trait_id, site.file)
            && (self.defs.same_package(owner, site.file)
                || self.defs.is_standard_library(owner)
                || self.scopes.imports_trait(site.file, trait_id, owner))
    }

    /// Help for a method that a public trait outside this file's imports
    /// provides on a tuple or array, or on every type.
    pub(in crate::check) fn unimported_trait_methods(
        &mut self,
        receiver: &Ty,
        method: &str,
    ) -> Vec<String> {
        let canonical = Self::canonical_primitive_or_builtin_key(receiver)
            .filter(|_| receiver.is_structural_impl_receiver());
        let mut traits: Vec<_> = self
            .primitive_trait_impls
            .iter()
            .filter(|((head, _), methods)| {
                canonical.as_ref() == Some(head) && methods.contains_key(method)
            })
            .map(|((_, trait_id), _)| *trait_id)
            .chain(self.dispatch.blanket_traits(Symbol::intern(method)))
            .filter(|trait_id| {
                self.defs.visibility(*trait_id).is_pub() && !self.trait_in_reach(*trait_id)
            })
            .collect();
        traits.sort_unstable();
        traits.dedup();
        traits.retain(|trait_id| self.type_implements_trait(receiver, *trait_id));
        traits
            .into_iter()
            .map(|trait_id| {
                let path = self.defs.path(trait_id);
                let module = path.rsplit_once('.').map_or(path, |(module, _)| module);
                format!("`{path}` provides `{method}` for this type; import `{module}` to use it")
            })
            .collect()
    }

    /// Look up a method on the primitive/builtin-generic impl table.
    ///
    /// Select one applicable trait, retaining explicit prelude overrides.
    #[expect(
        clippy::type_complexity,
        reason = "returns the selected declaration and signature or ambiguous implementation owners"
    )]
    pub(in crate::check) fn select_primitive_trait_method(
        &mut self,
        receiver_ty: &Ty,
        method: &str,
        required_trait: Option<crate::DefId>,
    ) -> Result<Option<(crate::DefId, FnSig, Vec<Ty>)>, Vec<(crate::DefId, crate::DefId)>> {
        let Some(canonical) = Self::canonical_primitive_or_builtin_key(receiver_ty) else {
            return Ok(None);
        };
        let mut owners: Vec<_> = self
            .primitive_trait_impls
            .iter()
            .filter_map(|((head, owner), methods)| {
                (head == &canonical
                    && required_trait.is_none_or(|required| *owner == required)
                    && methods.contains_key(method))
                .then_some(*owner)
            })
            .filter(|owner| {
                required_trait.is_some()
                    || !receiver_ty.is_structural_impl_receiver()
                    || self.trait_in_reach(*owner)
            })
            .collect();
        owners.sort_unstable();
        let mut matches = Vec::new();
        let mut ambiguous = Vec::new();
        for owner in owners {
            match self.select_trait_method_by_name(receiver_ty, owner, method) {
                crate::check::dispatch_table::MethodSelection::Unique(
                    _,
                    declaration,
                    Some(impl_arguments),
                ) => {
                    let Some(entry) = self.primitive_trait_impls[&(canonical.clone(), owner)]
                        [method]
                        .iter()
                        .find(|entry| {
                            entry
                                .signature
                                .impl_method
                                .as_ref()
                                .is_some_and(|origin| origin.declaration == declaration)
                        })
                        .cloned()
                    else {
                        continue;
                    };
                    if let Some(sig) = self.instantiate_primitive_trait_method_sig(
                        entry.signature,
                        &entry.receiver,
                        owner,
                        receiver_ty,
                    ) {
                        ambiguous.push((owner, declaration));
                        matches.push((owner, sig, impl_arguments));
                    }
                }
                crate::check::dispatch_table::MethodSelection::AmbiguousExtensions(_)
                | crate::check::dispatch_table::MethodSelection::Hidden(_) => {
                    unreachable!("qualified trait selection")
                }
                crate::check::dispatch_table::MethodSelection::Ambiguous(candidates) => {
                    ambiguous.extend(candidates);
                }
                crate::check::dispatch_table::MethodSelection::Unique(_, _, None)
                | crate::check::dispatch_table::MethodSelection::Missing => {}
            }
        }
        self.prefer_visible_traits(&mut ambiguous);
        if ambiguous.len() > 1 {
            return Err(ambiguous);
        }
        matches.retain(|(owner, ..)| ambiguous.iter().any(|(kept, _)| kept == owner));
        Ok(matches.pop())
    }
}
