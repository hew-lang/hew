//! The ONE `(context, spelling) → declaration` resolution the checker owns.
//!
//! Source resolution, registry-backed stdlib signatures, peer assembly and
//! extern contracts all resolve through this single ladder, so a declaration
//! has exactly one identity no matter who asks or how its module was reached
//! (a file reached through `import pkg` and through `import pkg::aaa` must not
//! get two owners).
//!
//! The ladder is authority-ordered; every rung is DECLARATION-PROVEN (it names
//! a source file or a loaded module that actually declares the leaf) and the
//! whole ladder fails closed: an ambiguous spelling returns `None` and the
//! caller keeps the name as written rather than picking a winner.

#[allow(
    clippy::wildcard_imports,
    reason = "submodules mirror the legacy check namespace during the split"
)]
use super::*;

/// Which producer is asking, and the extra context only that producer holds.
///
/// The ladder itself is identical for every origin — the variant only supplies
/// the rung that needs producer-specific knowledge — which is the property that
/// makes one declaration mint one spelling everywhere.
#[derive(Clone, Copy)]
pub(super) enum NominalOrigin<'a> {
    /// A spelling written in Hew source and resolved in the declaring item's
    /// own lexical context: extern signatures and source type expressions.
    Lexical,
    /// A signature extracted by the module registry. Its owner segment is the
    /// loaded module's SHORT path (`stream.Sink`) rather than the complete
    /// source owner (`std.stream.Sink`), so the loaded module's canonical
    /// identity is supplied here and projected first.
    RegistrySignature { canonical_owner: &'a str },
}

impl Checker {
    /// The canonical owner-qualified declaration a nominal SPELLING denotes in
    /// this context, or `None` when no authority proves one (the caller keeps
    /// the spelling as written and the downstream exact compare fails closed).
    ///
    /// Authority order:
    /// 1. **Registry projection with a known owner** (registry origin only) —
    ///    the loaded module declares the leaf, so its short owner projects to
    ///    the complete source owner.
    /// 2. **Route normalization + the declaring FILE.** Signature resolution
    ///    has usually already qualified a module-local type with the CURRENT
    ///    module's owner, which is route-dependent under peer assembly. Strip
    ///    that qualifier back to the source leaf so the FILE rule decides:
    ///    every route then mints the declaring file's identity.
    /// 3. **The declaring file, then exactly one sibling file** of the
    ///    declaring module (`extern_nominal_file_owner`).
    /// 4. **The checker's canonical resolution** for imported/prelude
    ///    spellings (`canonical_nominal_name`), which refuses ambiguity.
    /// 5. **The module registry's declaration-proven projection**
    ///    (`canonical_method_receiver_identity`) — it refuses bare leaves and
    ///    ambiguous spellings, so it can never recover an owner from text.
    /// 6. **The import binding**, LAST: it recovers only what the proven
    ///    authorities above could not, and never pre-empts them.
    pub(super) fn resolve_nominal_declaration(
        &self,
        origin: NominalOrigin<'_>,
        name: &str,
    ) -> Option<String> {
        if let NominalOrigin::RegistrySignature { canonical_owner } = origin {
            if let Some(identity) = self
                .module_registry
                .canonical_registry_signature_type_identity(name, canonical_owner)
            {
                return Some(identity);
            }
        }
        // Route normalization: `pkg.Tok` (reached via `import pkg`) and
        // `pkg.aaa.Tok` (reached via `import pkg::aaa`) are one declaration in
        // `pkg/aaa.hew`. Strip the current module's own qualifier back to the
        // source leaf and let the FILE rule mint the owner, so the identity does
        // not depend on which route handed the file to the compiler.
        let module_local_leaf = self.current_module.as_deref().and_then(|module| {
            name.strip_prefix(module)
                .and_then(|rest| rest.strip_prefix('.'))
                .filter(|leaf| !leaf.contains('.') && !leaf.contains("::"))
        });
        if let Some(leaf) = module_local_leaf {
            if let Some(owner) = self.extern_nominal_file_owner(leaf) {
                return Some(owner);
            }
            return Some(name.to_string());
        }
        if !name.contains('.') {
            if let Some(owner) = self.extern_nominal_file_owner(name) {
                return Some(owner);
            }
            // A declaration in the root source file keeps its bare canonical
            // identity. `local_type_defs` is the lexical declaration set, not
            // a process-wide leaf registry, so this rung cannot select an
            // imported same-leaf type. Expression callers still apply value
            // binding precedence before consulting the nominal ladder.
            if self.current_module.is_none() && self.local_type_defs.contains(name) {
                return Some(name.to_string());
            }
        }
        if let Some(canonical) = self.canonical_nominal_name(name) {
            return Some(canonical);
        }
        // Registry-loaded stdlib signatures present nominal owners as the
        // loaded module's SHORT spelling (`stream.Sink`), while the same
        // declaration's source module registers the complete owner
        // (`std.stream.Sink`). The module registry is the declaration-proven
        // authority joining those two representations of one loaded
        // declaration.
        if let Some(identity) = self
            .module_registry
            .canonical_method_receiver_identity(name)
        {
            return Some(identity);
        }
        // Import-lexical fallback, LAST: it recovers only what the proven
        // canonical/registry authorities could not, never pre-empts them.
        if !name.contains('.') {
            if let Some(owner) = self.imported_binding_declaration(name) {
                return Some(owner);
            }
        }
        None
    }

    /// IMPORT-lexical declaration authority for a bare spelling: the identity
    /// an import statement actually BOUND under that spelling in this module.
    ///
    /// Two tables back one rung. `import_type_name_aliases` is the durable
    /// published record — keyed by the BOUND (possibly aliased) spelling and
    /// holding the owner-qualified SOURCE identity, so
    /// `import m::{ Tok as ForeignTok }` resolves `ForeignTok` to `m.Tok` and
    /// never to a reconstructed `m.ForeignTok`. It is consulted first because
    /// it outlives registration, and source type expressions resolve after
    /// registration has finished. `extern_nominal_imported_owner` is the
    /// registration-frame view of the same rung, used while the durable record
    /// is still being built.
    ///
    /// Declaration-proven, like every other rung: a published identity is
    /// authority only when it names a registered declaration, a known type, or
    /// a compiler-owned source lifecycle nominal. Anything else falls through
    /// and the ladder keeps failing closed.
    fn imported_binding_declaration(&self, name: &str) -> Option<String> {
        if let Some(identity) = self.import_type_name_aliases.get(&(
            self.current_module.clone(),
            self.current_module_idx,
            name.to_string(),
        )) {
            if self.is_registered_nominal_path(identity)
                || self.known_types.contains(identity)
                || crate::lookup_source_owned_lifecycle_type(identity).is_some()
            {
                return Some(identity.clone());
            }
        }
        self.extern_nominal_imported_owner(name)
    }

    /// Resolve EVERY nominal in a registry-extracted signature through the
    /// shared ladder.
    ///
    /// Extracted ABI signatures spell their owners with the loaded module's
    /// final path segment (`regex.Pattern`) while the same declaration's source
    /// module registers the complete owner (`std.text.regex.Pattern`). Applying
    /// the projection only at the call sites that remembered to ask left the two
    /// spellings alive side by side; this is the one entry point, applied
    /// uniformly at registration. `binders` are the signature's own type
    /// parameters: a bare `A` there is the binder, never a same-spelled type
    /// another module declares.
    pub(super) fn canonicalize_registry_signature(
        &self,
        ty: &crate::stdlib_loader::RegistryTy,
        canonical_owner: &str,
        binders: &[crate::ParamHead],
    ) -> crate::ty::Ty {
        use crate::stdlib_loader::RegistryTy;
        match ty {
            RegistryTy::Ty(ty) => ty.clone(),
            RegistryTy::Builtin { builtin, args } => crate::ty::Ty::named_head(
                crate::TypeHead::Builtin(*builtin),
                args.iter()
                    .map(|child| {
                        self.canonicalize_registry_signature(child, canonical_owner, binders)
                    })
                    .collect(),
            ),
            RegistryTy::Named { path, args } => {
                let args: Vec<_> = args
                    .iter()
                    .map(|child| {
                        self.canonicalize_registry_signature(child, canonical_owner, binders)
                    })
                    .collect();
                let spelling = path.as_str();
                if args.is_empty() {
                    if let Some(parameter) = binders
                        .iter()
                        .find(|binder| binder.spelling.as_str() == spelling)
                    {
                        return crate::ty::Ty::param(*parameter);
                    }
                }
                self.registry_named_ty(canonical_owner, spelling, args)
            }
            RegistryTy::Tuple(elems) => crate::ty::Ty::Tuple(
                elems
                    .iter()
                    .map(|child| {
                        self.canonicalize_registry_signature(child, canonical_owner, binders)
                    })
                    .collect(),
            ),
            RegistryTy::Array { element, size } => crate::ty::Ty::Array(
                Box::new(self.canonicalize_registry_signature(element, canonical_owner, binders)),
                *size,
            ),
            RegistryTy::ActorFn { msg, ret } => crate::ty::Ty::actor_fn(
                self.canonicalize_registry_signature(msg, canonical_owner, binders),
                self.canonicalize_registry_signature(ret, canonical_owner, binders),
            ),
            RegistryTy::Function {
                capabilities,
                params,
                ret,
            } => crate::ty::Ty::Function {
                capabilities: *capabilities,
                params: params
                    .iter()
                    .map(|parameter| {
                        parameter.map(|child| {
                            self.canonicalize_registry_signature(child, canonical_owner, binders)
                        })
                    })
                    .collect(),
                ret: Box::new(self.canonicalize_registry_signature(ret, canonical_owner, binders)),
            },
            RegistryTy::Pointer {
                is_mutable,
                pointee,
            } => crate::ty::Ty::Pointer {
                is_mutable: *is_mutable,
                pointee: Box::new(self.canonicalize_registry_signature(
                    pointee,
                    canonical_owner,
                    binders,
                )),
            },
            RegistryTy::Borrow { pointee } => crate::ty::Ty::Borrow {
                pointee: Box::new(self.canonicalize_registry_signature(
                    pointee,
                    canonical_owner,
                    binders,
                )),
            },
        }
    }

    fn registry_named_ty(&self, canonical_owner: &str, spelling: &str, args: Vec<Ty>) -> Ty {
        let name = self
            .resolve_nominal_declaration(
                NominalOrigin::RegistrySignature { canonical_owner },
                spelling,
            )
            .unwrap_or_else(|| spelling.to_owned());
        if let Some(kind) = self
            .resolved_builtin_type(&name)
            .filter(|kind| kind.is_encoding_value())
        {
            return crate::ty::Ty::named_head(crate::TypeHead::Builtin(kind), args);
        }
        if let Some(resolved) =
            self.resolve_registry_named_via_scope(canonical_owner, spelling, &name, &args)
        {
            return resolved;
        }
        if let Some(primitive) = Ty::from_name(&name).filter(|_| args.is_empty()) {
            return primitive;
        }
        // A registry signature arrives as a spelling and may name a
        // source declaration with no lexical binding in the importer.
        // Project that spelling once at the registry boundary.
        let canonical = self.canonical_nominal_name(&name);
        let path = canonical.as_deref().unwrap_or(&name);
        let head = self
            .lookup_declaration(path)
            .map(|id| self.head_of_declaration(crate::NominalId::of_declaration(id)))
            .or_else(|| crate::lookup_builtin_type(path).map(crate::TypeHead::Builtin));
        head.map_or(Ty::Error, |head| Ty::named_head(head, args))
    }

    fn resolve_registry_named_via_scope(
        &self,
        canonical_owner: &str,
        spelling: &str,
        resolved_name: &str,
        args: &[crate::ty::Ty],
    ) -> Option<crate::ty::Ty> {
        let resolution_to_ty = |resolution: super::scope::Resolution| match resolution {
            super::scope::Resolution::Def(id) => Some(crate::ty::Ty::named_head(
                self.head_of_declaration(crate::NominalId::from_minted_declaration(id)),
                args.to_vec(),
            )),
            _ => None,
        };
        if let Some(owner_module) = self.defs.module_for_path(canonical_owner) {
            let short_owner = crate::short_name(canonical_owner);
            let local_spelling = spelling
                .strip_prefix(canonical_owner)
                .and_then(|rest| rest.strip_prefix('.'))
                .or_else(|| {
                    spelling
                        .strip_prefix(short_owner)
                        .and_then(|rest| rest.strip_prefix('.'))
                })
                .unwrap_or(spelling);
            let segments: Vec<&str> = local_spelling.split('.').collect();
            if let Some(ty) = self
                .scopes
                .lookup_type_path(owner_module, &segments)
                .and_then(resolution_to_ty)
            {
                return Some(ty);
            }
        }
        let (target_owner, leaf) = resolved_name.rsplit_once('.')?;
        let target_module = self.defs.module_for_path(target_owner)?;
        self.scopes
            .lookup_type_path(target_module, &[leaf])
            .and_then(resolution_to_ty)
    }

    /// The canonical identity of an extern signature's nominal type, resolved
    /// AT REGISTRATION in the declaring item's own lexical context. Thin
    /// wrapper over the shared ladder: extern contracts are
    /// the lexical producer.
    pub(super) fn extern_signature_nominal_owner(&self, name: &str) -> Option<String> {
        self.resolve_nominal_declaration(NominalOrigin::Lexical, name)
    }
}

impl Checker {
    /// The head a declared nominal names in this run.
    pub(super) fn head_of_declaration(&self, nominal: crate::NominalId) -> crate::TypeHead {
        if let Some(known) = crate::KnownDecl::of(nominal) {
            return known.head();
        }
        crate::TypeHead::of_declaration(&self.defs, nominal)
    }
}

impl Checker {
    /// The file the checker is currently reading, for the spelling boundary.
    pub(super) fn scope_site(&self) -> Option<super::scope::ScopeSite> {
        let file = self.current_declaration_module()?;
        Some(super::scope::ScopeSite {
            file,
            span_file: self.current_module_idx,
            publish: true,
        })
    }

    /// Publish the exact lexical binding at a declaration or use site.
    pub(super) fn record_local_resolution(
        &mut self,
        name: hew_parser::ast::Ident,
        span: &hew_parser::ast::Span,
    ) {
        let Some(binding) = self.env.lookup_ref(name) else {
            return;
        };
        let Some(site) = self.scope_site() else {
            return;
        };
        let id = binding.id;
        let ty = binding.ty.clone();
        if site.publish {
            self.binding_types
                .entry(id)
                .or_insert_with(|| (ty, self.current_module.clone()));
        }
        self.scopes
            .record_resolution(site, span, super::scope::Resolution::Local(id));
    }

    /// Record the callee of a call: the enclosing actor's method when the bare
    /// name denotes one, and otherwise the written path's items.
    pub(super) fn record_callee_path_resolution(
        &mut self,
        expr: &hew_parser::ast::Expr,
        span: &hew_parser::ast::Span,
    ) {
        if let hew_parser::ast::Expr::Ident(name) = expr {
            if let (Some(helper), Some(site)) = (self.innermost_callee(*name).0, self.scope_site())
            {
                let resolution = super::scope::Resolution::Def(helper);
                let token = span.start..span.start.saturating_add(name.name.as_str().len());
                self.scopes.record_resolution(site, span, resolution);
                self.scopes.record_resolution(site, &token, resolution);
                return;
            }
        }
        self.record_value_path_resolution(expr, span);
    }

    /// Record the item prefix of a written value path. `Scope` stops at the
    /// first value member, which the field or call checker publishes after it
    /// selects that member from the receiver's type.
    pub(super) fn record_value_path_resolution(
        &mut self,
        expr: &hew_parser::ast::Expr,
        span: &hew_parser::ast::Span,
    ) {
        let Some(site) = self.scope_site() else {
            return;
        };
        if let Some(path) = value_path(expr, span) {
            let _ =
                self.scopes
                    .resolve_prefix(&self.env, site, super::scope::Namespace::Value, &path);
            if let Some((_, written)) = path.first() {
                let key = super::types::SpanKey::in_module(written, self.current_module_idx);
                if let Some(super::scope::Resolution::Local(binding)) =
                    self.scopes.resolutions().get(&key)
                {
                    if let Some((owner, index)) = self.actor_field_binding_ids.get(binding) {
                        self.scopes.record_resolution(
                            site,
                            written,
                            super::scope::Resolution::Field(*owner, *index),
                        );
                    }
                }
            }
            // An identifier expression's span can include the whitespace up
            // to the next token. Retain that expression key for compiler
            // consumers and publish the written token for editor consumers.
            if let Some((name, written)) = path.first() {
                let exact_end = written.start.saturating_add(name.name.as_str().len());
                if exact_end < written.end {
                    let key = super::types::SpanKey::in_module(written, self.current_module_idx);
                    if let Some(resolution) = self.scopes.resolutions().get(&key).copied() {
                        self.scopes.record_resolution(
                            site,
                            &(written.start..exact_end),
                            resolution,
                        );
                    }
                }
            }
        }
    }

    /// Publish a record field chosen from the receiver's resolved nominal.
    /// The field index is declaration order, not hash-map iteration order.
    pub(super) fn record_field_resolution(
        &mut self,
        object: &hew_parser::ast::Spanned<hew_parser::ast::Expr>,
        field: &hew_parser::ast::Spanned<hew_parser::ast::Ident>,
    ) {
        let key = super::types::SpanKey::in_module(&object.1, self.current_module_idx);
        let Some(receiver) = self.expr_types.get(&key) else {
            return;
        };
        let receiver = self.subst.resolve(receiver);
        let Some(nominal) = receiver.head().and_then(crate::TypeHead::nominal) else {
            return;
        };
        let name = field.0.name.as_str();
        let index = self
            .interceptor_view_field(&receiver, name)
            .map(|(index, _)| index)
            .or_else(|| {
                self.type_defs.get(&nominal).and_then(|definition| {
                    definition
                        .field_order
                        .iter()
                        .position(|field| field == name)
                })
            });
        let Some(index) = index else {
            return;
        };
        let Some(site) = self.scope_site() else {
            return;
        };
        self.scopes.record_resolution(
            site,
            &field.1,
            super::scope::Resolution::Field(
                nominal,
                u32::try_from(index).expect("more than u32::MAX record fields"),
            ),
        );
    }

    /// The checker has already selected `self.field` as actor state. Publish
    /// that member at both the whole projection used by HIR and its written
    /// field token used by source navigation.
    pub(super) fn record_actor_state_projection_resolution(
        &mut self,
        span: &hew_parser::ast::Span,
        field: &hew_parser::ast::Spanned<hew_parser::ast::Ident>,
    ) {
        let key = super::types::SpanKey::in_module(span, self.current_module_idx);
        if !self.actor_self_state_fields.contains(&key) {
            return;
        }
        let Some(crate::Ty::Named { head, .. }) = self.current_actor_type.as_ref() else {
            return;
        };
        let Some(owner) = head.nominal() else {
            return;
        };
        let Some(index) = self
            .current_actor_fields
            .iter()
            .position(|member| member.name == field.0.name.as_str())
        else {
            return;
        };
        let Some(site) = self.scope_site() else {
            return;
        };
        let resolution = super::scope::Resolution::Field(
            owner,
            u32::try_from(index).expect("more than u32::MAX actor fields"),
        );
        self.scopes.record_resolution(site, span, resolution);
        self.scopes.record_resolution(site, &field.1, resolution);
        let token_end = field.1.start + field.0.name.as_str().len();
        if token_end < field.1.end {
            self.scopes
                .record_resolution(site, &(field.1.start..token_end), resolution);
        }
    }

    /// Check every explicitly named field after selecting the record declaration.
    pub(super) fn check_record_init_field_visibility(
        &mut self,
        fields: &[(
            hew_parser::ast::Ident,
            hew_parser::ast::Spanned<hew_parser::ast::Expr>,
        )],
        labels: &[hew_parser::ast::FieldLabel],
        ty: &crate::Ty,
    ) {
        let crate::Ty::Named { head, .. } = self.subst.resolve(ty) else {
            return;
        };
        for (index, (field, expr)) in fields.iter().enumerate() {
            let span = labels.get(index).map_or(&expr.1, |label| &label.span);
            self.check_record_field_visible(head, field.name.as_str(), span);
        }
    }

    /// Publish labels after the record constructor has selected its nominal.
    pub(super) fn record_struct_init_field_resolutions(
        &mut self,
        fields: &[(
            hew_parser::ast::Ident,
            hew_parser::ast::Spanned<hew_parser::ast::Expr>,
        )],
        labels: &[hew_parser::ast::FieldLabel],
        ty: &crate::Ty,
    ) {
        let crate::Ty::Named { head, .. } = self.subst.resolve(ty) else {
            return;
        };
        let Some(nominal) = head.declaration(&self.defs) else {
            return;
        };
        let Some(definition) = self.type_defs.get(&nominal) else {
            return;
        };
        let Some(site) = self.scope_site() else {
            return;
        };
        for ((field, _), label) in fields.iter().zip(labels) {
            if let Some(index) = definition
                .field_order
                .iter()
                .position(|name| name == field.name.as_str())
            {
                let index = u32::try_from(index).expect("more than u32::MAX record fields");
                if label.shorthand {
                    self.scopes
                        .record_shorthand_label(site, &label.span, (nominal, index));
                } else {
                    self.scopes.record_resolution(
                        site,
                        &label.span,
                        super::scope::Resolution::Field(nominal, index),
                    );
                }
            }
        }
    }

    /// Publish the labels of a record pattern (`Point { x, y: py }`), as the
    /// labels of a record initializer are. A shorthand label is also the
    /// binding it introduces.
    pub(super) fn record_pattern_field_resolutions(
        &mut self,
        fields: &[hew_parser::ast::PatternField],
        head: crate::TypeHead,
    ) {
        let (Some(nominal), Some(site)) = (head.declaration(&self.defs), self.scope_site()) else {
            return;
        };
        let Some(definition) = self.type_defs.get(&nominal) else {
            return;
        };
        // A position is not written, so it has no token to resolve.
        if definition.has_unnamed_fields() {
            return;
        }
        for field in fields {
            let Some(index) = definition
                .field_order
                .iter()
                .position(|name| name == field.name.name.as_str())
            else {
                continue;
            };
            let index = u32::try_from(index).expect("more than u32::MAX record fields");
            if field.pattern.is_none() {
                self.scopes
                    .record_shorthand_label(site, &field.name_span, (nominal, index));
            } else {
                self.scopes.record_resolution(
                    site,
                    &field.name_span,
                    super::scope::Resolution::Field(nominal, index),
                );
            }
        }
    }

    /// Publish the declaration the completed call checker selected for its
    /// written callee segment. Runtime and indirect calls have no source
    /// declaration to publish here.
    pub(super) fn record_call_resolution(
        &mut self,
        call_span: &hew_parser::ast::Span,
        callee_span: &hew_parser::ast::Span,
        args: &[hew_parser::ast::CallArg],
        method_like: bool,
    ) {
        let key = super::types::SpanKey::in_module(call_span, self.current_module_idx);
        let target = self
            .method_call_rewrites
            .get(&key)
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
            .or_else(|| self.direct_call_targets.get(&key))
            .or_else(|| {
                self.dyn_trait_method_calls
                    .get(&key)
                    .map(|call| &call.target)
            });
        let Some(target) = target else {
            // A handler call crosses a mailbox, so it has a dispatch rather
            // than a call target.
            let Some(handler) = self
                .actor_method_dispatch
                .get(&key)
                .map(super::types::ActorMethodKind::method)
            else {
                return;
            };
            self.publish_call_member(callee_span, args, super::scope::Resolution::Member(handler));
            return;
        };
        let resolution = match target {
            CallTarget::User(id)
            | CallTarget::RecordConstructor(id)
            | CallTarget::Extern {
                declaration: id, ..
            }
            | CallTarget::DeclaredRuntime {
                declaration: id, ..
            } => {
                if method_like {
                    super::scope::Resolution::Member(*id)
                } else {
                    super::scope::Resolution::Def(*id)
                }
            }
            CallTarget::ImplMethod(id)
            | CallTarget::DynamicVtable { method: id, .. }
            | CallTarget::StaticTraitMethod { method: id, .. } => {
                super::scope::Resolution::Member(*id)
            }
            _ => return,
        };
        self.publish_call_member(callee_span, args, resolution);
    }

    /// Publish a callee's written segment, and the parameter each argument
    /// label names.
    fn publish_call_member(
        &mut self,
        callee_span: &hew_parser::ast::Span,
        args: &[hew_parser::ast::CallArg],
        resolution: super::scope::Resolution,
    ) {
        let Some(site) = self.scope_site() else {
            return;
        };
        self.scopes.record_resolution(site, callee_span, resolution);
        let (super::scope::Resolution::Def(callee) | super::scope::Resolution::Member(callee)) =
            resolution
        else {
            return;
        };
        let Some(names) = self
            .fn_sigs
            .get(&self.defs.callable(callee))
            .map(|sig| &sig.param_names)
        else {
            return;
        };
        let labels: Vec<_> = args
            .iter()
            .filter_map(hew_parser::ast::CallArg::label)
            .filter_map(|(label, span)| {
                let slot = Self::named_parameter_slot(names, label.name.as_str())?;
                Some((span.clone(), names[slot].clone()))
            })
            .collect();
        for (span, name) in labels {
            self.argument_labels.insert(
                super::types::SpanKey::in_module(&span, self.current_module_idx),
                (callee, name),
            );
        }
    }

    /// The program's entry function: the `main` its root module declares.
    pub(super) fn entry_function(&self) -> Option<crate::DefId> {
        let root = self.defs.root_module()?;
        match self.scopes.item(
            self.scopes.namespace_of(root),
            Ident::from_symbol(hew_parser::ast::sym::MAIN),
        )? {
            super::scope::Binding::Fn(id) => Some(id),
            _ => None,
        }
    }

    /// The trait or predicate a written bound path names, resolved through
    /// `Scope`.
    pub(super) fn resolve_trait_path(
        &mut self,
        path: &hew_parser::ast::Path,
    ) -> Option<crate::DefId> {
        let site = self.scope_site()?;
        match self.scopes.resolve(
            &self.env,
            site,
            super::scope::Namespace::Type,
            &path.segments,
        ) {
            Ok(super::scope::Resolution::Def(id))
                if self.defs.kind(id) == crate::DeclarationKind::Trait =>
            {
                if let Some((_, span)) = path.segments.last() {
                    self.scopes
                        .record_resolution(site, span, super::scope::Resolution::Def(id));
                }
                Some(id)
            }
            _ => None,
        }
    }

    /// The declaration impl registration minted for one impl method, by its
    /// source occurrence.
    pub(super) fn impl_method_declaration(
        &self,
        method: &hew_parser::ast::FnDecl,
    ) -> Option<crate::DefId> {
        self.defs
            .declaration(crate::DeclarationOccurrence::new_with_synthetic_ordinal(
                self.current_declaration_module(),
                &method.fn_span,
                self.current_item_ordinal,
                crate::DeclarationKind::ImplMethod,
                0,
            ))
    }

    /// What a written type path names, resolved through `Scope`.
    pub(super) fn resolve_type_path(
        &mut self,
        path: &hew_parser::ast::Path,
    ) -> Option<super::scope::Resolution> {
        let site = self.scope_site()?;
        self.scopes
            .resolve(
                &self.env,
                site,
                super::scope::Namespace::Type,
                &path.segments,
            )
            .ok()
    }

    /// The type a `Scope` resolution of a written type path denotes, or
    /// `None` when the path names no type.
    pub(super) fn named_ty_from_resolution(
        &mut self,
        resolution: Option<super::scope::Resolution>,
        path: &hew_parser::ast::Path,
        args: &[crate::Ty],
        span: &hew_parser::ast::Span,
    ) -> Option<crate::Ty> {
        use super::scope::Resolution;
        let head = match resolution? {
            Resolution::Param(id) => {
                crate::TypeHead::param(crate::ParamHead::new(id, path.segments.last()?.0.name))
            }
            Resolution::Builtin(builtin) => {
                use crate::BuiltinType::{HashMap, HashSet, Option, Result, Vec};
                if matches!(builtin, Option | Result | Vec | HashMap | HashSet)
                    && args.len() != builtin.arity()
                {
                    self.report_type_argument_count(path, builtin.arity(), args.len(), span);
                    return Some(crate::Ty::Error);
                }
                crate::TypeHead::Builtin(builtin)
            }
            Resolution::Nominal(id) => {
                // A bare name reaches a declaration of its own module or one
                // an import admitted; only a module-qualified path can name
                // another module's private declaration.
                if path.segments.len() > 1
                    && !self.check_declaration_visible(id.declaration(), span)
                {
                    return Some(crate::Ty::Error);
                }
                if let Some(alias) = self.type_aliases.get(&id.declaration()) {
                    if args.len() != alias.type_params.len() {
                        let expected = alias.type_params.len();
                        self.report_error(
                            super::TypeErrorKind::ArityMismatch,
                            span,
                            crate::error::type_argument_count_message(
                                &format!("type alias `{path}`"),
                                expected,
                                args.len(),
                            ),
                        );
                        return Some(crate::Ty::Error);
                    }
                }
                // `ActorError` defaults its omitted trailing parameters, and
                // the bare name of a type the compiler supplies, such as
                // `StartError`, takes them from the value.
                let known = crate::KnownDecl::of(id);
                if !args.is_empty() || known.is_none() {
                    let defaults_trailing = known == Some(crate::KnownDecl::ActorError);
                    if let Some(expected) = self
                        .type_defs
                        .get(&id)
                        .map(|definition| definition.type_params.len())
                        .filter(|expected| {
                            *expected != args.len()
                                && !(defaults_trailing && args.len() < *expected)
                        })
                    {
                        self.report_type_argument_count(path, expected, args.len(), span);
                        return Some(crate::Ty::Error);
                    }
                }
                self.head_of_declaration(id)
            }
            // A trait written in type position names the trait's declaration.
            Resolution::Def(id) if self.defs.kind(id) == crate::DeclarationKind::Trait => {
                if path.segments.len() > 1 && !self.check_declaration_visible(id, span) {
                    return Some(crate::Ty::Error);
                }
                crate::TypeHead::Nominal(crate::NominalHead::new(
                    crate::NominalId::from_minted_declaration(id),
                    self.defs.path(id),
                ))
            }
            _ => return None,
        };
        Some(match head {
            crate::TypeHead::Builtin(crate::BuiltinType::CancellationToken) if args.is_empty() => {
                crate::Ty::CancellationToken
            }
            head => crate::Ty::named_head(head, args.to_vec()),
        })
    }

    fn report_type_argument_count(
        &mut self,
        path: &hew_parser::ast::Path,
        expected: usize,
        found: usize,
        span: &hew_parser::ast::Span,
    ) {
        let placeholders = ["T", "U", "V", "W"];
        let help = (found == 0 && (1..=placeholders.len()).contains(&expected)).then(|| {
            let parameters = placeholders[..expected].join(", ");
            if let Some((_, implemented)) = self
                .impl_target
                .as_ref()
                .filter(|(target, _)| target == span)
            {
                format!(
                    "declare its type parameters on the `impl`, as in `impl<{parameters}> {implemented}{path}<{parameters}>`"
                )
            } else if path.to_string() == "HashMap" {
                "write the types it holds, as in `HashMap<string, i64>`".to_string()
            } else if expected == 1 {
                format!("write the type it holds, as in `{path}<i64>`")
            } else {
                format!("write `{path}<{parameters}>` with a type for each")
            }
        });
        self.report_error_with_suggestions(
            super::TypeErrorKind::ArityMismatch,
            span,
            crate::error::type_argument_count_message(&format!("type `{path}`"), expected, found),
            help.into_iter().collect(),
        );
    }

    /// Check a field after resolving its nominal receiver, including imported
    /// aliases and inferred generic instances.
    pub(super) fn check_record_field_visible(
        &mut self,
        head: crate::TypeHead,
        field: &str,
        span: &hew_parser::ast::Span,
    ) -> bool {
        let Some(nominal) = head.nominal() else {
            return true;
        };
        let accessor = self
            .scope_site()
            .map(|site| self.scopes.namespace_of(site.file));
        let Some(declared_at) = self
            .defs
            .inaccessible_record_field(nominal, field, accessor)
        else {
            return true;
        };
        let declaration = nominal.declaration();
        let file = self.defs.module(declaration);
        let owner = file.map_or("(root)", |id| {
            self.defs.module_path(self.scopes.namespace_of(id))
        });
        let decl_file = self.declaring_file(file, owner);
        self.errors.push(super::TypeError::private_access_at(
            span.clone(),
            &format!("{}.{}", self.defs.name(declaration), field),
            owner,
            self.current_module.as_deref().unwrap_or("(root)"),
            declared_at.clone(),
            decl_file,
            self.current_module.clone(),
        ));
        false
    }

    /// Where a declaration of `owner` is written, for a note that points at
    /// it: a directory module's declaration may be in any of its files.
    fn declaring_file<'a>(&'a self, file: Option<crate::ModuleId>, owner: &'a str) -> &'a str {
        file.filter(|id| self.scopes.namespace_of(*id) != *id)
            .and_then(|id| self.defs.module_source(id))
            .and_then(std::path::Path::to_str)
            .unwrap_or(owner)
    }

    /// Route the note to the declaring file and reserve advice to edit a
    /// private item for declarations in the user's own package.
    pub(super) fn complete_visibility_error(
        &self,
        error: &mut crate::TypeError,
        declaration: crate::DefId,
    ) {
        let Some(file) = self.defs.module(declaration) else {
            return;
        };
        let namespace = self.scopes.namespace_of(file);
        let owner = self.defs.module_path(namespace);
        if let Some(note) = error.notes.first_mut() {
            note.2 = Some(self.declaring_file(Some(file), owner).to_owned());
        }
        if matches!(error.kind, TypeErrorKind::VisibilityViolationPrivate { .. })
            && self
                .defs
                .root_module()
                .is_some_and(|root| !self.defs.same_package(root, namespace))
        {
            let kind = match scope::Binding::of_item(&self.defs, declaration) {
                Some(scope::Binding::Fn(_)) => "function",
                Some(scope::Binding::Const(_)) => "constant",
                _ => return,
            };
            error.suggestions = vec![format!("use a public {kind} from `{owner}`")];
        }
    }

    /// Whether a source file may name this declaration.
    pub(super) fn declaration_is_visible_from(
        &self,
        declaration: crate::DefId,
        file: crate::ModuleId,
    ) -> bool {
        use hew_parser::ast::Visibility;
        let Some(owner) = self.defs.module(declaration) else {
            return true;
        };
        let owner = self.scopes.namespace_of(owner);
        let here = self.scopes.namespace_of(file);
        match self.defs.visibility(declaration) {
            Visibility::Pub => true,
            Visibility::Private => owner == here,
            Visibility::Package => owner == here || self.defs.same_package(owner, here),
        }
    }

    pub(super) fn check_declaration_visible(
        &mut self,
        declaration: crate::DefId,
        span: &hew_parser::ast::Span,
    ) -> bool {
        let Some(site) = self.scope_site() else {
            return true;
        };
        let visible = self.declaration_is_visible_from(declaration, site.file);
        if !visible && self.reported_type_visibility_violations.insert(declaration) {
            self.report_not_visible(declaration, span, self.current_module.clone().as_deref());
        }
        visible
    }

    /// Refuse the selection of `declaration` by an import of `file`, which is
    /// not always the file being checked: a module's imports are bound while
    /// its importer is.
    pub(super) fn refuse_private_import(
        &mut self,
        file: crate::ModuleId,
        declaration: crate::DefId,
        bound: hew_parser::ast::Ident,
        span: &hew_parser::ast::Span,
    ) {
        let importer = self.diagnostic_source(file);
        self.report_not_visible(declaration, span, importer.as_deref());
        self.refused_import_names
            .insert((importer, bound.name.to_string()));
    }

    /// The `source_module` of an error in `file`: `None` for the root.
    pub(super) fn diagnostic_source(&self, file: crate::ModuleId) -> Option<String> {
        (self.defs.root_module() != Some(file)).then(|| {
            let namespace = self.defs.module_path(self.scopes.namespace_of(file));
            self.declaring_file(Some(file), namespace).to_owned()
        })
    }

    /// Report a use of `declaration` in `user` (the root file when `None`),
    /// which may not name it.
    pub(super) fn report_not_visible(
        &mut self,
        declaration: crate::DefId,
        span: &hew_parser::ast::Span,
        user: Option<&str>,
    ) {
        let Some(owner) = self.defs.module(declaration) else {
            return;
        };
        let declaration_span = self.defs.site(declaration).map_or_else(
            || span.clone(),
            crate::def_table::DeclarationOccurrence::span,
        );
        let mut error = super::TypeError::visibility_violation(
            self.defs.visibility(declaration),
            span.clone(),
            self.defs.name(declaration).as_str(),
            self.defs.module_path(self.scopes.namespace_of(owner)),
            user.unwrap_or("(root)"),
            declaration_span,
            user.map(str::to_owned),
        );
        self.complete_visibility_error(&mut error, declaration);
        self.errors.push(error);
    }

    /// Report a written type path `Scope` resolves to no type, and the
    /// placeholder type the checker continues with.
    pub(super) fn report_unresolved_named_type(
        &mut self,
        path: &hew_parser::ast::Path,
        args: Vec<crate::Ty>,
        span: &hew_parser::ast::Span,
    ) -> crate::Ty {
        let name = path.to_string();
        if let Some(replacement) = self.retired_machine_event_path(path) {
            let key = super::types::SpanKey::in_module(span, self.current_module_idx);
            if self
                .reported_undefined_named_types
                .insert((name.clone(), key))
            {
                self.report_error_with_suggestions(
                    super::TypeErrorKind::UndefinedType,
                    span,
                    format!("machine event type `{name}` is now `{replacement}`"),
                    vec![format!("replace `{name}` with `{replacement}`")],
                );
            }
            return crate::Ty::Error;
        }
        let site = self.scope_site();
        let head = path.segments.first().map(|(head, _)| head.name);
        if let (Some(site), Some(head), 1) = (site, head, path.segments.len()) {
            let candidates = self.scopes.ambiguous_import(site.file, head).to_vec();
            if candidates.len() > 1 {
                let mut owners: Vec<String> = candidates
                    .iter()
                    .filter_map(|binding| self.binding_path(*binding))
                    .collect();
                owners.sort();
                self.report_error_with_suggestions(
                    super::TypeErrorKind::AmbiguousType,
                    span,
                    format!(
                        "ambiguous type `{name}`: published bare by {} imported modules",
                        candidates.len()
                    ),
                    owners
                        .iter()
                        .map(|owner| format!("qualify the reference, e.g. `{owner}`"))
                        .collect(),
                );
                return crate::Ty::Error;
            }
        }
        // A catalog builtin answers to its qualified spelling with no import
        // (`channel.Sender`, `stream.Sink`) when no declaration in scope
        // claims the path.
        if path.segments.len() > 1 {
            if let Some(builtin) = crate::lookup_builtin_type(&name) {
                return crate::Ty::named_head(crate::TypeHead::Builtin(builtin), args);
            }
        }
        let exporters: Vec<String> = match (site, head) {
            (Some(site), Some(head)) => self
                .scopes
                .modules_exporting(site.file, head)
                .into_iter()
                .map(|module| self.defs.module_path(module).to_string())
                .collect(),
            _ => Vec::new(),
        };
        let leaf = path.segments.last().map(|(leaf, _)| leaf.name);
        let lifecycle =
            leaf.and_then(|leaf| crate::lookup_source_owned_lifecycle_type(leaf.as_str()));
        let key = super::types::SpanKey::in_module(span, self.current_module_idx);
        if !self
            .reported_undefined_named_types
            .insert((name.clone(), key))
        {
            return crate::Ty::Error;
        }
        self.report_unknown_type(&name, span, lifecycle, path.segments.len() > 1, &exporters);
        crate::Ty::Error
    }

    /// Report an unknown type, with the import that would bring it in scope
    /// when one is known.
    fn report_unknown_type(
        &mut self,
        name: &str,
        span: &hew_parser::ast::Span,
        lifecycle: Option<crate::BuiltinType>,
        qualified: bool,
        exporters: &[String],
    ) {
        if lifecycle.is_some() && qualified {
            self.report_error_with_suggestions(
                super::TypeErrorKind::UndefinedType,
                span,
                format!("unknown type `{name}`"),
                vec![format!("import the owning module before using `{name}`")],
            );
            return;
        }
        if let Some(lifecycle) = lifecycle {
            let module = if matches!(
                lifecycle,
                crate::BuiltinType::CrashNotification | crate::BuiltinType::CrashKind
            ) {
                "failure"
            } else {
                "link_monitor"
            };
            self.report_error_with_suggestions(
                super::TypeErrorKind::UndefinedType,
                span,
                format!("unknown type `{name}`"),
                vec![format!(
                    "import the lifecycle type explicitly, e.g. `import std.{module}.{{ {name} }}`"
                )],
            );
            return;
        }
        if exporters.is_empty() {
            if matches!(name, "WaitSend" | "DropNewestSend") {
                self.report_error_with_suggestions(
                    super::TypeErrorKind::SenderAdmission,
                    span,
                    format!("sender policy type `{name}` has been removed"),
                    vec!["omit `on_full` for declared admission (`DeclaredSend` in explicit types), \
                          or use `RejectSend` to tighten admission"
                        .into()],
                );
                return;
            }
            let help = foreign_type_name_hint(name).map(str::to_string);
            let similar = if help.is_some() {
                Vec::new()
            } else {
                self.similar_types(name)
            };
            self.report_error_with_spelling_suggestions(
                super::TypeErrorKind::UndefinedType,
                span,
                None,
                format!("unknown type `{name}`"),
                similar,
                help.into_iter().collect(),
            );
            return;
        }
        let mut suggestions = Vec::new();
        for owner in exporters {
            suggestions.push(format!("qualify the reference, e.g. `{owner}.{name}`"));
            suggestions.push(format!(
                "or opt in to the bare name: `import {owner}.{{ {name} }}`"
            ));
        }
        let detail = if exporters.len() == 1 {
            format!("module `{}`", exporters[0])
        } else {
            format!("modules {}", exporters.join(", "))
        };
        self.report_error_with_suggestions(
            super::TypeErrorKind::UndefinedType,
            span,
            format!(
                "type `{name}` is not in scope; it is exported by {detail} \
                 but a plain `import` does not publish it unqualified"
            ),
            suggestions,
        );
    }

    /// The declaration path a binding names, for diagnostics.
    pub(super) fn binding_path(&self, binding: super::scope::Binding) -> Option<String> {
        use super::scope::Binding;
        match binding {
            Binding::Type(id) | Binding::Actor(id) => {
                Some(self.defs.path(id.declaration()).to_string())
            }
            Binding::Trait(id) | Binding::Fn(id) | Binding::Const(id) | Binding::Predicate(id) => {
                Some(self.defs.path(id).to_string())
            }
            Binding::Module(module) => Some(self.defs.module_path(module).to_string()),
            Binding::Builtin(_) => None,
        }
    }

    /// The `Machine.Event` spelling a retired flat `MachineEvent` type path
    /// names, when the machine it stems from is in scope.
    fn retired_machine_event_path(&mut self, path: &hew_parser::ast::Path) -> Option<String> {
        let ((leaf, leaf_span), qualifier) = path.segments.split_last()?;
        let machine = leaf
            .name
            .as_str()
            .strip_suffix("Event")
            .filter(|machine| !machine.is_empty())?;
        let mut machine_path = qualifier.to_vec();
        machine_path.push((hew_parser::ast::Ident::new(machine), leaf_span.clone()));
        let site = self.scope_site()?;
        let Ok(super::scope::Resolution::Nominal(owner)) = self.scopes.resolve(
            &self.env,
            site,
            super::scope::Namespace::Type,
            &machine_path,
        ) else {
            return None;
        };
        let owner = owner.declaration();
        if self.defs.kind(owner) != crate::DeclarationKind::Machine {
            return None;
        }
        self.defs.member_of_kind(
            owner,
            hew_parser::ast::sym::EVENT,
            crate::DeclarationKind::MachineEventType,
        )?;
        let qualifier = qualifier
            .iter()
            .map(|(segment, _)| segment.name.as_str())
            .collect::<Vec<_>>();
        Some(if qualifier.is_empty() {
            format!("{machine}.Event")
        } else {
            format!("{}.{machine}.Event", qualifier.join("."))
        })
    }

    /// The head a written type path names, resolved through `Scope`.
    pub(super) fn resolve_type_path_head(
        &mut self,
        path: &hew_parser::ast::Path,
    ) -> Option<crate::TypeHead> {
        let site = self.scope_site()?;
        match self.scopes.resolve(
            &self.env,
            site,
            super::scope::Namespace::Type,
            &path.segments,
        ) {
            Ok(super::scope::Resolution::Nominal(id)) => Some(self.head_of_declaration(id)),
            // A trait written in type position names the trait's declaration.
            Ok(super::scope::Resolution::Def(id))
                if self.defs.kind(id) == crate::DeclarationKind::Trait =>
            {
                Some(crate::TypeHead::Nominal(crate::NominalHead::new(
                    crate::NominalId::from_minted_declaration(id),
                    self.defs.path(id),
                )))
            }
            Ok(super::scope::Resolution::Param(id)) => Some(crate::TypeHead::param(
                crate::ParamHead::new(id, path.segments[0].0.name),
            )),
            Ok(super::scope::Resolution::Builtin(builtin)) => {
                Some(crate::TypeHead::Builtin(builtin))
            }
            _ => None,
        }
    }
}

pub(super) fn value_path(
    expr: &hew_parser::ast::Expr,
    span: &hew_parser::ast::Span,
) -> Option<Vec<hew_parser::ast::Spanned<hew_parser::ast::Ident>>> {
    fn segments(
        expr: &hew_parser::ast::Expr,
        span: &hew_parser::ast::Span,
        out: &mut Vec<hew_parser::ast::Spanned<hew_parser::ast::Ident>>,
    ) -> bool {
        match expr {
            hew_parser::ast::Expr::Ident(name) => {
                out.push((*name, span.clone()));
                true
            }
            hew_parser::ast::Expr::FieldAccess { object, field } => {
                if !segments(&object.0, &object.1, out) {
                    return false;
                }
                out.push(field.clone());
                true
            }
            hew_parser::ast::Expr::MethodCall {
                receiver, method, ..
            } => {
                if !segments(&receiver.0, &receiver.1, out) {
                    return false;
                }
                out.push(method.clone());
                true
            }
            _ => false,
        }
    }

    let mut path = Vec::new();
    segments(expr, span, &mut path).then_some(path)
}

/// The Hew spelling of a type name carried over from another language.
fn foreign_type_name_hint(name: &str) -> Option<&'static str> {
    Some(match name {
        "String" | "Str" | "str" => "Hew's string type is `string`",
        "Bool" | "Boolean" | "boolean" => "Hew's boolean type is `bool`",
        "Char" | "Character" => "Hew's character type is `char`",
        "Float" | "float" | "Double" | "double" | "Number" | "number" => {
            "use `f64` for floating-point numbers, or `f32` for single precision"
        }
        "Integer" | "integer" | "Long" | "long" | "Int64" => "use `i64` for 64-bit integers",
        "Int32" => "use `i32` for 32-bit integers",
        "byte" | "Byte" => "use `u8` for one byte, or `bytes` for a sequence of them",
        "Optional" | "Maybe" => "a value that may be absent is `Option<T>`",
        "Box" => "Hew needs no `Box`: write the type itself, or `dyn Trait` for a trait object",
        "void" | "Void" => "a function that returns nothing omits `->`; the unit type is `()`",
        "List" | "list" | "Array" | "ArrayList" | "Slice" | "vec" | "vector" => {
            "Hew's growable list is `Vec<T>`"
        }
        "Map" | "map" | "Dict" | "dict" | "Dictionary" => "Hew's hash map is `HashMap<K, V>`",
        "Set" | "set" => "Hew's hash set is `HashSet<T>`",
        _ => return None,
    })
}
