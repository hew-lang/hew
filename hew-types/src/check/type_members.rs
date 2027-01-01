#[allow(
    clippy::wildcard_imports,
    reason = "submodules mirror the legacy check namespace during the split"
)]
use super::*;
use crate::check::calls::SignatureArgApplication;
use crate::check::types::GenericCallee;
use crate::method_resolution::instantiate_stdlib_method_sig;

pub(super) struct ResolvedDottedTypeHead {
    pub(super) canonical_type: String,
    receiver_head: Option<crate::TypeHead>,
    trait_id: Option<crate::DefId>,
    type_args: Option<Vec<Spanned<TypeExpr>>>,
    span: Span,
}

impl ResolvedDottedTypeHead {
    pub(super) fn receiver_type(&self, args: Vec<Ty>) -> Ty {
        Ty::from_name(&self.canonical_type)
            .filter(|_| args.is_empty())
            .unwrap_or_else(|| {
                self.receiver_head
                    .map_or(Ty::Error, |head| Ty::named_head(head, args))
            })
    }
}

/// The payload a built-in variant takes when its enum's arguments are `args`.
fn builtin_variant_form(
    variant: &crate::builtin_type::BuiltinEnumVariant,
    args: &[Ty],
) -> VariantDef {
    if variant.payload_type_args.is_empty() {
        return VariantDef::Unit;
    }
    let payload = variant.payload_type_args.iter();
    VariantDef::Tuple(
        payload
            .map(|index| args.get(*index).cloned().unwrap_or(Ty::Error))
            .collect(),
    )
}

pub(super) enum DottedTypeMemberUse<'a> {
    Reference {
        span: &'a Span,
        type_args: Option<&'a [Spanned<TypeExpr>]>,
    },
    Call {
        args: &'a [CallArg],
        expected: Option<&'a Ty>,
        span: &'a Span,
    },
}

impl ResolvedDottedTypeHead {
    fn event(
        checker: &Checker,
        event: crate::NominalId,
        type_args: Option<Vec<Spanned<TypeExpr>>>,
        target: &Spanned<Expr>,
    ) -> Self {
        Self {
            canonical_type: checker.defs.path(event.declaration()).to_owned(),
            receiver_head: Some(checker.head_of_declaration(event)),
            trait_id: None,
            type_args,
            span: target.1.clone(),
        }
    }
}

impl Checker {
    /// Resolve a contextual builtin constructor from its expected type identity.
    /// Use the same member contract as an explicit Option/Result type head.
    pub(super) fn dispatch_context_builtin_variant(
        &mut self,
        expected: &Ty,
        context: &hew_parser::ast::ContextVariantExpr,
        usage: &DottedTypeMemberUse<'_>,
    ) -> Option<Ty> {
        let Ty::Named {
            head:
                head @ crate::TypeHead::Builtin(
                    builtin @ (crate::BuiltinType::Option | crate::BuiltinType::Result),
                ),
            args: expected_args,
        } = self.subst.resolve(expected)
        else {
            return None;
        };
        let name = head.registry_key();
        let span = match usage {
            DottedTypeMemberUse::Reference { span, .. }
            | DottedTypeMemberUse::Call { span, .. } => *span,
        };
        let Some(variant) = builtin.enum_variant(context.name.name.as_str()) else {
            let advice = self.variant_advice(expected, context.name.name.as_str());
            self.report_error_with_suggestions(
                TypeErrorKind::PathMemberNotFound,
                span,
                format!("type `{name}` has no variant `{}`", context.name),
                advice,
            );
            return Some(Ty::Error);
        };
        self.record_context_variant_resolution(expected, context.name.name, &context.name_span);
        let call = matches!(usage, DottedTypeMemberUse::Call { .. });
        if context.record.is_some() || call == variant.payload_type_args.is_empty() {
            let form = builtin_variant_form(variant, &expected_args);
            self.report_variant_form(name, context.name.name.as_str(), &form, span);
            return Some(Ty::Error);
        }
        let head = ResolvedDottedTypeHead {
            canonical_type: name.to_string(),
            receiver_head: Some(head),
            trait_id: None,
            type_args: None,
            span: span.clone(),
        };
        let actual = self
            .dispatch_builtin_variant_member(&head, context.name.name.as_str(), usage)
            .expect("validated builtin variant has a member contract");
        self.expect_type(expected, &actual, span);
        let actual = self.subst.resolve(&actual);
        self.record_type(span, &actual);
        Some(actual)
    }

    /// Resolve a dotted expression head to the declaration identity selected
    /// by the checker. Value bindings win before this path, and every accepted
    /// module/type spelling comes from a declaration or builtin authority.
    pub(super) fn resolve_dotted_type_head(
        &mut self,
        head: &Spanned<Expr>,
        member: &str,
    ) -> Option<ResolvedDottedTypeHead> {
        let (target, type_args) = match &head.0 {
            Expr::GenericApplySuffix { target, type_args } => {
                (target.as_ref(), Some(type_args.clone()))
            }
            _ => (head, None),
        };

        let (canonical_type, receiver_head, trait_id) = match &target.0 {
            Expr::Ident(surface) => self.resolve_type_head_name(*surface, target, member)?,
            Expr::FieldAccess { object, field } => {
                if let Some(event) = self.machine_event_type_head(object, field.0) {
                    return Some(ResolvedDottedTypeHead::event(
                        self, event, type_args, target,
                    ));
                }
                let Expr::Ident(module_short) = &object.0 else {
                    return None;
                };
                if self.env.lookup_ref(*module_short).is_some() {
                    return None;
                }
                let trait_path = hew_parser::ast::Path {
                    segments: vec![(*module_short, object.1.clone()), field.clone()],
                };
                if let Some(trait_id) = self
                    .resolve_trait_path(&trait_path)
                    .filter(|id| self.trait_info(*id).is_some())
                {
                    return Some(ResolvedDottedTypeHead {
                        canonical_type: trait_path.to_string(),
                        receiver_head: None,
                        trait_id: Some(trait_id),
                        type_args,
                        span: target.1.clone(),
                    });
                }
                let id = self.resolve_module_type_declaration(
                    module_short.name.as_str(),
                    field.0.name.as_str(),
                )?;
                self.resolve_import_use(*module_short);
                let head = self.head_of_declaration(id);
                (
                    self.defs.path(id.declaration()).to_string(),
                    Some(head),
                    None,
                )
            }
            _ => return None,
        };

        Some(ResolvedDottedTypeHead {
            canonical_type,
            receiver_head,
            trait_id,
            type_args,
            span: target.1.clone(),
        })
    }

    /// The type or trait a bare name selects before `.member(...)`: its
    /// canonical path and which of the two it is.
    fn resolve_type_head_name(
        &mut self,
        surface: Ident,
        target: &Spanned<Expr>,
        member: &str,
    ) -> Option<(String, Option<crate::TypeHead>, Option<crate::DefId>)> {
        if self.env.lookup_ref(surface).is_some() || self.module_binding_in_current_file(surface) {
            return None;
        }
        let binding = self
            .scope_site()
            .and_then(|site| self.scopes.type_head(&self.env, site, surface));
        // A trait in scope owns its name, ahead of a type elsewhere in
        // the program that shares it.
        let trait_id = (!matches!(binding, Some(scope::Resolution::Nominal(_))))
            .then(|| {
                self.resolve_trait_path(&hew_parser::ast::Path::single(surface, target.1.clone()))
            })
            .flatten()
            .filter(|id| self.trait_info(*id).is_some());
        let nominal = match binding {
            _ if trait_id.is_some() => None,
            Some(scope::Resolution::Nominal(id)) => Some(id),
            // A compiler type such as Vec can have a scope binding
            // without a source declaration. Keep that binding so the
            // fallback cannot pick up a same-named root declaration
            // while checking an embedded stdlib body.
            Some(scope::Resolution::Builtin(builtin)) => self.defs.builtin_declaration(builtin),
            _ => self
                .source_nominal_declaration(surface.name.as_str())
                .and_then(|canonical| self.nominal_at_path(&canonical)),
        };
        let nominal = nominal.filter(|id| self.type_defs.contains_key(id));
        Some(if trait_id.is_some() {
            (surface.to_string(), None, trait_id)
        } else if let Some(id) = nominal {
            let head = self.head_of_declaration(id);
            (
                self.defs.path(id.declaration()).to_string(),
                Some(head),
                None,
            )
        } else if let Some(builtin) = self.resolved_builtin_type(surface.name.as_str()) {
            (
                surface.to_string(),
                Some(crate::TypeHead::Builtin(builtin)),
                None,
            )
        } else {
            self.defs
                .lookup_builtin_callable(Symbol::intern(&format!("{surface}::{member}")))?;
            let canonical = surface.to_string();
            let builtin = self.resolved_builtin_type(&canonical);
            (canonical, builtin.map(crate::TypeHead::Builtin), None)
        })
    }

    /// Resolve the machine declaration before selecting its owned event type.
    /// Whole-module imports are gated through the type export table; a local
    /// machine follows the same nominal authority as other type heads.
    fn machine_event_type_head(
        &mut self,
        object: &Spanned<Expr>,
        field: Ident,
    ) -> Option<crate::NominalId> {
        if field.name != hew_parser::ast::sym::EVENT {
            return None;
        }
        let machine = match &object.0 {
            Expr::Ident(name) if self.env.lookup_ref(*name).is_none() => {
                self.nominal_in_scope(*name)
            }
            Expr::FieldAccess {
                object,
                field: machine,
            } => {
                let Expr::Ident(module) = &object.0 else {
                    return None;
                };
                if self.env.lookup_ref(*module).is_some() {
                    return None;
                }
                let owner = self.resolve_module_type_declaration(
                    module.name.as_str(),
                    machine.0.name.as_str(),
                )?;
                self.resolve_import_use(*module);
                Some(owner)
            }
            _ => None,
        }?;
        self.machine_event(machine)
    }

    /// Dispatch a member selected from a resolved type head. The declaration
    /// identity is fixed before the semantic adapters run: declared variants
    /// (including machine states), builtin Option/Result variants, and static
    /// members all consume the same canonical fact.
    pub(super) fn dispatch_dotted_type_member(
        &mut self,
        head: &ResolvedDottedTypeHead,
        member: &str,
        usage: &DottedTypeMemberUse<'_>,
    ) -> Option<Ty> {
        if let Some(result) = self.dispatch_declared_variant_member(head, member, usage) {
            return Some(result);
        }
        if let Some(result) = self.dispatch_builtin_variant_member(head, member, usage) {
            return Some(result);
        }
        let (args, expected, span) = match usage {
            DottedTypeMemberUse::Call {
                args,
                expected,
                span,
            } => (args, expected, span),
            DottedTypeMemberUse::Reference { span, type_args } => {
                return self.associated_function_reference(head, member, *type_args, span);
            }
        };
        if let Some(trait_id) = head.trait_id {
            return Some(self.check_trait_qualified_call(trait_id, member, None, args, span));
        }
        self.dispatch_static_type_member(head, member, args, *expected, span)
    }

    fn associated_function_reference(
        &mut self,
        head: &ResolvedDottedTypeHead,
        member: &str,
        method_args: Option<&[Spanned<TypeExpr>]>,
        span: &Span,
    ) -> Option<Ty> {
        let owner_args: Option<Vec<_>> = head.type_args.as_ref().map(|arguments| {
            arguments
                .iter()
                .map(|argument| self.resolve_type_expr(argument))
                .collect()
        });
        let receiver = head.receiver_type(owner_args.clone().unwrap_or_default());
        let selection = self.select_method(&receiver, member);
        if let super::dispatch_table::MethodSelection::AmbiguousExtensions(ids) = &selection {
            self.report_ambiguous_extensions(member, ids, span);
            return Some(Ty::Error);
        }
        let (super::dispatch_table::MethodSelection::Unique(_, declaration, _)
        | super::dispatch_table::MethodSelection::Hidden(declaration)) = selection
        else {
            return self
                .report_hidden_method(&receiver, member, span)
                .then_some(Ty::Error);
        };
        if !self.check_declaration_visible(declaration, span) {
            return Some(Ty::Error);
        }
        if !self.fn_sigs.get(&declaration)?.associated {
            return None;
        }
        Some(self.instantiate_function_value(declaration, method_args, span, owner_args.as_deref()))
    }

    fn dispatch_declared_variant_member(
        &mut self,
        head: &ResolvedDottedTypeHead,
        member: &str,
        usage: &DottedTypeMemberUse<'_>,
    ) -> Option<Ty> {
        let type_def = self.head_type_def(head.receiver_head?)?;
        if !matches!(
            type_def.kind,
            TypeDefKind::Enum | TypeDefKind::Struct | TypeDefKind::Machine
        ) {
            return None;
        }
        let variant = type_def.variants.get(member)?;
        match usage {
            DottedTypeMemberUse::Reference { span, .. }
                if matches!(variant, VariantDef::Unit | VariantDef::Tuple(_))
                    || Self::variant_is_source_unit(type_def, member) =>
            {
                let constructor = format!("{}::{member}", head.canonical_type);
                let result = self.synthesize_identifier(Ident::new(&constructor), span);
                Some(self.expect_written_type_args(head, result, span))
            }
            DottedTypeMemberUse::Call {
                args,
                expected,
                span,
            } if matches!(variant, VariantDef::Unit | VariantDef::Tuple(_)) => {
                let constructor_name = format!("{}::{member}", head.canonical_type);
                let result = expected
                    .filter(|_| head.type_args.is_none())
                    .and_then(|expected| {
                        self.check_call_against_expected_constructor_named(
                            &constructor_name,
                            &head.span,
                            None,
                            args,
                            expected,
                            span,
                        )
                    })
                    .unwrap_or_else(|| {
                        self.check_call_named(
                            &constructor_name,
                            &head.span,
                            None,
                            head.type_args.as_deref(),
                            args,
                            span,
                        )
                    });
                if let Some(head) = self.subst.resolve(&result).head() {
                    self.record_method_call_receiver_kind(
                        span,
                        MethodCallReceiverKind::EnumConstructorPath { head },
                    );
                }
                Some(result)
            }
            // A record variant called like a function: name the braced form.
            DottedTypeMemberUse::Call { args, span, .. } => {
                let VariantDef::Struct(fields) = variant else {
                    return None;
                };
                let shape = fields
                    .iter()
                    .map(|(field, _)| format!("{field}: .."))
                    .collect::<Vec<_>>()
                    .join(", ");
                let message = format!(
                    "record variant `{type_name}.{member}` is built with braces: \
                     `{type_name}.{member} {{ {shape} }}`",
                    type_name = crate::error::source_path(&head.canonical_type)
                );
                for arg in *args {
                    let (expr, arg_span) = arg.expr();
                    self.synthesize(expr, arg_span);
                }
                self.report_error(TypeErrorKind::PathKindMismatch, span, message);
                Some(Ty::Error)
            }
            DottedTypeMemberUse::Reference { span, .. } if type_def.kind == TypeDefKind::Enum => {
                let variant = variant.clone();
                self.report_variant_form(&head.canonical_type, member, &variant, span);
                Some(Ty::Error)
            }
            DottedTypeMemberUse::Reference { .. } => None,
        }
    }

    fn dispatch_builtin_variant_member(
        &mut self,
        head: &ResolvedDottedTypeHead,
        member: &str,
        usage: &DottedTypeMemberUse<'_>,
    ) -> Option<Ty> {
        let builtin = head.receiver_head?.builtin()?;
        let (index, variant) = builtin
            .generic_enum()?
            .variants
            .iter()
            .enumerate()
            .find(|(_, variant)| variant.name == member)?;
        let span = match usage {
            DottedTypeMemberUse::Reference { span, .. }
            | DottedTypeMemberUse::Call { span, .. } => *span,
        };
        if let Some(site) = self.scope_site() {
            self.scopes.record_resolution(
                site,
                span,
                super::scope::Resolution::Variant(
                    crate::TypeHead::Builtin(builtin),
                    u32::try_from(index).expect("builtin variant index fits u32"),
                ),
            );
        }
        let constructor = variant.name;
        let expected_arity = builtin.arity();

        let result = match usage {
            DottedTypeMemberUse::Reference { .. } if variant.payload_type_args.is_empty() => {
                Ty::Named {
                    head: crate::TypeHead::Builtin(builtin),
                    args: (0..expected_arity)
                        .map(|_| Ty::Var(TypeVar::fresh()))
                        .collect(),
                }
            }
            DottedTypeMemberUse::Reference { span, .. } => {
                let form = builtin_variant_form(variant, &[]);
                self.report_variant_form(&head.canonical_type, constructor, &form, span);
                return Some(Ty::Error);
            }
            DottedTypeMemberUse::Call {
                args,
                expected,
                span,
            } => {
                // The owner is already the builtin enum, so check its
                // constructor directly. Re-resolving the bare variant name
                // would let a same-named user variant (`Maybe.Some`) win.
                let result = expected
                    .filter(|_| head.type_args.is_none())
                    .and_then(|expected| {
                        let resolved = self.subst.resolve(expected);
                        self.check_builtin_variant_against_expected(
                            constructor,
                            args,
                            &resolved,
                            span,
                        )
                    })
                    .or_else(|| self.check_builtin_variant_call(constructor, args, span))
                    .expect("builtin enum variants are Some, None, Ok and Err");
                self.record_construct_call(span);
                if let Some(head) = self.subst.resolve(&result).head() {
                    self.record_method_call_receiver_kind(
                        span,
                        MethodCallReceiverKind::EnumConstructorPath { head },
                    );
                }
                result
            }
        };

        let span = match usage {
            DottedTypeMemberUse::Reference { span, .. }
            | DottedTypeMemberUse::Call { span, .. } => *span,
        };
        Some(self.expect_written_type_args(head, result, span))
    }

    /// Hold an enum case's type to the arguments written on its type, as in
    /// `Option<string>.None`.
    fn expect_written_type_args(
        &mut self,
        head: &ResolvedDottedTypeHead,
        result: Ty,
        span: &Span,
    ) -> Ty {
        let (Some(type_args), Ty::Named { head: owner, args }) =
            (head.type_args.as_deref(), &result)
        else {
            return result;
        };
        let (owner, expected_arity) = (*owner, args.len());
        if type_args.len() != expected_arity {
            self.report_error(
                TypeErrorKind::ArityMismatch,
                span,
                crate::error::type_argument_count_message(
                    &format!("type `{}`", head.canonical_type),
                    expected_arity,
                    type_args.len(),
                ),
            );
            return Ty::Error;
        }
        let resolved_args = type_args
            .iter()
            .map(|type_arg| self.resolve_type_expr(type_arg))
            .collect::<Vec<_>>();
        let expected = Ty::Named {
            head: owner,
            args: resolved_args,
        };
        self.expect_type(&expected, &result, span);
        self.subst.resolve(&expected)
    }

    pub(super) fn promote_dotted_static_call_rewrite(&mut self, span: &Span, c_symbol: &str) {
        let call_key = SpanKey::in_module(span, self.current_module_idx);
        if matches!(
            self.method_call_rewrites.get(&call_key),
            Some(MethodCallRewrite::RcIntrinsic { .. })
        ) {
            return;
        }
        if let Some(target) = self.direct_call_targets.get(&call_key).cloned() {
            self.record_method_call_rewrite(
                span,
                MethodCallRewrite::RewriteModuleQualifiedToFunction {
                    target,
                    c_symbol: c_symbol.to_string(),
                },
            );
        }
    }

    /// A static member the checker resolves by its function signature: a
    /// builtin type's runtime method, or an undeclared member with a `fn`
    /// signature.
    fn dispatch_checker_static_member(
        &mut self,
        head: &ResolvedDottedTypeHead,
        internal_member: &str,
        args: &[CallArg],
        expected: Option<&Ty>,
        span: &Span,
    ) -> Option<Ty> {
        // A declared user type may use a runtime spelling such as
        // `Node::shutdown`; its impl owns the call. Compiler builtin types
        // retain their runtime methods even when std/builtins provides source
        // signatures for those operations. Runtime namespaces like `Node`
        // have no type head.
        let allows_builtin = head
            .receiver_head
            .is_none_or(|head| head.builtin().is_some());
        let is_vec_from = allows_builtin
            && crate::has_builtin_associated_item_identity(
                internal_member,
                crate::BuiltinType::Vec,
                "from",
            );
        let declaration = head
            .receiver_head
            .and_then(|head| {
                let (_, member) = internal_member.rsplit_once("::")?;
                self.actor_member(head, member, crate::DeclarationKind::ActorMethod)
                    .filter(|id| self.fn_sigs.contains_key(id))
            })
            .or_else(|| {
                allows_builtin
                    .then(|| {
                        self.defs
                            .lookup_builtin_callable(Symbol::intern(internal_member))
                    })
                    .flatten()
            });
        if declaration.is_some() || is_vec_from {
            let checker_member = internal_member.to_string();
            if let Some(result) = expected.and_then(|expected| {
                self.check_call_against_expected_constructor_named(
                    &checker_member,
                    &head.span,
                    head.type_args.as_deref(),
                    args,
                    expected,
                    span,
                )
            }) {
                self.promote_dotted_static_call_rewrite(span, &checker_member);
                return Some(result);
            }
            let result = self.check_call_named(
                &checker_member,
                &head.span,
                declaration,
                head.type_args.as_deref(),
                args,
                span,
            );
            self.promote_dotted_static_call_rewrite(span, &checker_member);
            return Some(result);
        }
        None
    }

    fn reject_main_mailbox_call(
        &mut self,
        head: &ResolvedDottedTypeHead,
        method: &str,
        span: &Span,
    ) -> bool {
        if head.canonical_type != "std.builtins.Mailbox"
            || self.in_lambda_actor_body
            || self.checking_declaration.is_none()
            || self.checking_declaration != self.entry_function()
        {
            return false;
        }
        self.report_error(
            TypeErrorKind::ActorContextRequired,
            span,
            format!("`Mailbox.{method}` requires an actor context"),
        );
        true
    }

    /// A call of an associated function the caller may not see: a blanket impl
    /// can still answer it.
    fn check_hidden_associated_call(
        &mut self,
        head: &ResolvedDottedTypeHead,
        method: &str,
        hidden: crate::DefId,
        args: &[CallArg],
        span: &Span,
    ) -> Ty {
        if let Some(result) = self.check_blanket_associated_call(head, method, args, span) {
            return result;
        }
        self.synthesize_call_arguments(args);
        self.check_declaration_visible(hidden, span);
        Ty::Error
    }

    fn dispatch_static_type_member(
        &mut self,
        head: &ResolvedDottedTypeHead,
        method: &str,
        args: &[CallArg],
        expected: Option<&Ty>,
        span: &Span,
    ) -> Option<Ty> {
        if self.reject_main_mailbox_call(head, method, span) {
            self.synthesize_call_arguments(args);
            return Some(Ty::Error);
        }
        let internal_member = format!("{}::{method}", head.canonical_type);
        if let Some(result) =
            self.dispatch_checker_static_member(head, &internal_member, args, expected, span)
        {
            return Some(result);
        }

        let receiver = head.receiver_type(Vec::new());
        let source_method = match self.select_method(&receiver, method) {
            crate::check::dispatch_table::MethodSelection::Unique(_, declaration, _) => self
                .fn_sigs
                .get(&declaration)
                .cloned()
                .map(|sig| (Some(declaration), sig)),
            super::dispatch_table::MethodSelection::AmbiguousExtensions(ids) => {
                self.synthesize_call_arguments(args);
                self.report_ambiguous_extensions(method, &ids, span);
                return Some(Ty::Error);
            }
            crate::check::dispatch_table::MethodSelection::Hidden(id) => {
                return Some(self.check_hidden_associated_call(head, method, id, args, span));
            }
            crate::check::dispatch_table::MethodSelection::Ambiguous(traits) => {
                if let Some(result) =
                    self.check_concrete_from_call(&receiver, method, &traits, args, span)
                {
                    return Some(result);
                }
                self.synthesize_call_arguments(args);
                self.report_ambiguous_method(&receiver, method, &traits, span);
                return Some(Ty::Error);
            }
            crate::check::dispatch_table::MethodSelection::Missing
                if self.report_hidden_method(&receiver, method, span) =>
            {
                self.synthesize_call_arguments(args);
                return Some(Ty::Error);
            }
            crate::check::dispatch_table::MethodSelection::Missing => None,
        };
        let type_def = self.ty_type_def(&receiver).cloned();
        let Some((declaration, raw_sig)) = source_method.or_else(|| {
            let sig = type_def.as_ref()?.methods.get(method)?.clone();
            let declaration = sig.impl_method.as_ref().map(|method| method.declaration);
            Some((declaration, sig))
        }) else {
            return self.check_blanket_associated_call(head, method, args, span);
        };
        let type_params = type_def
            .as_ref()
            .map_or(&[][..], |td| td.type_params.as_slice());
        let (sig, explicit_owner_args) = if let Some(type_args) = head.type_args.as_deref() {
            if type_args.len() != type_params.len() {
                self.report_error(
                    TypeErrorKind::ArityMismatch,
                    span,
                    crate::error::type_argument_count_message(
                        &format!("type `{}`", head.canonical_type),
                        type_params.len(),
                        type_args.len(),
                    ),
                );
            }
            let owner_args = type_args
                .iter()
                .map(|type_arg| self.resolve_type_expr(type_arg))
                .collect::<Vec<_>>();
            (
                instantiate_stdlib_method_sig(&raw_sig, type_params, &owner_args),
                owner_args,
            )
        } else {
            (raw_sig, Vec::new())
        };
        let applied = self.apply_instantiated_call_signature_with_assoc(
            &sig,
            None,
            args,
            span,
            SignatureArgApplication::FunctionLike {
                param_names: &sig.param_names,
                arity_context: format!("associated function `{method}`"),
            },
            true,
            Some(GenericCallee::Method {
                declaration,
                type_name: &head.canonical_type,
                method,
                receiver: crate::check::types::MethodReceiver::TypeArguments(&explicit_owner_args),
            }),
        );
        if !explicit_owner_args.is_empty() {
            self.record_concrete_call_type_args(span, &explicit_owner_args);
        }
        self.record_static_type_call(declaration, internal_member, span);
        Some(self.subst.resolve(&applied.return_type))
    }

    fn record_static_type_call(
        &mut self,
        declaration: Option<crate::DefId>,
        internal_member: String,
        span: &Span,
    ) {
        let target = if let Some(id) = declaration {
            self.classify_callable(&internal_member, Some(id))
        } else {
            CallTarget::Unsupported {
                reason: format!("associated function `{internal_member}` has no registered declaration identity"),
            }
        };
        self.record_direct_call_target(span, target.clone());
        self.record_method_call_rewrite(
            span,
            MethodCallRewrite::RewriteModuleQualifiedToFunction {
                target,
                c_symbol: internal_member,
            },
        );
    }

    /// `i64.make()` where a blanket impl gives every type `make`.
    fn check_blanket_associated_call(
        &mut self,
        head: &ResolvedDottedTypeHead,
        method: &str,
        args: &[CallArg],
        span: &Span,
    ) -> Option<Ty> {
        let owner_args = head.type_args.as_ref().map_or_else(Vec::new, |arguments| {
            arguments
                .iter()
                .map(|argument| self.resolve_type_expr(argument))
                .collect()
        });
        let receiver = head.receiver_type(owner_args);
        let methods = self.blanket_methods(&receiver, Symbol::intern(method), None);
        let (declaration, impl_arguments) = match methods.as_slice() {
            [] => return None,
            [(_, declaration, impl_arguments)] => (*declaration, impl_arguments),
            _ => {
                self.synthesize_call_arguments(args);
                let traits: Vec<_> = methods
                    .iter()
                    .map(|(trait_id, declaration, _)| (*trait_id, *declaration))
                    .collect();
                self.report_ambiguous_method(&receiver, method, &traits, span);
                return Some(Ty::Error);
            }
        };
        let sig = self.fn_sigs.get(&declaration)?.clone();
        if !sig.associated {
            return None;
        }
        let applied = self.apply_instantiated_call_signature_with_assoc(
            &sig,
            None,
            args,
            span,
            SignatureArgApplication::FunctionLike {
                param_names: &sig.param_names,
                arity_context: format!("associated function `{method}`"),
            },
            true,
            Some(GenericCallee::Method {
                declaration: Some(declaration),
                type_name: &head.canonical_type,
                method,
                receiver: crate::check::types::MethodReceiver::ImplArguments(impl_arguments),
            }),
        );
        let target = CallTarget::ImplMethod(declaration);
        self.record_direct_call_target(span, target.clone());
        self.record_method_call_rewrite(
            span,
            MethodCallRewrite::RewriteModuleQualifiedToFunction {
                target,
                c_symbol: self.defs.path(declaration).to_string(),
            },
        );
        Some(self.subst.resolve(&applied.return_type))
    }
}
