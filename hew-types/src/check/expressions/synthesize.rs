//! Checker methods grouped by responsibility: synthesize.
//! Split from `expressions.rs`: checker methods, part 1 of 5.
#![allow(
    unused_imports,
    redundant_imports,
    clippy::wildcard_imports,
    reason = "chunk files share the parent module's import header"
)]
use super::super::branch_join::{BranchArmExit, BranchBody};
use super::super::coerce::{cast_is_valid, common_integer_type, common_numeric_type};
#[allow(
    clippy::wildcard_imports,
    reason = "submodules mirror the legacy check namespace during the split"
)]
use super::super::*;
use super::*;
use crate::check::types::{
    DeferredIsCheck, GenericCallEdge, GenericCallee, GenericFnInstantiationSite,
    GenericRequirement, PendingInstantiation,
};
use crate::env::{PlaceConflict, PlacePath};
use crate::BuiltinType;
use std::collections::VecDeque;

impl Checker {
    /// Synthesize: infer the type of an expression (bottom-up).
    pub(in crate::check) fn synthesize(&mut self, expr: &Expr, span: &Span) -> Ty {
        if let Some(ty) = self.checked_numeric_argument(span) {
            return ty;
        }
        if self.deferred_body.is_some()
            && matches!(
                expr,
                Expr::ReturnError(_)
                    | Expr::PostfixTry(_)
                    | Expr::Await(_)
                    | Expr::Yield(_)
                    | Expr::ScopeDeadline { .. }
                    | Expr::ForkChild { .. }
                    | Expr::ForkBlock { .. }
                    | Expr::Select { .. }
                    | Expr::Race(_)
            )
        {
            self.report_error(
                TypeErrorKind::InvalidOperation,
                span,
                "a deferred body cannot suspend or propagate an error out of its scope".to_string(),
            );
            return Ty::Error;
        }
        let shorthand_mark = self.enter_field_shorthands(expr);
        let result =
            hew_parser::stack::ensure_sufficient_stack(|| self.synthesize_inner(expr, span));
        self.field_shorthand_values.truncate(shorthand_mark);
        self.publish_checked_expression(expr, span, result)
    }

    /// Check consecutive method receivers from the innermost link out. The
    /// innermost call retains ordinary associated/module-head resolution.
    /// Each outer link receives that checked type explicitly, so no checker
    /// operation is skipped by treating the expression table as a cache.
    fn synthesize_method_chain(&mut self, expr: &Expr, span: &Span) -> Ty {
        let mut links = Vec::new();
        let (mut base, mut base_span) = (expr, span);
        while let Expr::MethodCall { receiver, .. } = base {
            if !matches!(receiver.0, Expr::MethodCall { .. }) {
                break;
            }
            links.push((base, base_span));
            (base, base_span) = (&receiver.0, &receiver.1);
        }
        // Nested receiver reads have the same place context as recursive
        // synthesis; arguments return to their own link's depth.
        self.place_base_depth += links.len();
        let mut ty = self.synthesize(base, base_span);
        let outer_count = links.len();
        for (index, (link, link_span)) in links.into_iter().rev().enumerate() {
            self.place_base_depth -= 1;
            let Expr::MethodCall {
                receiver,
                method,
                args,
            } = link
            else {
                unreachable!("the receiver spine contains method calls");
            };
            ty = self.synthesize_method_link(receiver, method, args, link_span, Some(ty));
            if index + 1 != outer_count {
                self.record_type(link_span, &ty);
                ty = self.publish_checked_expression(link, link_span, ty);
            }
        }
        ty
    }

    fn synthesize_method_link(
        &mut self,
        receiver: &Spanned<Expr>,
        method: &Spanned<Ident>,
        args: &[CallArg],
        span: &Span,
        receiver_ty: Option<Ty>,
    ) -> Ty {
        let ty = match receiver_ty {
            Some(receiver_ty) => self.check_method_call_after_receiver(
                receiver,
                receiver_ty,
                method.0.name.as_str(),
                Some(&method.1),
                args,
                span,
            ),
            None => self.check_method_call(
                receiver,
                method.0.name.as_str(),
                Some(&method.1),
                args,
                span,
            ),
        };
        if !matches!(&ty, Ty::Error) {
            self.record_value_path_resolution(&receiver.0, &receiver.1);
            self.record_call_resolution(span, &method.1, true);
        }
        self.finish_named_arguments(args, || format!("method `{}`", method.0), &ty, span);
        ty
    }

    /// Note the shorthand fields of the named field list `expr` opens, so an
    /// unbound shorthand name is reported as one. Returns the length to
    /// truncate `field_shorthand_values` back to once `expr` is checked.
    pub(super) fn enter_field_shorthands(&mut self, expr: &Expr) -> usize {
        let mark = self.field_shorthand_values.len();
        let (fields, labels) = match expr {
            Expr::StructInit {
                fields,
                field_labels,
                ..
            }
            | Expr::MachineEmit {
                fields,
                field_labels,
                ..
            } => (fields, field_labels),
            Expr::Spawn {
                args, arg_labels, ..
            } => (args, arg_labels),
            Expr::ContextVariant(context) => match &context.record {
                Some(record) => (&record.fields, &record.field_labels),
                None => return mark,
            },
            _ => return mark,
        };
        self.field_shorthand_values.extend(
            fields
                .iter()
                .zip(labels)
                .filter(|(_, label)| label.shorthand)
                .map(|((_, value), _)| value.1.clone()),
        );
        mark
    }

    #[expect(
        clippy::too_many_lines,
        reason = "expression check covers all AST variants"
    )]
    pub(in crate::check) fn synthesize_inner(&mut self, expr: &Expr, span: &Span) -> Ty {
        let ty = match expr {
            Expr::MacroInvocation { name, args } => {
                self.check_macro_invocation(name.name.as_str(), args, span)
            }
            // Literals
            Expr::Literal(Literal::String(_)) => Ty::String,
            Expr::RegexLiteral(pattern) => {
                // The implicit `use std::text::regex` injected by the CLI is the
                // provider of this type; mark it as used so the unused-import
                // check doesn't fire a false-positive warning.
                if let Some(site) = self.scope_site() {
                    self.scopes
                        .mark_import_binding_used(site.file, Symbol::intern("regex"));
                }
                // Validate the pattern using the same regex engine the runtime
                // uses. An invalid pattern is a compile-time hard error.
                if let Err(err) = regex::Regex::new(pattern) {
                    self.report_error(
                        TypeErrorKind::InvalidRegexLiteral {
                            pattern: pattern.clone(),
                            error: err.to_string(),
                        },
                        span,
                        format!("invalid regex literal `re\"{pattern}\"`: {err}"),
                    );
                }
                self.defs
                    .module_for_path("std.text.regex")
                    .and_then(|module| self.nominal_in_module(module, Ident::new("Pattern")))
                    .map_or(Ty::Error, |id| {
                        Ty::named_head(self.head_of_declaration(id), Vec::new())
                    })
            }
            Expr::ByteStringLiteral(_) | Expr::ByteArrayLiteral(_) => Ty::Bytes,
            Expr::InterpolatedString(parts) => {
                for part in parts {
                    match part {
                        StringPart::Literal(_) => {}
                        StringPart::Expr((expr, expr_span)) => {
                            let part_ty = self.synthesize(expr, expr_span);
                            if let Some(display_ty) = self.display_impl_type(&part_ty) {
                                self.interpolation_display_types.insert(
                                    SpanKey::in_module(expr_span, self.current_module_idx),
                                    display_ty,
                                );
                            } else {
                                self.require_display_impl(&part_ty, expr_span);
                            }
                        }
                        StringPart::StructuralExpr((expr, expr_span)) => {
                            let part_ty = self.synthesize(expr, expr_span);
                            if let Some(display_ty) = self.display_impl_type(&part_ty) {
                                self.interpolation_display_types.insert(
                                    SpanKey::in_module(expr_span, self.current_module_idx),
                                    display_ty,
                                );
                            } else {
                                self.require_structural_render(&part_ty, expr_span);
                            }
                        }
                    }
                }
                Ty::String
            }
            Expr::Literal(Literal::Bool(_)) => Ty::Bool,
            Expr::Literal(Literal::Char(_)) => Ty::Char,
            Expr::Literal(Literal::Integer { .. } | Literal::Float(_)) => {
                self.synthesize_numeric_literal(expr, span)
            }
            Expr::Literal(Literal::Duration(_)) => Ty::Duration,

            // Builtin `None`: synthesize `Option<fresh>` and fall through to the
            // universal `record_type` tail (line ~505) like every other arm.
            // The fresh tyvar is resolved by the surrounding context (fn return,
            // let-binding, match scrutinee) during unification; the
            // `check_program` boundary resolve (mod.rs:262/364) then writes back
            // the post-substitution concrete `Option<T>` at this span. Recording
            // here — instead of the old early `return`, which bypassed
            // `record_type` and left HIR's unit-ctor fallback to stamp a bare
            // `Named{Option, args:[]}` (→ codegen D10) — converges builtin `None`
            // onto the same record-and-resolve substrate as the user-`TypeDecl`
            // unit-variant path (`check_against`, expressions.rs:2453). A
            // genuinely-unconstrained `None` still fails closed: the recorded
            // `Option<Var>` stays unresolved and `validate_expr_output_contract`
            // (admissibility.rs) surfaces it as an inference error. See W4.042.
            Expr::Ident(name) if name.name.as_str() == "None" => {
                self.report_bare_variant_expr(name.name.as_str(), "Option.None", span);
                Ty::option(Ty::Var(TypeVar::fresh()))
            }
            Expr::Ident(name) => {
                let ty = self.synthesize_identifier(*name, span);
                self.record_value_path_resolution(expr, span);
                ty
            }
            Expr::ContextVariant(context) => {
                if let Some(record) = &context.record {
                    for (_, value) in &record.fields {
                        self.synthesize(&value.0, &value.1);
                    }
                    if let Some(base) = &record.base {
                        self.synthesize(&base.0, &base.1);
                    }
                }
                self.report_error_with_suggestions(
                    TypeErrorKind::ContextVariantNoType,
                    span,
                    format!(
                        "E_CONTEXT_VARIANT_NO_TYPE: contextual variant `.{}` requires an expected enum or machine type",
                        context.name
                    ),
                    self.context_variant_edge_hint(),
                );
                Ty::Error
            }
            Expr::GenericApplySuffix { target, type_args } => match &target.0 {
                Expr::Ident(name) => {
                    let ty =
                        self.synthesize_identifier_with_type_args(*name, Some(type_args), span);
                    if !matches!(ty, Ty::Error) {
                        self.record_value_path_resolution(&target.0, &target.1);
                    }
                    ty
                }
                Expr::FieldAccess { object, field } => {
                    let ty = self.check_field_access_with_type_args(
                        object,
                        field.0.name.as_str(),
                        Some(&field.1),
                        Some(type_args),
                        span,
                    );
                    if !matches!(ty, Ty::Error) {
                        self.record_value_path_resolution(&target.0, &target.1);
                    }
                    ty
                }
                _ => {
                    self.report_error(
                        TypeErrorKind::InvalidOperation,
                        span,
                        "explicit type arguments require a function declaration".to_string(),
                    );
                    Ty::Error
                }
            },
            Expr::RecordInitSuffix {
                target,
                fields,
                base,
            } => self.check_record_init_suffix(target, fields, base.as_deref(), span),
            Expr::QualifiedAssoc(path) => self.synthesize_qualified_assoc(path, span),

            // Binary ops
            Expr::Binary { first, steps } => self.synthesize_binary_steps(first, steps, None),

            // Unary ops
            Expr::Unary { op, operand } => self.synthesize_unary_op(*op, operand, span),

            // `clone <operand>` — explicit duplication. Resolved exactly like
            // `<operand>.clone()`: method resolution decides cloneability and
            // the result type (checker authority), the operand is read
            // non-consumingly, and the same side tables are recorded at this
            // span so HIR lowering can reuse the `.clone()` lowering path.
            // Types with no clone path fail closed downstream with the existing
            // clone diagnostic.
            Expr::Clone(operand) => self.check_method_call(operand, "clone", None, &[], span),

            // Call
            Expr::Call {
                function,
                type_args,
                args,
                is_tail_call: _,
            } => {
                let ty = self.check_call(function, type_args.as_deref(), args, span);
                if !matches!(&ty, Ty::Error) {
                    self.record_callee_path_resolution(&function.0, &function.1);
                    let (callee_span, method_like) = match &function.0 {
                        Expr::FieldAccess { field, .. } => (&field.1, true),
                        _ => (&function.1, false),
                    };
                    self.record_call_resolution(span, callee_span, method_like);
                }
                self.finish_named_arguments(args, || Self::callee_label(function), &ty, span);
                ty
            }

            // Method call
            Expr::MethodCall {
                receiver,
                method,
                args,
            } => {
                if matches!(receiver.0, Expr::MethodCall { .. }) {
                    self.synthesize_method_chain(expr, span)
                } else {
                    self.synthesize_method_link(receiver, method, args, span, None)
                }
            }

            // Field access
            Expr::FieldAccess { object, field } => {
                let ty = self
                    .qualified_constant_type(object, field, span)
                    .unwrap_or_else(|| {
                        self.check_field_access(object, field.0.name.as_str(), Some(&field.1), span)
                    });
                if !matches!(&ty, Ty::Error) {
                    self.record_value_path_resolution(expr, span);
                    self.record_field_resolution(object, field);
                    self.record_actor_state_projection_resolution(span, field);
                }
                ty
            }

            // Block
            Expr::Block(block) => self.check_block(block, None),

            // If expression
            Expr::If {
                condition,
                then_block,
                else_block,
            } => {
                self.check_against(&condition.0, &condition.1, &Ty::Bool);
                if let Some(eb) = else_block {
                    let entry = self.env.ownership_snapshot();
                    let [(then_ty, then_exit), (else_ty, else_exit)] = self.check_two_way_join(
                        &entry,
                        BranchBody::Expr(then_block),
                        false,
                        BranchBody::Expr(eb),
                        None,
                    );
                    self.join_branch_ownership(&entry, &[then_exit, else_exit], span);
                    self.unify_branches(&then_ty, &else_ty, span)
                } else {
                    let entry = self.env.ownership_snapshot();
                    let then_ty = self.synthesize(&then_block.0, &then_block.1);
                    let then_exit = BranchArmExit {
                        ownership: self.env.ownership_snapshot(),
                        diverges: Self::arm_skips_join(&then_ty),
                    };
                    // No `else`: the implicit fall-through arm runs with the
                    // state the condition left behind and never consumes.
                    self.join_fall_through(&entry, then_exit, span);
                    Ty::Unit
                }
            }
            Expr::IfLet {
                conditions,
                body,
                else_body,
            } => self.synthesize_iflet(conditions, body, else_body.as_deref(), span),

            // Match
            Expr::Match { scrutinee, arms } => {
                let scr_ty = self.synthesize(&scrutinee.0, &scrutinee.1);
                self.check_match_expr(&scr_ty, scrutinee, arms, span, None)
            }

            // Tuple
            Expr::Tuple(elems) => {
                if elems.is_empty() {
                    Ty::Unit
                } else {
                    let tys: Vec<_> = elems
                        .iter()
                        .map(|(e, s)| {
                            let ty = self.synthesize(e, s);
                            self.record_value_transfer(e, s);
                            ty
                        })
                        .collect();
                    Ty::Tuple(tys)
                }
            }

            // Array
            Expr::Array(elems) => self.synthesize_array_literal(elems, span),
            Expr::ArrayRepeat { value, count } => self.synthesize_array_repeat(value, count, span),

            Expr::MapLiteral { entries } => self.synthesize_map_literal(entries, span),

            // Struct init
            Expr::StructInit {
                path,
                fields,
                field_labels,
                type_args,
                base,
            } => {
                let resolution = if path.segments.len() > 1 {
                    self.scope_site().and_then(|site| {
                        self.scopes
                            .resolve(
                                &self.env,
                                site,
                                super::super::scope::Namespace::Value,
                                &path.segments,
                            )
                            .ok()
                    })
                } else {
                    self.resolve_type_path(path)
                };
                if path.segments.len() > 1 {
                    let declaration = match resolution {
                        Some(super::super::scope::Resolution::Nominal(id)) => {
                            Some(id.declaration())
                        }
                        Some(super::super::scope::Resolution::Variant(owner, _)) => owner
                            .declaration(&self.defs)
                            .map(crate::NominalId::declaration),
                        _ => None,
                    };
                    if declaration.is_some_and(|id| !self.check_declaration_visible(id, span)) {
                        return Ty::Error;
                    }
                }
                let name = match resolution {
                    Some(super::super::scope::Resolution::Nominal(id)) => {
                        self.defs.path(id.declaration()).to_string()
                    }
                    Some(super::super::scope::Resolution::Variant(owner, _)) => {
                        let owner = owner
                            .declaration(&self.defs)
                            .expect("variant owner declaration");
                        format!(
                            "{}::{}",
                            self.defs.path(owner.declaration()),
                            path.segments.last().expect("variant path").0
                        )
                    }
                    _ => path.to_string(),
                };
                let ty = self.check_struct_init(
                    &name,
                    resolution,
                    fields,
                    type_args.as_deref(),
                    base.as_deref(),
                    super::synthesize_spawn_forms::StructInitSite {
                        path,
                        field_labels,
                        span,
                    },
                );
                if !matches!(&ty, Ty::Error) {
                    self.resolve_type_path_head(path);
                    self.record_struct_init_field_resolutions(fields, field_labels, &ty);
                }
                ty
            }

            // Spawn
            Expr::Spawn {
                target,
                type_args,
                args,
                arg_labels,
            } => self.check_spawn(target, type_args, args, arg_labels, span),

            // Lambda (synthesize mode — no expected type)
            Expr::Lambda {
                is_move,
                type_params,
                params,
                return_type,
                body,
                ..
            } => self.check_lambda(
                *is_move,
                type_params.as_deref(),
                params,
                return_type.as_ref(),
                body,
                None,
                span,
                false,
                false,
            ),

            // Await
            Expr::Await(inner) => {
                // Locate a directly awaited method through a transparent block
                // so suspension permission belongs to the call's exact span.
                let (effective_expr, effective_span) = match &inner.0 {
                    Expr::Block(block)
                        if block.stmts.is_empty()
                            && block
                                .trailing_expr
                                .as_deref()
                                .is_some_and(|(e, _)| matches!(e, Expr::MethodCall { .. })) =>
                    {
                        let trailing = block.trailing_expr.as_deref().unwrap();
                        (&trailing.0, &trailing.1)
                    }
                    _ => (&inner.0, &inner.1),
                };

                self.suspension_operands
                    .insert(SpanKey::in_module(effective_span, self.current_module_idx));
                let inner_ty = self.synthesize(&inner.0, &inner.1);
                // An empty Vec retains its element variable in the binding;
                // later pushes constrain that variable without rewriting the
                // stored type. Classify the operand after applying those
                // constraints so Vec<Task<T>> reaches the vector join path.
                let inner_ty = self.subst.resolve(&inner_ty);

                // Join one Task layer; `await` joins tasks and nothing else. A
                // `Vec<Task<T>>` joins every task in order and yields `Vec<T>`;
                // the vector and each handle in it are consumed by the join.
                match inner_ty {
                    Ty::Task(output) => {
                        if !self.reject_borrowed_consumption(&inner.0, &inner.1) {
                            self.mark_expr_moved(&inner.0, &inner.1);
                        }
                        *output
                    }
                    ref vector if vec_task_output(vector).is_some() => {
                        let output = vec_task_output(vector).expect("matched a vector of tasks");
                        if !self.reject_borrowed_consumption(&inner.0, &inner.1) {
                            self.mark_expr_moved(&inner.0, &inner.1);
                        }
                        self.make_vec_type(output, span)
                    }
                    other => {
                        self.check_await_operand(effective_expr, effective_span, &other);
                        other
                    }
                }
            }

            // PostfixTry: expr? → unwrap Result/Option
            Expr::PostfixTry(inner) => {
                let ty = self.synthesize(&inner.0, &inner.1);
                self.record_receiver_output(self.env.has_pending_defers());
                let ty = self.subst.resolve(&ty);
                if ty.as_option().is_some() || ty.as_result().is_some() {
                    self.check_propagating_actor_exit(span, ty.as_result().is_some());
                }
                // `?` on an `Option` propagates absence to an `Option` return;
                // `?` on a `Result` leaves through the failure edge.
                //
                // JUSTIFIED: a return type that is still being inferred
                // (`Ty::Var`), failed to resolve (`Ty::Error`), or names an
                // undefined type is not judged here: its own diagnostic
                // stands, and a second "`?` cannot be used here" would be a
                // false positive. Inner-type errors ("`?` requires Result or
                // Option") are reported unconditionally below.
                let current_return_type = self.current_return_type.clone();
                let return_unknown = current_return_type.as_ref().is_none_or(|ret| {
                    let r = self.subst.resolve(ret);
                    matches!(r, Ty::Var(_) | Ty::Error)
                        || matches!(&r, Ty::Named { head, .. }
                        if !head.is_actor()
                            && head.builtin().is_none()
                            && self.head_type_def(*head).is_none()
                            && !head.nominal().is_some_and(|id| {
                                self.type_aliases.contains_key(&id.declaration())
                            }))
                });
                if let Some(inner_ty) = ty.as_option() {
                    if let Some(inferred) = self.inferred_lambda.as_mut() {
                        // A closure whose edge is not yet open propagates
                        // absence until a `Result` exit opens one.
                        if self.current_failure_edge.is_none() {
                            inferred.push_option_try(span.clone());
                            return inner_ty.clone();
                        }
                        self.report_option_try_on_failing_closure(span);
                        return Ty::Error;
                    }
                    let returns_option = current_return_type
                        .as_ref()
                        .is_some_and(|ret| self.subst.resolve(ret).as_option().is_some());
                    if returns_option || return_unknown {
                        inner_ty.clone()
                    } else {
                        let ret = current_return_type
                            .as_ref()
                            .map_or(Ty::Unit, |ret| self.subst.resolve(ret));
                        self.report_error(
                            TypeErrorKind::InvalidOperation,
                            span,
                            format!(
                                "`?` cannot be used in a function returning `{ret}` to propagate \
                                 `{ty}`; absence requires an Option return"
                            ),
                        );
                        Ty::Error
                    }
                } else if let Some((ok, err)) = ty.as_result() {
                    let ok_ty = ok.clone();
                    let err_ty = err.clone();
                    if let Some(edge) = self.failure_edge_or_open() {
                        // The enclosing callable's failure edge carries the
                        // error out, converting it by the edge rule.
                        self.select_error_conversion(
                            crate::check::coerce::FailureEdge::Try,
                            &err_ty,
                            &edge,
                            span,
                        );
                        // A bad failure edge still has a known success type.
                        // Preserve it to check subsequent expressions independently.
                        ok_ty
                    } else if return_unknown {
                        ok_ty
                    } else {
                        self.report_no_failure_edge(
                            crate::check::coerce::FailureEdge::Try,
                            &err_ty,
                            span,
                        );
                        Ty::Error
                    }
                } else {
                    self.report_error(
                        TypeErrorKind::InvalidOperation,
                        span,
                        format!(
                            "`?` requires Result or Option, found `{}`",
                            ty.user_facing()
                        ),
                    );
                    Ty::Error
                }
            }

            Expr::ChainValue => self
                .chain_values
                .last()
                .map_or(Ty::Error, |context| context.ty.clone()),
            Expr::OptionalChain { receiver, body } => {
                self.check_optional_chain(receiver, body, span)
            }
            Expr::Coalesce { left, right } => self.check_local_recovery(left, right, None, span),
            Expr::Handle {
                operand,
                error,
                body,
            } => self.check_local_recovery(operand, body, Some(error), span),

            // Yield
            Expr::Yield(value) => self.synthesize_yield(value.as_deref(), span),

            // `return [expr]` in expression position. A `return` diverges, so
            // the construct itself synthesizes to `Ty::Never` (which unifies
            // with any expected type). The operand is checked against the
            // enclosing function's declared return type via the SAME shared
            // shell as statement-position `Stmt::Return`
            // (LESSONS `one-construct-one-lowering-shell`) — never against this
            // expression's expected type, so a mismatched `return` operand is
            // attributed to the return, not the surrounding expression.
            Expr::Return(value) => {
                self.check_return_operand(value.as_deref(), span);
                Ty::Never
            }
            Expr::ReturnError(value) => {
                if let Some(error) = self.failure_edge_or_open() {
                    // A leading-dot variant names a member of the function's
                    // own error type; everything else crosses the edge by the
                    // failure-edge rule.
                    let names_own_variant = match &value.0 {
                        Expr::ContextVariant(_) => true,
                        Expr::Call { function, .. } => {
                            matches!(function.0, Expr::ContextVariant(_))
                        }
                        _ => false,
                    };
                    if names_own_variant {
                        self.check_against(&value.0, &value.1, &error);
                        self.error_conversions.insert(
                            SpanKey::in_module(span, self.current_module_idx),
                            super::ErrorConversion::Same,
                        );
                    } else {
                        let value_ty = self.synthesize(&value.0, &value.1);
                        let unsized_literal = matches!(
                            self.subst.resolve(&value_ty),
                            Ty::IntLiteral { .. } | Ty::FloatLiteral(_)
                        );
                        if unsized_literal && self.subst.resolve(&error).is_numeric() {
                            // A literal into a numeric error type is the same
                            // type at the error's width, as under any
                            // annotation; an all-literal expression has no
                            // effects to repeat.
                            self.check_against(&value.0, &value.1, &error);
                            self.error_conversions.insert(
                                SpanKey::in_module(span, self.current_module_idx),
                                super::ErrorConversion::Same,
                            );
                        } else {
                            self.select_error_conversion(
                                crate::check::coerce::FailureEdge::ReturnError,
                                &value_ty,
                                &error,
                                span,
                            );
                        }
                    }
                    self.result_return_coercions.insert(
                        SpanKey::in_module(span, self.current_module_idx),
                        super::ResultReturnKind::Error,
                    );
                } else {
                    let value_ty = self.synthesize(&value.0, &value.1);
                    self.report_no_failure_edge(
                        crate::check::coerce::FailureEdge::ReturnError,
                        &value_ty,
                        span,
                    );
                }
                self.run_return_edge_defers(true);
                if self.reports_actor_state_at_exit() {
                    self.report_actor_state_holes(Some(span));
                }
                self.record_receiver_output(false);
                Ty::Never
            }

            // Index
            Expr::Index { object, index } => {
                self.synthesize_index(object, index, span, IndexContext::Read)
            }

            // Range
            Expr::Range {
                start,
                end,
                inclusive: _,
            } => {
                if start.is_none() || end.is_none() {
                    self.report_error_with_suggestions(TypeErrorKind::InvalidOperation, span,
                        "an open range requires an indexed receiver; standalone unbounded iteration is unavailable".to_string(),
                        vec!["use `values[..end]` for slicing, provide both bounds for a range value, or write an explicit `loop`".to_string()]);
                }
                self.synthesize_range(start.as_deref(), end.as_deref())
            }

            // Cast expression: `expr as Type`
            Expr::Cast {
                expr: inner,
                ty: type_expr,
            } => self.synthesize_cast(inner, type_expr, span),

            // Identity comparison: `lhs is rhs` (slice D-2).
            //
            // Allowed receivers: actors/actor refs and heap-backed
            // `Vec`/`HashMap`/`HashSet`/`bytes`.
            // Rejected with `E_IS_VALUE_TYPE`: scalars, `String`, `type
            // Foo { ... }` record declarations, `record` types, enum
            // declarations (`indirect` included), machines, tuples,
            // ranges, fn/closures.
            //
            // Result is always `bool`. Cross-class mismatches (e.g.
            // `<actor handle> is Vec<int>`) collapse into a single
            // `TypeErrorKind::Mismatch` diagnostic that requires the operands
            // share the same resolved type. Move/consumed-self semantics
            // follow the existing use-after-move rule (plan §D-D4, Q-N3).
            Expr::Is { lhs, rhs } => self.synthesize_is(lhs, rhs, span),

            _ => self.synthesize_concurrency(expr, span),
        };

        self.record_type(span, &ty);
        ty
    }

    pub(in crate::check) fn synthesize_unary_op(
        &mut self,
        op: UnaryOp,
        operand: &Spanned<Expr>,
        span: &Span,
    ) -> Ty {
        match op {
            UnaryOp::Not => {
                self.check_against(&operand.0, &operand.1, &Ty::Bool);
                Ty::Bool
            }
            UnaryOp::Negate
                if matches!(
                    operand.0,
                    Expr::Literal(Literal::Integer { .. } | Literal::Float(_))
                ) =>
            {
                let negated = Expr::Unary {
                    op,
                    operand: Box::new(operand.clone()),
                };
                self.synthesize_numeric_literal(&negated, span)
            }
            UnaryOp::Negate => {
                let ty = self.synthesize(&operand.0, &operand.1);
                let resolved = self.normalize_for_use(&ty);
                if resolved.is_unsigned()
                    || (!resolved.is_numeric()
                        && !resolved.is_duration()
                        && !matches!(resolved, Ty::Var(_))
                        && resolved != Ty::Error)
                {
                    self.report_error(
                        TypeErrorKind::InvalidOperation,
                        span,
                        format!("cannot negate type `{}`", resolved.user_facing()),
                    );
                } else if ty.has_inference_var() || resolved.is_numeric_literal() {
                    self.record_deferred_negate_check(span, &ty);
                }
                if ty.is_numeric_literal() {
                    self.numeric_operation(&[(&ty, &operand.1)], false, span)
                } else {
                    ty
                }
            }
            UnaryOp::BitNot => {
                let ty = self.synthesize(&operand.0, &operand.1);
                let resolved = self.normalize_for_use(&ty);
                if !resolved.is_integer()
                    && !matches!(resolved, Ty::Var(_))
                    && resolved != Ty::Error
                {
                    self.report_error(
                        TypeErrorKind::InvalidOperation,
                        span,
                        format!(
                            "bitwise NOT requires integer type, found `{}`",
                            resolved.user_facing()
                        ),
                    );
                }
                if ty.is_numeric_literal() {
                    self.numeric_operation(&[(&ty, &operand.1)], true, span)
                } else {
                    ty
                }
            }
            UnaryOp::RawDeref => {
                // Raw-pointer dereference is fail-closed.
                //
                // - Outside `unsafe { ... }` we emit
                //   `UnsafeOperationRequiresBlock` so the user is told to
                //   wrap the operation, matching the diagnostic that
                //   extern fn calls already produce.
                // - Inside `unsafe { ... }` we still reject with
                //   `RawPointerOpNotLowered` because the compiler has no
                //   HIR/MIR/codegen lowering for raw-pointer operations.
                //   Envelope code: `E_M5_RAW_POINTER_OP_NOT_LOWERED`.
                //
                // We still synthesize the operand so a malformed
                // sub-expression still produces a useful diagnostic.
                let _ = self.synthesize(&operand.0, &operand.1);
                if self.in_unsafe {
                    self.report_error(
                        TypeErrorKind::RawPointerOpNotLowered {
                            operation: "raw pointer dereference".to_string(),
                        },
                        span,
                        "raw pointer dereference is not lowered to HIR/MIR/codegen".to_string(),
                    );
                } else {
                    self.report_error(
                        TypeErrorKind::UnsafeOperationRequiresBlock {
                            operation: "raw pointer dereference".to_string(),
                        },
                        span,
                        "raw pointer dereference requires an `unsafe { ... }` block".to_string(),
                    );
                }
                Ty::Error
            }
        }
    }

    pub(in crate::check) fn synthesize_range(
        &mut self,
        start: Option<&Spanned<Expr>>,
        end: Option<&Spanned<Expr>>,
    ) -> Ty {
        match (start, end) {
            (Some(s), Some(e)) => self.check_binary_op(
                BinaryLeft::Operand(s),
                BinaryOp::Range,
                e,
                &(s.1.start..e.1.end),
            ),
            (Some(bound), None) | (None, Some(bound)) => {
                let bound_ty = self.synthesize(&bound.0, &bound.1);
                if self.refuse_non_integer_range_bound(&bound_ty, &bound.1) {
                    Ty::Error
                } else {
                    Ty::range(bound_ty)
                }
            }
            (None, None) => Ty::range(Ty::I64),
        }
    }

    /// Refuse a range whose bounds are not integers. An integer literal takes
    /// its type from the other bound, so the other bound is the one blamed.
    pub(in crate::check) fn refuse_non_integer_range_bounds(
        &mut self,
        start: (&Ty, &Span, Option<&Expr>),
        end: (&Ty, &Span, Option<&Expr>),
    ) -> bool {
        let (first, second) = if start.2.is_some_and(is_integer_literal) {
            (end, start)
        } else {
            (start, end)
        };
        self.refuse_non_integer_range_bound_list(&[(first.0, first.1), (second.0, second.1)])
    }

    /// A range's elements are integers. Refuse any other concrete bound type
    /// here; bounds still unresolved are re-checked once inference settles.
    pub(in crate::check) fn refuse_non_integer_range_bound(
        &mut self,
        ty: &Ty,
        span: &Span,
    ) -> bool {
        self.refuse_non_integer_range_bound_list(&[(ty, span)])
    }

    fn refuse_non_integer_range_bound_list(&mut self, bounds: &[(&Ty, &Span)]) -> bool {
        let mut pending = Vec::new();
        for &(ty, span) in bounds {
            let resolved = self.normalize_for_use(ty);
            if resolved.is_integer() || matches!(resolved, Ty::Error) {
                continue;
            }
            if resolved.has_inference_var() {
                pending.push((ty.clone(), span.clone()));
                continue;
            }
            let mut err = super::super::resolution::range_bound_type_error(&resolved, span);
            err.source_module.clone_from(&self.current_module);
            self.errors.push(err);
            return true;
        }
        if !pending.is_empty() {
            self.record_deferred_range_bound_check(pending);
        }
        false
    }

    pub(in crate::check) fn synthesize_cast(
        &mut self,
        inner: &Spanned<Expr>,
        type_expr: &Spanned<TypeExpr>,
        span: &Span,
    ) -> Ty {
        let actual = self.synthesize(&inner.0, &inner.1);
        let (target, hole_vars) = self.resolve_annotation_holes(type_expr);
        let has_target_holes = !hole_vars.is_empty();
        if has_target_holes {
            self.record_deferred_inference_holes(type_expr, "cast target type", hole_vars.clone());
            self.record_deferred_cast_check(span, &actual, &target, hole_vars);
        }
        let actual_resolved = self.normalize_for_use(&actual);
        let target_resolved = self.normalize_for_use(&target);

        if !has_target_holes && !cast_is_valid(&actual_resolved, &target_resolved) {
            self.report_error(
                TypeErrorKind::Mismatch {
                    expected: target_resolved.user_facing().to_string(),
                    actual: actual_resolved.user_facing().to_string(),
                },
                span,
                if actual_resolved.is_integer() && target_resolved == Ty::Char {
                    "integer-to-char conversion is fallible; use `.try_to_char()`".to_string()
                } else if actual_resolved == Ty::Char && target_resolved.is_integer() {
                    format!(
                        "char does not fit every `{}` value; use `.as_u32().try_to_{}()`",
                        target_resolved.user_facing(),
                        target_resolved.user_facing()
                    )
                } else {
                    format!(
                        "cannot cast `{}` to `{}`",
                        actual_resolved.user_facing(),
                        target_resolved.user_facing()
                    )
                },
            );
        }

        self.record_type(span, &target);
        target
    }

    pub(in crate::check) fn synthesize_array_repeat(
        &mut self,
        value: &Spanned<Expr>,
        count: &Spanned<Expr>,
        span: &Span,
    ) -> Ty {
        let elem_ty = self.synthesize(&value.0, &value.1);
        let count_ty = self.check_against(&count.0, &count.1, &Ty::I64);
        let resolved_count = self.subst.resolve(&count_ty);
        if !resolved_count.is_integer() && !matches!(resolved_count, Ty::Var(_)) {
            self.report_error(
                TypeErrorKind::InvalidOperation,
                &count.1,
                format!(
                    "array repeat count must be an integer, found `{}`",
                    resolved_count.user_facing()
                ),
            );
        }
        if let Expr::Literal(Literal::Integer { value, .. }) = &count.0 {
            if *value < 0 {
                self.report_error(
                    TypeErrorKind::InvalidOperation,
                    &count.1,
                    "array repeat count cannot be negative".to_string(),
                );
            }
        }
        // An array repeat copies the element into every slot, so it admits
        // exactly the element types the value class gives a copy path — the
        // same answer `xs[i]`, a range slice and cloning iteration get. A
        // trait object and a `Stream` are drop-only in the class table
        // (`CloneKind::None`), so they refuse here without a second rule.
        if let Some(blocker) = self.element_clone_blocker(&elem_ty) {
            if let Some(param) = blocker.unbounded_param() {
                let param = param.to_string();
                self.report_unbounded_param_copy(&param, "[T; N]", span);
                return self.make_vec_type(elem_ty, span);
            }
            let blocker = blocker.concrete_text();
            let resolved_elem = self.subst.resolve(&elem_ty);
            self.report_error(
                TypeErrorKind::InvalidOperation,
                span,
                format!(
                    "E_ELEMENT_NO_COPY: `[{elem}; N]` array repeat copies the element into \
                     every slot, but {blocker} has no copy operation; use an explicit loop \
                     that builds each element, or a Copy element type",
                    elem = resolved_elem.user_facing()
                ),
            );
        }
        self.make_vec_type(elem_ty, span)
    }

    /// Type one lazy recovery branch without introducing a callable boundary.
    /// The success path preserves the state after the operand; only the other
    /// path evaluates the fallback or binds the Result error.
    fn check_optional_chain(
        &mut self,
        receiver: &Spanned<Expr>,
        body: &Spanned<Expr>,
        span: &Span,
    ) -> Ty {
        let container = self.synthesize(&receiver.0, &receiver.1);
        let container = self.subst.resolve(&container);
        let Some(payload) = container.as_option().cloned() else {
            if container != Ty::Error {
                self.report_error(TypeErrorKind::InvalidOperation, &receiver.1,
                    if container.as_result().is_some() {
                        "E_OPTIONAL_CHAIN_RESULT: `?.` requires Option; propagate with `(value?).member` or recover with `handle`".to_string()
                    } else {
                        format!("E_OPTIONAL_CHAIN_NOT_OPTION: `?.` requires Option, found `{container}`; use `.`")
                    });
            }
            return Ty::Error;
        };
        let entry = self.env.ownership_snapshot();
        let place = self.expr_place(&receiver.0);
        self.chain_values
            .push(crate::check::types::ChainValueContext {
                ty: payload,
                place,
                consumed: false,
            });
        let body_ty = self.synthesize(&body.0, &body.1);
        if self.parameter_clone_kind(&body_ty) == Some(crate::CloneKind::None) {
            self.mark_expr_moved(&body.0, &body.1);
        }
        let consumes_receiver = self
            .chain_values
            .pop()
            .is_some_and(|context| context.consumed);
        if consumes_receiver {
            self.mark_expr_moved(&receiver.0, &receiver.1);
        }
        let taken = BranchArmExit {
            ownership: self.env.ownership_snapshot(),
            diverges: Self::arm_skips_join(&body_ty),
        };
        self.join_fall_through(&entry, taken, span);
        let body_ty = self.subst.resolve(&body_ty);
        let flatten = body_ty.as_option().is_some();
        self.recovery_kinds.insert(
            SpanKey::in_module(span, self.current_module_idx),
            RecoveryKind::OptionalChain {
                flatten,
                consumes_receiver,
            },
        );
        if flatten {
            body_ty
        } else {
            Ty::option(body_ty)
        }
    }

    pub(super) fn check_local_recovery(
        &mut self,
        operand: &Spanned<Expr>,
        body: &Spanned<Expr>,
        error: Option<&Spanned<Option<Ident>>>,
        span: &Span,
    ) -> Ty {
        let container = self.synthesize(&operand.0, &operand.1);
        let container = self.subst.resolve(&container);
        let scope_recovery =
            error.is_some() && matches!(operand.0, Expr::Scope { .. } | Expr::ScopeDeadline { .. });
        let (payload, error_ty) = if scope_recovery {
            Some((
                container.clone(),
                self.defs
                    .module_for_path("std.builtins")
                    .and_then(|module| self.nominal_in_module(module, Ident::new("ScopeFailure")))
                    .map_or(Ty::Error, |id| {
                        Ty::named_head(self.head_of_declaration(id), Vec::new())
                    }),
            ))
        } else if error.is_some() {
            container
                .as_result()
                .map(|(ok, err)| (ok.clone(), err.clone()))
        } else {
            container.as_option().map(|some| (some.clone(), Ty::Unit))
        }
        .unwrap_or_else(|| {
            if !matches!(container, Ty::Error) {
                self.report_error(
                    TypeErrorKind::InvalidOperation,
                    span,
                    if error.is_some() {
                        format!(
                            "`handle` requires Result, found `{}`",
                            container.user_facing()
                        )
                    } else {
                        format!(
                            "`??` requires Option, found `{}`; handle Result errors explicitly",
                            container.user_facing()
                        )
                    },
                );
            }
            (Ty::Error, Ty::Error)
        });
        let recovery_kind = if scope_recovery {
            super::RecoveryKind::Scope {
                failure_ty: ResolvedTy::from_ty(&error_ty)
                    .expect("ScopeFailure is a concrete source-defined enum"),
            }
        } else if error.is_some() {
            super::RecoveryKind::Result
        } else {
            super::RecoveryKind::Option
        };
        self.recovery_kinds.insert(
            SpanKey::in_module(span, self.current_module_idx),
            recovery_kind,
        );
        let entry = self.env.ownership_snapshot();
        self.env.push_scope();
        if let Some((Some(name), binding_span)) = error {
            self.check_shadowing(*name, binding_span);
            self.env
                .define_with_span(*name, error_ty, false, binding_span.clone());
            self.record_local_resolution(*name, binding_span);
        }
        let body_ty = if payload == Ty::Never {
            self.synthesize(&body.0, &body.1)
        } else {
            self.check_expr_with_expected(&body.0, &body.1, &payload)
        };
        let taken = BranchArmExit {
            ownership: self.env.ownership_snapshot(),
            diverges: Self::arm_skips_join(&body_ty),
        };
        self.pop_scope_with_cleanup();
        self.join_fall_through(&entry, taken, span);
        let payload = self.subst.resolve(&payload);
        if payload == Ty::Never {
            self.subst.resolve(&body_ty)
        } else {
            payload
        }
    }

    /// `Vec<elem_ty>` without the concrete-element validation `make_vec_type`
    /// performs: used to build an expectation for a spread operand, where the
    /// element type may still be an inference variable.
    pub(super) fn vec_of(elem_ty: Ty) -> Ty {
        Ty::Named {
            head: crate::TypeHead::Builtin(BuiltinType::Vec),
            args: vec![elem_ty],
        }
    }

    pub(in crate::check) fn synthesize_array_literal(
        &mut self,
        elements: &[ArrayElement],
        span: &Span,
    ) -> Ty {
        let mut elem_ty: Option<Ty> = None;
        let mut spread_span: Option<Span> = None;
        for element in elements {
            let (operand, operand_span) = element.expr();
            match element {
                ArrayElement::Value(_) => {
                    match elem_ty.clone() {
                        None => elem_ty = Some(self.synthesize(operand, operand_span)),
                        // Distinct closures and function items only meet in
                        // their erased callable type.
                        Some(current) if self.subst.resolve(&current).contains_callable() => {
                            let next = self.synthesize(operand, operand_span);
                            elem_ty =
                                Some(self.join_callable_values(&current, &next, operand_span));
                        }
                        Some(current) => {
                            self.check_against(operand, operand_span, &current);
                        }
                    }
                    self.record_value_transfer(operand, operand_span);
                }
                ArrayElement::Spread(_) => {
                    // A spread operand is a `Vec` of the literal's element
                    // type, so unifying against `Vec<T>` both infers `T` from
                    // the first spread and refuses a mismatched later one.
                    let current = elem_ty.clone().unwrap_or_else(|| Ty::Var(TypeVar::fresh()));
                    let want = Self::vec_of(current.clone());
                    self.check_against(operand, operand_span, &want);
                    elem_ty = Some(current);
                    spread_span.get_or_insert_with(|| operand_span.clone());
                }
            }
        }
        let elem_ty = elem_ty.unwrap_or_else(|| Ty::Var(TypeVar::fresh()));
        if let Some(spread_span) = spread_span {
            self.refuse_uncopyable_spread_element(&elem_ty, &spread_span);
        }
        self.make_vec_type(elem_ty, span)
    }

    pub(in crate::check) fn synthesize_map_literal(
        &mut self,
        entries: &[(Spanned<Expr>, Spanned<Expr>)],
        span: &Span,
    ) -> Ty {
        if entries.is_empty() {
            let k = TypeVar::fresh();
            let v = TypeVar::fresh();
            Ty::Named {
                head: crate::TypeHead::Builtin(BuiltinType::HashMap),
                args: vec![Ty::Var(k), Ty::Var(v)],
            }
        } else {
            let (ref ke, ref ks) = entries[0].0;
            let (ref ve, ref vs) = entries[0].1;
            let first_key_ty = self.synthesize(ke, ks);
            let first_val_ty = self.synthesize(ve, vs);
            for (k, v) in &entries[1..] {
                self.check_against(&k.0, &k.1, &first_key_ty);
                self.check_against(&v.0, &v.1, &first_val_ty);
            }
            self.validate_hashmap_key_value_types(&first_key_ty, &first_val_ty, span);
            Ty::Named {
                head: crate::TypeHead::Builtin(BuiltinType::HashMap),
                args: vec![first_key_ty, first_val_ty],
            }
        }
    }

    pub(in crate::check) fn synthesize_iflet(
        &mut self,
        conditions: &[ConditionItem],
        body: &Block,
        else_body: Option<&Spanned<Expr>>,
        span: &Span,
    ) -> Ty {
        let entry = self.env.ownership_snapshot();
        self.check_condition(conditions);
        if let Some(else_expr) = else_body {
            let [(then_ty, then_exit), (else_ty, else_exit)] = self.check_two_way_join(
                &entry,
                BranchBody::Block(body),
                true,
                BranchBody::Expr(else_expr),
                None,
            );
            self.join_branch_ownership(&entry, &[then_exit, else_exit], span);
            self.unify_branches(&then_ty, &else_ty, span)
        } else {
            let then_ty = self.check_block(body, None);
            let then_exit = BranchArmExit {
                ownership: self.env.ownership_snapshot(),
                diverges: Self::arm_skips_join(&then_ty),
            };
            self.pop_scope_with_cleanup();
            self.join_fall_through(&entry, then_exit, span);
            Ty::Unit
        }
    }

    pub(in crate::check) fn synthesize_yield(
        &mut self,
        value: Option<&Spanned<Expr>>,
        span: &Span,
    ) -> Ty {
        if !self.in_generator {
            self.report_error(
                TypeErrorKind::YieldOutsideGenerator,
                span,
                "`yield` outside of generator function".to_string(),
            );
        }
        if let Some(val_expr) = value {
            if let Some(return_ty) = &self.current_return_type {
                let resolved = self.subst.resolve(return_ty);
                let yield_ty = if let Some((yields, _)) = resolved.as_generator() {
                    yields.clone()
                } else {
                    resolved
                };
                // A failing generator yields its success payload; HIR makes
                // the item `Ok(value)`.
                let success = self
                    .current_failure_edge
                    .as_ref()
                    .and(self.subst.resolve(&yield_ty).as_result())
                    .map(|(success, _)| success.clone());
                if let Some(success) = success {
                    self.check_against(&val_expr.0, &val_expr.1, &success);
                    self.yield_ok_coercions
                        .insert(SpanKey::in_module(span, self.current_module_idx));
                } else {
                    self.check_against(&val_expr.0, &val_expr.1, &yield_ty);
                }
            } else {
                self.synthesize(&val_expr.0, &val_expr.1);
            }
        }
        Ty::Unit
    }

    pub(in crate::check) fn read_lexical_binding(
        &mut self,
        ident: Ident,
        method_input: Option<(crate::env::TypeBindingId, crate::DefId)>,
        span: &Span,
    ) -> Option<Ty> {
        let name = ident.name.as_str();
        let identity = method_input.map(|(id, _)| id);
        let shadowed = identity.is_some_and(|id| {
            self.env
                .lookup_ref(ident)
                .is_some_and(|binding| binding.id != id)
        });
        let (depth, binding) = self.env.lookup_binding_with_depth(ident, identity)?;
        let moved_projection = shadowed
            .then(|| binding.moved_places.first().cloned())
            .flatten();
        let binding_id = binding.id;
        let is_moved = binding.is_moved;
        let uninitialized_read =
            (binding.init_state == crate::env::InitState::Unassigned).then(|| {
                Self::uninitialized_read_error(name, binding, span, self.current_module.clone())
            });
        let moved_at = binding.moved_at.clone();
        let ty = binding.ty.clone();
        let def_span = binding
            .def_span
            .clone()
            .or_else(|| binding.shadow_span.clone());
        // The outermost place of an assignment target is written, not read:
        // `sock = Socket { .. }` after `sock.detach()` is the re-initialization
        // that plugs the hole, not a use of the value that left.
        let is_write_target =
            method_input.is_none() && self.place_write_depth > 0 && self.place_base_depth == 0;
        if !is_write_target {
            self.reject_crash_hook_consumed_state_read(binding_id, span);
        }
        if let Some(error) = uninitialized_read.filter(|_| !is_write_target) {
            self.errors.push(error);
        } else if is_moved && !is_write_target {
            let mut err = self.use_after_move_error(name, &ty, span);
            if let Some(moved_span) = moved_at {
                err = self
                    .with_scrutinee_take_hint(err, name, &moved_span)
                    .with_note(moved_span, "value was consumed here");
            }
            self.errors.push(err);
        }
        // A whole-value use of a partially-moved aggregate would hand a
        // second owner the storage that already moved out. Projection bases
        // are exempt (handled inside the reporter, which is the one
        // authority on that rule) and so are assignment targets, which
        // write rather than read.
        if !is_moved && !is_write_target {
            if !shadowed {
                self.report_place_use_after_move(ident, &[], span);
            } else if let Some(moved) = moved_projection {
                self.report_error(
                    TypeErrorKind::UseAfterMove,
                    span,
                    format!(
                        "cannot capture actor field `{name}` after its field `{}` was consumed",
                        moved.path.join(".")
                    ),
                );
            }
        }
        // A read inside a generator body captures into the generator frame.
        // `in_generator` covers `gen fn`, `receive gen fn` and `gen { }`,
        // and is cleared inside a nested lambda body, whose own capture
        // rule (`finish_closure_captures`) owns that boundary instead.
        if self.in_generator && !is_write_target {
            self.reject_borrowed_generator_capture(ident, span);
        }
        if self
            .lambda_capture_depth
            .is_some_and(|boundary| depth < boundary)
        {
            self.record_lexical_capture(
                binding_id,
                name,
                &ty,
                def_span,
                span,
                method_input.map(|(_, method)| method),
            );
        }
        Some(self.literal_binding_read(binding_id, &ty, span))
    }

    fn uninitialized_read_error(
        name: &str,
        binding: &crate::env::Binding,
        span: &Span,
        module: Option<String>,
    ) -> TypeError {
        let deferred_field = binding.deferred_init();
        let (kind, code, subject) = if deferred_field {
            (
                TypeErrorKind::InvalidOperation,
                "E_ACTOR_FIELD_UNINITIALIZED",
                "state field",
            )
        } else {
            (
                TypeErrorKind::LocalUninitialized,
                "E_LOCAL_UNINITIALIZED",
                "local",
            )
        };
        let mut error = TypeError::new(
            kind,
            span.clone(),
            format!("{code}: {subject} `{name}` is read before initialization; assign it first"),
        );
        error.source_module = module;
        if !deferred_field {
            error.suggestions = Self::deferred_local_suggestions(name, binding);
            error.fixes = Self::deferred_local_fixes(binding);
            if let Some(declaration) = binding.def_span.as_ref().or(binding.shadow_span.as_ref()) {
                error =
                    error.with_note(declaration.clone(), "binding declared without a value here");
            }
        }
        error
    }

    fn record_lexical_capture(
        &mut self,
        binding_id: crate::env::TypeBindingId,
        name: &str,
        ty: &Ty,
        def_span: Option<Span>,
        span: &Span,
        implicit_actor_method: Option<crate::DefId>,
    ) {
        if ty.contains_interceptor_token() {
            self.report_error(
                TypeErrorKind::InterceptEscape,
                span,
                "Call and Outcome cannot be captured by a closure".to_string(),
            );
        }
        self.lambda_captures.push(ty.clone());
        self.lambda_capture_facts.push(ClosureCaptureFact {
            implicit_actor_method,
            binding_id,
            value_candidates: IndirectCallCandidates::unknown(),
            name: name.to_string(),
            ty: ty.clone(),
            acquisition: crate::ClosureCaptureAcquisition::Snapshot,
            access: crate::ClosureCaptureAccess::Read,
            consumption: crate::ClosureCaptureConsumption::Retained,
            is_send: false,
            is_sync: false,
            use_span: span.clone(),
            def_span,
        });
    }

    pub(in crate::check) fn synthesize_identifier(
        &mut self,
        name: hew_parser::ast::Ident,
        span: &Span,
    ) -> Ty {
        self.synthesize_identifier_with_type_args(name, None, span)
    }

    #[allow(
        clippy::too_many_lines,
        reason = "single dispatch over all identifier forms (context readers, module-qualified variants, bindings, fn sigs, constructors, type aliases); splitting would fragment shared error-reporting state"
    )]
    pub(super) fn synthesize_identifier_with_type_args(
        &mut self,
        name: hew_parser::ast::Ident,
        type_args: Option<&[Spanned<TypeExpr>]>,
        span: &Span,
    ) -> Ty {
        let ident = name;
        let name = ident.name.as_str();
        if type_args.is_some() && self.env.lookup_ref(ident).is_some() {
            self.report_error(
                TypeErrorKind::InvalidOperation,
                span,
                "explicit type arguments require a function declaration, not a value binding"
                    .to_string(),
            );
            return Ty::Error;
        }
        if let Some(reader) = ExecutionContextReader::from_surface_name(name) {
            if self.in_actor_handler_context {
                return reader.ty();
            }
            self.report_error(
                TypeErrorKind::ContextReaderOutsideHandler,
                span,
                format!(
                    "context reader `{}` is only available directly inside an actor handler body; \
                     nested lambdas and ordinary functions have no in-scope execution context",
                    reader.surface_name()
                ),
            );
            return Ty::Error;
        }
        if name.starts_with('@') {
            self.report_error(
                TypeErrorKind::UndefinedVariable,
                span,
                format!(
                    "unknown context reader `{name}`; valid readers are @actor_id, \
                     @supervisor, and @trace_span"
                ),
            );
            return Ty::Error;
        }
        let Ok(canonical_lifecycle_name) =
            self.canonicalize_source_lifecycle_value_path(name, span)
        else {
            return Ty::Error;
        };
        // The lifecycle authority MINTS the canonical identity here; the
        // lexical spelling stays available for the surfaces that must split a
        // `module.Type::Variant` path into its parts. Splitting the minted
        // identity instead would read `std` as a module binding — a rendered
        // identity is never parsed back into one (rc1-F1 stage D).
        let surface_name = name;
        let name = canonical_lifecycle_name.as_deref().unwrap_or(name);
        if self.report_bare_const_scope_error(name, span) {
            return Ty::Error;
        }
        if let Some(ty) = self.constant_type(ident) {
            return ty;
        }
        // Module-qualified value constructor reference encoded as a flat
        // `Identifier("module.Type::Variant")` by `parse_dot_postfix` when no
        // call-args or brace-body follow.  Dispatch to the fail-closed
        // module-aware checker before falling through to the generic
        // "undefined variable" path, which would produce a misleading error.
        //
        // Guard: only intercept when:
        //  - the module part isn't a known binding or local type (mirrors
        //    the check_field_access guard at line 3631)
        //  - the combined "module.Type" key is NOT already in type_defs
        //    (registered module-qualified types like "lifecycle.Lifecycle"
        //    are correctly resolved by resolve_identifier_variant via the
        //    type_defs flat-key path — don't short-circuit that path)
        if let Some(dot_pos) = surface_name.find('.') {
            let candidate_module = &surface_name[..dot_pos];
            let rest = &surface_name[dot_pos + 1..];
            if let Some(colon_pos) = rest.find("::") {
                let type_name = &rest[..colon_pos];
                let variant_name = &rest[colon_pos + 2..];
                let is_binding = self.env.lookup_ref(Ident::new(candidate_module)).is_some();
                let is_known_type = self.nominal_in_scope(Ident::new(candidate_module));
                let qualified_key = format!("{candidate_module}.{type_name}");
                let qualified_in_type_defs = self.is_registered_nominal_path(&qualified_key);
                if !is_binding && is_known_type.is_none() && !qualified_in_type_defs {
                    return self.check_module_qualified_variant_ref(
                        candidate_module,
                        type_name,
                        variant_name,
                        span,
                    );
                }
            }
        }
        if let Some(ty) = self.read_lexical_binding(ident, None, span) {
            ty
        } else if self.enclosing_actor_method(ident).is_some() {
            self.report_error_with_suggestions(
                TypeErrorKind::InvalidOperation,
                span,
                format!("actor method `{name}` cannot be used as a value"),
                vec!["call it by name from the actor's own body".to_string()],
            );
            Ty::Error
        } else if let Some(declaration) = self.visible_fn_declaration(ident) {
            // Function name used as a value (e.g., variant constructor)
            if let Some(source_identity) = self
                .import_fn_name_aliases
                .get(&(
                    self.current_module.clone(),
                    self.current_module_idx,
                    name.to_string(),
                ))
                .cloned()
            {
                self.reject_wasm_native_only_function_identity(&source_identity, span);
                self.resolve_import_use(ident);
            }
            let name = self.callable_spelling(declaration).to_string();
            self.record_call_edge(&name);
            self.instantiate_function_value(declaration, type_args, span, None)
        } else if self.module_binding_in_current_file(Ident::new(surface_name)) {
            self.report_error(
                TypeErrorKind::ModuleUsedAsValue,
                span,
                format!("module `{surface_name}` cannot be used as a value"),
            );
            Ty::Error
        } else if self.scope_site().is_some_and(|site| {
            matches!(
                self.scopes.value_head(&self.env, site, ident),
                Some(scope::Resolution::Nominal(_) | scope::Resolution::Builtin(_))
            )
        }) || crate::lookup_builtin_type(surface_name).is_some()
            || crate::ty::is_reserved_type_name(surface_name)
        {
            self.report_error(
                TypeErrorKind::TypeUsedAsValue,
                span,
                format!("type `{surface_name}` cannot be used as a value"),
            );
            Ty::Error
        } else {
            self.resolve_identifier_variant(name, span)
        }
    }

    pub(super) fn synthesize_qualified_assoc(
        &mut self,
        path: &hew_parser::ast::QualifiedAssocExpr,
        span: &Span,
    ) -> Ty {
        self.resolve_type_expr(&path.base);
        let Some(member) = path.members.first() else {
            self.report_error(
                TypeErrorKind::PathMemberNotFound,
                span,
                "qualified associated path requires an item name".to_string(),
            );
            return Ty::Error;
        };
        if path.members.len() != 1 {
            self.report_error(
                TypeErrorKind::PathKindMismatch,
                span,
                "qualified associated values cannot continue through another path segment"
                    .to_string(),
            );
            return Ty::Error;
        }

        let Some(trait_id) = self.resolve_qualified_trait(&path.trait_path, *member, span) else {
            return Ty::Error;
        };
        let trait_key = self.defs.path(trait_id).to_string();
        let Some(info) = self.trait_info(trait_id).cloned() else {
            self.report_error(
                TypeErrorKind::PathMemberNotFound,
                span,
                format!("trait `{trait_key}` has no associated item `{member}`"),
            );
            return Ty::Error;
        };
        if info
            .associated_types
            .iter()
            .any(|associated| associated.name == member.name.as_str())
        {
            self.report_error(
                TypeErrorKind::PathKindMismatch,
                span,
                format!(
                    "associated item `{trait_key}.{member}` is a type and cannot be used as a value"
                ),
            );
            return Ty::Error;
        }
        if info.methods.iter().any(|method| method.name == *member) {
            self.report_error(
                TypeErrorKind::PathKindMismatch,
                span,
                format!(
                    "associated method `{trait_key}.{member}` requires method-call syntax on a value"
                ),
            );
            return Ty::Error;
        }
        self.report_error(
            TypeErrorKind::PathMemberNotFound,
            span,
            format!("trait `{trait_key}` has no associated item `{member}`"),
        );
        Ty::Error
    }

    #[allow(
        clippy::too_many_lines,
        reason = "index checking covers range slices, Vec runtime indexing, user Index impls, and dyn Index dispatch"
    )]
    pub(in crate::check) fn synthesize_index(
        &mut self,
        object: &Spanned<Expr>,
        index: &Spanned<Expr>,
        span: &Span,
        ctx: IndexContext,
    ) -> Ty {
        let obj_ty = self.synthesize(&object.0, &object.1);
        if ctx == IndexContext::AssignTarget && self.subst.resolve(&obj_ty) == Ty::String {
            self.report_error(
                TypeErrorKind::StringIndexAssign,
                span,
                "strings do not support indexed assignment; build a new string or use push"
                    .to_string(),
            );
            return Ty::Error;
        }

        // C-3 range-slice (`xs[a..b]`, `xs[a..=b]`, `xs[..b]`, `xs[a..]`,
        // `xs[..]`): when the index is a range expression, the result type
        // is `Vec<T>` (a freshly-allocated copy) for `Vec<T>` receivers.
        // Each present endpoint must check against `i64`. Open endpoints
        // contribute no constraint; MIR fills them at lowering.
        // Other receivers (`Array<T, N>`, `Slice<T>`) are not supported by
        // this slice — the checker rejects with a typed-receiver diagnostic
        // that names Vec as the only supported receiver, mirroring C-2's
        // narrow surface.
        if let Expr::Range {
            start,
            end,
            inclusive: _,
        } = &index.0
        {
            if let Some(s) = start.as_deref() {
                self.check_numeric_index(&s.0, &s.1);
            }
            if let Some(e) = end.as_deref() {
                self.check_numeric_index(&e.0, &e.1);
            }
            return match &obj_ty {
                Ty::Named {
                    head: crate::TypeHead::Builtin(BuiltinType::Vec),
                    args,
                    ..
                } if !args.is_empty() => {
                    let element = args[0].clone();
                    if self.validate_vec_slice_element_clone_type(&element, span) {
                        obj_ty.clone()
                    } else {
                        Ty::Error
                    }
                }
                // W3 collections-sugar S2: `s[a..b]` over `string` returns a
                // fresh owned `string`. Codepoint-bounds slice, O(n), panic on
                // invalid bounds. Endpoints are i64 (validated above).
                Ty::String => Ty::String,
                // W3 collections-sugar S2: `b[a..b]` over `bytes` returns a
                // refcounted `bytes` slice. Byte-bounds, O(1), panic on
                // invalid bounds. Endpoints are i64 (validated above).
                Ty::Bytes => Ty::Bytes,
                // The receiver's own error was already reported.
                Ty::Error => Ty::Error,
                _ => {
                    self.report_error(
                        TypeErrorKind::InvalidOperation,
                        span,
                        format!(
                            "cannot range-slice `{}`; range-slice syntax `xs[a..b]` is \
                             supported only for `Vec<T>`, `string`, and `bytes` receivers",
                            obj_ty.user_facing()
                        ),
                    );
                    Ty::Error
                }
            };
        }

        let resolved_obj = self.subst.resolve(&obj_ty);
        if let Some((_, child_ty)) = resolved_obj.as_supervisor_pool() {
            self.check_numeric_index(&index.0, &index.1);
            if ctx == IndexContext::AssignTarget {
                self.report_error(
                    TypeErrorKind::InvalidOperation,
                    span,
                    "supervisor pool members cannot be assigned through indexed access".to_string(),
                );
                return Ty::Error;
            }
            self.pool_accessor_sites.insert(
                SpanKey::in_module(span, self.current_module_idx),
                crate::check::types::PoolAccessor {
                    kind: crate::check::types::PoolAccessorKind::Index,
                },
            );
            return child_ty.clone();
        }
        if let Some(index_trait) = self.lang_trait(crate::LangItem::Index) {
            if let Ty::TraitObject { traits } = &resolved_obj {
                if traits
                    .iter()
                    .filter_map(|bound| bound.trait_id)
                    .any(|trait_id| self.bound_provides(trait_id, index_trait))
                {
                    if ctx == IndexContext::AssignTarget {
                        self.report_trait_index_assignment(span);
                        return Ty::Error;
                    }
                    let Some(signature) = self.record_dyn_index_method_call(traits, span) else {
                        return Ty::Error;
                    };
                    self.check_against(&index.0, &index.1, &signature.params[0].ty);
                    if matches!(signature.return_type, Ty::AssocType { .. }) {
                        self.report_error(
                            TypeErrorKind::InvalidOperation,
                            span,
                            "`[]` over `dyn Index` requires an `Output` associated-type binding"
                                .into(),
                        );
                        return Ty::Error;
                    }
                    return signature.return_type;
                }
            }
            if let Some(result) = self.check_bound_receiver_method(
                object,
                &resolved_obj,
                "at",
                &[CallArg::Positional(index.clone())],
                span,
                Some(index_trait),
            ) {
                if ctx == IndexContext::AssignTarget {
                    self.report_trait_index_assignment(span);
                    return Ty::Error;
                }
                return result;
            }
        }

        match &resolved_obj {
            // Vec keeps the existing runtime-backed indexing ABI. The std
            // `Index` impl exposes the trait surface, but MIR still owns the
            // bounds-check + hew_vec_get_T lowering and that ABI takes i64.
            //
            // Implicit index-site widening: accept a signed integer narrower
            // than i64 (i8/i16/i32) as a Vec index.  The operand widens to i64
            // at the call site; the element result type is NOT changed (LESSONS
            // `widen-operands-not-result-when-tightening-int-coercion`).
            // Publish the operand widening so HIR inserts an explicit cast
            // before the runtime bounds check.
            Ty::Named {
                head: crate::TypeHead::Builtin(BuiltinType::Vec),
                args,
                ..
            } if !args.is_empty() => {
                self.check_numeric_index(&index.0, &index.1);
                if matches!(ctx, IndexContext::Read) {
                    // D432: an element with no clone is read as a loan of the
                    // slot the vector still owns, never copied out.
                    match self.vec_iteration_element_mode(&args[0], span) {
                        Some(super::types::VecIterationMode::Borrow) => {
                            self.borrowed_element_index_reads
                                .insert(SpanKey::in_module(span, self.current_module_idx));
                        }
                        Some(super::types::VecIterationMode::Clone) => {}
                        None => return Ty::Error,
                    }
                }
                self.indexed_place_operations.insert(
                    SpanKey::in_module(span, self.current_module_idx),
                    (
                        crate::RuntimeCallFamily::Vector(crate::VecValueOp::Index),
                        crate::RuntimeCallFamily::Vector(crate::VecValueOp::Set),
                    ),
                );
                if matches!(ctx, IndexContext::AssignTarget) {
                    self.record_resolved_vec_call("set", &args[0], span);
                }
                args[0].clone()
            }
            // `m[k]` over `HashMap<K, V>` is the trait-routed `Index<K>`
            // accessor (`<HashMap<K, V> as Index>::Output = V`), mirroring
            // `v[i]` over `Vec<T>`.
            //
            // Read context (`let x = m[k]`): the TRAPPING accessor
            // (`Index::at`) — result type is the BARE value `V`. A missing key
            // aborts with `IndexOutOfBounds` (the map analogue of a `v[i]`
            // out-of-bounds trap), so there is no `Option` round-trip. No
            // resolved `.get` call is recorded here: the MIR `Index` node lowers
            // directly to the `hew_hashmap_get_clone_layout` trap choke
            // (`lower_hashmap_index_trap`). Callers who want the non-aborting
            // outcome use `m.get(k) -> Option<V>` instead.
            //
            // Write context (`m[k] = v`): the assignment-target type is the
            // bare value `V` (so the RHS checks against `V`), and the checker
            // records a `ResolvedCall` to `hew_hashmap_insert_layout` at this
            // span. The key bound is the existing `K: Hash + Eq` admission
            // contract — the same one every HashMap method call enforces.
            Ty::Named {
                head: crate::TypeHead::Builtin(BuiltinType::HashMap),
                args,
                ..
            } if args.len() == 2 => {
                let key_ty = args[0].clone();
                let val_ty = args[1].clone();
                self.check_against(&index.0, &index.1, &key_ty);
                // Enforce `K: Hash + Eq` and reject unsafe key/value element
                // types, exactly as the method-call path does — for both the
                // read (trap) and the write (insert) surfaces.
                if !self.validate_hashmap_owned_element_types(&key_ty, &val_ty, span) {
                    return Ty::Error;
                }
                // The trapping read clones the value out of its slot; the
                // write only moves one in.
                if ctx == IndexContext::Read
                    && !self.validate_collection_value_clone_type(
                        &val_ty,
                        BuiltinType::HashMap,
                        "m[k]",
                        span,
                    )
                {
                    return Ty::Error;
                }
                self.indexed_place_operations.insert(
                    SpanKey::in_module(span, self.current_module_idx),
                    (
                        crate::RuntimeCallFamily::Map(crate::runtime_call::MapValueOp::Index),
                        crate::RuntimeCallFamily::Map(crate::runtime_call::MapValueOp::Insert),
                    ),
                );
                match ctx {
                    // Trapping bare-`V` read: no `.get` resolved call; MIR's
                    // `Index` node owns the `hew_hashmap_get_clone_layout` trap
                    // lowering.
                    IndexContext::Read => val_ty,
                    // Write target: record the `hew_hashmap_insert_layout` call
                    // at the index span (the same one `m.insert(k, v)` emits).
                    IndexContext::AssignTarget => {
                        self.record_resolved_hashmap_call("insert", &key_ty, &val_ty, span);
                        val_ty
                    }
                }
            }
            // W3 collections-sugar S2: `s[i]` over `string` returns a `char`
            // at a scalar offset in O(1), fault on OOB. Index is i64. The
            // checker is authoritative; MIR will route to `hew_string_index`.
            Ty::String => {
                self.check_numeric_index(&index.0, &index.1);
                Ty::Char
            }
            // W3 collections-sugar S2: `b[i]` over `bytes` returns a `u8`
            // at byte offset, O(1), panic on OOB. Index is i64. MIR will
            // route to `hew_bytes_index`.
            Ty::Bytes => {
                self.indexed_place_operations.insert(
                    SpanKey::in_module(span, self.current_module_idx),
                    (
                        crate::RuntimeCallFamily::BytesIndex,
                        crate::RuntimeCallFamily::BytesSet,
                    ),
                );
                self.check_numeric_index(&index.0, &index.1);
                Ty::U8
            }
            Ty::Named { head, args } => {
                if self.width_dependent_receiver(&resolved_obj, "at") {
                    if let Some(trait_id) = self.lang_trait(crate::LangItem::Index) {
                        if ctx == IndexContext::AssignTarget {
                            self.report_trait_index_assignment(span);
                            return Ty::Error;
                        }
                        return self.defer_numeric_method(
                            object,
                            &resolved_obj,
                            "at",
                            &[CallArg::Positional(index.clone())],
                            crate::check::literals::methods::MethodForm::Index(trait_id),
                            span,
                        );
                    }
                }
                if let Some(index_trait) = self
                    .lang_trait(crate::LangItem::Index)
                    .filter(|index_trait| self.type_satisfies_trait(&resolved_obj, *index_trait))
                {
                    if ctx == IndexContext::AssignTarget {
                        self.report_trait_index_assignment(span);
                        return Ty::Error;
                    }
                    if let Some(result) =
                        self.check_named_index(&resolved_obj, index, index_trait, span)
                    {
                        return result;
                    }
                }

                self.check_numeric_index(&index.0, &index.1);
                // Bracket indexing via a named type's `.get()` method is no longer
                // supported. Use the explicit method call instead.
                if self.lookup_named_method_sig(*head, args, "get").is_some() {
                    self.report_error_with_suggestions(
                        TypeErrorKind::InvalidOperation,
                        span,
                        format!(
                            "cannot index into `{}` with `[]`; use `.get(k)` instead",
                            resolved_obj.user_facing()
                        ),
                        vec![format!("use `.get(k)` on `{}`", resolved_obj.user_facing())],
                    );
                } else {
                    self.report_error(
                        TypeErrorKind::InvalidOperation,
                        span,
                        format!("cannot index into `{}`", resolved_obj.user_facing()),
                    );
                }
                Ty::Error
            }
            Ty::Array(elem, length) => {
                // A literal index is known now, so a fixed array's length
                // refuses it here rather than at run time.
                if let Some(value) = Self::literal_integer_value(&index.0) {
                    let length = i128::from(*length);
                    if value < 0 || value >= length {
                        let valid = if length == 0 {
                            "it has no elements".to_string()
                        } else {
                            format!("its indexes are 0 to {}", length - 1)
                        };
                        self.report_error(
                            TypeErrorKind::InvalidOperation,
                            &index.1,
                            format!(
                                "index {value} is out of range for `{}`; {valid}",
                                resolved_obj.user_facing(),
                            ),
                        );
                    }
                }
                self.indexed_place_operations.insert(
                    SpanKey::in_module(span, self.current_module_idx),
                    (
                        crate::RuntimeCallFamily::Array(crate::runtime_call::ArrayValueOp::Index),
                        crate::RuntimeCallFamily::Array(crate::runtime_call::ArrayValueOp::Set),
                    ),
                );
                self.check_numeric_index(&index.0, &index.1);
                if matches!(ctx, IndexContext::Read) {
                    match self.vec_iteration_element_mode(elem, span) {
                        Some(super::types::VecIterationMode::Borrow) => {
                            self.borrowed_element_index_reads
                                .insert(SpanKey::in_module(span, self.current_module_idx));
                        }
                        Some(super::types::VecIterationMode::Clone) => {}
                        None => return Ty::Error,
                    }
                }
                (**elem).clone()
            }
            Ty::Slice(elem) => {
                self.check_numeric_index(&index.0, &index.1);
                (**elem).clone()
            }
            other => {
                self.check_numeric_index(&index.0, &index.1);
                if *other != Ty::Error {
                    self.report_error(
                        TypeErrorKind::InvalidOperation,
                        span,
                        format!("cannot index into `{}`", other.user_facing()),
                    );
                }
                Ty::Error
            }
        }
    }

    fn report_trait_index_assignment(&mut self, span: &Span) {
        self.report_error(
            TypeErrorKind::InvalidOperation,
            span,
            "`Index.at` returns a value and does not support indexed assignment".into(),
        );
    }

    /// Type-check an arithmetic operation where at least one operand is `duration` or `instant`.
    ///
    /// Supported operations:
    /// - `duration +/- duration → duration`
    /// - `duration % duration → duration`
    /// - `duration * int → duration`, `int * duration → duration`
    /// - `duration / int → duration`
    /// - `duration / duration → i64` (ratio)
    /// - `instant + duration → instant` (advance a point in time)
    /// - `duration + instant → instant` (commutative advance)
    pub(in crate::check) fn check_duration_arithmetic(
        &mut self,
        op: BinaryOp,
        left: &Ty,
        right: &Ty,
        span: &Span,
    ) -> Ty {
        if let Some(ty) = duration_arithmetic_result(op, left, right) {
            return ty;
        }
        self.report_error(
            TypeErrorKind::InvalidOperation,
            span,
            format!(
                "cannot apply `{op}` to `{}` and `{}`",
                left.user_facing(),
                right.user_facing()
            ),
        );
        Ty::Error
    }

    /// Check if an expression is typically used for side effects (not for its return value).
    pub(in crate::check) fn record_type(&mut self, span: &Span, ty: &Ty) {
        if ty.contains_interceptor_token()
            && !matches!(ty, Ty::Named { head, .. }
            if *head == crate::KnownDecl::Call.head() || *head == crate::KnownDecl::Outcome.head())
        {
            self.report_error(
                TypeErrorKind::InterceptEscape,
                span,
                "Call and Outcome cannot be stored in another value".to_string(),
            );
        }
        let key = SpanKey::in_module(span, self.current_module_idx);
        self.expr_type_source_modules
            .insert(key.clone(), self.current_module.clone());
        self.expr_types.insert(key, ty.clone());
        if matches!(
            ty,
            Ty::Named { .. } | Ty::Tuple(_) | Ty::Array(..) | Ty::Closure { .. }
        ) {
            self.record_generic_requirement(
                super::super::types::GenericRequirementKind::ResourceClose,
                ty,
                span,
            );
        }
    }

    /// Type-check `lhs is rhs` (identity comparison, slice D-2).
    ///
    /// See the doc comment on the `Expr::Is` arm in [`Self::synthesize_inner`]
    /// for the allowance set, rejection rules, and cross-class behaviour.
    ///
    /// Always returns `Ty::Bool` (even after reporting errors); the operator
    /// is total at the type level so downstream uses (`if (a is b) { ... }`)
    /// don't double-poison.
    pub(super) fn synthesize_is(
        &mut self,
        lhs: &Spanned<Expr>,
        rhs: &Spanned<Expr>,
        span: &Span,
    ) -> Ty {
        let lhs_ty = self.synthesize(&lhs.0, &lhs.1);
        if let Some(rhs_ty) = self.resolve_is_type_pattern(&rhs.0) {
            return self.synthesize_is_type_pattern(lhs, &lhs_ty, rhs, &rhs_ty, span);
        }
        let rhs_ty = self.synthesize(&rhs.0, &rhs.1);
        let lhs_resolved = self.subst.resolve(&lhs_ty);
        let rhs_resolved = self.subst.resolve(&rhs_ty);

        // Don't double-report when either side is already poisoned by an
        // upstream diagnostic (`Ty::Error`). The operator still produces
        // `bool` so enclosing expressions see a stable type.
        if matches!(lhs_resolved, Ty::Error) || matches!(rhs_resolved, Ty::Error) {
            return Ty::Bool;
        }

        // An operand still under inference cannot be decided here, and it must
        // not be abandoned either: a closure's parameter types are fresh
        // variables while its body is checked and only settle when a call site
        // unifies them, so `let same = |a, b| a is b;` used to escape
        // `is_identity_capable` entirely and die in the codegen front on the
        // span-less `IdentityCompare lhs must be a pointer or integer value`.
        // Record the obligation and re-run the same decision once inference
        // has settled (`report_unresolved_inference_holes`) — #3134.
        if matches!(lhs_resolved, Ty::Var(_)) || matches!(rhs_resolved, Ty::Var(_)) {
            let key = SpanKey::in_module(span, self.current_module_idx);
            let check = DeferredIsCheck {
                span: span.clone(),
                lhs_span: lhs.1.clone(),
                lhs_ty,
                rhs_span: rhs.1.clone(),
                rhs_ty,
                source_module: self.current_diagnostic_source_module(),
            };
            self.deferred_is_checks.insert(key, check);
            return Ty::Bool;
        }

        for (kind, span, message) in
            self.is_value_form_diagnostics(&lhs.1, &lhs_resolved, &rhs.1, &rhs_resolved, span)
        {
            self.report_error(kind, &span, message);
        }

        Ty::Bool
    }
}

/// The result of `left op right` when either side is a `duration`, an
/// `instant` or a `timestamp`, or `None` when the operation does not apply.
pub(in crate::check) fn duration_arithmetic_result(
    op: BinaryOp,
    left: &Ty,
    right: &Ty,
) -> Option<Ty> {
    Some(match (left, right, op) {
        // duration +/- duration → duration, duration % duration → duration
        (Ty::Duration, Ty::Duration, BinaryOp::Add | BinaryOp::Subtract | BinaryOp::Modulo) => {
            Ty::Duration
        }
        // duration * int → duration, int * duration → duration
        (Ty::Duration, r, BinaryOp::Multiply) if r.is_integer() => Ty::Duration,
        (l, Ty::Duration, BinaryOp::Multiply) if l.is_integer() => Ty::Duration,
        // duration / int → duration
        (Ty::Duration, r, BinaryOp::Divide) if r.is_integer() => Ty::Duration,
        // duration / duration → i64 (ratio)
        (Ty::Duration, Ty::Duration, BinaryOp::Divide) => Ty::I64,
        // A wall-clock moment is advanced only by a duration. Its
        // difference is checked against the existing duration range.
        (l, Ty::Duration, BinaryOp::Add | BinaryOp::Subtract) if l.is_timestamp() => left.clone(),
        (Ty::Duration, r, BinaryOp::Add) if r.is_timestamp() => right.clone(),
        (l, r, BinaryOp::Subtract) if l.is_timestamp() && r.is_timestamp() => Ty::Duration,
        // instant +/- duration → instant, duration + instant → instant
        (l, Ty::Duration, BinaryOp::Add | BinaryOp::Subtract) if l.is_instant() => left.clone(),
        (Ty::Duration, r, BinaryOp::Add) if r.is_instant() => right.clone(),
        // instant - instant → duration (the elapsed gap between two points).
        // Not commutative: `duration - instant` has no meaning.
        (l, r, BinaryOp::Subtract) if l.is_instant() && r.is_instant() => Ty::Duration,
        _ => return None,
    })
}
