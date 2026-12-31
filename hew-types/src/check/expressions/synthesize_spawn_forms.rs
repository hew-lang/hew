//! Checker methods grouped by responsibility: synthesize spawn forms.
//! Split from `expressions.rs`: checker methods, part 1 of 5.
#![allow(
    unused_imports,
    redundant_imports,
    clippy::wildcard_imports,
    reason = "chunk files share the parent module's import header"
)]
use super::super::branch_join::BranchArmExit;
use super::super::coerce::{cast_is_valid, common_integer_type, common_numeric_type};
#[allow(
    clippy::wildcard_imports,
    reason = "submodules mirror the legacy check namespace during the split"
)]
use super::super::*;
use super::*;
use crate::check::types::{
    DeferredIsCheck, GenericCallEdge, GenericCallee, GenericFnInstantiationSite,
    GenericRequirement, PendingInstantiation, SpawnKey, SpawnSlot,
};
use crate::env::{PlaceConflict, PlacePath};
use crate::BuiltinType;
use hew_parser::ast::FieldLabel;
use std::collections::VecDeque;

#[derive(Clone, Copy)]
pub(in crate::check) struct StructInitSite<'a> {
    pub path: &'a hew_parser::ast::Path,
    pub field_labels: &'a [hew_parser::ast::FieldLabel],
    pub span: &'a Span,
}

impl Checker {
    /// A resource destructor owns its receiver and may transfer one field to
    /// the external release operation. Close-body cleanup retains every field
    /// it does not move out. This exception is deliberately narrower than an
    /// arbitrary consuming method: it requires the registered inherent
    /// `close(consume self)` contract and the lexical receiver binding.
    pub(super) fn resource_close_owns_self_field(&self, root: &str, parent: &Ty) -> bool {
        if root != "self" {
            return false;
        }
        let Some(current_method) = self
            .checking_signature()
            .and_then(|signature| signature.impl_method.as_ref())
            .map(|method| method.declaration)
        else {
            return false;
        };
        let Ty::Named { head, .. } = parent else {
            return false;
        };
        head.nominal()
            .and_then(|id| self.resource_close.get(&id).copied())
            .is_some_and(|close| close == current_method)
    }

    pub(in crate::check) fn check_field_access(
        &mut self,
        object: &Spanned<Expr>,
        field: &str,
        field_span: Option<&Span>,
        span: &Span,
    ) -> Ty {
        self.check_field_access_with_type_args(object, field, field_span, None, span)
    }

    #[expect(
        clippy::too_many_lines,
        reason = "field access handles many type variants"
    )]
    pub(super) fn check_field_access_with_type_args(
        &mut self,
        object: &Spanned<Expr>,
        field: &str,
        field_span: Option<&Span>,
        type_args: Option<&[Spanned<TypeExpr>]>,
        span: &Span,
    ) -> Ty {
        if type_args.is_some()
            && matches!(&object.0, Expr::Ident(name) if self.env.lookup_ref(*name).is_some())
        {
            self.report_error(
                TypeErrorKind::CallableTypeArguments,
                span,
                "remove the type arguments from this value field. Only a function declaration accepts them"
                    .to_string(),
            );
            return Ty::Error;
        }

        // `self.count` is the receiver spelling of the actor state binding
        // `count`. Delegate to the bare-name shell so the read gets the same
        // type, the same use-after-move reporting, and the same HIR binding
        // reference the bare spelling gets at this site.
        if let Some(state_field) = self.actor_self_state_field(&object.0, field) {
            self.record_actor_self_state_field(span);
            return self.synthesize_identifier(state_field, span);
        }
        if self.is_actor_self_receiver(&object.0) {
            let similar = crate::error::find_similar(
                field,
                self.current_actor_fields.iter().map(|f| f.name.as_str()),
            );
            self.report_error_with_suggestions_at(
                TypeErrorKind::UndefinedField,
                span,
                field_span,
                format!("actor state has no field `{field}`"),
                similar,
            );
            return Ty::Error;
        }
        if let Some(head) = self.resolve_dotted_type_head(object, field) {
            if let Some(result) = self.dispatch_dotted_type_member(
                &head,
                field,
                &DottedTypeMemberUse::Reference { span, type_args },
            ) {
                self.note_import_use_of_expr_head(&object.0);
                return result;
            }
            // A missing state or variant on a resolved type is not a
            // request to load the type as a value. Retain its type for
            // recovery so later contextual events still have a receiver.
            let receiver = head.receiver_type(Vec::new());
            if let Ty::Named { head: owner, .. } = &receiver {
                if let Some(td) = self.head_type_def(*owner) {
                    if matches!(td.kind, TypeDefKind::Machine | TypeDefKind::Enum)
                        && !td.variants.contains_key(field)
                        && !td.variants.is_empty()
                    {
                        let similar = crate::error::find_similar(
                            field,
                            td.variants.keys().map(String::as_str),
                        );
                        let kind = if td.kind == TypeDefKind::Machine {
                            "state"
                        } else {
                            "variant"
                        };
                        let concrete = td.type_params.is_empty();
                        self.report_error_with_suggestions_at(
                            TypeErrorKind::PathMemberNotFound,
                            span,
                            field_span,
                            format!(
                                "type `{}` has no {kind} `{field}`",
                                crate::error::source_path(&head.canonical_type)
                            ),
                            similar,
                        );
                        return if concrete { receiver } else { Ty::Error };
                    }
                }
            }
        }

        // Dotted type members were dispatched from the canonical head above.
        // Remaining identifiers are ordinary value projections or unresolved
        // names and continue through the existing diagnostics.

        // Dotted module-qualified unit constructor:
        // `module.Type.Variant`. The parser represents this as nested field
        // access, but neither `module` nor `module.Type` is a runtime value.
        // Resolve the complete constructor before synthesizing the inner
        // projection so it shares the exact export and variant authority of
        // the existing `module.Type::Variant` surface.
        if let Expr::FieldAccess {
            object: module,
            field: type_name,
        } = &object.0
        {
            if let Expr::Ident(module_short) = &module.0 {
                if self.module_binding_in_current_file(*module_short)
                    && self.env.lookup_ref(*module_short).is_none()
                {
                    let constructor = format!("{module_short}.{}::{}", type_name.0, field);
                    return self.synthesize_identifier(Ident::new(&constructor), span);
                }
            }
        }

        // Pre-dispatch: module-qualified value-constructor reference, e.g.
        // `m.Type::Variant` (unit or tuple-naked).  This must run BEFORE
        // `synthesize(object)` because `module` is not bound in `self.env`
        // — without the early dispatch the synthesize call would emit the
        // leaky "undefined variable `module`" diagnostic.
        //
        // Mirrors the `module_fn_exports` guard pattern at
        // `check_method_call` (methods.rs).  Gated on:
        //   - object is a bare `Expr::Ident`
        //   - `field` contains `::` (the type-variant separator)
        //   - the identifier is neither a value binding nor a known type
        // The neither-binding-nor-type guard preserves all existing
        // field-on-value access semantics — only shapes that could only be a
        // module-qualified reference take the new path.  Nested-module paths
        // (`a.b.Type::Variant`) are out of scope for v0.5.
        if let Expr::Ident(name) = &object.0 {
            if let Some(pos) = field.find("::") {
                let receiver_is_binding = self.env.lookup_ref(*name).is_some();
                let receiver_is_known_type = self.nominal_in_scope(*name);
                if !receiver_is_binding && receiver_is_known_type.is_none() {
                    let type_name = &field[..pos];
                    let variant_name = &field[pos + 2..];
                    return self.check_module_qualified_variant_ref(
                        name.name.as_str(),
                        type_name,
                        variant_name,
                        span,
                    );
                }
            }
        }

        // Module-qualified function references are selected before treating a module as a value.
        if let Expr::Ident(name) = &object.0 {
            if !field.contains("::") {
                let receiver_is_binding = self.env.lookup_ref(*name).is_some();
                let receiver_is_known_type = self.nominal_in_scope(*name);
                if !receiver_is_binding && receiver_is_known_type.is_none() {
                    let lexical_key = format!("{name}.{field}");
                    let qualified_key = self
                        .module_import_bindings
                        .get(&(
                            self.current_module.clone(),
                            self.current_module_idx,
                            name.to_string(),
                        ))
                        .map_or_else(|| lexical_key.clone(), |owner| format!("{owner}.{field}"));
                    if self.module_binding_in_current_file(*name) {
                        let owner = self.canonical_module_import_owner(*name);
                        let declaration = self
                            .defs
                            .module_for_path(&owner)
                            .and_then(|module| self.fn_in_module(module, Ident::new(field)));
                        if declaration.is_some_and(|id| !self.check_declaration_visible(id, span)) {
                            return Ty::Error;
                        }
                        if let Some(declaration) =
                            declaration.filter(|id| self.fn_sigs.contains_key(id))
                        {
                            self.resolve_import_use(*name);
                            self.reject_wasm_native_only_module_function(
                                name.name.as_str(),
                                field,
                                span,
                            );
                            self.record_call_edge(&qualified_key);
                            return self.instantiate_function_value(
                                self.defs.callable(declaration),
                                type_args,
                                span,
                                None,
                            );
                        }
                        let similar = self.similar_module_members(name.name.as_str(), field);
                        if self
                            .resolve_module_type(name.name.as_str(), field)
                            .is_some()
                        {
                            self.report_error(
                                TypeErrorKind::PathKindMismatch,
                                span,
                                format!("module member `{name}.{field}` is a type, not a value"),
                            );
                            return Ty::Error;
                        }
                        self.report_error_with_suggestions_at(
                            TypeErrorKind::PathMemberNotFound,
                            span,
                            field_span,
                            format!("module `{name}` has no exported value `{field}`"),
                            similar,
                        );
                        return Ty::Error;
                    }
                }
            }
        }

        // The object is the BASE of this projection, not a whole-value use of
        // itself: `h.other` stays legal after `h.sock` moved out.
        self.place_base_depth += 1;
        let obj_ty = self.synthesize(&object.0, &object.1);
        self.place_base_depth -= 1;
        // Reading this projection after it (or storage under it) was consumed
        // is a use-after-move. Assignment targets are exempt: the outermost
        // target place is written, not read.
        if self.place_write_depth == 0 || self.place_base_depth > 0 {
            if let Some((root, mut path)) = self.expr_place(&object.0) {
                path.push(field.to_string());
                self.report_place_use_after_move(root, &path, span);
            }
        }
        let resolved = self.normalize_for_use(&obj_ty);
        if matches!(resolved, Ty::Var(_)) {
            return self.defer_numeric_field(&resolved, field, field_span, span);
        }
        self.field_of_resolved_value(&resolved, field, field_span, span)
    }

    /// An actor handle exposes handlers, never state: another actor's fields
    /// are read by asking it. Name the handler to call when one has the field's
    /// name, and otherwise show the handler that would return the field.
    fn report_actor_state_read_through_handle(
        &mut self,
        handle: &Ty,
        head: &crate::TypeHead,
        field: &str,
        field_span: Option<&Span>,
        span: &Span,
    ) {
        let actor = head.registry_key().to_string();
        let definition = self.head_type_def(*head).cloned();
        let handler = self
            .actor_member(*head, field, crate::DeclarationKind::ActorReceive)
            .is_some();
        let state = definition
            .as_ref()
            .and_then(|definition| definition.fields.get(field).cloned());
        let (message, help) = if handler {
            (
                format!("`{field}` is a handler of actor `{actor}`, not a field"),
                format!("call it with parentheses, `.{field}(...)`; the call returns a `Result`"),
            )
        } else if let Some(field_ty) = state {
            (
                format!("cannot read state field `{field}` of actor `{actor}` through its handle"),
                format!(
                    "an actor's state is private to its own handlers; add one that returns it, \
                     such as `receive fn {field}() -> {} {{ {field} }}`, and call that",
                    field_ty.user_facing()
                ),
            )
        } else {
            // A near-miss of a state field is still a field the caller cannot
            // read here, so only handler spellings are offered.
            let similar = self.similar_methods(handle, field);
            self.report_error_with_suggestions_at(
                TypeErrorKind::UndefinedField,
                span,
                field_span,
                format!("actor `{actor}` has no handler or field `{field}`"),
                similar,
            );
            return;
        };
        self.report_error_with_spelling_suggestions(
            TypeErrorKind::UndefinedField,
            span,
            None,
            message,
            Vec::new(),
            vec![help],
        );
    }

    #[allow(
        clippy::too_many_lines,
        reason = "supplies tuple, builtin, nominal and supervisor field semantics"
    )]
    pub(in crate::check) fn field_of_resolved_value(
        &mut self,
        resolved: &Ty,
        field: &str,
        field_span: Option<&Span>,
        span: &Span,
    ) -> Ty {
        if let Some((_, member)) = self.interceptor_view_field(resolved, field) {
            return member.to_ty();
        }

        if self.reject_sealed_delivery_access(resolved, span) {
            return Ty::Error;
        }
        match resolved {
            // `Range<T>` exposes its bounds as `start`/`end`. It carries no
            // `TypeDef` (it is a compiler builtin, not a user declaration), so
            // the two fields resolve straight from the type's own argument
            // instead of the `type_defs` table the generic `Named` arm below
            // reads from. Any other field name falls through to that arm,
            // finds no `TypeDef` for `Range`, and reports `UndefinedField`
            // exactly as before.
            Ty::Named {
                head: crate::TypeHead::Builtin(BuiltinType::Range),
                args,
                ..
            } if args.len() == 1 && matches!(field, "start" | "end") => args[0].clone(),
            // A type parameter is never the nominal that shares its spelling
            // (R6): it has no fields to project.
            Ty::Named {
                head: crate::TypeHead::Param(param),
                ..
            } => {
                self.report_error(
                    TypeErrorKind::UndefinedField,
                    span,
                    format!(
                        "cannot access field `{field}` on type parameter `{}`",
                        param.spelling
                    ),
                );
                Ty::Error
            }
            Ty::Named { head, args } => {
                if head.builtin() == Some(BuiltinType::Timestamp)
                    && !self.checking_canonical_stdlib_source("std.builtins")
                {
                    self.report_error(
                        TypeErrorKind::TimestampFields,
                        span,
                        "timestamp fields are private; use `.unix_parts()` or an explicit Unix-unit conversion".to_string(),
                    );
                    return Ty::Error;
                }
                if !self.check_record_field_visible(*head, field, field_span.unwrap_or(span)) {
                    return Ty::Error;
                }
                let name = head.registry_key();
                // A role retains the child's complete type after substituting
                // the owning supervisor's concrete arguments.
                if let Some(Ty::Named {
                    head: sup_head,
                    args: sup_args,
                }) = resolved.as_local_actor_ref()
                {
                    if let Some(children) = self
                        .supervisor_children
                        .get(sup_head.registry_key())
                        .cloned()
                    {
                        if let Some((index, child)) = children
                            .iter()
                            .enumerate()
                            .find(|(_, child)| child.name == field)
                        {
                            let kind = child.kind;
                            let parameters = self
                                .head_type_def(*sup_head)
                                .map_or_else(Vec::new, |definition| definition.type_params.clone());
                            let substitution = parameters
                                .into_iter()
                                .zip(sup_args.iter().cloned())
                                .collect();
                            let child_ty = child.ty.substitute_type_params_parallel(&substitution);
                            if let Ty::Named { head, args } = &child_ty {
                                self.enforce_head_instantiation_bounds(*head, args, span);
                            }
                            self.supervisor_child_slots.insert(
                                SpanKey::in_module(span, self.current_module_idx),
                                super::types::ChildSlot {
                                    kind,
                                    index: u32::try_from(index)
                                        .expect("supervisor child count exceeds u32"),
                                    child_ty: child_ty.user_facing().to_string(),
                                    child_name: child.name.clone(),
                                    supervisor: sup_head.registry_key().to_string(),
                                },
                            );
                            if kind == ChildKind::Set {
                                return Ty::children(child_ty);
                            }
                            return child_ty;
                        }
                        let names = children.iter().map(|child| child.name.as_str());
                        let similar = crate::error::find_similar(field, names);
                        self.report_error_with_suggestions_at(
                            TypeErrorKind::UndefinedField,
                            span,
                            field_span,
                            format!(
                                "supervisor `{}` has no child named `{field}`",
                                sup_head.registry_key()
                            ),
                            similar,
                        );
                        return Ty::Error;
                    }
                }
                if head.is_actor() {
                    self.report_actor_state_read_through_handle(
                        resolved, head, field, field_span, span,
                    );
                    return Ty::Error;
                }
                if let Some(td) = self.head_type_def(*head).cloned() {
                    if let Some(field_ty) = td.fields.get(field) {
                        // Substitute generic type params with concrete args in
                        // parallel so a swap instantiation like `Pair<B, A>` does
                        // not alias: sequential A→B then B→A would produce A again.
                        let subst_map: HashMap<crate::ParamHead, Ty> = td
                            .type_params
                            .iter()
                            .zip(args.iter())
                            .map(|(p, a)| (*p, a.clone()))
                            .collect();
                        field_ty.substitute_type_params_parallel(&subst_map)
                    } else {
                        let similar =
                            crate::error::find_similar(field, td.fields.keys().map(String::as_str));
                        self.report_error_with_suggestions_at(
                            TypeErrorKind::UndefinedField,
                            span,
                            field_span,
                            format!("no field `{field}` on type `{name}`"),
                            similar,
                        );
                        Ty::Error
                    }
                } else {
                    self.report_missing_field(resolved, field, span, field_span);
                    Ty::Error
                }
            }
            Ty::Tuple(elems) => {
                // Tuple field access by index: t.0, t.1. The parser admits an
                // index only as plain decimal digits, so a field that is all
                // digits and does not fit a `usize` is out of range too.
                match field.parse::<usize>() {
                    Ok(idx) if idx < elems.len() => elems[idx].clone(),
                    _ if field.bytes().all(|b| b.is_ascii_digit()) => {
                        self.report_error(
                            TypeErrorKind::UndefinedField,
                            span,
                            format!("tuple index {field} out of range (len {})", elems.len()),
                        );
                        Ty::Error
                    }
                    _ => {
                        self.report_error(
                            TypeErrorKind::UndefinedField,
                            span,
                            format!(
                                "no field `{field}` on tuple `{}`; a tuple's elements are \
                                 read by position, such as `.0`",
                                resolved.user_facing()
                            ),
                        );
                        Ty::Error
                    }
                }
            }
            _ => {
                if *resolved != Ty::Error {
                    self.report_missing_field(resolved, field, span, field_span);
                }
                Ty::Error
            }
        }
    }

    #[expect(
        clippy::too_many_lines,
        reason = "coordinates match arm ownership, guards, contextual waits and generator Send"
    )]
    pub(in crate::check) fn check_match_expr(
        &mut self,
        scrutinee_ty: &Ty,
        scrutinee: &Spanned<Expr>,
        arms: &[MatchArm],
        span: &Span,
        expected: Option<&Ty>,
    ) -> Ty {
        if arms.is_empty() {
            let resolved = self.normalize_for_use(scrutinee_ty);
            if self.is_uninhabited(&resolved) {
                return Ty::Never;
            }
            if resolved != Ty::Error {
                self.report_error(
                    TypeErrorKind::NonExhaustiveMatch,
                    span,
                    format!(
                        "an empty match cannot cover inhabited type `{}`",
                        resolved.user_facing()
                    ),
                );
            }
            return Ty::Error;
        }

        let scrutinee_place = self.expr_place(&scrutinee.0);
        let scrutinee_loan = self.reads_affine_loan(&scrutinee.0, &scrutinee.1);
        self.record_scrutinee_take(
            scrutinee,
            scrutinee_ty,
            scrutinee_loan,
            arms.iter().map(|arm| &arm.pattern),
        );
        // If the enclosing context supplies a concrete expected type (e.g. the
        // function's declared return type), pre-seed result_ty so every arm body
        // is checked with check_against rather than having the first arm's
        // synthesized type (which defaults literals to i64) propagate to later arms.
        let resolved_expected = expected.map(|ty| self.subst.resolve(ty));
        let mut result_ty: Option<Ty> = match &resolved_expected {
            Some(ty) if !matches!(ty, Ty::Var(_) | Ty::Error) => Some(ty.clone()),
            _ => None,
        };
        // Exactly one arm BODY runs, so each body starts from the ownership
        // state at the match's entry rather than from whatever the previous arm
        // left behind, and the state after the match is the union over the arms
        // that actually reach the join.
        //
        // Guards are not bodies. A guard runs whenever its pattern matched and
        // every earlier arm did not, so guard N and body N+1 both execute on one
        // path. Guards therefore thread through a running fall-through state —
        // the same treatment an `else if` chain's conditions get — and each body
        // starts from the fall-through its own guard produced.
        //
        // A guard that DIVERGES is the exception, and it cuts both ways. A later
        // arm is reached only when this arm's pattern failed, and then the guard
        // never ran at all — so a diverging guard contributes nothing to the
        // fall-through. Its own body is unreachable for the same reason, so the
        // body's exit must stay out of the join no matter what the body does.
        //
        // An arm whose value is a contextual variant (`.None`, `.Err(e)`) takes
        // the match's type from the arms that have one. Until a typed
        // arm has been checked, such an arm's pattern and guard run in source
        // order but its body waits, with its scope suspended, and is checked
        // against the join of the typed arms after the loop.
        let ownership_entry = self.env.ownership_snapshot();
        let mut fall_through = ownership_entry.clone();
        let mut arm_exits = Vec::with_capacity(arms.len());
        let mut waiting = Vec::new();
        for arm in arms {
            self.env.push_scope();
            self.env.restore_ownership(&fall_through);
            self.bind_scrutinee_pattern(
                &arm.pattern,
                scrutinee_ty,
                false,
                scrutinee_place.clone(),
                scrutinee_loan,
            );
            self.record_arm_resolution(&arm.pattern.0, &arm.pattern.1, scrutinee_ty);
            self.record_pattern_value_sources(&arm.pattern, scrutinee_ty, scrutinee);
            self.record_pattern_discard_cleanups(
                &arm.pattern,
                scrutinee_ty,
                scrutinee,
                scrutinee_loan,
            );

            let mut guard_diverges = false;
            if let Some((guard, gs)) = &arm.guard {
                // Pattern bindings borrow during candidate testing. Their
                // field transfers happen only after the guard selects this
                // arm, so a declined candidate cannot move the source.
                let pattern_entry = fall_through.clone();
                let selected_pattern = self.env.ownership_snapshot();
                self.env.restore_ownership(&fall_through);
                let guard_held = self.enter_generator_cursor(&scrutinee.1);
                let guard_ty = self.check_against(guard, gs, &Ty::Bool);
                self.exit_generator_cursor_if(guard_held);
                if Self::arm_skips_join(&guard_ty) {
                    guard_diverges = true;
                    // Rewind the guard's consumes: neither the unreachable body
                    // below nor any later arm ever observes them.
                    self.env.restore_ownership(&fall_through);
                } else {
                    // The guard ran and returned false; later arms see its state.
                    fall_through = self.env.ownership_snapshot();
                    self.env
                        .apply_pattern_moves(&pattern_entry, &selected_pattern);
                }
            }

            if result_ty.is_none() && self.expr_needs_context(&arm.body) {
                let start = self.env.ownership_snapshot();
                waiting.push((arm, self.env.suspend_scope(), start, guard_diverges));
                continue;
            }
            self.check_match_arm_body(
                arm,
                (scrutinee_ty, scrutinee, scrutinee_loan),
                guard_diverges,
                &mut result_ty,
                resolved_expected.as_ref(),
                &mut arm_exits,
                span,
            );
            self.pop_scope_with_cleanup();
        }
        for (arm, scope, start, guard_diverges) in waiting {
            self.env.resume_scope(scope);
            self.env.restore_ownership(&start);
            self.check_match_arm_body(
                arm,
                (scrutinee_ty, scrutinee, scrutinee_loan),
                guard_diverges,
                &mut result_ty,
                resolved_expected.as_ref(),
                &mut arm_exits,
                span,
            );
            self.pop_scope_with_cleanup();
        }
        self.join_branch_ownership(&ownership_entry, &arm_exits, span);
        // Exhaustiveness check for enums/Option/Result
        self.check_exhaustiveness(scrutinee_ty, arms, span);

        // If every arm diverges, the match itself diverges. An arm that
        // reaches the join with no type had its error reported already, so a
        // join with no typed arm is an error too, and later checks stay quiet.
        if arm_exits.iter().all(|arm| arm.diverges) {
            Ty::Never
        } else {
            result_ty.unwrap_or(Ty::Error)
        }
    }

    /// Check one arm body against the match's type so far, record its exit and
    /// fold its type into the join.
    #[expect(
        clippy::too_many_arguments,
        reason = "shared immediate and deferred match-arm body checking"
    )]
    fn check_match_arm_body(
        &mut self,
        arm: &MatchArm,
        (scrutinee_ty, scrutinee, scrutinee_loan): (&Ty, &Spanned<Expr>, bool),
        guard_diverges: bool,
        result_ty: &mut Option<Ty>,
        resolved_expected: Option<&Ty>,
        arm_exits: &mut Vec<BranchArmExit>,
        span: &Span,
    ) {
        let cursors = self.generator_cursor_depth();
        self.enter_generator_pattern_discards(
            &arm.pattern,
            scrutinee_ty,
            scrutinee,
            scrutinee_loan,
        );
        let arm_ty = if let Some(expected) = result_ty.as_ref() {
            if expected.contains_callable() && resolved_expected.is_none() {
                self.synthesize(&arm.body.0, &arm.body.1)
            } else {
                self.check_expr_with_expected(&arm.body.0, &arm.body.1, expected)
            }
        } else {
            self.synthesize(&arm.body.0, &arm.body.1)
        };
        self.truncate_generator_cursors(cursors);
        self.record_value_transfer(&arm.body.0, &arm.body.1);
        arm_exits.push(BranchArmExit {
            ownership: self.env.ownership_snapshot(),
            diverges: guard_diverges || Self::arm_skips_join(&arm_ty),
        });
        // Skip Never/Error when setting the expected type — diverging arms
        // (return, panic, break) shouldn't constrain the match result type.
        if !matches!(arm_ty, Ty::Never | Ty::Error) {
            *result_ty = Some(if let Some(previous) = result_ty.take() {
                // Contextual arms have already been checked against this
                // contract. Only inferred joins need a common capability set.
                if resolved_expected.is_none_or(|ty| matches!(ty, Ty::Var(_) | Ty::Error))
                    && (previous.contains_callable() || arm_ty.contains_callable())
                {
                    self.unify_branches(&previous, &arm_ty, span)
                } else {
                    previous
                }
            } else {
                arm_ty
            });
        }
    }

    /// Check a `select`. Every source is prepared before dispatch, so sources
    /// thread in order; exactly one body runs, so each body starts from the
    /// state after the sources. Like `check_match_expr`, a concrete expected
    /// type seeds the result so every body (the timer arm included) is
    /// checked against it, and a body that needs context (`.None`) waits for
    /// a typed body when there is none.
    pub(in crate::check) fn check_select_expr(
        &mut self,
        arms: &[hew_parser::ast::SelectArm],
        timeout: Option<&hew_parser::ast::TimeoutClause>,
        span: &Span,
        expected: Option<&Ty>,
    ) -> Ty {
        if arms.is_empty() && timeout.is_none() {
            self.report_error(
                TypeErrorKind::SelectArm,
                span,
                "add at least one source arm or an `after` timer arm to the empty `select`"
                    .to_string(),
            );
            return Ty::Error;
        }
        let prepared_depth = self.prepared_inputs.len();
        // Only the BODIES of a select are alternatives. Every arm's source is
        // prepared before dispatch chooses a winner — all the asks are issued,
        // all the receivers polled — so the sources run on one execution, in
        // order, and handing the same affine value to two of them is a real
        // double transfer. They thread sequentially; the same goes for the
        // timeout duration, which arms the deadline before any arm fires.
        let mut source_tys = Vec::with_capacity(arms.len());
        let mut sources = Vec::with_capacity(arms.len());
        for arm in arms {
            self.env.push_scope();
            let (ty, source) = self.synthesize_select_source(&arm.source.0, &arm.source.1);
            if matches!(source, Some(super::CheckedSelectSource::TaskAwait { .. })) {
                if let Some((root, path)) = self.expr_place(&arm.source.0) {
                    if let Some(binding) = self.env.lookup_ref(root) {
                        self.prepared_inputs.push(super::types::PreparedInput {
                            binding: binding.id,
                            path: path.clone(),
                            span: arm.source.1.clone(),
                            access: super::types::PreparedAccess::Task,
                        });
                    }
                    // A timer win leaves a whole-task arm's task running; the
                    // scope-exit lint reports it if nothing else joins it.
                    if timeout.is_some() && path.is_empty() {
                        self.env.note_timed_select_task(root, &arm.source.1);
                    }
                }
            }
            source_tys.push(ty);
            sources.push(source);
            self.pop_scope_with_cleanup();
        }
        if let Some(checked) = sources.iter().cloned().collect::<Option<Vec<_>>>() {
            self.select_sources
                .insert(SpanKey::in_module(span, self.current_module_idx), checked);
        }
        if let Some(tc) = timeout {
            self.check_against(&tc.duration.0, &tc.duration.1, &Ty::Duration);
        }
        self.settle_prepared_inputs(prepared_depth);

        let resolved_expected = expected.map(|ty| self.subst.resolve(ty));
        let mut result_ty: Option<Ty> = match &resolved_expected {
            Some(ty) if !matches!(ty, Ty::Var(_) | Ty::Error) => Some(ty.clone()),
            _ => None,
        };
        // Dispatch happens here: from this state exactly one body runs.
        let entry = self.env.ownership_snapshot();
        let mut arm_exits = Vec::with_capacity(arms.len() + 1);
        let mut waiting = Vec::new();
        for ((arm, source_ty), source) in arms.iter().zip(&source_tys).zip(&sources) {
            self.env.push_scope();
            self.env.restore_ownership(&entry);
            if matches!(source, Some(super::CheckedSelectSource::TaskAwait { .. })) {
                self.mark_expr_moved(&arm.source.0, &arm.source.1);
            }
            self.bind_pattern(&arm.binding.0, source_ty, false, &arm.binding.1);
            self.require_irrefutable_binding(&arm.binding, source_ty, "select");
            if result_ty.is_none() && self.expr_needs_context(&arm.body) {
                let start = self.env.ownership_snapshot();
                waiting.push((arm, self.env.suspend_scope(), start));
                continue;
            }
            self.check_select_body(&arm.body, &mut result_ty, &mut arm_exits);
            self.pop_scope_with_cleanup();
        }
        if let Some(tc) = timeout {
            self.env.restore_ownership(&entry);
            self.check_select_body(&tc.body, &mut result_ty, &mut arm_exits);
        }
        for (arm, scope, start) in waiting {
            self.env.resume_scope(scope);
            self.env.restore_ownership(&start);
            self.check_select_body(&arm.body, &mut result_ty, &mut arm_exits);
            self.pop_scope_with_cleanup();
        }
        self.join_branch_ownership(&entry, &arm_exits, span);
        // No typed body: `!` only when every body diverges; otherwise each
        // body already reported its error, and `Error` keeps uses quiet.
        result_ty.unwrap_or_else(|| {
            if arm_exits.iter().all(|exit| exit.diverges) {
                Ty::Never
            } else {
                Ty::Error
            }
        })
    }

    /// Check one `select` body against the select's type so far, record its
    /// exit and fold its type into the result.
    fn check_select_body(
        &mut self,
        body: &Spanned<Expr>,
        result_ty: &mut Option<Ty>,
        arm_exits: &mut Vec<BranchArmExit>,
    ) {
        let body_ty = if let Some(expected) = result_ty.as_ref() {
            self.check_expr_with_expected(&body.0, &body.1, expected)
        } else {
            self.synthesize(&body.0, &body.1)
        };
        arm_exits.push(BranchArmExit {
            ownership: self.env.ownership_snapshot(),
            diverges: Self::arm_skips_join(&body_ty),
        });
        // Diverging bodies (return, panic, break) do not constrain the result.
        if result_ty.is_none() && !matches!(body_ty, Ty::Never | Ty::Error) {
            *result_ty = Some(body_ty);
        }
    }

    #[expect(
        clippy::too_many_arguments,
        reason = "lambda checking combines contextual inference with capture analysis"
    )]
    pub(in crate::check) fn check_lambda(
        &mut self,
        is_move: bool,
        type_params: Option<&[TypeParam]>,
        params: &[LambdaParam],
        return_type: Option<&Spanned<TypeExpr>>,
        body: &Spanned<Expr>,
        expected: Option<&Ty>,
        span: &Span,
        is_actor_body: bool,
        is_fork_body: bool,
    ) -> Ty {
        let key = SpanKey::in_module(span, self.current_module_idx);
        if self.in_generator && self.current_actor_type.is_some() {
            self.record_generator_callback(span);
        }
        let owner = super::effects::EffectBody::Closure(key.clone());
        // The body that makes the closure owns it. A `fork` block's body
        // shares the closure's span, so record the owner before entering.
        self.record_expression_owner(&key);
        if is_fork_body {
            self.effect_graph.constrained_closures.insert(owner.clone());
        }
        if is_fork_body || is_actor_body {
            self.record_constructed_effect_body(&owner);
        }
        self.effect_graph.bodies.entry(owner.clone()).or_default();
        let capture_owner = self.current_callable_declaration();
        let previous = self.effect_graph.current_body.replace(owner);
        let result = self.check_lambda_body(
            is_move,
            type_params,
            params,
            return_type,
            body,
            expected,
            span,
            is_actor_body,
            is_fork_body,
            capture_owner,
        );
        self.record_task_return(body);
        self.effect_graph.current_body = previous;
        result
    }

    #[expect(
        clippy::too_many_arguments,
        clippy::too_many_lines,
        reason = "lambda checking combines contextual inference with capture analysis"
    )]
    pub(super) fn check_lambda_body(
        &mut self,
        is_move: bool,
        type_params: Option<&[TypeParam]>,
        params: &[LambdaParam],
        return_type: Option<&Spanned<TypeExpr>>,
        body: &Spanned<Expr>,
        expected: Option<&Ty>,
        span: &Span,
        is_actor_body: bool,
        is_fork_body: bool,
        capture_owner: Option<crate::DefId>,
    ) -> Ty {
        let body_environment = self.env.closure_environment();
        let outer_environment = std::mem::replace(&mut self.env, body_environment);
        // Save/restore capture tracking state for nested lambdas
        let prev_capture_depth = self.lambda_capture_depth;
        let prev_captures = std::mem::take(&mut self.lambda_captures);
        let prev_capture_facts = std::mem::take(&mut self.lambda_capture_facts);
        let prev_capture_takes = std::mem::take(&mut self.capture_takes);
        // A task body runs once, and so does a closure whose destination calls
        // it at most once.
        let runs_once = is_fork_body
            || expected.is_some_and(|expected| {
                self.subst
                    .resolve(expected)
                    .callable_signature()
                    .is_some_and(|(capabilities, _, _)| {
                        capabilities.call == crate::CallableCallMode::Once
                    })
            });
        let prev_actor_handler_context = self.in_actor_handler_context;
        self.in_actor_handler_context = false;
        // A lambda body does not inherit the lexical task scope it is written
        // inside: the closure may run after the scope has joined, so `fork`
        // statements inside it have no spawn context.
        let prev_task_scope_depth = self.task_scope_depth;
        self.task_scope_depth = 0;
        let prev_in_lambda_actor_body = self.in_lambda_actor_body;
        // Set is_actor_body for the duration of this lambda's body; nested fn-closures
        // are called with is_actor_body=false, so they get false regardless of the outer flag.
        self.in_lambda_actor_body = is_actor_body;

        // Record the scope depth BEFORE pushing the lambda scope — any variable
        // found below this depth during body checking is a capture.
        let capture_depth = self.env.depth();
        self.lambda_capture_depth = Some(capture_depth);

        // Contextual universal binders are fresh rigid parameters of this
        // literal. They never alias the destination's binder identities or
        // introduce its private parameter names into the lexical scope.
        let contextual_parameters = match expected {
            Some(Ty::GenericCallable { parameters, .. }) => parameters
                .iter()
                .enumerate()
                .map(|(index, _)| TypeParam {
                    name: Ident::new(&format!("T{index}")),
                    span: 0..0,
                    bounds: Vec::new(),
                })
                .collect::<Vec<_>>(),
            _ => Vec::new(),
        };
        let written = type_params.unwrap_or(&contextual_parameters);
        let generic_parameters =
            self.declare_callable_parameters(written, span, crate::DeclarationKind::Closure);
        self.generic_ctx.push(
            generic_parameters
                .iter()
                .filter(|_| type_params.is_some())
                .map(|parameter| (parameter.spelling.to_string(), Ty::param(*parameter)))
                .collect(),
        );
        let contextual = Self::contextual_closure_signature(expected, &generic_parameters);
        let written_parameters = type_params.map(<[TypeParam]>::to_vec);
        let generic_bounds = if type_params.is_some() {
            self.collect_type_param_bounds(written_parameters.as_ref(), None, &mut Vec::new())
        } else {
            contextual
                .as_ref()
                .map_or_else(ParamBounds::default, |signature| signature.bounds.clone())
        };
        let expected = contextual
            .as_ref()
            .map(|signature| (signature.params.as_slice(), &signature.return_type));
        // The body is checked as the closure's own declaration, so the
        // enclosing signature's bounds (an impl's `T: Display`, a trait
        // default's `where Self: ..`) stay in scope as a frame.
        let enclosing_bounds = self
            .checking_signature()
            .map_or_else(ParamBounds::default, |signature| signature.bounds.clone());
        self.current_type_param_bounds.push(enclosing_bounds);
        self.current_type_param_bounds.push(generic_bounds.clone());
        let previous_function = self.current_function.clone();
        let owner = self.declare_callable_owner(span, crate::DeclarationKind::Closure);
        let key = self.defs.path(owner).to_string();
        self.insert_fn_sig(
            owner,
            FnSig {
                type_params: generic_parameters.clone(),
                bounds: generic_bounds.clone(),
                ..FnSig::default()
            },
        );
        self.record_call_edge(&key);
        self.current_function = Some(key);
        if let Some(enclosing) = self.current_callable_declaration() {
            self.enclosing_bodies.insert(owner, enclosing);
        }
        let previous_declaration = self.checking_declaration.replace(owner);

        self.env.push_scope();
        let prev_in_generator = self.in_generator;
        self.in_generator = false;

        // Check arity mismatch: lambda parameter count must match expected function type
        let wrong_arity = expected
            .as_ref()
            .is_some_and(|(expected_params, _)| params.len() != expected_params.len());
        if let Some((expected_params, _)) = expected.as_ref().filter(|_| wrong_arity) {
            let count = |n: usize| format!("{n} parameter{}", if n == 1 { "" } else { "s" });
            self.report_error(
                TypeErrorKind::ArityMismatch,
                span,
                format!(
                    "this closure has {}, but one with {} is expected here",
                    count(params.len()),
                    count(expected_params.len())
                ),
            );
        }

        let mut param_tys = Vec::new();
        for (i, p) in params.iter().enumerate() {
            let ty = if let Some(annotation) = &p.ty {
                let (annotated_ty, hole_vars) = self.resolve_annotation_holes(annotation);
                let annotated_ty = self.callback_parameter(annotated_ty, &annotation.1, false);
                // Unify the annotated type against the expected param type regardless
                // of whether the annotation contains holes.  The holes path (deferred
                // inference) is orthogonal: a fully-concrete annotation (`|x: i64|`)
                // must still be rejected when the expected param type is `bool`.
                if let Some((expected_params, _)) = &expected {
                    if let Some(expected_ty) = expected_params.get(i) {
                        self.expect_type(&expected_ty.ty, &annotated_ty, &annotation.1);
                    }
                }
                if !hole_vars.is_empty() {
                    self.record_deferred_inference_holes(
                        annotation,
                        format!("lambda parameter `{}`", p.name),
                        hole_vars,
                    );
                }
                self.subst.resolve(&annotated_ty)
            } else if let Some((expected_params, _)) = &expected {
                expected_params.get(i).map_or_else(
                    || Ty::Var(TypeVar::fresh()),
                    |parameter| parameter.ty.clone(),
                )
            } else {
                Ty::Var(TypeVar::fresh())
            };
            self.check_shadowing(p.name, &p.name_span);
            self.env
                .define_param_with_span(p.name, ty.clone(), false, p.name_span.clone());
            let ownership = p
                .ownership
                .or_else(|| {
                    expected
                        .as_ref()
                        .and_then(|(parameters, _)| parameters.get(i))
                        .map(|parameter| parameter.ownership)
                })
                .unwrap_or_default();
            self.env
                .set_parameter_consume(p.name, ownership == crate::ParameterOwnership::Consume);
            self.record_local_resolution(p.name, &p.name_span);
            self.record_callable_formal_candidate(p.name);
            param_tys.push(crate::CallableParameter { ty, ownership });
        }

        // Save enclosing return type and install the lambda's own return type so
        // that PostfixTry (`?`) context checks see the lambda's return type,
        // not the outer function's.
        let prev_return_type = self.current_return_type.take();
        let previous_defer = self.deferred_body.take();
        // A closure body is its own function: `break` and `continue` inside it
        // cannot reach a loop that encloses the closure literal.
        let previous_loop_depth = std::mem::take(&mut self.loop_depth);
        let previous_loop_labels = std::mem::take(&mut self.loop_labels);
        let prev_failure_edge = self.current_failure_edge.take();

        let previous_inferred = self.inferred_lambda.take();
        let prev_failure_edge_inferred = std::mem::replace(&mut self.failure_edge_inferred, false);
        let exits = crate::check::callables::FailureExits::of(body);
        let ret_ty = if let Some(annotation) = return_type {
            let (expected_ret, hole_vars) = self.resolve_annotation_holes(annotation);
            // Unify the annotated return type against the contextual expected return
            // type regardless of holes — same rationale as annotated param types above.
            if let Some((_, contextual_ret)) = expected {
                self.expect_type(contextual_ret, &expected_ret, &annotation.1);
            }
            if !hole_vars.is_empty() {
                self.record_deferred_inference_holes(annotation, "lambda return type", hole_vars);
            }
            self.current_return_type = Some(expected_ret.clone());
            // Guard: do not pre-seed body with Ty::Error (unresolvable annotation).
            // Synthesize instead so internal body errors are still reported.
            let resolved_ret = self.subst.resolve(&expected_ret);
            self.current_failure_edge =
                crate::check::items::failure_edge(Some(annotation), &resolved_ret);
            if matches!(resolved_ret, Ty::Error) {
                self.synthesize(&body.0, &body.1);
            } else if let Some((success, _)) = self
                .current_failure_edge
                .as_ref()
                .and(resolved_ret.as_result())
            {
                let success = success.clone();
                self.check_failing_lambda_body(body, &success);
            } else {
                self.check_against(&body.0, &body.1, &expected_ret);
            }
            self.subst.resolve(&expected_ret)
        } else if let Some(result) = expected
            .and_then(|(_, expected_ret)| self.expected_lambda_failure_return(expected_ret, exits))
        {
            self.check_expected_failing_lambda(body, &result)
        } else if let Some((_, expected_ret)) = expected.filter(|(_, expected_ret)| {
            !exits.any() || !matches!(self.subst.resolve(expected_ret), Ty::Var(_))
        }) {
            self.current_return_type = Some(expected_ret.clone());
            self.check_against(&body.0, &body.1, expected_ret);
            expected_ret.clone()
        } else {
            // An open return infers: a `Result` exit opens the failure edge,
            // an `Option` `?` propagates absence.
            let ret = self.infer_lambda_result(body);
            if let Some((_, expected_ret)) = expected {
                self.expect_type(expected_ret, &ret, &body.1);
            }
            ret
        };
        self.inferred_lambda = previous_inferred;
        self.record_value_transfer(&body.0, &body.1);

        self.current_return_type = prev_return_type;
        self.deferred_body = previous_defer;
        self.loop_depth = previous_loop_depth;
        self.loop_labels = previous_loop_labels;
        self.current_failure_edge = prev_failure_edge;
        self.failure_edge_inferred = prev_failure_edge_inferred;
        self.in_actor_handler_context = prev_actor_handler_context;
        self.task_scope_depth = prev_task_scope_depth;
        self.in_generator = prev_in_generator;
        self.pop_scope_with_cleanup();
        let reaches_end = self
            .expr_types
            .get(&SpanKey::in_module(&body.1, self.current_module_idx))
            .is_none_or(|ty| !Self::arm_skips_join(ty));
        if self.in_lambda_actor_body && reaches_end {
            self.report_actor_state_holes(None);
        }
        self.in_lambda_actor_body = prev_in_lambda_actor_body;

        let signature = self
            .fn_sigs
            .get_mut(&owner)
            .expect("closure signature was registered");
        signature.params.clone_from(&param_tys);
        signature.return_type = ret_ty.clone();
        self.current_function = previous_function;
        self.checking_declaration = previous_declaration;
        self.current_type_param_bounds.pop();
        self.current_type_param_bounds.pop();
        self.generic_ctx.pop();

        if let Some(owner) = self.effect_graph.current_body.clone() {
            let formals = params
                .iter()
                .filter_map(|param| {
                    match self.scopes.resolutions().get(&SpanKey::in_module(
                        &param.name_span,
                        self.current_module_idx,
                    )) {
                        Some(super::scope::Resolution::Local(id)) => Some(*id),
                        _ => None,
                    }
                })
                .collect();
            self.callable_formals.insert(owner, formals);
        }

        // Rigid per-invocation parameters cannot escape into the environment's
        // shared storage type, even when that storage started as an open hole.
        let escaped = outer_environment.visible_bindings().any(|binding| {
            Self::ty_mentions_type_params(&self.subst.resolve(&binding.ty), &generic_parameters)
        });
        if escaped {
            self.report_error_with_suggestions(TypeErrorKind::InferenceFailed, span,
                "a generic closure cannot store its per-invocation type in a captured binding".to_string(),
                vec!["give the captured storage one fixed type, or create it inside the closure body".to_string()]);
        }
        let body_environment = std::mem::replace(&mut self.env, outer_environment);
        self.env.merge_closure_reads(&body_environment);
        let raw_capture_facts = std::mem::take(&mut self.lambda_capture_facts);
        let capture_takes = std::mem::replace(&mut self.capture_takes, prev_capture_takes);
        // Acquisition happens in the enclosing scope, not in the new closure.
        self.lambda_capture_depth = prev_capture_depth;
        let mut capture_facts = self.finish_closure_captures(
            raw_capture_facts,
            &body_environment,
            is_move,
            span,
            is_fork_body,
            capture_owner,
        );
        self.settle_capture_takes(&mut capture_facts, capture_takes, runs_once, capture_owner);
        let capabilities = self.closure_capabilities(&capture_facts);
        self.record_once_capture_cleanup(
            SpanKey::in_module(span, self.current_module_idx),
            &capture_facts,
        );
        self.closure_capture_facts.insert(
            SpanKey::in_module(span, self.current_module_idx),
            capture_facts.clone(),
        );

        // The callable payload and its guarantees come from the same resolved captures.
        let mut captures: Vec<Ty> = capture_facts.iter().map(|fact| fact.ty.clone()).collect();
        // The private lexical snapshot is immutable, cloneable and Send.
        if self.in_metadata_scope {
            captures.push(Ty::Bytes);
        }

        self.lambda_captures = prev_captures;
        self.lambda_capture_facts = prev_capture_facts;
        if let Some(depth) = prev_capture_depth {
            for fact in &capture_facts {
                let name = self
                    .env
                    .binding_name_by_id(fact.binding_id)
                    .map(|(name, _)| *name);
                if name
                    .and_then(|name| {
                        self.env
                            .lookup_binding_with_depth(name, Some(fact.binding_id))
                    })
                    .is_some_and(|(binding_depth, _)| binding_depth < depth)
                {
                    self.lambda_capture_facts.push(fact.clone());
                }
            }
        }

        // Every literal has a concrete environment type, including an empty one.
        // Callable guarantees do not erase the identity needed by HIR and SIR.
        if wrong_arity {
            return Ty::Error;
        }
        let callable = Ty::Closure {
            capabilities,
            params: param_tys,
            ret: Box::new(ret_ty),
            captures,
            identity: super::effects::EffectBody::Closure(SpanKey::in_module(
                span,
                self.current_module_idx,
            )),
        };
        if generic_parameters.is_empty() {
            callable
        } else {
            Ty::GenericCallable {
                parameters: self.callable_type_parameters(&generic_parameters, &generic_bounds),
                callable: Box::new(callable),
            }
        }
    }

    /// A qualified associated record constructor names a type, rather than
    /// evaluating its target as a value. Once projection selects a concrete
    /// declaration, the ordinary record constructor owns field validation.
    pub(super) fn check_record_init_suffix(
        &mut self,
        target: &Spanned<Expr>,
        fields: &[(Ident, Spanned<Expr>)],
        base: Option<&Spanned<Expr>>,
        span: &Span,
    ) -> Ty {
        let Expr::QualifiedAssoc(associated) = &target.0 else {
            let _ = self.synthesize(&target.0, &target.1);
            self.report_error(
                TypeErrorKind::PathKindMismatch,
                &target.1,
                "a record initializer requires a type declaration".to_string(),
            );
            return Ty::Error;
        };
        let projection = TypeExpr::QualifiedAssocPath(associated.clone());
        let written_ty = self.resolve_type_expr(&(projection, target.1.clone()));
        let target_ty = self.normalize_for_use(&written_ty);
        if target_ty == Ty::Error {
            return Ty::Error;
        }
        let Ty::Named { head, .. } = &target_ty else {
            self.report_error(
                TypeErrorKind::PathKindMismatch,
                &target.1,
                format!(
                    "record initializer requires a concrete record type; `{}` has no known fields",
                    target_ty.user_facing()
                ),
            );
            return Ty::Error;
        };
        let Some(nominal) = head.nominal() else {
            self.report_error(
                TypeErrorKind::PathKindMismatch,
                &target.1,
                "record initializer requires a concrete record declaration".to_string(),
            );
            return Ty::Error;
        };
        let name = self.defs.path(nominal.declaration()).to_string();
        let path = hew_parser::ast::Path::single(Ident::new(&name), target.1.clone());
        let constructed = self.check_struct_init(
            &name,
            Some(scope::Resolution::Nominal(nominal)),
            fields,
            None,
            base,
            StructInitSite {
                span,
                path: &path,
                field_labels: &[],
            },
        );
        self.expect_type(&target_ty, &constructed, span);
        target_ty
    }

    #[expect(
        clippy::too_many_lines,
        reason = "struct and enum-variant initialization share one exact-owner diagnostic path"
    )]
    pub(in crate::check) fn check_struct_init(
        &mut self,
        name: &str,
        resolution: Option<super::super::scope::Resolution>,
        fields: &[(Ident, Spanned<Expr>)],
        type_args: Option<&[Spanned<TypeExpr>]>,
        base: Option<&Spanned<Expr>>,
        site: StructInitSite<'_>,
    ) -> Ty {
        let span = site.span;
        let name_span = site
            .path
            .segments
            .as_slice()
            .first()
            .filter(|_| site.path.segments.len() == 1)
            .map(|segment| &segment.1);

        let resolved = matches!(
            resolution,
            Some(
                super::super::scope::Resolution::Nominal(_)
                    | super::super::scope::Resolution::Variant(_, _)
            )
        );
        // Every field is initialized exactly once: a base supplies the fields
        // the literal does not name, and naming one twice leaves no reading
        // that says which value wins.
        let mut named: HashSet<&str> = HashSet::default();
        for (field_name, (_, field_span)) in fields {
            if !named.insert(field_name.name.as_str()) {
                self.report_error(
                    TypeErrorKind::DuplicateField,
                    field_span,
                    format!("record literal names field `{field_name}` more than once"),
                );
            }
        }

        // Expression-position struct variants use the final dotted surface
        // (`Type.Variant { ... }`). Normalize that spelling only after the
        // owner has been selected by checker authority: a lexical nominal
        // binding for `Type.Variant`, or the exact export table for
        // `module.Type.Variant`. The resulting registry key retains the full
        // declaration owner and never scans by final segment.
        let in_lexical_scope = |surface: &str| {
            self.scope_site().is_none()
                || self.local_type_defs.contains(surface)
                || self.source_type_defs.contains(surface)
                || self.published_bare_type_qualified(surface).is_some()
                || crate::lookup_builtin_type(surface).is_some()
                || builtin_named_type(surface).is_some()
        };
        let dotted_struct_variant = if resolved || name.contains("::") {
            None
        } else {
            let segments = name.split('.').collect::<Vec<_>>();
            match segments.as_slice() {
                [surface_machine, "Event", variant]
                    if self.env.lookup_ref(Ident::new(surface_machine)).is_none()
                        && in_lexical_scope(surface_machine) =>
                {
                    self.source_nominal_declaration(surface_machine)
                        .and_then(|machine| self.defs.lookup_path(&machine))
                        .and_then(|machine| {
                            self.defs.member_of_kind(
                                machine,
                                hew_parser::ast::sym::EVENT,
                                crate::DeclarationKind::MachineEventType,
                            )
                        })
                        .and_then(|event| {
                            let path = self.defs.path(event);
                            self.type_defs
                                .get(&crate::NominalId::of_declaration(event))
                                .filter(|type_def| {
                                    matches!(
                                        type_def.variants.get(*variant),
                                        Some(VariantDef::Struct(_))
                                    )
                                })
                                .map(|_| format!("{path}::{variant}"))
                        })
                }
                [module_short, surface_machine, "Event", variant]
                    if self.env.lookup_ref(Ident::new(module_short)).is_none()
                        && self
                            .resolve_module_type(module_short, surface_machine)
                            .is_some() =>
                {
                    let machine = format!(
                        "{}.{surface_machine}",
                        self.canonical_module_import_owner(Ident::new(module_short))
                    );
                    self.defs
                        .lookup_path(&machine)
                        .and_then(|machine| {
                            self.defs.member_of_kind(
                                machine,
                                hew_parser::ast::sym::EVENT,
                                crate::DeclarationKind::MachineEventType,
                            )
                        })
                        .and_then(|event| {
                            let path = self.defs.path(event);
                            self.type_defs
                                .get(&crate::NominalId::of_declaration(event))
                                .filter(|type_def| {
                                    matches!(
                                        type_def.variants.get(*variant),
                                        Some(VariantDef::Struct(_))
                                    )
                                })
                                .map(|_| format!("{path}::{variant}"))
                        })
                }
                [surface_type, variant]
                    if self.env.lookup_ref(Ident::new(surface_type)).is_none()
                        && in_lexical_scope(surface_type) =>
                {
                    self.source_nominal_declaration(surface_type)
                        .and_then(|canonical_type| {
                            let id = self.nominal_at_path(&canonical_type)?;
                            self.type_defs
                                .get(&id)
                                .filter(|type_def| {
                                    matches!(
                                        type_def.variants.get(*variant),
                                        Some(VariantDef::Struct(_))
                                    )
                                })
                                .map(|_| format!("{canonical_type}::{variant}"))
                        })
                }
                [module_short, surface_type, variant]
                    if self.env.lookup_ref(Ident::new(module_short)).is_none() =>
                {
                    self.resolve_module_variant(module_short, surface_type, variant)
                        .filter(|(_, variant_def)| matches!(variant_def, VariantDef::Struct(_)))
                        .map(|_| {
                            format!(
                                "{}.{surface_type}::{variant}",
                                self.canonical_module_import_owner(Ident::new(module_short))
                            )
                        })
                }
                _ => None,
            }
        };
        // A plain record constructor uses the two-segment `module.Type`
        // surface, which overlaps syntactically with a local
        // `Type.StructVariant`. Give the proven local variant above first
        // refusal, then resolve a lexical module binding through the same
        // export table as annotation-position qualified types. The lexical
        // alias is never a nominal identity: carry the declaration's full
        // source owner into the shared record-initializer path.
        let module_record_name = if !resolved
            && dotted_struct_variant.is_none()
            && !name.contains("::")
        {
            let segments = name.split('.').collect::<Vec<_>>();
            match segments.as_slice() {
                [module_short, type_name]
                    if self.env.lookup_ref(Ident::new(module_short)).is_none()
                        && self.module_binding_in_current_file(Ident::new(module_short)) =>
                {
                    let Some(_) = self.resolve_module_type(module_short, type_name) else {
                        let similar = self
                            .module_type_exports_for_binding(module_short)
                            .map(|set| {
                                crate::error::find_similar(
                                    type_name,
                                    set.iter().map(String::as_str),
                                )
                            })
                            .unwrap_or_default();
                        self.report_error_with_suggestions_at(
                            TypeErrorKind::UndefinedType,
                            span,
                            name_span,
                            format!("module `{module_short}` has no exported type `{type_name}`"),
                            similar,
                        );
                        return Ty::Error;
                    };
                    Some(format!(
                        "{}.{type_name}",
                        self.canonical_module_import_owner(Ident::new(module_short))
                    ))
                }
                _ => None,
            }
        } else {
            None
        };
        let name = dotted_struct_variant
            .as_deref()
            .or(module_record_name.as_deref())
            .unwrap_or(name);
        let Ok(canonical_lifecycle_name) =
            self.canonicalize_source_lifecycle_value_path(name, span)
        else {
            return Ty::Error;
        };
        let name = canonical_lifecycle_name.as_deref().unwrap_or(name);

        // Module-qualified diagnostic pre-pass: when `name` has the shape
        // `module.Type::Variant` and `module` is a known module alias, route
        // the failure modes (no exported type / no such variant) through the
        // same fail-closed diagnostics used by `check_field_access`'s
        // module-qualified pre-dispatch.  Without this pre-pass the
        // enum-variant fallback in the main body falls through to
        // "undefined type `module.Type::Variant`" which leaks the
        // qualified-name layout into the diagnostic and gives the user no
        // actionable signal.  Success cases (both type and variant exist) fall
        // through to the existing struct/enum-variant init logic.
        let mut resolved_module_variant_name = None;
        if let Some(dot) = name
            .find('.')
            .filter(|_| !resolved && !name.contains("::") && dotted_struct_variant.is_none())
        {
            let module_short = &name[..dot];
            if self.module_binding_in_current_file(Ident::new(module_short)) {
                let after_dot = &name[dot + 1..];
                if let Some(colon) = after_dot.find("::") {
                    let type_name = &after_dot[..colon];
                    let variant_name = &after_dot[colon + 2..];
                    let Some(td) = self.resolve_module_type(module_short, type_name) else {
                        let similar = self
                            .module_type_exports_for_binding(module_short)
                            .map(|set| {
                                crate::error::find_similar(
                                    type_name,
                                    set.iter().map(String::as_str),
                                )
                            })
                            .unwrap_or_default();
                        self.report_error_with_suggestions_at(
                            TypeErrorKind::UndefinedType,
                            span,
                            name_span,
                            format!("module `{module_short}` has no exported type `{type_name}`"),
                            similar,
                        );
                        return Ty::Error;
                    };
                    if !td.variants.contains_key(variant_name) {
                        let similar = crate::error::find_similar(
                            variant_name,
                            td.variants.keys().map(String::as_str),
                        );
                        self.report_error_with_suggestions(
                            TypeErrorKind::UndefinedField,
                            span,
                            format!(
                                "type `{module_short}.{type_name}` has no variant `{variant_name}`"
                            ),
                            similar,
                        );
                        return Ty::Error;
                    }
                    // Both type and variant exist. Carry the exact declaration
                    // owner into the shared struct-variant path; retaining the
                    // lexical module alias here would leave both its surface
                    // alias and the full declaration as candidates.
                    resolved_module_variant_name = Some(format!(
                        "{}.{type_name}::{variant_name}",
                        self.canonical_module_import_owner(Ident::new(module_short))
                    ));
                }
            }
        }
        let name = resolved_module_variant_name.as_deref().unwrap_or(name);
        // Fail closed under qualified-by-default before binding a bare record
        // constructor: a bare name published by more than one module is
        // ambiguous, and one exported but published by none is not in scope.
        // Without this gate the construction falls through to `lookup_type_def`
        // and silently binds a last-write-wins bare def, then trips a confusing
        // downstream MIR field-order failure. The `::` enum-variant and
        // explicitly module-qualified spellings already routed above are left
        // untouched (they carry a `.` or `::` and never match a bare name).
        let is_bare_constructor = !name.contains('.') && !name.contains("::");
        if is_bare_constructor && self.report_bare_type_scope_error(name, span) {
            return Ty::Error;
        }
        // A bare construction (`Gadget { … }`) of a type published by exactly
        // one imported module binds to that owner's QUALIFIED identity, so the
        // constructed value carries `owner.Gadget` rather than the bare
        // last-write-wins key. This keeps two modules' same-bare-name records
        // from colliding in the downstream MIR record-layout / field-order
        // registry (the same identity discipline `samename_type_layout` proves
        // for explicitly qualified constructions).
        let qualified_owned = self.published_bare_type_qualified(name);
        let delivery_owner = self
            .canonical_nominal_name(name)
            .unwrap_or_else(|| qualified_owned.clone().unwrap_or_else(|| name.to_string()));
        if let Some(declaration) = self.lookup_declaration(&delivery_owner) {
            let head = self.head_of_declaration(crate::NominalId::of_declaration(declaration));
            if head == crate::KnownDecl::TraceContext.head() {
                self.report_error(
                    TypeErrorKind::TraceContext,
                    span,
                    "TraceContext is a read-only snapshot supplied by an interceptor call".into(),
                );
                return Ty::Error;
            }
            if self.reject_sealed_delivery_access(&Ty::named_head(head, Vec::new()), span) {
                return Ty::Error;
            }
        }

        let name = qualified_owned.as_deref().unwrap_or(name);
        let nominal = match resolution {
            Some(scope::Resolution::Nominal(id)) => Some(id),
            _ => self
                .nominal_in_scope(Ident::new(name))
                .or_else(|| self.nominal_at_path(name)),
        };
        let definition = nominal.and_then(|id| Some((id, self.type_defs.get(&id)?.clone())));
        if definition
            .as_ref()
            .is_some_and(|(_, definition)| definition.kind == TypeDefKind::Enum)
        {
            self.report_error(
                TypeErrorKind::TypeUsedAsValue,
                span,
                format!("enum `{name}` requires a declared variant; it cannot be constructed as a record"),
            );
            return Ty::Error;
        }
        // Fail closed on opaque handle direct construction — but ONLY for
        // cross-module constructions. The module that DECLARES an `#[opaque]`
        // type is the producer: its impl blocks contain the legitimate FFI
        // constructors (`extern "C"` stubs returning the handle) and must be
        // allowed to write `Handle { }` as the return value stub. Only OTHER
        // modules (importers / users) see it as opaque and must use the
        // declared constructor functions.
        //
        // `local_type_defs` is seeded (in `mod.rs`) with every type NAME
        // declared in the current module before body-checking begins. A bare
        // name that is present there means "this module declared it", so the
        // construction is in-module / producer-side and is ALLOWED.
        //
        // `name` at this point may be qualified (`module.Handle`) after
        // `published_bare_type_qualified` resolves a bare import reference.
        // `opaque_type_ids` stores exact declaration identities. A
        // same-leaf type from another module must not acquire opacity.
        let head = nominal.map(|id| self.head_of_declaration(id)).or_else(|| {
            self.resolved_builtin_type(name)
                .map(crate::TypeHead::Builtin)
        });
        if head == Some(crate::TypeHead::Builtin(crate::BuiltinType::Timestamp))
            && !self.checking_canonical_stdlib_source("std.builtins")
        {
            self.report_error(
                TypeErrorKind::TimestampFields,
                span,
                "use a Unix-unit or Unix-parts constructor such as `timestamp.from_unix_secs(0)` to build a timestamp"
                    .to_string(),
            );
            return Ty::Error;
        }
        let unqualified = name.split_once('.').map_or(name, |(_, unqual)| unqual);
        let canonical_owner_is_current_source = name
            .rsplit_once('.')
            .is_some_and(|(owner, _)| self.checking_canonical_stdlib_source(owner));
        let is_declaring_module = self.local_type_defs.contains(unqualified)
            // A bundled stdlib package can contain several source files that
            // are registered into one source-owner frame.  Let that proven
            // source owner build its opaque wrapper stubs, but never extend
            // the exemption to an importer or to a user module with a
            // std-looking spelling.
            || canonical_owner_is_current_source;
        let is_opaque_handle =
            !is_declaring_module && nominal.is_some_and(|id| self.opaque_type_ids.contains(&id));
        if is_opaque_handle {
            self.report_error(
                TypeErrorKind::OpaqueDirectConstruct {
                    type_name: name.to_string(),
                },
                span,
                format!(
                    "cannot construct opaque type `{name}` directly; \
                     opaque handles are produced by their stdlib constructors \
                     [E_OPAQUE_CONSTRUCT]"
                ),
            );
            return Ty::Error;
        }
        if let Some((nominal, td)) = definition {
            let head = self.head_of_declaration(nominal);
            if matches!(td.kind, TypeDefKind::Actor | TypeDefKind::Supervisor) {
                return self.report_missing_spawn(head, &td, name, fields, span);
            }
            // Track inferred type arguments for generic structs.
            // If the caller supplied explicit type args (e.g. `Wrapper<String> { ... }`),
            // pre-seed the map from them so field checking constrains against the
            // declared types immediately rather than synthesizing unconstrained.
            let mut type_arg_map: HashMap<crate::ParamHead, Ty> = HashMap::default();
            if let Some(explicit_args) = type_args {
                if explicit_args.len() == td.type_params.len() {
                    for (tp, te) in td.type_params.iter().zip(explicit_args.iter()) {
                        let resolved = self.resolve_type_expr(te);
                        type_arg_map.insert(*tp, resolved);
                    }
                } else {
                    // Covers both `Foo<>` (zero explicit args) and wrong-count args.
                    self.report_error(
                        TypeErrorKind::ArityMismatch,
                        span,
                        crate::error::type_argument_count_message(
                            &format!("{} `{name}`", value_type_kind_label(td.kind)),
                            td.type_params.len(),
                            explicit_args.len(),
                        ),
                    );
                }
            }

            // Pre-seed every still-unbound type parameter with a fresh inference
            // var so a field whose declared type CONTAINS a parameter (e.g.
            // `items: Vec<T>`) constrains that parameter from its initializer,
            // exactly as a field whose type IS the bare parameter (`val: T`)
            // already does. Without this the nested parameter stays the raw
            // type-def symbol `T` in the initializer's own type and never
            // monomorphizes (`E_MIR: unknown type T` at the MIR boundary). The
            // vars unify during field checking below and are resolved back to
            // concrete types before the result type is built.
            for tp in &td.type_params {
                type_arg_map
                    .entry(*tp)
                    .or_insert_with(|| Ty::Var(TypeVar::fresh()));
            }

            let mut misspelt: Vec<String> = Vec::new();
            for (field_index, (field_name, (expr, es))) in fields.iter().enumerate() {
                if let Some(declared_ty) = td.fields.get(field_name.name.as_str()) {
                    // Substitute already-inferred type params into the expected type.
                    // Use parallel substitution so a swap map {"A": B, "B": A} does not
                    // alias both params: each Named leaf is replaced in one structural pass.
                    let expected = declared_ty.substitute_type_params_parallel(&type_arg_map);

                    // If the expected type is still an unbound type parameter,
                    // synthesize so the field value determines the type (rather
                    // than failing with "expected T, found i64").
                    let is_unbound_param = td
                        .type_params
                        .iter()
                        .any(|tp| !type_arg_map.contains_key(tp) && expected == (Ty::param(*tp)));
                    let actual = if is_unbound_param {
                        self.synthesize(expr, es)
                    } else {
                        self.check_against(expr, es, &expected)
                    };
                    self.record_value_transfer(expr, es);

                    // Infer type params: if field type is a bare type param, bind it
                    for tp in &td.type_params {
                        if !type_arg_map.contains_key(tp) && *declared_ty == (Ty::param(*tp)) {
                            type_arg_map.insert(*tp, actual.clone());
                        }
                    }
                } else {
                    let similar = super::super::advice::similar_unfilled(
                        field_name.name.as_str(),
                        td.fields.keys().map(String::as_str),
                        fields,
                    );
                    misspelt.extend(similar.iter().cloned());
                    self.report_error_with_suggestions_at(
                        TypeErrorKind::UndefinedField,
                        span,
                        site.field_labels.get(field_index).map(|label| &label.span),
                        format!(
                            "no field `{field_name}` on {} `{name}`",
                            value_type_kind_label(td.kind)
                        ),
                        similar,
                    );
                }
            }
            // Functional-update base: `R { x: 5, ..base }`.
            // The base must evaluate to the same named record/struct type.
            // When base is present, fields not listed explicitly are filled from base,
            // so the missing-field check is skipped.
            if let Some((base_expr, base_span)) = base {
                let base_ty = self.synthesize(base_expr, base_span);
                // Inherited fields contribute their concrete generic arguments.
                let args = td
                    .type_params
                    .iter()
                    .map(|param| type_arg_map[param].clone())
                    .collect();
                let expected = Ty::named_head(head, args);
                if crate::unify::unify(&mut self.subst, &expected, &base_ty).is_err() {
                    self.report_error(
                        TypeErrorKind::Mismatch { expected: expected.user_facing().to_string(), actual: base_ty.user_facing().to_string() },
                        base_span,
                        format!("functional-update base must be of type `{expected}`, found `{base_ty}`; use a base of the same record type or supply all fields directly"),
                    );
                }
                for (field, declared) in &td.fields {
                    if !fields
                        .iter()
                        .any(|(written, _)| written.name.as_str() == field)
                    {
                        let inherited = declared.substitute_type_params_parallel(&type_arg_map);
                        self.consume_captured_operand(base_expr, base_span, &inherited);
                    }
                }
            } else {
                // No base: all fields must be explicitly provided.
                let provided: HashSet<&str> = fields.iter().map(|(n, _)| n.name.as_str()).collect();
                for declared in &td.field_order {
                    if !provided.contains(declared.as_str()) && !misspelt.contains(declared) {
                        self.report_error(
                            TypeErrorKind::MissingField,
                            span,
                            format!("missing field `{declared}` in initializer of `{name}`"),
                        );
                    }
                }
            }
            let type_args: Vec<Ty> = td
                .type_params
                .iter()
                .map(|tp| {
                    type_arg_map.get(tp).map_or_else(
                        || Ty::Var(TypeVar::fresh()),
                        |bound| self.subst.resolve(bound),
                    )
                })
                .collect();
            // Record the resolved type arguments for downstream monomorphization
            // (HIR registry, MIR per-instantiation RecordLayout).
            //
            // Emit unconditionally: a record-init's type args may only become
            // fully concrete *after* `check_struct_init` returns (e.g. via an
            // outer annotation `let b: Box<int> = Box { value: 1 }`), so
            // eagerly rejecting at emission time would drop entries that the
            // post-inference boundary resolve in `check_program` would have made
            // concrete.  The fail-closed contract (no `Ty::Var` crosses into HIR)
            // is enforced at the output boundary by
            // `validate_record_init_type_args_output_contract` in `admissibility.rs`.
            self.record_concrete_record_init_type_args(span, &type_args);
            // Declaration-bound enforcement on the plain struct-init path.
            // The helper short-circuits cleanly for bound-free names and
            // enforces the TypeDef-owned bound map for every generic nominal
            // whose arguments were inferred from the fields above.
            self.enforce_nominal_instantiation_bounds(nominal, &type_args, span);
            let result = Ty::named_head(head, type_args);
            self.check_record_init_field_visibility(fields, site.field_labels, &result);
            result
        } else if let Some((owner, variant_fields, enum_type_params)) = match resolution {
            Some(scope::Resolution::Variant(owner, _)) => {
                self.resolved_struct_variant_init(owner, site.path)
            }
            _ => None,
        } {
            if let Some(base) = base {
                self.report_error_with_suggestions(TypeErrorKind::PathKindMismatch, &base.1,
                    "enum variant constructors do not support record update syntax".to_string(),
                    vec!["match the enum to name its payload, then construct the required variant with explicit fields".to_string()]);
            }
            // Infer generic type args from field values, mirroring the plain-struct path.
            let mut type_arg_map: HashMap<crate::ParamHead, Ty> = HashMap::default();
            // If the caller supplied explicit type args (e.g. `Keeper::Holding<int> { … }`),
            // pre-seed the map so field checking constrains against the declared types
            // rather than synthesizing unconstrained.
            if let Some(explicit_args) = type_args {
                if explicit_args.len() == enum_type_params.len() {
                    for (tp, te) in enum_type_params.iter().zip(explicit_args.iter()) {
                        let resolved = self.resolve_type_expr(te);
                        type_arg_map.insert(*tp, resolved);
                    }
                } else {
                    // Covers both `Variant<>` (zero explicit args) and wrong-count args.
                    self.report_error(
                        TypeErrorKind::ArityMismatch,
                        span,
                        crate::error::type_argument_count_message(
                            &format!("enum variant `{name}`"),
                            enum_type_params.len(),
                            explicit_args.len(),
                        ),
                    );
                }
            }

            // Instantiate this constructor's binders before checking nested
            // payload types, just as ordinary record construction does above.
            // A caller's `T` must constrain a fresh argument, not be compared
            // with the enum declaration's independently owned parameter.
            for parameter in &enum_type_params {
                type_arg_map
                    .entry(*parameter)
                    .or_insert_with(|| Ty::Var(TypeVar::fresh()));
            }

            let mut misspelt: Vec<String> = Vec::new();
            for (field_index, (field_name, (expr, es))) in fields.iter().enumerate() {
                if let Some((_, declared_ty)) = variant_fields
                    .iter()
                    .find(|(n, _)| n == field_name.name.as_str())
                {
                    // Substitute already-inferred type params into the expected type
                    let expected = declared_ty.substitute_type_params_parallel(&type_arg_map);

                    // If the expected type is still an unbound type parameter, synthesize
                    // so the field value determines the concrete type.
                    let is_unbound_param = enum_type_params
                        .iter()
                        .any(|tp| !type_arg_map.contains_key(tp) && expected == (Ty::param(*tp)));
                    let actual = if is_unbound_param {
                        self.synthesize(expr, es)
                    } else {
                        self.check_against(expr, es, &expected)
                    };
                    self.record_value_transfer(expr, es);

                    // Bind bare type params from this field's declared type
                    for tp in &enum_type_params {
                        if !type_arg_map.contains_key(tp) && *declared_ty == (Ty::param(*tp)) {
                            type_arg_map.insert(*tp, actual.clone());
                        }
                    }
                } else {
                    let similar = super::super::advice::similar_unfilled(
                        field_name.name.as_str(),
                        variant_fields.iter().map(|(n, _)| n.as_str()),
                        fields,
                    );
                    misspelt.extend(similar.iter().cloned());
                    self.report_error_with_suggestions_at(
                        TypeErrorKind::UndefinedField,
                        span,
                        site.field_labels.get(field_index).map(|label| &label.span),
                        format!("no field `{field_name}` on variant `{name}`"),
                        similar,
                    );
                }
            }
            let provided: HashSet<&str> = fields.iter().map(|(n, _)| n.name.as_str()).collect();
            let variant = site.path.last().expect("a resolved variant path names it");
            let variant_name = variant.name.as_str();
            for (index, (declared, _)) in variant_fields.iter().enumerate() {
                if !provided.contains(declared.as_str())
                    && !misspelt.contains(declared)
                    && !self.is_implicit_variant_field(
                        self.head_of_declaration(owner),
                        variant_name,
                        index,
                    )
                {
                    self.report_error(
                        TypeErrorKind::MissingField,
                        span,
                        format!("missing field `{declared}` in initializer of `{name}`"),
                    );
                }
            }
            // Build concrete type args from inferred bindings
            let type_args: Vec<Ty> = enum_type_params
                .iter()
                .map(|tp| {
                    type_arg_map
                        .get(tp)
                        .cloned()
                        .unwrap_or_else(|| Ty::Var(TypeVar::fresh()))
                })
                .collect();
            // Emit unconditionally; see the struct-init branch above for the
            // boundary-prune rationale and validator location.
            self.record_concrete_record_init_type_args(span, &type_args);
            // Enforce trait bounds declared on the enum's generic type
            // parameters via the canonical nominal helper. This keeps
            // struct-variant brace init on the same TypeDef-bound authority as
            // annotations, tuple variants, and plain struct/record init.
            self.enforce_nominal_instantiation_bounds(owner, &type_args, span);
            let result = self.variant_nominal_ty(owner, type_args);
            self.record_variant_constructor_plan(variant_name, &result, fields, span);
            result
        } else {
            // Outside its declaration a struct variant or state is spelled
            // `Type.Variant { .. }` or `.Variant { .. }`, so a bare name the
            // resolver left unbound names no constructor.
            if let Some((ident, _)) = name_span.and(site.path.segments.first()) {
                let variant = ident.name.as_str();
                if let Some((_, _, spelling)) = self.bare_variant_owner(variant, |_, definition| {
                    matches!(definition, VariantDef::Struct(_))
                }) {
                    self.report_bare_variant_expr(variant, &format!("{spelling}.{variant}"), span);
                    return Ty::Error;
                }
            }
            let similar = crate::error::find_similar(
                name,
                self.type_defs
                    .keys()
                    .map(|id| self.defs.path(id.declaration()))
                    .chain(self.type_aliases.keys().map(|id| self.defs.path(*id)))
                    .chain(self.known_types.iter().map(String::as_str)),
            );
            self.report_error_with_suggestions_at(
                TypeErrorKind::UndefinedType,
                span,
                name_span,
                format!("undefined type `{}`", name.replace("::", ".")),
                similar,
            );
            Ty::Error
        }
    }

    /// Check each key of a `spawn` against the keys its actor or supervisor
    /// accepts, then check each value against the key's declared type.
    ///
    /// The declared type is pushed down as the expected type so that generic
    /// constructors like `HashMap.new()` and `Vec.new()` resolve their type
    /// parameters; without it the Send check fires on unbound variables. A
    /// key naming an `init` parameter checks against the parameter's type,
    /// any other against the state field's. A duplicate, deferred or unknown
    /// key is reported at the key and its value only synthesized.
    ///
    /// A bare-actor-name field (`let target: Printer`) is synthesized too: the
    /// value carries `Printer`'s handle type, not the bare `Printer` used for
    /// construction.
    pub(in crate::check) fn check_spawn_constructor_args(
        &mut self,
        actor: crate::NominalId,
        args: &[(Ident, Spanned<Expr>)],
        labels: &[FieldLabel],
        type_subst: Option<&HashMap<crate::ParamHead, Ty>>,
        typed_arguments: &HashMap<usize, Ty>,
    ) {
        let actor_name = self.defs.path(actor.declaration()).to_string();
        let actor_fields = self.type_defs.get(&actor).map(|td| td.fields.clone());
        let registered = self.registered_spawn_identity(actor);
        let init_params = self.constructor_signature(&registered).cloned();
        let keys = self.actor_spawn_args.get(&registered).cloned();
        let mut seen = HashSet::with_capacity_and_hasher(args.len(), rustc_hash::FxBuildHasher);
        for (index, (field_name, (arg, as_))) in args.iter().enumerate() {
            let typed = typed_arguments.get(&index);
            let key_span = labels
                .get(index)
                .map_or_else(|| as_.clone(), |label| label.span.clone());
            if !seen.insert(field_name.name) {
                self.report_error(
                    TypeErrorKind::SpawnArgDuplicate,
                    &key_span,
                    format!("spawn of `{actor_name}` names `{field_name}` more than once"),
                );
                let ty_raw = typed.cloned().unwrap_or_else(|| self.synthesize(arg, as_));
                self.enforce_spawn_transfer(arg, as_, &ty_raw);
                continue;
            }
            // A field init initializes has no spawn value: one init
            // body cannot be a first store at one spawn site and a
            // replacement at another.
            if self
                .actor_deferred_fields
                .get(&registered)
                .is_some_and(|deferred| {
                    deferred
                        .iter()
                        .any(|field| field == field_name.name.as_str())
                })
            {
                self.report_error(
                    TypeErrorKind::ActorFieldDeferred,
                    &key_span,
                    format!(
                        "state field `{field_name}` of actor \
                         `{actor_name}` is initialized by `init`. Remove it from the spawn \
                         arguments"
                    ),
                );
                let ty_raw = typed.cloned().unwrap_or_else(|| self.synthesize(arg, as_));
                self.enforce_spawn_transfer(arg, as_, &ty_raw);
                continue;
            }
            if let Some(keys) = keys
                .as_ref()
                .filter(|keys| !keys.iter().any(|key| key.name == field_name.name))
            {
                self.report_unknown_spawn_key(
                    &actor_name,
                    &registered,
                    *field_name,
                    keys,
                    &key_span,
                );
                let ty_raw = typed.cloned().unwrap_or_else(|| self.synthesize(arg, as_));
                self.enforce_spawn_transfer(arg, as_, &ty_raw);
                continue;
            }
            let declared_init_param = init_params.as_ref().and_then(|signature| {
                signature
                    .param_names
                    .iter()
                    .position(|name| name == field_name.name.as_str())
                    .map(|index| signature.params[index].ty.clone())
            });
            if let Some(label) = declared_init_param.as_ref().and(labels.get(index)) {
                self.record_spawn_label(actor, *field_name, label);
            }
            let declared = declared_init_param.as_ref().or_else(|| {
                actor_fields
                    .as_ref()
                    .and_then(|f| f.get(field_name.name.as_str()))
            });
            // Substitute the spawn site's type arguments into the declared
            // type before checking, so a generic field/init param (`value: T`)
            // is compared against the instantiated type (`i64`) rather than
            // the unbound generic `T`. Non-generic actors and
            // arity-mismatched spawns pass `None` and check against the raw
            // declared type unchanged.
            let declared_owned: Option<Ty> = match (declared, type_subst) {
                (Some(ty), Some(subst)) => Some(ty.substitute_type_params_parallel(subst)),
                _ => None,
            };
            let declared = declared_owned.as_ref().or(declared);
            let ty_raw = if let Some(typed) = typed {
                if let Some(expected) = declared {
                    self.expect_type(expected, typed, as_);
                }
                typed.clone()
            } else {
                match declared {
                    Some(declared_ty) => {
                        if self.is_bare_actor(declared_ty) {
                            self.synthesize(arg, as_)
                        } else {
                            self.check_against(arg, as_, declared_ty)
                        }
                    }
                    None => self.synthesize(arg, as_),
                }
            };
            self.enforce_spawn_transfer(arg, as_, &ty_raw);
        }
    }

    fn is_bare_actor(&self, ty: &Ty) -> bool {
        matches!(ty, Ty::Named { head, .. }
            if self
                .head_type_def(*head)
                .is_some_and(|td| td.kind == TypeDefKind::Actor))
    }

    /// Record that a spawn key names a parameter of the actor's `init`, or of
    /// the supervisor.
    fn record_spawn_label(&mut self, actor: crate::NominalId, name: Ident, label: &FieldLabel) {
        let constructor = [
            ("init", crate::DeclarationKind::ActorInit),
            ("bootstrap", crate::DeclarationKind::SupervisorBootstrap),
        ]
        .into_iter()
        .find_map(|(member, kind)| {
            self.defs
                .member_of_kind(actor.declaration(), Symbol::intern(member), kind)
        });
        if let Some(constructor) = constructor {
            self.argument_labels.insert(
                SpanKey::in_module(&label.span, self.current_module_idx),
                (constructor, name.to_string()),
            );
        }
    }

    /// Bind written keys and checked parameter providers while retaining field
    /// defaults as their existing, separate construction inputs.
    fn bind_spawn_arguments(
        &mut self,
        actor: crate::NominalId,
        args: &[(Ident, Spanned<Expr>)],
        resolved_type_args: &[Ty],
        type_subst: &HashMap<crate::ParamHead, Ty>,
        span: &Span,
    ) {
        let registered = self.registered_spawn_identity(actor);
        let owner_kind = if self.supervisor_children.contains_key(&registered) {
            "supervisor"
        } else {
            "actor"
        };
        let mut parameter_defaults = HashMap::default();
        if let Some(signature) = self.constructor_signature(&registered).cloned() {
            let supplied: Vec<_> = args
                .iter()
                .map(|(name, _)| {
                    signature
                        .param_names
                        .iter()
                        .position(|parameter| parameter == name.name.as_str())
                })
                .collect();
            let params: Vec<_> = signature
                .params
                .iter()
                .map(|parameter| parameter.ty.substitute_type_params_parallel(type_subst))
                .collect();
            self.check_default_arguments(&signature, &supplied, resolved_type_args, &params, span);
            for default in self
                .call_default_arguments
                .remove(&SpanKey::in_module(span, self.current_module_idx))
                .unwrap_or_default()
            {
                parameter_defaults.insert(
                    Symbol::intern(&signature.param_names[default.slot]),
                    default,
                );
            }
        }
        if let Some(keys) = self.actor_spawn_args.get(&registered).cloned() {
            // Bind each key the target accepts to its written value or
            // its default; lowering consumes this binding.
            let mut slots = Vec::with_capacity(keys.len());
            for key in keys {
                match args
                    .iter()
                    .position(|(provided, _)| provided.name == key.name)
                {
                    Some(index) => slots.push(SpawnSlot::Written(index)),
                    None if parameter_defaults.contains_key(&key.name) => {
                        slots.push(SpawnSlot::ArgumentDefault(
                            parameter_defaults
                                .remove(&key.name)
                                .expect("checked constructor default"),
                        ));
                    }
                    // A misspelt key already names this one as its fix.
                    None if key.required
                        && self.suggested_by_error(
                            key.name.as_str(),
                            &TypeErrorKind::SpawnArgUnknown,
                        ) =>
                    {
                        slots.push(SpawnSlot::Default);
                    }
                    None if key.required => {
                        let noun = self.spawn_key_noun(&registered, key.name);
                        self.report_error(
                            TypeErrorKind::MissingActorSpawnArgument,
                            span,
                            format!(
                                "missing {noun} `{}` in spawn of {owner_kind} `{registered}`",
                                key.name.as_str()
                            ),
                        );
                    }
                    None => slots.push(SpawnSlot::Default),
                }
            }
            self.spawn_argument_slots
                .insert(SpanKey::in_module(span, self.current_module_idx), slots);
        }
    }

    /// An actor written like a record: `Counter { start: 1 }` without the
    /// `spawn` that starts it.
    fn report_missing_spawn(
        &mut self,
        head: crate::TypeHead,
        definition: &TypeDef,
        name: &str,
        fields: &[(Ident, Spanned<Expr>)],
        span: &Span,
    ) -> Ty {
        for (_, (value, value_span)) in fields {
            self.synthesize(value, value_span);
        }
        let what = if definition.kind == TypeDefKind::Supervisor {
            "supervisor"
        } else {
            "actor"
        };
        // `spawn A {}` is refused in its turn: no keys, no braces.
        let (help, fix) = if fields.is_empty() {
            let written = format!("spawn {name}");
            let replaces_all = definition.type_params.is_empty() && !name.contains('.');
            (
                format!("write `{written}`"),
                replaces_all.then(|| (span.clone(), written)),
            )
        } else {
            (
                format!("write `spawn {name} {{ ... }}`"),
                Some((span.start..span.start, "spawn ".to_string())),
            )
        };
        let mut error = TypeError::new(
            TypeErrorKind::TypeUsedAsValue,
            span.clone(),
            format!("{what} `{name}` has to be started with `spawn`"),
        )
        .with_suggestion(help);
        if let Some((at, text)) = fix {
            error = error.with_fix(hew_parser::diagnostic::DiagnosticFix::replace(
                "Add `spawn`",
                at,
                text,
                hew_parser::diagnostic::Applicability::MachineApplicable,
            ));
        }
        error.source_module.clone_from(&self.current_module);
        self.errors.push(error);
        if definition.type_params.is_empty() {
            Ty::named_head(head, Vec::new())
        } else {
            Ty::Error
        }
    }

    /// The identity a spawn target's declaration was registered under. A
    /// file-imported actor answers to its bare name at the spawn site but is
    /// registered under its file's module identity.
    fn registered_spawn_identity(&self, actor: crate::NominalId) -> String {
        self.type_defs.get(&actor).map_or_else(
            || self.defs.path(actor.declaration()).to_string(),
            |definition| definition.name.clone(),
        )
    }

    /// What a spawn key of the registered declaration is called in a
    /// diagnostic.
    fn spawn_key_noun(&self, registered: &str, key: Symbol) -> &'static str {
        if self.supervisor_children.contains_key(registered) {
            "parameter"
        } else if self
            .constructor_signature(registered)
            .is_some_and(|signature| {
                signature
                    .param_names
                    .iter()
                    .any(|name| name == key.as_str())
            })
        {
            "`init` parameter"
        } else {
            "field"
        }
    }

    fn report_unknown_spawn_key(
        &mut self,
        actor_name: &str,
        registered: &str,
        key: Ident,
        keys: &[SpawnKey],
        key_span: &Span,
    ) {
        let message = if self.supervisor_children.contains_key(registered) {
            format!("supervisor `{actor_name}` has no parameter `{key}`")
        } else if self
            .constructor_signature(registered)
            .is_some_and(|signature| !signature.params.is_empty())
        {
            format!("actor `{actor_name}` has no field or `init` parameter `{key}`")
        } else {
            format!("actor `{actor_name}` has no field `{key}`")
        };
        let similar = crate::error::find_similar(
            key.name.as_str(),
            keys.iter().map(|candidate| candidate.name.as_str()),
        );
        self.report_error_with_suggestions(
            TypeErrorKind::SpawnArgUnknown,
            key_span,
            message,
            similar,
        );
    }

    /// Publish the actor or supervisor a spawn target names.
    fn publish_spawn_target(&mut self, span: &Span, actor: crate::NominalId) {
        if let Some(site) = self.scope_site() {
            self.scopes.record_resolution(
                site,
                span,
                crate::check::scope::Resolution::Nominal(actor),
            );
        }
    }

    /// Resolve a `spawn` target expression to the registered actor identity.
    ///
    /// `Ok(Some(identity))` carries the selected declaration. `Ok(None)` is an
    /// unsupported target shape; `Err(())` means a diagnostic was already
    /// emitted and the spawn must type to bare `Ty::Error`.
    pub(super) fn resolve_spawn_target(
        &mut self,
        target: &Spanned<Expr>,
        span: &Span,
    ) -> Result<Option<crate::NominalId>, ()> {
        Ok(match &target.0 {
            // Bare spawn target: resolve local-first to the registered
            // actor identity (the current module's own actor, then a
            // root/flat actor, then a named-import binding, then a unique
            // module export). A bare name exported by 2+ modules with no
            // local actor is a typed error naming the candidates — never
            // silent first-wins.
            Expr::Ident(name) => {
                match self.resolve_bare_spawn_target_identity(*name) {
                    super::types::BareActorResolution::Resolved(identity) => {
                        self.resolve_import_use(*name);
                        self.publish_spawn_target(&target.1, identity);
                        Some(identity)
                    }
                    super::types::BareActorResolution::Ambiguous(candidate_modules) => {
                        self.report_ambiguous_actor_reference(
                            name.name.as_str(),
                            &candidate_modules,
                            span,
                        );
                        return Err(());
                    }
                    // A type that is not an actor or supervisor cannot be
                    // spawned.
                    super::types::BareActorResolution::Unknown
                        if self.nominal_in_scope(*name).is_some() =>
                    {
                        self.report_error(
                            TypeErrorKind::SpawnTarget,
                            &target.1,
                            format!(
                                "`{name}` is not an actor. Use `spawn` with an actor or supervisor declaration"
                            ),
                        );
                        return Err(());
                    }
                    // A name that resolves to nothing is unresolved.
                    super::types::BareActorResolution::Unknown => {
                        let similar = crate::error::find_similar(
                            name.name.as_str(),
                            self.type_defs
                                .keys()
                                .map(|id| self.defs.path(id.declaration())),
                        );
                        self.report_error_with_suggestions(
                            TypeErrorKind::UndefinedType,
                            &target.1,
                            format!("undefined actor `{name}`"),
                            similar,
                        );
                        return Err(());
                    }
                }
            }
            // Handle module-qualified actor: spawn module.ActorName { args }
            Expr::FieldAccess { object, field } => {
                if let Expr::Ident(module) = &object.0 {
                    if self.module_binding_in_current_file(*module) {
                        // Verify the qualifier resolves to something spawnable
                        // that is a public export of `module` before stripping
                        // it to the bare name. `module_type_exports` membership
                        // alone is insufficient: that set also holds public
                        // non-spawnable types, so it is true even when
                        // `secret.Account` is a `pub type`/struct/enum (and a
                        // private actor is absent from it entirely). Resolve the
                        // qualified definition and require an actor or a
                        // supervisor, which spawn the same way; otherwise
                        // `spawn secret.Account` would lower to bare `Account`
                        // and silently route to a same-named root/pub actor -- a
                        // capability-boundary hole. `resolve_module_type` already
                        // gates on `pub` export + the module-qualified `type_defs`
                        // entry (which is copied from the module's own decl, so it
                        // is not clobbered by a same-named root/other-module type).
                        // Fail closed before HIR/MIR rather than misroute.
                        let actor_identity = self
                            .resolve_module_type_declaration(
                                module.name.as_str(),
                                field.0.name.as_str(),
                            )
                            .filter(|id| {
                                self.type_defs.get(id).is_some_and(|td| {
                                    matches!(td.kind, TypeDefKind::Actor | TypeDefKind::Supervisor)
                                })
                            });
                        let Some(actor_identity) = actor_identity else {
                            let similar = self
                                .module_type_exports_for_binding(module.name.as_str())
                                .map(|set| {
                                    crate::error::find_similar(
                                        field.0.name.as_str(),
                                        set.iter().map(String::as_str),
                                    )
                                })
                                .unwrap_or_default();
                            self.report_error_with_suggestions(
                                TypeErrorKind::UndefinedType,
                                span,
                                format!(
                                    "module `{module}` has no exported actor or supervisor \
                                     `{}`",
                                    field.0
                                ),
                                similar,
                            );
                            // The caller types the spawn as bare `Ty::Error`
                            // (not `Error`'s own actor-handle type) so a subsequent
                            // `await handle.method()` is suppressed (method
                            // calls on a `Ty::Error` receiver short-circuit),
                            // keeping a single clear diagnostic.
                            return Err(());
                        };
                        self.resolve_import_use(*module);
                        self.publish_spawn_target(&field.1, actor_identity);
                        // Keep the exact source identity recovered through the
                        // lexical module binding. The surface spelling may be
                        // an alias or share its leaf with another module.
                        Some(actor_identity)
                    } else {
                        None
                    }
                } else {
                    None
                }
            }
            _ => None,
        })
    }

    pub(in crate::check) fn check_spawn(
        &mut self,
        target: &Spanned<Expr>,
        type_args: &[Spanned<TypeExpr>],
        args: &[(Ident, Spanned<Expr>)],
        labels: &[FieldLabel],
        empty_keys: bool,
        span: &Span,
    ) -> Ty {
        if let Expr::FieldAccess { object, .. } = &target.0 {
            // A local binding shadows a same-named module import.
            if !matches!(&object.0, Expr::Ident(name) if self.env.lookup_ref(*name).is_none() && self.module_binding_in_current_file(*name))
            {
                return self.check_member_start(target, object, type_args, args, labels, span);
            }
            if empty_keys {
                self.report_error(
                    TypeErrorKind::SpawnTarget,
                    span,
                    "omit empty braces when spawning a module's actor or supervisor".into(),
                );
            }
        }
        self.check_spawn_with_typed_arguments(
            target,
            type_args,
            args,
            labels,
            span,
            &HashMap::default(),
        )
    }

    fn check_member_start(
        &mut self,
        target: &Spanned<Expr>,
        object: &Spanned<Expr>,
        type_args: &[Spanned<TypeExpr>],
        args: &[(Ident, Spanned<Expr>)],
        labels: &[FieldLabel],
        span: &Span,
    ) -> Ty {
        let set = self.synthesize(&target.0, &target.1);
        if set == Ty::Error {
            return Ty::Error;
        }
        let site = |span: &Span| SpanKey::in_module(span, self.current_module_idx);
        let Some(slot) = self
            .supervisor_child_slots
            .get(&site(&target.1))
            .filter(|slot| slot.kind == ChildKind::Set)
        else {
            self.report_error(
                TypeErrorKind::SpawnTarget,
                &target.1,
                "to spawn a member, name a supervisor's `children` declaration".into(),
            );
            return Ty::Error;
        };
        let Ty::Named { args: members, .. } = set else {
            return Ty::Error;
        };
        let [member] = members.as_slice() else {
            return Ty::Error;
        };
        let Some((head, arguments)) = member.actor_handle_identity() else {
            return Ty::Error;
        };
        let Some(declarations) = self.supervisor_children.get(&slot.supervisor) else {
            return Ty::Error;
        };
        let wiring = declarations[slot.index as usize].wiring.clone();
        let Some(Ty::Named {
            head: supervisor,
            args: config,
        }) = self.expr_types.get(&site(&object.1))
        else {
            return Ty::Error;
        };
        let Some(owner) = self.head_type_def(*supervisor) else {
            return Ty::Error;
        };
        let parameters = owner
            .type_params
            .iter()
            .copied()
            .zip(config.iter().cloned())
            .collect();
        let mut supplied = args.to_vec();
        let mut wired = HashMap::default();
        for (key, index) in &wiring {
            let sibling = &declarations[*index];
            let ty = sibling.ty.substitute_type_params_parallel(&parameters);
            wired.insert(
                supplied.len(),
                if sibling.kind == ChildKind::Set {
                    Ty::children(ty)
                } else {
                    ty
                },
            );
            supplied.push((Ident::new(key), (Expr::Tuple(Vec::new()), span.clone())));
        }
        self.supervisor_wiring.insert(site(span), wiring);
        if !type_args.is_empty() {
            self.report_error(
                TypeErrorKind::SpawnTarget,
                &target.1,
                "remove the member's type arguments. The `children` declaration fixes them".into(),
            );
        }
        let Some(definition) = self.type_defs.get(&head.id) else {
            return Ty::Error;
        };
        let substitution = definition
            .type_params
            .iter()
            .copied()
            .zip(arguments.iter().cloned())
            .collect();
        self.check_spawn_constructor_args(head.id, &supplied, labels, Some(&substitution), &wired);
        self.bind_spawn_arguments(head.id, &supplied, arguments, &substitution, span);
        self.record_struct_init_field_resolutions(args, labels, member);
        self.mark_body_suspends("supervised member start", span);
        Ty::start_result(member.clone())
    }

    pub(in crate::check) fn check_spawn_with_typed_arguments(
        &mut self,
        target: &Spanned<Expr>,
        type_args: &[Spanned<TypeExpr>],
        args: &[(Ident, Spanned<Expr>)],
        labels: &[FieldLabel],
        span: &Span,
        typed_arguments: &HashMap<usize, Ty>,
    ) -> Ty {
        let Ok(actor) = self.resolve_spawn_target(target, span) else {
            return Ty::Error;
        };

        if let Some(actor) = actor {
            let name = self.defs.path(actor.declaration()).to_string();
            if self
                .actor_protocol_descriptors
                .get(&name)
                .is_some_and(|d| d.is_interface)
            {
                self.report_error(TypeErrorKind::SpawnTarget, span, format!("cannot spawn interface `{name}`. Receive it from a peer or spawn a concrete actor"));
                return Ty::Error;
            }
            let (kind, type_params) = match self.type_defs.get(&actor) {
                Some(definition) => (definition.kind, definition.type_params.clone()),
                None => return Ty::Error,
            };
            let owner_kind = if kind == TypeDefKind::Supervisor {
                // Initial construction may await child callbacks and rollback,
                // independently of any particular child's inferred effects.
                self.mark_body_suspends("supervisor construction", span);
                self.record_call_edge(&name);
                "supervisor"
            } else {
                "actor"
            };
            let declared_arity = type_params.len();
            let mut resolved_type_args: Vec<Ty> = if type_args.is_empty() {
                type_params
                    .iter()
                    .map(|_| Ty::Var(TypeVar::fresh()))
                    .collect()
            } else {
                type_args
                    .iter()
                    .map(|argument| self.resolve_type_expr(argument))
                    .collect()
            };
            if resolved_type_args.len() != declared_arity {
                self.report_error(
                    TypeErrorKind::ArityMismatch,
                    span,
                    crate::error::type_argument_count_message(
                        &format!("{owner_kind} `{name}`"),
                        declared_arity,
                        resolved_type_args.len(),
                    ),
                );
                return Ty::Error;
            }
            let type_subst: HashMap<_, _> = type_params
                .iter()
                .copied()
                .zip(resolved_type_args.iter().cloned())
                .collect();
            self.check_spawn_constructor_args(
                actor,
                args,
                labels,
                Some(&type_subst),
                typed_arguments,
            );
            self.bind_spawn_arguments(actor, args, &resolved_type_args, &type_subst, span);
            resolved_type_args = resolved_type_args
                .iter()
                .map(|argument| self.subst.resolve(argument))
                .collect();
            if resolved_type_args.iter().any(Ty::has_inference_var) {
                self.report_error(
                    TypeErrorKind::InferenceFailed,
                    span,
                    format!("cannot infer all type arguments of {owner_kind} `{name}` from its spawn arguments; supply explicit type arguments"),
                );
                return Ty::Error;
            }
            self.enforce_nominal_instantiation_bounds(actor, &resolved_type_args, span);
            let handle =
                Ty::actor_handle(crate::NominalHead::new(actor, &name), resolved_type_args);
            // A key naming a state field resolves to that field, so
            // a field rename reaches every spawn that names it.
            self.record_struct_init_field_resolutions(args, labels, &handle);
            handle
        } else {
            Ty::Error
        }
    }

    /// Report the typed ambiguity error for a bare actor reference that is
    /// exported by two or more modules with no local actor to win the
    /// local-first resolution. Names every candidate and suggests the
    /// qualified spawn spelling — never silent first-wins.
    pub(super) fn report_ambiguous_actor_reference(
        &mut self,
        name: &str,
        candidate_modules: &[String],
        span: &Span,
    ) {
        let candidates_list = candidate_modules
            .iter()
            .map(|m| format!("`{m}.{name}`"))
            .collect::<Vec<_>>()
            .join(", ");
        let qualified_examples = candidate_modules
            .iter()
            .map(|m| format!("`spawn {m}.{name}`"))
            .collect::<Vec<_>>()
            .join(" or ");
        self.report_error_with_suggestions(
            TypeErrorKind::AmbiguousType,
            span,
            format!(
                "actor `{name}` is ambiguous: it is exported by multiple \
                 modules ({candidates_list}) and no local actor `{name}` \
                 exists to take precedence"
            ),
            vec![format!(
                "qualify the spawn target with its module: {qualified_examples}"
            )],
        );
    }
}
