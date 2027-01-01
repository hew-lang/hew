use super::branch_join::{BranchArmExit, BranchBody};
#[allow(
    clippy::wildcard_imports,
    reason = "submodules mirror the legacy check namespace during the split"
)]
use super::*;
use crate::env::{DeferredAction, DeferredConflict, DeferredConflictKind, PlaceUse};
use crate::BuiltinType;
use std::sync::Arc;

/// Finds whether a body may name one actor field (directly, through a method
/// of the same actor, or through a closure made earlier) or a captured binding.
struct StateReach<'a> {
    checker: &'a Checker,
    field: &'a str,
    actor_state: bool,
    reached: bool,
}

impl super::lints::NodeVisitor for StateReach<'_> {
    fn visit_expr(&mut self, expr: &Expr, _: &Span) {
        if let Expr::Ident(name) = expr {
            self.reached |= name.name.as_str() == self.field
                || (self.actor_state
                    && (name.name.as_str() == "self"
                        || self.checker.enclosing_actor_method(*name).is_some()
                        || self.checker.env.lookup_ref(*name).is_some_and(|binding| {
                            self.checker.subst.resolve(&binding.ty).contains_callable()
                        })));
        }
    }
}

impl Checker {
    fn reject_deferred_loop_exit(&mut self, label: Option<&str>, span: &Span) -> bool {
        let Some((depth, labels)) = self.deferred_body else {
            return false;
        };
        let escapes = label.map_or(self.loop_depth <= depth, |label| {
            !self.loop_labels[labels..]
                .iter()
                .any(|active| active == label)
        });
        if escapes {
            self.report_error(
                TypeErrorKind::DeferEscape,
                span,
                "break or continue cannot escape a deferred body".to_string(),
            );
        }
        escapes
    }

    /// Run deferred actions at one exit, in runtime order, against the
    /// exit's ownership state. Each action applies its effects for the
    /// actions after it and for whatever the exit does next.
    fn run_deferred_actions(&mut self, actions: &[Arc<DeferredAction>]) {
        if actions.is_empty() {
            return;
        }
        for conflict in self.env.run_deferred_actions(actions) {
            self.report_deferred_conflict(conflict);
        }
    }

    /// Report a deferred body's use that an exit cannot satisfy, once per use.
    fn report_deferred_conflict(&mut self, conflict: DeferredConflict) {
        let DeferredConflict {
            binding,
            name,
            ty,
            span,
            kind,
        } = conflict;
        let error = match kind {
            DeferredConflictKind::Moved { moved_at } => {
                // The deferred body's own help applies, as inside the body.
                let previous = self
                    .deferred_body
                    .replace((self.loop_depth, self.loop_labels.len()));
                let mut error =
                    self.use_after_move_error(name.name.as_str(), &ty, &span, moved_at.as_ref());
                self.deferred_body = previous;
                if let Some(moved_at) = moved_at {
                    error = error.with_note(moved_at, "value was consumed here");
                }
                error
            }
            DeferredConflictKind::Place {
                path,
                conflict,
                moved_path,
                moved_at,
            } => self
                .place_use_after_move_error(name, &path, conflict, &moved_path, &span)
                .with_note(moved_at, "value was consumed here"),
            DeferredConflictKind::Released {
                by: PlaceUse::Release,
                released_at,
            } => self.closed_twice_error(name, &span, released_at),
            DeferredConflictKind::Released { released_at, .. } => {
                self.consume_released_error(name, &span, released_at)
            }
            DeferredConflictKind::ActorInput {
                method,
                moved_path,
                moved_at,
            } => {
                self.report_actor_input_hole(method, binding, &moved_path, moved_at, &span);
                return;
            }
        };
        if !self
            .errors
            .iter()
            .any(|existing| existing.kind == error.kind && existing.span == error.span)
        {
            self.errors.push(error);
        }
    }

    /// Mark `root` moved. Whether a failure can find it empty is decided
    /// by SIR, which knows which steps can fail.
    pub(in crate::check) fn move_binding(&mut self, root: Ident, span: &Span) {
        self.give_up_payload_named(root, span);
        self.env.mark_moved(root, span.clone());
    }

    /// Mark the strict sub-place `root.path` moved; see [`Self::move_binding`].
    pub(in crate::check) fn move_place(
        &mut self,
        root: Ident,
        path: crate::env::PlacePath,
        span: &Span,
    ) {
        self.give_up_payload_named(root, span);
        self.env.mark_place_moved(root, path, span.clone());
    }

    fn run_current_scope_defers(&mut self) {
        self.run_deferred_actions(&self.env.current_scope_defers());
    }

    /// Run the defers a return runs; `failure` marks a failure edge
    /// (`return error`, `?` on a `Result`), which also runs `defer err`.
    pub(super) fn run_return_edge_defers(&mut self, failure: bool) {
        self.run_deferred_actions(&self.env.return_edge_defers(failure));
    }

    /// An unsuccessful `?` leaves this callable after running its defers.
    /// Preserve the successful edge's state for the statements that follow.
    pub(super) fn check_propagating_actor_exit(&mut self, span: &Span, failure: bool) {
        if !self.reports_actor_state_at_exit() {
            return;
        }
        let ownership = self.env.ownership_snapshot();
        self.run_return_edge_defers(failure);
        self.report_actor_state_holes(Some(span));
        self.env.restore_ownership(&ownership);
    }

    fn run_loop_edge_defers(&mut self, label: Option<&str>, span: &Span) {
        let Some(defers) = self.env.loop_edge_defers(label) else {
            self.errors.push(
                TypeError::new(
                    TypeErrorKind::CheckerInvariant,
                    span.clone(),
                    "cannot determine deferred move-state for this loop exit. Report this compiler bug",
                )
                .with_suggestion(
                    "check that the loop label names an active enclosing loop".to_string(),
                ),
            );
            return;
        };
        self.run_deferred_actions(&defers);
    }

    /// Check a `break` or `continue`: it must sit in a loop, and a label must
    /// name an enclosing one. Only an exit that reaches a loop carries that
    /// loop's deferred cleanup and move state.
    fn check_loop_exit(&mut self, label: Option<&Ident>, span: &Span, edge: crate::env::LoopEdge) {
        let label_name = label.map(|ident| ident.name.as_str());
        if self.reject_deferred_loop_exit(label_name, span) {
            return;
        }
        let keyword = match edge {
            crate::env::LoopEdge::Break => "break",
            crate::env::LoopEdge::Continue => "continue",
        };
        if self.loop_depth == 0 {
            self.errors.push(TypeError::new(
                TypeErrorKind::BreakOutsideLoop,
                span.clone(),
                format!("{keyword} used outside of a loop"),
            ));
            return;
        }
        if let Some(lbl) = label {
            if !self
                .loop_labels
                .iter()
                .any(|label| label == lbl.name.as_str())
            {
                self.errors.push(TypeError::new(
                    TypeErrorKind::UnknownLoopLabel,
                    span.clone(),
                    format!("unknown loop label `@{lbl}`"),
                ));
                return;
            }
        }
        self.run_loop_edge_defers(label_name, span);
        self.env.record_loop_exit(label_name, edge);
    }

    /// The error for assigning to an immutable binding. A consuming parameter
    /// keeps its mode in the suggested declaration.
    fn immutable_assignment(&self, span: &Span, name: Ident) -> TypeError {
        // Machine normalization binds each payload field under this prefix.
        if let Some(field) = name.name.as_str().strip_prefix("_$machine_state_") {
            return TypeError::new(
                TypeErrorKind::MutabilityError,
                span.clone(),
                format!("cannot assign to `state.{field}` here"),
            )
            .with_suggestion(
                "a guard, an initial constructor, and a region's rule or hook only read the \
                 payload of an enclosing state; change it in a rule of the state that declares it",
            );
        }
        let (ownership, receiver) = self.env.lookup_ref(name).map_or(
            (crate::ParameterOwnership::Borrow, false),
            |binding| {
                // A handler parameter that consumes without a written
                // `consume` is made mutable with `var`, as written.
                let ownership = if binding.consume_implied {
                    crate::ParameterOwnership::Borrow
                } else {
                    binding.parameter_ownership
                };
                (ownership, binding.is_receiver())
            },
        );
        TypeError::mutability_error(span.clone(), name.name.as_str(), ownership, receiver)
    }

    /// The declared type of an annotated `let`/`var`, given the annotation and
    /// the type synthesized for the initializer.
    ///
    /// For most annotations the initializer's own (possibly more specific) type
    /// is the better binding type — it survives unification and keeps literal
    /// widths and inferred generic arguments. A `dyn Trait` annotation is the
    /// exception: the initializer is a CONCRETE type that has been *erased* by
    /// a recorded `T → dyn Trait` coercion, so its storage is a two-word fat
    /// pointer, not the concrete layout. Keeping the concrete type here makes
    /// the checker and HIR disagree about the binding — HIR lowers the slot
    /// from the annotation (`dyn Trait`) while every checker-derived fact about
    /// later uses (method resolution, `clone`, assignment) speaks about the
    /// concrete type. That disagreement reinterprets the fat pointer as the
    /// concrete layout and puts raw memory into value channels.
    ///
    /// A `dyn Trait`-annotated binding therefore carries the trait-object type,
    /// exactly as a `dyn Trait` function parameter does.
    fn annotated_binding_ty(&self, expected: &Ty, actual: Ty) -> Ty {
        if matches!(actual, Ty::Error) {
            return actual;
        }
        let resolved_expected = self.subst.resolve(expected);
        // An annotation that names no type already has its error; the binding
        // carries that, so its uses and warnings add no second report.
        if resolved_expected.contains_error() {
            return resolved_expected;
        }
        // An initializer that always leaves produces no value, so the binding
        // keeps the type it declares.
        if matches!(self.subst.resolve(&actual), Ty::Never) {
            return resolved_expected;
        }
        if let (Ty::Generator { producers, .. }, Some((yields, returns))) =
            (&actual, resolved_expected.as_generator())
        {
            return Ty::Generator {
                yields: Box::new(yields.clone()),
                returns: Box::new(returns.clone()),
                producers: producers.clone(),
            };
        }
        if resolved_expected.contains_callable()
            || matches!(resolved_expected, Ty::TraitObject { .. })
            || matches!(
                &resolved_expected,
                Ty::Named { head, .. } if head.nominal().is_some_and(|id| {
                    self.type_aliases.contains_key(&id.declaration())
                })
            )
        {
            return resolved_expected;
        }
        // The local exposes the widths in its annotation, even while the
        // initializer's literal slots are waiting for other uses. Apply the
        // annotation to a local copy to retain nested generator producers and
        // other refinements carried by the value.
        if actual.has_inference_var() || actual.contains_open_literal() {
            let resolved = self.subst.resolve(&actual);
            if resolved.contains_open_literal() {
                let mut binding = crate::ty::Substitution::new();
                if crate::unify::coerce(&mut binding, &resolved_expected, &resolved).is_ok() {
                    return binding.resolve(&resolved);
                }
            }
        }
        actual
    }

    /// `stmt_span` is the whole statement's span; it reaches past the
    /// expression's own span when a `;` ends the statement.
    fn synthesize_discarded_expression(
        &mut self,
        expr: &Expr,
        span: &Span,
        stmt_span: &Span,
    ) -> Ty {
        self.task_lifetimes
            .discarded_values
            .insert(SpanKey::in_module(span, self.current_module_idx));
        let ty = self.synthesize(expr, span);
        self.refuse_dropped_result(&ty, span);
        if stmt_span.end <= span.end {
            self.refuse_discarded_block_value(expr, &ty, span);
        }
        // An effect-position place read borrows the existing value. A
        // produced temporary is owned and released here.
        if self.expr_place(expr).is_none() {
            self.record_expression_cleanup_effect(expr, span, &ty);
        }
        ty
    }

    /// Every `Result` carries a failure that a statement would silently
    /// discard. An explicit binding records that choice.
    fn refuse_dropped_result(&mut self, ty: &Ty, span: &Span) {
        let resolved = self.subst.resolve(ty);
        let task = match &resolved {
            Ty::Task(result) => Some(&**result),
            _ => None,
        };
        let Some((_, error)) = task.unwrap_or(&resolved).as_result() else {
            return;
        };
        // The runtime reports an actor that crashes, so a forked call may run
        // on its own when its handler declares no failure.
        let declares_no_failure = matches!(
            error,
            Ty::Named { head, args }
                if *head == crate::KnownDecl::ActorError.head()
                    && matches!(args.first(), Some(Ty::Named { head, .. })
                        if *head == crate::KnownDecl::Never.head())
        );
        if task.is_some() && declares_no_failure {
            return;
        }
        let code = TypeErrorKind::ResultDropped.as_kind_str();
        let error = error.user_facing();
        let (message, help) = if task.is_some() {
            (
                format!("{code}: nothing reads this task's `Result` with error type `{error}`"),
                "keep the task and `await` it, or discard its failure deliberately with \
                 `let _ = <task>;`",
            )
        } else {
            (
                format!("{code}: discarded `Result` with error type `{error}`"),
                if self.deferred_body.is_some() {
                    "handle it inside the action with `match` or `handle`, or discard it \
                     deliberately with `defer { let _ = <expr>; }`"
                } else {
                    "handle it with `?`, `match` or `handle`, or discard it deliberately with \
                     `let _ = <expr>;`"
                },
            )
        };
        self.report_error_with_suggestions(
            TypeErrorKind::ResultDropped,
            span,
            message,
            vec![help.to_string()],
        );
    }

    /// Refuse the `Result`s that end the branches of a statement whose value
    /// nothing uses, such as `if ready { save() }`. The branches are checked
    /// already; a statement inside one was refused when it was checked.
    fn refuse_results_dropped_by_stmt(&mut self, stmt: &Stmt) {
        match stmt {
            Stmt::If {
                then_block,
                else_block,
                ..
            } => {
                self.refuse_results_dropped_by_block(then_block, true);
                if let Some(hew_parser::ast::ElseBlock { block, if_stmt, .. }) = else_block {
                    if let Some(block) = block {
                        self.refuse_results_dropped_by_block(block, true);
                    }
                    if let Some(if_stmt) = if_stmt {
                        self.refuse_results_dropped_by_stmt(&if_stmt.0);
                    }
                }
            }
            Stmt::IfLet {
                body, else_body, ..
            } => {
                self.refuse_results_dropped_by_block(body, true);
                if let Some(else_body) = else_body {
                    self.refuse_results_dropped_by_expr(else_body, true);
                }
            }
            Stmt::Match { arms, .. } => {
                for arm in arms {
                    self.refuse_results_dropped_by_expr(&arm.body, true);
                }
            }
            _ => {}
        }
    }

    /// `in_branch` says that the block is a branch of an `if` or `match`, which
    /// may not drop any value; a loop body or a deferred action drops all but
    /// a `Result`, as `f();` does.
    fn refuse_results_dropped_by_block(&mut self, block: &Block, in_branch: bool) {
        if let Some(tail) = &block.trailing_expr {
            self.refuse_results_dropped_by_expr(tail, in_branch);
        } else if let Some((stmt, _)) = block.stmts.last() {
            self.refuse_results_dropped_by_stmt(stmt);
        }
    }

    fn refuse_results_dropped_by_expr(&mut self, (expr, span): &Spanned<Expr>, in_branch: bool) {
        match expr {
            Expr::Block(block) => self.refuse_results_dropped_by_block(block, in_branch),
            Expr::If {
                then_block,
                else_block,
                ..
            } => {
                self.refuse_results_dropped_by_expr(then_block, true);
                if let Some(else_block) = else_block {
                    self.refuse_results_dropped_by_expr(else_block, true);
                }
            }
            Expr::IfLet {
                body, else_body, ..
            } => {
                self.refuse_results_dropped_by_block(body, true);
                if let Some(else_body) = else_body {
                    self.refuse_results_dropped_by_expr(else_body, true);
                }
            }
            Expr::Match { arms, .. } => {
                for arm in arms {
                    self.refuse_results_dropped_by_expr(&arm.body, true);
                }
            }
            _ => {
                let key = SpanKey::in_module(span, self.current_module_idx);
                if let Some(ty) = self.expr_types.get(&key).cloned() {
                    self.refuse_dropped_result(&ty, span);
                    if in_branch {
                        self.refuse_dropped_branch_value(&ty, span);
                    }
                }
            }
        }
    }

    /// A block-like form at statement start ends the statement at its `}`
    /// (HEW-SPEC-2026 §12.2), so a value it produces there is dropped. Without
    /// a `;` that says so, refuse a value other than `()`: the source most
    /// likely meant the block as an operand (`unsafe { f() } - 1` written
    /// across a line break).
    fn refuse_discarded_block_value(&mut self, expr: &Expr, ty: &Ty, span: &Span) {
        let block_like = match expr {
            Expr::Handle { operand, .. } => &operand.0,
            other => other,
        };
        if !matches!(
            block_like,
            Expr::Block(_)
                | Expr::UnsafeBlock(_)
                | Expr::With { .. }
                | Expr::Scope { .. }
                | Expr::ScopeDeadline { .. }
                | Expr::Select { .. }
                | Expr::GenBlock { .. }
        ) {
            return;
        }
        let ty = self.subst.resolve(ty);
        if matches!(ty, Ty::Unit | Ty::Never | Ty::Error | Ty::Var(_)) {
            return;
        }
        self.report_error_with_suggestions(
            TypeErrorKind::BlockStatementValue,
            span,
            format!(
                "E_BLOCK_STATEMENT_VALUE: this block ends its statement, so its `{}` value is \
                 dropped",
                ty.user_facing()
            ),
            vec![
                "wrap the block in parentheses to use its value in an expression".to_string(),
                "discard the value deliberately with `let _ = <block>;`".to_string(),
            ],
        );
    }

    /// Refuse a value other than `()` that ends a branch of an `if` or `match`
    /// statement: nothing reads the statement's value. A dropped `Result` has
    /// its own diagnostic.
    fn refuse_dropped_branch_value(&mut self, ty: &Ty, span: &Span) {
        let ty = self.subst.resolve(ty);
        if matches!(ty, Ty::Unit | Ty::Never | Ty::Error | Ty::Var(_)) || ty.as_result().is_some() {
            return;
        }
        self.report_error_with_suggestions(
            TypeErrorKind::BlockStatementValue,
            span,
            format!(
                "nothing uses the value of this `if` or `match`, so the `{}` here is dropped",
                ty.user_facing()
            ),
            vec![
                "add `;` after the value to discard it, inside `{ }` in a `match` arm".to_string(),
                "bind the whole `if` or `match` with `let` to use its value".to_string(),
            ],
        );
    }

    /// The impl method an implicit call on a concrete receiver runs, with its
    /// applied signature and impl arguments.
    fn checked_for_implementation(
        &mut self,
        receiver: &Ty,
        required_trait: crate::DefId,
        method: &str,
    ) -> Option<(crate::DefId, crate::FnSig, Vec<Ty>)> {
        if Self::canonical_primitive_or_builtin_key(receiver).is_some() {
            let (declaring, signature, arguments) = self
                .select_primitive_trait_method(receiver, method, Some(required_trait))
                .ok()??;
            if declaring != required_trait {
                return None;
            }
            let declaration = signature.impl_method.as_ref()?.declaration;
            return Some((declaration, signature, arguments));
        }
        let super::dispatch_table::MethodSelection::Unique(_, declaration, Some(arguments)) =
            self.select_trait_method_by_name(receiver, required_trait, method)
        else {
            return None;
        };
        let signature = self.selected_dot_method_sig(receiver, declaration, Some(&arguments))?;
        Some((declaration, signature, arguments))
    }

    /// Select an implicit receiver call through the same bound/impl selectors
    /// ordinary method calls use, without manufacturing an AST call site.
    fn checked_for_method(
        &mut self,
        receiver: &Ty,
        required_trait: crate::DefId,
        method: &str,
        span: &Span,
    ) -> Option<super::types::CheckedForMethod> {
        let receiver = self.method_receiver_type(&self.normalize_for_use(receiver), method, span);
        let mut impl_args = Vec::new();
        let (signature, target, parameter, trait_args) =
            if let Some(parameter) = self.register_projection_bound_subject(&receiver) {
                let (bounds, hits) = self.bound_receiver_method_candidates(
                    parameter,
                    &receiver,
                    method,
                    Some(required_trait),
                );
                let [(declaring, signature)] = hits.as_slice() else {
                    return None;
                };
                let selected: Vec<_> = bounds
                    .into_iter()
                    .filter(|bound| bound.trait_id == *declaring)
                    .collect();
                let [bound] = selected.as_slice() else {
                    return None;
                };
                let (signature, _, _) = self.instantiate_bound_method_signature(
                    receiver.clone(),
                    *declaring,
                    signature.clone(),
                    &selected,
                );
                let (declaring_trait, method) = self.trait_method_ids_of(*declaring, method)?;
                self.record_trait_dispatch_site(&receiver, bound, method, &[], span);
                (
                    signature,
                    CallTarget::StaticTraitMethod {
                        declaring_trait,
                        method,
                    },
                    Some(parameter),
                    bound.args.clone(),
                )
            } else if let Ty::TraitObject { traits } = &receiver {
                let slot = self.dyn_layout_slot_of(traits, required_trait, method, span)?;
                let bound = &traits[slot.bound];
                let mut signature = self.lookup_trait_method(slot.trait_id, method)?;
                self.apply_trait_object_bound_substitutions(&mut signature, bound);
                (
                    signature,
                    CallTarget::DynamicVtable {
                        declaring_trait: slot.declaring_trait,
                        method: slot.method,
                        slot: slot.slot,
                    },
                    None,
                    bound.args.clone(),
                )
            } else {
                let (declaration, signature, arguments) =
                    self.checked_for_implementation(&receiver, required_trait, method)?;
                self.record_selected_implementation(declaration, arguments.iter().cloned(), span);
                impl_args = arguments;
                (
                    signature,
                    CallTarget::ImplMethod(declaration),
                    None,
                    Vec::new(),
                )
            };
        if !signature.params.is_empty() || !signature.type_params.is_empty() {
            return None;
        }
        let return_type = self.project_assoc_types(&signature.return_type);
        let return_type = self
            .register_projection_bound_subject(&return_type)
            .map_or(return_type, Ty::param);
        Some(super::types::CheckedForMethod {
            target,
            receiver_parameter: parameter,
            trait_args,
            impl_args,
            requires_mutable_receiver: signature.requires_mutable_receiver,
            consumes_receiver: signature.consumes_receiver,
            receiver_update: signature.receiver_update,
            return_type,
        })
    }

    fn check_iterator_loop(
        &mut self,
        iterable: &Spanned<Expr>,
        receiver: &Ty,
        span: &Span,
    ) -> Option<Ty> {
        let iterator = self.lang_trait(crate::LangItem::Iterator)?;
        let into_iterator = self.lang_trait(crate::LangItem::IntoIterator)?;
        let item_type = if self.width_dependent_receiver(receiver, "into_iter")
            || self.width_dependent_receiver(receiver, "next")
        {
            self.defer_numeric_iteration(receiver, iterator, into_iterator, span)?
        } else {
            self.record_iterator_plan(receiver, iterator, into_iterator, span)?
        };
        let candidates = self.callable_candidates_for_expr(&iterable.0, &iterable.1);
        self.record_iteration_effect(span, receiver, candidates);
        Some(item_type)
    }

    pub(super) fn record_iterator_plan(
        &mut self,
        receiver: &Ty,
        iterator: crate::DefId,
        into_iterator: crate::DefId,
        span: &Span,
    ) -> Option<Ty> {
        let plan = self.iterator_method_plan(receiver, iterator, into_iterator, span)?;
        self.record_iterator_protocol_effects(span, receiver, &plan);
        let ty = plan.item_type.clone();
        self.for_loop_plans
            .insert(SpanKey::in_module(span, self.current_module_idx), plan);
        Some(ty)
    }

    pub(super) fn iterator_method_plan(
        &mut self,
        receiver: &Ty,
        iterator: crate::DefId,
        into_iterator: crate::DefId,
        span: &Span,
    ) -> Option<super::types::CheckedForLoop> {
        let into_iter = if self.prove_at_instances(span, |checker| {
            checker.type_satisfies_trait(receiver, into_iterator)
        }) {
            self.defer_inferred_receiver_bound(receiver, into_iterator, span);
            Some(self.checked_for_method(receiver, into_iterator, "into_iter", span)?)
        } else {
            None
        };
        let cursor_type = into_iter
            .as_ref()
            .map_or_else(|| receiver.clone(), |call| call.return_type.clone());
        if !self.prove_at_instances(span, |checker| {
            checker.type_satisfies_trait(&cursor_type, iterator)
        }) {
            return None;
        }
        let next = self.checked_for_method(&cursor_type, iterator, "next", span)?;
        if !next.requires_mutable_receiver {
            return None;
        }
        let Ty::Named {
            head: crate::TypeHead::Builtin(BuiltinType::Option),
            args,
        } = &next.return_type
        else {
            return None;
        };
        let [item_type] = args.as_slice() else {
            return None;
        };
        let item_type = item_type.clone();
        Some(super::types::CheckedForLoop {
            item_type,
            kind: super::types::CheckedForLoopKind::Iterator(Box::new(
                super::types::CheckedIteratorLoop {
                    into_iter,
                    next,
                    cursor_type,
                },
            )),
        })
    }

    /// A direct loop needs no independent cursor. Use the same slot loans
    /// as iteration over the vector itself when a snapshot cannot be copied.
    fn borrows_vector_cursor(&mut self, iterable: &Spanned<Expr>, item: &Ty) -> bool {
        let Some((_, signature)) = self.builtin_vec_method_sigs.get("iter") else {
            return false;
        };
        let Some(origin) = &signature.impl_method else {
            return false;
        };
        matches!(iterable.0, Expr::MethodCall { .. })
            && self.selected_callable_declaration_at(&SpanKey::in_module(
                &iterable.1,
                self.current_module_idx,
            )) == Some(origin.declaration)
            && self.vec_iteration_element_mode(item, &iterable.1)
                == Some(super::types::VecIterationMode::Borrow)
    }

    /// Whether the vector a loop walks stays with an owner the loop cannot
    /// release, so a cursor would share every element instead of moving it out.
    /// Stepping by index costs the same there, and lets an element that is only
    /// read stay in the vector.
    ///
    /// A whole parameter is left to the cursor: its caller may hand over the
    /// last use. So is actor state or a closure capture that the body may
    /// replace, because the cursor then holds the only reference.
    fn vector_outlives_loop(&self, iterable: &Expr, body: &Block) -> bool {
        let Some((root, path)) = self.expr_place(iterable) else {
            return false;
        };
        let Some(binding) = self.env.lookup_ref(root) else {
            return false;
        };
        let actor_state = self.actor_field_binding_ids.contains_key(&binding.id);
        if actor_state || self.is_capture_binding(binding.id) {
            let mut state = StateReach {
                checker: self,
                field: root.name.as_str(),
                actor_state,
                reached: false,
            };
            super::lints::walk_block(body, &mut state);
            return !state.reached;
        }
        !binding.is_mutable
            && !self.owns_scrutinee_place(root, &path)
            && (!binding.is_param() || !path.is_empty())
    }

    fn check_for_iterable(
        &mut self,
        iterable: &Spanned<Expr>,
        body: &Block,
        span: &Span,
    ) -> Option<Ty> {
        use crate::runtime_call::{ArrayValueOp, RuntimeCallFamily, VecValueOp};
        use crate::CheckedForLoopKind as Kind;

        let outer = self
            .direct_for_iterable
            .replace(SpanKey::in_module(&iterable.1, self.current_module_idx));
        let ty = self.synthesize(&iterable.0, &iterable.1);
        self.direct_for_iterable = outer;
        let receiver = self.normalize_for_use(&ty);
        let (item_type, kind) = if let Some((yields, _)) = receiver.as_generator() {
            let candidates = self.callable_candidates_for_expr(&iterable.0, &iterable.1);
            self.record_generator_loop(span, &receiver, candidates);
            (yields.clone(), Kind::Generator)
        } else {
            match &receiver {
                Ty::Array(inner, _) => Kind::sequence(
                    (**inner).clone(),
                    RuntimeCallFamily::Array(ArrayValueOp::Len),
                    self.vec_iteration_element_mode(inner, &iterable.1)
                        == Some(super::types::VecIterationMode::Borrow),
                ),
                Ty::Named {
                    head: crate::TypeHead::Builtin(BuiltinType::Range),
                    args,
                } if args.len() == 1 => (args[0].clone(), Kind::Range),
                Ty::Named {
                    head: crate::TypeHead::Builtin(BuiltinType::Stream),
                    args,
                } => (self.check_for_stream_item(iterable, args), Kind::Stream),
                Ty::String => Kind::sequence(Ty::Char, RuntimeCallFamily::StringByteLen, false),
                Ty::Bytes => Kind::sequence(Ty::U8, RuntimeCallFamily::BytesLen, false),
                Ty::Named {
                    head: crate::TypeHead::Builtin(BuiltinType::Vec),
                    args,
                } if args.is_empty() => {
                    self.report_error(
                        TypeErrorKind::CheckerInvariant,
                        &iterable.1,
                        "`for` reached a Vec without an element type; report this compiler bug"
                            .to_string(),
                    );
                    return Some(Ty::Error);
                }
                Ty::Named {
                    head: crate::TypeHead::Builtin(BuiltinType::Vec),
                    args,
                } if args.len() == 1
                    && self.vec_iteration_element_mode(&args[0], &iterable.1)
                        == Some(super::types::VecIterationMode::Borrow) =>
                {
                    Kind::sequence(
                        args[0].clone(),
                        RuntimeCallFamily::Vector(VecValueOp::Len),
                        true,
                    )
                }
                Ty::Named {
                    head: crate::TypeHead::Builtin(BuiltinType::Vec),
                    args,
                } if args.len() == 1 && self.vector_outlives_loop(&iterable.0, body) => {
                    Kind::sequence(
                        args[0].clone(),
                        RuntimeCallFamily::Vector(VecValueOp::Len),
                        false,
                    )
                }
                Ty::Named {
                    head: crate::TypeHead::Builtin(BuiltinType::VecIter),
                    args,
                } if args.len() == 1 && self.borrows_vector_cursor(iterable, &args[0]) => {
                    // The loop runs over the vector itself, so the program
                    // never instantiates the snapshot `iter` takes.
                    self.forget_generic_instantiation(&iterable.1);
                    (
                        args[0].clone(),
                        Kind::Sequence {
                            length: RuntimeCallFamily::Vector(VecValueOp::Len),
                            borrowed: true,
                            iter_receiver: true,
                        },
                    )
                }
                Ty::Error => return Some(Ty::Error),
                Ty::Never => (Ty::Never, Kind::Diverges),
                _ => return self.check_iterator_loop(iterable, &receiver, span),
            }
        };
        // The loop takes a stream or generator from its source: a closure or
        // fork that iterates a captured one consumes its capture.
        if matches!(kind, Kind::Stream | Kind::Generator) {
            self.record_value_transfer(&iterable.0, &iterable.1);
        }
        if item_type != Ty::Error {
            self.record_direct_loop(&item_type, kind, &iterable.1, span);
        }
        Some(item_type)
    }

    /// Record the plan of a loop that needs no iterator. One that steps by
    /// index and does not borrow copies each element.
    fn record_direct_loop(
        &mut self,
        item_type: &Ty,
        kind: super::types::CheckedForLoopKind,
        source: &Span,
        span: &Span,
    ) {
        if matches!(
            kind,
            super::types::CheckedForLoopKind::Sequence {
                borrowed: false,
                ..
            }
        ) {
            self.require_element_copy("for", "element", item_type, source);
        }
        self.for_loop_plans.insert(
            SpanKey::in_module(span, self.current_module_idx),
            super::types::CheckedForLoop {
                item_type: item_type.clone(),
                kind,
            },
        );
    }

    fn check_for_stream_item(&mut self, iterable: &Spanned<Expr>, args: &[Ty]) -> Ty {
        self.mark_body_suspends("stream iteration", &iterable.1);
        let Some(inner) = args.first() else {
            self.report_error(
                TypeErrorKind::InferenceFailed,
                &iterable.1,
                "`for` over a stream requires a resolved element type; specify the type yielded by the stream".to_string(),
            );
            return Ty::Error;
        };
        if let Some(handler) = self.stream_source_actor_handler(&iterable.0) {
            if !self.receive_generator_methods.contains(&handler) {
                self.report_error(
                    TypeErrorKind::NotIterable,
                    &iterable.1,
                    format!(
                        "`for` over actor method `{}` requires a `receive gen fn`",
                        self.defs.path(handler)
                    ),
                );
                return Ty::Error;
            }
            let resolved_inner = self.subst.resolve(inner);
            if resolved_inner.has_inference_var() {
                self.report_error(
                    TypeErrorKind::InferenceFailed,
                    &iterable.1,
                    "`for` over a generator receive fn requires a resolved element type; declare the yielded type"
                        .to_string(),
                );
                return Ty::Error;
            }
            return resolved_inner;
        }
        let inner = Self::stream_element_type(args);
        if let Some((kind, reason)) = self.element_admission_refusal(&self.subst.resolve(&inner)) {
            self.report_error(
                kind,
                &iterable.1,
                format!(
                    "`Stream<{}>` is not supported in a `for` loop: {reason}",
                    inner.user_facing()
                ),
            );
            return Ty::Error;
        }
        inner
    }

    /// Reassigning a `var` whose type was inferred from a closure literal
    /// joins the two closures the way `if`/`else` and array literals already
    /// join them: the binding widens to the written callable shape both hold.
    /// A binding whose callable type was written stays authoritative, so its
    /// assignment goes through the ordinary check.
    fn rebind_inferred_closure_binding(
        &mut self,
        target: &Expr,
        value: &Spanned<Expr>,
        target_ty: &Ty,
    ) -> Option<Ty> {
        let Expr::Ident(name) = target else {
            return None;
        };
        // `Ty::Closure` is the type of one closure literal; a written binding
        // type is a `Ty::Function`, which needs no widening.
        if !matches!(
            self.subst.resolve(target_ty).callable_body(),
            Ty::Closure { .. }
        ) {
            return None;
        }
        let value_ty = if matches!(self.subst.resolve(target_ty), Ty::GenericCallable { .. }) {
            // The environment may change, but a universally quantified slot
            // keeps the signature established by its initializer.
            let Ty::GenericCallable {
                parameters,
                callable,
            } = self.subst.resolve(target_ty)
            else {
                unreachable!()
            };
            let (capabilities, params, ret) = callable.callable_signature().expect("callable slot");
            let expected = Ty::GenericCallable {
                parameters,
                callable: Box::new(Ty::Function {
                    capabilities,
                    params: params.to_vec(),
                    ret: Box::new(ret.clone()),
                }),
            };
            self.check_against(&value.0, &value.1, &expected)
        } else {
            self.synthesize(&value.0, &value.1)
        };
        if !matches!(
            self.subst.resolve(&value_ty).callable_body(),
            Ty::Closure { .. } | Ty::Function { .. }
        ) {
            return None;
        }
        let joined = self.join_callable_values(target_ty, &value_ty, &value.1);
        self.env.widen_ty(*name, joined.clone());
        Some(joined)
    }

    pub(super) fn assignment_root_binding_name(&self, expr: &Expr) -> Option<Ident> {
        hew_parser::stack::ensure_sufficient_stack(|| self.assignment_root_binding_name_inner(expr))
    }

    fn assignment_root_binding_name_inner(&self, expr: &Expr) -> Option<Ident> {
        match expr {
            Expr::Ident(name) => Some(*name),
            Expr::FieldAccess { object, field } => {
                // The receiver is not a binding: `self.items[0]` is rooted in
                // the state binding `items`, exactly where the bare spelling
                // roots it. Without this the mutability and written-ness rules
                // keyed on the root would look up a binding called `self`,
                // find none, and silently pass a write they must reject.
                if let Some(state_field) =
                    self.actor_self_state_field(&object.0, field.0.name.as_str())
                {
                    return Some(state_field);
                }
                self.assignment_root_binding_name(&object.0)
            }
            Expr::Index { object, .. } => self.assignment_root_binding_name(&object.0),
            _ => None,
        }
    }

    /// The value of `x op= v` on a concrete numeric `x` meets `x` as the right
    /// operand of `x op v` does, and the result must be `x`'s type: an open
    /// literal or a default-width constant takes the type, and a concrete
    /// operand of a narrower type in the same family converts to it.
    fn check_compound_value(&mut self, value: &Spanned<Expr>, target: &Ty) {
        if self.is_coercible_numeric(&value.0, &value.1) {
            self.check_against(&value.0, &value.1, target);
            return;
        }
        let value_ty = self.synthesize(&value.0, &value.1);
        let resolved = self.normalize_for_use(&value_ty);
        if !resolved.is_numeric() || resolved.is_numeric_literal() {
            self.expect_type(target, &value_ty, &value.1);
            return;
        }
        let common = super::coerce::common_numeric_type(&resolved, target, self.pointer_width());
        if common.as_ref() == Some(target) {
            if resolved != *target {
                self.numeric_operand_coercions.insert(
                    SpanKey::in_module(&value.1, self.current_module_idx),
                    target.clone(),
                );
            }
        } else {
            let mut error = super::coerce::numeric_mismatch(&resolved, target, &value.1);
            error.source_module = self.current_diagnostic_source_module();
            self.errors.push(error);
        }
    }

    /// `x op= v` applies to: every operator on an integer, arithmetic on a
    /// float, `&= |= ^=` on `bool`, and `+=` alone to join a `string` or
    /// `bytes`. A time value (`duration`, `instant`, `timestamp`) is checked
    /// against its value by `check_time_compound`. Any other target has no
    /// compound assignment.
    fn check_compound_operator(
        &mut self,
        op: hew_parser::ast::CompoundAssignOp,
        target: &Ty,
        span: &Span,
    ) {
        use hew_parser::ast::CompoundAssignOp as Op;
        let arithmetic = matches!(
            op,
            Op::Add | Op::Subtract | Op::Multiply | Op::Divide | Op::Modulo
        );
        if !arithmetic && matches!(target, Ty::IntLiteral { .. }) {
            self.require_integer_class(target, span);
        }
        let admitted = match target {
            Ty::Var(_) | Ty::Error => true,
            Ty::Bool => matches!(op, Op::BitAnd | Op::BitOr | Op::BitXor),
            Ty::String | Ty::Bytes => op == Op::Add,
            ty if ty.is_integer() => true,
            ty => {
                arithmetic
                    && (ty.is_numeric_literal() || ty.is_float() || self.is_numeric_parameter(ty))
            }
        };
        if admitted {
            return;
        }
        self.report_error(
            TypeErrorKind::BinaryOperandTypes,
            span,
            format!(
                "cannot apply `{}=` to `{}`",
                op.binary(),
                target.user_facing()
            ),
        );
    }

    /// `x op= v` on a `duration`, `instant` or `timestamp` stores `x op v`
    /// in `x`: the operation must apply to the two types, as it does in the
    /// binary form, and give back the target's type.
    fn check_time_compound(
        &mut self,
        op: hew_parser::ast::CompoundAssignOp,
        target_ty: &Ty,
        value: &Spanned<Expr>,
        span: &Span,
    ) {
        let value_ty = self.synthesize(&value.0, &value.1);
        let value_ty = self.normalize_for_use(&value_ty);
        if matches!(value_ty, Ty::Error) {
            return;
        }
        let binary = op.binary();
        if target_ty.is_duration()
            && matches!(
                binary,
                hew_parser::ast::BinaryOp::Multiply | hew_parser::ast::BinaryOp::Divide
            )
            && !self.settle_duration_count(binary, &value.1, &value_ty)
        {
            return;
        }
        match super::expressions::synthesize::duration_arithmetic_result(
            binary, target_ty, &value_ty,
        ) {
            Some(result) if result == *target_ty => {}
            Some(result) => self.report_error(
                TypeErrorKind::BinaryOperandTypes,
                span,
                format!(
                    "cannot apply `{binary}=` to `{}` and `{}`: `{} {binary} {}` is `{}`",
                    target_ty.user_facing(),
                    value_ty.user_facing(),
                    target_ty.user_facing(),
                    value_ty.user_facing(),
                    result.user_facing()
                ),
            ),
            None => self.report_error(
                TypeErrorKind::BinaryOperandTypes,
                span,
                format!(
                    "cannot apply `{binary}=` to `{}` and `{}`",
                    target_ty.user_facing(),
                    value_ty.user_facing()
                ),
            ),
        }
    }

    fn stream_source_actor_handler(&mut self, iterable: &Expr) -> Option<crate::DefId> {
        let Expr::MethodCall {
            receiver, method, ..
        } = iterable
        else {
            return None;
        };
        // The iterable was synthesized already; a second pass over the
        // receiver would read a handle the call just consumed.
        let key = super::SpanKey::in_module(&receiver.1, self.current_module_idx);
        let receiver_ty = self.expr_types.get(&key).map(|ty| self.subst.resolve(ty))?;
        let actor_ty = match receiver_ty.as_local_actor_ref() {
            Some(actor_ty) => self.subst.resolve(actor_ty),
            None => return None,
        };
        let Ty::Named { head, .. } = actor_ty else {
            return None;
        };
        let method = method.0.name.as_str();
        self.actor_member(head, method, crate::DeclarationKind::ActorReceive)
            .or_else(|| self.actor_member(head, method, crate::DeclarationKind::ActorMethod))
    }

    /// Determine the type of the last statement in a block (the statement that
    /// produces the block's value when there is no trailing expression).
    ///
    /// If/IfLet/Match/Return/Break/Continue are value-producing in tail position
    /// and delegate to `check_stmt_as_expr`.  A break-less `loop {}` diverges
    /// (type `Never`), allowing `if cond { value } else { loop {} }` to unify
    /// the branch types without forcing the whole expression to `Unit`.
    fn check_last_stmt_type(&mut self, stmt: &Stmt, span: &Span, expected: Option<&Ty>) -> Ty {
        match stmt {
            Stmt::If { .. }
            | Stmt::IfLet { .. }
            | Stmt::Match { .. }
            | Stmt::Return(_)
            | Stmt::Break { .. }
            | Stmt::Continue { .. } => self.check_stmt_as_expr(stmt, span, expected),
            Stmt::Expression((expr, es)) => {
                let expr_ty = self.synthesize_discarded_expression(expr, es, span);
                if matches!(expr_ty, Ty::Never) {
                    Ty::Never
                } else {
                    Ty::Unit
                }
            }
            Stmt::Loop { label, body } => {
                self.check_stmt(stmt, span);
                if hew_parser::loop_body_has_break(body, *label) {
                    Ty::Unit
                } else {
                    Ty::Never
                }
            }
            _ => {
                self.check_stmt(stmt, span);
                Ty::Unit
            }
        }
    }

    pub(super) fn check_block(&mut self, block: &Block, expected: Option<&Ty>) -> Ty {
        self.env.push_scope();
        let num_stmts = block.stmts.len();
        let mut terminated = false;
        for (i, (stmt, span)) in block.stmts.iter().enumerate() {
            // If a previous statement was terminal, warn about this unreachable code
            if terminated {
                let end = block.trailing_expr.as_ref().map_or_else(
                    || block.stmts.last().map_or(span.end, |stmt| stmt.1.end),
                    |expr| expr.1.end,
                );
                self.warnings.push(TypeError {
                    fixes: vec![hew_parser::diagnostic::DiagnosticFix::replace(
                        "Remove unreachable code",
                        span.start..end,
                        "",
                        hew_parser::diagnostic::Applicability::MachineApplicable,
                    )],
                    severity: crate::error::Severity::Warning,
                    kind: TypeErrorKind::UnreachableCode,
                    span: span.clone(),
                    message: "unreachable code".to_string(),
                    notes: vec![],
                    suggestions: vec![
                        "remove this code or restructure the control flow".to_string()
                    ],
                    source_module: self.current_module.clone(),
                });
                // Still type-check the remaining statements for error coverage,
                // but only emit the unreachable warning once per block.
                for (s, sp) in &block.stmts[i..] {
                    self.check_stmt(s, sp);
                }
                self.emit_scope_warnings();
                return Ty::Never;
            }

            let is_last = i + 1 == num_stmts && block.trailing_expr.is_none();
            if is_last {
                let ty = self.check_last_stmt_type(stmt, span, expected);
                if !matches!(ty, Ty::Never) {
                    self.run_current_scope_defers();
                }
                self.emit_scope_warnings();
                return ty;
            }
            // Determine whether this non-tail statement terminates control flow.
            match stmt {
                Stmt::If { .. } | Stmt::IfLet { .. } | Stmt::Match { .. } => {
                    terminated = matches!(self.check_stmt_as_expr(stmt, span, None), Ty::Never);
                    self.refuse_results_dropped_by_stmt(stmt);
                }
                Stmt::Return(_) | Stmt::Break { .. } | Stmt::Continue { .. } => {
                    self.check_stmt(stmt, span);
                    terminated = true;
                }
                Stmt::Loop { label, body } => {
                    self.check_stmt(stmt, span);
                    // A break-less loop diverges; mark subsequent stmts unreachable.
                    terminated = !hew_parser::loop_body_has_break(body, *label);
                }
                _ => self.check_stmt(stmt, span),
            }
        }
        // If a trailing expression follows a terminal statement, it's unreachable
        let ty = if let Some(expr) = &block.trailing_expr {
            if terminated {
                self.warnings.push(TypeError {
                    fixes: vec![hew_parser::diagnostic::DiagnosticFix::replace(
                        "Remove unreachable code",
                        expr.1.clone(),
                        "",
                        hew_parser::diagnostic::Applicability::MachineApplicable,
                    )],
                    severity: crate::error::Severity::Warning,
                    kind: TypeErrorKind::UnreachableCode,
                    span: expr.1.clone(),
                    message: "unreachable code".to_string(),
                    notes: vec![],
                    suggestions: vec![
                        "remove this code or restructure the control flow".to_string()
                    ],
                    source_module: self.current_module.clone(),
                });
            }
            // When the block has a known expected type, use check_against so that
            // numeric literals coerce to the target width before any fallback
            // materialization. For all other expressions check_against falls
            // through to synthesize + expect_type, producing the same result as
            // before.
            let ty = if let Some(exp) = expected {
                self.check_against(&expr.0, &expr.1, exp)
            } else {
                self.synthesize(&expr.0, &expr.1)
            };
            self.record_value_transfer(&expr.0, &expr.1);
            ty
        } else {
            Ty::Unit
        };
        if !terminated && !matches!(ty, Ty::Never) {
            self.run_current_scope_defers();
        }
        self.emit_scope_warnings();
        ty
    }

    /// Check a statement-position `if` chain whose value is discarded, keeping
    /// each arm's ownership state separate and joining them at the end.
    ///
    /// Returns whether every path through the chain diverges, which is what the
    /// recursion needs to classify an `else if` link as a non-reaching arm.
    fn check_discarded_if_chain(
        &mut self,
        condition: &Spanned<Expr>,
        then_block: &Block,
        else_block: Option<&hew_parser::ast::ElseBlock>,
        span: &Span,
    ) -> bool {
        self.check_against(&condition.0, &condition.1, &Ty::Bool);
        let entry = self.env.ownership_snapshot();
        let then_ty = self.check_block(then_block, None);
        let then_exit = BranchArmExit {
            ownership: self.env.ownership_snapshot(),
            diverges: Self::arm_skips_join(&then_ty),
        };
        let then_skips_join = then_exit.diverges;
        let Some(eb) = else_block else {
            self.join_fall_through(&entry, then_exit, span);
            return false;
        };
        self.env.restore_ownership(&entry);
        let else_skips_join = if let Some(if_stmt) = &eb.if_stmt {
            if let Stmt::If {
                condition,
                then_block,
                else_block,
            } = &if_stmt.0
            {
                self.check_discarded_if_chain(
                    condition,
                    then_block,
                    else_block.as_ref(),
                    &if_stmt.1,
                )
            } else {
                self.check_stmt_inner(&if_stmt.0, &if_stmt.1);
                false
            }
        } else if let Some(block) = &eb.block {
            let else_ty = self.check_block(block, None);
            Self::arm_skips_join(&else_ty)
        } else {
            // `else` with neither a block nor a chained `if`: nothing runs on
            // that path, so it is the implicit fall-through.
            self.join_fall_through(&entry, then_exit, span);
            return false;
        };
        self.join_branch_ownership(
            &entry,
            &[
                then_exit,
                BranchArmExit {
                    ownership: self.env.ownership_snapshot(),
                    diverges: else_skips_join,
                },
            ],
            span,
        );
        then_skips_join && else_skips_join
    }

    /// Type-check the operand of a `return` against the enclosing function's
    /// declared return type.
    ///
    /// This is the single shared shell for ALL `return` positions: the two
    /// statement-position `Stmt::Return` arms (`check_stmt` and
    /// `check_stmt_as_expr`) and the expression-position `Expr::Return`
    /// (`synthesize`). Routing every position through one helper keeps the
    /// generator-Return extraction, the `Ty::Error` guard, the unit-vs-declared
    /// mismatch diagnostic, and the `#[on(crash)]` fail-closed gate identical
    /// across positions.
    ///
    /// The return *type* of the construct itself is always `Ty::Never` (a
    /// `return` diverges); callers assign that directly.
    pub(super) fn check_return_operand(&mut self, value: Option<&Spanned<Expr>>, span: &Span) {
        self.check_return_operand_inner(value, span);
        if self.reports_actor_state_at_exit() {
            self.report_actor_state_holes(Some(span));
        }
        if let Some(value) = value {
            self.record_task_return(value);
        }
        self.record_return_cleanup_effects();
        self.record_receiver_output(false);
    }

    fn check_return_operand_inner(&mut self, value: Option<&Spanned<Expr>>, span: &Span) {
        if self.deferred_body.is_some() {
            self.report_error(
                TypeErrorKind::DeferEscape,
                span,
                "return cannot escape a deferred body".to_string(),
            );
            return;
        }
        if self.inferred_lambda.is_some() {
            let ty = value.map_or(Ty::Unit, |(expr, span)| self.synthesize(expr, span));
            self.inferred_lambda
                .as_mut()
                .expect("inferred return context")
                .push_return(ty, span.clone());
            if let Some((expr, span)) = value {
                self.record_value_transfer(expr, span);
            }
            self.run_return_edge_defers(false);
            return;
        }
        if self.checking_actor_init {
            self.require_deferred_fields_initialized("return");
        }
        if let Some(expected) = self.current_return_type.clone() {
            // Inside a gen{} body, `current_return_type` is shaped as
            // `Generator<Y, R>`. A `return <expr>` targets the Return component R,
            // not the full Generator type, so `return 1` inside gen{} unifies
            // against i64 rather than Generator<Y, i64>.
            let effective_expected = if self.in_generator {
                let resolved = self.subst.resolve(&expected);
                match resolved.as_generator() {
                    Some((_, ret)) => ret.clone(),
                    None => expected,
                }
            } else if self.current_failure_edge.is_some() {
                self.result_return_coercions.insert(
                    SpanKey::in_module(span, self.current_module_idx),
                    super::ResultReturnKind::Success,
                );
                self.subst
                    .resolve(&expected)
                    .as_result()
                    .map_or(Ty::Error, |(success, _)| success.clone())
            } else {
                expected
            };
            // Guard: do not check against Ty::Error — it would silently suppress
            // mismatch diagnostics in the returned expression. Synthesize the value
            // instead so its own errors are still caught.
            if matches!(self.subst.resolve(&effective_expected), Ty::Error) {
                if let Some((val, vs)) = value {
                    self.synthesize(val, vs);
                }
            } else {
                match value {
                    Some((val, vs)) => {
                        self.check_against(val, vs, &effective_expected);
                    }
                    None if matches!(self.subst.resolve(&effective_expected), Ty::Var(_)) => {
                        self.expect_type(&effective_expected, &Ty::Unit, span);
                    }
                    None if effective_expected != Ty::Unit => {
                        self.errors.push(TypeError::return_type_mismatch(
                            span.clone(),
                            &effective_expected,
                            &Ty::Unit,
                        ));
                    }
                    _ => {}
                }
            }
        }
        if let Some((value, span)) = value {
            self.record_value_transfer(value, span);
        }
        self.run_return_edge_defers(false);
    }

    /// Check a statement that may serve as a block's trailing expression.
    /// Returns the "expression type" of the statement.
    pub(super) fn check_stmt_as_expr(
        &mut self,
        stmt: &Stmt,
        span: &Span,
        expected: Option<&Ty>,
    ) -> Ty {
        let statement = self.enter_generator_statement();
        let ty = self.check_stmt_as_expr_inner(stmt, span, expected);
        self.exit_generator_statement(statement, matches!(stmt, Stmt::Defer { .. }));
        ty
    }

    fn check_stmt_as_expr_inner(&mut self, stmt: &Stmt, span: &Span, expected: Option<&Ty>) -> Ty {
        match stmt {
            Stmt::If {
                condition,
                then_block,
                else_block,
            } => {
                self.check_against(&condition.0, &condition.1, &Ty::Bool);
                let entry = self.env.ownership_snapshot();
                // An `else if` link is itself a two-way branch, so recursing
                // gives the chain its join for free: each link restores to its
                // own entry, which is this arm's restored state.
                let (else_body, join_span) = match else_block {
                    Some(hew_parser::ast::ElseBlock {
                        if_stmt: Some(if_stmt),
                        ..
                    }) => (Some(BranchBody::Stmt(if_stmt)), &if_stmt.1),
                    Some(hew_parser::ast::ElseBlock {
                        block: Some(block), ..
                    }) => (Some(BranchBody::Block(block)), span),
                    _ => (None, span),
                };
                if let Some(else_body) = else_body {
                    let [(then_ty, then_exit), (else_ty, else_exit)] = self.check_two_way_join(
                        &entry,
                        BranchBody::Block(then_block),
                        None,
                        else_body,
                        expected,
                    );
                    self.join_branch_ownership(&entry, &[then_exit, else_exit], span);
                    self.unify_branches(&then_ty, &else_ty, join_span)
                } else {
                    let then_ty = self.check_block(then_block, expected);
                    let then_exit = BranchArmExit {
                        ownership: self.env.ownership_snapshot(),
                        diverges: Self::arm_skips_join(&then_ty),
                    };
                    self.join_fall_through(&entry, then_exit, span);
                    Ty::Unit
                }
            }
            Stmt::IfLet {
                conditions,
                body,
                else_body,
            } => {
                let cursors = self.generator_cursor_depth();
                let entry = self.check_condition(conditions, span);
                if let Some(else_expr) = else_body {
                    let [(then_ty, then_exit), (else_ty, else_exit)] = self.check_two_way_join(
                        &entry,
                        BranchBody::Block(body),
                        Some(cursors),
                        BranchBody::Expr(else_expr),
                        expected,
                    );
                    self.join_branch_ownership(&entry, &[then_exit, else_exit], span);
                    self.unify_branches(&then_ty, &else_ty, span)
                } else {
                    let then_ty = self.check_block(body, expected);
                    let then_exit = BranchArmExit {
                        ownership: self.env.ownership_snapshot(),
                        diverges: Self::arm_skips_join(&then_ty),
                    };
                    self.truncate_generator_cursors(cursors);
                    self.pop_scope_with_cleanup();
                    self.join_fall_through(&entry, then_exit, span);
                    Ty::Unit
                }
            }
            Stmt::Match { scrutinee, arms } => {
                let scr_ty = self.synthesize(&scrutinee.0, &scrutinee.1);
                let ty = self.check_match_expr(&scr_ty, scrutinee, arms, span, expected);
                self.record_type(span, &ty);
                ty
            }
            Stmt::Expression((expr, es)) => self.synthesize_discarded_expression(expr, es, span),
            Stmt::Return(value) => {
                self.check_return_operand(value.as_ref(), span);
                Ty::Never
            }
            Stmt::Break { .. } | Stmt::Continue { .. } => {
                self.check_stmt(stmt, span);
                Ty::Never
            }
            _ => {
                self.check_stmt(stmt, span);
                Ty::Unit
            }
        }
    }

    /// Does an identifier in `let`/binding position name a unit variant — a
    /// refutable tag-test that binds NOTHING — rather than introduce a fresh
    /// binder? This is the single authority for the let-side binder-vs-tag-test
    /// decision: `check_stmt`'s `let` arm uses it to skip `bind_pattern` for a
    /// unit-variant identifier (a `let None = … else { … }` / `let red = color
    /// else { … }` tag-test), and the borrowed-Rc escape scanner consults the
    /// SAME predicate so it never invents a dangerous-scope shadow for a name
    /// that did not actually bind. Detection is by resolution (a `::`-qualified
    /// path or a bare name resolving to a known unit variant), never by casing.
    pub(super) fn let_identifier_is_unit_variant(&self, name: &str) -> bool {
        name.contains("::")
            || name == "None"
            || self
                .bare_variant_owner(name, |_, variant| matches!(variant, VariantDef::Unit))
                .is_some()
    }

    pub(super) fn check_stmt(&mut self, stmt: &Stmt, span: &Span) {
        let statement = self.enter_generator_statement();
        self.check_stmt_inner(stmt, span);
        self.exit_generator_statement(statement, matches!(stmt, Stmt::Defer { .. }));
        match stmt {
            Stmt::Loop { body, .. }
            | Stmt::For { body, .. }
            | Stmt::While { body, .. }
            | Stmt::WhileLet { body, .. } => self.refuse_results_dropped_by_block(body, false),
            _ => self.refuse_results_dropped_by_stmt(stmt),
        }
    }

    #[expect(
        clippy::too_many_lines,
        reason = "statement checking covers many Stmt variants"
    )]
    fn check_stmt_inner(&mut self, stmt: &Stmt, span: &Span) {
        match stmt {
            Stmt::Let {
                pattern,
                ty,
                value,
                else_block,
            } => {
                let required_optional = else_block.is_some()
                    && matches!(&pattern.0, Pattern::Identifier(name)
                        if !self.let_identifier_is_unit_variant(name.name.as_str()));
                let binding_context = match &pattern.0 {
                    Pattern::Identifier(name) => format!("local binding `{name}`"),
                    _ => "local binding".to_string(),
                };
                let deferred_hole_mark = self.deferred_inference_holes.len();
                let deferred_cast_mark = self.deferred_cast_checks.len();
                // Track the synthetic binding only while checking its initializer.
                // A capture of that exact handle would create an ownership cycle.
                let mut pending_actor = None;
                if ty.is_none() {
                    if let (
                        Pattern::Identifier(bind_name),
                        Some((
                            Expr::SpawnLambdaActor {
                                params,
                                return_type,
                                ..
                            },
                            _,
                        )),
                    ) = (&pattern.0, value)
                    {
                        let param_types: Vec<Ty> = params
                            .iter()
                            .map(|p| {
                                p.ty.as_ref().map_or_else(
                                    || Ty::Var(TypeVar::fresh()),
                                    |ann| self.resolve_type_expr(ann),
                                )
                            })
                            .collect();
                        let msg_ty = match param_types.len() {
                            0 => Ty::Tuple(Vec::new()),
                            1 => param_types.into_iter().next().unwrap(),
                            _ => Ty::Tuple(param_types),
                        };
                        let reply_ty = return_type
                            .as_ref()
                            .map_or(Ty::Unit, |ret| self.resolve_type_expr(ret));
                        let handle_ty = Ty::actor_fn(msg_ty, reply_ty);
                        // Synthetic binding (no source span) — pre-populated for body lookup.
                        // Marked as already-used (read_count=1 in `define`) to avoid a
                        // spurious unused-variable warning at this site.
                        self.env.define(*bind_name, handle_ty, false);
                        if let Some(binding) = self.env.lookup_ref(*bind_name) {
                            pending_actor = Some(binding.id);
                            self.diagnostic_sites.actor_handles.insert(binding.id);
                        }
                        self.record_binding_value_candidates(*bind_name, value.as_ref());
                    }
                }
                // Set pending_let_closure_name so synthesize_identifier can
                // detect recursive self-reference inside a closure body and emit
                // ClosureRecursive instead of UndefinedVariable.
                let prev_pending = self.pending_let_closure_name.take();
                if let (Pattern::Identifier(name), Some((Expr::Lambda { .. }, _))) =
                    (&pattern.0, &value)
                {
                    self.pending_let_closure_name = Some(name.to_string());
                }
                let val_ty = if let Some((val, vs)) = value {
                    if let Some(annotation) = ty {
                        let expected =
                            self.resolve_annotation_with_holes(annotation, binding_context.clone());
                        let expected = if required_optional {
                            Ty::option(expected)
                        } else {
                            expected
                        };
                        let actual = self.check_against(val, vs, &expected);
                        if expected == Ty::Error {
                            self.settle_unknown_parts(&actual);
                        }
                        self.annotated_binding_ty(&expected, actual)
                    } else {
                        let inferred = self.synthesize(val, vs);
                        self.generalize_bound_closure(val, vs, inferred)
                    }
                } else if let Some(annotation) = ty {
                    self.resolve_annotation_with_holes(annotation, binding_context.clone())
                } else {
                    let v = TypeVar::fresh();
                    Ty::Var(v)
                };
                let borrowed_value = value
                    .as_ref()
                    .is_some_and(|(expr, span)| self.reads_affine_loan(expr, span));
                self.pending_let_closure_name = prev_pending;
                if let Some(id) = pending_actor {
                    self.diagnostic_sites.actor_handles.remove(&id);
                }
                // A required optional binding is the existing Some-pattern
                // bind-or-diverge operation. Preserve the user's binder span
                // so resolution and HIR use its ordinary binding identity.
                let val_ty = if required_optional {
                    let resolved = self.subst.resolve(&val_ty);
                    if resolved.as_option().is_none() && !matches!(resolved, Ty::Var(_) | Ty::Error)
                    {
                        self.report_error(
                            TypeErrorKind::Mismatch { expected: "Option".into(), actual: resolved.user_facing().to_string() },
                            &pattern.1,
                            format!(
                                "a required binding with `else` requires Option, found \
                                 `{}`; remove `else` for a plain value or match a Result explicitly",
                                resolved.user_facing()
                            ),
                        );
                        // The binder takes the error type, so the `.Some`
                        // pattern built below raises no second error.
                        Ty::Error
                    } else {
                        val_ty
                    }
                } else {
                    val_ty
                };
                let required_pattern;
                let pattern = if required_optional {
                    required_pattern = (
                        Pattern::ContextVariant(hew_parser::ast::ContextVariantPattern {
                            name: Ident::new("Some"),
                            name_span: Span::default(),
                            payload: Some(hew_parser::ast::NominalPatternPayload::Tuple(vec![
                                pattern.clone(),
                            ])),
                        }),
                        pattern.1.clone(),
                    );
                    &required_pattern
                } else {
                    pattern
                };
                if ty.is_none() {
                    let more_specific_hole_vars: Vec<_> = self.deferred_inference_holes
                        [deferred_hole_mark..]
                        .iter()
                        .flat_map(|hole| hole.hole_vars.iter().copied())
                        .chain(
                            self.deferred_cast_checks[deferred_cast_mark..]
                                .iter()
                                .flat_map(|check| check.target_hole_vars.iter().copied()),
                        )
                        .collect::<HashSet<_>>()
                        .into_iter()
                        .collect();
                    self.record_deferred_monomorphic_site(
                        &pattern.1,
                        &binding_context,
                        &val_ty,
                        more_specific_hole_vars,
                    );
                }
                // A constructor-like identifier (`None`, `E::A`) is a refutable
                // UNIT-VARIANT pattern, not a plain binding — route it to the
                // refutability gate below so a let-else records its resolution
                // and a plain `let` is rejected.
                //
                let identifier_is_unit_variant = match &pattern.0 {
                    Pattern::Identifier(name) => {
                        self.let_identifier_is_unit_variant(name.name.as_str())
                    }
                    _ => false,
                };
                // A let-position identifier that resolves to a unit variant is
                // a tag-test pattern (`let None = opt else { … }`), so the bare
                // spelling is refused here for the same reason it is in a match
                // arm. This site binds nothing and never reaches `bind_pattern`,
                // which is where every other pattern form is checked.
                if identifier_is_unit_variant {
                    if let Pattern::Identifier(name) = &pattern.0 {
                        if !name.name.as_str().contains("::") {
                            self.report_bare_variant_pattern(name.name.as_str(), &pattern.1);
                        }
                    }
                }
                // For simple identifier patterns, track the definition span.
                // A unit-variant identifier is NOT a binding — it falls through
                // to the refutability gate below.
                let plain_identifier = match &pattern.0 {
                    Pattern::Identifier(name) if !identifier_is_unit_variant => Some(name),
                    _ => None,
                };
                // Destructuring records selected field transfers in bind_pattern.
                // Only a plain binding acquires the entire initializer.
                if plain_identifier.is_some() && !borrowed_value {
                    if let Some((value, span)) = value {
                        self.record_value_transfer(value, span);
                    }
                }
                // `_` binds nothing: a place keeps its value, and a temporary
                // is cleaned up at the end of the statement.
                if matches!(pattern.0, Pattern::Wildcard) && !borrowed_value {
                    if let Some((value, span)) = value
                        .as_ref()
                        .filter(|(value, _)| self.expr_place(value).is_none())
                    {
                        self.record_value_transfer(value, span);
                        self.record_expression_cleanup_effect(value, span, &val_ty);
                    }
                }
                if let Some(name) = plain_identifier {
                    if val_ty == Ty::Unit && value.is_some() && !name.name.as_str().starts_with('_')
                    {
                        self.warnings.push(TypeError {
                            fixes: Vec::new(),
                            severity: crate::error::Severity::Warning,
                            kind: TypeErrorKind::StyleSuggestion,
                            span: span.clone(),
                            message: format!("binding `{name}` has unit type and carries no value"),
                            notes: vec![],
                            suggestions: vec!["prefix with underscore: `_name`".to_string()],
                            source_module: self.current_module.clone(),
                        });
                    }
                    self.check_shadowing(*name, &pattern.1);
                    self.env
                        .define_with_span(*name, val_ty.clone(), false, pattern.1.clone());
                    if val_ty.is_numeric_literal()
                        && value.as_ref().is_some_and(|(expr, _)| {
                            is_integer_literal(expr) || is_float_literal(expr)
                        })
                    {
                        let binding = self.env.lookup_ref(*name).expect("just bound");
                        self.literal_inference.bindings.insert(binding.id);
                    }
                    if value.is_none() {
                        self.env.mark_unassigned(*name);
                    }
                    self.record_local_resolution(*name, &pattern.1);
                    self.record_binding_value_candidates(*name, value.as_ref());
                    // A plain identifier pattern begins at its name token;
                    // its AST span can also include the space before `=`.
                    let name_end = pattern.1.start.saturating_add(name.name.as_str().len());
                    if name_end <= pattern.1.end {
                        self.record_local_resolution(*name, &(pattern.1.start..name_end));
                        self.env.set_binding_declaration(
                            *name,
                            crate::env::BindingDeclaration {
                                name_span: pattern.1.start..name_end,
                                keyword_span: Some(span.start..span.start + 3),
                                initializer_site: ty
                                    .as_ref()
                                    .filter(|_| value.is_none())
                                    .map(|ty| ty.1.end),
                            },
                        );
                    }
                    self.env.set_borrowed_value(*name, borrowed_value);
                } else {
                    // Refutability gate for `let` (not in `bind_pattern`, which
                    // `match` arms share).  A `let` binding has no failure arm,
                    // so only irrefutable patterns are admitted.  Poison-guard:
                    // skip the gate when the value type is unresolved — the root
                    // error has already fired and cascades would obscure it.
                    let resolved_val_ty = self.subst.resolve(&val_ty);
                    if let Some(value) = value.as_ref() {
                        self.record_scrutinee_take(
                            value,
                            &resolved_val_ty,
                            borrowed_value,
                            [pattern],
                        );
                    }
                    let maybe_refutable_kind =
                        self.binding_refutable_kind(&pattern.0, &resolved_val_ty);
                    match (maybe_refutable_kind, else_block) {
                        // A let-else. A refutable pattern is admitted because
                        // the else clause supplies the failure path; an
                        // irrefutable one lowers the same way and its else
                        // block never runs. The else block must diverge — it
                        // runs when the pattern fails and there is no value to
                        // bind, so control must not fall through to the
                        // binding. Check the else block BEFORE binding the
                        // pattern so the success-path binders are not visible
                        // inside it.
                        (_, Some(else_blk)) => {
                            // The else block is the failure arm of a two-way
                            // branch whose success arm is the binding path that
                            // continues below. It must diverge, so whatever it
                            // consumes never reaches that path.
                            let entry = self.env.ownership_snapshot();
                            let else_ty = self.check_block(else_blk, None);
                            self.join_branch_ownership(
                                &entry,
                                &[
                                    BranchArmExit {
                                        ownership: entry.clone(),
                                        diverges: false,
                                    },
                                    BranchArmExit {
                                        ownership: self.env.ownership_snapshot(),
                                        diverges: Self::arm_skips_join(&else_ty),
                                    },
                                ],
                                span,
                            );
                            if !matches!(else_ty, Ty::Never)
                                && !matches!(resolved_val_ty, Ty::Var(_) | Ty::Error)
                            {
                                // Span the diagnostic on the else block tail.
                                // The trailing-expr / last-stmt span brackets
                                // it; fall back to the pattern span for an
                                // empty block (which is itself non-diverging).
                                let else_span = else_blk
                                    .trailing_expr
                                    .as_ref()
                                    .map(|e| e.1.clone())
                                    .or_else(|| else_blk.stmts.last().map(|(_, sp)| sp.clone()))
                                    .unwrap_or_else(|| pattern.1.clone());
                                self.report_error(
                                    TypeErrorKind::LetElseDoesNotDiverge,
                                    &else_span,
                                    "the `else` block of a `let … else` must \
                                     diverge (e.g. `return`, `break`, `continue`, or a \
                                     `!`-typed call); it must not fall through to the \
                                     binding"
                                        .to_string(),
                                );
                            }
                        }
                        // Refutable pattern with NO `else` clause: rejected. A
                        // plain `let` has no failure arm, so only irrefutable
                        // patterns are admitted. Suggest the let-else `else`
                        // clause (now that it exists) or `if let`/`match`.
                        (Some(kind_label), None) => {
                            // Only emit when the value type is actually resolved
                            // (not Ty::Var / Ty::Error) so a prior root error is
                            // not buried under a cascade.
                            if !matches!(resolved_val_ty, Ty::Var(_) | Ty::Error) {
                                self.report_error(
                                    TypeErrorKind::RefutableLetPattern {
                                        kind_label: kind_label.to_string(),
                                    },
                                    &pattern.1,
                                    format!(
                                        "refutable {kind_label} is not allowed in a \
                                         plain `let`; add an `else {{ … }}` clause (it \
                                         must diverge), or use `if let`/`match`"
                                    ),
                                );
                            }
                        }
                        (None, None) => {}
                    }
                    // Call bind_pattern for error-recovery so payload binders
                    // exist and subsequent uses don't cascade into
                    // UnresolvedSymbol. Binders are defined into the CURRENT
                    // (enclosing) scope, so a let-else `let Ok(n) = … else { … };`
                    // makes `n` visible in the rest of the enclosing block.
                    //
                    // A unit-variant identifier (`None`, `E::A`) binds nothing —
                    // it is a refutable tag-test. Skip bind_pattern so it does
                    // not introduce a phantom binding (which would otherwise warn
                    // "unused variable `None`" and shadow the variant constructor).
                    if !identifier_is_unit_variant {
                        let place = value.as_ref().and_then(|(expr, _)| self.expr_place(expr));
                        self.bind_scrutinee_pattern(pattern, &val_ty, false, place, borrowed_value);
                    }
                    if else_block.is_some() {
                        // Record the success arm after binding so payload
                        // origins name the same definitions as later captures.
                        // The failure block above cannot see these bindings.
                        self.record_arm_resolution(&pattern.0, &pattern.1, &val_ty);
                    }
                }
                if let Some(source) = value {
                    self.record_cleanup_initializer(&pattern.1, &source.1);
                    self.record_pattern_value_sources(pattern, &val_ty, source);
                    if !matches!(pattern.0, Pattern::Wildcard) {
                        self.record_pattern_discard_cleanups(
                            pattern,
                            &val_ty,
                            source,
                            borrowed_value,
                        );
                    }
                    if else_block.is_some() {
                        self.record_refutable_pattern_mismatch_cleanups(
                            pattern,
                            &val_ty,
                            source,
                            borrowed_value,
                        );
                    }
                }
            }
            Stmt::Var {
                name,
                name_span,
                ty,
                value,
            } => {
                let binding_context = format!("local binding `{name}`");
                let deferred_hole_mark = self.deferred_inference_holes.len();
                let deferred_cast_mark = self.deferred_cast_checks.len();
                let val_ty = if let Some((val, vs)) = value {
                    if let Some(annotation) = ty {
                        let expected =
                            self.resolve_annotation_with_holes(annotation, binding_context.clone());
                        let actual = self.check_against(val, vs, &expected);
                        self.annotated_binding_ty(&expected, actual)
                    } else {
                        let inferred = self.synthesize(val, vs);
                        self.generalize_bound_closure(val, vs, inferred)
                    }
                } else if let Some(annotation) = ty {
                    self.resolve_annotation_with_holes(annotation, binding_context.clone())
                } else {
                    let v = TypeVar::fresh();
                    Ty::Var(v)
                };
                let borrowed_value = value
                    .as_ref()
                    .is_some_and(|(expr, span)| self.reads_affine_loan(expr, span));
                if !borrowed_value {
                    if let Some((value, span)) = value {
                        self.record_value_transfer(value, span);
                    }
                }
                // The initializer still has its concrete type before erasure.
                // Both generator pull effects and the box's owner depend on it.
                if !val_ty.contains_callable() && !matches!(val_ty, Ty::TraitObject { .. }) {
                    if let Some((_, vs)) = value {
                        self.record_type(vs, &val_ty);
                    }
                }
                if ty.is_none() {
                    let more_specific_hole_vars: Vec<_> = self.deferred_inference_holes
                        [deferred_hole_mark..]
                        .iter()
                        .flat_map(|hole| hole.hole_vars.iter().copied())
                        .chain(
                            self.deferred_cast_checks[deferred_cast_mark..]
                                .iter()
                                .flat_map(|check| check.target_hole_vars.iter().copied()),
                        )
                        .collect::<HashSet<_>>()
                        .into_iter()
                        .collect();
                    self.record_deferred_monomorphic_site(
                        span,
                        &binding_context,
                        &val_ty,
                        more_specific_hole_vars,
                    );
                }
                let val_ty = val_ty.erase_generator_producers();
                self.check_shadowing(*name, span);
                self.env.define_with_span(*name, val_ty, true, span.clone());
                self.env.set_binding_declaration(
                    *name,
                    crate::env::BindingDeclaration {
                        name_span: name_span.clone(),
                        keyword_span: Some(span.start..span.start + 3),
                        initializer_site: ty
                            .as_ref()
                            .filter(|_| value.is_none())
                            .map(|ty| ty.1.end),
                    },
                );
                if value.is_none() {
                    self.env.mark_unassigned(*name);
                }
                self.record_local_resolution(*name, span);
                self.record_binding_value_candidates(*name, value.as_ref());
                self.record_local_resolution(*name, name_span);
                if let Some(source) = value {
                    self.record_cleanup_initializer(span, &source.1);
                }
                self.env.set_borrowed_value(*name, borrowed_value);
            }
            Stmt::Assign { target, op, value } => {
                // `self.count = ...` in an actor body writes the state binding
                // `count`. Rewrite the target to that bare name once, here, so
                // the whole assignment rule below — target classification,
                // mutability, place reinitialization, RHS checking — runs the
                // identical path the bare spelling runs, rather than each of
                // those steps learning about the receiver separately.
                let receiver_target;
                let mut receiver_field = None;
                let target = match &target.0 {
                    Expr::FieldAccess { object, field } => {
                        match self.actor_self_state_field(&object.0, field.0.name.as_str()) {
                            Some(state_field) => {
                                self.record_actor_self_state_field(&target.1);
                                receiver_field = Some(field.clone());
                                receiver_target = (Expr::Ident(state_field), target.1.clone());
                                &receiver_target
                            }
                            None => target,
                        }
                    }
                    _ => target,
                };
                if !matches!(&target.0, Expr::Ident(_)) {
                    if let Some(name) = self.assignment_root_binding_name(&target.0) {
                        if self.env.unassigned(name) {
                            self.report_error(TypeErrorKind::LocalUninitialized, &target.1,
                                format!("E_LOCAL_UNINITIALIZED: local `{name}` must hold a whole value before a field or indexed store"));
                        }
                    }
                }
                let first_store = op.is_none()
                    && matches!(&target.0,
                    Expr::Ident(name) if self.env.unassigned(*name));
                if first_store {
                    if let Expr::Ident(name) = &target.0 {
                        if !self.env.first_store_allowed(*name) {
                            let actor_field = self
                                .env
                                .lookup_ref(*name)
                                .is_some_and(crate::env::Binding::deferred_init);
                            self.report_error(if actor_field { TypeErrorKind::ActorFieldConditionalInit } else { TypeErrorKind::LocalConditionalInit }, span,
                                format!("`{name}` cannot receive its first value inside a loop or deferred body. Initialize it before entering the body"));
                        }
                    }
                }
                // Every read taken while checking this assignment either
                // resolves the target place or computes the new value from the
                // old one (`n = n + 1`). Neither observes the result, so the
                // mutation-observation bookkeeping ignores them.
                let outer_mutation = self.assignment_root_binding_name(&target.0);
                let outer_mutation = outer_mutation.map(|root| self.env.begin_mutation(root));
                // Classify the assignment target for the side-table before synthesizing
                // so that the entry is always emitted whenever the target is syntactically
                // valid, regardless of whether subsequent type-checking finds errors.
                let assign_target_kind: Option<AssignTargetKind> = match &target.0 {
                    Expr::Ident(name) => {
                        if self
                            .current_actor_fields
                            .iter()
                            .any(|f| f.name == name.name.as_str())
                        {
                            Some(AssignTargetKind::ActorField)
                        } else if self.env.lookup_ref(*name).is_some() {
                            Some(AssignTargetKind::LocalVar)
                        } else {
                            None
                        }
                    }
                    Expr::FieldAccess { .. } => Some(AssignTargetKind::FieldAccess),
                    Expr::Index { .. } => Some(AssignTargetKind::Index),
                    _ => {
                        self.report_error(
                            TypeErrorKind::MutabilityError,
                            span,
                            "invalid assignment target. Assign to a mutable identifier, field access or \
                             index"
                                .to_string(),
                        );
                        None
                    }
                };
                if let Some(kind) = assign_target_kind {
                    self.assign_target_kinds
                        .insert(SpanKey::in_module(&target.1, self.current_module_idx), kind);
                }

                // Record fields follow the same write rule as other aggregate
                // fields: immutable roots (`let r`, parameters) reject at the
                // root mutability check below; mutable roots (`var r`) may be
                // updated in place.  Keep the record-specific diagnostic for
                // roots that are known immutable so users see the value-type
                // rule, not just a generic binding error.
                if let Expr::FieldAccess { object, field } = &target.0 {
                    // A state-field target was rewritten to its bare name
                    // above, so a `self.` target still standing here names no
                    // state field. Its receiver is not a value and must not be
                    // synthesized as one: `check_field_access` owns that
                    // diagnostic, and synthesizing `self` would stack a second
                    // error on the same mistake.
                    if self.is_actor_self_receiver(&object.0) {
                        self.synthesize(&target.0, &target.1);
                        self.synthesize(&value.0, &value.1);
                        if let Some(previous) = outer_mutation {
                            self.env.end_mutation(previous);
                        }
                        return;
                    }
                    // The object is the base of the target place, not a
                    // whole-value use: writing `h.sock` after `h.other` moved
                    // out is legal.
                    self.place_base_depth += 1;
                    let obj_ty = self.synthesize(&object.0, &object.1);
                    self.place_base_depth -= 1;
                    let resolved = self.subst.resolve(&obj_ty);
                    if let Ty::Named { head, .. } = &resolved {
                        let name = head.registry_key();
                        let root_is_mutable = self
                            .assignment_root_binding_name(&target.0)
                            .is_some_and(|root| {
                                self.current_actor_fields
                                    .iter()
                                    .any(|f| f.name == root.name.as_str())
                                    || self
                                        .env
                                        .lookup_ref(root)
                                        .is_some_and(|binding| binding.is_mutable)
                            });
                        if !root_is_mutable
                            && self
                                .head_type_def(*head)
                                .is_some_and(|td| td.kind == TypeDefKind::Record)
                        {
                            self.report_error(
                                TypeErrorKind::MutabilityError,
                                span,
                                format!(
                                    "cannot assign to field `{field}` of record `{name}` through \
                                    an immutable binding; declare it with `var`, or build a new \
                                    value with `{name} {{ {field}: <value>, ..old }}`",
                                    field = field.0
                                ),
                            );
                        }
                    }
                }

                // A plain assignment may initialize a moved-out place. Compound
                // assignment also needs a valid read of the old value.
                self.place_write_depth += usize::from(op.is_none());
                let target_ty = match &target.0 {
                    Expr::Index { object, index } => {
                        let ty = self.synthesize_index(
                            object,
                            index,
                            &target.1,
                            if op.is_some() {
                                IndexContext::ReadWrite
                            } else {
                                IndexContext::Write
                            },
                        );
                        // `synthesize_index` is called directly here (not via the
                        // `synthesize` dispatch tail), so stamp `expr_types` for
                        // the target span ourselves — downstream HIR/MIR read the
                        // checker-authoritative type at this site.
                        self.record_type(&target.1, &ty);
                        self.record_expression_effect(&target.0, &target.1);
                        ty
                    }
                    _ => self.synthesize(&target.0, &target.1),
                };
                self.place_write_depth -= usize::from(op.is_none());
                if let Some(field) = receiver_field.as_ref() {
                    self.record_actor_state_projection_resolution(&target.1, field);
                }
                self.reject_invalid_writable_projection(target);
                // Record the type-shape metadata for every accepted target
                // immediately after synthesizing the target type so the codegen
                // compound-assignment paths can read signedness without
                // falling back to the unreliable `resolvedTypeOf` path.
                if self
                    .assign_target_kinds
                    .contains_key(&SpanKey::in_module(&target.1, self.current_module_idx))
                {
                    let shape = AssignTargetShape {
                        is_unsigned: target_ty.is_unsigned(),
                    };
                    self.assign_target_shapes.insert(
                        SpanKey::in_module(&target.1, self.current_module_idx),
                        shape,
                    );
                }
                let root_binding_name = match &target.0 {
                    Expr::Ident(_) | Expr::FieldAccess { .. } | Expr::Index { .. } => {
                        self.assignment_root_binding_name(&target.0)
                    }
                    _ => None,
                };
                if let Some((root, path)) = self.expr_place(&target.0) {
                    if path.is_empty() {
                        self.reject_prepared_input_change(root, &path, span);
                    }
                }
                if let Some(name) = root_binding_name {
                    if let Some(binding) = self.env.lookup_ref(name) {
                        if !binding.is_mutable && !first_store {
                            // Actor state fields get a field-specific
                            // diagnostic pointing at the declaration site;
                            // plain locals keep the variable-shaped error.
                            if let Some(field) = self
                                .current_actor_fields
                                .iter()
                                .find(|f| f.name == name.name.as_str() && !f.is_mutable)
                            {
                                let mut error = TypeError::immutable_field_assignment(
                                    span.clone(),
                                    name.name.as_str(),
                                    field.decl_span.clone(),
                                );
                                error.fixes.extend(field.mutable_fix.clone());
                                self.errors.push(error);
                            } else {
                                let mut error = self.immutable_assignment(span, name);
                                if let Some(fix) = self
                                    .env
                                    .lookup_ref(name)
                                    .and_then(|binding| binding.declaration.as_ref())
                                    .and_then(crate::env::BindingDeclaration::mutable_fix)
                                {
                                    error.fixes.push(fix);
                                }
                                self.errors.push(error);
                            }
                        } else if let Some((root, path)) = self.expr_place(&target.0) {
                            // Replacing the root acquires a fresh local value;
                            // a projection instead writes through its owner.
                            if !path.is_empty() {
                                self.reject_borrowed_mutation(root, &path, span);
                            }
                        }
                    }
                    // Plain assignment (=) is a write-only, not a read.
                    // Compound assignment (+=, etc.) is both read and write.
                    // Must unmark BEFORE mark_written so the guard check works.
                    if op.is_none() {
                        self.env.unmark_used(name);
                    }
                    if !first_store {
                        self.mark_binding_written(name, span);
                    }
                }
                if let Some(op) = *op {
                    let resolved_target = self.normalize_for_use(&target_ty);
                    if resolved_target.is_duration()
                        || resolved_target.is_instant()
                        || resolved_target.is_timestamp()
                    {
                        self.check_time_compound(op, &resolved_target, value, span);
                    } else if matches!(resolved_target, Ty::Named { .. } | Ty::AssocType { .. })
                        && !self.is_numeric_parameter(&resolved_target)
                    {
                        let rhs = self.synthesize(&value.0, &value.1);
                        let rhs = self.normalize_for_use(&rhs);
                        if rhs != Ty::Error
                            && self
                                .select_arithmetic(
                                    op.binary(),
                                    (&resolved_target, &target.1),
                                    (&rhs, &value.1),
                                    span,
                                )
                                .is_none()
                        {
                            self.report_error(
                                TypeErrorKind::BinaryOperandTypes,
                                span,
                                format!(
                                    "cannot apply `{}=` to `{}` and `{}`",
                                    op.binary(),
                                    resolved_target.user_facing(),
                                    rhs.user_facing()
                                ),
                            );
                        }
                    } else {
                        self.check_compound_operator(op, &resolved_target, span);
                        if resolved_target.is_numeric() && !resolved_target.is_numeric_literal() {
                            self.check_compound_value(value, &resolved_target);
                        } else {
                            self.check_against(&value.0, &value.1, &target_ty);
                        }
                    }
                } else if self
                    .rebind_inferred_closure_binding(&target.0, value, &target_ty)
                    .is_none()
                {
                    self.check_against(&value.0, &value.1, &target_ty);
                }
                if !first_store {
                    self.record_assignment_cleanup_effect(target, &target_ty);
                }
                self.record_assigned_value_candidates(target, value);
                let borrowed_value = self.reads_affine_loan(&value.0, &value.1);
                // A compound store transfers the operator result. Its right
                // operand follows the operator's ordinary borrowing contract.
                if op.is_none() && (!borrowed_value || !matches!(target.0, Expr::Ident(_))) {
                    self.record_value_transfer(&value.0, &value.1);
                }
                // A plain `=` gives the target place a fresh owner, discharging
                // the consume obligation on it and on everything under it. This
                // is the escape hatch for a consumed actor state field: the
                // handler plugs the hole it made. Compound assignment reads the
                // old value first, so it discharges nothing.
                //
                // Evaluated after the RHS so `sock = take_from(sock)` still
                // reports the read.
                if op.is_none() {
                    let actual_first_store =
                        matches!(&target.0, Expr::Ident(name) if self.env.unassigned(*name));
                    if first_store && !actual_first_store {
                        if let Expr::Ident(name) = &target.0 {
                            if self
                                .env
                                .lookup_ref(*name)
                                .is_some_and(|binding| !binding.is_mutable)
                            {
                                let mut error = self.immutable_assignment(span, *name);
                                if let Some(fix) = self
                                    .env
                                    .lookup_ref(*name)
                                    .and_then(|binding| binding.declaration.as_ref())
                                    .and_then(crate::env::BindingDeclaration::mutable_fix)
                                {
                                    error.fixes.push(fix);
                                }
                                self.errors.push(error);
                            } else {
                                self.mark_binding_written(*name, span);
                            }
                        }
                    }
                    if actual_first_store {
                        self.first_stores
                            .insert(SpanKey::in_module(&target.1, self.current_module_idx));
                    }
                    if let Some((root, path)) = self.expr_place(&target.0) {
                        self.take_changed_place(root, &path, &target.1);
                        self.env.reinit_place(root, &path);
                        if path.is_empty() {
                            self.env.set_borrowed_value(root, borrowed_value);
                        }
                    }
                }
                if let Some(previous) = outer_mutation {
                    self.env.end_mutation(previous);
                }
            }
            Stmt::Expression((expr, es)) => {
                let mut outer_mutation = None;
                if let Expr::MethodCall {
                    receiver,
                    method,
                    args: _,
                } = expr
                {
                    if method.0.name.as_str() == "set" {
                        if let Some(name) = self.assignment_root_binding_name(&receiver.0) {
                            self.mark_binding_written(name, span);
                            // `x.set(v)` replaces the binding's value: the
                            // receiver and argument reads belong to the write.
                            outer_mutation = Some(self.env.begin_mutation(name));
                        }
                    }
                }
                self.synthesize_discarded_expression(expr, es, span);
                if let Some(previous) = outer_mutation {
                    self.env.end_mutation(previous);
                }
            }
            Stmt::If {
                condition,
                then_block,
                else_block,
            } => {
                self.check_discarded_if_chain(condition, then_block, else_block.as_ref(), span);
            }
            Stmt::IfLet {
                conditions,
                body,
                else_body,
            } => {
                let cursors = self.generator_cursor_depth();
                let entry = self.check_condition(conditions, span);
                let then_ty = self.check_block(body, None);
                let then_exit = BranchArmExit {
                    ownership: self.env.ownership_snapshot(),
                    diverges: Self::arm_skips_join(&then_ty),
                };
                self.truncate_generator_cursors(cursors);
                self.pop_scope_with_cleanup();
                if let Some(else_expr) = else_body {
                    self.env.restore_ownership(&entry);
                    let else_ty = self.synthesize(&else_expr.0, &else_expr.1);
                    let else_skips = Self::arm_skips_join(&else_ty);
                    self.join_two_way(&entry, then_exit, else_skips, span);
                } else {
                    self.join_fall_through(&entry, then_exit, span);
                }
            }
            Stmt::Return(value) => {
                // Fail-closed crash-hook gate inventory (all positions covered by
                // the shared `check_return_operand` shell):
                //   (1) non-final `return CrashAction`  → THIS site
                //   (2) final/tail `return CrashAction` → check_stmt_as_expr site
                //   (3) tail-expr CrashAction (no return keyword) → items.rs body_is_crash_action
                //   (4) if/match expr whose arms all yield CrashAction → flows into (3)
                //   (5) let-bound CrashAction, then returned → flows into (1) or (2)
                self.check_return_operand(value.as_ref(), span);
            }
            Stmt::Loop { label, body } => {
                if let Some(lbl) = label {
                    self.loop_labels.push(lbl.to_string());
                }
                self.loop_depth += 1;
                self.env.enter_loop(
                    label.map(|ident| ident.name.as_str()),
                    &SpanKey::in_module(span, self.current_module_idx),
                );
                let body_ty = self.check_block(body, None);
                self.exit_loop_checked(&body_ty);
                self.loop_depth -= 1;
                if label.is_some() {
                    self.loop_labels.pop();
                }
            }
            Stmt::For {
                label,
                pattern,
                iterable,
                body,
            } => {
                let elem_ty = self
                    .check_for_iterable(iterable, body, span)
                    .unwrap_or_else(|| {
                        self.report_not_iterable(iterable);
                        Ty::Error
                    });
                let key = SpanKey::in_module(span, self.current_module_idx);
                self.env.push_scope();
                // The pattern binds afresh on every iteration, so it opens
                // inside the loop rather than among the values the loop carries.
                self.env.enter_loop(
                    label.map(|ident| ident.name.as_str()),
                    &SpanKey::in_module(span, self.current_module_idx),
                );
                self.in_for_binding = true;
                // Each element of a borrowed-element loop is a loan of the slot
                // the sequence still owns.
                let loan = self.for_loop_plans.get(&key).is_some_and(|plan| {
                    matches!(
                        plan.kind,
                        crate::CheckedForLoopKind::Sequence { borrowed: true, .. }
                    )
                });
                self.bind_scrutinee_pattern(pattern, &elem_ty, true, None, loan);
                let source = self.iteration_sources(iterable);
                self.record_owned_element_pattern_discard_cleanups(
                    pattern,
                    &elem_ty,
                    &iterable.1,
                    loan,
                    source.as_ref(),
                );
                if let Some(source) = source {
                    self.record_pattern_candidate_sources(pattern, &elem_ty, &source);
                }
                self.require_irrefutable_binding(pattern, &elem_ty, "for");
                self.in_for_binding = false;
                if let Some(lbl) = label {
                    self.loop_labels.push(lbl.to_string());
                }
                self.loop_depth += 1;
                let cursor = self.enter_generator_cursor(&iterable.1);
                let body_ty = self.check_block(body, None);
                if cursor {
                    self.exit_generator_cursor();
                }
                self.exit_loop_checked(&body_ty);
                self.loop_depth -= 1;
                if label.is_some() {
                    self.loop_labels.pop();
                }
                self.pop_scope_with_cleanup();
            }
            Stmt::While {
                label,
                header_span,
                condition,
                body,
            } => {
                // Detect `while true` — suggest `loop` instead
                if matches!(&condition.0, Expr::Literal(Literal::Bool(true))) {
                    self.warnings.push(TypeError {
                        fixes: header_span
                            .as_ref()
                            .map(|header| {
                                hew_parser::diagnostic::DiagnosticFix::replace(
                                    "Replace `while true` with `loop`",
                                    header.clone(),
                                    "loop",
                                    hew_parser::diagnostic::Applicability::MachineApplicable,
                                )
                            })
                            .into_iter()
                            .collect(),
                        severity: crate::error::Severity::Warning,
                        kind: TypeErrorKind::StyleSuggestion,
                        span: span.clone(),
                        message: "`while true` can be simplified".to_string(),
                        notes: vec![],
                        suggestions: vec![
                            "use `loop { ... }` instead of `while true { ... }`".to_string()
                        ],
                        source_module: self.current_module.clone(),
                    });
                }
                // The condition runs at the head of every iteration.
                self.env.enter_loop(
                    label.map(|ident| ident.name.as_str()),
                    &SpanKey::in_module(span, self.current_module_idx),
                );
                self.check_against(&condition.0, &condition.1, &Ty::Bool);
                self.env.note_loop_condition();
                if let Some(lbl) = label {
                    self.loop_labels.push(lbl.to_string());
                }
                self.loop_depth += 1;
                let body_ty = self.check_block(body, None);
                self.exit_loop_checked(&body_ty);
                self.loop_depth -= 1;
                if label.is_some() {
                    self.loop_labels.pop();
                }
            }
            Stmt::WhileLet {
                label,
                conditions,
                body,
            } => {
                // The condition runs at the head of every iteration.
                self.env.enter_loop(
                    label.map(|ident| ident.name.as_str()),
                    &SpanKey::in_module(span, self.current_module_idx),
                );
                // The loop leaves where the condition fails, before its
                // pattern takes the scrutinee.
                let cursors = self.generator_cursor_depth();
                let failure = self.check_condition(conditions, span);
                let success = self.env.ownership_snapshot();
                self.env.restore_ownership(&failure);
                self.env.note_loop_condition();
                self.env.restore_ownership(&success);
                if let Some(lbl) = label {
                    self.loop_labels.push(lbl.to_string());
                }
                self.loop_depth += 1;
                let body_ty = self.check_block(body, None);
                self.exit_loop_checked(&body_ty);
                self.loop_depth -= 1;
                if label.is_some() {
                    self.loop_labels.pop();
                }
                self.truncate_generator_cursors(cursors);
                self.pop_scope_with_cleanup();
            }
            Stmt::Break { label } => {
                self.check_loop_exit(label.as_ref(), span, crate::env::LoopEdge::Break);
            }
            Stmt::Continue { label } => {
                self.check_loop_exit(label.as_ref(), span, crate::env::LoopEdge::Continue);
            }
            Stmt::Match { scrutinee, arms } => {
                let scr_ty = self.synthesize(&scrutinee.0, &scrutinee.1);
                self.check_match_stmt(&scr_ty, scrutinee, arms, span);
            }
            Stmt::Defer {
                body: expr,
                failure_only,
            } => {
                let ownership = self.env.ownership_snapshot();
                let previous = self
                    .deferred_body
                    .replace((self.loop_depth, self.loop_labels.len()));
                self.env.enter_initialization_boundary();
                self.env.enter_defer_body();
                self.synthesize(&expr.0, &expr.1);
                self.refuse_results_dropped_by_expr(expr, false);
                let action = Arc::new(self.env.exit_defer_body(*failure_only));
                self.env.exit_initialization_boundary();
                self.deferred_body = previous;
                self.env.restore_ownership(&ownership);
                if !self.env.register_defer(action) {
                    self.errors.push(
                        TypeError::new(
                            TypeErrorKind::CheckerInvariant,
                            span.clone(),
                            "cannot register defer without an active lexical scope. Report this compiler bug",
                        )
                        .with_suggestion(
                            "place the defer inside a function or block scope".to_string(),
                        ),
                    );
                }
            }
        }
    }

    pub(super) fn check_match_stmt(
        &mut self,
        scrutinee_ty: &Ty,
        scrutinee: &Spanned<Expr>,
        arms: &[MatchArm],
        span: &Span,
    ) {
        let scrutinee_place = self.expr_place(&scrutinee.0);
        let scrutinee_loan = self.reads_affine_loan(&scrutinee.0, &scrutinee.1);
        self.record_scrutinee_take(
            scrutinee,
            scrutinee_ty,
            scrutinee_loan,
            arms.iter().map(|arm| &arm.pattern),
        );
        let ownership_entry = self.env.ownership_snapshot();
        let mut fall_through = ownership_entry.clone();
        let mut arm_exits = Vec::with_capacity(arms.len());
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
                let pattern_entry = fall_through.clone();
                let selected_pattern = self.env.ownership_snapshot();
                self.env.restore_ownership(&fall_through);
                let guard_held = self.enter_generator_cursor(&scrutinee.1);
                let guard_ty = self.check_against(guard, gs, &Ty::Bool);
                self.exit_generator_cursor_if(guard_held);
                guard_diverges = Self::arm_skips_join(&guard_ty);
                if guard_diverges {
                    self.env.restore_ownership(&fall_through);
                } else {
                    fall_through = self.env.ownership_snapshot();
                    self.env
                        .apply_pattern_moves(&pattern_entry, &selected_pattern);
                }
            }

            let cursors = self.generator_cursor_depth();
            self.enter_generator_pattern_discards(
                &arm.pattern,
                scrutinee_ty,
                scrutinee,
                scrutinee_loan,
            );
            let arm_ty = self.synthesize(&arm.body.0, &arm.body.1);
            self.truncate_generator_cursors(cursors);
            arm_exits.push(BranchArmExit {
                ownership: self.env.ownership_snapshot(),
                diverges: guard_diverges || Self::arm_skips_join(&arm_ty),
            });
            self.pop_scope_with_cleanup();
        }
        self.join_branch_ownership(&ownership_entry, &arm_exits, span);

        self.check_exhaustiveness(scrutinee_ty, arms, span);
        let ty = if arm_exits.iter().all(|arm| arm.diverges) {
            Ty::Never
        } else {
            Ty::Unit
        };
        self.record_type(span, &ty);
    }
}
