//! Post-settlement compile-time checks for provably invalid operations.
//!
//! Runs after literal inference and constant evaluation have settled so every
//! expression carries its final resolved type and every `const` declaration
//! has its evaluated [`ConstantValue`]:
//! - `E_DIVISION_BY_ZERO`, `E_SHIFT_OVERFLOW`: constant zero
//!   divisors on integer/duration `/` and `%` (and `/=`, `%=`) and constant
//!   out-of-range shift counts on `<<` and `>>` (and `<<=`, `>>=`).
//! - `E_INVALID_DURATION`: non-positive constant durations in
//!   `scope within` and negative constant durations in `select { after }` and
//!   `mailbox(self, after:, overdue:)`.
//! - `E_MAILBOX_BOUND`: out-of-range constant queue and waiter limits.
//! - `E_INDEX_OUT_OF_RANGE`: constant negative indices across
//!   `Vec`, `string`, `bytes`, `Slice` and `Array`, plus `const`-resolved
//!   bounds checking on fixed-size `Array`s.

use hew_parser::ast::{
    BinaryOp, BinaryStep, CompoundAssignOp, Expr, Item, Program, Span, Spanned, Stmt, TraitItem,
};

use crate::actor_delivery::ActorDeliveryCall;
use crate::compile_time::ConstantValue;
use crate::error::TypeErrorKind;
use crate::ty::{Ty, TypeHead};
use crate::{BuiltinType, ResolvedTy};

use super::types::SpanKey;
use super::{walk_block, walk_expr, Checker, NodeVisitor};

struct CompileTimeVisitor<'a> {
    checker: &'a mut Checker,
    /// Spans of dead short-circuited RHS expressions (`false && <rhs>`,
    /// `true || <rhs>`), matching `const_eval` short-circuit semantics.
    dead_short_circuit_spans: Vec<Span>,
}

impl CompileTimeVisitor<'_> {
    fn in_dead_short_circuit(&self, span: &Span) -> bool {
        self.dead_short_circuit_spans
            .iter()
            .any(|dead| span.start >= dead.start && span.end <= dead.end)
    }
}

impl NodeVisitor for CompileTimeVisitor<'_> {
    fn visit_stmt(&mut self, stmt: &Stmt, span: &Span) {
        if let Stmt::Assign {
            target,
            op: Some(op),
            value,
        } = stmt
        {
            if !self.in_dead_short_circuit(span) {
                self.checker.check_ct_compound_assign(*op, target, value);
            }
        }
    }

    fn visit_expr(&mut self, expr: &Expr, span: &Span) {
        match expr {
            Expr::Binary { first, steps } => {
                if !self.in_dead_short_circuit(span) {
                    self.checker
                        .check_ct_binary(first, steps, &mut self.dead_short_circuit_spans);
                }
            }
            Expr::ScopeDeadline { duration, .. } => {
                self.checker.check_ct_duration_operand(
                    duration,
                    false,
                    "scope `within` duration must be positive",
                );
            }
            Expr::Select {
                timeout: Some(tc), ..
            } => {
                self.checker.check_ct_duration_operand(
                    &tc.duration,
                    true,
                    "select `after` duration cannot be negative",
                );
            }
            Expr::Call { args, .. } => {
                let key = SpanKey::in_module(span, self.checker.current_module_idx);
                let timer_indices = match self.checker.actor_delivery_calls.get(&key) {
                    Some(ActorDeliveryCall::TimerView { after, overdue, .. }) => {
                        Some((*after, *overdue))
                    }
                    _ => None,
                };
                if let Some((after, overdue)) = timer_indices {
                    if let Some(after_arg) = args.get(after) {
                        self.checker.check_ct_duration_operand(
                            after_arg.expr(),
                            true,
                            "timer `after` duration cannot be negative",
                        );
                    }
                    if let Some(overdue_idx) = overdue {
                        if let Some(overdue_arg) = args.get(overdue_idx) {
                            self.checker.check_ct_duration_operand(
                                overdue_arg.expr(),
                                true,
                                "timer `overdue` duration cannot be negative",
                            );
                        }
                    }
                }
            }
            Expr::MethodCall { args, .. } => {
                let key = SpanKey::in_module(span, self.checker.current_module_idx);
                if let Some(ActorDeliveryCall::MailboxSetBound { waiters }) =
                    self.checker.actor_delivery_calls.get(&key)
                {
                    let minimum = i128::from(!*waiters);
                    let bound = args[0].expr();
                    if self
                        .checker
                        .eval_const_int(bound)
                        .is_some_and(|value| !(minimum..=i128::from(i32::MAX)).contains(&value))
                    {
                        let (setter, help) = if *waiters {
                            (
                                "set_waiters",
                                "use `mailbox.set_waiters(0)` to refuse calls that would wait",
                            )
                        } else {
                            (
                                "set_capacity",
                                "use `mailbox.set_capacity(1)` for the smallest queue",
                            )
                        };
                        self.checker.report_error_with_suggestions(
                            TypeErrorKind::MailboxBound,
                            &bound.1,
                            format!(
                                "`mailbox.{setter}` requires a bound in {minimum}..={}",
                                i32::MAX
                            ),
                            vec![help.to_string()],
                        );
                    }
                }
            }
            Expr::Index { object, index } => {
                self.checker.check_ct_index(object, index);
            }
            _ => {}
        }
    }
}

impl Checker {
    /// Validate compile-time arithmetic, duration, and indexing invariants
    /// across all non-stdlib bodies after literal widths and constants settle.
    pub(super) fn check_compile_time_invariants(&mut self, program: &Program) {
        let saved_idx = self.current_module_idx;
        let saved_module = self.current_module.take();

        self.current_module_idx = 0;
        self.current_module = None;
        for (item, _) in &program.items {
            self.check_compile_time_item(item);
        }

        let (module_order, span_indices) = match &program.module_graph {
            Some(mg) => (
                mg.topo_order
                    .iter()
                    .filter(|mod_id| **mod_id != mg.root)
                    .cloned()
                    .collect::<Vec<_>>(),
                Some(std::sync::Arc::clone(&self.file_span_indices)),
            ),
            None => (Vec::new(), None),
        };

        for mod_id in &module_order {
            if mod_id.segments.len() >= 2
                && matches!(
                    mod_id.segments.first().map(|segment| segment.as_str()),
                    Some("std" | "hew" | "ecosystem")
                )
            {
                continue;
            }
            let Some(module) = program
                .module_graph
                .as_ref()
                .and_then(|mg| mg.modules.get(mod_id))
            else {
                continue;
            };
            let module_name = mod_id.dotted();
            let module_base = span_indices
                .as_ref()
                .and_then(|indices| indices.module_base(mod_id))
                .unwrap_or_default();
            for (item_idx, (item, _)) in module.items.iter().enumerate() {
                let module_idx = span_indices
                    .as_ref()
                    .and_then(|indices| indices.item_index(mod_id, item_idx))
                    .unwrap_or(module_base);
                let item_source = program
                    .module_graph
                    .as_ref()
                    .and_then(|mg| mg.item_source(mod_id, item_idx))
                    .or_else(|| module.source_paths.first());
                let source_module = self
                    .item_file_routing_token(Some(&module_name), item_source)
                    .unwrap_or_else(|| module_name.clone());
                self.current_module_idx = module_idx;
                self.current_module = Some(source_module);
                self.check_compile_time_item(item);
            }
        }

        self.current_module_idx = saved_idx;
        self.current_module = saved_module;
    }

    fn check_compile_time_item(&mut self, item: &Item) {
        let mut visitor = CompileTimeVisitor {
            checker: self,
            dead_short_circuit_spans: Vec::new(),
        };
        walk_item_bodies(item, &mut visitor);
    }

    // ── Division/modulo by zero and out-of-range shifts ────────────

    fn check_ct_binary(
        &mut self,
        first: &Spanned<Expr>,
        steps: &[BinaryStep],
        dead_spans: &mut Vec<Span>,
    ) {
        let mut prefix_bool = self.eval_const_bool(first);

        for (index, step) in steps.iter().enumerate() {
            let short_circuited = matches!(
                (step.op, prefix_bool),
                (BinaryOp::And, Some(false)) | (BinaryOp::Or, Some(true))
            );
            if short_circuited {
                dead_spans.push(step.right.1.clone());
                continue;
            }
            let left_span = index
                .checked_sub(1)
                .map_or(&first.1, |prev| &steps[prev].span);
            self.check_ct_binary_op(step.op, left_span, &step.span, &step.right);

            prefix_bool = match (step.op, prefix_bool) {
                (BinaryOp::And, Some(true)) | (BinaryOp::Or, Some(false)) => {
                    self.eval_const_bool(&step.right)
                }
                _ => None,
            };
        }
    }

    fn check_ct_compound_assign(
        &mut self,
        op: CompoundAssignOp,
        target: &Spanned<Expr>,
        value: &Spanned<Expr>,
    ) {
        let bin_op = match op {
            CompoundAssignOp::Divide => BinaryOp::Divide,
            CompoundAssignOp::Modulo => BinaryOp::Modulo,
            CompoundAssignOp::Shl => BinaryOp::Shl,
            CompoundAssignOp::Shr => BinaryOp::Shr,
            _ => return,
        };
        self.check_ct_binary_op(bin_op, &target.1, &target.1, value);
    }

    fn check_ct_binary_op(
        &mut self,
        op: BinaryOp,
        left_span: &Span,
        result_span: &Span,
        right: &Spanned<Expr>,
    ) {
        match op {
            BinaryOp::Divide | BinaryOp::Modulo => {
                let Some(left_ty) = self.settled_ty_at(left_span) else {
                    return;
                };
                let Some(right_ty) = self.settled_ty_at(&right.1) else {
                    return;
                };
                // IEEE-754 float division by 0.0 produces NaN/inf and is valid.
                if left_ty.is_float() || right_ty.is_float() {
                    return;
                }
                let op_word = if op == BinaryOp::Divide {
                    "division"
                } else {
                    "remainder"
                };
                if (left_ty.is_integer() || left_ty == Ty::Duration) && right_ty.is_integer() {
                    if self.eval_const_int(right) == Some(0) {
                        self.report_error(
                            TypeErrorKind::DivisionByZero,
                            &right.1,
                            format!("{op_word} by zero"),
                        );
                    }
                } else if left_ty == Ty::Duration
                    && right_ty == Ty::Duration
                    && self.eval_const_duration(right) == Some(0)
                {
                    self.report_error(
                        TypeErrorKind::DivisionByZero,
                        &right.1,
                        format!("{op_word} by zero duration"),
                    );
                }
            }
            BinaryOp::Shl | BinaryOp::Shr => {
                let left_ty = self
                    .settled_ty_at(left_span)
                    .filter(Ty::is_integer)
                    .or_else(|| self.settled_ty_at(result_span).filter(Ty::is_integer));
                let Some(left_ty) = left_ty else {
                    return;
                };
                let Some(bit_width) = self.integer_bit_width(&left_ty) else {
                    return;
                };
                if let Some(shift) = self.eval_const_int(right) {
                    if shift < 0 || shift >= i128::from(bit_width) {
                        self.report_error(
                            TypeErrorKind::ShiftOverflow,
                            &right.1,
                            format!(
                                "shift amount {shift} is out of range for `{}` (valid range: 0..{bit_width})",
                                left_ty.user_facing(),
                            ),
                        );
                    }
                }
            }
            _ => {}
        }
    }

    // ── Invalid constant durations ─────────────────────────────────

    fn check_ct_duration_operand(&mut self, expr: &Spanned<Expr>, allow_zero: bool, message: &str) {
        let Some(ns) = self.eval_const_duration(expr) else {
            return;
        };
        let invalid = if allow_zero { ns < 0 } else { ns <= 0 };
        if invalid {
            self.report_error(TypeErrorKind::InvalidDuration, &expr.1, message.to_string());
        }
    }

    // ── Constant negative index and const-resolved Array OOB ───────

    fn check_ct_index(&mut self, object: &Spanned<Expr>, index: &Spanned<Expr>) {
        let Some(obj_ty) = self.settled_ty_at(&object.1) else {
            return;
        };
        let Some(value) = self.eval_const_int(index) else {
            return;
        };
        match &obj_ty {
            Ty::Array(_, length) => {
                let length = i128::from(*length);
                if value < 0 || value >= length {
                    let valid = if length == 0 {
                        "it has no elements".to_string()
                    } else {
                        format!("its indexes are 0 to {}", length - 1)
                    };
                    self.report_error(
                        TypeErrorKind::IndexOutOfRange,
                        &index.1,
                        format!(
                            "index {value} is out of range for `{}`; {valid}",
                            obj_ty.user_facing(),
                        ),
                    );
                }
            }
            Ty::String
            | Ty::Bytes
            | Ty::Slice(_)
            | Ty::Named {
                head: TypeHead::Builtin(BuiltinType::Vec),
                ..
            } if value < 0 => {
                self.report_error(
                    TypeErrorKind::IndexOutOfRange,
                    &index.1,
                    format!(
                        "negative index {value} is out of range for `{}`",
                        obj_ty.user_facing(),
                    ),
                );
            }
            _ => {}
        }
    }

    // ── Settled type and constant evaluation helpers ─────────────────────

    pub(super) fn settled_ty_at(&self, span: &Span) -> Option<Ty> {
        let key = SpanKey::in_module(span, self.current_module_idx);
        let ty = self
            .numeric_operand_coercions
            .get(&key)
            .or_else(|| self.expr_types.get(&key))?;
        Some(self.subst.resolve(ty).materialize_literal_defaults())
    }

    pub(super) fn settled_resolved_ty_at(&self, span: &Span) -> Option<ResolvedTy> {
        let ty = self.settled_ty_at(span)?;
        ResolvedTy::from_ty(&ty).ok()
    }

    pub(super) fn eval_const_int(&self, expr: &Spanned<Expr>) -> Option<i128> {
        let expected = self
            .settled_resolved_ty_at(&expr.1)
            .filter(ResolvedTy::is_integer)
            .unwrap_or(ResolvedTy::I64);
        match self.eval_checked_scalar_const_expr(expr, &expected) {
            Ok(ConstantValue::Integer(value)) => Some(value),
            _ => None,
        }
    }

    pub(super) fn eval_const_duration(&self, expr: &Spanned<Expr>) -> Option<i64> {
        match self.eval_checked_scalar_const_expr(expr, &ResolvedTy::Duration) {
            Ok(ConstantValue::Duration(ns)) => Some(ns),
            _ => None,
        }
    }

    pub(super) fn eval_const_string(&self, expr: &Spanned<Expr>) -> Option<String> {
        match self.eval_checked_scalar_const_expr(expr, &ResolvedTy::String) {
            Ok(ConstantValue::String(s)) => Some(s),
            _ => None,
        }
    }

    fn eval_const_bool(&self, expr: &Spanned<Expr>) -> Option<bool> {
        match self.eval_checked_scalar_const_expr(expr, &ResolvedTy::Bool) {
            Ok(ConstantValue::Bool(b)) => Some(b),
            _ => None,
        }
    }

    fn integer_bit_width(&self, ty: &Ty) -> Option<u32> {
        match ty {
            Ty::I8 | Ty::U8 => Some(8),
            Ty::I16 | Ty::U16 => Some(16),
            Ty::I32 | Ty::U32 => Some(32),
            Ty::I64 | Ty::U64 => Some(64),
            Ty::Isize | Ty::Usize => Some(u32::from(self.pointer_width())),
            _ => None,
        }
    }
}

/// Walk every executable body and expression owned by a top-level item
/// (excluding `Item::Const`, whose initializer is validated by `constants.rs`).
pub(super) fn walk_item_bodies<V: NodeVisitor>(item: &Item, visitor: &mut V) {
    match item {
        Item::Function(fd) => walk_block(&fd.body, visitor),
        Item::Impl(id) => {
            for method in &id.methods {
                walk_block(&method.body, visitor);
            }
        }
        Item::Trait(td) => {
            for trait_item in &td.items {
                if let TraitItem::Method(method) = trait_item {
                    if let Some(body) = &method.body {
                        walk_block(body, visitor);
                    }
                }
            }
        }
        Item::Actor(ad) => {
            if let Some(init) = &ad.init {
                walk_block(&init.body, visitor);
            }
            for field in &ad.fields {
                if let Some((default, span)) = &field.default {
                    walk_expr(default, span, visitor);
                }
            }
            for rf in &ad.receive_fns {
                walk_block(&rf.body, visitor);
            }
            for method in &ad.methods {
                walk_block(&method.body, visitor);
            }
        }
        Item::Supervisor(sd) => {
            if let Some((backoff, span)) = &sd.backoff {
                walk_expr(backoff, span, visitor);
            }
            for child in &sd.children {
                for (arg, span) in child.expressions() {
                    walk_expr(arg, span, visitor);
                }
            }
            for method in &sd.methods {
                walk_block(&method.body, visitor);
            }
        }
        Item::Machine(md) => {
            for transition in md.authored_transitions() {
                if let Some((guard, span)) = &transition.guard {
                    walk_expr(guard, span, visitor);
                }
                walk_expr(&transition.body.0, &transition.body.1, visitor);
            }
        }
        Item::Const(_)
        | Item::Macro(_)
        | Item::MacroCall(_)
        | Item::Import(_)
        | Item::TypeDecl(_)
        | Item::TypeAlias(_)
        | Item::ExternBlock(_)
        | Item::Record(_) => {}
    }
}
