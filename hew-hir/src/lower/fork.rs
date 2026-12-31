use rustc_hash::FxHashMap as HashMap;

use hew_parser::ast::{BinaryOp, Expr, Span, Spanned};
use hew_types::{CallTarget, MethodCallReceiverKind, MethodCallRewrite, ResolvedTy, SpanKey};

use super::LowerCtx;
use crate::{
    HirBinding, HirBlock, HirClosureCapture, HirDiagnostic, HirDiagnosticKind, HirExpr,
    HirExprKind, HirStmt, HirStmtKind, IntentKind,
};

/// Values evaluated before starting a child. The root key can identify a
/// callable record field; it replaces the callee, never the invocation itself.
#[derive(Debug)]
pub(super) struct ForkCallInputs {
    root: SpanKey,
    values: HashMap<SpanKey, HirBinding>,
}

impl LowerCtx<'_> {
    pub(super) fn fork_input(&mut self, span: &Span, intent: IntentKind) -> Option<HirExpr> {
        let key = self.mk_key(span);
        let inputs = self.fork_call_inputs.as_ref()?;
        if inputs.root == key {
            return None;
        }
        let binding = inputs.values.get(&key)?.clone();
        Some(self.fork_binding_ref(&binding, intent))
    }

    pub(super) fn fork_field_callee(&mut self, span: &Span) -> Option<HirExpr> {
        let key = self.mk_key(span);
        let inputs = self.fork_call_inputs.as_ref()?;
        if inputs.root != key {
            return None;
        }
        let binding = inputs.values.get(&key)?.clone();
        Some(self.fork_binding_ref(&binding, IntentKind::Read))
    }

    pub(super) fn fork_binding_ref(&mut self, binding: &HirBinding, intent: IntentKind) -> HirExpr {
        self.make_binding_ref(
            binding.name.clone(),
            binding.id,
            binding.ty.clone(),
            intent,
            binding.span.clone(),
        )
    }

    pub(super) fn fork_temporary(
        &mut self,
        value: HirExpr,
        consume: bool,
        statements: &mut Vec<HirStmt>,
    ) -> HirBinding {
        let id = self.ids.binding();
        let binding = HirBinding {
            id,
            name: format!("$fork_{}", id.0),
            ty: value.ty.clone(),
            mutable: true,
            span: value.span.clone(),
            is_consume: consume,
            origin: crate::BindingOrigin::Synthetic,
        };
        statements.push(HirStmt {
            node: self.ids.node(),
            span: value.span.clone(),
            kind: HirStmtKind::Let(binding.clone(), Some(value)),
        });
        binding
    }

    fn capture_fork_input(
        &mut self,
        key: SpanKey,
        value: HirExpr,
        inputs: &mut ForkCallInputs,
        statements: &mut Vec<HirStmt>,
        captures: &mut Vec<HirClosureCapture>,
    ) {
        let Some(fact) = self.checked_fork_transfers.get(&key).copied() else {
            self.diagnostics.push(HirDiagnostic::new(
                HirDiagnosticKind::CheckerBoundaryViolation {
                    name: "fork input".to_string(),
                    reason: "missing checked owning transfer".to_string(),
                },
                value.span.clone(),
                "a fork input requires checker-owned transfer facts",
            ));
            return;
        };
        let binding = self.fork_temporary(
            value,
            fact.acquisition == hew_types::ClosureCaptureAcquisition::Move,
            statements,
        );
        captures.push(HirClosureCapture {
            binding: binding.id,
            name: binding.name.clone(),
            use_span: binding.span.clone(),
            ty: binding.ty.clone(),
            // These are fresh owning compiler temporaries. Their sole owner
            // moves into the child; source copies happened at initialization.
            acquisition: hew_types::ClosureCaptureAcquisition::Move,
            access: hew_types::ClosureCaptureAccess::Var,
            consumption: hew_types::ClosureCaptureConsumption::Consumed,
            is_send: fact.is_send,
            is_sync: fact.is_sync,
        });
        inputs.values.insert(key, binding);
    }

    pub(super) fn prepare_fork_call(
        &mut self,
        source: &Spanned<Expr>,
        statements: &mut Vec<HirStmt>,
    ) -> (HirExpr, Vec<HirClosureCapture>) {
        let key = self.mk_key(&source.1);
        let mut inputs = ForkCallInputs {
            root: key.clone(),
            values: HashMap::default(),
        };
        let mut captures = Vec::new();
        let mut late_receiver = None;
        let args = match &source.0 {
            Expr::Call { function, args, .. } => {
                if matches!(
                    self.ordinary_call_target(&source.1),
                    Some(CallTarget::IndirectFunctionValue)
                ) {
                    let value = self.lower_expr(function, IntentKind::Read);
                    self.capture_fork_input(
                        self.mk_key(&function.1),
                        value,
                        &mut inputs,
                        statements,
                        &mut captures,
                    );
                }
                args
            }
            Expr::MethodCall {
                receiver,
                method,
                args,
            } => {
                if let Some(MethodCallRewrite::RecordFnFieldCall { field_ty }) =
                    self.checked_method_rewrite(&key)
                {
                    let object = self.lower_expr(receiver, IntentKind::Read);
                    let value = self.make_expr(
                        HirExprKind::FieldAccess {
                            object: Box::new(object),
                            field: method.0.to_string(),
                        },
                        field_ty,
                        IntentKind::Read,
                        source.1.clone(),
                    );
                    self.capture_fork_input(key, value, &mut inputs, statements, &mut captures);
                } else if !matches!(
                    self.method_call_receiver_kinds.get(&key),
                    Some(
                        MethodCallReceiverKind::ModuleBinding { .. }
                            | MethodCallReceiverKind::EnumConstructorPath { .. }
                    )
                ) && self.expr_types.contains_key(&self.mk_key(&receiver.1))
                {
                    if self.moves_after_arguments(&receiver.1) {
                        late_receiver = Some(&**receiver);
                    } else {
                        let value = self.lower_expr(receiver, IntentKind::Read);
                        self.capture_fork_input(
                            self.mk_key(&receiver.1),
                            value,
                            &mut inputs,
                            statements,
                            &mut captures,
                        );
                    }
                }
                args
            }
            _ => {
                return (
                    self.unsupported_expr(source.1.clone(), "fork requires a checked invocation"),
                    captures,
                )
            }
        };
        // Source order is preserved even when named arguments are later placed
        // into the callee's parameter order, except that a move waits for the
        // arguments that read the same place.
        let (late, early): (Vec<_>, Vec<_>) = args
            .iter()
            .map(hew_parser::ast::CallArg::expr)
            .partition(|arg| self.moves_after_arguments(&arg.1));
        for arg in early.into_iter().chain(late).chain(late_receiver) {
            let value = self.lower_expr(arg, IntentKind::Read);
            self.capture_fork_input(
                self.mk_key(&arg.1),
                value,
                &mut inputs,
                statements,
                &mut captures,
            );
        }
        let saved = self.fork_call_inputs.replace(inputs);
        let call = self.lower_expr(source, IntentKind::Consume);
        self.fork_call_inputs = saved;
        (call, captures)
    }

    pub(super) fn fork_body(
        &mut self,
        body: HirBlock,
        mut captures: Vec<HirClosureCapture>,
        result_lifetime: crate::HirTaskScopeResult,
    ) -> HirExpr {
        let task_ty = ResolvedTy::Task(Box::new(body.ty.clone()));
        let span = body.span.clone();
        self.capture_metadata(&mut captures, &span);
        self.make_expr(
            HirExprKind::ForkBlock {
                body,
                captures,
                task_ty: task_ty.clone(),
                result_lifetime,
            },
            task_ty,
            IntentKind::Consume,
            span,
        )
    }

    pub(super) fn fork_result_block(
        &mut self,
        statements: Vec<HirStmt>,
        tail: HirExpr,
        span: Span,
    ) -> HirBlock {
        HirBlock {
            node: self.ids.node(),
            scope: self.ids.scope(),
            ty: tail.ty.clone(),
            statements,
            tail: Some(Box::new(tail)),
            span,
            exit: None,
            continues: false,
        }
    }

    pub(super) fn lower_fork_invocation(
        &mut self,
        source: &Spanned<Expr>,
        result_lifetime: crate::HirTaskScopeResult,
    ) -> HirExpr {
        let mut statements = Vec::new();
        let (call, captures) = self.prepare_fork_call(source, &mut statements);
        let body = self.fork_result_block(Vec::new(), call, source.1.clone());
        let child = self.fork_body(body, captures, result_lifetime);
        let block = self.fork_result_block(statements, child, source.1.clone());
        let ty = block.ty.clone();
        self.make_expr(
            HirExprKind::Block(block),
            ty,
            IntentKind::Consume,
            source.1.clone(),
        )
    }

    /// `await tasks` over a `Vec<Task<T>>`: join every child and collect the
    /// results into a `Vec<T>` in the vector's own order.
    ///
    /// A vector element cannot be moved out by index, so the source is first
    /// reversed into a second vector and then drained from its back; the joins
    /// then run front-to-back. Every child is already running by this point, so
    /// the order fixes the join and result order, not the concurrency.
    pub(super) fn lower_vector_await(
        &mut self,
        tasks: HirExpr,
        output_ty: &ResolvedTy,
        results_ty: &ResolvedTy,
        span: Span,
    ) -> HirBlock {
        let handles_ty = tasks.ty.clone();
        let task_ty = ResolvedTy::Task(Box::new(output_ty.clone()));
        let mut statements = Vec::new();
        let source = self.fork_temporary(tasks, true, &mut statements);

        let empty = self.make_vec_new_expr(handles_ty, span.clone());
        let pending = self.fork_temporary(empty, true, &mut statements);
        let receiver = self.fork_binding_ref(&source, IntentKind::Read);
        let popped = self.make_vec_pop_expr(receiver, &task_ty, span.clone());
        let target = self.fork_binding_ref(&pending, IntentKind::Read);
        let push = self.make_vec_push_expr(target, popped, span.clone());
        let reverse = self.make_drain_loop(&source, &task_ty, push, span.clone());
        statements.push(reverse);

        let empty = self.make_vec_new_expr(results_ty.clone(), span.clone());
        let results = self.fork_temporary(empty, true, &mut statements);
        let receiver = self.fork_binding_ref(&pending, IntentKind::Read);
        let popped = self.make_vec_pop_expr(receiver, &task_ty, span.clone());
        let joined = self.make_expr(
            HirExprKind::AwaitTask {
                operand: Box::new(popped),
                output_ty: output_ty.clone(),
            },
            output_ty.clone(),
            IntentKind::Read,
            span.clone(),
        );
        let target = self.fork_binding_ref(&results, IntentKind::Read);
        let push = self.make_vec_push_expr(target, joined, span.clone());
        let join = self.make_drain_loop(&pending, &task_ty, push, span.clone());
        statements.push(join);

        let tail = self.fork_binding_ref(&results, IntentKind::Consume);
        self.fork_result_block(statements, tail, span)
    }

    /// `while vector.len() > 0 { body }` — one drain step per element.
    fn make_drain_loop(
        &mut self,
        vector: &HirBinding,
        elem_ty: &ResolvedTy,
        body: HirExpr,
        span: Span,
    ) -> HirStmt {
        let receiver = self.fork_binding_ref(vector, IntentKind::Read);
        let len = self.make_vec_len_call(receiver, elem_ty, span.clone());
        let zero = self.make_i64_literal(0, span.clone());
        let condition = self.make_expr(
            HirExprKind::binary(len, BinaryOp::Greater, zero),
            ResolvedTy::Bool,
            IntentKind::Read,
            span.clone(),
        );
        let step = HirStmt {
            node: self.ids.node(),
            kind: HirStmtKind::Expr(body),
            span: span.clone(),
        };
        let body = self.make_unit_block(vec![step], None, ResolvedTy::Unit, span.clone());
        let loop_expr = self.make_expr(
            HirExprKind::While {
                label: None,
                condition: Box::new(condition),
                body,
            },
            ResolvedTy::Unit,
            IntentKind::Read,
            span.clone(),
        );
        HirStmt {
            node: self.ids.node(),
            kind: HirStmtKind::Expr(loop_expr),
            span,
        }
    }

    fn make_vec_pop_expr(&mut self, vector: HirExpr, elem_ty: &ResolvedTy, span: Span) -> HirExpr {
        let kind = self.collection_call_kind(
            hew_types::RuntimeCallFamily::Vector(hew_types::VecValueOp::Pop),
            vec![vector],
            elem_ty,
            &span,
        );
        self.make_expr(kind, elem_ty.clone(), IntentKind::Consume, span)
    }

    pub(super) fn lower_fork_batch(
        &mut self,
        sources: &[Spanned<Expr>],
        output_ty: ResolvedTy,
        span: Span,
        result_lifetime: crate::HirTaskScopeResult,
    ) -> HirExpr {
        let mut parent_statements = Vec::new();
        let mut batch_captures = Vec::new();
        let mut batch_statements = Vec::new();
        let mut results = Vec::new();
        for source in sources {
            let (call, captures) = self.prepare_fork_call(source, &mut parent_statements);
            batch_captures.extend(captures.iter().cloned());
            let output_ty = call.ty.clone();
            let body = self.fork_result_block(Vec::new(), call, source.1.clone());
            let child = self.fork_body(body, captures, result_lifetime);
            let binding = self.fork_temporary(child, true, &mut batch_statements);
            let operand = self.fork_binding_ref(&binding, IntentKind::Consume);
            results.push(self.make_expr(
                HirExprKind::AwaitTask {
                    operand: Box::new(operand),
                    output_ty: output_ty.clone(),
                },
                output_ty,
                IntentKind::Read,
                source.1.clone(),
            ));
        }
        // The aggregate task owns these children from creation. No task handle
        // crosses a scope boundary, and every child starts before the first wait.
        let result = if matches!(output_ty, ResolvedTy::Tuple(_)) {
            self.make_expr(
                HirExprKind::TupleLiteral { elements: results },
                output_ty,
                IntentKind::Consume,
                span.clone(),
            )
        } else {
            let empty = self.make_vec_new_expr(output_ty.clone(), span.clone());
            let vector = self.fork_temporary(empty, true, &mut batch_statements);
            for result in results {
                let receiver = self.fork_binding_ref(&vector, IntentKind::Read);
                let push = self.make_vec_push_expr(receiver, result, span.clone());
                batch_statements.push(HirStmt {
                    node: self.ids.node(),
                    kind: HirStmtKind::Expr(push),
                    span: span.clone(),
                });
            }
            self.fork_binding_ref(&vector, IntentKind::Consume)
        };
        let batch_body = self.fork_result_block(batch_statements, result, span.clone());
        let batch = self.fork_body(batch_body, batch_captures, result_lifetime);
        let block = self.fork_result_block(parent_statements, batch, span.clone());
        let ty = block.ty.clone();
        self.make_expr(HirExprKind::Block(block), ty, IntentKind::Consume, span)
    }
}
