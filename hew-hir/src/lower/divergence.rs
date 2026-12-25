//! Expressions with an operand that never produces a value.

use super::*;

fn diverges(expr: &HirExpr) -> bool {
    expr.ty == ResolvedTy::Never
}

fn statement_diverges(statement: &HirStmt) -> bool {
    super::block_diverges(std::slice::from_ref(statement))
}

/// The operands an expression always evaluates before its own operation, in
/// evaluation order.
#[expect(
    clippy::too_many_lines,
    reason = "one table of every expression kind that has operands"
)]
fn operands(kind: &mut HirExprKind) -> Vec<&mut HirExpr> {
    fn in_order<'a>(
        first: Option<&'a mut HirExpr>,
        args: &'a mut [HirExpr],
        order: &[usize],
    ) -> Vec<&'a mut HirExpr> {
        let mut operands: Vec<_> = first.into_iter().collect();
        if order.len() == args.len() {
            let mut args: Vec<_> = args.iter_mut().map(Some).collect();
            operands.extend(
                order
                    .iter()
                    .filter_map(|&index| args.get_mut(index).and_then(Option::take)),
            );
        } else {
            operands.extend(args);
        }
        operands
    }
    fn named(fields: &mut [(String, HirExpr)]) -> impl Iterator<Item = &mut HirExpr> {
        fields.iter_mut().map(|(_, field)| field)
    }
    match kind {
        HirExprKind::Call {
            callee: first,
            args,
            evaluation_order,
            ..
        }
        | HirExprKind::CallDynMethod {
            receiver: first,
            args,
            evaluation_order,
            ..
        }
        | HirExprKind::VarSelfMethodCall {
            receiver: first,
            args,
            evaluation_order,
            ..
        }
        | HirExprKind::ActorMessage {
            receiver: first,
            args,
            evaluation_order,
            ..
        }
        | HirExprKind::ActorAsk {
            receiver: first,
            args,
            evaluation_order,
            ..
        }
        | HirExprKind::ActorGenStream {
            receiver: first,
            args,
            evaluation_order,
            ..
        } => in_order(Some(first), args, evaluation_order),
        HirExprKind::ResolvedImplCall { receiver, args, .. }
        | HirExprKind::ActorDelivery { receiver, args, .. } => in_order(Some(receiver), args, &[]),
        HirExprKind::CallTraitMethodStatic {
            receiver,
            args,
            evaluation_order,
            ..
        } => in_order(receiver.receiver_mut(), args, evaluation_order),
        HirExprKind::TupleLiteral { elements } | HirExprKind::ArrayLiteral { elements } => {
            elements.iter_mut().collect()
        }
        HirExprKind::Spawn { args, .. }
        | HirExprKind::MachineVariantCtor {
            payload: Some(args),
            ..
        } => named(args).collect(),
        HirExprKind::StartMember { owner, args, .. } => {
            std::iter::once(&mut **owner).chain(named(args)).collect()
        }
        HirExprKind::StructInit { fields, base, .. } => {
            named(fields).chain(base.as_deref_mut()).collect()
        }
        HirExprKind::With { bindings, .. } => bindings.iter_mut().map(|(_, value)| value).collect(),
        HirExprKind::Interpolation { segments } => segments
            .iter_mut()
            .filter_map(crate::HirInterpolationSegment::value_mut)
            .collect(),
        // The right side of `&&` and `||` may never run.
        HirExprKind::Binary { first, steps } => std::iter::once(&mut **first)
            .chain(
                steps
                    .iter_mut()
                    .take_while(|step| !matches!(step.op, BinaryOp::And | BinaryOp::Or))
                    .map(|step| &mut step.right),
            )
            .collect(),
        HirExprKind::Index { container, index }
        | HirExprKind::BorrowedIndex { container, index } => vec![container, index],
        HirExprKind::IdentityCompare { left, right } => vec![left, right],
        HirExprKind::RangeValue { start, end, .. } => vec![start, end],
        HirExprKind::Slice {
            container,
            start,
            end,
        } => std::iter::once(&mut **container)
            .chain(start.as_deref_mut())
            .chain(end.as_deref_mut())
            .collect(),
        HirExprKind::RangeAdapt { range, adapter } => match adapter {
            HirRangeAdapter::Reverse => vec![range],
            HirRangeAdapter::Step(step) => vec![range, step],
        },
        HirExprKind::RcIntrinsic {
            receiver, value, ..
        } => receiver
            .as_deref_mut()
            .into_iter()
            .chain(value.as_deref_mut())
            .collect(),
        HirExprKind::Unary { operand, .. }
        | HirExprKind::NumericCast { value: operand, .. }
        | HirExprKind::SaturatingWidthCast { value: operand, .. }
        | HirExprKind::TryWidthCast { value: operand, .. }
        | HirExprKind::ArrayRepeat { value: operand }
        | HirExprKind::FieldAccess {
            object: operand, ..
        }
        | HirExprKind::TupleIndex { tuple: operand, .. }
        | HirExprKind::CoerceToDynTrait { value: operand, .. }
        | HirExprKind::ChildrenOperation {
            receiver: operand, ..
        }
        | HirExprKind::AwaitTask { operand, .. }
        | HirExprKind::GeneratorNext {
            receiver: operand, ..
        }
        | HirExprKind::SettleCursor { cursor: operand }
        | HirExprKind::WireCodec { operand, .. }
        | HirExprKind::RecordCloneCall { src: operand, .. }
        | HirExprKind::CallableSpecialize {
            source: operand, ..
        }
        | HirExprKind::SubsumedValue { source: operand }
        | HirExprKind::ScopeDeadline {
            duration: operand, ..
        }
        | HirExprKind::If {
            condition: operand, ..
        }
        | HirExprKind::While {
            condition: operand, ..
        }
        | HirExprKind::ForRange { range: operand, .. }
        | HirExprKind::Match {
            scrutinee: operand, ..
        }
        | HirExprKind::Yield {
            value: Some(operand),
            ..
        }
        | HirExprKind::Return {
            value: Some(operand),
            ..
        } => vec![operand],
        _ => Vec::new(),
    }
}

impl LowerCtx<'_> {
    /// Replace an expression one of whose operands never produces a value
    /// (`f(a(), panic("p"), b())`) with the part that runs: the operands up to
    /// and including that one. Neither the operation nor what follows it is
    /// reached, so no later stage has to give it a type or a value.
    pub(super) fn stop_at_divergence(&mut self, mut expr: HirExpr) -> HirExpr {
        let span = expr.span.clone();
        if let HirExprKind::CollectionLiteralBlock(block) = &mut expr.kind {
            // Each element is one statement that adds it to the collection.
            for statement in &mut block.statements {
                if let HirStmtKind::Expr(entry) = &mut statement.kind {
                    let added = std::mem::replace(entry, HirExpr::vacant());
                    *entry = self.stop_at_divergence(added);
                }
            }
            // The first statement creates the collection. It has no element
            // type to use when the first element diverges.
            if let Some(HirStmtKind::Expr(entry)) =
                block.statements.get_mut(1).map(|entry| &mut entry.kind)
            {
                if diverges(entry) {
                    return std::mem::replace(entry, HirExpr::vacant());
                }
            }
        }
        if let HirExprKind::Block(block) | HirExprKind::CollectionLiteralBlock(block) =
            &mut expr.kind
        {
            if let Some(stop) = block.statements.iter().position(statement_diverges) {
                block.statements.truncate(stop + 1);
                block.tail = None;
                block.ty = ResolvedTy::Never;
                expr.ty = ResolvedTy::Never;
            }
            return expr;
        }
        let mut operands = operands(&mut expr.kind);
        let Some(stop) = operands.iter().position(|operand| diverges(operand)) else {
            return self.branch_to_diverging_side(expr);
        };
        operands.truncate(stop + 1);
        let mut operands: Vec<_> = operands
            .into_iter()
            .map(|operand| std::mem::replace(operand, HirExpr::vacant()))
            .collect();
        let last = operands.pop().expect("the diverging operand is the last");
        let statements: Vec<_> = operands
            .into_iter()
            .filter_map(|operand| self.evaluate_only(operand))
            .collect();
        if statements.is_empty() {
            return last;
        }
        let block = self.make_unit_block(statements, Some(last), ResolvedTy::Never, span.clone());
        self.make_expr(
            HirExprKind::Block(block),
            ResolvedTy::Never,
            IntentKind::Read,
            span,
        )
    }

    /// `ready && panic("p")` runs its right side only when the left side does
    /// not settle the value, so it is a branch: `if ready { panic("p") } else
    /// { false }`.
    fn branch_to_diverging_side(&mut self, mut expr: HirExpr) -> HirExpr {
        let HirExprKind::Binary { first, steps } = &mut expr.kind else {
            return expr;
        };
        let Some(at) = steps.iter().position(|step| {
            matches!(step.op, BinaryOp::And | BinaryOp::Or) && diverges(&step.right)
        }) else {
            return expr;
        };
        let rest = steps.split_off(at + 1);
        let step = steps.pop().expect("the diverging side is a step");
        let mut left = std::mem::replace(&mut **first, HirExpr::vacant());
        if let Some(value) = steps.last_mut().and_then(|step| step.result.take()) {
            left = self.make_expr(
                HirExprKind::Binary {
                    first: Box::new(left),
                    steps: std::mem::take(steps),
                },
                value.ty,
                IntentKind::Read,
                value.span,
            );
        }
        let settled = self.make_expr(
            HirExprKind::Literal(HirLiteral::Bool(step.op == BinaryOp::Or)),
            ResolvedTy::Bool,
            IntentKind::Read,
            expr.span.clone(),
        );
        let (then_expr, else_expr) = if step.op == BinaryOp::And {
            (step.right, settled)
        } else {
            (settled, step.right)
        };
        let branch = HirExprKind::If {
            condition: Box::new(left),
            then_expr: Box::new(then_expr),
            else_expr: Some(Box::new(else_expr)),
        };
        if rest.is_empty() {
            expr.kind = branch;
            return expr;
        }
        let first = self.make_expr(
            branch,
            ResolvedTy::Bool,
            IntentKind::Read,
            expr.span.clone(),
        );
        expr.kind = HirExprKind::Binary {
            first: Box::new(first),
            steps: rest,
        };
        self.branch_to_diverging_side(expr)
    }

    /// A store whose value never arrives evaluates the indexes that select its
    /// place and then the value. The place is neither read nor written.
    pub(super) fn store_diverging_value(
        &mut self,
        target: HirExpr,
        value: HirExpr,
        span: &Span,
    ) -> HirStmtKind {
        let mut elements = vec![value];
        let mut place = target;
        while let HirExprKind::Index { container, .. }
        | HirExprKind::BorrowedIndex { container, .. }
        | HirExprKind::FieldAccess {
            object: container, ..
        }
        | HirExprKind::TupleIndex {
            tuple: container, ..
        }
        | HirExprKind::SubsumedValue { source: container } = &mut place.kind
        {
            let container = std::mem::replace(&mut **container, HirExpr::vacant());
            if let HirExprKind::Index { index, .. } | HirExprKind::BorrowedIndex { index, .. } =
                &mut place.kind
            {
                elements.insert(0, std::mem::replace(&mut **index, HirExpr::vacant()));
            }
            place = container;
        }
        let evaluated = self.make_expr(
            HirExprKind::TupleLiteral { elements },
            ResolvedTy::Never,
            IntentKind::Read,
            span.clone(),
        );
        HirStmtKind::Expr(self.stop_at_divergence(evaluated))
    }

    /// Run an operand whose value nothing receives. A fresh value stays alive
    /// until the block unwinds, as it does while a call's arguments are
    /// evaluated. A plain read of a place has no effect to keep.
    fn evaluate_only(&mut self, mut operand: HirExpr) -> Option<HirStmt> {
        let span = operand.span.clone();
        let kind = match &operand.kind {
            HirExprKind::BindingRef { .. }
            | HirExprKind::Literal(_)
            | HirExprKind::RegexLiteralRef { .. }
            | HirExprKind::Unsupported(_) => return None,
            HirExprKind::FieldAccess { .. }
            | HirExprKind::TupleIndex { .. }
            | HirExprKind::Index { .. }
            | HirExprKind::BorrowedIndex { .. } => {
                operand.intent = IntentKind::Read;
                HirStmtKind::Expr(operand)
            }
            _ if operand.ty == ResolvedTy::Unit => HirStmtKind::Expr(operand),
            _ => {
                let name = format!("__hew_operand_{}", self.ids.binding().0);
                let binding =
                    self.bind_literal_builder(name, operand.ty.clone(), false, span.clone());
                HirStmtKind::Let(binding, Some(operand))
            }
        };
        Some(HirStmt {
            node: self.ids.node(),
            kind,
            span,
        })
    }
}
