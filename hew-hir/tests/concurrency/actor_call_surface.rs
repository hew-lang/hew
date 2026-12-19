use hew_hir::{lower_program, HirExpr, HirExprKind, HirItem, HirStmtKind, ResolutionCtx};
use hew_types::{module_registry::ModuleRegistry, Checker};

fn lower_checked(source: &str) -> hew_hir::LowerOutput {
    let parsed = hew_parser::parse(source);
    assert!(
        parsed.errors.is_empty(),
        "parse errors: {:?}",
        parsed.errors
    );
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let tc_output = checker.check_program(&parsed.program);
    assert!(
        tc_output.errors.is_empty(),
        "type errors: {:?}",
        tc_output.errors
    );
    lower_program(
        &parsed.program,
        &tc_output,
        &ResolutionCtx,
        hew_hir::TargetArch::host(),
    )
}

#[allow(
    clippy::too_many_lines,
    reason = "single exhaustive walker over HirExprKind variants; splitting risks traversal gaps"
)]
fn visit_expr<'a>(expr: &'a HirExpr, out: &mut Vec<&'a HirExpr>) {
    out.push(expr);
    match &expr.kind {
        HirExprKind::Call { callee, args, .. } => {
            visit_expr(callee, out);
            for arg in args {
                visit_expr(arg, out);
            }
        }
        HirExprKind::Interpolation { segments } => {
            for value in segments
                .iter()
                .filter_map(hew_hir::HirInterpolationSegment::value)
            {
                visit_expr(value, out);
            }
        }
        HirExprKind::ChildrenOperation { receiver, .. } => visit_expr(receiver, out),
        HirExprKind::StartMember { owner, args, .. } => {
            visit_expr(owner, out);
            for (_, arg) in args {
                visit_expr(arg, out);
            }
        }
        HirExprKind::Spawn { args, .. } => {
            for (_, arg) in args {
                visit_expr(arg, out);
            }
        }
        HirExprKind::ActorMessage { receiver, args, .. }
        | HirExprKind::ActorDelivery { receiver, args, .. }
        | HirExprKind::ActorAsk { receiver, args, .. }
        | HirExprKind::ActorGenStream { receiver, args, .. }
        | HirExprKind::CallDynMethod { receiver, args, .. }
        | HirExprKind::ResolvedImplCall { receiver, args, .. }
        | HirExprKind::VarSelfMethodCall { receiver, args, .. } => {
            visit_expr(receiver, out);
            for arg in args {
                visit_expr(arg, out);
            }
        }
        HirExprKind::Block(block)
        | HirExprKind::CollectionLiteralBlock(block)
        | HirExprKind::Scope { body: block, .. }
        | HirExprKind::ForkBlock { body: block, .. }
        | HirExprKind::GenBlock { body: block, .. } => visit_block(block, out),
        HirExprKind::Yield { value, .. } | HirExprKind::Return { value, .. } => {
            if let Some(value) = value {
                visit_expr(value, out);
            }
        }
        HirExprKind::Binary { first, steps } => {
            for operand in HirExprKind::binary_operands(first, steps) {
                visit_expr(operand, out);
            }
        }
        HirExprKind::IdentityCompare { left, right } => {
            visit_expr(left, out);
            visit_expr(right, out);
        }
        HirExprKind::Unary { operand, .. } | HirExprKind::WireCodec { operand, .. } => {
            visit_expr(operand, out);
        }
        HirExprKind::CallableSpecialize { source, .. }
        | HirExprKind::SubsumedValue { source, .. } => visit_expr(source, out),
        HirExprKind::TaskRace {
            members: elements, ..
        }
        | HirExprKind::TupleLiteral { elements }
        | HirExprKind::ArrayLiteral { elements } => {
            for elem in elements {
                visit_expr(elem, out);
            }
        }
        HirExprKind::RcIntrinsic {
            receiver, value, ..
        } => {
            if let Some(receiver) = receiver {
                visit_expr(receiver, out);
            }
            if let Some(value) = value {
                visit_expr(value, out);
            }
        }
        HirExprKind::If {
            condition,
            then_expr,
            else_expr,
        } => {
            visit_expr(condition, out);
            visit_expr(then_expr, out);
            if let Some(else_expr) = else_expr {
                visit_expr(else_expr, out);
            }
        }
        HirExprKind::StructInit { fields, base, .. } => {
            for (_, field) in fields {
                visit_expr(field, out);
            }
            if let Some(base) = base {
                visit_expr(base, out);
            }
        }
        HirExprKind::FieldAccess { object, .. } => visit_expr(object, out),
        HirExprKind::ScopeRecovery { scope, handler, .. } => {
            visit_expr(scope, out);
            visit_expr(handler, out);
        }
        HirExprKind::With { bindings, body } => {
            for (_, value) in bindings {
                visit_expr(value, out);
            }
            visit_block(body, out);
        }
        HirExprKind::ScopeDeadline { duration, body, .. } => {
            visit_expr(duration, out);
            visit_block(body, out);
        }
        HirExprKind::Closure { body, .. } => {
            visit_expr(body, out);
        }
        HirExprKind::TupleIndex { tuple, .. } => visit_expr(tuple, out),
        HirExprKind::Index { container, index }
        | HirExprKind::BorrowedIndex { container, index } => {
            visit_expr(container, out);
            visit_expr(index, out);
        }
        HirExprKind::Slice {
            container,
            start,
            end,
            ..
        } => {
            visit_expr(container, out);
            if let Some(start) = start {
                visit_expr(start, out);
            }
            if let Some(end) = end {
                visit_expr(end, out);
            }
        }
        HirExprKind::CoerceToDynTrait { value, .. }
        | HirExprKind::ArrayRepeat { value }
        | HirExprKind::NumericCast { value, .. }
        | HirExprKind::SaturatingWidthCast { value, .. }
        | HirExprKind::TryWidthCast { value, .. } => {
            visit_expr(value, out);
        }
        HirExprKind::GeneratorNext { receiver, .. }
        | HirExprKind::SettleCursor { cursor: receiver } => {
            visit_expr(receiver, out);
        }
        HirExprKind::MachineVariantCtor { payload, .. } => {
            if let Some(fields) = payload {
                for (_, val) in fields {
                    visit_expr(val, out);
                }
            }
        }
        HirExprKind::While {
            condition, body, ..
        } => {
            visit_expr(condition, out);
            visit_block(body, out);
        }
        HirExprKind::RangeValue { start, end, .. } => {
            visit_expr(start, out);
            visit_expr(end, out);
        }
        HirExprKind::RangeAdapt { range, adapter } => {
            visit_expr(range, out);
            if let hew_hir::HirRangeAdapter::Step(step) = adapter {
                visit_expr(step, out);
            }
        }
        HirExprKind::ForRange { range, body, .. } => {
            visit_expr(range, out);
            visit_block(body, out);
        }
        HirExprKind::Match { scrutinee, arms } => {
            visit_expr(scrutinee, out);
            for arm in arms {
                visit_expr(&arm.body, out);
            }
        }
        HirExprKind::Loop { body, .. } => visit_block(body, out),
        HirExprKind::RecordCloneCall { src, .. } => visit_expr(src, out),
        HirExprKind::Select(_)
        | HirExprKind::AwaitTask { .. }
        | HirExprKind::BindingRef { .. }
        | HirExprKind::ContextReader { .. }
        | HirExprKind::Literal(_)
        | HirExprKind::RegexLiteralRef { .. }
        | HirExprKind::Break { .. }
        | HirExprKind::Continue { .. }
        | HirExprKind::ActorSelf
        | HirExprKind::Unsupported(_)
        | HirExprKind::CallTraitMethodStatic { .. } => {}
    }
}

fn visit_block<'a>(block: &'a hew_hir::HirBlock, out: &mut Vec<&'a HirExpr>) {
    for stmt in &block.statements {
        match &stmt.kind {
            HirStmtKind::Let(_, Some(expr))
            | HirStmtKind::Expr(expr)
            | HirStmtKind::Return(Some(expr)) => visit_expr(expr, out),
            HirStmtKind::Destructure { value, .. } => visit_expr(value, out),
            HirStmtKind::Assign { target, value, .. } => {
                visit_expr(target, out);
                visit_expr(value, out);
            }
            HirStmtKind::Let(_, None) | HirStmtKind::Return(None) => {}
            HirStmtKind::Defer { body, .. } => visit_expr(body, out),
        }
    }
    if let Some(tail) = &block.tail {
        visit_expr(tail, out);
    }
}

#[test]
fn actor_spawn_send_and_ask_lower_to_explicit_hir_surface() {
    let output = lower_checked(
        r"actor Counter {
    let count: i64;

    receive fn increment(n: i64) {}

    receive fn print_total() -> i64 {
        return 1;
    }
}

fn main() -> i64 {
    let c = spawn Counter { count: 0 };
    let _ = c.increment(10);
    let _ = c.print_total();
    return 0;
}
",
    );

    assert!(
        output.diagnostics.is_empty(),
        "HIR lowering should be diagnostic-free: {:?}",
        output.diagnostics
    );
    let main = output
        .module
        .items
        .iter()
        .find_map(|item| match item {
            HirItem::Function(func) if func.name == "main" => Some(func),
            _ => None,
        })
        .expect("main function should lower");
    let mut exprs = Vec::new();
    visit_block(&main.body, &mut exprs);

    assert!(
        exprs.iter().any(|expr| matches!(
            &expr.kind,
            HirExprKind::Spawn { actor_name, .. } if actor_name == "Counter"
        )),
        "spawn Counter site should lower to HirExprKind::Spawn: {:#?}",
        main.body
    );
    // The call is the send: there is no separate `send` keyword, so an
    // ordinary call on an actor handle waits for completion like any other
    // call. `c.increment(10)` lowers to `HirExprKind::ActorAsk` with a
    // `Unit` reply type (the one-way view lives in `mailbox(target,
    // on_full: ..)`, not in a distinct HIR node).
    assert!(
        exprs.iter().any(|expr| matches!(
            &expr.kind,
            HirExprKind::ActorAsk { handler, reply_ty: hew_types::ResolvedTy::Unit, .. }
                if output.module.defs.path(*handler) == "Counter::increment"
        )),
        "c.increment(10) should lower to HirExprKind::ActorAsk with a Unit reply: {:#?}",
        main.body
    );
    assert!(
        exprs.iter().any(|expr| matches!(
            &expr.kind,
            HirExprKind::ActorAsk { handler, .. }
                if output.module.defs.path(*handler) == "Counter::print_total"
        )),
        "c.print_total() should lower to HirExprKind::ActorAsk: {:#?}",
        main.body
    );
}

#[test]
fn actor_ask_let_value_lowers_to_actor_ask_hir_node() {
    // An actor ask is an ordinary call (U383): no `await`. The HIR node must be
    // `HirExprKind::ActorAsk` carrying the handler's declared return type (the
    // inner `i64`), not the wrapped `Result<i64, ActorError>`. The
    // `let v = g.get()` binding stores the full `Result` value; the `ActorAsk`
    // node itself records the inner reply type for codegen sizing.
    let output = lower_checked(
        r"
        actor Getter {
            receive fn get() -> i64 {
                7
            }
        }

        fn request_value() {
            let g = spawn Getter;
            let v = g.get();
            let _ = v;
        }
        ",
    );

    assert!(
        output.diagnostics.is_empty(),
        "actor-ask let-value should lower without HIR diagnostics: {:?}",
        output.diagnostics
    );

    let main = output
        .module
        .items
        .iter()
        .find_map(|item| match item {
            HirItem::Function(func) if func.name == "request_value" => Some(func),
            _ => None,
        })
        .expect("request_value function should lower");

    let HirStmtKind::Let(binding, Some(value)) = &main.body.statements[1].kind else {
        panic!(
            "second statement should be `let v = g.get()`; got {:#?}",
            main.body.statements[1]
        );
    };
    assert_eq!(binding.name, "v");

    assert_eq!(value.ty, binding.ty);
    assert!(matches!(
        &value.ty,
        hew_types::ResolvedTy::Named { head: hew_types::TypeHead::Builtin(hew_types::BuiltinType::Result), args, .. } if args.len() == 2 && matches!(args[0], hew_types::ResolvedTy::I64)
    ));
    let (handler, reply_ty) = match &value.kind {
        HirExprKind::ActorAsk {
            handler, reply_ty, ..
        } => (*handler, reply_ty),
        other => panic!("an actor ask should lower to HirExprKind::ActorAsk, got {other:#?}"),
    };

    assert_eq!(
        output.module.defs.path(handler),
        "Getter::get",
        "ActorAsk should carry the exact handler declaration"
    );
    assert_eq!(
        reply_ty.user_facing().to_string(),
        "i64",
        "ActorAsk reply_ty carries the handler's declared return type (inner i64, not the wrapped Result)"
    );
}
