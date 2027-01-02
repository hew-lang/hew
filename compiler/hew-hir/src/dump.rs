use std::fmt::Write as _;

use crate::node::{HirBlock, HirExpr, HirExprKind, HirItem, HirModule, HirStmtKind};

fn dump_destructure(
    defs: &hew_types::DefTable,
    out: &mut String,
    value: &HirExpr,
    fields: &[crate::node::HirDestructureField],
    indent: usize,
) {
    let pad = " ".repeat(indent);
    let names: Vec<&str> = fields
        .iter()
        .map(|field| {
            field
                .binding
                .as_ref()
                .map_or("_", |binding| binding.name.as_str())
        })
        .collect();
    writeln!(out, "{pad}destructure bind=[{}]", names.join(", ")).expect("write to string");
    dump_expr(defs, out, value, indent + 2);
}

#[must_use]
#[allow(
    clippy::too_many_lines,
    reason = "single match on HirItem variants; each arm renders one item kind \
              and splitting would obscure per-variant locality"
)]
pub fn dump_hir(module: &HirModule) -> String {
    let defs = &module.defs;
    let mut out = String::new();
    for item in &module.items {
        match item {
            HirItem::Function(func) => {
                writeln!(
                    out,
                    "fn {} {} -> {} declaration={:?} path={}",
                    func.id,
                    func.name,
                    func.return_ty.user_facing(),
                    func.declaration,
                    defs.path(func.declaration)
                )
                .expect("write to string");
                for param in &func.params {
                    writeln!(
                        out,
                        "  param {} {}: {}",
                        param.id,
                        param.name,
                        param.ty.user_facing()
                    )
                    .expect("write to string");
                }
                dump_block(defs, &mut out, &func.body, 2);
            }
            HirItem::TypeDecl(decl) => {
                writeln!(
                    out,
                    "type {} {} marker={:?} declaration={:?} path={}",
                    decl.id,
                    decl.name,
                    decl.marker,
                    decl.declaration,
                    defs.path(decl.declaration)
                )
                .expect("write to string");
                if let Some(module_short) = &decl.defining_module {
                    writeln!(
                        out,
                        "  defining-module {module_short} qualified={}",
                        decl.qualified_name(defs)
                    )
                    .expect("write to string");
                }
                for field in &decl.fields {
                    writeln!(out, "  field {}: {}", field.name, field.ty.user_facing())
                        .expect("write to string");
                }
            }
            HirItem::Record(record) => {
                writeln!(
                    out,
                    "record {} {} declaration={:?} path={}",
                    record.id,
                    record.name,
                    record.declaration,
                    defs.path(record.declaration)
                )
                .expect("write to string");
                if let Some(module_short) = &record.defining_module {
                    writeln!(
                        out,
                        "  defining-module {module_short} qualified={}",
                        record.qualified_name()
                    )
                    .expect("write to string");
                }
                for field in &record.fields {
                    writeln!(out, "  field {}: {}", field.name, field.ty.user_facing())
                        .expect("write to string");
                }
            }
            HirItem::Actor(actor) => {
                writeln!(
                    out,
                    "actor {} {} isolated={} max_heap={:?} mailbox={:?} cycle_capable={} declaration={:?} path={}",
                    actor.id,
                    actor.name,
                    actor.is_isolated,
                    actor.max_heap_bytes,
                    actor.protocol_descriptor.mailbox.capacity(),
                    actor.cycle_capable,
                    actor.declaration,
                    defs.path(actor.declaration)
                )
                .expect("write to string");
                for field in &actor.state_fields {
                    writeln!(out, "  field {}: {}", field.name, field.ty.user_facing())
                        .expect("write to string");
                }
                if let Some(init) = &actor.init {
                    writeln!(
                        out,
                        "  init params={} body_scope={}",
                        init.params.len(),
                        init.body.scope
                    )
                    .expect("write to string");
                    for param in &init.params {
                        writeln!(
                            out,
                            "    param {} {}: {}",
                            param.id,
                            param.name,
                            param.ty.user_facing()
                        )
                        .expect("write to string");
                    }
                    dump_block(defs, &mut out, &init.body, 4);
                }
                for rf in &actor.receive_handlers {
                    writeln!(
                        out,
                        "  receive {} params={} -> {} state_guard={:?} every_ns={:?} is_generator={} body_scope={} declaration={:?} path={}",
                        rf.name,
                        rf.params.len(),
                        rf.return_ty.user_facing(),
                        rf.state_guard,
                        rf.every_ns,
                        rf.is_generator,
                        rf.body.scope,
                        rf.declaration,
                        defs.path(rf.declaration)
                    )
                    .expect("write to string");
                    for param in &rf.params {
                        writeln!(
                            out,
                            "    param {} {}: {}",
                            param.id,
                            param.name,
                            param.ty.user_facing()
                        )
                        .expect("write to string");
                    }
                    dump_block(defs, &mut out, &rf.body, 4);
                }
                for m in &actor.methods {
                    writeln!(
                        out,
                        "  method {} params={} -> {} body_scope={}",
                        m.name,
                        m.params.len(),
                        m.return_ty.user_facing(),
                        m.body.scope
                    )
                    .expect("write to string");
                    for param in &m.params {
                        writeln!(
                            out,
                            "    param {} {}: {}",
                            param.id,
                            param.name,
                            param.ty.user_facing()
                        )
                        .expect("write to string");
                    }
                    dump_block(defs, &mut out, &m.body, 4);
                }
                for h in &actor.lifecycle_hooks {
                    writeln!(
                        out,
                        "  on({:?}) {} params={} -> {} body_scope={}",
                        h.kind,
                        h.name,
                        h.params.len(),
                        h.return_ty.user_facing(),
                        h.body.scope
                    )
                    .expect("write to string");
                    for param in &h.params {
                        writeln!(
                            out,
                            "    param {} {}: {}",
                            param.id,
                            param.name,
                            param.ty.user_facing()
                        )
                        .expect("write to string");
                    }
                    dump_block(defs, &mut out, &h.body, 4);
                }
            }
            HirItem::Supervisor(sup) => {
                writeln!(out, "supervisor {} {}", sup.id, sup.name).expect("write to string");
            }
            HirItem::Impl(block) => {
                let trait_label = if block.is_inherent {
                    "<inherent>"
                } else {
                    block.trait_name.as_deref().unwrap_or("<unresolved trait>")
                };
                writeln!(
                    out,
                    "impl {} {} for {} [methods: {}]",
                    block.id,
                    trait_label,
                    block.self_type_name,
                    block.method_names.join(", "),
                )
                .expect("write to string");
                for (name, ty) in &block.type_aliases {
                    writeln!(out, "  type {} = {}", name, ty.user_facing())
                        .expect("write to string");
                }
            }
            HirItem::ExternFn(ef) => {
                let params = ef
                    .params
                    .iter()
                    .map(|parameter| {
                        let prefix =
                            if parameter.ownership == hew_types::ParameterOwnership::Consume {
                                "consume "
                            } else {
                                ""
                            };
                        format!("{prefix}{}", parameter.ty.user_facing())
                    })
                    .collect::<Vec<_>>()
                    .join(", ");
                writeln!(
                    out,
                    "extern \"{}\" fn {}({}) -> {}",
                    ef.abi,
                    ef.name,
                    params,
                    ef.return_ty.user_facing(),
                )
                .expect("write to string");
            }
            HirItem::Const(c) => {
                writeln!(out, "const {} {}: {}", c.id, c.name, c.ty.user_facing())
                    .expect("write to string");
                dump_expr(defs, &mut out, &c.value, 2);
            }
        }
    }
    out
}

fn dump_block(defs: &hew_types::DefTable, out: &mut String, block: &HirBlock, indent: usize) {
    let pad = " ".repeat(indent);
    for stmt in &block.statements {
        match &stmt.kind {
            HirStmtKind::Let(binding, value) => {
                writeln!(
                    out,
                    "{pad}let {} {}: {}",
                    binding.id,
                    binding.name,
                    binding.ty.user_facing()
                )
                .expect("write to string");
                if let Some(value) = value {
                    dump_expr(defs, out, value, indent + 2);
                }
            }
            HirStmtKind::Destructure { value, fields } => {
                dump_destructure(defs, out, value, fields, indent);
            }
            HirStmtKind::Assign {
                target,
                value,
                compound,
                ..
            } => {
                if let Some(op) = compound {
                    writeln!(out, "{pad}assign {}=", op.op).expect("write to string");
                } else {
                    writeln!(out, "{pad}assign").expect("write to string");
                }
                dump_expr(defs, out, target, indent + 2);
                dump_expr(defs, out, value, indent + 2);
            }
            HirStmtKind::Expr(expr) => dump_expr(defs, out, expr, indent),
            HirStmtKind::Return {
                value: Some(expr), ..
            } => {
                writeln!(out, "{pad}return").expect("write to string");
                dump_expr(defs, out, expr, indent + 2);
            }
            HirStmtKind::Return { value: None, .. } => {
                writeln!(out, "{pad}return unit").expect("write to string");
            }
            HirStmtKind::Defer { body, .. } => {
                writeln!(out, "{pad}defer").expect("write to string");
                dump_expr(defs, out, body, indent + 2);
            }
        }
    }
    if let Some(tail) = &block.tail {
        writeln!(out, "{pad}tail").expect("write to string");
        dump_expr(defs, out, tail, indent + 2);
    }
}

/// Dump one nested constructor payload predicate (recursive).
fn dump_payload_variant_predicate(
    out: &mut String,
    pvp: &crate::node::HirPayloadVariantPredicate,
    indent: usize,
) {
    let pad = " ".repeat(indent);
    writeln!(
        out,
        "{pad}payload[{}] is {}::{} [variant_idx={}, bindings={}]",
        pvp.field_idx,
        pvp.variant_match.type_name,
        pvp.variant_match.variant_name,
        pvp.variant_idx,
        pvp.bindings.len(),
    )
    .expect("write to string");
    for literal in &pvp.literals {
        writeln!(
            out,
            "{pad}  payload[{}] {:?}: {:?}",
            literal.field_idx, literal.test, literal.ty
        )
        .expect("write to string");
    }
    for child in &pvp.nested {
        dump_payload_variant_predicate(out, child, indent + 2);
    }
}

fn dump_expr(defs: &hew_types::DefTable, out: &mut String, expr: &HirExpr, indent: usize) {
    hew_parser::stack::ensure_sufficient_stack(|| dump_expr_inner(defs, out, expr, indent));
}

#[allow(
    clippy::too_many_lines,
    reason = "single match on HirExprKind variants; each arm renders one variant \
              and splitting would obscure the dump's per-variant locality"
)]
fn dump_expr_inner(defs: &hew_types::DefTable, out: &mut String, expr: &HirExpr, indent: usize) {
    let pad = " ".repeat(indent);
    writeln!(
        out,
        "{pad}expr {} {} {:?}: {}",
        expr.node,
        expr.site,
        expr.intent,
        expr.ty.user_facing()
    )
    .expect("write to string");
    match &expr.kind {
        HirExprKind::Literal(lit) => {
            writeln!(out, "{pad}  literal {lit:?}").expect("write to string");
        }
        HirExprKind::RcIntrinsic {
            op,
            payload_ty,
            receiver,
            value,
            result_ty,
        } => {
            writeln!(
                out,
                "{pad}  rc-intrinsic {op:?} payload={} result={}",
                payload_ty.user_facing(),
                result_ty.user_facing()
            )
            .expect("write to string");
            for operand in receiver.iter().chain(value.iter()) {
                dump_expr(defs, out, operand, indent + 4);
            }
        }
        HirExprKind::RegexLiteralRef {
            literal_id,
            pattern,
            ..
        } => {
            writeln!(out, "{pad}  regex-literal #{literal_id} {pattern:?}")
                .expect("write to string");
        }
        HirExprKind::BindingRef { name, resolved } => {
            writeln!(out, "{pad}  ref {name} -> {resolved:?}").expect("write to string");
        }
        HirExprKind::ContextReader { reader } => {
            writeln!(out, "{pad}  context-reader {reader:?}").expect("write to string");
        }
        HirExprKind::Binary { first, steps } => {
            writeln!(out, "{pad}  binary").expect("write to string");
            dump_expr(defs, out, first, indent + 4);
            for step in steps {
                match &step.result {
                    Some(result) => writeln!(
                        out,
                        "{pad}    {} -> {} {}: {}",
                        step.op,
                        result.node,
                        result.site,
                        result.ty.user_facing()
                    ),
                    None => writeln!(out, "{pad}    {}", step.op),
                }
                .expect("write to string");
                dump_expr(defs, out, &step.right, indent + 4);
            }
        }
        HirExprKind::IdentityCompare { left, right } => {
            writeln!(out, "{pad}  identity-compare").expect("write to string");
            dump_expr(defs, out, left, indent + 4);
            dump_expr(defs, out, right, indent + 4);
        }
        HirExprKind::NumericCast {
            value,
            from_ty,
            to_ty,
        } => {
            writeln!(
                out,
                "{pad}  numeric-cast {} -> {}",
                from_ty.user_facing(),
                to_ty.user_facing()
            )
            .expect("write to string");
            dump_expr(defs, out, value, indent + 4);
        }
        HirExprKind::SaturatingWidthCast {
            value,
            from_ty,
            to_ty,
            ..
        } => {
            writeln!(
                out,
                "{pad}  saturating-width-cast {} -> {}",
                from_ty.user_facing(),
                to_ty.user_facing()
            )
            .expect("write to string");
            dump_expr(defs, out, value, indent + 4);
        }
        HirExprKind::TryWidthCast {
            value,
            from_ty,
            to_ty,
            kind,
            ..
        } => {
            writeln!(
                out,
                "{pad}  try-width-cast {:?} {} -> {}",
                kind,
                from_ty.user_facing(),
                to_ty.user_facing()
            )
            .expect("write to string");
            dump_expr(defs, out, value, indent + 4);
        }
        HirExprKind::Call { callee, args, .. } => {
            writeln!(out, "{pad}  call").expect("write to string");
            dump_expr(defs, out, callee, indent + 4);
            for arg in args {
                dump_expr(defs, out, arg, indent + 4);
            }
        }
        HirExprKind::ChildrenOperation {
            operation,
            receiver,
        } => {
            writeln!(out, "{pad}  children {operation:?}").expect("write to string");
            dump_expr(defs, out, receiver, indent + 4);
        }
        HirExprKind::StartMember {
            owner, child, args, ..
        } => {
            writeln!(out, "{pad}  start member #{child}").expect("write to string");
            dump_expr(defs, out, owner, indent + 4);
            for (_, arg) in args {
                dump_expr(defs, out, arg, indent + 4);
            }
        }
        HirExprKind::Spawn {
            actor_name, args, ..
        } => {
            writeln!(out, "{pad}  spawn {actor_name}").expect("write to string");
            for (arg_name, value) in args {
                writeln!(out, "{pad}    {arg_name}:").expect("write to string");
                dump_expr(defs, out, value, indent + 6);
            }
        }
        HirExprKind::ActorSelf => {
            writeln!(out, "{pad}  actor-self").expect("write to string");
        }
        HirExprKind::ActorMessage {
            receiver,
            handler,
            args,
            policy,
            ..
        } => {
            writeln!(
                out,
                "{pad}  actor-message {} policy={policy:?}",
                defs.path(*handler)
            )
            .expect("write to string");
            dump_expr(defs, out, receiver, indent + 4);
            for arg in args {
                dump_expr(defs, out, arg, indent + 4);
            }
        }
        HirExprKind::ActorDelivery {
            receiver,
            args,
            operation,
        } => {
            writeln!(out, "{pad}  actor-delivery {operation:?}").expect("write to string");
            dump_expr(defs, out, receiver, indent + 4);
            for arg in args {
                dump_expr(defs, out, arg, indent + 4);
            }
        }
        HirExprKind::ActorAsk {
            receiver,
            handler,
            args,
            reply_ty,
            ..
        } => {
            writeln!(
                out,
                "{pad}  actor-ask {} -> {}",
                defs.path(*handler),
                reply_ty.user_facing()
            )
            .expect("write to string");
            dump_expr(defs, out, receiver, indent + 4);
            for arg in args {
                dump_expr(defs, out, arg, indent + 4);
            }
        }
        HirExprKind::ActorGenStream {
            receiver,
            handler,
            args,
            ..
        } => {
            writeln!(out, "{pad}  actor-gen-stream {}", defs.path(*handler))
                .expect("write to string");
            dump_expr(defs, out, receiver, indent + 4);
            for arg in args {
                dump_expr(defs, out, arg, indent + 4);
            }
        }
        HirExprKind::Block(block) => {
            writeln!(out, "{pad}  block {}", block.scope).expect("write to string");
        }
        HirExprKind::CollectionLiteralBlock(block) => {
            writeln!(out, "{pad}  collection-block {}", block.scope).expect("write to string");
        }
        HirExprKind::If { .. } => {
            writeln!(out, "{pad}  if").expect("write to string");
        }
        HirExprKind::StructInit {
            name, fields, base, ..
        } => {
            writeln!(out, "{pad}  struct-init {name}").expect("write to string");
            for (field_name, value) in fields {
                writeln!(out, "{pad}    .{field_name}").expect("write to string");
                dump_expr(defs, out, value, indent + 6);
            }
            if let Some(base) = base {
                writeln!(out, "{pad}    ..base").expect("write to string");
                dump_expr(defs, out, base, indent + 6);
            }
        }
        HirExprKind::FieldAccess { object, field } => {
            writeln!(out, "{pad}  field-access .{field}").expect("write to string");
            dump_expr(defs, out, object, indent + 4);
        }

        HirExprKind::Scope { body, .. } => {
            writeln!(out, "{pad}  scope scope={}", body.scope).expect("write to string");
            for stmt in &body.statements {
                match &stmt.kind {
                    HirStmtKind::Let(binding, value) => {
                        writeln!(
                            out,
                            "{pad}    let {} {}: {}",
                            binding.id,
                            binding.name,
                            binding.ty.user_facing()
                        )
                        .expect("write to string");
                        if let Some(value) = value {
                            dump_expr(defs, out, value, indent + 6);
                        }
                    }
                    HirStmtKind::Destructure { value, fields } => {
                        dump_destructure(defs, out, value, fields, indent + 4);
                    }
                    HirStmtKind::Assign { target, value, .. } => {
                        writeln!(out, "{pad}    assign").expect("write to string");
                        dump_expr(defs, out, target, indent + 6);
                        dump_expr(defs, out, value, indent + 6);
                    }
                    HirStmtKind::Expr(expr) => dump_expr(defs, out, expr, indent + 4),
                    HirStmtKind::Return {
                        value: Some(expr), ..
                    } => {
                        writeln!(out, "{pad}    return").expect("write to string");
                        dump_expr(defs, out, expr, indent + 6);
                    }
                    HirStmtKind::Return { value: None, .. } => {
                        writeln!(out, "{pad}    return unit").expect("write to string");
                    }
                    HirStmtKind::Defer { body, .. } => {
                        writeln!(out, "{pad}    defer").expect("write to string");
                        dump_expr(defs, out, body, indent + 6);
                    }
                }
            }
        }
        HirExprKind::ForkBlock { body, task_ty, .. } => {
            writeln!(out, "{pad}  fork-block task_ty={}", task_ty.user_facing())
                .expect("write to string");
            for stmt in &body.statements {
                match &stmt.kind {
                    HirStmtKind::Let(binding, value) => {
                        writeln!(
                            out,
                            "{pad}    let {} {}: {}",
                            binding.id,
                            binding.name,
                            binding.ty.user_facing()
                        )
                        .expect("write to string");
                        if let Some(value) = value {
                            dump_expr(defs, out, value, indent + 6);
                        }
                    }
                    HirStmtKind::Destructure { value, fields } => {
                        dump_destructure(defs, out, value, fields, indent + 4);
                    }
                    HirStmtKind::Assign { target, value, .. } => {
                        writeln!(out, "{pad}    assign").expect("write to string");
                        dump_expr(defs, out, target, indent + 6);
                        dump_expr(defs, out, value, indent + 6);
                    }
                    HirStmtKind::Expr(expr) => dump_expr(defs, out, expr, indent + 4),
                    HirStmtKind::Return {
                        value: Some(expr), ..
                    } => {
                        writeln!(out, "{pad}    return").expect("write to string");
                        dump_expr(defs, out, expr, indent + 6);
                    }
                    HirStmtKind::Return { value: None, .. } => {
                        writeln!(out, "{pad}    return unit").expect("write to string");
                    }
                    HirStmtKind::Defer { body, .. } => {
                        writeln!(out, "{pad}    defer").expect("write to string");
                        dump_expr(defs, out, body, indent + 6);
                    }
                }
            }
        }
        HirExprKind::ScopeRecovery {
            scope,
            error,
            handler,
        } => {
            writeln!(
                out,
                "{pad}  scope-recovery {} {}: {}",
                error.id,
                error.name,
                error.ty.user_facing()
            )
            .expect("write to string");
            dump_expr(defs, out, scope, indent + 4);
            dump_expr(defs, out, handler, indent + 4);
        }
        HirExprKind::With { bindings, body, .. } => {
            writeln!(out, "{pad}  with").expect("write to string");
            for (key, value) in bindings {
                writeln!(out, "{pad}    key {key:?}").expect("write to string");
                dump_expr(defs, out, value, indent + 4);
            }
            dump_block(defs, out, body, indent + 4);
        }
        HirExprKind::ScopeDeadline { duration, body, .. } => {
            writeln!(out, "{pad}  scope-deadline").expect("write to string");
            dump_expr(defs, out, duration, indent + 4);
            for stmt in &body.statements {
                match &stmt.kind {
                    HirStmtKind::Let(binding, value) => {
                        writeln!(
                            out,
                            "{pad}    let {} {}: {}",
                            binding.id,
                            binding.name,
                            binding.ty.user_facing()
                        )
                        .expect("write to string");
                        if let Some(value) = value {
                            dump_expr(defs, out, value, indent + 6);
                        }
                    }
                    HirStmtKind::Destructure { value, fields } => {
                        dump_destructure(defs, out, value, fields, indent + 4);
                    }
                    HirStmtKind::Assign { target, value, .. } => {
                        writeln!(out, "{pad}    assign").expect("write to string");
                        dump_expr(defs, out, target, indent + 6);
                        dump_expr(defs, out, value, indent + 6);
                    }
                    HirStmtKind::Expr(expr) => dump_expr(defs, out, expr, indent + 4),
                    HirStmtKind::Return {
                        value: Some(expr), ..
                    } => {
                        writeln!(out, "{pad}    return").expect("write to string");
                        dump_expr(defs, out, expr, indent + 6);
                    }
                    HirStmtKind::Return { value: None, .. } => {
                        writeln!(out, "{pad}    return unit").expect("write to string");
                    }
                    HirStmtKind::Defer { body, .. } => {
                        writeln!(out, "{pad}    defer").expect("write to string");
                        dump_expr(defs, out, body, indent + 6);
                    }
                }
            }
        }
        HirExprKind::AwaitTask { operand, output_ty } => {
            writeln!(out, "{pad}  await-task -> {}", output_ty.user_facing())
                .expect("write to string");
            dump_expr(defs, out, operand, indent + 2);
        }
        HirExprKind::Select(select) => {
            writeln!(out, "{pad}  select arms={}", select.arms.len()).expect("write to string");
            for arm in &select.arms {
                let kind_label = match &arm.kind {
                    crate::node::HirSelectArmKind::StreamNext { .. } => "stream-next",
                    crate::node::HirSelectArmKind::ConnectionReceive { .. } => "connection-receive",
                    crate::node::HirSelectArmKind::Call { call } => {
                        if matches!(&call.kind, HirExprKind::ActorAsk { .. }) {
                            "actor-ask"
                        } else {
                            "call"
                        }
                    }
                    crate::node::HirSelectArmKind::TaskAwait { .. } => "task-await",
                    crate::node::HirSelectArmKind::AfterTimer { .. } => "after-timer",
                };
                let binding_label = arm.binding_name.as_deref().unwrap_or("_");
                writeln!(out, "{pad}    arm {kind_label} bind={binding_label}")
                    .expect("write to string");
            }
        }
        HirExprKind::Closure {
            params,
            ret_ty,
            body,
            captures,
            escape_kind,
        } => {
            writeln!(
                out,
                "{pad}  closure params={} ret_ty={} captures={} escape={escape_kind:?}",
                params.len(),
                ret_ty.user_facing(),
                captures.len()
            )
            .expect("write to string");
            for capture in captures {
                writeln!(
                    out,
                    "{pad}    capture {} ({}) ty={} acquisition={:?} access={:?} consumption={:?} send={} sync={}",
                    capture.name,
                    capture.binding,
                    capture.ty.user_facing(),
                    capture.acquisition,
                    capture.access,
                    capture.consumption,
                    capture.is_send,
                    capture.is_sync
                )
                .expect("write to string");
            }
            dump_expr(defs, out, body, indent + 4);
        }
        HirExprKind::GenBlock {
            body,
            yield_ty,
            return_ty,
            captures,
        } => {
            writeln!(
                out,
                "{pad}  gen-block yield_ty={} return_ty={}",
                yield_ty.user_facing(),
                return_ty.user_facing()
            )
            .expect("write to string");
            for capture in captures {
                writeln!(
                    out,
                    "{pad}    capture {} ({}) ty={} acquisition={:?} access={:?} consumption={:?} send={} sync={}",
                    capture.name,
                    capture.binding,
                    capture.ty.user_facing(),
                    capture.acquisition,
                    capture.access,
                    capture.consumption,
                    capture.is_send,
                    capture.is_sync
                )
                .expect("write to string");
            }
            dump_block(defs, out, body, indent + 4);
        }
        HirExprKind::Yield { value, yield_ty } => {
            writeln!(out, "{pad}  yield yield_ty={}", yield_ty.user_facing())
                .expect("write to string");
            if let Some(value) = value {
                dump_expr(defs, out, value, indent + 4);
            }
        }
        HirExprKind::TupleIndex { tuple, index } => {
            writeln!(out, "{pad}  tuple-index .{index}").expect("write to string");
            dump_expr(defs, out, tuple, indent + 4);
        }
        HirExprKind::Index { container, index }
        | HirExprKind::BorrowedIndex { container, index } => {
            writeln!(out, "{pad}  vec-index").expect("write to string");
            dump_expr(defs, out, container, indent + 4);
            dump_expr(defs, out, index, indent + 4);
        }
        HirExprKind::Slice {
            container,
            start,
            end,
        } => {
            writeln!(out, "{pad}  vec-slice").expect("write to string");
            dump_expr(defs, out, container, indent + 4);
            if let Some(s) = start {
                dump_expr(defs, out, s, indent + 4);
            } else {
                writeln!(out, "{pad}    start (open)").expect("write to string");
            }
            if let Some(e) = end {
                dump_expr(defs, out, e, indent + 4);
            } else {
                writeln!(out, "{pad}    end (open)").expect("write to string");
            }
        }
        HirExprKind::CoerceToDynTrait {
            value,
            concrete_type,
        } => {
            writeln!(
                out,
                "{pad}  coerce-to-dyn {} <- {}",
                expr.ty.user_facing(),
                concrete_type.user_facing(),
            )
            .expect("write to string");
            dump_expr(defs, out, value, indent + 4);
        }
        HirExprKind::CallDynMethod {
            receiver,
            trait_name,
            method_name,
            slot,
            args,
            ret_ty,
            signature: _,
            ..
        } => {
            writeln!(
                out,
                "{pad}  call-dyn {trait_name}::{method_name} slot={slot} -> {}",
                ret_ty.user_facing()
            )
            .expect("write to string");
            dump_expr(defs, out, receiver, indent + 4);
            for arg in args {
                dump_expr(defs, out, arg, indent + 4);
            }
        }
        HirExprKind::CallTraitMethodStatic {
            receiver,
            target,
            receiver_type_param,
            args,
            ret_ty,
            ..
        } => {
            let target_label = match target {
                hew_types::CallTarget::StaticTraitMethod { method, .. } => {
                    defs.path(*method).to_string()
                }
                other => format!("invalid-static-target:{other:?}"),
            };
            writeln!(
                out,
                "{pad}  call-static-trait {target_label} \
                 [receiver_param={receiver_type_param}] -> {}",
                ret_ty.user_facing()
            )
            .expect("write to string");
            match receiver {
                crate::StaticTraitSelf::Receiver(receiver) => {
                    dump_expr(defs, out, receiver, indent + 4);
                }
                crate::StaticTraitSelf::Type(self_ty) => {
                    writeln!(out, "{pad}    self-type {}", self_ty.user_facing())
                        .expect("write to string");
                }
            }
            for arg in args {
                dump_expr(defs, out, arg, indent + 4);
            }
        }
        HirExprKind::VarSelfMethodCall {
            receiver,
            call_target,
            target,
            args,
            ret_ty,
            receiver_ty,
            ..
        } => {
            let target_label = match target {
                crate::node::HirVarSelfMethodTarget::Direct => match call_target {
                    hew_types::CallTarget::ImplMethod(declaration) => {
                        defs.path(*declaration).to_string()
                    }
                    other => format!("invalid-direct-target:{other:?}"),
                },
                crate::node::HirVarSelfMethodTarget::StaticTrait {
                    receiver_type_param,
                    ..
                } => match call_target {
                    hew_types::CallTarget::StaticTraitMethod { method, .. } => format!(
                        "{} [receiver_param={receiver_type_param}]",
                        defs.path(*method)
                    ),
                    other => format!("invalid-static-target:{other:?}"),
                },
            };
            writeln!(
                out,
                "{pad}  var-self-call {target_label} -> {} writeback {}",
                ret_ty.user_facing(),
                receiver_ty.user_facing()
            )
            .expect("write to string");
            dump_expr(defs, out, receiver, indent + 4);
            for arg in args {
                dump_expr(defs, out, arg, indent + 4);
            }
        }
        HirExprKind::ResolvedImplCall {
            receiver,
            impl_id,
            method_name,
            target_symbol,
            target_family,
            type_args,
            args,
            ret_ty,
            ..
        } => {
            writeln!(
                out,
                "{pad}  resolved-impl-call impl_id={} {method_name} -> {target_symbol} (family={target_family:?}) [type_args={}] -> {}",
                impl_id.0,
                type_args
                    .iter()
                    .map(|pat| format!("{pat}"))
                    .collect::<Vec<_>>()
                    .join(", "),
                ret_ty.user_facing()
            )
            .expect("write to string");
            dump_expr(defs, out, receiver, indent + 4);
            for arg in args {
                dump_expr(defs, out, arg, indent + 4);
            }
        }
        HirExprKind::GeneratorNext { receiver, yield_ty } => {
            writeln!(out, "{pad}  generator-next yield_ty={yield_ty:?}").expect("write to string");
            dump_expr(defs, out, receiver, indent + 4);
        }
        HirExprKind::SettleCursor { cursor } => {
            writeln!(out, "{pad}  settle-cursor").expect("write to string");
            dump_expr(defs, out, cursor, indent + 4);
        }
        HirExprKind::WireCodec {
            codec,
            operand,
            value_ty,
        } => {
            writeln!(out, "{pad}  wire-codec {codec:?} value_ty={value_ty:?}")
                .expect("write to string");
            dump_expr(defs, out, operand, indent + 4);
        }
        HirExprKind::RecordCloneCall {
            src,
            clone_fn_sym,
            record_name,
        } => {
            writeln!(out, "{pad}  record-clone {record_name} fn={clone_fn_sym}")
                .expect("write to string");
            dump_expr(defs, out, src, indent + 4);
        }
        HirExprKind::CallableSpecialize { source, type_args } => {
            writeln!(out, "{pad}  callable-specialize {type_args:?}").expect("write to string");
            dump_expr(defs, out, source, indent + 4);
        }
        HirExprKind::SubsumedValue { source } => {
            writeln!(out, "{pad}  subsumed-value").expect("write to string");
            dump_expr(defs, out, source, indent + 4);
        }
        HirExprKind::Interpolation { segments } => {
            writeln!(out, "{pad}  interpolation").expect("write to string");
            for segment in segments {
                match segment {
                    crate::HirInterpolationSegment::Literal(text) => {
                        writeln!(out, "{pad}    literal {text:?}").expect("write to string");
                    }
                    crate::HirInterpolationSegment::Append { family, value } => {
                        writeln!(out, "{pad}    append {family:?}").expect("write to string");
                        dump_expr(defs, out, value, indent + 6);
                    }
                }
            }
        }
        HirExprKind::MachineVariantCtor {
            machine_name,
            state_idx,
            payload,
        } => {
            writeln!(
                out,
                "{pad}  machine-variant-ctor {machine_name}[{state_idx}]"
            )
            .expect("write to string");
            if let Some(fields) = payload {
                for (name, val) in fields {
                    writeln!(out, "{pad}    field {name}:").expect("write to string");
                    dump_expr(defs, out, val, indent + 6);
                }
            }
        }
        HirExprKind::While {
            label,
            condition,
            body,
        } => {
            writeln!(out, "{pad}  while label={label:?}").expect("write to string");
            dump_expr(defs, out, condition, indent + 4);
            dump_block(defs, out, body, indent + 4);
        }
        HirExprKind::RangeValue {
            start,
            end,
            inclusive,
        } => {
            writeln!(out, "{pad}  range inclusive={inclusive}").expect("write to string");
            dump_expr(defs, out, start, indent + 4);
            dump_expr(defs, out, end, indent + 4);
        }
        HirExprKind::RangeAdapt { range, adapter } => {
            writeln!(out, "{pad}  range-adapter").expect("write to string");
            dump_expr(defs, out, range, indent + 4);
            if let crate::HirRangeAdapter::Step(step) = adapter {
                dump_expr(defs, out, step, indent + 4);
            }
        }
        HirExprKind::ForRange {
            label,
            binding,
            range,
            body,
            walks,
        } => {
            writeln!(out, "{pad}  for-range {} label={label:?}", binding.name)
                .expect("write to string");
            dump_expr(defs, out, range, indent + 4);
            if let Some(walks) = walks {
                writeln!(out, "{pad}    walks").expect("write to string");
                dump_expr(defs, out, walks, indent + 6);
            }
            dump_block(defs, out, body, indent + 4);
        }
        HirExprKind::Match { scrutinee, arms } => {
            writeln!(out, "{pad}  match ({} arms)", arms.len()).expect("write to string");
            dump_expr(defs, out, scrutinee, indent + 4);
            for arm in arms {
                let label = match &arm.predicate {
                    crate::node::HirMatchArmPredicate::Wildcard => "_".to_string(),
                    crate::node::HirMatchArmPredicate::Binding { name, .. } => {
                        format!("binding {name}")
                    }
                    crate::node::HirMatchArmPredicate::EnumVariant { variant_match, .. } => {
                        format!(
                            "{}::{}",
                            variant_match.type_name, variant_match.variant_name
                        )
                    }
                    crate::node::HirMatchArmPredicate::Literal { lit, ty } => {
                        format!("literal {lit:?}: {ty:?}")
                    }
                    crate::node::HirMatchArmPredicate::Range {
                        start,
                        end,
                        inclusive,
                        ty,
                    } => {
                        let operator = if *inclusive { "..=" } else { ".." };
                        format!("range {start:?}{operator}{end:?}: {ty:?}")
                    }
                    crate::node::HirMatchArmPredicate::RecordProject { ty } => {
                        format!("record-project {ty:?}")
                    }
                    crate::node::HirMatchArmPredicate::TupleProject { arity } => {
                        format!("tuple-project arity={arity}")
                    }
                    crate::node::HirMatchArmPredicate::Regex { pattern, .. } => {
                        format!("re{pattern:?}")
                    }
                };
                writeln!(
                    out,
                    "{pad}    arm {label} scope={:?}",
                    arm.scope.map(|scope| scope.0)
                )
                .expect("write to string");
                for pred in &arm.payload_predicates {
                    writeln!(
                        out,
                        "{pad}      payload[{}] {:?}",
                        pred.field_idx, pred.test
                    )
                    .expect("write to string");
                }
                for pvp in &arm.payload_variant_predicates {
                    dump_payload_variant_predicate(out, pvp, indent + 6);
                }
                for statement in &arm.pattern_bindings {
                    if let HirStmtKind::Destructure { value, fields } = &statement.kind {
                        writeln!(out, "{pad}      pattern-destructure {fields:?}")
                            .expect("write to string");
                        dump_expr(defs, out, value, indent + 6);
                    }
                }
                if let Some(guard) = &arm.guard {
                    dump_expr(defs, out, guard, indent + 6);
                }
                dump_expr(defs, out, &arm.body, indent + 6);
            }
        }
        HirExprKind::Unsupported(reason) => {
            writeln!(out, "{pad}  unsupported {reason}").expect("write to string");
        }
        HirExprKind::Unary { op, operand, .. } => {
            writeln!(out, "{pad}  unary {op:?}").expect("write to string");
            dump_expr(defs, out, operand, indent + 4);
        }
        HirExprKind::ArrayLiteral { elements } => {
            writeln!(
                out,
                "{pad}  fixed array literal ({} elements)",
                elements.len()
            )
            .expect("write to string");
            for element in elements {
                dump_expr(defs, out, element, indent + 4);
            }
        }
        HirExprKind::ArrayRepeat { value } => {
            writeln!(out, "{pad}  fixed array repeat").expect("write to string");
            dump_expr(defs, out, value, indent + 4);
        }
        HirExprKind::TupleLiteral { elements } => {
            writeln!(out, "{pad}  tuple literal ({} elements)", elements.len())
                .expect("write to string");
            for elem in elements {
                dump_expr(defs, out, elem, indent + 4);
            }
        }
        HirExprKind::Break { label } => {
            writeln!(out, "{pad}  break label={label:?}").expect("write to string");
        }
        HirExprKind::Return { value, .. } => {
            writeln!(out, "{pad}  return").expect("write to string");
            if let Some(value) = value {
                dump_expr(defs, out, value, indent + 4);
            }
        }
        HirExprKind::Continue { label } => {
            writeln!(out, "{pad}  continue label={label:?}").expect("write to string");
        }
        HirExprKind::Loop { label, body } => {
            writeln!(out, "{pad}  loop label={label:?}").expect("write to string");
            dump_block(defs, out, body, indent + 4);
        }
    }
}
