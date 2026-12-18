//! A fresh snapshot must survive the write on a path back to the loop.
//! Keep alternatives separate across branches so a write in one arm and a
//! read in another never make a spurious pair.

use super::{walk_body, walk_expr, LintCtx, LintId, LintLevel, LintLevels, NodeVisitor, SpanKey};
use crate::check::{scope::Resolution, MethodCallRewrite};
use crate::env::TypeBindingId as Local;
use crate::runtime_call::{MapValueOp, SetValueOp, VecValueOp};
use crate::{BuiltinType, RuntimeCallFamily as Family, Ty, TypeError};
use hew_parser::ast::{
    BinaryOp, Block, CallArg, Expr, Ident, Literal, Pattern, Span, Spanned, Stmt,
};
use hew_parser::diagnostic::{Applicability, DiagnosticFix};

pub(super) fn check(ctx: &LintCtx, levels: &LintLevels, body: &Block, out: &mut Vec<TypeError>) {
    if levels.level(LintId::RepeatedDetach) != LintLevel::Allow {
        walk_body(body, &mut Loops { ctx, levels, out });
    }
}

struct Loops<'a> {
    ctx: &'a LintCtx<'a>,
    levels: &'a LintLevels,
    out: &'a mut Vec<TypeError>,
}

impl NodeVisitor for Loops<'_> {
    fn visit_stmt(&mut self, stmt: &Stmt, _: &Span) {
        let (body, label) = match stmt {
            Stmt::For {
                iterable,
                body,
                label,
                ..
            } if range_len(&iterable.0).is_none_or(|n| n > 1) => (body, label),
            Stmt::While { condition, .. }
                if matches!(condition.0, Expr::Literal(Literal::Bool(false))) =>
            {
                return
            }
            Stmt::While { body, label, .. }
            | Stmt::WhileLet { body, label, .. }
            | Stmt::Loop { body, label } => (body, label),
            _ => return,
        };
        let mut flow = Flow {
            ctx: self.ctx,
            loops: vec![LoopEdges::new(*label)],
        };
        let end = flow.block(body, Vec::new());
        let Some(paths) = join(end, flow.loops[0].continues.take()) else {
            return;
        };
        let mut emitted = std::collections::HashSet::new();
        for hit in paths {
            if !hit.observed || !emitted.insert(hit.start.clone()) {
                continue;
            }
            let (message, help) = if hit.key.is_some() {
                ("changing a copy and inserting it back detaches the map value on every iteration",
                 "write through the indexed map entry when the old value is not needed")
            } else {
                ("keeping the old value across this write forces a detach on every iteration",
                 "save only the information needed from the old value before writing, or keep the snapshot if both versions are required")
            };
            self.ctx.emit(
                self.levels,
                LintId::RepeatedDetach,
                &hit.start,
                message.into(),
                help.into(),
                hit.fix,
                self.out,
            );
        }
    }
}

fn range_len(expr: &Expr) -> Option<i128> {
    if let Some((left, op, right)) = expr.as_binary_pair() {
        if let (
            Expr::Literal(Literal::Integer { value: lo, .. }),
            Expr::Literal(Literal::Integer { value: hi, .. }),
        ) = (&left.0, &right.0)
        {
            return match op {
                BinaryOp::Range => Some(hi.saturating_sub(*lo).max(0)),
                BinaryOp::RangeInclusive => Some(hi.saturating_add(1).saturating_sub(*lo).max(0)),
                _ => None,
            };
        }
    }
    None
}

#[derive(Clone, PartialEq)]
enum Key {
    Binding(Local),
    Literal(Literal),
}

#[derive(Clone, PartialEq)]
struct Snapshot {
    start: Span,
    root: Local,
    copy: Local,
    key: Option<Key>,
    written: Option<Local>,
    observed: bool,
    fix: Option<DiagnosticFix>,
}

struct Flow<'a> {
    ctx: &'a LintCtx<'a>,
    loops: Vec<LoopEdges>,
}

// None means there is no path to the next statement. An empty set of
// snapshots is a reachable path on which a new snapshot can be created.
type State = Option<Vec<Snapshot>>;

struct LoopEdges {
    label: Option<Ident>,
    breaks: State,
    continues: State,
}

impl LoopEdges {
    fn new(label: Option<Ident>) -> Self {
        Self {
            label,
            breaks: None,
            continues: None,
        }
    }
}

fn join(left: State, right: State) -> State {
    match (left, right) {
        (Some(mut a), Some(b)) => {
            for path in b {
                if !a.contains(&path) {
                    a.push(path);
                }
            }
            Some(a)
        }
        (a, b) => a.or(b),
    }
}

impl Flow<'_> {
    fn local(&self, span: &Span) -> Option<Local> {
        let site = SpanKey::in_module(span, self.ctx.module_idx);
        match self.ctx.checker.scopes.resolutions().get(&site) {
            Some(Resolution::Local(id)) => Some(*id),
            _ => None,
        }
    }

    fn root(&self, mut expr: &Spanned<Expr>) -> Option<Local> {
        while let Expr::Index { object, .. } | Expr::FieldAccess { object, .. } = &expr.0 {
            expr = object;
        }
        self.local(&expr.1)
    }

    fn key(&self, expr: &Spanned<Expr>) -> Option<Key> {
        match &expr.0 {
            Expr::Ident(_) => self.local(&expr.1).map(Key::Binding),
            Expr::Literal(literal) => Some(Key::Literal(literal.clone())),
            _ => None,
        }
    }

    fn family(&self, span: &Span) -> Option<Family> {
        let site = SpanKey::in_module(span, self.ctx.module_idx);
        if let Some(call) = self.ctx.checker.resolved_calls.get(&site) {
            return call.method_target.family.runtime_family();
        }
        match self.ctx.checker.method_call_rewrites.get(&site)? {
            MethodCallRewrite::RewriteToFunction {
                descriptor: Some(d),
                ..
            } => Some(d.family()),
            _ => None,
        }
    }

    fn snapshot(&self, stmt: &Stmt, span: &Span) -> Option<Snapshot> {
        let (copy, value) = match stmt {
            Stmt::Let {
                pattern: (Pattern::Identifier(_), name),
                value: Some(value),
                ..
            }
            | Stmt::Var {
                name_span: name,
                value: Some(value),
                ..
            } => (self.local(name)?, value),
            _ => return None,
        };
        if !matches!(value.0, Expr::Ident(_) | Expr::Index { .. }) {
            return None;
        }
        let ty = self.ctx.resolved_type_at(&value.1)?;
        if !matches!(ty, Ty::String | Ty::Bytes)
            && !matches!(
                ty.named_builtin(),
                Some(BuiltinType::Vec | BuiltinType::HashMap | BuiltinType::HashSet)
            )
        {
            return None;
        }
        let (root, key) = match &value.0 {
            Expr::Ident(_) => (self.local(&value.1)?, None),
            Expr::Index { object, index }
                if matches!(object.0, Expr::Ident(_))
                    && self.ctx.resolved_type_at(&object.1)?.named_builtin()
                        == Some(BuiltinType::HashMap) =>
            {
                (self.local(&object.1)?, Some(self.key(index)?))
            }
            _ => return None,
        };
        Some(Snapshot {
            start: span.clone(),
            copy,
            root,
            key,
            written: None,
            observed: false,
            fix: None,
        })
    }

    /// Replacing the binding usually kills the alias. An append or a call
    /// forwarding that binding into the replacement can write its backing.
    fn updates(&self, id: Local, value: &Spanned<Expr>) -> bool {
        let passed = |arg: &CallArg| self.local(&arg.expr().1) == Some(id);
        match &value.0 {
            Expr::Call { args, .. } => args.iter().any(passed),
            Expr::MethodCall { receiver, args, .. } => {
                self.local(&receiver.1) == Some(id) || args.iter().any(passed)
            }
            Expr::Binary { first, steps } => {
                self.ctx.resolved_type_at(&value.1) == Some(Ty::String)
                    && self.local(&first.1) == Some(id)
                    && steps.first().is_some_and(|step| step.op == BinaryOp::Add)
            }
            _ => false,
        }
    }

    fn block(&mut self, block: &Block, state: Vec<Snapshot>) -> State {
        hew_parser::stack::ensure_sufficient_stack(|| self.block_inner(block, state))
    }

    /// The inner loop can alter an outer snapshot even when its own body
    /// never repeats. Only exits that reach the outer loop carry that state.
    fn nested(&mut self, stmt: &Stmt, mut state: Vec<Snapshot>) -> State {
        let (body, label, may_skip, may_finish) = match stmt {
            Stmt::For {
                body,
                label,
                iterable,
                ..
            } => {
                self.read(iterable, &mut state);
                let len = range_len(&iterable.0);
                if len == Some(0) {
                    return Some(state);
                }
                (body, label, len.is_none(), true)
            }
            Stmt::While {
                body,
                label,
                condition,
                ..
            } => {
                self.read(condition, &mut state);
                if matches!(condition.0, Expr::Literal(Literal::Bool(false))) {
                    return Some(state);
                }
                let conditional = !matches!(condition.0, Expr::Literal(Literal::Bool(true)));
                (body, label, conditional, conditional)
            }
            Stmt::WhileLet {
                body,
                label,
                conditions,
            } => {
                for item in conditions {
                    self.read(item.expr(), &mut state);
                }
                (body, label, true, true)
            }
            Stmt::Loop { body, label } => (body, label, false, false),
            _ => unreachable!("nested loop statement"),
        };
        let skipped = may_skip.then(|| state.clone());
        self.loops.push(LoopEdges::new(*label));
        let end = self.block(body, state);
        let edges = self.loops.pop().expect("nested loop");
        let mut exits = edges.breaks;
        if may_finish {
            exits = join(exits, join(end, edges.continues));
        }
        join(skipped, exits)
    }

    fn block_inner(&mut self, block: &Block, mut state: Vec<Snapshot>) -> State {
        for (i, (stmt, span)) in block.stmts.iter().enumerate() {
            match stmt {
                Stmt::Return(_) => return None,
                Stmt::Break { label } | Stmt::Continue { label } => {
                    if let Some(target) = self
                        .loops
                        .iter_mut()
                        .rev()
                        .find(|l| label.is_none() || *label == l.label)
                    {
                        let exit = if matches!(stmt, Stmt::Break { .. }) {
                            &mut target.breaks
                        } else {
                            &mut target.continues
                        };
                        *exit = join(exit.take(), Some(state));
                    }
                    return None;
                }
                Stmt::For { .. }
                | Stmt::While { .. }
                | Stmt::WhileLet { .. }
                | Stmt::Loop { .. } => {
                    state = self.nested(stmt, state)?;
                }
                Stmt::If {
                    condition,
                    then_block,
                    else_block,
                } => {
                    self.read(condition, &mut state);
                    let yes = self.block(then_block, state.clone());
                    let no = match else_block.as_ref().and_then(|other| other.block.as_ref()) {
                        Some(body) => self.block(body, state),
                        None => Some(state),
                    };
                    state = join(yes, no)?;
                }
                Stmt::Match { scrutinee, arms } => {
                    state = self.branches(scrutinee, arms, state)?;
                }
                Stmt::Let { value, .. } | Stmt::Var { value, .. } => {
                    if let Some(value) = value {
                        state = self.expression(value, state, None)?;
                    }
                    // The visitor analyses snapshots born in nested loops
                    // separately against their own backedges.
                    if self.loops.len() == 1 {
                        if let Some(snapshot) = self.snapshot(stmt, span) {
                            state.push(snapshot);
                        }
                    }
                }
                Stmt::Assign { target, op, value } => {
                    state = self.expression(value, state, None)?;
                    if let Expr::Index { object, index } = &target.0 {
                        if op.is_none() {
                            self.reinsert(
                                Some((block, i)),
                                self.local(&object.1),
                                index,
                                value,
                                &mut state,
                            );
                        }
                        Self::write(self.root(object), &mut state);
                    } else if let Some(id) = self.local(&target.1) {
                        let update = op.is_some() || self.updates(id, value);
                        if update {
                            Self::write(Some(id), &mut state);
                        }
                        state.retain(|s| {
                            s.observed
                                || (s.key != Some(Key::Binding(id))
                                    && (update || (s.copy != id && s.root != id)))
                        });
                    }
                }
                Stmt::Expression(expr) => {
                    state = self.expression(expr, state, Some((block, i)))?;
                }
                _ => {}
            }
        }
        if let Some(tail) = &block.trailing_expr {
            return self.expression(tail, state, None);
        }
        Some(state)
    }

    fn branches(
        &mut self,
        scrutinee: &Spanned<Expr>,
        arms: &[hew_parser::ast::MatchArm],
        mut state: Vec<Snapshot>,
    ) -> State {
        self.read(scrutinee, &mut state);
        let mut merged = None;
        for arm in arms {
            let mut path = state.clone();
            if let Some(guard) = &arm.guard {
                self.read(guard, &mut path);
            }
            merged = join(merged, self.expression(&arm.body, path, None));
        }
        merged
    }

    fn expression(
        &mut self,
        expr: &Spanned<Expr>,
        mut state: Vec<Snapshot>,
        site: Option<(&Block, usize)>,
    ) -> State {
        match &expr.0 {
            Expr::Block(body) => return self.block(body, state),
            Expr::If {
                condition,
                then_block,
                else_block,
            } => {
                self.read(condition, &mut state);
                let yes = self.expression(then_block, state.clone(), None);
                let no = match else_block {
                    Some(other) => self.expression(other, state, None),
                    None => Some(state),
                };
                return join(yes, no);
            }
            Expr::Match { scrutinee, arms } => return self.branches(scrutinee, arms, state),
            _ => {}
        }
        if self.ctx.resolved_type_at(&expr.1) == Some(Ty::Never) {
            return None;
        }
        self.read(expr, &mut state);
        if let Expr::MethodCall { receiver, args, .. } = &expr.0 {
            let family = self.family(&expr.1);
            let target = self.local(&receiver.1);
            match (family, args.as_slice()) {
                (
                    Some(Family::Map(MapValueOp::Insert)),
                    [CallArg::Positional(key), CallArg::Positional(value)],
                ) => {
                    self.reinsert(site, target, key, value, &mut state);
                }
                (Some(Family::Map(MapValueOp::Remove)), [arg]) => {
                    if let Some(key) = self.key(arg.expr()) {
                        state.retain(|s| {
                            s.observed || Some(s.root) != target || s.key.as_ref() != Some(&key)
                        });
                    }
                }
                _ => {}
            }
            // Clearing a shared collection drops its interest in the old
            // backing and starts empty. No elements are detached.
            if matches!(
                family,
                Some(
                    Family::Vector(VecValueOp::Clear)
                        | Family::Map(MapValueOp::Clear)
                        | Family::Set(SetValueOp::Clear)
                )
            ) {
                state.retain(|s| s.observed || (Some(s.copy) != target && Some(s.root) != target));
            } else if family
                .and_then(Family::semantic_contract)
                .is_some_and(|contract| {
                    matches!(
                        contract.result,
                        crate::RuntimeResultEffect::UpdatedReceiver(_)
                            | crate::RuntimeResultEffect::UpdatedReceiverAndValue(_)
                    )
                })
            {
                Self::write(self.root(receiver), &mut state);
            }
        }
        Some(state)
    }

    fn read(&self, expr: &Spanned<Expr>, state: &mut [Snapshot]) {
        if state.iter().any(|s| s.written.is_some() && s.key.is_none()) {
            walk_expr(&expr.0, &expr.1, &mut Reads { flow: self, state });
        }
    }

    fn write(target: Option<Local>, state: &mut [Snapshot]) {
        let Some(id) = target else { return };
        for s in state {
            if s.written.is_none() && (id == s.copy || (s.key.is_none() && id == s.root)) {
                s.written = Some(id);
            }
        }
    }

    fn reinsert(
        &self,
        site: Option<(&Block, usize)>,
        target: Option<Local>,
        key: &Spanned<Expr>,
        value: &Spanned<Expr>,
        state: &mut Vec<Snapshot>,
    ) {
        let Some(key) = self.key(key) else { return };
        state.retain_mut(|s| {
            if s.observed || Some(s.root) != target || s.key.as_ref() != Some(&key) {
                return true;
            }
            if s.written != Some(s.copy) || self.local(&value.1) != Some(s.copy) {
                return false;
            }
            s.observed = true;
            s.fix = site.and_then(|(block, i)| self.edit(block, i, s));
            true
        });
    }

    fn edit(&self, block: &Block, i: usize, s: &Snapshot) -> Option<DiagnosticFix> {
        let [(
            Stmt::Var {
                value: Some((Expr::Index { index, .. }, access)),
                ty: None,
                ..
            },
            first,
        ), (Stmt::Expression((Expr::MethodCall { receiver, args, .. }, call)), _), (_, last)] =
            block.stmts.get(i.checked_sub(2)?..=i)?
        else {
            return None;
        };
        let [CallArg::Positional(arg)] = args.as_slice() else {
            return None;
        };
        // Only built-in scalar keys have a probe with no user-defined
        // hash/equality calls. Reading a scalar argument cannot fault or
        // mutate the map before a missing key is diagnosed.
        let key_ty = self.ctx.resolved_type_at(&index.1)?;
        if *first != s.start
            || self.local(&receiver.1)? != s.copy
            || self.family(call)? != Family::Vector(VecValueOp::Push)
            || !matches!(arg.0, Expr::Ident(_) | Expr::Literal(_))
            || !self.ctx.resolved_type_at(&arg.1)?.is_primitive()
            || !(key_ty.is_primitive() || key_ty == Ty::String)
            || self
                .ctx
                .checker
                .scopes
                .resolutions()
                .iter()
                .any(|(site, resolution)| {
                    site.module_idx == self.ctx.module_idx
                        && site.start >= last.end
                        && *resolution == Resolution::Local(s.copy)
                })
        {
            return None;
        }
        let source = self.ctx.source?;
        // Expression statements end at the closing parenthesis. Require
        // the written terminator so a tail expression cannot become a write.
        if source.as_bytes().get(last.end) != Some(&b';') {
            return None;
        }
        let span = first.start..last.end + 1;
        let original = source.get(span.clone())?;
        if original.contains("//") || original.contains("/*") {
            return None;
        }
        let replacement = format!(
            "{}.push({});",
            source.get(access.clone())?,
            source.get(arg.1.clone())?
        );
        Some(DiagnosticFix::replace(
            "Push directly into the map entry",
            span,
            replacement,
            Applicability::MachineApplicable,
        ))
    }
}

struct Reads<'a, 'b> {
    flow: &'b Flow<'a>,
    state: &'b mut [Snapshot],
}

impl NodeVisitor for Reads<'_, '_> {
    fn visit_expr(&mut self, expr: &Expr, span: &Span) {
        if !matches!(expr, Expr::Ident(_)) {
            return;
        }
        if let Some(id) = self.flow.local(span) {
            for s in &mut *self.state {
                if s.key.is_none()
                    && s.written.is_some_and(|writer| writer != id)
                    && (s.root == id || s.copy == id)
                {
                    s.observed = true;
                }
            }
        }
    }
}
