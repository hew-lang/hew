use hew_parser::ast::Ident;
use hew_parser::ast::{
    Block, ConditionItem, Expr, Item, LambdaParam, MatchArm, Pattern, PatternField, SelectArm,
    Span, Stmt, StringPart, TraitItem,
};
use hew_parser::ParseResult;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum BodyKind {
    Function,
    ActorInit,
    ActorReceive,
    ActorMethod,
    ImplMethod,
    TraitMethod,
    Const,
    Supervisor,
    Machine,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) struct BodyInfo<'ast> {
    pub kind: BodyKind,
    pub name: Option<&'ast str>,
    pub span: Option<&'ast Span>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum BindingKind {
    Param,
    Local,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) struct BindingInfo<'ast> {
    pub kind: BindingKind,
    pub name: &'ast str,
    pub span: Span,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum TopLevelItemKind {
    Function,
    Actor,
    Supervisor,
    Trait,
    Const,
    TypeDecl,
    TypeAlias,
    Machine,
    Record,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) struct TopLevelItemInfo<'ast> {
    pub name: &'ast str,
    pub kind: TopLevelItemKind,
}

/// Return the user-visible name for a module-scope item.
///
/// The match is intentionally exhaustive: adding a new `Item` variant must
/// update this shared authority instead of silently falling through in one
/// navigation feature.
#[must_use]
pub(crate) fn top_level_item_info(item: &Item) -> Option<TopLevelItemInfo<'_>> {
    match item {
        Item::Function(f) => Some(TopLevelItemInfo {
            name: f.name.name.as_str(),
            kind: TopLevelItemKind::Function,
        }),
        Item::Actor(a) => Some(TopLevelItemInfo {
            name: a.name.name.as_str(),
            kind: TopLevelItemKind::Actor,
        }),
        Item::Supervisor(s) => Some(TopLevelItemInfo {
            name: s.name.name.as_str(),
            kind: TopLevelItemKind::Supervisor,
        }),
        Item::Trait(t) => Some(TopLevelItemInfo {
            name: t.name.name.as_str(),
            kind: TopLevelItemKind::Trait,
        }),
        Item::Const(c) => Some(TopLevelItemInfo {
            name: c.name.name.as_str(),
            kind: TopLevelItemKind::Const,
        }),
        Item::TypeDecl(td) => Some(TopLevelItemInfo {
            name: td.name.name.as_str(),
            kind: TopLevelItemKind::TypeDecl,
        }),
        Item::TypeAlias(ta) => Some(TopLevelItemInfo {
            name: ta.name.name.as_str(),
            kind: TopLevelItemKind::TypeAlias,
        }),
        Item::Machine(m) => Some(TopLevelItemInfo {
            name: m.name.name.as_str(),
            kind: TopLevelItemKind::Machine,
        }),
        Item::Record(r) => Some(TopLevelItemInfo {
            name: r.name.name.as_str(),
            kind: TopLevelItemKind::Record,
        }),
        Item::Macro(_)
        | Item::MacroCall(_)
        | Item::Import(_)
        | Item::Impl(_)
        | Item::ExternBlock(_) => None,
    }
}

#[must_use]
pub(crate) fn top_level_item_name(item: &Item) -> Option<&str> {
    top_level_item_info(item).map(|info| info.name)
}

#[derive(Debug, Clone, Copy)]
pub(crate) struct VisitContext<'ast> {
    #[allow(
        dead_code,
        reason = "body metadata is reserved for downstream visitors"
    )]
    pub body: Option<BodyInfo<'ast>>,
}

pub(crate) trait AstVisitor<'ast> {
    fn visit_scope(&mut self, _span: &Span, _scopes: &[ScopeFrame<'ast>]) {}
    fn enter_body(&mut self, _body: BodyInfo<'ast>, _ctx: VisitContext<'ast>) {}
    fn leave_body(&mut self, _body: BodyInfo<'ast>, _ctx: VisitContext<'ast>) {}
    fn visit_item(&mut self, _item: &'ast Item, _span: &'ast Span, _ctx: VisitContext<'ast>) {}
    fn visit_stmt(&mut self, _stmt: &'ast Stmt, _span: &'ast Span, _ctx: VisitContext<'ast>) {}
    fn visit_expr(&mut self, _expr: &'ast Expr, _span: &'ast Span, _ctx: VisitContext<'ast>) {}
    fn visit_binding(&mut self, _binding: BindingInfo<'ast>, _ctx: VisitContext<'ast>) {}
    fn visit_identifier(
        &mut self,
        _name: &'ast str,
        _span: &'ast Span,
        _binding: Option<BindingInfo<'ast>>,
        _ctx: VisitContext<'ast>,
    ) {
    }
}

pub(crate) fn walk_parse_result<'ast, V: AstVisitor<'ast>>(
    source: Option<&str>,
    parse_result: &'ast ParseResult,
    visitor: &mut V,
) {
    walk_program(source, &parse_result.program, visitor);
}

pub(crate) fn walk_program<'ast, V: AstVisitor<'ast>>(
    source: Option<&str>,
    program: &'ast hew_parser::ast::Program,
    visitor: &mut V,
) {
    let mut walker = AstWalker::new(source, visitor);
    for (item, span) in &program.items {
        walker.walk_item(item, span, None);
    }
}

pub(crate) fn walk_named_body<'ast, V: AstVisitor<'ast>>(
    source: Option<&str>,
    item: &'ast Item,
    body_name: &str,
    visitor: &mut V,
) -> bool {
    let mut walker = AstWalker::new(source, visitor);
    walker.walk_named_body(item, body_name)
}

pub(crate) fn visible_bindings_at<'ast>(
    source: &str,
    parse_result: &'ast ParseResult,
    offset: usize,
) -> Vec<BindingInfo<'ast>> {
    let mut collector = VisibleBindingsCollector {
        offset,
        matches: Vec::new(),
    };
    walk_parse_result(Some(source), parse_result, &mut collector);
    collector.matches
}

struct VisibleBindingsCollector<'ast> {
    offset: usize,
    matches: Vec<BindingInfo<'ast>>,
}

impl<'ast> AstVisitor<'ast> for VisibleBindingsCollector<'ast> {
    fn visit_scope(&mut self, span: &Span, scopes: &[ScopeFrame<'ast>]) {
        if !span.contains(&self.offset) {
            return;
        }
        self.matches.clear();
        for scope in scopes.iter().rev() {
            for binding in scope.bindings.iter().rev() {
                if !self
                    .matches
                    .iter()
                    .any(|existing| existing.name == binding.name)
                {
                    self.matches.push(binding.clone());
                }
            }
        }
    }
}

pub(crate) struct ScopeFrame<'ast> {
    bindings: Vec<BindingInfo<'ast>>,
}

struct AstWalker<'src, 'ast, V> {
    source: Option<&'src str>,
    visitor: &'src mut V,
    scopes: Vec<ScopeFrame<'ast>>,
}

impl<'src, 'ast, V: AstVisitor<'ast>> AstWalker<'src, 'ast, V> {
    fn new(source: Option<&'src str>, visitor: &'src mut V) -> Self {
        Self {
            source,
            visitor,
            scopes: Vec::new(),
        }
    }

    fn context(body: Option<BodyInfo<'ast>>) -> VisitContext<'ast> {
        VisitContext { body }
    }

    fn walk_mailbox(&mut self, actor: &'ast hew_parser::ast::ActorDecl) {
        let Some(span) = &actor.mailbox_span else {
            return;
        };
        let body = BodyInfo {
            kind: BodyKind::ActorInit,
            name: Some(actor.name.name.as_str()),
            span: Some(span),
        };
        self.visitor.enter_body(body, Self::context(Some(body)));
        let bindings =
            actor
                .fields
                .iter()
                .filter(|f| !f.is_mutable)
                .map(|field| BindingInfo {
                    kind: BindingKind::Param,
                    name: field.name.name.as_str(),
                    span: field.name_span.clone(),
                })
                .chain(actor.init.iter().flat_map(|init| {
                    params_to_bindings(self.source, Some(&init.span), &init.params)
                }))
                .collect();
        self.push_scope(bindings);
        for (expr, span) in actor.mailbox_expressions() {
            self.walk_expr(expr, span, Some(body));
        }
        self.pop_scope();
        self.visitor.leave_body(body, Self::context(Some(body)));
    }

    #[expect(
        clippy::too_many_lines,
        reason = "item-body dispatch needs exhaustive coverage for walker parity"
    )]
    fn walk_item(&mut self, item: &'ast Item, span: &'ast Span, body: Option<BodyInfo<'ast>>) {
        self.visitor.visit_item(item, span, Self::context(body));
        match item {
            Item::Function(function) => {
                let body_info = BodyInfo {
                    kind: BodyKind::Function,
                    name: Some(function.name.name.as_str()),
                    span: Some(&function.fn_span),
                };
                self.walk_block_body(
                    &function.body,
                    body_info,
                    params_to_bindings(self.source, body_info.span, &function.params),
                );
            }
            Item::Actor(actor) => {
                self.walk_mailbox(actor);
                if let Some(init) = &actor.init {
                    let body_info = BodyInfo {
                        kind: BodyKind::ActorInit,
                        name: Some(actor.name.name.as_str()),
                        span: Some(span),
                    };
                    self.walk_block_body(
                        &init.body,
                        body_info,
                        params_to_bindings(self.source, body_info.span, &init.params),
                    );
                }
                for recv in &actor.receive_fns {
                    let body_info = BodyInfo {
                        kind: BodyKind::ActorReceive,
                        name: Some(recv.name.name.as_str()),
                        span: Some(&recv.span),
                    };
                    self.walk_block_body(
                        &recv.body,
                        body_info,
                        params_to_bindings(self.source, body_info.span, &recv.params),
                    );
                }
                for method in &actor.methods {
                    let body_info = BodyInfo {
                        kind: BodyKind::ActorMethod,
                        name: Some(method.name.name.as_str()),
                        span: Some(&method.fn_span),
                    };
                    self.walk_block_body(
                        &method.body,
                        body_info,
                        params_to_bindings(self.source, body_info.span, &method.params),
                    );
                }
            }
            Item::Impl(impl_decl) => {
                for method in &impl_decl.methods {
                    let body_info = BodyInfo {
                        kind: BodyKind::ImplMethod,
                        name: Some(method.name.name.as_str()),
                        span: Some(&method.fn_span),
                    };
                    self.walk_block_body(
                        &method.body,
                        body_info,
                        params_to_bindings(self.source, body_info.span, &method.params),
                    );
                }
            }
            Item::Trait(trait_decl) => {
                for trait_item in &trait_decl.items {
                    if let TraitItem::Method(method) = trait_item {
                        if let Some(body_block) = &method.body {
                            let body_info = BodyInfo {
                                kind: BodyKind::TraitMethod,
                                name: Some(method.name.name.as_str()),
                                span: Some(&method.span),
                            };
                            self.walk_block_body(
                                body_block,
                                body_info,
                                params_to_bindings(self.source, body_info.span, &method.params),
                            );
                        }
                    }
                }
            }
            Item::Const(const_decl) => {
                let body_info = BodyInfo {
                    kind: BodyKind::Const,
                    name: Some(const_decl.name.name.as_str()),
                    span: Some(span),
                };
                self.walk_expr_body(
                    &const_decl.value.0,
                    &const_decl.value.1,
                    body_info,
                    Vec::new(),
                );
            }
            Item::Supervisor(supervisor) => {
                let body_info = BodyInfo {
                    kind: BodyKind::Supervisor,
                    name: Some(supervisor.name.name.as_str()),
                    span: Some(span),
                };
                self.visitor
                    .enter_body(body_info, Self::context(Some(body_info)));
                self.push_scope(params_to_bindings(self.source, body_info.span, &supervisor.params));
                for policy in supervisor.policy_expressions() {
                    self.walk_expr(&policy.0, &policy.1, Some(body_info));
                }
                for child in &supervisor.children {
                    for arg in child.expressions() {
                        self.walk_expr(&arg.0, &arg.1, Some(body_info));
                    }
                }
                self.pop_scope();
                self.visitor
                    .leave_body(body_info, Self::context(Some(body_info)));
            }
            Item::Machine(machine) => {
                let body_info = BodyInfo {
                    kind: BodyKind::Machine,
                    name: Some(machine.name.name.as_str()),
                    span: Some(span),
                };
                self.visitor
                    .enter_body(body_info, Self::context(Some(body_info)));
                self.push_scope(Vec::new());
                for transition in machine.authored_transitions() {
                    if let Some(guard) = &transition.guard {
                        self.walk_expr(&guard.0, &guard.1, Some(body_info));
                    }
                    self.walk_expr(&transition.body.0, &transition.body.1, Some(body_info));
                }
                for (_, hook) in machine.state_hooks() {
                    self.walk_block(hook, Some(body_info));
                }
                self.pop_scope();
                self.visitor
                    .leave_body(body_info, Self::context(Some(body_info)));
            }
            Item::Record(_) // records carry no callable bodies by design (fields only)
            | Item::TypeDecl(_)
            | Item::Macro(_) | Item::MacroCall(_) | Item::Import(_)
            | Item::ExternBlock(_)
            | Item::TypeAlias(_) => {}
        }
    }

    #[expect(
        clippy::too_many_lines,
        reason = "named-body dispatch mirrors the per-item walker surface"
    )]
    fn walk_named_body(&mut self, item: &'ast Item, body_name: &str) -> bool {
        match item {
            Item::Function(function) if function.name == Ident::new(body_name) => {
                let body_info = BodyInfo {
                    kind: BodyKind::Function,
                    name: Some(function.name.name.as_str()),
                    span: Some(&function.fn_span),
                };
                self.walk_block_body(
                    &function.body,
                    body_info,
                    params_to_bindings(self.source, body_info.span, &function.params),
                );
                true
            }
            Item::Const(const_decl) if const_decl.name == Ident::new(body_name) => {
                let body_info = BodyInfo {
                    kind: BodyKind::Const,
                    name: Some(const_decl.name.name.as_str()),
                    span: None,
                };
                self.walk_expr_body(&const_decl.value.0, &const_decl.value.1, body_info, Vec::new());
                true
            }
            Item::Supervisor(supervisor) if supervisor.name == Ident::new(body_name) => {
                let body_info = BodyInfo {
                    kind: BodyKind::Supervisor,
                    name: Some(supervisor.name.name.as_str()),
                    span: None,
                };
                self.visitor.enter_body(body_info, Self::context(Some(body_info)));
                self.push_scope(params_to_bindings(self.source, body_info.span, &supervisor.params));
                for policy in supervisor.policy_expressions() {
                    self.walk_expr(&policy.0, &policy.1, Some(body_info));
                }
                for child in &supervisor.children {
                    for arg in child.expressions() {
                        self.walk_expr(&arg.0, &arg.1, Some(body_info));
                    }
                }
                self.pop_scope();
                self.visitor.leave_body(body_info, Self::context(Some(body_info)));
                true
            }
            Item::Machine(machine) if machine.name == Ident::new(body_name) => {
                let body_info = BodyInfo {
                    kind: BodyKind::Machine,
                    name: Some(machine.name.name.as_str()),
                    span: None,
                };
                self.visitor.enter_body(body_info, Self::context(Some(body_info)));
                self.push_scope(Vec::new());
                for transition in machine.authored_transitions() {
                    if let Some(guard) = &transition.guard {
                        self.walk_expr(&guard.0, &guard.1, Some(body_info));
                    }
                    self.walk_expr(&transition.body.0, &transition.body.1, Some(body_info));
                }
                for (_, hook) in machine.state_hooks() {
                    self.walk_block(hook, Some(body_info));
                }
                self.pop_scope();
                self.visitor.leave_body(body_info, Self::context(Some(body_info)));
                true
            }
            Item::Actor(actor) => {
                if actor.name == Ident::new(body_name) && actor.mailbox_span.is_some() {
                    self.walk_mailbox(actor);
                    return true;
                }
                if let Some(recv) = actor.receive_fns.iter().find(|recv| recv.name == Ident::new(body_name)) {
                    let body_info = BodyInfo {
                        kind: BodyKind::ActorReceive,
                        name: Some(recv.name.name.as_str()),
                        span: Some(&recv.span),
                    };
                    self.walk_block_body(
                        &recv.body,
                        body_info,
                        params_to_bindings(self.source, body_info.span, &recv.params),
                    );
                    return true;
                }
                if let Some(method) = actor.methods.iter().find(|method| method.name == Ident::new(body_name)) {
                    let body_info = BodyInfo {
                        kind: BodyKind::ActorMethod,
                        name: Some(method.name.name.as_str()),
                        span: Some(&method.fn_span),
                    };
                    self.walk_block_body(
                        &method.body,
                        body_info,
                        params_to_bindings(self.source, body_info.span, &method.params),
                    );
                    return true;
                }
                false
            }
            Item::Impl(impl_decl) => {
                if let Some(method) = impl_decl.methods.iter().find(|method| method.name == Ident::new(body_name))
                {
                    let body_info = BodyInfo {
                        kind: BodyKind::ImplMethod,
                        name: Some(method.name.name.as_str()),
                        span: Some(&method.fn_span),
                    };
                    self.walk_block_body(
                        &method.body,
                        body_info,
                        params_to_bindings(self.source, body_info.span, &method.params),
                    );
                    true
                } else {
                    false
                }
            }
            Item::Trait(trait_decl) => {
                if let Some(TraitItem::Method(method)) = trait_decl
                    .items
                    .iter()
                    .find(|trait_item| matches!(trait_item, TraitItem::Method(method) if method.name == Ident::new(body_name)))
                {
                    let body_info = BodyInfo {
                        kind: BodyKind::TraitMethod,
                        name: Some(method.name.name.as_str()),
                        span: Some(&method.span),
                    };
                    self.visitor.enter_body(body_info, Self::context(Some(body_info)));
                    self.push_scope(params_to_bindings(self.source, body_info.span, &method.params));
                    if let Some(body_block) = &method.body {
                        self.walk_block(body_block, Some(body_info));
                    }
                    self.pop_scope();
                    self.visitor.leave_body(body_info, Self::context(Some(body_info)));
                    true
                } else {
                    false
                }
            }
            _ => false,
        }
    }

    fn walk_block_body(
        &mut self,
        block: &'ast Block,
        body: BodyInfo<'ast>,
        initial_bindings: Vec<BindingInfo<'ast>>,
    ) {
        self.visitor.enter_body(body, Self::context(Some(body)));
        self.push_scope(initial_bindings);
        self.walk_block(block, Some(body));
        self.pop_scope();
        self.visitor.leave_body(body, Self::context(Some(body)));
    }

    fn walk_expr_body(
        &mut self,
        expr: &'ast Expr,
        span: &'ast Span,
        body: BodyInfo<'ast>,
        initial_bindings: Vec<BindingInfo<'ast>>,
    ) {
        self.visitor.enter_body(body, Self::context(Some(body)));
        self.push_scope(initial_bindings);
        self.walk_expr(expr, span, Some(body));
        self.pop_scope();
        self.visitor.leave_body(body, Self::context(Some(body)));
    }

    fn walk_block(&mut self, block: &'ast Block, body: Option<BodyInfo<'ast>>) {
        self.push_scope(Vec::new());
        for (stmt, span) in &block.stmts {
            self.walk_stmt(stmt, span, body);
        }
        if let Some(trailing_expr) = &block.trailing_expr {
            self.walk_expr(&trailing_expr.0, &trailing_expr.1, body);
        }
        self.pop_scope();
    }

    #[expect(
        clippy::too_many_lines,
        reason = "statement traversal must preserve scope ordering across variants"
    )]
    fn walk_stmt(&mut self, stmt: &'ast Stmt, span: &'ast Span, body: Option<BodyInfo<'ast>>) {
        self.visitor.visit_scope(span, &self.scopes);
        self.visitor.visit_stmt(stmt, span, Self::context(body));
        match stmt {
            Stmt::Let { pattern, value, .. } => {
                if let Some(value) = value {
                    self.walk_expr(&value.0, &value.1, body);
                }
                self.add_bindings(pattern_bindings(self.source, pattern));
            }
            Stmt::Var { name, value, .. } => {
                if let Some(value) = value {
                    self.walk_expr(&value.0, &value.1, body);
                }
                self.add_binding(binding_from_name(
                    self.source,
                    name.name.as_str(),
                    span,
                    BindingKind::Local,
                ));
            }
            Stmt::Assign { target, value, .. } => {
                self.walk_expr(&target.0, &target.1, body);
                self.walk_expr(&value.0, &value.1, body);
            }
            Stmt::If {
                condition,
                then_block,
                else_block,
            } => {
                self.walk_expr(&condition.0, &condition.1, body);
                self.walk_block(then_block, body);
                if let Some(else_block) = else_block {
                    if let Some(if_stmt) = &else_block.if_stmt {
                        self.walk_stmt(&if_stmt.0, &if_stmt.1, body);
                    }
                    if let Some(block) = &else_block.block {
                        self.walk_block(block, body);
                    }
                }
            }
            Stmt::IfLet {
                conditions,
                body: inner_body,
                else_body,
            } => {
                let scopes = self.walk_condition(conditions, body);
                self.walk_block(inner_body, body);
                for _ in 0..scopes {
                    self.pop_scope();
                }
                if let Some(else_body) = else_body {
                    self.walk_expr(&else_body.0, &else_body.1, body);
                }
            }
            Stmt::Match { scrutinee, arms } => {
                self.walk_expr(&scrutinee.0, &scrutinee.1, body);
                for arm in arms {
                    self.walk_match_arm(arm, body);
                }
            }
            Stmt::Loop {
                body: inner_body, ..
            }
            | Stmt::While {
                body: inner_body, ..
            } => {
                if let Stmt::While { condition, .. } = stmt {
                    self.walk_expr(&condition.0, &condition.1, body);
                }
                self.walk_block(inner_body, body);
            }
            Stmt::WhileLet {
                conditions,
                body: inner_body,
                ..
            } => {
                let scopes = self.walk_condition(conditions, body);
                self.walk_block(inner_body, body);
                for _ in 0..scopes {
                    self.pop_scope();
                }
            }
            Stmt::For {
                pattern,
                iterable,
                body: inner_body,
                ..
            } => {
                self.walk_expr(&iterable.0, &iterable.1, body);
                self.push_scope(pattern_bindings(self.source, pattern));
                self.walk_block(inner_body, body);
                self.pop_scope();
            }
            Stmt::Return(Some(value)) => {
                self.walk_expr(&value.0, &value.1, body);
            }
            Stmt::Defer { body: expr, .. } => {
                self.walk_expr(&expr.0, &expr.1, body);
            }
            Stmt::Expression(expr) => {
                self.walk_expr(&expr.0, &expr.1, body);
            }
            Stmt::Return(None) | Stmt::Break { .. } | Stmt::Continue { .. } => {}
        }
    }

    fn walk_match_arm(&mut self, arm: &'ast MatchArm, body: Option<BodyInfo<'ast>>) {
        self.push_scope(pattern_bindings(self.source, &arm.pattern));
        if let Some(guard) = &arm.guard {
            self.walk_expr(&guard.0, &guard.1, body);
        }
        self.walk_expr(&arm.body.0, &arm.body.1, body);
        self.pop_scope();
    }

    fn walk_select_arm(&mut self, arm: &'ast SelectArm, body: Option<BodyInfo<'ast>>) {
        self.walk_expr(&arm.source.0, &arm.source.1, body);
        self.push_scope(pattern_bindings(self.source, &arm.binding));
        self.walk_expr(&arm.body.0, &arm.body.1, body);
        self.pop_scope();
    }

    fn walk_expr(&mut self, expr: &'ast Expr, span: &'ast Span, body: Option<BodyInfo<'ast>>) {
        hew_parser::stack::ensure_sufficient_stack(|| self.walk_expr_inner(expr, span, body));
    }

    #[expect(
        clippy::too_many_lines,
        reason = "expression traversal needs exhaustive variant coverage"
    )]
    fn walk_expr_inner(
        &mut self,
        expr: &'ast Expr,
        span: &'ast Span,
        body: Option<BodyInfo<'ast>>,
    ) {
        self.visitor.visit_scope(span, &self.scopes);
        self.visitor.visit_expr(expr, span, Self::context(body));
        match expr {
            Expr::Ident(name) => {
                let binding = self.resolve_binding(name.name.as_str());
                self.visitor.visit_identifier(
                    name.name.as_str(),
                    span,
                    binding,
                    Self::context(body),
                );
            }
            Expr::ContextVariant(context) => {
                if let Some(record) = &context.record {
                    for (_, value) in &record.fields {
                        self.walk_expr(&value.0, &value.1, body);
                    }
                    if let Some(base) = &record.base {
                        self.walk_expr(&base.0, &base.1, body);
                    }
                }
            }
            Expr::GenericApplySuffix { target, .. } => {
                self.walk_expr(&target.0, &target.1, body);
            }
            Expr::RecordInitSuffix {
                target,
                fields,
                base,
                ..
            } => {
                self.walk_expr(&target.0, &target.1, body);
                for (_, value) in fields {
                    self.walk_expr(&value.0, &value.1, body);
                }
                if let Some(base) = base {
                    self.walk_expr(&base.0, &base.1, body);
                }
            }
            Expr::Binary { first, steps } => {
                for operand in Expr::binary_operands(first, steps) {
                    self.walk_expr(&operand.0, &operand.1, body);
                }
            }
            Expr::Coalesce { left, right }
            | Expr::OptionalChain {
                receiver: left,
                body: right,
            } => {
                self.walk_expr(&left.0, &left.1, body);
                self.walk_expr(&right.0, &right.1, body);
            }
            Expr::Handle {
                operand,
                error,
                body: handler,
            } => {
                self.walk_expr(&operand.0, &operand.1, body);
                self.push_scope(
                    error
                        .0
                        .iter()
                        .map(|name| BindingInfo {
                            kind: BindingKind::Local,
                            name: name.name.as_str(),
                            span: error.1.clone(),
                        })
                        .collect(),
                );
                self.walk_expr(&handler.0, &handler.1, body);
                self.pop_scope();
            }
            Expr::PostfixTry(operand) => {
                self.walk_expr(&operand.0, &operand.1, body);
            }
            Expr::Unary { operand, .. }
            | Expr::ReturnError(operand)
            | Expr::Clone(operand)
            | Expr::Await(operand)
            | Expr::Yield(Some(operand))
            | Expr::Return(Some(operand)) => {
                self.walk_expr(&operand.0, &operand.1, body);
            }
            Expr::Tuple(elements) => {
                for element in elements {
                    self.walk_expr(&element.0, &element.1, body);
                }
            }
            Expr::Array(elements) => {
                for element in elements {
                    let operand = element.expr();
                    self.walk_expr(&operand.0, &operand.1, body);
                }
            }
            Expr::ArrayRepeat { value, count } => {
                self.walk_expr(&value.0, &value.1, body);
                self.walk_expr(&count.0, &count.1, body);
            }
            Expr::MapLiteral { entries } => {
                for (key, value) in entries {
                    self.walk_expr(&key.0, &key.1, body);
                    self.walk_expr(&value.0, &value.1, body);
                }
            }
            Expr::Block(block) => {
                self.walk_block(block, body);
            }
            Expr::UnsafeBlock(block) => {
                self.walk_block(block, body);
            }
            Expr::If {
                condition,
                then_block,
                else_block,
            } => {
                self.walk_expr(&condition.0, &condition.1, body);
                self.walk_expr(&then_block.0, &then_block.1, body);
                if let Some(else_block) = else_block {
                    self.walk_expr(&else_block.0, &else_block.1, body);
                }
            }
            Expr::IfLet {
                conditions,
                body: inner_body,
                else_body,
            } => {
                let scopes = self.walk_condition(conditions, body);
                self.walk_block(inner_body, body);
                for _ in 0..scopes {
                    self.pop_scope();
                }
                if let Some(else_body) = else_body {
                    self.walk_expr(&else_body.0, &else_body.1, body);
                }
            }
            Expr::Match { scrutinee, arms } => {
                self.walk_expr(&scrutinee.0, &scrutinee.1, body);
                for arm in arms {
                    self.walk_match_arm(arm, body);
                }
            }
            Expr::Lambda {
                params,
                body: inner_body,
                ..
            }
            | Expr::SpawnLambdaActor {
                params,
                body: inner_body,
                ..
            } => {
                self.push_scope(lambda_params_to_bindings(self.source, span, params));
                self.walk_expr(&inner_body.0, &inner_body.1, body);
                self.pop_scope();
            }
            Expr::Spawn { target, args, .. } => {
                self.walk_expr(&target.0, &target.1, body);
                for (_, value) in args {
                    self.walk_expr(&value.0, &value.1, body);
                }
            }
            Expr::With {
                bindings,
                body: inner_body,
                ..
            } => {
                for binding in bindings {
                    self.walk_expr(&binding.key.0, &binding.key.1, body);
                    self.walk_expr(&binding.value.0, &binding.value.1, body);
                }
                self.walk_block(inner_body, body);
            }
            Expr::Scope { body: inner_body }
            | Expr::ForkBlock { body: inner_body }
            | Expr::GenBlock { body: inner_body } => {
                self.walk_block(inner_body, body);
            }
            Expr::ScopeDeadline {
                duration,
                body: inner_body,
            } => {
                self.walk_expr(&duration.0, &duration.1, body);
                self.walk_block(inner_body, body);
            }
            Expr::ForkChild { expr, .. } => self.walk_expr(&expr.0, &expr.1, body),
            Expr::Cast { expr, .. } => self.walk_expr(&expr.0, &expr.1, body),
            Expr::InterpolatedString(parts) => {
                for part in parts {
                    if let StringPart::Expr(expr) | StringPart::StructuralExpr(expr) = part {
                        self.walk_expr(&expr.0, &expr.1, body);
                    }
                }
            }
            Expr::Call { function, args, .. } => {
                self.walk_expr(&function.0, &function.1, body);
                for arg in args {
                    let expr = arg.expr();
                    self.walk_expr(&expr.0, &expr.1, body);
                }
            }
            Expr::MethodCall { receiver, args, .. } => {
                self.walk_expr(&receiver.0, &receiver.1, body);
                for arg in args {
                    let expr = arg.expr();
                    self.walk_expr(&expr.0, &expr.1, body);
                }
            }
            Expr::StructInit { fields, .. } | Expr::MachineEmit { fields, .. } => {
                for (_, value) in fields {
                    self.walk_expr(&value.0, &value.1, body);
                }
            }
            Expr::Select { arms, timeout } => {
                for arm in arms {
                    self.walk_select_arm(arm, body);
                }
                if let Some(timeout) = timeout {
                    self.walk_expr(&timeout.duration.0, &timeout.duration.1, body);
                    self.walk_expr(&timeout.body.0, &timeout.body.1, body);
                }
            }
            Expr::FieldAccess { object, .. } => {
                self.walk_expr(&object.0, &object.1, body);
            }
            Expr::Index { object, index } => {
                self.walk_expr(&object.0, &object.1, body);
                self.walk_expr(&index.0, &index.1, body);
            }
            Expr::Range { start, end, .. } => {
                if let Some(start) = start {
                    self.walk_expr(&start.0, &start.1, body);
                }
                if let Some(end) = end {
                    self.walk_expr(&end.0, &end.1, body);
                }
            }
            Expr::Is { lhs, rhs } => {
                self.walk_expr(&lhs.0, &lhs.1, body);
                self.walk_expr(&rhs.0, &rhs.1, body);
            }
            Expr::Literal(_)
            | Expr::QualifiedAssoc(_)
            | Expr::ChainValue
            | Expr::Yield(None)
            | Expr::Return(None)
            | Expr::RegexLiteral(_)
            | Expr::ByteStringLiteral(_)
            | Expr::MacroCall(_)
            | Expr::MacroInvocation { .. }
            | Expr::ByteArrayLiteral(_) => {}
        }
    }

    /// Walk a pattern condition (§12.5), opening one scope per `let` operand so
    /// the operands to its right and the then block see its binders. Returns
    /// how many scopes were opened; the caller pops that many after the body.
    fn walk_condition(
        &mut self,
        conditions: &'ast [ConditionItem],
        body: Option<BodyInfo<'ast>>,
    ) -> usize {
        let mut opened = 0;
        for item in conditions {
            match item {
                ConditionItem::Let { pattern, expr } => {
                    self.walk_expr(&expr.0, &expr.1, body);
                    self.push_scope(pattern_bindings(self.source, pattern));
                    opened += 1;
                }
                ConditionItem::Expr(expr) => self.walk_expr(&expr.0, &expr.1, body),
            }
        }
        opened
    }

    fn push_scope(&mut self, bindings: Vec<BindingInfo<'ast>>) {
        for binding in &bindings {
            self.visitor
                .visit_binding(binding.clone(), Self::context(None));
        }
        self.scopes.push(ScopeFrame { bindings });
    }

    fn pop_scope(&mut self) {
        self.scopes.pop();
    }

    fn add_binding(&mut self, binding: BindingInfo<'ast>) {
        self.visitor
            .visit_binding(binding.clone(), Self::context(None));
        if let Some(scope) = self.scopes.last_mut() {
            scope.bindings.push(binding);
        }
    }

    fn add_bindings(&mut self, bindings: Vec<BindingInfo<'ast>>) {
        for binding in bindings {
            self.add_binding(binding);
        }
    }

    fn resolve_binding(&self, name: &str) -> Option<BindingInfo<'ast>> {
        self.scopes
            .iter()
            .rev()
            .find_map(|scope| {
                scope
                    .bindings
                    .iter()
                    .rev()
                    .find(|binding| binding.name == name)
            })
            .cloned()
    }
}

fn params_to_bindings<'ast>(
    source: Option<&str>,
    signature_span: Option<&Span>,
    params: &'ast [hew_parser::ast::Param],
) -> Vec<BindingInfo<'ast>> {
    let mut cursor = param_list_search_start(source, signature_span);
    params
        .iter()
        .map(|param| {
            let binding = binding_from_search_from(
                source,
                param.name.name.as_str(),
                cursor,
                &param.ty.1,
                BindingKind::Param,
            );
            cursor = binding.span.end.max(param.ty.1.end);
            binding
        })
        .collect()
}

fn lambda_params_to_bindings<'ast>(
    source: Option<&str>,
    outer_span: &Span,
    params: &'ast [LambdaParam],
) -> Vec<BindingInfo<'ast>> {
    let mut cursor = param_list_search_start(source, Some(outer_span));
    params
        .iter()
        .map(|param| {
            let fallback_span = param.ty.as_ref().map_or(outer_span, |(_, span)| span);
            let binding = binding_from_search_from(
                source,
                param.name.name.as_str(),
                cursor,
                fallback_span,
                BindingKind::Param,
            );
            cursor = param
                .ty
                .as_ref()
                .map_or(binding.span.end, |(_, span)| span.end)
                .max(binding.span.end);
            binding
        })
        .collect()
}

fn binding_from_name<'ast>(
    source: Option<&str>,
    name: &'ast str,
    span: &Span,
    kind: BindingKind,
) -> BindingInfo<'ast> {
    let binding_span = source.map_or_else(
        || span.clone(),
        |source| {
            let span = crate::util::find_name_span(source, span.start, name);
            span.start..span.end
        },
    );
    BindingInfo {
        kind,
        name,
        span: binding_span,
    }
}

fn binding_from_search_from<'ast>(
    source: Option<&str>,
    name: &'ast str,
    search_from: usize,
    fallback_span: &Span,
    kind: BindingKind,
) -> BindingInfo<'ast> {
    let binding_span = source.map_or_else(
        || fallback_span.clone(),
        |source| {
            let span = crate::util::find_name_span(source, search_from, name);
            span.start..span.end
        },
    );
    BindingInfo {
        kind,
        name,
        span: binding_span,
    }
}

fn param_list_search_start(source: Option<&str>, signature_span: Option<&Span>) -> usize {
    match (source, signature_span) {
        (Some(source), Some(span)) => source
            .get(span.start..span.end)
            .and_then(|snippet| snippet.find('(').map(|offset| span.start + offset + 1))
            .unwrap_or(span.start),
        (_, Some(span)) => span.start,
        _ => 0,
    }
}

fn pattern_bindings<'ast>(
    source: Option<&str>,
    pattern: &'ast (Pattern, Span),
) -> Vec<BindingInfo<'ast>> {
    let mut bindings = Vec::new();
    collect_pattern_bindings(source, &pattern.0, &pattern.1, &mut bindings);
    bindings
}

fn collect_pattern_bindings<'ast>(
    source: Option<&str>,
    pattern: &'ast Pattern,
    span: &Span,
    bindings: &mut Vec<BindingInfo<'ast>>,
) {
    match pattern {
        Pattern::Identifier(name) => {
            bindings.push(binding_from_name(
                source,
                name.name.as_str(),
                span,
                BindingKind::Local,
            ));
        }
        Pattern::Tuple(patterns) => {
            for (pattern, span) in patterns {
                collect_pattern_bindings(source, pattern, span, bindings);
            }
        }
        Pattern::NominalPath { payload, .. } => {
            if let Some(payload) = payload {
                collect_nominal_payload_bindings(source, payload, span, bindings);
            }
        }
        Pattern::ContextVariant(context) => {
            if let Some(payload) = &context.payload {
                collect_nominal_payload_bindings(source, payload, span, bindings);
            }
        }
        Pattern::RecordShorthand { fields, .. } => {
            for field in fields {
                collect_pattern_field_bindings(source, span, field, bindings);
            }
        }
        Pattern::Or(alternatives) => {
            for alternative in alternatives {
                collect_pattern_bindings(source, &alternative.0, &alternative.1, bindings);
            }
        }
        Pattern::Regex { binding, .. } => {
            if let Some((name, span)) = binding {
                bindings.push(binding_from_name(
                    source,
                    name.name.as_str(),
                    span,
                    BindingKind::Local,
                ));
            }
        }
        Pattern::Wildcard | Pattern::Literal(_) | Pattern::Range { .. } => {}
    }
}

fn collect_nominal_payload_bindings<'ast>(
    source: Option<&str>,
    payload: &'ast hew_parser::ast::NominalPatternPayload,
    span: &Span,
    bindings: &mut Vec<BindingInfo<'ast>>,
) {
    match payload {
        hew_parser::ast::NominalPatternPayload::Tuple(patterns) => {
            for (pattern, pattern_span) in patterns {
                collect_pattern_bindings(source, pattern, pattern_span, bindings);
            }
        }
        hew_parser::ast::NominalPatternPayload::Record { fields, .. } => {
            for field in fields {
                collect_pattern_field_bindings(source, span, field, bindings);
            }
        }
    }
}

fn collect_pattern_field_bindings<'ast>(
    source: Option<&str>,
    pattern_span: &Span,
    field: &'ast PatternField,
    bindings: &mut Vec<BindingInfo<'ast>>,
) {
    if let Some((pattern, span)) = &field.pattern {
        collect_pattern_bindings(source, pattern, span, bindings);
    } else {
        bindings.push(binding_from_name(
            source,
            field.name.name.as_str(),
            pattern_span,
            BindingKind::Local,
        ));
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[derive(Default)]
    struct RecordingVisitor {
        bindings: Vec<String>,
        resolved_uses: Vec<(String, Option<String>)>,
        bodies: Vec<(BodyKind, String)>,
    }

    impl<'ast> AstVisitor<'ast> for RecordingVisitor {
        fn enter_body(&mut self, body: BodyInfo<'ast>, _ctx: VisitContext<'ast>) {
            self.bodies
                .push((body.kind, body.name.unwrap_or("<anon>").to_string()));
        }

        fn visit_binding(&mut self, binding: BindingInfo<'ast>, _ctx: VisitContext<'ast>) {
            self.bindings.push(binding.name.to_string());
        }

        fn visit_identifier(
            &mut self,
            name: &'ast str,
            _span: &'ast Span,
            binding: Option<BindingInfo<'ast>>,
            _ctx: VisitContext<'ast>,
        ) {
            self.resolved_uses.push((
                name.to_string(),
                binding.map(|binding| binding.name.to_string()),
            ));
        }
    }

    #[test]
    fn walk_parse_result_tracks_shadowing_order() {
        let source = "fn main(x: i64) { let y = x; let x = y; x + y }";
        let parse_result = hew_parser::parse(source);
        let mut visitor = RecordingVisitor::default();
        walk_parse_result(Some(source), &parse_result, &mut visitor);

        assert!(visitor.bindings.iter().any(|binding| binding == "x"));
        assert!(visitor.bindings.iter().any(|binding| binding == "y"));
        assert!(visitor
            .resolved_uses
            .iter()
            .any(|(name, binding)| name == "x" && binding.as_deref() == Some("x")));
    }

    #[test]
    fn visible_bindings_at_returns_latest_binding_per_name() {
        let source = "fn main() { let x = 1; let x = 2; x }";
        let parse_result = hew_parser::parse(source);
        let offset = source.rfind('x').unwrap();
        let bindings = visible_bindings_at(source, &parse_result, offset);

        let x_bindings: Vec<_> = bindings
            .iter()
            .filter(|binding| binding.name == "x")
            .collect();
        assert_eq!(x_bindings.len(), 1);
        assert!(x_bindings[0].span.start > source.find("let x = 1").unwrap());
    }

    #[test]
    fn handler_error_binding_is_visible_only_in_its_lexical_body() {
        let source = "fn f(value: Result<i64, string>) { value handle problem { recover(problem) }; after(); }";
        let parsed = hew_parser::parse(source);
        assert!(parsed.errors.is_empty(), "{:?}", parsed.errors);
        let inside = visible_bindings_at(
            source,
            &parsed,
            source.find("recover(problem)").unwrap() + 9,
        );
        let error = inside
            .iter()
            .find(|binding| binding.name == "problem")
            .expect("handler binding");
        assert_eq!(
            error.span,
            source.find("problem").unwrap()..source.find("problem").unwrap() + 7
        );
        let outside = visible_bindings_at(source, &parsed, source.find("after()").unwrap());
        assert!(!outside.iter().any(|binding| binding.name == "problem"));
    }

    #[test]
    fn walk_named_body_limits_traversal_to_requested_body() {
        let source = "actor Worker { receive fn handle(msg: i64) { msg } fn helper() { ping() } }";
        let parse_result = hew_parser::parse(source);
        let item = &parse_result.program.items[0].0;
        let mut visitor = RecordingVisitor::default();
        assert!(walk_named_body(Some(source), item, "handle", &mut visitor));
        assert_eq!(
            visitor.bodies,
            vec![(BodyKind::ActorReceive, "handle".to_string())]
        );
        assert!(visitor.resolved_uses.iter().all(|(name, _)| name == "msg"));
    }

    #[test]
    fn params_to_bindings_marks_parameter_name_span() {
        let source = "fn f(abc: i64) { abc }";
        let parse_result = hew_parser::parse(source);
        let Item::Function(function) = &parse_result.program.items[0].0 else {
            panic!("expected function");
        };

        let bindings = params_to_bindings(Some(source), Some(&function.fn_span), &function.params);
        assert_eq!(bindings[0].name, "abc");
        assert_eq!(&source[bindings[0].span.clone()], "abc");
    }

    #[test]
    fn lambda_params_to_bindings_use_non_zero_name_spans() {
        let source =
            "fn main() { let first = |x: i64| x; let second = |y: i64, z: i64| { y + z }; }";
        let parse_result = hew_parser::parse(source);
        let Item::Function(function) = &parse_result.program.items[0].0 else {
            panic!("expected function");
        };
        let Stmt::Let {
            value: Some((Expr::Lambda { params, .. }, span)),
            ..
        } = &function.body.stmts[1].0
        else {
            panic!("expected lambda binding");
        };

        let bindings = lambda_params_to_bindings(Some(source), span, params);
        let z_binding = bindings
            .iter()
            .find(|binding| binding.name == "z")
            .expect("z lambda binding");
        assert!(z_binding.span.start > 0);
        assert_eq!(&source[z_binding.span.clone()], "z");
    }

    #[test]
    fn visible_bindings_at_keeps_selected_body_isolated() {
        let source = "fn first(a: i64) { let b = a; b }\nfn second(c: i64) { c }";
        let parse_result = hew_parser::parse(source);
        let offset = source.find("b }").expect("b usage");
        let bindings = visible_bindings_at(source, &parse_result, offset);

        let binding_names: Vec<_> = bindings.iter().map(|binding| binding.name).collect();
        assert!(binding_names.contains(&"a"));
        assert!(binding_names.contains(&"b"));
        assert!(!binding_names.contains(&"c"));
    }
}
