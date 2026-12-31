//! Actor, machine, and supervisor declaration parsing.

#[allow(
    clippy::wildcard_imports,
    reason = "grammar-area submodules share the parent parser namespace via the split"
)]
use super::*;
use crate::ast::{MailboxDecl, MailboxField};

/// Which side of a machine transition head a state pattern occupies.
///
/// The two positions have different grammars on purpose. `Source` is a
/// pattern matched against the machine's current state — it has no expected
/// type and therefore has no contextual (`.Variant`) form. `Target` is a state
/// name in the machine's own namespace (HEW-SPEC-2026 §3.11.3), written bare;
/// the contextual spelling is tolerated there and carries no bare-variant lint
/// either way.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum StatePatternPosition {
    Source,
    Target,
}

/// A parsed state pattern together with the authored spelling and source span.
pub(crate) struct StatePattern {
    pub name: Ident,
    pub path: Vec<Ident>,
    /// True when the author wrote the contextual `.Variant` form. Only ever
    /// true in `StatePatternPosition::Target`.
    pub is_contextual: bool,
    /// Span of the pattern as authored, including a leading `.` when present.
    pub span: Span,
    /// Span of each written name segment; empty for `_`.
    pub spans: Vec<Span>,
}

impl Parser<'_> {
    #[expect(
        clippy::too_many_lines,
        reason = "actor decl parsing has many fields and sections"
    )]
    pub(crate) fn parse_actor_decl(
        &mut self,
        visibility: Visibility,
        attrs: &[Attribute],
    ) -> Option<ActorDecl> {
        let is_interface = !self.eat(&Token::Actor);
        if is_interface {
            self.advance_contextual_keyword();
        }
        let name = self.expect_ident()?;

        // Optional `<T, U: Bound>` type-parameter list immediately after the actor name.
        let type_params = if self.eat(&Token::Less) {
            self.parse_type_params()?
        } else {
            vec![]
        };

        let super_traits = self.parse_optional_super_traits()?;

        self.expect(&Token::LeftBrace)?;

        let mut init = None;
        let mut fields = Vec::new();
        let mut receive_fns = Vec::new();
        let mut methods = Vec::new();
        let mut mailbox = None;
        let mut mailbox_span = None;

        while !self.at_end() && self.peek() != Some(&Token::RightBrace) {
            // Collect doc comments and attributes in either order.
            let mut doc_comment = self.collect_doc_comments();
            let attrs = self.parse_attributes();
            if doc_comment.is_none() {
                doc_comment = self.collect_doc_comments();
            }
            let member_start = self.peek_span().start;

            if is_interface && self.peek() != Some(&Token::Receive) {
                self.error("expected a `receive fn` signature in an interface".to_string());
                return None;
            }
            if self.peek() == Some(&Token::Init) {
                // No attribute is legal on an `init` block.
                self.validate_attributes_for(&attrs, AttrPosition::Unsupported);
                self.advance();
                // `init { .. }` is the parameterless form written without its
                // list. Refuse it with the spelling and keep the block, so the
                // rest of the actor still parses.
                let params = if self.peek() == Some(&Token::LeftBrace) {
                    self.error_with_hint(
                        "`init` takes a parameter list".to_string(),
                        "write `init() { .. }`",
                    );
                    Vec::new()
                } else {
                    self.expect(&Token::LeftParen)?;
                    let params = self.parse_params();
                    self.expect(&Token::RightParen)?;
                    params
                };
                let body = self.parse_block()?;
                init = Some(ActorInit {
                    params,
                    body,
                    span: member_start..self.last_token_end,
                });
                self.refuse_mark_after_body();
            } else if self.peek() == Some(&Token::Receive) {
                self.validate_attributes_for(
                    &attrs,
                    if is_interface {
                        AttrPosition::Unsupported
                    } else {
                        AttrPosition::ActorReceiveFn
                    },
                );
                let recv_start = self.peek_span().start;
                self.advance();
                if is_interface && self.peek() == Some(&Token::Gen) {
                    self.error("interface signatures cannot be generators".to_string());
                    return None;
                }
                let is_generator = if self.eat(&Token::Gen) {
                    if !self.eat(&Token::Fn) {
                        self.error("expected `fn` after `receive gen`".to_string());
                        return None;
                    }
                    true
                } else {
                    if !self.eat(&Token::Fn) {
                        self.error("expected `fn` after `receive`".to_string());
                        return None;
                    }
                    false
                };
                let Some(handler_name) = self.expect_ident() else {
                    // Name is missing or is a reserved keyword.  The diagnostic
                    // has already been emitted by `expect_ident`.  Skip tokens
                    // up to the next actor-body item so we don't cascade.
                    self.skip_to_body_member(member_start, |token| {
                        matches!(token, Token::Receive | Token::Fn | Token::Let | Token::Var)
                    });
                    continue;
                };
                if is_interface && self.peek() == Some(&Token::Less) {
                    self.error(
                        "declare type parameters on the interface instead of a receive signature"
                            .to_string(),
                    );
                    return None;
                }
                let type_params = self.parse_opt_type_params()?;
                self.expect(&Token::LeftParen)?;
                let params = self.parse_params();
                self.expect(&Token::RightParen)?;

                let return_type = self.parse_opt_return_type()?;
                let (where_clause, body, recv_end) = if is_interface {
                    let end = self.expect(&Token::Semicolon)?.end;
                    (
                        None,
                        Block {
                            stmts: Vec::new(),
                            trailing_expr: None,
                        },
                        end,
                    )
                } else {
                    let where_clause = self.parse_opt_where_clause()?;
                    let body = self.parse_block()?;
                    self.refuse_mark_after_body();
                    (where_clause, body, self.last_token_end)
                };
                receive_fns.push(ReceiveFnDecl {
                    is_generator,
                    name: handler_name,
                    type_params,
                    params,
                    return_type,
                    where_clause,
                    body,
                    span: recv_start..recv_end,
                    attributes: attrs,
                    doc_comment,
                });
            } else if self.peek() == Some(&Token::Fn) {
                // Lifecycle-hook attributes `#[on(start)]` and `#[on(stop)]` are
                // permitted on plain `fn` declarations inside an actor body.
                // All other attributes on actor methods are rejected: they
                // belong on `receive fn` declarations.
                self.validate_attributes_for(&attrs, AttrPosition::ActorMemberFn);
                let hook_attrs: Vec<_> = attrs
                    .into_iter()
                    .filter(|attr| {
                        is_lifecycle_hook_attr(&attr.name)
                            || attr.name == "intercept"
                            || !super::attributes::is_builtin_attribute(&attr.name)
                    })
                    .collect();
                let fn_start = self.peek_span().start;
                self.advance();
                if let Some(mut method) =
                    self.parse_function(fn_start, false, Visibility::Private, hook_attrs)
                {
                    method.doc_comment = doc_comment;
                    methods.extend(self.expand_member_attributes(method));
                    self.refuse_mark_after_body();
                } else {
                    // parse_function emitted its own diagnostic.  Skip to the
                    // next item boundary so one bad method name doesn't cascade.
                    self.skip_to_body_member(member_start, |token| {
                        matches!(token, Token::Receive | Token::Fn | Token::Let | Token::Var)
                    });
                }
            } else if self.peek() == Some(&Token::Let) {
                self.validate_attributes_for(&attrs, AttrPosition::Unsupported);
                self.advance();
                let (field_name, name_span) = self.expect_ident_spanned()?;
                self.expect(&Token::Colon)?;
                let ty = self.parse_type()?;
                let default = if self.eat(&Token::Equal) {
                    Some(self.parse_expr()?)
                } else {
                    None
                };
                self.expect_member_terminator("field");
                fields.push(FieldDecl {
                    name: field_name,
                    name_span,
                    ty,
                    is_mutable: false,
                    default,
                    doc_comment,
                    span: member_start..self.last_token_end,
                });
            } else if self.peek() == Some(&Token::Var) {
                self.validate_attributes_for(&attrs, AttrPosition::Unsupported);
                self.advance();
                let (field_name, name_span) = self.expect_ident_spanned()?;
                self.expect(&Token::Colon)?;
                let ty = self.parse_type()?;
                let default = if self.eat(&Token::Equal) {
                    Some(self.parse_expr()?)
                } else {
                    None
                };
                self.expect_member_terminator("field");
                fields.push(FieldDecl {
                    name: field_name,
                    name_span,
                    ty,
                    is_mutable: true,
                    default,
                    doc_comment,
                    span: member_start..self.last_token_end,
                });
            } else if matches!(self.peek(), Some(Token::Identifier(s)) if *s == "mailbox") {
                self.validate_attributes_for(&attrs, AttrPosition::Unsupported);
                if mailbox_span.is_some() {
                    self.error("duplicate mailbox declaration".to_string());
                }
                self.advance_contextual_keyword();
                let declaration = self.parse_mailbox();
                if mailbox_span.is_none() {
                    mailbox = declaration;
                    mailbox_span = Some(member_start..self.last_token_end);
                }
            } else if self.peek_is_field_decl() {
                self.validate_attributes_for(&attrs, AttrPosition::Unsupported);
                self.error_at_with_kind_and_hint(
                    "actor state is declared with `let` or `var`".to_string(),
                    member_start..member_start,
                    "insert `let ` before the field",
                    ParseDiagnosticKind::ActorFieldBinding,
                );
                let (field_name, name_span) = self.expect_ident_spanned()?;
                self.expect(&Token::Colon)?;
                let ty = self.parse_type()?;
                let default = if self.eat(&Token::Equal) {
                    Some(self.parse_expr()?)
                } else {
                    None
                };
                self.expect_member_terminator("field");
                fields.push(FieldDecl {
                    name: field_name,
                    name_span,
                    ty,
                    is_mutable: false,
                    default,
                    doc_comment,
                    span: member_start..self.last_token_end,
                });
            } else {
                self.refuse_actor_member();
            }
        }

        self.close_body()?;

        Some(ActorDecl {
            is_interface,
            wire_owner: if is_interface {
                self.interface_wire_owner(attrs, name)
            } else {
                None
            },
            visibility,
            name,
            type_params,
            super_traits,
            init,
            fields,
            receive_fns,
            methods,
            mailbox,
            mailbox_span,
            is_isolated: false,
            is_confined: false,
            is_background: false,
            doc_comment: None,
            max_heap_bytes: None, // set by parse_item from outer #[max_heap] attr
        })
    }

    fn interface_wire_owner(&mut self, attrs: &[Attribute], name: Ident) -> Option<String> {
        let mut owner = None;
        for attr in attrs.iter().filter(|attr| attr.name == "wire") {
            let error = match attr.args.as_slice() {
                [AttributeArg::KeyValue { key, value }] if key == "owner" => {
                    let mut path = value.rsplit('.');
                    if owner.is_some() {
                        "duplicate wire owner"
                    } else if path.next() != Some(name.name.as_str()) {
                        "wire owner must end with the declared interface name"
                    } else if !path.all(crate::is_import_path_segment) {
                        "invalid module path in wire owner"
                    } else {
                        owner = Some(value.clone());
                        continue;
                    }
                }
                _ => "an interface wire attribute requires exactly one owner",
            };
            self.error_at_with_kind_and_hint(
                error.to_string(),
                attr.span.clone(),
                format!(r#"use #[wire(owner = "module.{name}")]"#),
                ParseDiagnosticKind::AttributeArgument,
            );
        }
        owner
    }

    fn parse_mailbox(&mut self) -> Option<MailboxDecl> {
        if !self.eat(&Token::LeftBrace) {
            let result = if matches!(self.peek(), Some(Token::Identifier("unbounded"))) {
                self.advance_contextual_keyword();
                Some(MailboxDecl::Unbounded)
            } else {
                self.parse_mailbox_bound("capacity", 1)
                    .map(|capacity| MailboxDecl::Bounded {
                        capacity,
                        waiters: None,
                        overflow: None,
                        fields: Vec::new(),
                    })
            };
            if matches!(self.peek(), Some(Token::Identifier("waiters" | "overflow"))) {
                self.error_with_hint("mailbox options require a block".to_string(),
                    "use `mailbox { capacity: n; waiters: m; overflow: block; }` or `mailbox unbounded;`");
            }
            self.expect_member_terminator("mailbox");
            return result;
        }
        let mut capacity = None;
        let mut waiters = None;
        let mut overflow = None;
        let mut fallback = None;
        let mut fields = Vec::new();
        while !matches!(self.peek(), None | Some(Token::RightBrace)) {
            let Some(Token::Identifier(key)) = self.peek() else {
                self.error("expected a mailbox field".to_string());
                return None;
            };
            let key = *key;
            let start = self.peek_span().start;
            let field = match key {
                "capacity" => Some(MailboxField::Capacity),
                "waiters" => Some(MailboxField::Waiters),
                "overflow" => Some(MailboxField::Overflow),
                "fallback" => Some(MailboxField::Fallback),
                _ => {
                    self.error_with_hint(
                        format!("unknown mailbox field `{key}`"),
                        "valid fields: capacity, waiters, overflow, fallback",
                    );
                    None
                }
            };
            let Some(field) = field.filter(|field| {
                let repeated = fields.iter().any(|(seen, _)| seen == field);
                if repeated {
                    self.error(format!("duplicate mailbox field `{key}`"));
                }
                !repeated
            }) else {
                self.skip_to_body_member(start, |token| *token == Token::Semicolon);
                self.eat(&Token::Semicolon);
                continue;
            };
            self.advance_contextual_keyword();
            self.expect(&Token::Colon)?;
            match field {
                MailboxField::Capacity => capacity = self.parse_mailbox_bound("capacity", 1),
                MailboxField::Waiters => waiters = self.parse_mailbox_bound("waiters", 0),
                MailboxField::Overflow => overflow = self.parse_overflow_policy(),
                MailboxField::Fallback => fallback = self.parse_overflow_fallback(),
            }
            self.expect_member_terminator("mailbox field");
            fields.push((field, start..self.last_token_end));
        }
        if capacity.is_none() {
            self.error("a mailbox block requires `capacity`".to_string());
        }
        if let Some(policy) = fallback {
            if let Some(OverflowPolicy::Coalesce { fallback, .. }) = &mut overflow {
                *fallback = Some(policy);
            } else {
                self.error("mailbox `fallback` requires `overflow: coalesce(key);`".to_string());
            }
        }
        self.expect(&Token::RightBrace)?;
        self.refuse_mark_after_body();
        Some(MailboxDecl::Bounded {
            capacity: capacity?,
            waiters,
            overflow,
            fields,
        })
    }

    fn parse_mailbox_bound(&mut self, name: &str, min: u32) -> Option<Box<Spanned<Expr>>> {
        if matches!(self.peek(), Some(Token::Semicolon | Token::RightBrace)) {
            self.error(format!("expected a mailbox {name} expression"));
            return None;
        }
        let expr = self.parse_expr()?;
        let literal = match &expr.0 {
            Expr::Literal(Literal::Integer { value, .. }) => Some(*value),
            Expr::Unary {
                op: UnaryOp::Negate,
                operand,
            } => match operand.0 {
                Expr::Literal(Literal::Integer { value, .. }) => value.checked_neg(),
                _ => None,
            },
            _ => None,
        };
        if literal.is_some_and(|n| !(i128::from(min)..=i128::from(i32::MAX)).contains(&n)) {
            self.error_at(
                format!(
                    "mailbox {name} must be an integer from {min} to {}",
                    i32::MAX
                ),
                expr.1.clone(),
            );
        }
        Some(Box::new(expr))
    }

    fn parse_overflow_policy(&mut self) -> Option<OverflowPolicy> {
        let Some(Token::Identifier(name)) = self.peek() else {
            self.error("expected an overflow policy".to_string());
            return None;
        };
        let name = *name;
        let span = self.peek_span();
        self.advance_contextual_keyword();
        Some(match name {
            "drop_new" => OverflowPolicy::DropNew,
            "drop_old" => OverflowPolicy::DropOld,
            "block" => OverflowPolicy::Block,
            "fail" => OverflowPolicy::Fail,
            "coalesce" => {
                self.expect(&Token::LeftParen)?;
                let key_field = self.expect_ident()?;
                self.expect(&Token::RightParen)?;
                OverflowPolicy::Coalesce {
                    key_field,
                    fallback: None,
                }
            }
            _ => {
                self.error_at_with_hint(
                    format!("unknown overflow policy '{name}'"),
                    span,
                    "valid policies: drop_new, drop_old, block, fail, coalesce(key)",
                );
                return None;
            }
        })
    }

    fn parse_overflow_fallback(&mut self) -> Option<OverflowFallback> {
        let Some(Token::Identifier(name)) = self.peek() else {
            self.error("expected a fallback policy".to_string());
            return None;
        };
        let name = *name;
        let span = self.peek_span();
        self.advance_contextual_keyword();
        match name {
            "drop_new" => Some(OverflowFallback::DropNew),
            "drop_old" => Some(OverflowFallback::DropOld),
            "fail" => Some(OverflowFallback::Fail),
            _ => {
                self.error_at_with_hint(
                    format!("unknown fallback policy '{name}'"),
                    span,
                    "valid fallbacks: drop_new, drop_old, fail",
                );
                None
            }
        }
    }

    #[expect(
        clippy::too_many_lines,
        reason = "machine body parsing has one arm per section"
    )]
    pub(crate) fn parse_machine_decl(
        &mut self,
        visibility: Visibility,
        attrs: &[Attribute],
    ) -> Option<MachineDecl> {
        let name = self.expect_ident()?;

        // Optional generic type parameters: `machine Name<T, U> { ... }` or
        // `machine Name<T: Trait, U> { ... }`. Trait bounds are accepted at
        // the parser level — bound enforcement is the type-checker's job
        // (see `docs/specs/HEW-SPEC-2026.md` §3.11.8). Variance markers,
        // defaults, and machine-over-machine generics remain unsupported.
        let (type_params, const_params) = if self.eat(&Token::Less) {
            self.parse_machine_generic_params()?
        } else {
            (Vec::new(), Vec::new())
        };

        // Optional `where T: Trait, U: Trait + Trait` clause between the
        // generic parameter list and the body's `{`. The clause may also
        // appear when no `<…>` list is present (mirrors fn/type/trait
        // sibling decls). Bound enforcement is the type-checker's job;
        // the parser threads the clause verbatim onto `MachineDecl`.
        let where_clause = self.parse_opt_where_clause()?;

        let body_span = self.expect(&Token::LeftBrace)?;
        let body_context = self.contexts.at(&body_span);

        let mut states = Vec::new();
        let mut events = Vec::new();
        let mut emits = Vec::new();
        let mut transitions = Vec::new();
        let mut composite_groups = Vec::new();
        let mut has_default = false;

        while !self.at_end() && self.peek() != Some(&Token::RightBrace) {
            if self.peek_machine_kw("events") {
                // `events { Name, Name { f: T }, … }` — the input-event
                // vocabulary header (contextual keyword; replaces the former
                // interleaved `event Name;` declarations).
                self.advance_contextual_keyword();
                self.expect(&Token::LeftBrace)?;
                while !self.at_end() && self.peek() != Some(&Token::RightBrace) {
                    let event_start = self.peek_span().start;
                    let event_name = self.expect_ident()?;
                    if event_name.name.as_str() == "completion" {
                        self.error_at_with_hint(
                            "input event name `completion` is reserved for completion transitions".to_string(),
                            event_start..self.last_token_end,
                            "use another event name, such as `Completion`, for an ordinary input event",
                        );
                    }
                    let bodied = self.peek() == Some(&Token::LeftBrace);
                    let fields = self.parse_machine_event_fields()?;
                    if bodied {
                        self.refuse_mark_after_body();
                    } else {
                        self.expect_member_terminator("event");
                    }
                    events.push(MachineEvent {
                        name: event_name,
                        fields,
                        span: event_start..self.last_token_end,
                    });
                }
                self.expect(&Token::RightBrace)?;
                self.refuse_mark_after_body();
            } else if self.peek_machine_kw("emits") {
                // Outputs have their own typed vocabulary, separate from inputs.
                self.advance_contextual_keyword();
                self.expect(&Token::LeftBrace)?;
                while !self.at_end() && self.peek() != Some(&Token::RightBrace) {
                    let emitted_start = self.peek_span().start;
                    let emitted = self.expect_ident()?;
                    let bodied = self.peek() == Some(&Token::LeftBrace);
                    let fields = self.parse_machine_event_fields()?;
                    if bodied {
                        self.refuse_mark_after_body();
                    } else {
                        self.expect_member_terminator("emission");
                    }
                    emits.push(MachineEvent {
                        name: emitted,
                        fields,
                        span: emitted_start..self.last_token_end,
                    });
                }
                self.expect(&Token::RightBrace)?;
                self.refuse_mark_after_body();
            } else if self.peek_machine_kw("parallel") {
                self.parse_machine_parallel(&mut states, &mut composite_groups)?;
            } else if self.peek() == Some(&Token::State) || self.peek_machine_kw("final") {
                self.parse_machine_state_or_composite(&mut states, &mut composite_groups)?;
            } else if self.peek() == Some(&Token::Event) {
                // Legacy interleaved `event Name;` form is a hard cutover —
                // events now live in the `events { … }` header.
                let span = self.peek_span();
                self.error_at(
                    "interleaved `event` declarations are no longer supported; \
                     declare events in an `events { … }` header at the top of the machine body"
                        .to_string(),
                    span,
                );
                self.advance();
            } else if self.peek() == Some(&Token::On) || self.peek_machine_kw("always") {
                let transition = self.parse_machine_transition()?;
                transitions.push(transition);
            } else if self.eat_machine_kw("default") {
                // `default { state }` — unhandled events stay in current state.
                // One spelling: a bare `default` or `default;` said the same
                // thing and is refused (D480).
                if self.peek() == Some(&Token::LeftBrace) {
                    let block = self.parse_block()?;
                    if !block.stmts.is_empty()
                        || !matches!(block.trailing_expr.as_deref(), Some((Expr::Ident(name), _)) if name.name.as_str() == "state" && name.ctx == body_context)
                    {
                        self.error("machine default must be `default { state }`; use an explicit rule for computation".to_string());
                    }
                } else {
                    let span = self.peek_span();
                    self.error_at_with_hint(
                        "machine default must be `default { state }`".to_string(),
                        span,
                        "write the identity body: `default { state }`",
                    );
                    self.eat(&Token::Semicolon);
                }
                has_default = true;
                self.refuse_mark_after_body();
            } else {
                let span = self.peek_span();
                let message =
                    "expected `events`, `emits`, `state`, `on`, or `default` in machine body"
                        .to_string();
                if self.peek_machine_kw("states") {
                    self.error_at_with_hint(
                        message,
                        span.clone(),
                        "declare each state on its own: `state Closed;` or `state Open { .. }`",
                    );
                } else {
                    self.error(message);
                }
                // One report per unknown member: skip to the next member
                // rather than refusing every token of the unknown one.
                self.advance();
                self.skip_to_body_member(span.start, |token| {
                    matches!(token, Token::On | Token::State | Token::Event)
                        || matches!(
                            token,
                            Token::Identifier(
                                "events" | "emits" | "parallel" | "final" | "default" | "always"
                            )
                        )
                });
            }
        }

        self.close_body()?;

        Some(MachineDecl {
            visibility,
            wire: Self::wire_metadata(attrs),
            name,
            body_context,
            type_params,
            const_params,
            where_clause,
            states,
            events,
            emits,
            transitions,
            has_default,
            composite_groups,
        })
    }

    /// The field names a transition head binds: `{ a, b }`, or the retired
    /// `(a, b)`, which recovers to the same names with a fix-it.
    fn parse_event_head_bindings(
        &mut self,
        rule_start: usize,
        event_name: Ident,
    ) -> Option<Vec<Spanned<Ident>>> {
        let legacy = self.peek() == Some(&Token::LeftParen);
        let close_token = if legacy {
            Token::RightParen
        } else {
            Token::RightBrace
        };
        let open = self.peek_span();
        self.advance();
        let mut binds = Vec::new();
        while !self.at_end() && self.peek() != Some(&close_token) {
            let start = self.peek_span().start;
            let name = self.expect_ident()?;
            binds.push((name, start..self.last_token_end));
            if !self.eat(&Token::Comma) {
                break;
            }
        }
        let close = self.peek_span();
        self.expect(&close_token)?;
        let names = binds
            .iter()
            .map(|(name, _)| name.to_string())
            .collect::<Vec<_>>()
            .join(", ");
        if legacy {
            let fix = if binds.is_empty() {
                format!("on {event_name}:")
            } else {
                format!("on {event_name} {{ {names} }}:")
            };
            self.error_at_with_kind_and_hint(
                "a transition head binds event fields in braces".to_string(),
                open.start..close.end,
                format!("write `{fix}`"),
                ParseDiagnosticKind::LegacyEventHead,
            );
        } else if binds.is_empty() {
            self.error_at_with_kind_and_hint(
                "an empty field list is written without braces".to_string(),
                rule_start..close.end,
                format!("write `on {event_name}:`"),
                ParseDiagnosticKind::EmptyKeyBraces,
            );
        }
        Some(binds)
    }

    /// Parse a single `on …` machine transition (the new `=>` / `reenter`
    /// surface, with optional `on E { bindings }:` head binding). Used both at the
    /// top level of a machine body and inside composite blocks.
    #[expect(
        clippy::too_many_lines,
        reason = "one transition owns its authored head, modifiers and body spans"
    )]
    pub(crate) fn parse_machine_transition(&mut self) -> Option<MachineTransition> {
        let rule_start = self.peek_span().start;
        let mut event_span = Span::default();
        let trigger = if self.eat_machine_kw("always") {
            MachineTrigger::Always
        } else {
            self.expect(&Token::On)?;
            if matches!(self.peek(), Some(Token::Identifier("completion"))) {
                self.advance_contextual_keyword();
                MachineTrigger::Completion
            } else {
                event_span = self.peek_span().start..self.peek_span().start;
                let event = self.expect_ident()?;
                event_span.end = self.last_token_end;
                MachineTrigger::Event(event)
            }
        };

        // Optional head binding: `on E { a, b }: …`. The names alias the
        // event's payload fields so the guard and body can reference them
        // directly instead of `event.field`. Machine normalization binds them.
        let head_bindings = if matches!(self.peek(), Some(Token::LeftBrace | Token::LeftParen)) {
            let MachineTrigger::Event(event_name) = trigger else {
                self.error_at_with_hint(
                    "internal machine triggers have no input payload or head bindings".to_string(),
                    self.peek_span(),
                    "write `on completion: Source => Target` or `always: Source => Target`",
                );
                return None;
            };
            self.parse_event_head_bindings(rule_start, event_name)?
        } else {
            Vec::new()
        };

        self.expect(&Token::Colon)?;
        let source = self.parse_state_pattern(StatePatternPosition::Source)?;
        let source_state = source.name;
        // Hard cutover: `=>` (Token::FatArrow) is the state-routing arrow.
        self.expect(&Token::FatArrow)?;
        let target = self.parse_state_pattern(StatePatternPosition::Target)?;
        let StatePattern {
            name: target_state,
            path: target_path,
            is_contextual: target_is_contextual,
            span: target_span,
            spans: target_spans,
        } = target;

        // Optional `reenter` contextual keyword (self-transition Mealy
        // re-entry). Grammar slot: `on E { b }: Src => Tgt reenter [when g] [body]`.
        let mut reenter = false;
        let mut history = false;
        loop {
            let flag = if self.eat_machine_kw("reenter") {
                &mut reenter
            } else if self.eat_machine_kw("history") {
                &mut history
            } else {
                break;
            };
            if std::mem::replace(flag, true) {
                self.error_at(
                    "transition modifier is repeated".to_string(),
                    self.peek_span(),
                );
            }
        }

        // Optional guard: `when <expr>`. A guard shares the `if`/`while`
        // condition's no-struct-literal context: a bare identifier directly
        // followed by `{` is the transition's body opener (a field-list or
        // block body), never a struct literal starting the guard expression
        // — `when active { n: state.n + 1 }` is the guard `active` with body
        // `{ n: state.n + 1 }`, not a guard `active { n: ... }` with an
        // elided implicit body.
        let guard = if self.peek() == Some(&Token::When) {
            self.advance();
            Some(self.parse_cond_expr()?)
        } else {
            None
        };

        // Body forms:
        //   on Event: Source => Target;                     ← no body (unit)
        //   on Event: Source => Target { field: expr, ... } ← field list, target elided
        //   on Event: Source => Target { expression }       ← computed body
        let (body, body_form, body_start, body_end) = if self.peek() != Some(&Token::LeftBrace) {
            self.expect_member_terminator("rule");
            // The implicit body is synthesized from the target state, so it is
            // spanned on the target token — not on whatever token follows the
            // `;`. A diagnostic on this expression has to point at the text it
            // asks the author to change.
            let body_expr = if target_is_contextual {
                Expr::ContextVariant(ContextVariantExpr {
                    name: target_state,
                    name_span: Span::default(),
                    record: None,
                })
            } else {
                Expr::Ident(target_state)
            };
            (
                body_expr,
                MachineTransitionBodyForm::Implicit,
                target_span.start,
                target_span.end,
            )
        } else if target_state.name != sym::UNDERSCORE && self.is_struct_init_body() {
            let bs = self.peek_span().start;
            self.expect(&Token::LeftBrace)?;
            // The head already named the target, so the braces hold exactly a
            // record literal's field list — `..base` included.
            let (fields, field_labels, base) = self.parse_struct_init_fields()?;
            let be = self.peek_span().start;
            // A contextual target keeps its contextual form when it carries a
            // payload: `=> .Faulted { error }` resolves against the machine's
            // state enum exactly as `=> .Faulted,` does.
            let payload = if target_is_contextual {
                Expr::ContextVariant(ContextVariantExpr {
                    name: target_state,
                    name_span: Span::default(),
                    record: Some(Box::new(ContextVariantRecord {
                        fields,
                        field_labels,
                        base,
                    })),
                })
            } else {
                Expr::StructInit {
                    path: Path::single(target_state, target_span.clone()),
                    fields,
                    field_labels,
                    type_args: None,
                    base,
                }
            };
            (payload, MachineTransitionBodyForm::PayloadShorthand, bs, be)
        } else {
            let bs = self.peek_span().start;
            let block = self.parse_block()?;
            let be = self.peek_span().start;
            (Expr::Block(block), MachineTransitionBodyForm::Block, bs, be)
        };
        if body_form != MachineTransitionBodyForm::Implicit {
            self.refuse_mark_after_body();
        }

        Some(MachineTransition {
            trigger,
            source_state,
            target_state,
            target_is_contextual,
            source_path: source.path,
            target_path,
            event_span,
            source_spans: source.spans,
            target_spans,
            event_bindings: head_bindings,
            guard,
            body: (body, body_start..body_end),
            body_form,
            reenter,
            history,
            span: rule_start..self.last_token_end,
        })
    }

    /// Parse the field list of a single event declaration inside `events { }`:
    /// either `;` (no fields) or `{ name: Type; … }`.
    pub(crate) fn parse_machine_event_fields(&mut self) -> Option<Vec<(Ident, Spanned<TypeExpr>)>> {
        if self.eat(&Token::LeftBrace) {
            let mut fields = Vec::new();
            while !self.at_end() && self.peek() != Some(&Token::RightBrace) {
                let field_name = self.expect_ident()?;
                self.expect(&Token::Colon)?;
                let ty = self.parse_type()?;
                self.expect_member_terminator("field");
                fields.push((field_name, ty));
            }
            self.expect(&Token::RightBrace)?;
            Some(fields)
        } else {
            Some(Vec::new())
        }
    }

    /// Parse a `state Name … ` declaration that begins at the current `state`
    /// token. Keep compound membership and rules for semantic checking.
    pub(crate) fn parse_machine_state_or_composite(
        &mut self,
        states: &mut Vec<MachineState>,
        composite_groups: &mut Vec<CompositeGroup>,
    ) -> Option<Ident> {
        let _guard = self.enter_recursion()?;
        let state_start = self.peek_span().start;
        let is_final = self.eat_machine_kw("final");
        self.expect(&Token::State)?;
        let state_name = self.expect_ident()?;
        let mut fields: Vec<(Ident, Spanned<TypeExpr>)> = Vec::new();
        let mut entry_block: Option<Block> = None;
        let mut exit_block: Option<Block> = None;

        let bodied = self.eat(&Token::LeftBrace);
        if bodied {
            loop {
                if self.at_end() || self.peek() == Some(&Token::RightBrace) {
                    break;
                }
                if self.peek() == Some(&Token::Entry) {
                    self.advance();
                    entry_block = Some(self.parse_block()?);
                } else if self.peek() == Some(&Token::Exit) {
                    self.advance();
                    exit_block = Some(self.parse_block()?);
                } else if self.peek() == Some(&Token::State)
                    || self.peek_machine_kw("initial")
                    || ((self.peek_machine_kw("parallel") || self.peek_machine_kw("final"))
                        && matches!(
                            self.tokens.get(self.pos + 1).map(|(token, _)| token),
                            Some(Token::State)
                        ))
                {
                    if is_final {
                        self.error_at_with_hint(
                            "a final state must be a leaf, not a compound".to_string(),
                            state_start..self.last_token_end,
                            "mark the completed child `final state` inside an ordinary compound",
                        );
                        return None;
                    }
                    // Composite block: this `state` owns substates. Hand the
                    // already-parsed prefix (fields, entry, exit) to the
                    // composite parser, which consumes the rest of the brace.
                    return self.parse_composite_block(
                        state_start,
                        state_name,
                        fields,
                        entry_block,
                        exit_block,
                        states,
                        composite_groups,
                    );
                } else {
                    let field_name = self.expect_ident()?;
                    self.expect(&Token::Colon)?;
                    let ty = self.parse_type()?;
                    self.expect_member_terminator("field");
                    fields.push((field_name, ty));
                }
            }
            self.expect(&Token::RightBrace)?;
        }
        if bodied {
            self.refuse_mark_after_body();
        } else {
            self.expect_member_terminator("state");
        }

        states.push(MachineState {
            name: state_name,
            is_final,
            fields,
            entry: entry_block,
            exit: exit_block,
            span: state_start..self.last_token_end,
        });
        Some(state_name)
    }

    /// Parse nested declarations without resolving targets or splicing hooks.
    #[expect(
        clippy::too_many_arguments,
        reason = "the parsed compound prefix and declaration accumulators"
    )]
    pub(crate) fn parse_composite_block(
        &mut self,
        composite_start: usize,
        composite_name: Ident,
        fields: Vec<(Ident, Spanned<TypeExpr>)>,
        entry: Option<Block>,
        exit: Option<Block>,
        states: &mut Vec<MachineState>,
        composite_groups: &mut Vec<CompositeGroup>,
    ) -> Option<Ident> {
        let mut member_names: Vec<Ident> = Vec::new();
        let mut initial: Option<Ident> = None;
        let mut initial_value = None;
        let mut parent_transitions: Vec<MachineTransition> = Vec::new();

        // ── Substate + parent-rule body of the composite block. ──────────────
        while !self.at_end() && self.peek() != Some(&Token::RightBrace) {
            let is_initial = self.eat_machine_kw("initial");
            if self.peek() == Some(&Token::State) || self.peek_machine_kw("final") {
                let substate = self.parse_machine_state_or_composite(states, composite_groups)?;
                if is_initial {
                    if initial.is_some() {
                        self.error_at(
                            format!(
                                "composite state `{composite_name}` declares more than one \
                                 `initial` substate; exactly one is required"
                            ),
                            self.peek_span(),
                        );
                    }
                    initial = Some(substate);
                }
                member_names.push(substate);
            } else if self.peek_machine_kw("parallel") {
                let substate = self.parse_machine_parallel(states, composite_groups)?;
                if is_initial && initial.replace(substate).is_some() {
                    self.error_at(
                        format!("composite state `{composite_name}` declares more than one initial substate"),
                        self.peek_span(),
                    );
                }
                member_names.push(substate);
            } else if is_initial {
                let (name, value) = self.parse_machine_initial_value()?;
                if initial.replace(name).is_some() {
                    self.error_at(
                        "a compound has exactly one initial destination".to_string(),
                        value.1.clone(),
                    );
                }
                initial_value = Some(value);
            } else if self.peek() == Some(&Token::On) || self.peek_machine_kw("always") {
                // `_` is scoped to this compound; checking selects its descendants.
                parent_transitions.push(self.parse_machine_transition()?);
            } else {
                self.error_at(
                    format!(
                        "expected a substate (`state`/`initial state`) or a parent-level \
                         `on …` rule inside composite state `{composite_name}`"
                    ),
                    self.peek_span(),
                );
                break;
            }
        }
        self.expect(&Token::RightBrace)?;
        self.refuse_mark_after_body();

        let Some(initial_name) = initial else {
            self.error_at(
                format!(
                    "composite state `{composite_name}` must mark exactly one substate \
                     `initial` (`initial state Name`)"
                ),
                self.peek_span(),
            );
            return Some(composite_name);
        };

        composite_groups.push(CompositeGroup {
            name: composite_name,
            members: member_names,
            initial: Some(initial_name),
            initial_value,
            regions: Vec::new(),
            entry,
            exit,
            fields,
            parent_transitions,
            span: composite_start..self.last_token_end,
        });

        Some(composite_name)
    }

    /// Parse a parallel compound whose active configuration is represented by
    /// one typed value per region.
    fn parse_machine_parallel(
        &mut self,
        states: &mut Vec<MachineState>,
        composite_groups: &mut Vec<CompositeGroup>,
    ) -> Option<Ident> {
        let start = self.peek_span().start;
        self.eat_machine_kw("parallel");
        self.expect(&Token::State)?;
        let name = self.expect_ident()?;
        self.expect(&Token::LeftBrace)?;
        let mut fields = Vec::new();
        let mut entry = None;
        let mut exit = None;
        let mut regions = Vec::new();
        let mut parent_transitions = Vec::new();
        while !self.at_end() && self.peek() != Some(&Token::RightBrace) {
            if self.peek() == Some(&Token::Entry) {
                self.advance();
                entry = Some(self.parse_block()?);
            } else if self.peek() == Some(&Token::Exit) {
                self.advance();
                exit = Some(self.parse_block()?);
            } else if self.peek() == Some(&Token::On) || self.peek_machine_kw("always") {
                parent_transitions.push(self.parse_machine_transition()?);
            } else if self.peek_machine_kw("region") {
                regions.push(self.parse_machine_region(states, composite_groups)?);
            } else {
                let field = self.expect_ident()?;
                self.expect(&Token::Colon)?;
                let ty = self.parse_type()?;
                self.expect_member_terminator("field");
                fields.push((field, ty));
            }
        }
        self.expect(&Token::RightBrace)?;
        self.refuse_mark_after_body();
        if regions.is_empty() {
            self.error_at(
                format!("parallel state `{name}` must declare at least one `region`"),
                start..self.last_token_end,
            );
        }
        composite_groups.push(CompositeGroup {
            name,
            members: Vec::new(),
            initial: None,
            initial_value: None,
            regions,
            entry,
            exit,
            fields,
            parent_transitions,
            span: start..self.last_token_end,
        });
        Some(name)
    }

    /// Parse one region and its direct initial child.
    fn parse_machine_region(
        &mut self,
        states: &mut Vec<MachineState>,
        composite_groups: &mut Vec<CompositeGroup>,
    ) -> Option<MachineRegion> {
        let start = self.peek_span().start;
        self.eat_machine_kw("region");
        let name = self.expect_ident()?;
        self.expect(&Token::LeftBrace)?;
        let mut members = Vec::new();
        let mut initial = None;
        let mut initial_value = None;
        let mut parent_transitions = Vec::new();
        while !self.at_end() && self.peek() != Some(&Token::RightBrace) {
            let is_initial = self.eat_machine_kw("initial");
            let child = if self.peek() == Some(&Token::State) || self.peek_machine_kw("final") {
                Some(self.parse_machine_state_or_composite(states, composite_groups)?)
            } else if self.peek_machine_kw("parallel") {
                Some(self.parse_machine_parallel(states, composite_groups)?)
            } else if is_initial {
                let (name, value) = self.parse_machine_initial_value()?;
                if initial.replace(name).is_some() {
                    self.error_at(
                        "a region has exactly one initial destination".to_string(),
                        value.1.clone(),
                    );
                }
                initial_value = Some(value);
                continue;
            } else if (self.peek() == Some(&Token::On) || self.peek_machine_kw("always"))
                && !is_initial
            {
                parent_transitions.push(self.parse_machine_transition()?);
                continue;
            } else {
                self.error_at(
                    format!(
                        "expected a state declaration or parent-level `on` rule in region `{name}`"
                    ),
                    self.peek_span(),
                );
                break;
            };
            let child = child?;
            if is_initial && initial.replace(child).is_some() {
                self.error_at(
                    format!("region `{name}` declares more than one initial state"),
                    self.peek_span(),
                );
            }
            members.push(child);
        }
        self.expect(&Token::RightBrace)?;
        self.refuse_mark_after_body();
        let Some(initial) = initial else {
            self.error_at(
                format!("region `{name}` must mark exactly one direct child `initial`"),
                start..self.last_token_end,
            );
            return None;
        };
        Some(MachineRegion {
            name,
            members,
            initial,
            initial_value,
            parent_transitions,
            span: start..self.last_token_end,
        })
    }

    fn parse_machine_initial_value(&mut self) -> Option<(Ident, Spanned<Expr>)> {
        let value = self.parse_expr()?;
        let name = match &value.0 {
            Expr::Ident(name) => *name,
            Expr::StructInit { path, .. } => path.segments.last()?.0,
            Expr::ContextVariant(variant) => variant.name,
            _ => {
                self.error_at(
                    "an initial destination must name a state constructor".to_string(),
                    value.1.clone(),
                );
                return None;
            }
        };
        self.expect_member_terminator("initial destination");
        Some((name, value))
    }

    /// Parse a state pattern: `_` (wildcard) or a state name, optionally a
    /// contextual (`.Leaf`, target position only) or qualified
    /// (`Composite.Leaf`) dotted name, retained for checking.
    pub(crate) fn parse_state_pattern(
        &mut self,
        position: StatePatternPosition,
    ) -> Option<StatePattern> {
        let start = self.peek_span().start;
        if matches!(self.peek(), Some(Token::Identifier(name)) if *name == "_") {
            self.advance();
            return Some(StatePattern {
                name: Ident::from_symbol(sym::UNDERSCORE),
                path: Vec::new(),
                is_contextual: false,
                span: start..self.last_token_end,
                spans: Vec::new(),
            });
        }
        if self.peek() == Some(&Token::Dot) {
            // Source states are patterns matched against the current state,
            // not expressions in the machine's enum context: there is no
            // expected type there and no bare-variant lint, so `.Src` has no
            // meaning to preserve. Reject it rather than admit a second
            // spelling nobody is being migrated towards.
            if position == StatePatternPosition::Source {
                let dot = self.peek_span();
                self.error_at_with_hint(
                    "a machine transition source state is a pattern and cannot be written with a leading `.`"
                        .to_string(),
                    dot,
                    "write the state name without the leading `.`; the contextual form is only accepted on the transition target",
                );
                return None;
            }
            self.advance();
            // `_` is a wildcard, not a variant of the state enum, so there is
            // no contextual form of it to accept in the target position
            // either. Reject `._` here so the one spelling of a wildcard
            // target is `_`, matching the source position and the guide.
            if matches!(self.peek(), Some(Token::Identifier(name)) if *name == "_") {
                let span = start..self.peek_span().end;
                self.error_at_with_hint(
                    "a machine transition wildcard target is written `_`, not `._`".to_string(),
                    span,
                    "remove the leading `.`; `_` matches any state and is not a variant of the state enum",
                );
                return None;
            }
            let name_start = self.peek_span().start;
            let name = self.expect_ident()?;
            let name_span: Span = name_start..self.last_token_end;
            return Some(StatePattern {
                name,
                path: Vec::new(),
                is_contextual: true,
                span: start..self.last_token_end,
                spans: vec![name_span],
            });
        }
        let mut name = self.expect_ident()?;
        let mut path = vec![name];
        let first: Span = start..self.last_token_end;
        let mut spans = vec![first];
        while self.peek() == Some(&Token::Dot) {
            self.advance();
            let segment_start = self.peek_span().start;
            name = self.expect_ident()?;
            path.push(name);
            spans.push(segment_start..self.last_token_end);
        }
        if path.len() == 1 {
            path.clear();
        }
        Some(StatePattern {
            name,
            path,
            is_contextual: false,
            span: start..self.last_token_end,
            spans,
        })
    }

    /// Check if the next tokens look like a struct init body: `{ ident: expr }`,
    /// `{ ident, ... }` or `{ ..base }`. Used to detect the
    /// `on Event: S -> T { field: expr }` payload form. A lone `{ ident }` is
    /// the block form: the body reads `ident`, it does not name a field.
    pub(crate) fn is_struct_init_body(&self) -> bool {
        // Peek at `{`, then `ident`, then `:` — if all three, it's struct init
        if self.peek() != Some(&Token::LeftBrace) {
            return false;
        }
        // Look ahead: tokens[pos+1] should be Identifier, tokens[pos+2] should
        // be Colon — or tokens[pos+1] is `..`, the record spread that supplies
        // the fields the list does not name (§3.1).
        let pos = self.pos;
        if pos + 2 >= self.tokens.len() {
            return false;
        }
        matches!(&self.tokens[pos + 1].0, Token::DotDot)
            || matches!(
                (&self.tokens[pos + 1].0, &self.tokens[pos + 2].0),
                (Token::Identifier(_), Token::Colon | Token::Comma)
            )
    }

    #[expect(
        clippy::too_many_lines,
        reason = "supervisor parsing requires sequential field handling"
    )]
    pub(crate) fn parse_supervisor_decl(
        &mut self,
        visibility: Visibility,
    ) -> Option<SupervisorDecl> {
        let name = self.expect_ident()?;
        let type_params = if self.eat(&Token::Less) {
            self.parse_type_params()?
        } else {
            Vec::new()
        };

        // Optional construction-time config params: `supervisor App(config: T)`.
        // Child init-arg exprs may reference these, so a child's init value can
        // derive from runtime config.
        let params = if self.eat(&Token::LeftParen) {
            let params = self.parse_params();
            self.expect(&Token::RightParen)?;
            params
        } else {
            Vec::new()
        };

        self.expect(&Token::LeftBrace)?;

        let mut strategy = None;
        let mut intensity = None;
        let mut backoff = None;
        let mut children = Vec::new();
        let mut methods = Vec::new();

        while !self.at_end() && self.peek() != Some(&Token::RightBrace) {
            let mut doc_comment = self.collect_doc_comments();
            let attributes = self.parse_attributes();
            if doc_comment.is_none() {
                doc_comment = self.collect_doc_comments();
            }
            if self.peek() == Some(&Token::Fn) {
                self.validate_attributes_for(&attributes, AttrPosition::SupervisorMemberFn);
                let start = self.peek_span().start;
                self.advance();
                let mut method =
                    self.parse_function(start, false, Visibility::Private, attributes)?;
                method.doc_comment = doc_comment;
                methods.push(method);
                self.refuse_mark_after_body();
                continue;
            }
            self.validate_attributes_for(&attributes, AttrPosition::Unsupported);
            match self.peek() {
                Some(Token::Strategy) => {
                    if strategy.is_some() {
                        self.error("duplicate supervisor `strategy:` field".into());
                    }
                    self.advance();
                    self.expect(&Token::Colon)?;
                    strategy = match self.peek() {
                        Some(Token::OneForOne) => {
                            self.advance();
                            Some(SupervisorStrategy::OneForOne)
                        }
                        Some(Token::OneForAll) => {
                            self.advance();
                            Some(SupervisorStrategy::OneForAll)
                        }
                        Some(Token::RestForOne) => {
                            self.advance();
                            Some(SupervisorStrategy::RestForOne)
                        }
                        Some(Token::SimpleOneForOne) => {
                            self.error_at_with_kind_and_hint(
                                "the `simple_one_for_one` strategy is retired".into(),
                                self.peek_span(),
                                "use `one_for_one` and declare a `children` set",
                                ParseDiagnosticKind::SupervisorPoolRetired,
                            );
                            self.advance();
                            None
                        }
                        _ => {
                            self.refuse_policy_word(
                                "strategy",
                                "`one_for_one`, `one_for_all` or `rest_for_one`",
                            );
                            None
                        }
                    };
                    self.expect_member_terminator("field");
                }
                // `intensity: N within <duration>` — the restart-budget contract.
                // Fuses the legacy `max_restarts:` + `window:` fields. `within`
                // is a contextual keyword (a plain identifier outside this body).
                Some(Token::Identifier(s)) if *s == "intensity" => {
                    if intensity.is_some() {
                        self.error("duplicate supervisor `intensity:` field".into());
                    }
                    self.advance_contextual_keyword();
                    self.expect(&Token::Colon)?;
                    let restarts = self.parse_expr()?;
                    if self.peek() == Some(&Token::Identifier("within")) {
                        self.advance_contextual_keyword();
                    } else {
                        self.error_with_hint(
                            "supervisor `intensity:` requires `within <duration>`".into(),
                            "write `intensity: 5 within 60s`",
                        );
                    }
                    let window = self.parse_expr()?;
                    if let Expr::Literal(Literal::Integer { value, .. }) = window.0 {
                        self.error_at_with_hint(
                            "supervisor `intensity:` window requires a duration".into(),
                            window.1.clone(),
                            format!("write `{value}s` or add another duration unit"),
                        );
                    }
                    intensity = Some(Box::new(Intensity { restarts, window }));
                    self.expect_member_terminator("field");
                }
                // Legacy `max_restarts:` / `window:` fields — removed in the
                // flat-reliability-fields cutover. Emit a migration diagnostic
                // naming the new `intensity:` form, then skip the field.
                Some(Token::Identifier(s)) if *s == "max_restarts" || *s == "window" => {
                    let field = (*s).to_string();
                    self.error_with_hint(
                        format!(
                            "supervisor field `{field}:` was replaced by the fused \
                             `intensity: N within <duration>` field"
                        ),
                        "write `intensity: <max_restarts> within <window>s`, \
                         e.g. `intensity: 5 within 60s`",
                    );
                    self.advance();
                    self.expect(&Token::Colon)?;
                    // Skip the value up to the field terminator for recovery.
                    while !self.at_end()
                        && !matches!(
                            self.peek(),
                            Some(Token::Semicolon | Token::Comma | Token::RightBrace)
                        )
                    {
                        self.advance();
                    }
                    self.expect_member_terminator("field");
                }
                Some(Token::Identifier("backoff")) => {
                    let start = self.peek_span().start;
                    self.advance_contextual_keyword();
                    self.expect(&Token::Colon)?;
                    let value = self.parse_expr()?;
                    if backoff.is_some() {
                        self.error_at(
                            "duplicate supervisor `backoff:` field".into(),
                            start..value.1.end,
                        );
                    }
                    backoff = Some(value);
                    self.expect_member_terminator("field");
                }
                Some(Token::Child | Token::Identifier("children" | "pool")) => {
                    let keyword = self.peek_span();
                    let child_start = keyword.start;
                    let retired = self.peek() == Some(&Token::Identifier("pool"));
                    let kind = if self.eat(&Token::Child) {
                        ChildKind::Static
                    } else {
                        if retired {
                            self.error_at_with_kind_and_hint(
                                "the `pool` declaration is retired".into(),
                                keyword.clone(),
                                "use `children name: Actor { ... } count: N restart: permanent;`",
                                ParseDiagnosticKind::SupervisorPoolRetired,
                            );
                            self.advance();
                        } else {
                            self.advance_contextual_keyword();
                        }
                        ChildKind::Set
                    };
                    let child_name = self.expect_ident()?;
                    self.expect(&Token::Colon)?;
                    // Child type position accepts the module-qualified dotted
                    // form (`child a: bank.Account(...)`), matching spawn and
                    // method-call qualification. The dotted string is the
                    // actor's qualified identity downstream (checker
                    // `type_defs["bank.Account"]`, MIR layout key); a bare
                    // name stays the root/local identity.
                    let actor_type = self.parse_syntactic_path()?;
                    let type_args = if self.eat(&Token::Less) {
                        self.parse_type_args()?
                    } else {
                        Vec::new()
                    };

                    let has_template = self.peek() == Some(&Token::LeftBrace);
                    let (args, arg_labels) = self.parse_construction_keys(
                        child_start,
                        ParseDiagnosticKind::LegacyChildArgs,
                        kind == ChildKind::Set,
                    )?;

                    // A supervisor child accepts restart policy only through the
                    // `restart: <policy>` clause.
                    if matches!(
                        self.peek(),
                        Some(Token::Permanent | Token::Transient | Token::Temporary)
                    ) {
                        self.error_with_hint(
                            "bare restart keyword on a supervisor child was removed; \
                             use the `restart:` clause"
                                .to_string(),
                            "write `restart: permanent` (or `transient` / `temporary`)",
                        );
                        self.advance();
                    }
                    // `with restart:` is not a valid supervisor-child clause;
                    // use `restart:` directly.
                    if matches!(self.peek(), Some(Token::Identifier(s)) if *s == "with") {
                        self.error_with_hint(
                            "the `with restart:` form was removed; \
                             use the `restart:` clause directly"
                                .to_string(),
                            "drop `with` and write `restart: <policy>`",
                        );
                        self.advance(); // consume `with`
                    }

                    // Per-child suffix clauses, accepted in any order:
                    //   restart: permanent | transient | temporary
                    //   stop: <duration>
                    //   backoff: <std.restart.Backoff>
                    //   wired_to: { param: sibling, bare_sibling }
                    //   count: <expr> and max: <expr> (sets only)
                    let mut restart: Option<RestartPolicy> = None;
                    let mut count = None;
                    let mut max = None;
                    let mut stop: Option<StopBound> = None;
                    let mut child_backoff: Option<Spanned<Expr>> = None;
                    let mut wired_to: Option<Vec<(String, String)>> = None;
                    let mut wired_labels = Vec::new();
                    let mut seen_wired_to = false;
                    let mut clause_order = Vec::new();
                    loop {
                        let clause = match self.peek() {
                            Some(Token::Restart) => Some(ChildClause::Restart),
                            Some(Token::Identifier("backoff")) => Some(ChildClause::Backoff),
                            Some(Token::Identifier("stop")) => Some(ChildClause::Stop),
                            Some(Token::Identifier("wired_to")) => Some(ChildClause::WiredTo),
                            Some(Token::Identifier("count")) => Some(ChildClause::Count),
                            Some(Token::Identifier("max")) => Some(ChildClause::Max),
                            _ => None,
                        };
                        if let Some(clause) = clause {
                            if !clause_order.contains(&clause) {
                                clause_order.push(clause);
                            }
                        }
                        match self.peek() {
                            // `restart: <policy>` clause (the only restart spelling).
                            Some(Token::Restart) => {
                                if restart.is_some() {
                                    self.error(
                                        "duplicate supervisor child `restart:` clause".into(),
                                    );
                                }
                                self.advance();
                                self.expect(&Token::Colon)?;
                                restart = match self.peek() {
                                    Some(Token::Permanent) => {
                                        self.advance();
                                        Some(RestartPolicy::Permanent)
                                    }
                                    Some(Token::Transient) => {
                                        self.advance();
                                        Some(RestartPolicy::Transient)
                                    }
                                    Some(Token::Temporary) => {
                                        self.advance();
                                        Some(RestartPolicy::Temporary)
                                    }
                                    _ => {
                                        self.refuse_policy_word(
                                            "restart",
                                            "`permanent`, `transient` or `temporary`",
                                        );
                                        None
                                    }
                                };
                            }
                            Some(Token::Identifier(s)) if *s == "stop" => {
                                let clause_start = self.peek_span().start;
                                self.advance_contextual_keyword();
                                self.expect(&Token::Colon)?;
                                let value = match self.peek() {
                                    Some(Token::Integer(n))
                                        if matches!(
                                            self.peek_at(self.pos + 1),
                                            None | Some(
                                                Token::Comma
                                                    | Token::Semicolon
                                                    | Token::RightBrace
                                                    | Token::Restart
                                                    | Token::Identifier(
                                                        "backoff"
                                                            | "stop"
                                                            | "wired_to"
                                                            | "count"
                                                            | "max"
                                                    )
                                            )
                                        ) =>
                                    {
                                        let n = n.to_string();
                                        self.error_with_hint(
                                            format!(
                                                "supervisor child `stop:` needs a duration, \
                                                 not a bare integer `{n}`"
                                            ),
                                            format!("write `{n}s` (or another unit: {n}ms, {n}m)"),
                                        );
                                        self.advance();
                                        None
                                    }
                                    Some(Token::Comma | Token::Semicolon | Token::RightBrace)
                                    | None => {
                                        self.error_with_hint(
                                            "supervisor child `stop:` requires a duration"
                                                .to_string(),
                                            "write `stop: 30s`, `stop: 0s` to terminate at once, \
                                             or `stop: none` for no limit",
                                        );
                                        None
                                    }
                                    // `none` is contextual here: the stop hook
                                    // may take as long as it needs. It stays an
                                    // identifier, so a value of that name in
                                    // scope is still the bound.
                                    Some(Token::Identifier("none")) => {
                                        let word_end = self.peek_span().end;
                                        self.parse_expr().map(|expr| {
                                            if matches!(expr.0, Expr::Ident(_))
                                                && expr.1.end == word_end
                                            {
                                                StopBound::Unbounded(expr)
                                            } else {
                                                StopBound::Within(expr)
                                            }
                                        })
                                    }
                                    _ => self.parse_expr().map(StopBound::Within),
                                };
                                if stop.is_some() {
                                    self.error_at(
                                        "duplicate supervisor child `stop:` clause".to_string(),
                                        clause_start..self.last_token_end,
                                    );
                                }
                                stop = value;
                            }
                            // `backoff: <policy>` replaces the supervisor's
                            // restart delay for this child alone.
                            Some(Token::Identifier("backoff")) => {
                                let clause_start = self.peek_span().start;
                                self.advance_contextual_keyword();
                                self.expect(&Token::Colon)?;
                                let value = self.parse_expr()?;
                                if child_backoff.is_some() {
                                    self.error_at(
                                        "duplicate supervisor child `backoff:` clause".to_string(),
                                        clause_start..value.1.end,
                                    );
                                }
                                child_backoff = Some(value);
                            }
                            // `wired_to: { key: sibling, bare_sibling }` clause.
                            Some(Token::Identifier(s)) if *s == "wired_to" => {
                                if seen_wired_to {
                                    self.error(
                                        "duplicate supervisor child `wired_to:` clause".to_string(),
                                    );
                                }
                                seen_wired_to = true;
                                self.advance_contextual_keyword(); // `wired_to`
                                self.expect(&Token::Colon)?;
                                self.expect(&Token::LeftBrace)?;
                                let mut map: Vec<(String, String)> = Vec::new();
                                while !self.at_end() && self.peek() != Some(&Token::RightBrace) {
                                    let (key, span) = self.expect_ident_spanned()?;
                                    let key = key.to_string();
                                    let shorthand = !self.eat(&Token::Colon);
                                    let value = if shorthand {
                                        key.clone()
                                    } else {
                                        self.expect_ident()?.to_string()
                                    };
                                    wired_labels.push(FieldLabel { span, shorthand });
                                    let repeated = map.iter().any(|(seen, _)| *seen == key);
                                    map.push((key.clone(), value));
                                    if repeated {
                                        self.error(format!(
                                            "duplicate supervisor wiring key `{key}`"
                                        ));
                                    }
                                    if !self.eat(&Token::Comma) {
                                        break;
                                    }
                                }
                                self.expect(&Token::RightBrace)?;
                                wired_to = if map.is_empty() { None } else { Some(map) };
                            }
                            Some(Token::Identifier(word @ ("count" | "max"))) => {
                                let word = *word;
                                let at = self.peek_span();
                                self.advance_contextual_keyword();
                                self.expect(&Token::Colon)?;
                                let size = self.parse_expr()?;
                                let clause = if word == "count" {
                                    &mut count
                                } else {
                                    &mut max
                                };
                                if kind == ChildKind::Static {
                                    self.error_at_with_hint(
                                        format!("`{word}:` is only valid on a `children` set"),
                                        at,
                                        "declare a set with `children` or drop the size clause",
                                    );
                                } else if clause.replace(size).is_some() {
                                    self.error_at(
                                        format!("duplicate supervisor child `{word}:` clause"),
                                        at,
                                    );
                                }
                            }
                            _ => break,
                        }
                    }

                    if !retired && kind == ChildKind::Set && has_template && count.is_none() {
                        self.error_at_with_kind_and_hint(
                            "a `children` key template needs a `count:` clause".into(),
                            keyword,
                            "add `count: N` or omit the template for an empty set",
                            ParseDiagnosticKind::SupervisorSetTemplate,
                        );
                    }
                    self.expect_member_terminator("field");
                    children.push(ChildSpec {
                        name: child_name,
                        actor_type,
                        type_args,
                        has_template,
                        args,
                        arg_labels,
                        restart,
                        wired_to,
                        wired_labels,
                        clause_order,
                        kind,
                        max,
                        stop,
                        backoff: child_backoff,
                        count,
                        span: child_start..self.last_token_end,
                    });
                }
                _ => {
                    let found = self.found_text();
                    self.error_unexpected_token("a supervisor field", found);
                    self.advance();
                    // skip to next comma or closing brace
                    while self.peek() != Some(&Token::Comma)
                        && self.peek() != Some(&Token::RightBrace)
                        && self.peek().is_some()
                    {
                        self.advance();
                    }
                }
            }
        }

        self.close_body()?;

        Some(SupervisorDecl {
            visibility,
            name,
            type_params,
            params,
            strategy,
            intensity,
            backoff,
            children,
            methods,
        })
    }
}
