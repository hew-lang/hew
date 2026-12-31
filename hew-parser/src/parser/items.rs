//! Top-level item parsing: programs, functions, structs/enums, records,
//! traits, impls, extern blocks, imports, and constants.

#[allow(
    clippy::wildcard_imports,
    reason = "grammar-area submodules share the parent parser namespace via the split"
)]
use super::*;

/// Identifiers [`Parser::foreign_keyword_redirect`] recognizes as
/// foreign-language keywords at item position (`struct`, `class`, bare
/// `wire`, and friends). [`Parser::top_level_attr_position`] skips
/// closed-table validation ahead of these — the redirect emits its own
/// targeted diagnostic and never constructs an item.
const FOREIGN_KEYWORD_IDENTS: &[&str] = &[
    "record", "struct", "class", "object", "func", "function", "def", "sub", "proc", "method",
    "protocol", "wire", "foreign",
];

impl Parser<'_> {
    // ── Program and Items ──
    pub fn parse_program(&mut self) -> Program {
        self.parse_program_with_attributes(true)
    }

    pub(crate) fn parse_program_with_attributes(&mut self, expand_attributes: bool) -> Program {
        let mut items = Vec::new();

        // Collect inner doc comments (`//!`) at the start of the file
        let module_doc = self.collect_inner_doc_comments();

        while !self.at_end() {
            // Skip any inner doc comments that appear between items
            while matches!(self.peek(), Some(Token::InnerDocComment(_))) {
                self.advance();
            }
            if self.at_end() {
                break;
            }
            let item_pos = self.pos;
            if let Some(item) = self.parse_item() {
                match item {
                    (Item::Macro(declaration), span) if self.expander.is_some() => {
                        let expander =
                            Rc::clone(self.expander.as_ref().expect("expander is present"));
                        if let Err(message) = expander.borrow_mut().declare(
                            &declaration,
                            span.clone(),
                            &self.macro_source,
                        ) {
                            self.error_at(message, span);
                        };
                    }
                    (Item::MacroCall(call), _) if self.expander.is_some() => {
                        if let Some(expanded) = self.expand_macro_items(&call) {
                            items.extend(expanded);
                        }
                    }
                    (Item::Function(function), _)
                        if expand_attributes
                            && self.expander.is_some()
                            && function.attributes.iter().any(|attr| {
                                !super::attributes::is_builtin_attribute(&attr.name)
                            }) =>
                    {
                        items.extend(self.expand_function_attributes(function));
                    }
                    item => items.push(item),
                }
            } else {
                // Skip past the failed item to the next top-level boundary so
                // a single bad declaration (e.g. a reserved keyword used as a
                // name) does not cascade into one error per remaining token.
                self.skip_to_top_level_item_boundary();
                self.note_recovered_from(self.token_start(item_pos));
            }
        }

        Program {
            expansions: crate::macro_syntax::ExpansionMap::default(),
            items,
            module_doc,
            module_graph: None,
        }
    }

    /// Parse zero or more `#[name]` or `#[name(arg1, arg2)]` attributes.
    #[allow(
        clippy::too_many_lines,
        reason = "attribute token forms and error recovery share one parsing loop"
    )]
    pub(crate) fn parse_attributes(&mut self) -> Vec<Attribute> {
        let mut attrs = Vec::new();
        while self.peek() == Some(&Token::HashBracket) {
            let start = self.peek_span().start;
            self.advance(); // consume `#[`
            let Some(first) = self.expect_ident_spanned() else {
                break;
            };
            let mut segments = vec![first];
            while self.eat(&Token::Dot) {
                let Some(segment) = self.expect_ident_spanned() else {
                    break;
                };
                segments.push(segment);
            }
            let name = segments
                .iter()
                .map(|(ident, _)| ident.to_string())
                .collect::<Vec<_>>()
                .join(".");
            if !super::attributes::is_builtin_attribute(&name) {
                use crate::macro_syntax::{Delimiter, MacroCall, TokenTree};
                let input = if self.peek() == Some(&Token::LeftParen) {
                    let Some(input) = self.parse_token_tree(Delimiter::Parenthesis) else {
                        break;
                    };
                    input
                } else {
                    TokenTree::Group {
                        delimiter: Delimiter::Parenthesis,
                        span: self.peek_span(),
                        children: Vec::new(),
                        leading: String::new(),
                        closing: String::new(),
                    }
                };
                let Some(end) = self.expect(&Token::RightBracket) else {
                    break;
                };
                attrs.push(Attribute {
                    name,
                    args: vec![AttributeArg::Tokens(MacroCall {
                        path: Path { segments },
                        input,
                    })],
                    span: start..end.end,
                });
                continue;
            }
            let mut args = Vec::new();
            let errors_before_arguments = self.errors.len();
            let mut argument_count = 0;
            let mut quoted_arguments = true;
            if self.eat(&Token::LeftParen) {
                while self.peek() != Some(&Token::RightParen) && !self.at_end() {
                    argument_count += 1;
                    quoted_arguments &=
                        matches!(self.peek(), Some(Token::StringLit(_) | Token::RawString(_)));
                    if name == "blocking_on" && !self.peek().is_some_and(Self::is_ident_token) {
                        self.error("expected a parameter name in `#[blocking_on]` [E_BLOCKING_ON_SIGNATURE]".into());
                    }
                    if self.peek().is_some_and(|tok| Self::is_ident_token(tok)) {
                        // Safe to call: we know the token is identifier-like
                        let key = self.expect_word();
                        if name == "blocking_on" && self.eat(&Token::Colon) {
                            if self.peek().is_some_and(Self::is_ident_token) {
                                args.push(AttributeArg::KeyValue {
                                    key,
                                    value: self.expect_word(),
                                });
                            } else {
                                self.error(
                                    "expected an interrupt function name [E_BLOCKING_ON_SIGNATURE]"
                                        .into(),
                                );
                                if !matches!(
                                    self.peek(),
                                    None | Some(Token::RightParen | Token::Comma)
                                ) {
                                    self.advance();
                                }
                            }
                        } else if self.eat(&Token::Equal) {
                            if name == "blocking_on" {
                                self.error(
                                    "write `interrupt: hook` [E_BLOCKING_ON_SIGNATURE]".into(),
                                );
                            }
                            if name == "wire"
                                && key == "owner"
                                && !matches!(
                                    self.peek(),
                                    Some(Token::StringLit(_) | Token::RawString(_))
                                )
                            {
                                self.error_at_with_kind_and_hint(
                                    "wire owner must be a string literal".into(),
                                    self.peek_span(),
                                    r#"use #[wire(owner = "module.Worker")]"#,
                                    ParseDiagnosticKind::AttributeArgument,
                                );
                            }
                            let value = if self.peek().is_some_and(|tok| Self::is_ident_token(tok))
                            {
                                Some(self.expect_word())
                            } else if let Some(val) = self.peek_string_value() {
                                self.advance();
                                Some(val)
                            } else if let Some(Token::Integer(n)) = self.peek() {
                                let val = n.to_string();
                                self.advance();
                                Some(val)
                            } else {
                                let span = self.peek_span();
                                let found = match self.peek() {
                                    Some(Token::Comma | Token::RightParen) | None => {
                                        "missing value".to_string()
                                    }
                                    Some(tok) => format!("unexpected {tok}"),
                                };
                                self.error_at_with_hint(
                                    format!("invalid value for attribute `{key}`: {found}"),
                                    span,
                                    "expected identifier, string literal, or integer literal",
                                );
                                if self.peek().is_some_and(|tok| {
                                    !matches!(tok, Token::Comma | Token::RightParen)
                                }) {
                                    self.advance();
                                }
                                None
                            };
                            if let Some(value) = value {
                                args.push(AttributeArg::KeyValue { key, value });
                            }
                        } else {
                            args.push(AttributeArg::Positional(key));
                        }
                    } else if let Some(val) = self.peek_string_value() {
                        self.advance();
                        args.push(AttributeArg::Positional(val));
                    } else if let Some(Token::Duration(s)) = self.peek() {
                        let s = s.to_string();
                        self.advance();
                        if let Some(nanos) = parse_duration_literal(&s) {
                            args.push(AttributeArg::Duration(nanos));
                        } else {
                            self.error(format!("invalid duration literal: {s}"));
                        }
                    } else if let Some(Token::Integer(n)) = self.peek() {
                        // Bare integer positional, e.g. `#[max_heap(1024)]`.
                        let n_str = n.to_string();
                        self.advance();
                        args.push(AttributeArg::Positional(n_str));
                        // Consume an immediately following identifier as a unit suffix
                        // (no comma required), e.g. `#[max_heap(1 kb)]`.  Only ident
                        // tokens are valid unit suffixes; anything else is left for the
                        // outer loop's comma-or-break check.
                        if self.peek().is_some_and(|tok| {
                            Self::is_ident_token(tok)
                                && !matches!(tok, Token::RightParen | Token::Comma)
                        }) {
                            let unit = self.expect_word();
                            args.push(AttributeArg::Positional(unit));
                        }
                    } else {
                        break;
                    }
                    if !self.eat(&Token::Comma) {
                        break;
                    }
                }
                let _ = self.expect(&Token::RightParen);
            }
            let end = self
                .expect(&Token::RightBracket)
                .map_or_else(|| self.peek_span().start, |span| span.end);
            let attr = Attribute {
                name,
                args,
                span: start..end,
            };
            if self.errors.len() == errors_before_arguments {
                self.validate_attribute_arguments(&attr, argument_count, quoted_arguments);
                self.validate_authority_attribute_shape(&attr);
            }
            attrs.push(attr);
        }
        attrs
    }

    fn validate_authority_attribute_shape(&mut self, attr: &Attribute) {
        match attr.name.as_str() {
            "lang_item" | "intrinsic" if !matches!(attr.args.as_slice(), [AttributeArg::Positional(value)] if !value.is_empty()) =>
            {
                self.error_at(
                    format!(
                        "`#[{}]` requires exactly one string key, for example \
                         `#[{}(\"key\")]`",
                        attr.name, attr.name
                    ),
                    attr.span.clone(),
                );
            }
            _ => {}
        }
    }

    /// Parse a visibility modifier.
    ///
    /// Recognizes two standalone-keyword forms:
    /// - `pub`     → [`Visibility::Pub`]
    /// - `package` → [`Visibility::Package`]
    ///
    /// Must be called when the current token is `Token::Pub` or `Token::Package`.
    pub(crate) fn parse_visibility(&mut self) -> Visibility {
        if self.eat(&Token::Package) {
            Visibility::Package
        } else {
            assert!(self.eat(&Token::Pub));
            Visibility::Pub
        }
    }

    /// Parse a function declaration with an optional `gen` modifier.
    /// The current token must be `fn` or `gen`.
    #[expect(clippy::ref_option, reason = "avoids cloning option contents")]
    pub(crate) fn parse_fn_with_modifiers(
        &mut self,
        vis: Visibility,
        attrs: Vec<Attribute>,
        doc_comment: &Option<String>,
    ) -> Option<Item> {
        let (fn_start, is_gen) = match self.peek() {
            Some(Token::Fn) => {
                let fn_start = self.peek_span().start;
                self.advance();
                (fn_start, false)
            }
            Some(Token::Gen) => {
                self.advance();
                let fn_start = self.peek_span().start;
                if !self.eat(&Token::Fn) {
                    self.error("expected 'fn' after 'gen'".to_string());
                    return None;
                }
                (fn_start, true)
            }
            _ => unreachable!("parse_fn_with_modifiers called without fn/gen"),
        };
        let mut f = self.parse_function(fn_start, is_gen, vis, attrs)?;
        f.doc_comment.clone_from(doc_comment);
        Some(Item::Function(f))
    }

    /// Redirect a foreign-language keyword found where an item was expected
    /// to the matching Hew construct, with an actionable hint. Shared by the
    /// bare-item path and the post-visibility-modifier path so both give the
    /// same targeted hint instead of a generic "expected item" error.
    ///
    /// Returns `true` (and has already emitted a diagnostic) when `id` is a
    /// recognized foreign keyword; `false` when the caller should fall
    /// through to its own generic diagnostic.
    fn foreign_keyword_redirect(&mut self, id: &str, has_wire_attr: bool) -> bool {
        match id {
            "struct" | "record" => {
                let hint = if has_wire_attr {
                    "write `#[wire] type Name { ... }`"
                } else {
                    "write `type Name { ... }`"
                };
                self.error_with_hint(format!("unexpected `{id}`"), hint);
                true
            }
            "class" | "object" => {
                self.error_with_hint(
                    format!("Hew has no `{id}`"),
                    "write `type Name { ... }` for data with methods in an `impl`, or `actor Name { ... }` for state that runs on its own",
                );
                true
            }
            "func" | "function" | "def" | "sub" | "proc" | "method" => {
                self.error_with_hint(
                    format!("Hew declares a function with `fn`, not `{id}`"),
                    "write `fn name(value: Type) -> Type { ... }`",
                );
                true
            }
            "protocol" => {
                self.error_with_hint(
                    format!("Hew has no `{id}`"),
                    "use `interface Name { ... }` for actor messages or `trait Name { ... }` for methods",
                );
                true
            }
            "wire" => {
                self.error_with_hint(
                    "unexpected `wire`".to_string(),
                    "use the `#[wire]` attribute: `#[wire] type Name { ... }` or `#[wire] enum Name { ... }`",
                );
                true
            }
            "foreign" => {
                self.error_with_hint("unexpected `foreign`".to_string(), "use `extern`");
                true
            }
            _ => false,
        }
    }

    /// Determine which [`AttrPosition`] the leading attributes just parsed by
    /// [`Self::parse_item`] belong to, without consuming any tokens.
    ///
    /// This is a lookahead over the same token shapes [`Self::parse_item`]'s
    /// own dispatch match reads: an optional `pub`/`package` visibility
    /// modifier, then the keyword (or lookahead-disambiguated `type` form)
    /// that decides what item this becomes. Item forms with no legal
    /// top-level attribute position (`const`, `import`, `supervisor`,
    /// type aliases, tuple-form records, `impl` blocks, `extern`
    /// blocks) resolve to [`AttrPosition::Unsupported`], which the closed
    /// table lists no attribute for.
    ///
    /// Returns `None` when the upcoming token is one [`Self::foreign_keyword_redirect`]
    /// recognizes (`struct`, `class`, `func`, bare `wire`, `foreign`, and
    /// friends): these paths never construct an item — they
    /// emit their own targeted diagnostic (e.g. "write `#[wire] type Name {
    /// .. }` instead") and return `None` from [`Self::parse_item`] — so the
    /// closed table stays silent rather than layering `E_UNKNOWN_ATTRIBUTE`
    /// on top of that guidance.
    fn top_level_attr_position(&self) -> Option<AttrPosition> {
        let target_pos = if matches!(self.peek(), Some(Token::Pub | Token::Package)) {
            self.pos + 1
        } else {
            self.pos
        };

        match self.peek_at(target_pos) {
            Some(Token::Fn | Token::Gen) => Some(AttrPosition::FreeFn),
            Some(Token::Enum | Token::Indirect) => Some(AttrPosition::EnumDecl),
            Some(Token::Type)
                if !self.is_type_alias_lookahead_at(target_pos)
                    && !self.is_tuple_type_lookahead_at(target_pos) =>
            {
                Some(AttrPosition::TypeDecl)
            }
            Some(Token::Trait) => Some(AttrPosition::TraitDecl),
            Some(Token::Actor) => Some(AttrPosition::ActorDecl),
            Some(Token::Identifier("interface")) => Some(AttrPosition::InterfaceDecl),
            Some(Token::Machine) => Some(AttrPosition::MachineDecl),
            Some(Token::Identifier(id)) if FOREIGN_KEYWORD_IDENTS.contains(id) => None,
            // `type` alias/tuple-record forms, `const`, `import`,
            // `supervisor`, `impl`, `extern`, and anything else:
            // no attribute is legal on these item forms.
            _ => Some(AttrPosition::Unsupported),
        }
    }

    /// Expansion handles imports and macro declarations before it resolves
    /// attributes, so no attribute macro can apply to them.
    fn refuse_attribute_macros_before_expansion(&mut self, attrs: &[Attribute]) {
        let declaration = match self.peek() {
            Some(Token::Pub | Token::Package) => self.peek_at(self.pos + 1),
            token => token,
        };
        if !matches!(declaration, Some(Token::Import | Token::Macro)) {
            return;
        }
        for attr in attrs {
            if !super::attributes::is_builtin_attribute(&attr.name) {
                let message = format!("E_UNKNOWN_ATTRIBUTE: unknown attribute `#[{}]`", attr.name);
                self.attribute_expansion_error(attr, message);
            }
        }
    }

    #[expect(clippy::too_many_lines, reason = "parser function with many branches")]
    pub(crate) fn parse_item(&mut self) -> Option<Spanned<Item>> {
        // Collect any outer doc comments (`///`) and attributes before this item.
        // Support both orderings: `/// docs #[attr]` and `#[attr] /// docs`.
        let mut doc_comment = self.collect_doc_comments();
        let attrs = self.parse_attributes();
        if doc_comment.is_none() {
            doc_comment = self.collect_doc_comments();
        }
        self.refuse_foreign_item_keyword();
        let start = self.peek_span().start;
        // Pre-compute attribute span before attrs is moved into the item.
        let attr_start = attrs.first().map(|a| a.span.start);
        let has_wire_attr = attrs.iter().any(|a| a.name == "wire");

        // Validate every leading attribute against the closed table for the
        // item kind about to be dispatched, before dispatch, so every
        // visibility form (`pub`, `package`, private) receives the same
        // source-spanned, fail-closed `E_UNKNOWN_ATTRIBUTE` diagnostic. This
        // is a lookahead only — no tokens are consumed.
        if let Some(item_attr_position) = self.top_level_attr_position() {
            self.validate_attributes_for(&attrs, item_attr_position);
            self.refuse_attribute_macros_before_expansion(&attrs);
        }
        // `attrs` is moved into the fn/type dispatch arms below; `#[max_heap]`
        // is wired onto the resulting `Item::Actor` post-dispatch, so its
        // value (if present) is captured here as an owned clone.
        let max_heap_attr = attrs.iter().find(|a| a.name == "max_heap").cloned();
        let is_confined = attrs.iter().any(|a| a.name == "confined");
        let is_background = attrs.iter().any(|a| a.name == "background");

        let item = match self.peek() {
            Some(Token::Macro) => Item::Macro(self.parse_macro_decl(Visibility::Private)?),
            Some(Token::Identifier(_)) if self.is_macro_call() => {
                Item::MacroCall(self.parse_macro_call()?)
            }
            Some(Token::Import) => {
                self.advance();
                Item::Import(self.parse_import()?)
            }
            Some(Token::Const) => {
                self.advance();
                Item::Const(self.parse_const_decl(Visibility::Private, doc_comment)?)
            }
            Some(Token::Pub | Token::Package) => {
                let vis = self.parse_visibility();
                match self.peek() {
                    Some(Token::Macro) => Item::Macro(self.parse_macro_decl(vis)?),
                    Some(Token::Fn | Token::Gen) => {
                        self.parse_fn_with_modifiers(vis, attrs, &doc_comment)?
                    }
                    Some(Token::Indirect) => {
                        let mut t = self.parse_indirect_enum(vis, &attrs)?;
                        t.doc_comment = doc_comment;
                        Item::TypeDecl(t)
                    }
                    Some(Token::Enum) if attrs.iter().any(|a| a.name == "wire") => {
                        let mut t = self.parse_wire_enum(&attrs, vis)?;
                        t.doc_comment = doc_comment;
                        Item::TypeDecl(t)
                    }
                    Some(Token::Enum) => {
                        let mut t = self.parse_struct_or_enum(vis, &attrs)?;
                        t.doc_comment = doc_comment;
                        Item::TypeDecl(t)
                    }
                    Some(Token::Type) => {
                        if self.is_type_alias_lookahead() {
                            Item::TypeAlias(self.parse_type_alias(vis, doc_comment)?)
                        } else if self.is_tuple_type_lookahead() {
                            let mut r = self.parse_record_decl(vis)?;
                            r.doc_comment = doc_comment;
                            Item::Record(r)
                        } else if has_wire_attr {
                            let mut t = self.parse_wire_struct(&attrs, vis)?;
                            t.doc_comment = doc_comment;
                            Item::TypeDecl(t)
                        } else {
                            let mut t = self.parse_struct_or_enum(vis, &attrs)?;
                            t.doc_comment = doc_comment;
                            Item::TypeDecl(t)
                        }
                    }
                    Some(Token::Trait) => {
                        self.advance();
                        let mut t = self.parse_trait_decl(vis, &attrs)?;
                        t.doc_comment = doc_comment;
                        Item::Trait(t)
                    }
                    Some(Token::Actor | Token::Identifier("interface")) => {
                        let mut a = self.parse_actor_decl(vis, &attrs)?;
                        a.doc_comment = doc_comment;
                        Item::Actor(a)
                    }
                    Some(Token::Supervisor) => {
                        self.advance();
                        Item::Supervisor(self.parse_supervisor_decl(vis)?)
                    }
                    Some(Token::Machine) => {
                        self.advance();
                        Item::Machine(self.parse_machine_decl(vis, &attrs)?)
                    }
                    Some(Token::Const) => {
                        self.advance();
                        Item::Const(self.parse_const_decl(vis, doc_comment)?)
                    }
                    _ => {
                        if let Some(Token::Identifier(id)) = self.peek() {
                            let id = *id;
                            if self.foreign_keyword_redirect(id, has_wire_attr) {
                                return None;
                            }
                        }
                        self.error(
                            "invalid item after visibility modifier (expected fn, type, trait, actor, interface, machine, supervisor, enum, indirect, or const)".to_string(),
                        );
                        return None;
                    }
                }
            }
            Some(Token::Fn | Token::Gen) => {
                self.parse_fn_with_modifiers(Visibility::Private, attrs, &doc_comment)?
            }
            Some(Token::Indirect) => {
                let mut t = self.parse_indirect_enum(Visibility::Private, &attrs)?;
                t.doc_comment = doc_comment;
                Item::TypeDecl(t)
            }
            Some(Token::Enum) if attrs.iter().any(|a| a.name == "wire") => {
                let mut t = self.parse_wire_enum(&attrs, Visibility::Private)?;
                t.doc_comment = doc_comment;
                Item::TypeDecl(t)
            }
            Some(Token::Enum) => {
                let mut t = self.parse_struct_or_enum(Visibility::Private, &attrs)?;
                t.doc_comment = doc_comment;
                Item::TypeDecl(t)
            }
            Some(Token::Type) => {
                if self.is_type_alias_lookahead() {
                    Item::TypeAlias(self.parse_type_alias(Visibility::Private, doc_comment)?)
                } else if self.is_tuple_type_lookahead() {
                    let mut r = self.parse_record_decl(Visibility::Private)?;
                    r.doc_comment = doc_comment;
                    Item::Record(r)
                } else if has_wire_attr {
                    let mut t = self.parse_wire_struct(&attrs, Visibility::Private)?;
                    t.doc_comment = doc_comment;
                    Item::TypeDecl(t)
                } else {
                    let mut t = self.parse_struct_or_enum(Visibility::Private, &attrs)?;
                    t.doc_comment = doc_comment;
                    Item::TypeDecl(t)
                }
            }
            Some(Token::Trait) => {
                self.advance();
                let mut t = self.parse_trait_decl(Visibility::Private, &attrs)?;
                t.doc_comment = doc_comment;
                Item::Trait(t)
            }
            Some(Token::Impl) => {
                self.advance();
                let mut i = self.parse_impl_decl()?;
                i.doc_comment = doc_comment;
                Item::Impl(i)
            }
            Some(Token::Actor | Token::Identifier("interface")) => {
                let mut a = self.parse_actor_decl(Visibility::Private, &attrs)?;
                a.doc_comment = doc_comment;
                Item::Actor(a)
            }
            Some(Token::Supervisor) => {
                self.advance();
                Item::Supervisor(self.parse_supervisor_decl(Visibility::Private)?)
            }
            Some(Token::Machine) => {
                self.advance();
                Item::Machine(self.parse_machine_decl(Visibility::Private, &attrs)?)
            }
            Some(Token::Extern) => {
                self.advance();
                Item::ExternBlock(self.parse_extern_block()?)
            }
            _ => {
                let found = match self.peek() {
                    Some(tok) => format!("{tok}"),
                    None => "end of file".to_string(),
                };
                // Detect common keywords from other languages
                if let Some(Token::Identifier(id)) = self.peek() {
                    let id = *id;
                    if self.foreign_keyword_redirect(id, has_wire_attr) {
                        return None;
                    }
                }
                let hint = self.foreign_item_hint();
                let message = if self.peek() == Some(&Token::RightBrace) {
                    "unmatched `}`".to_string()
                } else {
                    format!("expected a declaration such as `fn`, `type` or `actor`, found {found}")
                };
                match hint {
                    Some(hint) => self.error_with_hint(message, hint),
                    None => self.error(message),
                }
                return None;
            }
        };

        // Wire `#[max_heap]` into the actor. `attrs` was already validated
        // against the closed table above, so `#[max_heap]` on a non-actor
        // item was already reported there as `E_UNKNOWN_ATTRIBUTE`; only a
        // malformed value on an actor itself (`#[max_heap(huge)]`) needs a
        // diagnostic here.
        let item = match item {
            Item::Actor(mut actor) => {
                actor.is_confined = is_confined;
                actor.is_background = is_background;
                if let Some(attr) = max_heap_attr {
                    match resolve_max_heap_args(&attr.args) {
                        Ok(bytes) => actor.max_heap_bytes = Some(bytes),
                        Err(msg) => self.error_at(msg, attr.span),
                    }
                }
                Item::Actor(actor)
            }
            other_item => other_item,
        };

        // An import ends at its semicolon and a function at its closing brace,
        // which debuggers and coverage read as the end of its body. A type ends
        // at its last token, after which a fix writes an impl. Following
        // whitespace and comments may extend all the way to the next
        // declaration's header.
        let end = if matches!(
            item,
            Item::Import(_) | Item::Function(_) | Item::TypeDecl(_)
        ) {
            self.last_token_end
        } else {
            self.peek_span().start
        };
        // Extend span to cover leading attributes if present.
        let item_start = attr_start.unwrap_or(start);
        Some((item, item_start..end))
    }

    pub(crate) fn parse_function(
        &mut self,
        fn_start: usize,
        is_gen: bool,
        visibility: Visibility,
        attributes: Vec<Attribute>,
    ) -> Option<FnDecl> {
        // Capture the byte position of the name token so the debug pipeline
        // can emit DW_AT_decl_line pointing at the method declaration rather
        // than the enclosing impl-block span.
        let decl_start = self.peek_span().start;
        let name = self.expect_ident()?;
        let decl_end = self.peek_span().start;

        let type_params = self.parse_opt_type_params()?;

        self.expect(&Token::LeftParen)?;
        // Inherent-impl methods (where `self` receivers are allowed) may declare
        // a `consume self` receiver — the terminal single-consume surface
        // (`fn build(consume self) -> T`, a `#[linear]` type's consuming
        // method). The receiver is lowered as the by-value `self` parameter; the
        // `consumes_self` fact drives the checker's consume-receiver marking. A
        // `consume self` outside the first position, or in a context that does
        // not allow `self` receivers (a free function), falls through to the
        // regular param path and is rejected there.
        let consuming_self_span = self.peek_span();
        let consuming_self_name_span = self
            .tokens
            .get(self.pos + 1)
            .map_or_else(|| consuming_self_span.clone(), |(_, span)| span.clone());
        let consumes_self = self.allow_implicit_self_params && self.eat_consume_self_receiver();
        let mut params = self.parse_params_with_implicit_self(self.allow_implicit_self_params);
        // A `consume self` receiver is materialized as a leading by-value
        // `self: Self` parameter so the checker's receiver binding and HIR's
        // method-symbol minting treat it identically to a bare `self` receiver;
        // the move (consume) semantics ride on `consumes_self`, not on the
        // parameter shape.
        if consumes_self {
            params.insert(
                0,
                Param {
                    default: None,
                    default_provider: None,
                    name: Ident::from_symbol(sym::SELF_VALUE),
                    name_span: consuming_self_name_span,
                    ty: (
                        TypeExpr::Named {
                            path: Path::single(
                                Ident::from_symbol(sym::SELF_TYPE),
                                consuming_self_span.clone(),
                            ),
                            type_args: None,
                        },
                        consuming_self_span,
                    ),
                    is_mutable: false,
                    is_consume: false,
                    is_receiver: true,
                },
            );
        }
        self.expect(&Token::RightParen)?;

        let return_type = self.parse_opt_return_type()?;
        let where_clause = self.parse_opt_where_clause()?;

        // Extract intrinsic key from `#[intrinsic("name")]` if present.
        // An intrinsic declaration may omit the body and use `;` instead.
        let intrinsic = attributes
            .iter()
            .find(|a| a.name == "intrinsic")
            .and_then(|a| a.args.first().map(|arg| arg.as_str().to_string()));

        let (body, fn_end) = if intrinsic.is_some() && self.peek() == Some(&Token::Semicolon) {
            let unresolved: Vec<_> = attributes
                .iter()
                .filter(|attr| !super::attributes::is_builtin_attribute(&attr.name))
                .cloned()
                .collect();
            self.validate_attributes_for(&unresolved, AttrPosition::Unsupported);
            // `#[intrinsic("key")] pub fn name(...) -> T;` — bodyless form.
            // Produce an empty block so the rest of the pipeline sees a well-formed FnDecl.
            let semi_end = self.peek_span().end;
            self.advance(); // consume `;`
            let empty_block = Block {
                stmts: vec![],
                trailing_expr: None,
            };
            (empty_block, semi_end)
        } else {
            let body = self.parse_block()?;
            let fn_end = self.last_token_end;
            (body, fn_end)
        };

        Some(FnDecl {
            origin: crate::ast::DeclarationOrigin::Authored,
            attributes,
            is_generator: is_gen,
            visibility,
            name,
            type_params,
            params,
            return_type,
            where_clause,
            body,
            doc_comment: None,
            decl_span: decl_start..decl_end,
            fn_span: fn_start..fn_end,
            intrinsic,
            consumes_self,
        })
    }

    pub(crate) fn is_type_alias_lookahead(&self) -> bool {
        self.is_type_alias_lookahead_at(self.pos)
    }

    fn is_type_alias_lookahead_at(&self, start: usize) -> bool {
        // Check for `type Name =` or `type Name<...> =` (Name can be a
        // contextual keyword). A body declaration starts with `{` instead.
        if !matches!(self.tokens.get(start), Some((Token::Type, _)))
            || !self
                .tokens
                .get(start + 1)
                .is_some_and(|(tok, _)| Self::is_ident_token(tok))
        {
            return false;
        }
        if matches!(self.tokens.get(start + 2), Some((Token::Equal, _))) {
            return true;
        }
        if !matches!(self.tokens.get(start + 2), Some((Token::Less, _))) {
            return false;
        }
        let mut depth = 0usize;
        for (index, (token, _)) in self.tokens.iter().enumerate().skip(start + 2) {
            match token {
                Token::Less => depth += 1,
                Token::Greater => depth = depth.saturating_sub(1),
                Token::GreaterGreater => depth = depth.saturating_sub(2),
                _ => {}
            }
            if depth == 0 {
                return matches!(self.tokens.get(index + 1), Some((Token::Equal, _)));
            }
        }
        false
    }

    /// Check for `type Name(...)` (including generic names) without consuming.
    pub(crate) fn is_tuple_type_lookahead(&self) -> bool {
        self.is_tuple_type_lookahead_at(self.pos)
    }

    fn is_tuple_type_lookahead_at(&self, start: usize) -> bool {
        if !matches!(self.tokens.get(start), Some((Token::Type, _)))
            || !self
                .tokens
                .get(start + 1)
                .is_some_and(|(tok, _)| Self::is_ident_token(tok))
        {
            return false;
        }
        let mut index = start + 2;
        if matches!(self.tokens.get(index), Some((Token::Less, _))) {
            let mut depth = 0usize;
            while let Some((token, _)) = self.tokens.get(index) {
                match token {
                    Token::Less => depth += 1,
                    Token::Greater => depth = depth.saturating_sub(1),
                    Token::GreaterGreater => depth = depth.saturating_sub(2),
                    _ => {}
                }
                index += 1;
                if depth == 0 {
                    break;
                }
            }
        }
        matches!(self.tokens.get(index), Some((Token::LeftParen, _)))
    }

    pub(crate) fn parse_type_alias(
        &mut self,
        visibility: Visibility,
        doc_comment: Option<String>,
    ) -> Option<TypeAliasDecl> {
        self.expect(&Token::Type)?;
        let name = self.expect_ident()?;
        let type_params = self.parse_opt_type_params()?;
        self.expect(&Token::Equal)?;
        let ty = self.parse_type()?;
        self.expect(&Token::Semicolon)?;
        Some(TypeAliasDecl {
            visibility,
            name,
            type_params,
            ty,
            doc_comment,
        })
    }

    pub(crate) fn parse_struct_or_enum(
        &mut self,
        visibility: Visibility,
        attrs: &[Attribute],
    ) -> Option<TypeDecl> {
        // Extract ownership-discipline marker from caller-supplied attributes.
        // `#[resource]` and `#[linear]` are consumed here and do not propagate
        // to TypeBodyItem fields or the formatter's attribute list.
        let resource_marker = self.extract_resource_marker(attrs);
        // `#[opaque]` marks a pointer-width opaque runtime handle. Validated
        // post-body (must be an empty-body struct). Representation axis —
        // orthogonal to the `resource_marker` ownership axis.
        let is_opaque = attrs.iter().any(|a| a.name == "opaque");
        let lang_item = attrs
            .iter()
            .find(|a| a.name == "lang_item")
            .and_then(|a| a.args.first().map(|arg| arg.as_str().to_string()));
        let serial_case = self.parse_serial_case(attrs);

        let kind = match self.peek() {
            Some(Token::Type) => {
                self.advance();
                TypeDeclKind::Struct
            }
            Some(Token::Enum) => {
                self.advance();
                TypeDeclKind::Enum
            }
            _ => {
                let found = match self.peek() {
                    Some(tok) => format!("{tok}"),
                    None => "end of file".to_string(),
                };
                self.error(format!("expected 'type' or 'enum', found {found}"));
                return None;
            }
        };

        let name = self.expect_ident()?;

        let type_params = self.parse_opt_type_params()?;
        let where_clause = self.parse_opt_where_clause()?;

        self.expect(&Token::LeftBrace)?;

        let mut body = Vec::new();
        let mut wire = Self::wire_metadata(attrs);
        while !self.at_end() && self.peek() != Some(&Token::RightBrace) {
            if let (Some(wire), Some(Token::Reserved)) = (wire.as_mut(), self.peek()) {
                wire.reserved.push(self.parse_wire_reserved()?);
                continue;
            }
            let before = self.pos;
            if matches!(self.peek(), Some(Token::Fn | Token::Gen | Token::Pub)) {
                self.report_type_method(name);
                self.skip_type_method();
                self.note_recovered_from(self.token_start(before));
                continue;
            }
            if let Some(item) = self.parse_type_body_item(kind, name) {
                body.push(item);
            } else {
                if self.pos == before {
                    let found = match self.peek() {
                        Some(tok) => format!("{tok}"),
                        None => "end of file".to_string(),
                    };
                    self.error(format!("unexpected {found} in type body"));
                    self.advance();
                }
                self.note_recovered_from(self.token_start(before));
            }
        }

        self.expect(&Token::RightBrace)?;

        if is_opaque && (kind != TypeDeclKind::Struct || !body.is_empty()) {
            self.error(
                "#[opaque] type must be an empty-body type — an opaque handle \
                 has no fields and is produced only via FFI [E_OPAQUE_TYPE_SHAPE]"
                    .to_string(),
            );
        }

        let repr_c = attrs.iter().any(|attr| attr.name == "repr");
        if repr_c
            && (kind != TypeDeclKind::Struct
                || body.is_empty()
                || type_params.is_some()
                || is_opaque
                || !resource_marker.is_none())
        {
            self.error(
                "#[repr(C)] requires a non-empty, non-generic named record with ordinary ownership"
                    .into(),
            );
        }
        Some(TypeDecl {
            origin: crate::ast::DeclarationOrigin::Authored,
            visibility,
            kind,
            name,
            type_params,
            where_clause,
            body,
            doc_comment: None,
            wire,
            is_indirect: false,
            is_open: attrs.iter().any(|attr| attr.name == "open"),
            resource_marker,
            is_opaque,
            repr_c,
            lang_item,
            serial_case,
        })
    }

    /// Parse a tuple-form `type` declaration.
    pub(crate) fn parse_record_decl(&mut self, visibility: Visibility) -> Option<RecordDecl> {
        let start = self.peek_span().start;

        // Consume `type`.
        self.advance();

        let name = self.expect_ident()?;
        let type_params = self.parse_opt_type_params()?;
        let where_clause = self.parse_opt_where_clause()?;

        self.expect(&Token::LeftParen)?;
        let mut field_types: Vec<Spanned<TypeExpr>> = Vec::new();
        while !self.at_end() && self.peek() != Some(&Token::RightParen) {
            field_types.push(self.parse_type()?);
            if !self.eat(&Token::Comma) {
                break;
            }
        }
        if field_types.is_empty() {
            self.error("tuple type must have at least one positional field".to_string());
            return None;
        }
        let end = self.peek_span().start;
        self.expect(&Token::RightParen)?;
        self.expect(&Token::Semicolon)?;
        Some(RecordDecl {
            visibility,
            name,
            type_params,
            where_clause,
            kind: RecordKind::Tuple(field_types),
            doc_comment: None,
            span: start..end,
        })
    }

    /// Extract `ResourceMarker` from a pre-parsed attribute slice.
    ///
    /// `#[resource]` → `ResourceMarker::Resource`
    /// `#[linear]`   → `ResourceMarker::Linear`
    ///
    /// Emits a diagnostic if both `#[resource]` and `#[linear]` appear on the
    /// same type (they declare incompatible ownership disciplines) via
    /// `E_TYPE_MARKER_CONFLICT`. Attribute name/position validity itself is
    /// the closed table's job (`validate_attributes_for`, called by
    /// `parse_item` before dispatch reaches here) — `E_UNKNOWN_ATTRIBUTE`
    /// supersedes the old `E_UNKNOWN_TYPE_MARKER` for this position.
    ///
    /// The attribute is not consumed from the slice; callers that render
    /// attributes should filter `resource` / `linear` out themselves if they
    /// want to suppress them in output. The checker is the only consumer, so
    /// we leave the slice untouched.
    pub(crate) fn extract_resource_marker(&mut self, attrs: &[Attribute]) -> ResourceMarker {
        // Attribute names and positions are validated by the closed table
        // (`validate_attributes_for`) in `parse_item` before any of the
        // `type`/`enum` dispatch functions run, so this only needs to decide
        // the ownership-discipline surface `resource`/`linear` carry and
        // catch the one combination the table can't express: the two
        // markers conflicting on the same declaration.
        let mut resource_span: Option<std::ops::Range<usize>> = None;
        let mut linear_span: Option<std::ops::Range<usize>> = None;
        let mut marker = ResourceMarker::None;

        for attr in attrs {
            match attr.name.as_str() {
                "resource" => {
                    if let Some(ref prev) = linear_span {
                        // `#[linear]` already seen — conflict.
                        self.error_at(
                            "cannot combine #[resource] and #[linear] on the same type \
                             — they declare incompatible ownership disciplines \
                             [E_TYPE_MARKER_CONFLICT]"
                                .to_string(),
                            attr.span.clone(),
                        );
                        let _ = prev; // span used for context above
                    }
                    resource_span = Some(attr.span.clone());
                    marker = ResourceMarker::Resource;
                }
                "linear" => {
                    if let Some(ref prev) = resource_span {
                        // `#[resource]` already seen — conflict.
                        self.error_at(
                            "cannot combine #[resource] and #[linear] on the same type \
                             — they declare incompatible ownership disciplines \
                             [E_TYPE_MARKER_CONFLICT]"
                                .to_string(),
                            attr.span.clone(),
                        );
                        let _ = prev;
                    }
                    linear_span = Some(attr.span.clone());
                    marker = ResourceMarker::Linear;
                }
                _ => {}
            }
        }
        marker
    }

    pub(crate) fn parse_indirect_enum(
        &mut self,
        visibility: Visibility,
        attrs: &[Attribute],
    ) -> Option<TypeDecl> {
        self.expect(&Token::Indirect)?;
        if self.peek() != Some(&Token::Enum) {
            self.error("'indirect' can only be used with 'enum'".to_string());
            return None;
        }
        let mut decl = if attrs.iter().any(|attr| attr.name == "wire") {
            self.parse_wire_enum(attrs, visibility)?
        } else {
            self.parse_struct_or_enum(visibility, attrs)?
        };
        decl.is_indirect = true;
        Some(decl)
    }

    /// Recover from a rejected method without consuming the enclosing type body.
    fn report_type_method(&mut self, name: Ident) {
        if self.peek() == Some(&Token::Pub)
            && self.peek_at(self.pos + 1).is_some_and(Self::is_ident_token)
            && self.peek_at(self.pos + 2) == Some(&Token::Colon)
        {
            let span = self.peek_span();
            let field = self.tokens[self.pos + 1].1.start;
            self.error_with_fix(
                "a field has no visibility of its own",
                span.clone(),
                format!("remove `pub`; the fields of `{name}` are as visible as `{name}`"),
                crate::diagnostic::DiagnosticFix::replace(
                    "Remove `pub`",
                    span.start..field,
                    "",
                    crate::diagnostic::Applicability::MachineApplicable,
                ),
            );
            return;
        }
        self.errors.push(ParseError {
            fixes: Vec::new(),
            message: "methods belong in an impl block [E_TYPE_METHOD_IN_DECL]".to_string(),
            span: self.peek_span(),
            hint: Some(format!("move this method to `impl {name} {{ ... }}`")),
            severity: Severity::Error,
            kind: ParseDiagnosticKind::TypeMethodInDecl,
        });
    }

    /// Skip the rejected signature and its balanced body for recovery only.
    fn skip_type_method(&mut self) {
        let mut parens: usize = 0;
        let mut brackets: usize = 0;
        while !self.at_end() {
            match self.peek() {
                Some(Token::LeftParen) => {
                    parens += 1;
                    self.advance();
                }
                Some(Token::RightParen) => {
                    parens = parens.saturating_sub(1);
                    self.advance();
                }
                Some(Token::LeftBracket) => {
                    brackets += 1;
                    self.advance();
                }
                Some(Token::RightBracket) => {
                    brackets = brackets.saturating_sub(1);
                    self.advance();
                }
                Some(Token::LeftBrace) if parens == 0 && brackets == 0 => {
                    self.advance();
                    let mut depth = 1;
                    while depth > 0 && !self.at_end() {
                        match self.peek() {
                            Some(Token::LeftBrace) => depth += 1,
                            Some(Token::RightBrace) => depth -= 1,
                            _ => {}
                        }
                        self.advance();
                    }
                    return;
                }
                Some(Token::Semicolon) if parens == 0 && brackets == 0 => {
                    self.advance();
                    return;
                }
                Some(Token::RightBrace) => return,
                _ => {
                    self.advance();
                }
            }
        }
    }

    /// Parse a field or variant in a type declaration.
    /// The fields of a struct variant, after its `{`, through the closing `}`.
    fn parse_struct_variant_fields(&mut self) -> Option<Vec<(Ident, Spanned<TypeExpr>)>> {
        let mut fields = Vec::new();
        while !self.at_end() && self.peek() != Some(&Token::RightBrace) {
            if let Some(Token::DocComment(_)) = self.peek() {
                let span = self.peek_span();
                self.error_at_with_kind_and_hint(
                    "a struct variant's field takes no doc comment".to_string(),
                    span,
                    "document the variant, or write `//` here",
                    ParseDiagnosticKind::Other,
                );
                while let Some(Token::DocComment(_)) = self.peek() {
                    self.advance();
                }
                continue;
            }
            let field_name = self.expect_ident()?;
            self.expect(&Token::Colon)?;
            let ty = self.parse_type()?;
            fields.push((field_name, ty));
            self.expect_member_terminator("field");
        }
        self.expect(&Token::RightBrace)?;
        Some(fields)
    }

    /// A field number or modifier (`a: i64 @1 deprecated;`) on a type that is
    /// not `#[wire]`: one error for the lot, and the field stands without it.
    fn refuse_wire_field_suffix(&mut self) {
        let what = match self.peek() {
            Some(Token::At) => "number",
            Some(Token::Optional | Token::Deprecated | Token::Identifier("repeated")) => "modifier",
            _ => return,
        };
        let start = self.peek_span().start;
        self.skip_to_body_member(start, |token| {
            matches!(token, Token::Semicolon | Token::Comma)
        });
        self.error_at_with_hint(
            format!("a field {what} belongs to a `#[wire]` type"),
            start..self.last_token_end,
            "add `#[wire]` before the type, or remove this",
        );
    }

    pub(crate) fn parse_type_body_item(
        &mut self,
        kind: TypeDeclKind,
        type_name: Ident,
    ) -> Option<TypeBodyItem> {
        // Collect any doc comments before attributes or the field/variant
        // itself. Support both `/// docs #[attr]` and `#[attr] /// docs`.
        let mut doc_comment = self.collect_doc_comments();
        // Capture the start of this item after doc-comment trivia is consumed.
        // The formatter uses this position to flush inline `//` comments that
        // appear in the source before this item without being doc comments.
        let item_start = self.peek_span().start;
        match kind {
            TypeDeclKind::Struct => {
                let attributes = self.parse_attributes();
                if doc_comment.is_none() {
                    doc_comment = self.collect_doc_comments();
                }

                if matches!(self.peek(), Some(Token::Fn | Token::Gen | Token::Pub)) {
                    self.report_type_method(type_name);
                    self.skip_type_method();
                    return None;
                }

                self.validate_attributes_for(&attributes, AttrPosition::Field);
                let private_span = if matches!(self.peek(), Some(Token::Identifier("private")))
                    && self.peek_at(self.pos + 1) != Some(&Token::Colon)
                {
                    let span = self.peek_span();
                    self.advance_contextual_keyword();
                    Some(span)
                } else {
                    None
                };
                let name = self.expect_ident()?;
                self.expect(&Token::Colon)?;
                let ty = self.parse_type()?;
                self.refuse_wire_field_suffix();
                self.expect_member_terminator("field");
                // peek_span().start is now the first token after the `,`,
                // which captures any trailing comment on this field's line in the
                // range item_start..item_end (comments are skipped by the lexer,
                // but extract_comments scans the raw source for them).
                let item_end = self.peek_span().start;
                Some(TypeBodyItem::Field {
                    private_span,
                    name,
                    ty,
                    attributes,
                    doc_comment,
                    span: item_start..item_end,
                })
            }
            TypeDeclKind::Enum => {
                // Enum variant
                let name = self.expect_ident()?;
                let kind = if self.eat(&Token::LeftParen) {
                    let mut fields = Vec::new();
                    while !self.at_end() && self.peek() != Some(&Token::RightParen) {
                        fields.push(self.parse_type()?);
                        if !self.eat(&Token::Comma) {
                            break;
                        }
                    }
                    self.expect(&Token::RightParen)?;
                    VariantKind::Tuple(fields)
                } else if self.eat(&Token::LeftBrace) {
                    VariantKind::Struct(self.parse_struct_variant_fields()?)
                } else {
                    VariantKind::Unit
                };

                let tag = if self.eat(&Token::At) {
                    self.parse_wire_field_number_after_marker(
                        super::wire::WireFieldParseMode::Struct,
                    )
                    .ok()
                } else {
                    None
                };
                if matches!(kind, VariantKind::Struct(_)) && tag.is_none() {
                    self.refuse_mark_after_body();
                } else {
                    self.expect_member_terminator("variant");
                }
                // peek_span() is now the position after the trailing `,`
                let item_end = self.peek_span().start;
                Some(TypeBodyItem::Variant(VariantDecl {
                    implicit_fields: Vec::new(),
                    name,
                    kind,
                    tag,
                    tag_explicit: tag.is_some(),
                    doc_comment,
                    span: item_start..item_end,
                }))
            }
        }
    }

    pub(crate) fn parse_trait_decl(
        &mut self,
        visibility: Visibility,
        attrs: &[Attribute],
    ) -> Option<TraitDecl> {
        let name = self.expect_ident()?;

        let type_params = self.parse_opt_type_params()?;

        let super_traits = self.parse_optional_super_traits()?;

        self.expect(&Token::LeftBrace)?;

        let mut items = Vec::new();
        while !self.at_end() && self.peek() != Some(&Token::RightBrace) {
            let item_pos = self.pos;
            if let Some(item) = self.parse_trait_item() {
                if let TraitItem::Method(method) = item {
                    items.extend(
                        self.expand_trait_attributes(method)
                            .into_iter()
                            .map(TraitItem::Method),
                    );
                } else {
                    items.push(item);
                }
            } else {
                // The refused member was reported; resume at the next one.
                if self.pos == item_pos {
                    self.advance();
                }
                self.skip_to_body_member(self.token_start(item_pos), |token| {
                    matches!(
                        token,
                        Token::Fn | Token::Type | Token::DocComment(_) | Token::HashBracket
                    )
                });
            }
        }

        self.close_body()?;

        let lang_item = attrs
            .iter()
            .find(|a| a.name == "lang_item")
            .and_then(|a| a.args.first().map(|arg| arg.as_str().to_string()));

        Some(TraitDecl {
            visibility,
            name,
            type_params,
            super_traits,
            items,
            doc_comment: None,
            lang_item,
        })
    }

    pub(crate) fn parse_trait_item(&mut self) -> Option<TraitItem> {
        let doc_comment = self.collect_doc_comments();
        let attrs = self.parse_attributes();
        // Only a method signature carries a legal attribute (the substrate
        // set); an associated `type` declaration carries none.
        let trait_item_attr_position = if self.peek() == Some(&Token::Fn) {
            AttrPosition::TraitMethod
        } else {
            AttrPosition::Unsupported
        };
        self.validate_attributes_for(&attrs, trait_item_attr_position);

        match self.peek() {
            Some(Token::Fn) => {
                let fn_start = self.peek_span().start;
                self.advance();
                let suspends = self.parse_trait_method_effect()?;
                let name = self.expect_ident()?;
                let type_params = self.parse_opt_type_params()?;

                self.expect(&Token::LeftParen)?;
                let (params, consumes_self) = self.parse_trait_method_params();
                self.expect(&Token::RightParen)?;

                let return_type = self.parse_opt_return_type()?;
                let where_clause = self.parse_opt_where_clause()?;

                let body = if self.peek() == Some(&Token::LeftBrace) {
                    Some(self.parse_block()?)
                } else {
                    self.expect(&Token::Semicolon)?;
                    None
                };
                let fn_end = self.last_token_end;
                if body.is_none() && self.expander.is_some() {
                    let unresolved: Vec<_> = attrs
                        .iter()
                        .filter(|attr| !super::attributes::is_builtin_attribute(&attr.name))
                        .cloned()
                        .collect();
                    self.validate_attributes_for(&unresolved, AttrPosition::Unsupported);
                }

                let lang_item = attrs
                    .iter()
                    .find(|a| a.name == "lang_item")
                    .and_then(|a| a.args.first().map(|arg| arg.as_str().to_string()));

                Some(TraitItem::Method(TraitMethod {
                    attributes: attrs,
                    name,
                    type_params,
                    params,
                    return_type,
                    where_clause,
                    body,
                    span: fn_start..fn_end,
                    doc_comment,
                    lang_item,
                    consumes_self,
                    suspends,
                }))
            }
            Some(Token::Type) => self.parse_trait_associated_type(),
            _ => {
                let found = self.found_text();
                self.error_unexpected_token_with_hint(
                    "trait item (`fn` or `type`)",
                    found,
                    "a trait holds `fn` signatures and `type` declarations",
                );
                None
            }
        }
    }

    /// The optional `[suspends]` effect after a trait method's `fn`, the
    /// spelling a written callable type uses (`fn[suspends](..)`).
    fn parse_trait_method_effect(&mut self) -> Option<bool> {
        if !self.eat(&Token::LeftBracket) {
            return Some(false);
        }
        if self.peek() != Some(&Token::Identifier("suspends")) {
            self.error_with_hint(
                "expected `suspends` in a trait method effect".into(),
                "a trait method declares `fn[suspends] name(..)` when a call may suspend",
            );
            return None;
        }
        self.advance_contextual_keyword();
        self.expect(&Token::RightBracket)?;
        Some(true)
    }

    fn parse_trait_associated_type(&mut self) -> Option<TraitItem> {
        let type_start = self.peek_span().start;
        self.advance();
        let name = self.expect_ident()?;

        let bounds = if self.eat(&Token::Colon) {
            self.parse_trait_bound_list()?
        } else {
            Vec::new()
        };
        let default = if self.eat(&Token::Equal) {
            Some(self.parse_type()?)
        } else {
            None
        };

        let semi_span = self.expect(&Token::Semicolon)?;
        Some(TraitItem::AssociatedType {
            name,
            bounds,
            default,
            span: type_start..semi_span.end,
        })
    }

    fn parse_trait_method_params(&mut self) -> (Vec<Param>, bool) {
        let consuming_self_span = self.peek_span();
        let consuming_self_name_span = self
            .tokens
            .get(self.pos + 1)
            .map_or_else(|| consuming_self_span.clone(), |(_, span)| span.clone());
        let consumes_self = self.eat_consume_self_receiver();
        let mut params = self.parse_params_with_implicit_self(true);
        if consumes_self {
            params.insert(
                0,
                Param {
                    default: None,
                    default_provider: None,
                    name: Ident::from_symbol(sym::SELF_VALUE),
                    name_span: consuming_self_name_span,
                    ty: (
                        TypeExpr::Named {
                            path: Path::single(
                                Ident::from_symbol(sym::SELF_TYPE),
                                consuming_self_span.clone(),
                            ),
                            type_args: None,
                        },
                        consuming_self_span,
                    ),
                    is_mutable: false,
                    is_consume: false,
                    is_receiver: true,
                },
            );
        }
        (params, consumes_self)
    }

    /// Refuse a token that starts no impl member and resume at the next one.
    fn skip_unexpected_impl_member(&mut self) {
        let found = self.found_text();
        if matches!(self.peek(), Some(Token::Identifier(_)))
            && self.peek_at(self.pos + 1) == Some(&Token::LeftParen)
        {
            let at = self.peek_span();
            self.error_with_fix(
                "a method is declared with `fn`",
                at.clone(),
                format!("write `fn {}(...)`", self.source_text(at.clone())),
                crate::diagnostic::DiagnosticFix::replace(
                    "Insert `fn`",
                    at.start..at.start,
                    "fn ",
                    crate::diagnostic::Applicability::MachineApplicable,
                ),
            );
        } else {
            self.error_unexpected_token("`fn` or `type` in impl body", found);
        }
        let start = self.peek_span().start;
        self.advance();
        self.skip_to_body_member(start, |token| {
            matches!(
                token,
                Token::Fn
                    | Token::Type
                    | Token::Pub
                    | Token::Package
                    | Token::DocComment(_)
                    | Token::HashBracket
            )
        });
    }

    pub(crate) fn parse_impl_decl(&mut self) -> Option<ImplDecl> {
        let type_params = self.parse_opt_type_params()?;

        // Try to parse trait bound first
        let saved_pos = self.save_pos();
        let trait_bound = if let Some(bound) = self.parse_trait_bound() {
            if self.eat(&Token::For) {
                Some(bound)
            } else {
                self.restore_pos(saved_pos);
                None
            }
        } else {
            self.restore_pos(saved_pos);
            None
        };

        let target_type = self.parse_type()?;
        let where_clause = self.parse_opt_where_clause()?;

        self.expect(&Token::LeftBrace)?;

        let mut methods = Vec::new();
        let mut type_aliases = Vec::new();
        while !self.at_end() && self.peek() != Some(&Token::RightBrace) {
            let doc_comment = self.collect_doc_comments();
            let method_attrs = self.parse_attributes();
            // `fn` methods carry the impl-method attribute set
            // (`#[extern_symbol]`, `#[on(abandon)]`, and the substrate set);
            // a `type` alias inside an impl block carries none. Look past an
            // optional `pub`/`package` modifier without consuming it.
            let impl_item_probe = if matches!(self.peek(), Some(Token::Pub | Token::Package)) {
                self.pos + 1
            } else {
                self.pos
            };
            let impl_item_attr_position = if self.peek_at(impl_item_probe) == Some(&Token::Fn) {
                AttrPosition::ImplMethod
            } else {
                AttrPosition::Unsupported
            };
            self.validate_attributes_for(&method_attrs, impl_item_attr_position);
            let vis = if matches!(self.peek(), Some(Token::Pub | Token::Package)) {
                self.parse_visibility()
            } else {
                Visibility::Private
            };
            match self.peek() {
                Some(Token::Type) => {
                    if vis != Visibility::Private {
                        self.error(
                            "type aliases in impl bodies cannot have visibility modifiers"
                                .to_string(),
                        );
                    }
                    let alias_start = self.peek_span().start;
                    self.advance();
                    let name = self.expect_ident()?;
                    self.expect(&Token::Equal)?;
                    let ty = self.parse_type()?;
                    self.expect(&Token::Semicolon)?;
                    type_aliases.push(ImplTypeAlias {
                        name,
                        ty,
                        span: alias_start..self.last_token_end,
                    });
                }
                Some(Token::Fn) => {
                    let fn_start = self.peek_span().start;
                    self.advance();
                    let prev_allow_implicit_self =
                        std::mem::replace(&mut self.allow_implicit_self_params, true);
                    let parsed_method = self.parse_function(fn_start, false, vis, method_attrs);
                    self.allow_implicit_self_params = prev_allow_implicit_self;
                    if let Some(mut method) = parsed_method {
                        if let Some(doc) = doc_comment {
                            method.doc_comment = Some(doc);
                        }
                        methods.extend(self.expand_member_attributes(method));
                    } else {
                        self.note_recovered_from(fn_start);
                    }
                }
                _ => self.skip_unexpected_impl_member(),
            }
        }

        self.close_body()?;

        Some(ImplDecl {
            type_params,
            trait_bound,
            target_type,
            where_clause,
            type_aliases,
            methods,
            doc_comment: None,
        })
    }

    /// Checks if the current position looks like a field declaration (ident: type).
    pub(crate) fn peek_is_field_decl(&mut self) -> bool {
        let saved = self.save_pos();
        let result = if self.expect_ident().is_some() {
            self.peek() == Some(&Token::Colon)
        } else {
            false
        };
        self.restore_pos(saved);
        result
    }

    pub(crate) fn parse_extern_block(&mut self) -> Option<ExternBlock> {
        let abi = if let Some(abi) = self.peek_string_value() {
            self.advance();
            abi
        } else {
            "C".to_string()
        };

        self.expect(&Token::LeftBrace)?;

        let mut functions = Vec::new();
        while !self.at_end() && self.peek() != Some(&Token::RightBrace) {
            // Collect any per-fn attributes (e.g. `#[extern_symbol("hew_x")]`).
            // Doc comments are not supported inside extern blocks today; only
            // attributes between the opening `{` and the next `fn` are parsed.
            let attributes = self.parse_attributes();
            self.validate_attributes_for(&attributes, AttrPosition::ExternFn);
            if self.peek() == Some(&Token::Fn) {
                let item_start = attributes
                    .first()
                    .map_or_else(|| self.peek_span().start, |a| a.span.start);
                self.advance();
                let name = self.expect_ident()?;

                self.expect(&Token::LeftParen)?;
                let params = self.parse_params_with_context(TypeParseContext::ExternSignature);

                let is_variadic = self.parse_extern_variadic_marker(params.is_empty());
                self.expect(&Token::RightParen)?;

                let return_type =
                    self.parse_opt_return_type_with_context(TypeParseContext::ExternSignature)?;

                self.expect(&Token::Semicolon)?;

                // peek_span().start is now the first token after the `;`,
                // so the byte range item_start..item_end covers the full
                // extern fn declaration including any trailing comment
                // on the same line (comments are not lex tokens, but
                // extract_comments scans the raw source for them).
                let item_end = self.peek_span().start;

                functions.push(ExternFnDecl {
                    attributes,
                    name,
                    params,
                    return_type,
                    is_variadic,
                    span: item_start..item_end,
                });
            } else {
                if !attributes.is_empty() {
                    let span = attributes.first().map_or(0..0, |a| a.span.clone());
                    self.error_at(
                        "attributes inside an extern block must be followed by a `fn` \
                         declaration"
                            .to_string(),
                        span,
                    );
                }
                let found = self.found_text();
                self.error_unexpected_token("`fn` in extern block", found);
                let start = self.peek_span().start;
                self.advance();
                self.skip_to_body_member(start, |token| {
                    matches!(token, Token::Fn | Token::HashBracket)
                });
            }
        }

        self.expect(&Token::RightBrace)?;

        Some(ExternBlock { abi, functions })
    }

    /// Read the C variadic marker that may close an extern parameter list.
    ///
    /// The marker is C's `...`, written after a comma that follows at least
    /// one named parameter: `fn printf(fmt: *const u8, ...) -> i32;`. The
    /// lexer has no `...` token, so the marker is `..` immediately followed
    /// by `.`. The retired bare `..` spelling, a missing comma and a marker
    /// with no named parameter before it are refused with the canonical form.
    fn parse_extern_variadic_marker(&mut self, no_params: bool) -> bool {
        use crate::diagnostic::{Applicability, DiagnosticFix};
        if self.peek() != Some(&Token::DotDot) {
            return false;
        }
        let start = self.peek_span();
        let ellipsis = matches!(
            self.tokens.get(self.pos + 1),
            Some((Token::Dot, dot)) if dot.start == start.end
        );
        let marker = if ellipsis {
            start.start..self.tokens[self.pos + 1].1.end
        } else {
            start.clone()
        };
        let previous = self
            .pos
            .checked_sub(1)
            .and_then(|index| self.tokens.get(index));
        let after_comma = previous.is_some_and(|(token, _)| *token == Token::Comma);
        // A missing comma is inserted directly after the last parameter.
        let fix_span = match previous {
            Some((_, span)) if !after_comma && !no_params => span.end..marker.end,
            _ => marker.clone(),
        };
        self.advance();
        if ellipsis {
            self.advance();
        }
        let (message, hint, replacement) = if !ellipsis {
            (
                "the variadic marker of an extern function is written `...`".to_string(),
                "write the C form: `fn printf(fmt: *const u8, ...) -> i32;`",
                if after_comma {
                    "..."
                } else if no_params {
                    // `...` alone still lacks its named parameter.
                    ""
                } else {
                    ", ..."
                },
            )
        } else if no_params {
            (
                "a variadic extern function needs a named parameter before `...`".to_string(),
                "C reads variadic arguments after the last named parameter, as in \
                 `fn printf(fmt: *const u8, ...) -> i32;`",
                "",
            )
        } else if !after_comma {
            (
                "expected `,` before `...` in an extern parameter list".to_string(),
                "separate the variadic marker from the last parameter: `fmt: *const u8, ...`",
                ", ...",
            )
        } else {
            return true;
        };
        let fixes = if replacement.is_empty() {
            Vec::new()
        } else {
            vec![DiagnosticFix::replace(
                "Write the variadic marker as `, ...`",
                fix_span,
                replacement,
                Applicability::MachineApplicable,
            )]
        };
        self.push_error(ParseError {
            fixes,
            message,
            span: marker,
            hint: Some(hint.to_string()),
            severity: Severity::Error,
            kind: ParseDiagnosticKind::Other,
        });
        true
    }

    #[expect(
        clippy::too_many_lines,
        reason = "the import production preserves path and selection separator origin in one parse"
    )]
    pub(crate) fn parse_import(&mut self) -> Option<ImportDecl> {
        // File-path import: import "path/to/file.hew"; optionally aliased
        // (`import "path/to/file.hew" as name;`).
        if let Some(file_path) = self.peek_string_value() {
            self.advance();
            let module_alias = if self.eat(&Token::As) {
                Some(self.expect_ident()?)
            } else {
                None
            };
            self.expect(&Token::Semicolon)?;
            return Some(ImportDecl {
                path: Path {
                    segments: Vec::new(),
                },
                spec: None,
                selection_trailing_comma: false,
                module_alias,
                file_path: Some(file_path),
                resolved_items: None,
                resolved_item_source_paths: Vec::new(),
                resolved_source_paths: Vec::new(),
            });
        }

        let mut path = Vec::new();
        loop {
            path.push(self.expect_import_path_segment()?);
            // Consume a dot as a path separator only when another path segment follows;
            // `.{` belongs to the explicit-selection parser.
            if self.peek() == Some(&Token::Dot) {
                let saved = self.save_pos();
                self.advance();
                if !self.peek().is_some_and(Self::is_import_path_segment_token) {
                    self.restore_pos(saved);
                    break;
                }
            } else {
                break;
            }
        }

        let mut selection_trailing_comma = false;
        let spec = if self.eat(&Token::Dot) {
            if self.eat(&Token::Star) {
                if !self
                    .errors
                    .iter()
                    .any(|error| matches!(error.kind, ParseDiagnosticKind::ImportGlobRemoved))
                {
                    self.errors.push(ParseError {
                        fixes: Vec::new(),
                        message: "an import names the items it brings in; there is no `*`"
                            .to_string(),
                        span: self.peek_span(),
                        hint: Some(
                            "name them in braces, as in `import path.{ Name };`".to_string(),
                        ),
                        severity: Severity::Error,
                        kind: ParseDiagnosticKind::ImportGlobRemoved,
                    });
                }
                // Never materialize a removed glob AST node.
                None
            } else if self.eat(&Token::LeftBrace) {
                if self.peek() == Some(&Token::RightBrace) {
                    self.error(
                        "dotted import selections must contain at least one binding".to_string(),
                    );
                    return None;
                }
                let mut names = Vec::new();
                while !self.at_end() && self.peek() != Some(&Token::RightBrace) {
                    let name = self.expect_ident()?;
                    let alias = if self.eat(&Token::As) {
                        Some(self.expect_ident()?)
                    } else {
                        None
                    };
                    names.push(ImportName { name, alias });
                    if !self.eat(&Token::Comma) {
                        break;
                    }
                    if self.peek() == Some(&Token::RightBrace) {
                        selection_trailing_comma = true;
                        break;
                    }
                }
                self.expect(&Token::RightBrace)?;
                Some(ImportSpec::Names(names))
            } else {
                let found = self
                    .peek()
                    .map_or_else(|| "end of input".to_string(), |t| format!("{t}"));
                self.error(format!("expected `{{` after `.`, found {found}"));
                return None;
            }
        } else {
            None
        };

        // Whole-module alias: `import path.to.mod as alias;`. Legal only for
        // the whole-module form; `import m.{ A } as f`
        // have no meaning and are rejected, so `as` is only consumed when no
        // brace/glob spec was parsed.
        let module_alias = if self.eat(&Token::As) {
            if spec.is_some() {
                self.error(
                    "`as` cannot alias a `.{ }` import; alias the whole module \
                     instead (`import path as alias;`)"
                        .to_string(),
                );
                return None;
            }
            Some(self.expect_ident()?)
        } else {
            None
        };

        if self.diagnose_hyphenated_import_package(&path) {
            return None;
        }

        self.expect(&Token::Semicolon)?;

        Some(ImportDecl {
            path: Path { segments: path },
            spec,
            selection_trailing_comma,
            module_alias,
            file_path: None,
            resolved_items: None,
            resolved_item_source_paths: Vec::new(),
            resolved_source_paths: Vec::new(),
        })
    }

    fn diagnose_hyphenated_import_package(&mut self, path: &[Spanned<Ident>]) -> bool {
        if path.len() != 1 || self.peek() != Some(&Token::Minus) {
            return false;
        }

        let mut invalid_name = path[0].0.to_string();
        let mut lookahead = 0;
        while self.peek_at(self.pos + lookahead) == Some(&Token::Minus) {
            let Some(segment) = self
                .peek_at(self.pos + lookahead + 1)
                .and_then(Self::import_path_segment_text)
            else {
                break;
            };
            invalid_name.push('-');
            invalid_name.push_str(&segment);
            lookahead += 2;
        }
        if lookahead == 0 {
            return false;
        }

        let suggested_name = invalid_name.replace('-', "_");
        self.error_at_with_hint(
            format!("package name `{invalid_name}` cannot be used in an import"),
            self.peek_span(),
            format!(
                "set `name = \"{suggested_name}\"` in `hew.toml` and import `{suggested_name}`"
            ),
        );
        true
    }

    pub(crate) fn parse_const_decl(
        &mut self,
        visibility: Visibility,
        doc_comment: Option<String>,
    ) -> Option<ConstDecl> {
        let name = self.expect_ident()?;
        self.expect(&Token::Colon)?;
        let ty = self.parse_type()?;
        self.expect(&Token::Equal)?;
        let value = self.parse_expr()?;
        self.expect(&Token::Semicolon)?;

        Some(ConstDecl {
            visibility,
            name,
            ty,
            value,
            doc_comment,
        })
    }
}
