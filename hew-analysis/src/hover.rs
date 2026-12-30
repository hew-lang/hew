//! Hover analysis: produce rich hover information for identifiers and expressions.

use hew_parser::ast::{CallableParameter, Ident, ParameterOwnership};

use hew_parser::ast::{
    Block, ConditionItem, Expr, FnDecl, Item, Param, Pattern, RecordKind, Span, Stmt, TraitBound,
    TraitItem, TypeBodyItem, TypeExpr,
};
use hew_parser::ParseResult;
use hew_types::check::scope::Resolution;
use hew_types::check::{FnSig, SpanKey, TypeDef, TypeDefKind};
use hew_types::method_resolution;
use hew_types::{ResolvedTy, Ty, TypeCheckOutput, VariantDef};

use crate::{HoverResult, OffsetSpan};

/// Compute hover information at the given byte offset.
///
/// Returns a `HoverResult` with markdown contents and an optional span, or
/// `None` if there is nothing meaningful to display at this position.
#[must_use]
pub fn hover(
    source: &str,
    parse_result: &hew_parser::ParseResult,
    type_output: Option<&TypeCheckOutput>,
    offset: usize,
) -> Option<HoverResult> {
    let word = crate::util::word_at_offset(source, offset);
    let simple_word = crate::util::simple_word_at_offset(source, offset);

    let type_output = type_output?;
    if let Some((span, input)) = type_output.source_input_at(0, offset) {
        return Some(HoverResult {
            contents: format!("`{}` ({} bytes)", input.display_path, input.size),
            span: Some(crate::OffsetSpan {
                start: span.start,
                end: span.end,
            }),
        });
    }

    if let Some((word, word_span)) = &simple_word {
        if let Some(result) =
            blocking_on_hover(source, parse_result, type_output, word, *word_span, offset)
        {
            return Some(result);
        }
        if let Some(result) = regex_object_hover(type_output, word, *word_span) {
            return Some(result);
        }

        if let Some(result) =
            hover_param_at_offset(parse_result, type_output, word, *word_span, offset)
        {
            return Some(result);
        }

        if let Some(result) =
            hover_binding_at_offset(parse_result, type_output, word, *word_span, offset)
        {
            return Some(result);
        }
    }

    if let Some(result) = hover_field_at_offset(source, parse_result, type_output, offset) {
        return Some(result);
    }

    if let Some(result) = hover_callee(source, type_output, offset) {
        return Some(result);
    }

    // Fall back to narrowest expression type that covers this offset.
    let mut best: Option<(&SpanKey, &Ty)> = None;
    for (span_key, ty) in &type_output.expr_types {
        // The source passed to hover is the root editor buffer. An imported
        // module may have the same offsets with an unrelated type.
        if span_key.module_idx != 0 {
            continue;
        }
        if span_key.start <= offset && offset <= span_key.end {
            match best {
                Some((prev, _)) if (span_key.end - span_key.start) < (prev.end - prev.start) => {
                    best = Some((span_key, ty));
                }
                None => {
                    best = Some((span_key, ty));
                }
                _ => {}
            }
        }
    }

    best.and_then(|(span_key, ty)| {
        let snippet = source.get(span_key.start..span_key.end)?;
        let value = render_checked_expr_hover(type_output, span_key, snippet, ty);
        Some(HoverResult {
            contents: value,
            span: Some(OffsetSpan {
                start: span_key.start,
                end: span_key.end,
            }),
        })
    })
    .or_else(|| {
        word.as_ref().and_then(|word| {
            // A declaration's own name shows what it declares.
            let declared =
                crate::identity::declaration_at(type_output, source, parse_result, offset)
                    .and_then(|(_, resolution)| {
                        crate::identity::declaration_signature(type_output, resolution)
                    });
            let sig = declared.or_else(|| {
                let resolved = crate::identity::resolution_at(type_output, 0, offset)
                    .map(|(_, resolution)| resolution);
                crate::identity::lexical_signature(type_output, resolved, word, offset)
            });
            if let Some(sig) = sig {
                let hover_text = format_fn_signature(word, sig);
                return Some(HoverResult {
                    contents: hover_text,
                    span: None,
                });
            }

            hover_named_type(type_output, word)
        })
    })
}

/// The signature and documentation of the function or method whose name is
/// under the cursor in a call.
fn hover_callee(source: &str, output: &TypeCheckOutput, offset: usize) -> Option<HoverResult> {
    let (word, span) = crate::util::simple_word_at_offset(source, offset)?;
    let after_fn = source[..span.start].trim_end().ends_with("fn");
    if after_fn || !source[span.end..].trim_start().starts_with('(') {
        return None;
    }
    let resolved = crate::identity::resolution_at(output, 0, offset);
    let declared = match resolved {
        Some((_, resolution @ (Resolution::Def(id) | Resolution::Member(id)))) => {
            crate::identity::declaration_signature(output, resolution)
                .filter(|_| output.defs.name(id).as_str() == word)
        }
        Some((found, _)) if found == span => return None,
        _ => None,
    };
    let actor_call = crate::signature_help::actor_call_signature(output, |call| {
        call.start <= span.start && span.end <= call.end
    })
    .filter(|(handler, _)| output.defs.name(*handler).as_str() == word);
    let sig = match (actor_call, declared) {
        (Some((_, sig)), _) => sig,
        (None, Some(sig)) => sig.clone(),
        (None, None) => match source[..span.start].strip_suffix('.') {
            Some(receiver) => {
                let ty = crate::method_lookup::find_receiver_type(output, receiver.len())?;
                crate::method_lookup::collect_method_sigs_for_receiver(output, ty)
                    .into_iter()
                    .find_map(|(name, sig)| (name == word).then_some(sig))?
            }
            None => crate::identity::lexical_signature(output, None, &word, offset)?.clone(),
        },
    };
    Some(HoverResult {
        contents: format_fn_signature(&word, &sig),
        span: Some(span),
    })
}

/// Keep the declared C return type visible beside the Hew call outcome.
fn blocking_on_hover(
    source: &str,
    parsed: &ParseResult,
    output: &TypeCheckOutput,
    word: &str,
    word_span: OffsetSpan,
    offset: usize,
) -> Option<HoverResult> {
    if word == "blocking_on"
        && parsed.program.items.iter().any(|(item, _)| {
            matches!(item, Item::ExternBlock(block) if block.functions.iter().any(|f|
            f.attributes.iter().any(|a| a.name == "blocking_on" && a.span.contains(&offset))))
        })
    {
        return Some(HoverResult {
            contents: "Borrows one opaque resource exclusively on a dedicated pool. Cancellation waits for C and the optional interrupt hook to return. The call yields `Result<T, OffloadError>`.".into(),
            span: Some(word_span),
        });
    }
    let (span, Resolution::Def(id)) = crate::identity::resolution_at(output, 0, offset)
        .or_else(|| crate::identity::declaration_at(output, source, parsed, offset))?
    else {
        return None;
    };
    let hew_types::extern_table::OffloadKind::BlockingOn {
        parameter,
        interrupt,
    } = output.extern_contracts.offload(id)?
    else {
        return None;
    };
    let sig = output.sigs().of(id)?;
    let param = sig.param_names.get(*parameter)?;
    let hook = interrupt.as_ref().map_or_else(String::new, |(hook, _)| {
        format!(", interrupt: {}", output.defs.name(*hook))
    });
    let signature = format_fn_signature_inline(word, sig);
    let result = sig.return_type.user_facing();
    Some(HoverResult {
        contents: format!(
            "```hew\n#[blocking_on({param}{hook})]\n{signature}\n```\n\n\
             Borrows `{param}` exclusively until C returns. Yields `Result<{result}, OffloadError>`."
        ),
        span: Some(span),
    })
}

/// Show the record fields instead of the compiler's private nominal path.
fn regex_object_hover(
    output: &TypeCheckOutput,
    word: &str,
    span: OffsetSpan,
) -> Option<HoverResult> {
    let occurrence = span.start..span.end;
    let ty = output.expr_types.get(&SpanKey::in_module(&occurrence, 0));
    let binding = output
        .pattern_resolutions
        .iter()
        .find_map(|(key, resolution)| {
            if key.module_idx != 0
                || !matches!(
                    resolution.pattern_kind,
                    hew_types::PatternKind::Regex { .. }
                )
            {
                return None;
            }
            resolution.payload_bindings.first().filter(|binding| {
                binding.def_span.as_ref() == Some(&occurrence) || ty == Some(&binding.ty)
            })
        })?;
    let record = output.types().of_ty(&binding.ty)?;
    let fields = record
        .field_order
        .iter()
        .map(|name| format!("{name}: {}", record.fields[name].user_facing()))
        .collect::<Vec<_>>()
        .join(", ");
    Some(HoverResult {
        contents: format!("```hew\n{word}: {{ {fields} }}\n```"),
        span: Some(span),
    })
}

fn hover_named_type(type_output: &TypeCheckOutput, word: &str) -> Option<HoverResult> {
    let head = type_output.visible_type_head(word)?;
    method_resolution::lookup_type_def(&type_output.defs, &type_output.type_defs, head).map(
        |mut type_def| {
            let receiver = Ty::named_head(
                head,
                type_def
                    .type_params
                    .iter()
                    .copied()
                    .map(Ty::param)
                    .collect(),
            );
            type_def
                .methods
                .extend(crate::method_lookup::collect_method_sigs_for_receiver(
                    type_output,
                    &receiver,
                ));
            HoverResult {
                contents: render_type_def(
                    &type_def,
                    head.nominal()
                        .is_some_and(|id| crate::is_service_interface(type_output, id)),
                ),
                span: None,
            }
        },
    )
}

/// Render a type for hover, preferring the checker-boundary [`ResolvedTy`]
/// form while rendering a neutral placeholder if boundary conversion
/// fails.
struct HoverTypeDisplay {
    body: String,
    fallback_note: Option<String>,
}

fn hover_type_display(ty: &Ty) -> HoverTypeDisplay {
    match ResolvedTy::from_ty(ty) {
        Ok(resolved) => HoverTypeDisplay {
            body: resolved.user_facing().to_string(),
            fallback_note: None,
        },
        Err(err) => HoverTypeDisplay {
            body: "<unknown>".to_string(),
            fallback_note: Some(format!("hover fallback: {err}")),
        },
    }
}

fn append_hover_fallback_notes(contents: &mut String, notes: impl IntoIterator<Item = String>) {
    let notes: Vec<String> = notes.into_iter().collect();
    if notes.is_empty() {
        return;
    }
    contents.push_str("\n\n");
    contents.push_str(&notes.join("\n"));
}

fn render_checked_expr_hover(
    output: &TypeCheckOutput,
    key: &SpanKey,
    snippet: &str,
    ty: &Ty,
) -> String {
    if let (Some(target), Some(Resolution::Local(binding))) = (
        output.numeric_operand_coercions.get(key),
        output.resolutions.get(key),
    ) {
        if let Some(source) = output.resolved_binding_types.get(binding) {
            return format!(
                "{}\n\nWidened to `{}` here.",
                render_expr_hover(snippet, &source.to_ty()),
                target.user_facing()
            );
        }
    }
    render_expr_hover(snippet, ty)
}

fn render_expr_hover(snippet: &str, ty: &Ty) -> String {
    if let Ty::Function { params, ret, .. } = ty {
        let param_displays: Vec<HoverTypeDisplay> = params
            .iter()
            .map(|param| {
                let mut display = fn_component_display(&param.ty);
                display
                    .body
                    .insert_str(0, parameter_prefix(param.ownership));
                display
            })
            .collect();
        let param_list: Vec<String> = param_displays
            .iter()
            .map(|display| display.body.clone())
            .collect();
        let ret_display = fn_component_display(ret);
        let mut contents = format!(
            "```hew\nfn {snippet}({}) -> {ret_text}\n```",
            param_list.join(", "),
            ret_text = ret_display.body
        );
        append_hover_fallback_notes(
            &mut contents,
            param_displays
                .into_iter()
                .filter_map(|display| display.fallback_note)
                .chain(ret_display.fallback_note),
        );
        return contents;
    }
    let display = hover_type_display(ty);
    let mut contents = format!("```hew\n{snippet}: {}\n```", display.body);
    append_hover_fallback_notes(&mut contents, display.fallback_note);
    contents
}

fn fn_component_display(ty: &Ty) -> HoverTypeDisplay {
    hover_type_display(ty)
}

fn hover_param_at_offset(
    parse_result: &ParseResult,
    type_output: &TypeCheckOutput,
    word: &str,
    word_span: OffsetSpan,
    offset: usize,
) -> Option<HoverResult> {
    for (item, _) in &parse_result.program.items {
        if let Some(result) = hover_param_in_item(item, type_output, word, word_span, offset) {
            return Some(result);
        }
    }
    None
}

fn hover_binding_at_offset(
    parse_result: &ParseResult,
    type_output: &TypeCheckOutput,
    word: &str,
    word_span: OffsetSpan,
    offset: usize,
) -> Option<HoverResult> {
    for (item, _) in &parse_result.program.items {
        if let Some(result) = hover_binding_in_item(item, type_output, word, word_span, offset) {
            return Some(result);
        }
    }
    None
}

fn hover_field_at_offset(
    source: &str,
    parse_result: &ParseResult,
    type_output: &TypeCheckOutput,
    offset: usize,
) -> Option<HoverResult> {
    hover_field_declaration_at_offset(source, parse_result, type_output, offset)
        .or_else(|| hover_field_access_at_offset(source, type_output, offset))
}

/// Locate a field declaration's identifier span (`name: Type`) while skipping
/// line, doc, and nested block comments as well as attribute literals.
///
/// When `ty_span` has a valid start after `search_from`, the field identifier is
/// the non-comment token immediately preceding the final `:` before `ty_span.start`.
/// For synthetic ASTs without a type span, scans forward from `search_from` over
/// non-comment tokens and prefers a match followed by `:`.
fn find_field_name_span(
    source: &str,
    search_from: usize,
    ty_span: &Span,
    name: &str,
) -> Option<OffsetSpan> {
    if ty_span.start > search_from && ty_span.start <= source.len() {
        if let Some(slice) = source.get(search_from..ty_span.start) {
            let mut prev: Option<hew_lexer::Span> = None;
            let mut last: Option<(hew_lexer::Token<'_>, hew_lexer::Span)> = None;
            for (tok, tok_span) in hew_lexer::Lexer::new(slice) {
                if matches!(
                    tok,
                    hew_lexer::Token::DocComment(_) | hew_lexer::Token::InnerDocComment(_)
                ) {
                    continue;
                }
                prev = last.map(|(_, span)| span);
                last = Some((tok, tok_span));
            }
            if let (Some(name_span), Some((hew_lexer::Token::Colon, _))) = (prev, last) {
                if slice.get(name_span.start..name_span.end) == Some(name) {
                    return Some(OffsetSpan {
                        start: search_from + name_span.start,
                        end: search_from + name_span.end,
                    });
                }
            }
        }
    }

    let tail = source.get(search_from..)?;
    let mut tokens = hew_lexer::Lexer::new(tail)
        .filter(|(tok, _)| {
            !matches!(
                tok,
                hew_lexer::Token::DocComment(_) | hew_lexer::Token::InnerDocComment(_)
            )
        })
        .peekable();
    let mut first_match = None;
    while let Some((_, tok_span)) = tokens.next() {
        if tail.get(tok_span.start..tok_span.end) == Some(name) {
            let abs = OffsetSpan {
                start: search_from + tok_span.start,
                end: search_from + tok_span.end,
            };
            if matches!(tokens.peek(), Some((hew_lexer::Token::Colon, _))) {
                return Some(abs);
            }
            first_match.get_or_insert(abs);
        }
    }
    first_match
}

fn find_non_comment_token_span(source: &str, search_from: usize, name: &str) -> Option<OffsetSpan> {
    let tail = source.get(search_from..)?;
    for (tok, tok_span) in hew_lexer::Lexer::new(tail) {
        if matches!(
            tok,
            hew_lexer::Token::DocComment(_) | hew_lexer::Token::InnerDocComment(_)
        ) {
            continue;
        }
        if tail.get(tok_span.start..tok_span.end) == Some(name) {
            return Some(OffsetSpan {
                start: search_from + tok_span.start,
                end: search_from + tok_span.end,
            });
        }
    }
    None
}

fn hover_field_declaration_at_offset(
    source: &str,
    parse_result: &ParseResult,
    type_output: &TypeCheckOutput,
    offset: usize,
) -> Option<HoverResult> {
    for (item, item_span) in &parse_result.program.items {
        if !span_contains_offset(item_span, offset) {
            continue;
        }
        match item {
            Item::TypeDecl(type_decl) => {
                let mut search_from = item_span.start;
                for body_item in &type_decl.body {
                    match body_item {
                        TypeBodyItem::Field { name, ty, .. } => {
                            let span = find_field_name_span(
                                source,
                                search_from,
                                &ty.1,
                                name.name.as_str(),
                            );
                            if let Some(span) = span {
                                if span.start <= offset && offset < span.end {
                                    let ty_text = type_output
                                        .resolved_annotation_types
                                        .get(&SpanKey::in_module(&ty.1, 0))
                                        .map_or_else(
                                            || format_type_expr_hover(&ty.0),
                                            |ty| ty.user_facing().to_string(),
                                        );
                                    return Some(field_hover_result(
                                        name.name.as_str(),
                                        &ty_text,
                                        span,
                                    ));
                                }
                                search_from = ty.1.end.max(span.end);
                            } else {
                                search_from = search_from.max(ty.1.end);
                            }
                        }
                        TypeBodyItem::Variant(variant) => {
                            if variant.span.end > search_from && variant.span.end <= source.len() {
                                search_from = variant.span.end;
                            } else if let Some(span) = find_non_comment_token_span(
                                source,
                                search_from,
                                variant.name.name.as_str(),
                            ) {
                                search_from = span.end;
                            }
                        }
                    }
                }
            }
            Item::Record(record_decl) => {
                // Tuple-form records have no named fields.
                if let RecordKind::Named(fields) = &record_decl.kind {
                    let mut search_from = item_span.start;
                    for field in fields {
                        let span = find_field_name_span(
                            source,
                            search_from,
                            &field.ty.1,
                            field.name.name.as_str(),
                        );
                        if let Some(span) = span {
                            if span.start <= offset && offset < span.end {
                                let ty_text = type_output
                                    .resolved_annotation_types
                                    .get(&SpanKey::in_module(&field.ty.1, 0))
                                    .map_or_else(
                                        || format_type_expr_hover(&field.ty.0),
                                        |ty| ty.user_facing().to_string(),
                                    );
                                return Some(field_hover_result(
                                    field.name.name.as_str(),
                                    &ty_text,
                                    span,
                                ));
                            }
                            search_from = field.ty.1.end.max(span.end);
                        } else {
                            search_from = search_from.max(field.ty.1.end);
                        }
                    }
                }
            }
            _ => {}
        }
    }
    None
}

fn hover_field_access_at_offset(
    source: &str,
    type_output: &TypeCheckOutput,
    offset: usize,
) -> Option<HoverResult> {
    let (field_name, field_span) = crate::util::simple_word_at_offset(source, offset)?;
    if let Some((_, hew_types::check::scope::Resolution::Field(owner, index))) =
        crate::identity::resolution_at(type_output, 0, offset)
    {
        let type_def = type_output.type_defs.get(&owner)?;
        let declared_name = type_def.field_order.get(index as usize)?;
        let field_ty = type_def.fields.get(declared_name)?;
        return Some(field_hover_result(
            declared_name,
            &field_ty.user_facing().to_string(),
            field_span,
        ));
    }
    let receiver_end = crate::definition::find_field_receiver_end(source, field_span.start)?;
    let receiver_ty = crate::method_lookup::find_receiver_type(type_output, receiver_end)?;
    let declaration = receiver_ty.head()?.declaration(&type_output.defs)?;
    let type_def = type_output.type_defs.get(&declaration)?;
    let field_ty = type_def.fields.get(&field_name)?;
    Some(field_hover_result(
        &field_name,
        &field_ty.user_facing().to_string(),
        field_span,
    ))
}

fn field_hover_result(name: &str, ty_text: &str, span: OffsetSpan) -> HoverResult {
    HoverResult {
        contents: format!("```hew\n(field) {name}: {ty_text};\n```"),
        span: Some(span),
    }
}

#[allow(
    clippy::too_many_lines,
    reason = "explicit item traversal keeps hover binding scope checks readable"
)]
fn hover_binding_in_item(
    item: &Item,
    type_output: &TypeCheckOutput,
    word: &str,
    word_span: OffsetSpan,
    offset: usize,
) -> Option<HoverResult> {
    match item {
        Item::Function(function) => {
            hover_binding_in_block(&function.body, type_output, word, word_span, offset)
        }
        Item::Actor(actor) => {
            if let Some(init) = &actor.init {
                if let Some(result) =
                    hover_binding_in_block(&init.body, type_output, word, word_span, offset)
                {
                    return Some(result);
                }
            }
            for recv in &actor.receive_fns {
                if let Some(result) =
                    hover_binding_in_block(&recv.body, type_output, word, word_span, offset)
                {
                    return Some(result);
                }
            }
            for method in &actor.methods {
                if let Some(result) =
                    hover_binding_in_block(&method.body, type_output, word, word_span, offset)
                {
                    return Some(result);
                }
            }
            None
        }
        Item::Impl(impl_decl) => {
            for method in &impl_decl.methods {
                if let Some(result) =
                    hover_binding_in_block(&method.body, type_output, word, word_span, offset)
                {
                    return Some(result);
                }
            }
            None
        }
        Item::Trait(trait_decl) => {
            for trait_item in &trait_decl.items {
                if let TraitItem::Method(method) = trait_item {
                    if let Some(body) = &method.body {
                        if let Some(result) =
                            hover_binding_in_block(body, type_output, word, word_span, offset)
                        {
                            return Some(result);
                        }
                    }
                }
            }
            None
        }
        Item::Machine(machine) => {
            for (_, hook) in machine.state_hooks() {
                if let Some(result) =
                    hover_binding_in_block(hook, type_output, word, word_span, offset)
                {
                    return Some(result);
                }
            }
            for transition in machine.authored_transitions() {
                // A braced transition body parses to `Expr::Block`, and
                // `hover_binding_in_expr` expects an already-unwrapped trailing
                // expression, so a block has to be walked as one — the same way
                // the guard below is.
                let body_hover = match &transition.body.0 {
                    Expr::Block(block) => {
                        hover_binding_in_block(block, type_output, word, word_span, offset)
                    }
                    body => hover_binding_in_expr(body, type_output, word, word_span, offset),
                };
                if let Some(result) = body_hover {
                    return Some(result);
                }
                // Guard expressions may reference bound names.
                if let Some((Expr::Block(block), _)) = &transition.guard {
                    if let Some(result) =
                        hover_binding_in_block(block, type_output, word, word_span, offset)
                    {
                        return Some(result);
                    }
                }
            }
            None
        }
        Item::Supervisor(_) => {
            // Supervisors hold only declarative child specs; no executable
            // bodies contain pattern bindings to hover.
            None
        }
        _ => None,
    }
}

fn hover_binding_in_block(
    block: &Block,
    type_output: &TypeCheckOutput,
    word: &str,
    word_span: OffsetSpan,
    offset: usize,
) -> Option<HoverResult> {
    for (stmt, stmt_span) in &block.stmts {
        if let Some(result) =
            hover_binding_in_stmt(stmt, stmt_span, type_output, word, word_span, offset)
        {
            return Some(result);
        }
    }
    // Also walk the trailing expression — an `if`/`match` in tail position is
    // value-bearing and may contain pattern bindings (if let, match arms).
    if let Some(trailing) = &block.trailing_expr {
        if let Some(result) =
            hover_binding_in_expr(&trailing.0, type_output, word, word_span, offset)
        {
            return Some(result);
        }
    }
    None
}

/// Walk the tail-position expression forms that introduce pattern bindings:
/// `Expr::If`, `Expr::IfLet` and `Expr::Match`. Other forms fall to the
/// caller's expression-type fallback.
fn hover_binding_in_expr(
    expr: &Expr,
    type_output: &TypeCheckOutput,
    word: &str,
    word_span: OffsetSpan,
    offset: usize,
) -> Option<HoverResult> {
    match expr {
        Expr::If {
            then_block,
            else_block,
            ..
        } => {
            if let Expr::Block(block) = &then_block.0 {
                if let Some(result) =
                    hover_binding_in_block(block, type_output, word, word_span, offset)
                {
                    return Some(result);
                }
            }
            if let Some(else_expr) = else_block {
                match &else_expr.0 {
                    Expr::Block(block) => {
                        return hover_binding_in_block(block, type_output, word, word_span, offset);
                    }
                    nested_if @ Expr::If { .. } => {
                        return hover_binding_in_expr(
                            nested_if,
                            type_output,
                            word,
                            word_span,
                            offset,
                        );
                    }
                    _ => {}
                }
            }
            None
        }
        Expr::IfLet {
            conditions,
            body,
            else_body,
        } => {
            for item in conditions {
                let ConditionItem::Let { pattern, expr } = item else {
                    continue;
                };
                let Some(source_ty) = type_output.expr_types.get(&SpanKey::in_module(&expr.1, 0))
                else {
                    continue;
                };
                if let Some(result) = hover_pattern_binding(
                    pattern,
                    source_ty,
                    type_output.types(),
                    word,
                    word_span,
                    offset,
                ) {
                    return Some(result);
                }
            }
            if let Some(result) = hover_binding_in_block(body, type_output, word, word_span, offset)
            {
                return Some(result);
            }
            else_body.as_ref().and_then(|else_expr| {
                hover_binding_in_expr(&else_expr.0, type_output, word, word_span, offset)
            })
        }
        Expr::Match { scrutinee, arms } => type_output
            .expr_types
            .get(&SpanKey::in_module(&scrutinee.1, 0))
            .and_then(|scrutinee_ty| {
                arms.iter().find_map(|arm| {
                    hover_pattern_binding(
                        &arm.pattern,
                        scrutinee_ty,
                        type_output.types(),
                        word,
                        word_span,
                        offset,
                    )
                })
            }),
        _ => None,
    }
}

#[allow(
    clippy::too_many_lines,
    reason = "explicit statement traversal keeps hover binding scope checks readable"
)]
fn hover_binding_in_stmt(
    stmt: &Stmt,
    stmt_span: &Span,
    type_output: &TypeCheckOutput,
    word: &str,
    word_span: OffsetSpan,
    offset: usize,
) -> Option<HoverResult> {
    match stmt {
        Stmt::Let {
            pattern, ty, value, ..
        } => {
            find_binding_name(pattern, word, offset)?;
            let ty_text = if let Some((type_expr, _)) = ty {
                format_type_expr_hover(type_expr)
            } else {
                let (_, value_span) = value.as_ref()?;
                let span_key = SpanKey {
                    start: value_span.start,
                    end: value_span.end,
                    module_idx: 0,
                };
                type_output
                    .expr_types
                    .get(&span_key)?
                    .user_facing()
                    .to_string()
            };
            Some(HoverResult {
                contents: format!("```hew\n{word}: {ty_text}\n```"),
                span: Some(word_span),
            })
        }
        Stmt::Var {
            name, ty, value, ..
        } => {
            if !is_var_name_span(
                stmt_span,
                word,
                word_span,
                offset,
                name.name.as_str(),
                ty.as_ref(),
                value.as_ref(),
            ) {
                return None;
            }
            let ty_text = if let Some((type_expr, _)) = ty {
                format_type_expr_hover(type_expr)
            } else {
                let (_, value_span) = value.as_ref()?;
                let span_key = SpanKey {
                    start: value_span.start,
                    end: value_span.end,
                    module_idx: 0,
                };
                type_output
                    .expr_types
                    .get(&span_key)?
                    .user_facing()
                    .to_string()
            };
            Some(HoverResult {
                contents: format!("```hew\n{word}: {ty_text}\n```"),
                span: Some(word_span),
            })
        }
        Stmt::If {
            then_block,
            else_block,
            ..
        } => {
            if let Some(result) =
                hover_binding_in_block(then_block, type_output, word, word_span, offset)
            {
                return Some(result);
            }
            let Some(else_block) = else_block else {
                return None;
            };
            if let Some(if_stmt) = &else_block.if_stmt {
                if let Some(result) = hover_binding_in_stmt(
                    &if_stmt.0,
                    &if_stmt.1,
                    type_output,
                    word,
                    word_span,
                    offset,
                ) {
                    return Some(result);
                }
            }
            else_block.block.as_ref().and_then(|block| {
                hover_binding_in_block(block, type_output, word, word_span, offset)
            })
        }
        Stmt::IfLet {
            conditions,
            body,
            else_body,
        } => {
            for item in conditions {
                let ConditionItem::Let { pattern, expr } = item else {
                    continue;
                };
                let Some(source_ty) = type_output.expr_types.get(&SpanKey::in_module(&expr.1, 0))
                else {
                    continue;
                };
                if let Some(result) = hover_pattern_binding(
                    pattern,
                    source_ty,
                    type_output.types(),
                    word,
                    word_span,
                    offset,
                ) {
                    return Some(result);
                }
            }
            if let Some(result) = hover_binding_in_block(body, type_output, word, word_span, offset)
            {
                return Some(result);
            }
            else_body.as_ref().and_then(|else_expr| {
                hover_binding_in_expr(&else_expr.0, type_output, word, word_span, offset)
            })
        }
        Stmt::For { pattern, body, .. } => {
            if let Some(plan) = type_output
                .for_loop_plans
                .get(&SpanKey::in_module(stmt_span, 0))
            {
                if let Some(result) = hover_pattern_binding(
                    pattern,
                    &plan.item_type,
                    type_output.types(),
                    word,
                    word_span,
                    offset,
                ) {
                    return Some(result);
                }
            }
            hover_binding_in_block(body, type_output, word, word_span, offset)
        }
        Stmt::Loop { body, .. } | Stmt::While { body, .. } => {
            hover_binding_in_block(body, type_output, word, word_span, offset)
        }
        Stmt::WhileLet {
            conditions, body, ..
        } => {
            for item in conditions {
                let ConditionItem::Let { pattern, expr } = item else {
                    continue;
                };
                let Some(source_ty) = type_output.expr_types.get(&SpanKey::in_module(&expr.1, 0))
                else {
                    continue;
                };
                if let Some(result) = hover_pattern_binding(
                    pattern,
                    source_ty,
                    type_output.types(),
                    word,
                    word_span,
                    offset,
                ) {
                    return Some(result);
                }
            }
            hover_binding_in_block(body, type_output, word, word_span, offset)
        }
        Stmt::Match { scrutinee, arms } => type_output
            .expr_types
            .get(&SpanKey::in_module(&scrutinee.1, 0))
            .and_then(|scrutinee_ty| {
                arms.iter().find_map(|arm| {
                    hover_pattern_binding(
                        &arm.pattern,
                        scrutinee_ty,
                        type_output.types(),
                        word,
                        word_span,
                        offset,
                    )
                })
            }),
        _ => None,
    }
}

fn hover_pattern_binding(
    pattern: &(Pattern, Span),
    source_ty: &Ty,
    types: hew_types::check::TypeDefView<'_>,
    word: &str,
    word_span: OffsetSpan,
    offset: usize,
) -> Option<HoverResult> {
    let binding_ty = find_pattern_binding_type(pattern, source_ty, types, word, offset)?;
    Some(HoverResult {
        contents: format!("```hew\n{word}: {}\n```", binding_ty.user_facing()),
        span: Some(word_span),
    })
}

fn nominal_path_leaf(path: &hew_parser::ast::Path) -> Option<&str> {
    path.segments.last().map(|(ident, _)| ident.name.as_str())
}

#[expect(
    clippy::too_many_lines,
    reason = "binding hover traverses every origin-preserving pattern payload shape"
)]
fn find_pattern_binding_type(
    pattern: &(Pattern, Span),
    source_ty: &Ty,
    types: hew_types::check::TypeDefView<'_>,
    word: &str,
    offset: usize,
) -> Option<Ty> {
    if !span_contains_offset(&pattern.1, offset) {
        return None;
    }
    match &pattern.0 {
        Pattern::Identifier(name) => (name.name.as_str() == word).then(|| source_ty.clone()),
        Pattern::NominalPath {
            path: one_path,
            payload: Some(hew_parser::ast::NominalPatternPayload::Tuple(patterns)),
        } if one_path.segments.len() == 1 => {
            let name = &one_path.to_string();
            constructor_payload_tys(source_ty, name, types).and_then(|payload_tys| {
                patterns
                    .iter()
                    .zip(payload_tys.iter())
                    .find_map(|(pattern, payload_ty)| {
                        find_pattern_binding_type(pattern, payload_ty, types, word, offset)
                    })
            })
        }
        Pattern::NominalPath {
            path: one_path,
            payload: Some(hew_parser::ast::NominalPatternPayload::Record { fields, .. }),
        } if one_path.segments.len() == 1 => fields.iter().find_map(|field| {
            let name = &one_path.to_string();
            let field_ty =
                struct_pattern_field_ty(source_ty, name, field.name.name.as_str(), types)?;
            field.pattern.as_ref().and_then(|pattern| {
                find_pattern_binding_type(pattern, &field_ty, types, word, offset)
            })
        }),
        Pattern::RecordShorthand { fields, .. } => fields.iter().find_map(|field| {
            let type_name = source_ty.type_name()?;
            let field_ty =
                struct_pattern_field_ty(source_ty, type_name, field.name.name.as_str(), types)?;
            field.pattern.as_ref().and_then(|pattern| {
                find_pattern_binding_type(pattern, &field_ty, types, word, offset)
            })
        }),
        Pattern::Tuple(patterns) => {
            let Ty::Tuple(elem_tys) = source_ty else {
                return None;
            };
            patterns
                .iter()
                .zip(elem_tys.iter())
                .find_map(|(pattern, elem_ty)| {
                    find_pattern_binding_type(pattern, elem_ty, types, word, offset)
                })
        }
        Pattern::Or(alternatives) => alternatives.iter().find_map(|alternative| {
            find_pattern_binding_type(alternative, source_ty, types, word, offset)
        }),
        Pattern::Regex {
            captures, binding, ..
        } => {
            binding.as_ref()?;
            // A group the expression can skip has an optional string result.
            captures
                .iter()
                .find(|c| c.name.name.as_str() == word && span_contains_offset(&c.span, offset))
                .map(|group| {
                    if group.required {
                        Ty::String
                    } else {
                        Ty::option(Ty::String)
                    }
                })
        }
        Pattern::NominalPath { path, payload } => match payload.as_ref() {
            None => None,
            Some(hew_parser::ast::NominalPatternPayload::Tuple(patterns)) => {
                let name = nominal_path_leaf(path)?;
                constructor_payload_tys(source_ty, name, types).and_then(|payload_tys| {
                    patterns
                        .iter()
                        .zip(payload_tys.iter())
                        .find_map(|(pattern, payload_ty)| {
                            find_pattern_binding_type(pattern, payload_ty, types, word, offset)
                        })
                })
            }
            Some(hew_parser::ast::NominalPatternPayload::Record { fields, .. }) => {
                let name = nominal_path_leaf(path)?;
                fields.iter().find_map(|field| {
                    let field_ty =
                        struct_pattern_field_ty(source_ty, name, field.name.name.as_str(), types)?;
                    field.pattern.as_ref().and_then(|pattern| {
                        find_pattern_binding_type(pattern, &field_ty, types, word, offset)
                    })
                })
            }
        },
        Pattern::ContextVariant(context) => match context.payload.as_ref() {
            None => None,
            Some(hew_parser::ast::NominalPatternPayload::Tuple(patterns)) => {
                constructor_payload_tys(source_ty, context.name.name.as_str(), types).and_then(
                    |payload_tys| {
                        patterns
                            .iter()
                            .zip(payload_tys.iter())
                            .find_map(|(pattern, payload_ty)| {
                                find_pattern_binding_type(pattern, payload_ty, types, word, offset)
                            })
                    },
                )
            }
            Some(hew_parser::ast::NominalPatternPayload::Record { fields, .. }) => {
                fields.iter().find_map(|field| {
                    let field_ty = struct_pattern_field_ty(
                        source_ty,
                        context.name.name.as_str(),
                        field.name.name.as_str(),
                        types,
                    )?;
                    field.pattern.as_ref().and_then(|pattern| {
                        find_pattern_binding_type(pattern, &field_ty, types, word, offset)
                    })
                })
            }
        },
        Pattern::Wildcard | Pattern::Literal(_) | Pattern::Range { .. } => None,
    }
}

fn find_binding_name(pattern: &(Pattern, Span), word: &str, offset: usize) -> Option<()> {
    if !span_contains_offset(&pattern.1, offset) {
        return None;
    }
    match &pattern.0 {
        Pattern::Identifier(name) => (name.name.as_str() == word).then_some(()),
        Pattern::Tuple(patterns) => patterns
            .iter()
            .find_map(|pattern| find_binding_name(pattern, word, offset)),
        Pattern::RecordShorthand { fields, .. } => fields.iter().find_map(|field| {
            field
                .pattern
                .as_ref()
                .and_then(|pattern| find_binding_name(pattern, word, offset))
        }),
        Pattern::Or(alternatives) => alternatives
            .iter()
            .find_map(|alternative| find_binding_name(alternative, word, offset)),
        Pattern::Regex { binding, .. } => binding
            .as_ref()
            .filter(|(name, span)| name.name.as_str() == word && span_contains_offset(span, offset))
            .map(|_| ()),
        Pattern::NominalPath { payload, .. } => match payload.as_ref() {
            None => None,
            Some(hew_parser::ast::NominalPatternPayload::Tuple(patterns)) => patterns
                .iter()
                .find_map(|pattern| find_binding_name(pattern, word, offset)),
            Some(hew_parser::ast::NominalPatternPayload::Record { fields, .. }) => {
                fields.iter().find_map(|field| {
                    field
                        .pattern
                        .as_ref()
                        .and_then(|pattern| find_binding_name(pattern, word, offset))
                })
            }
        },
        Pattern::ContextVariant(context) => match context.payload.as_ref() {
            None => None,
            Some(hew_parser::ast::NominalPatternPayload::Tuple(patterns)) => patterns
                .iter()
                .find_map(|pattern| find_binding_name(pattern, word, offset)),
            Some(hew_parser::ast::NominalPatternPayload::Record { fields, .. }) => {
                fields.iter().find_map(|field| {
                    field
                        .pattern
                        .as_ref()
                        .and_then(|pattern| find_binding_name(pattern, word, offset))
                })
            }
        },
        Pattern::Wildcard | Pattern::Literal(_) | Pattern::Range { .. } => None,
    }
}

fn constructor_payload_tys(
    source_ty: &Ty,
    pattern_name: &str,
    types: hew_types::check::TypeDefView<'_>,
) -> Option<Vec<Ty>> {
    let Ty::Named { head, args, .. } = source_ty else {
        return None;
    };
    let type_def = types.of(*head)?;
    let short_name = pattern_name.rsplit("::").next().unwrap_or(pattern_name);
    let VariantDef::Tuple(payload_tys) = type_def.variants.get(short_name)? else {
        return None;
    };
    Some(apply_type_args(payload_tys, &type_def.type_params, args))
}

fn struct_pattern_field_ty(
    source_ty: &Ty,
    pattern_name: &str,
    field_name: &str,
    types: hew_types::check::TypeDefView<'_>,
) -> Option<Ty> {
    let Ty::Named { head, args, .. } = source_ty else {
        return None;
    };
    let type_def = types.of(*head)?;
    let short_name = pattern_name.rsplit("::").next().unwrap_or(pattern_name);
    if let Some(VariantDef::Struct(fields)) = type_def.variants.get(short_name) {
        let field_ty = fields
            .iter()
            .find_map(|(name, ty)| (name == field_name).then(|| ty.clone()))?;
        return Some(apply_type_args_to_ty(
            &field_ty,
            &type_def.type_params,
            args,
        ));
    }
    let field_ty = type_def.fields.get(field_name)?;
    Some(apply_type_args_to_ty(field_ty, &type_def.type_params, args))
}

fn apply_type_args(
    payload_tys: &[Ty],
    type_params: &[hew_types::ParamHead],
    type_args: &[Ty],
) -> Vec<Ty> {
    payload_tys
        .iter()
        .map(|ty| apply_type_args_to_ty(ty, type_params, type_args))
        .collect()
}

fn apply_type_args_to_ty(ty: &Ty, type_params: &[hew_types::ParamHead], type_args: &[Ty]) -> Ty {
    type_params
        .iter()
        .zip(type_args.iter())
        .fold(ty.clone(), |acc, (param, arg)| {
            acc.substitute_type_param(*param, arg)
        })
}

fn is_var_name_span(
    stmt_span: &Span,
    word: &str,
    word_span: OffsetSpan,
    offset: usize,
    name: &str,
    ty: Option<&(TypeExpr, Span)>,
    value: Option<&(hew_parser::ast::Expr, Span)>,
) -> bool {
    if name != word || !span_contains_offset(stmt_span, offset) {
        return false;
    }
    let name_boundary = ty
        .as_ref()
        .map(|(_, span)| span.start)
        .or_else(|| value.as_ref().map(|(_, span)| span.start))
        .unwrap_or(stmt_span.end);
    word_span.start >= stmt_span.start && word_span.end <= name_boundary
}

fn format_type_expr_hover(type_expr: &TypeExpr) -> String {
    match type_expr {
        TypeExpr::QualifiedAssocPath(path) => path.render_with(format_type_expr_hover),
        TypeExpr::Named {
            path: named_path,
            type_args,
        } => {
            let name = &named_path.to_string();
            let base =
                Ty::from_name(name).map_or_else(|| name.clone(), |ty| ty.user_facing().to_string());
            if let Some(type_args) = type_args {
                let args = type_args
                    .iter()
                    .map(|(arg, _)| format_type_expr_hover(arg))
                    .collect::<Vec<_>>()
                    .join(", ");
                format!("{base}<{args}>")
            } else {
                base
            }
        }
        TypeExpr::Result { ok, err } => format!(
            "Result<{}, {}>",
            format_type_expr_hover(&ok.0),
            format_type_expr_hover(&err.0)
        ),
        TypeExpr::Option(inner) => format!("Option<{}>", format_type_expr_hover(&inner.0)),
        TypeExpr::Fallible { success, error } => format!(
            "{} fails {}",
            format_type_expr_hover(&success.0),
            format_type_expr_hover(&error.0)
        ),
        TypeExpr::Tuple(elements) => format!(
            "({})",
            elements
                .iter()
                .map(|(element, _)| format_type_expr_hover(element))
                .collect::<Vec<_>>()
                .join(", ")
        ),
        TypeExpr::Array { element, size } => {
            format!("[{}; {size}]", format_type_expr_hover(&element.0))
        }
        TypeExpr::Slice(element) => format!("[{}]", format_type_expr_hover(&element.0)),
        TypeExpr::Function {
            params,
            return_type,
            capabilities,
            type_params,
        } => format!(
            "fn{capabilities}{}({}) -> {}",
            format_type_parameters_hover(type_params.as_deref().unwrap_or_default()),
            params
                .iter()
                .map(|param| format!(
                    "{}{}",
                    parameter_prefix(param.ownership),
                    format_type_expr_hover(&param.ty.0)
                ))
                .collect::<Vec<_>>()
                .join(", "),
            format_type_expr_hover(&return_type.0)
        ),
        TypeExpr::ActorFn {
            params,
            return_type,
        } => format!(
            "actor({}) -> {}",
            params
                .iter()
                .map(|(param, _)| format_type_expr_hover(param))
                .collect::<Vec<_>>()
                .join(", "),
            format_type_expr_hover(&return_type.0)
        ),
        TypeExpr::Pointer {
            is_mutable,
            pointee,
        } => {
            let mutability = if *is_mutable { "mut" } else { "const" };
            format!("*{mutability} {}", format_type_expr_hover(&pointee.0))
        }
        TypeExpr::Borrow(inner) => format!("&{}", format_type_expr_hover(&inner.0)),
        TypeExpr::TraitObject(bounds) => bounds
            .iter()
            .map(format_trait_bound_hover)
            .collect::<Vec<_>>()
            .join(" + "),
        TypeExpr::Infer => "_".to_string(),
    }
}

fn format_type_parameters_hover(parameters: &[hew_parser::ast::TypeParam]) -> String {
    if parameters.is_empty() {
        return String::new();
    }
    let parameters = parameters
        .iter()
        .map(|parameter| {
            if parameter.bounds.is_empty() {
                parameter.name.to_string()
            } else {
                format!(
                    "{}: {}",
                    parameter.name,
                    parameter
                        .bounds
                        .iter()
                        .map(format_trait_bound_hover)
                        .collect::<Vec<_>>()
                        .join(" + ")
                )
            }
        })
        .collect::<Vec<_>>()
        .join(", ");
    format!("<{parameters}>")
}

fn format_trait_bound_hover(bound: &TraitBound) -> String {
    if let Some(type_args) = &bound.type_args {
        format!(
            "{}<{}>",
            bound.path,
            type_args
                .iter()
                .map(|(arg, _)| format_type_expr_hover(arg))
                .collect::<Vec<_>>()
                .join(", ")
        )
    } else {
        bound.path.to_string()
    }
}

fn hover_param_in_item(
    item: &Item,
    type_output: &TypeCheckOutput,
    word: &str,
    word_span: OffsetSpan,
    offset: usize,
) -> Option<HoverResult> {
    let fn_sigs = type_output.sigs();
    match item {
        Item::Function(function) => hover_param_in_decl(
            &function.fn_span,
            &function.params,
            type_output.visible_callable_signature(function.name.name.as_str()),
            word,
            word_span,
            offset,
        ),
        Item::Actor(actor) => {
            for recv in &actor.receive_fns {
                let key = format!("{}::{}", actor.name, recv.name);
                if let Some(result) = hover_param_in_decl(
                    &recv.span,
                    &recv.params,
                    type_output.visible_callable_signature(&key),
                    word,
                    word_span,
                    offset,
                ) {
                    return Some(result);
                }
            }
            for method in &actor.methods {
                let key = format!("{}::{}", actor.name, method.name);
                if let Some(result) = hover_param_in_method(
                    method,
                    type_output.visible_callable_signature(&key),
                    word,
                    word_span,
                    offset,
                ) {
                    return Some(result);
                }
            }
            None
        }
        Item::Impl(impl_decl) => {
            let root = type_output.defs.root_module();
            for method in &impl_decl.methods {
                let sig = type_output
                    .defs
                    .declarations()
                    .find_map(|(occurrence, declaration)| {
                        (occurrence.module() == root
                            && occurrence.kind() == hew_types::DeclarationKind::ImplMethod
                            && occurrence.span() == method.fn_span)
                            .then_some(declaration)
                    })
                    .and_then(|declaration| fn_sigs.of(declaration));
                if let Some(result) = hover_param_in_method(method, sig, word, word_span, offset) {
                    return Some(result);
                }
            }
            None
        }
        Item::Trait(trait_decl) => {
            for trait_item in &trait_decl.items {
                if let TraitItem::Method(method) = trait_item {
                    let key = format!("{}::{}", trait_decl.name, method.name);
                    if let Some(result) = hover_param_in_decl(
                        &method.span,
                        &method.params,
                        type_output.visible_callable_signature(&key),
                        word,
                        word_span,
                        offset,
                    ) {
                        return Some(result);
                    }
                }
            }
            None
        }
        Item::Machine(machine) => hover_machine_binding(machine, word, word_span, offset),
        Item::Supervisor(_) => {
            // Supervisors carry no callable bodies, so there is no Param list
            // for hover_param_in_decl.
            None
        }
        _ => None,
    }
}

/// A machine body has no Param list, but it does bind `state` and `event`
/// (HEW-SPEC-2026 §3.11.3). Report those with the types the rule refines them
/// to.
fn hover_machine_binding(
    machine: &hew_parser::ast::MachineDecl,
    word: &str,
    word_span: OffsetSpan,
    offset: usize,
) -> Option<HoverResult> {
    let scope = crate::machine_scope::scope_at(machine, offset)?;
    let binding = scope.bindings.iter().find(|binding| binding.name == word)?;
    Some(HoverResult {
        contents: format!("```hew\n{word}: {}\n```", binding.ty),
        span: Some(word_span),
    })
}

fn hover_param_in_method(
    method: &FnDecl,
    sig: Option<&FnSig>,
    word: &str,
    word_span: OffsetSpan,
    offset: usize,
) -> Option<HoverResult> {
    hover_param_in_decl(
        &method.fn_span,
        &method.params,
        sig,
        word,
        word_span,
        offset,
    )
}

fn hover_param_in_decl(
    decl_span: &Span,
    params: &[Param],
    sig: Option<&FnSig>,
    word: &str,
    word_span: OffsetSpan,
    offset: usize,
) -> Option<HoverResult> {
    if !span_contains_offset(decl_span, offset) {
        return None;
    }

    let sig = sig?;
    let param = params
        .iter()
        .find(|param| is_param_name_span(param, word, word_span))?;
    let ty = sig
        .param_names
        .iter()
        .zip(&sig.params)
        .find_map(|(param_name, ty)| (param_name == param.name.name.as_str()).then_some(ty))?;

    Some(HoverResult {
        contents: format!("```hew\n{}\n```", format_named_parameter(word, ty)),
        span: Some(word_span),
    })
}

fn is_param_name_span(param: &Param, word: &str, word_span: OffsetSpan) -> bool {
    if param.name != Ident::new(word) || word_span.end > param.ty.1.start {
        return false;
    }

    param.ty.1.start > word_span.end && param.ty.1.start.saturating_sub(word_span.end) <= 4
}

fn span_contains_offset(span: &Span, offset: usize) -> bool {
    span.is_empty() || (span.start <= offset && offset <= span.end)
}

/// Format a bare function signature line: `fn name(params)[-> ret]`.
#[must_use]
pub fn format_fn_sig_line(name: &str, params: &[String], sig: &FnSig) -> String {
    let ret = if sig.return_type == Ty::Unit {
        String::new()
    } else {
        format!(" -> {}", sig.return_type.user_facing())
    };
    let variadic = match (sig.variadic, params.is_empty()) {
        (false, _) => "",
        (true, true) => "...",
        (true, false) => ", ...",
    };
    format!("fn {name}({}{variadic}){ret}", params.join(", "))
}

/// Format a function signature in a markdown code block for hover display.
#[must_use]
pub fn format_fn_signature(name: &str, sig: &FnSig) -> String {
    let params = format_fn_hover_params(sig);
    let code = format!("```hew\n{}\n```", format_fn_sig_line(name, &params, sig));
    if let Some(doc) = &sig.doc_comment {
        format!("{code}\n\n---\n\n{doc}")
    } else {
        code
    }
}

/// Format a function signature as a single inline line (for embedding in type hover).
#[must_use]
pub fn format_fn_signature_inline(name: &str, sig: &FnSig) -> String {
    let params = format_fn_hover_params(sig);
    format_fn_sig_line(name, &params, sig)
}

fn parameter_prefix(ownership: ParameterOwnership) -> &'static str {
    match ownership {
        ParameterOwnership::Borrow => "",
        ParameterOwnership::Consume => "consume ",
    }
}

pub(crate) fn format_named_parameter(name: &str, param: &CallableParameter<Ty>) -> String {
    format!(
        "{}{name}: {}",
        parameter_prefix(param.ownership),
        param.ty.user_facing()
    )
}

fn format_fn_hover_params(sig: &FnSig) -> Vec<String> {
    sig.params
        .iter()
        .enumerate()
        .map(|(index, ty)| match sig.param_names.get(index) {
            Some(name) if !name.is_empty() => format_named_parameter(name, ty),
            _ => format!("{}{}", parameter_prefix(ty.ownership), ty.ty.user_facing()),
        })
        .collect()
}

/// Format a type definition for hover display.
#[must_use]
pub fn format_type_def_hover(type_def: &TypeDef) -> String {
    render_type_def(type_def, false)
}

fn render_type_def(type_def: &TypeDef, is_interface: bool) -> String {
    use std::fmt::Write;
    let kind_str = match type_def.kind {
        TypeDefKind::Struct => "type",
        TypeDefKind::Enum => "enum",
        TypeDefKind::Actor if is_interface => "interface",
        TypeDefKind::Actor => "actor",
        TypeDefKind::Supervisor => "supervisor",
        TypeDefKind::Machine => "machine",
        TypeDefKind::Record => "record",
    };
    let type_params = if type_def.type_params.is_empty() {
        String::new()
    } else {
        format!(
            "<{}>",
            type_def
                .type_params
                .iter()
                .map(|parameter| parameter.spelling.as_str())
                .collect::<Vec<_>>()
                .join(", ")
        )
    };
    let mut parts = format!("```hew\n{kind_str} {}{type_params}", type_def.name);
    let has_body = !type_def.fields.is_empty()
        || !type_def.variants.is_empty()
        || !type_def.methods.is_empty();
    if has_body {
        parts.push_str(" {\n");
        for (field_name, field_ty) in &type_def.fields {
            if type_def.kind == TypeDefKind::Actor {
                // TypeDef does not carry actor-field mutability. Keep the
                // field visible without claiming `let` or `var` for it.
                let _ = writeln!(
                    parts,
                    "    // state {field_name}: {}",
                    field_ty.user_facing()
                );
            } else {
                let _ = writeln!(parts, "    {field_name}: {};", field_ty.user_facing());
            }
        }
        for (variant_name, payload) in &type_def.variants {
            match payload {
                VariantDef::Unit => {
                    let _ = writeln!(parts, "    {variant_name};");
                }
                VariantDef::Tuple(types) => {
                    let types: Vec<String> = types
                        .iter()
                        .map(|ty| ty.user_facing().to_string())
                        .collect();
                    let _ = writeln!(parts, "    {variant_name}({});", types.join(", "));
                }
                VariantDef::Struct(fields) => {
                    let fields: Vec<String> = fields
                        .iter()
                        .map(|(n, t)| format!("{n}: {};", t.user_facing()))
                        .collect();
                    let _ = writeln!(parts, "    {variant_name} {{ {} }}", fields.join(" "));
                }
            }
        }
        for (method_name, sig) in &type_def.methods {
            let _ = writeln!(
                parts,
                "    {}",
                format_fn_signature_inline(method_name, sig)
            );
        }
        parts.push('}');
    }
    parts.push_str("\n```");
    if let Some(doc) = &type_def.doc_comment {
        format!("{doc}\n\n---\n\n{parts}")
    } else {
        parts
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use hew_types::module_registry::ModuleRegistry;
    use std::collections::{HashMap, HashSet};

    fn make_fn_sig(param_names: Vec<&str>, params: Vec<Ty>, ret: Ty) -> FnSig {
        FnSig {
            param_names: param_names.into_iter().map(String::from).collect(),
            params: params
                .into_iter()
                .map(CallableParameter::borrowed)
                .collect(),
            return_type: ret,
            ..FnSig::default()
        }
    }

    fn make_tc_with_fn(name: &str, sig: FnSig) -> TypeCheckOutput {
        let fn_sig_parts =
            hew_types::check::FnSigFixture::new([(name.to_string(), sig)]).into_parts();
        TypeCheckOutput {
            expr_types: HashMap::new(),
            resolved_expr_types: HashMap::new(),
            resolved_binding_types: HashMap::new(),
            is_type_patterns: HashMap::new(),
            assign_target_kinds: HashMap::new(),
            assign_target_shapes: HashMap::new(),
            errors: vec![],
            warnings: vec![],
            type_defs: HashMap::new(),
            fn_sigs: fn_sig_parts.0,
            defs: fn_sig_parts.1,
            root_value_bindings: HashSet::new(),
            handle_bearing_structs: std::collections::HashSet::new(),
            resource_close: HashMap::new(),
            linear_abandon: HashMap::new(),
            opaque_resource_candidates: hew_types::check::OpaqueResourceCandidateGraph::default(),
            cycle_capable_actors: HashSet::new(),
            user_modules: HashSet::new(),
            call_type_args: HashMap::new(),
            record_init_type_args: HashMap::new(),
            intrinsic_declarations: HashMap::new(),
            stack_hints: Vec::new(),
            actor_handler_state_guards: HashMap::new(),
            supervisor_child_slots: HashMap::new(),
            children_sites: HashMap::new(),
            dyn_trait_coercions: HashMap::new(),
            error_conversions: HashMap::new(),
            dyn_trait_method_calls: HashMap::new(),
            closure_capture_facts: std::collections::HashMap::new(),
            closure_escape_facts: std::collections::HashMap::new(),
            method_call_receiver_kinds: HashMap::new(),
            lowering_facts: HashMap::new(),
            method_call_rewrites: HashMap::new(),
            width_cast_lowerings: HashMap::new(),
            try_width_cast_lowerings: HashMap::new(),
            actor_method_dispatch: HashMap::new(),
            actor_protocol_descriptors: HashMap::new(),
            machine_method_dispatch: HashMap::new(),
            tail_ok_coercions: std::collections::HashSet::new(),
            pattern_resolutions: HashMap::new(),
            pattern_plans: HashMap::new(),
            lang_items: hew_types::LangItemRegistry::new(),
            resolved_calls: HashMap::new(),
            user_clone_record_seeds: vec![],
            import_type_name_aliases: HashMap::new(),
            ..TypeCheckOutput::default()
        }
    }

    fn type_check(pr: &hew_parser::ParseResult) -> TypeCheckOutput {
        let registry = ModuleRegistry::new(vec![]);
        let mut checker = hew_types::Checker::new(registry);
        checker.check_program(&pr.program)
    }

    #[test]
    fn a_called_name_shows_its_signature_and_documentation() {
        let source = "/// Double `n`.\nfn twice(n: i64) -> i64 { n * 2 }\ntype Jar { size: i64; }\nimpl Jar {\n    /// Room left.\n    fn room(self) -> i64 { self.size }\n}\nfn main() {\n    let jar = Jar { size: twice(2) };\n    println(jar.room());\n}\n";
        let parsed = hew_parser::parse(source);
        let output = type_check(&parsed);
        assert!(output.errors.is_empty(), "{:?}", output.errors);
        for (call, signature, doc) in [
            ("twice(2)", "fn twice(n: i64) -> i64", "Double `n`."),
            ("room())", "fn room() -> i64", "Room left."),
        ] {
            let start = source.find(call).unwrap();
            let result = hover(source, &parsed, Some(&output), start).expect("hover");
            assert_eq!(
                result.contents.trim(),
                format!("```hew\n{signature}\n```\n\n---\n\n{doc}")
            );
            let name = call.find('(').unwrap();
            assert_eq!(
                result.span,
                Some(OffsetSpan {
                    start,
                    end: start + name
                })
            );
        }
    }

    #[test]
    fn inferred_generic_closure_hover_keeps_its_universal_signature() {
        let source = r#"fn main() {
            let identity = |value| value;
            let number = identity(1);
            let text = identity("two");
        }"#;
        let parsed = hew_parser::parse(source);
        let checked = type_check(&parsed);
        assert!(checked.errors.is_empty(), "{:?}", checked.errors);
        for (offset, _) in source.match_indices("identity") {
            let result = hover(source, &parsed, Some(&checked), offset)
                .expect("an inferred callable has hover information");
            assert!(
                result.contents.contains("fn[clone, send]<T0>(T0) -> T0"),
                "{}",
                result.contents
            );
        }
    }

    #[test]
    fn format_sig_line_basic() {
        let sig = make_fn_sig(vec!["x", "y"], vec![Ty::I32, Ty::Bool], Ty::String);
        let line = format_fn_sig_line("greet", &["x: i32".into(), "y: bool".into()], &sig);
        assert!(line.starts_with("fn greet("));
        assert!(line.contains("-> string"));
    }

    #[test]
    fn format_sig_line_unit_return_omitted() {
        let sig = make_fn_sig(vec![], vec![], Ty::Unit);
        let line = format_fn_sig_line("run", &[], &sig);
        assert_eq!(line, "fn run()");
        assert!(!line.contains("->"));
    }

    #[test]
    fn format_fn_signature_wraps_in_code_block() {
        let sig = make_fn_sig(vec!["n"], vec![Ty::I32], Ty::I32);
        let text = format_fn_signature("factorial", &sig);
        assert!(text.contains("```hew"));
        assert!(text.contains("fn factorial(n: i32)"));
    }

    #[test]
    fn format_fn_signature_shows_the_variadic_marker() {
        let mut sig = make_fn_sig(vec!["fmt"], vec![Ty::I64], Ty::I32);
        sig.variadic = true;
        let text = format_fn_signature("printf", &sig);
        assert!(text.contains("fn printf(fmt: i64, ...) -> i32"), "{text}");
    }

    #[test]
    fn format_fn_signature_includes_doc_comment() {
        let mut sig = make_fn_sig(vec![], vec![], Ty::Unit);
        sig.doc_comment = Some("Runs the main loop.".to_string());
        let text = format_fn_signature("run", &sig);
        assert!(text.contains("Runs the main loop."));
        assert!(text.contains("```hew"));
    }

    #[test]
    fn format_type_def_struct() {
        let mut fields = HashMap::new();
        fields.insert("x".to_string(), Ty::F64);
        fields.insert("y".to_string(), Ty::F64);
        let td = TypeDef {
            kind: TypeDefKind::Struct,
            name: "Point".to_string(),
            type_params: vec![],
            bounds: hew_types::check::ParamBounds::default(),
            fields,
            field_order: vec![],
            variants: HashMap::new(),
            implicit_variant_fields: HashMap::default(),
            methods: HashMap::new(),
            doc_comment: None,
            is_indirect: false,
        };
        let text = format_type_def_hover(&td);
        assert!(text.contains("type Point"));
        assert!(text.contains("f64"), "should contain field types");
    }

    #[test]
    fn format_type_def_enum_with_variants() {
        let mut variants = HashMap::new();
        variants.insert("Red".to_string(), VariantDef::Unit);
        variants.insert(
            "Rgb".to_string(),
            VariantDef::Tuple(vec![Ty::U8, Ty::U8, Ty::U8]),
        );
        let td = TypeDef {
            kind: TypeDefKind::Enum,
            name: "Colour".to_string(),
            type_params: vec![],
            bounds: hew_types::check::ParamBounds::default(),
            fields: HashMap::new(),
            field_order: vec![],
            variants,
            implicit_variant_fields: HashMap::default(),
            methods: HashMap::new(),
            doc_comment: None,
            is_indirect: false,
        };
        let text = format_type_def_hover(&td);
        assert!(text.contains("enum Colour"));
        assert!(text.contains("Red"));
    }

    #[test]
    fn format_type_def_with_type_params() {
        let td = TypeDef {
            kind: TypeDefKind::Struct,
            name: "Pair".to_string(),
            type_params: vec![
                hew_types::ParamHead::for_test("A"),
                hew_types::ParamHead::for_test("B"),
            ],
            bounds: hew_types::check::ParamBounds::default(),
            fields: HashMap::new(),
            field_order: vec![],
            variants: HashMap::new(),
            implicit_variant_fields: HashMap::default(),
            methods: HashMap::new(),
            doc_comment: None,
            is_indirect: false,
        };
        let text = format_type_def_hover(&td);
        assert!(text.contains("Pair<A, B>"));
    }

    #[test]
    fn hover_returns_none_without_type_output() {
        let source = "fn main() {}";
        let pr = hew_parser::parse(source);
        let result = hover(source, &pr, None, 3);
        assert!(result.is_none(), "hover without type output returns None");
    }

    #[test]
    fn hover_finds_function_signature() {
        let source = "fn add(x: i32, y: i32) -> i32 {\n    x + y\n}";
        let pr = hew_parser::parse(source);
        let sig = make_fn_sig(vec!["x", "y"], vec![Ty::I32, Ty::I32], Ty::I32);
        let tc = make_tc_with_fn("add", sig);
        let offset = source.find("add").unwrap();
        let result = hover(source, &pr, Some(&tc), offset);
        assert!(result.is_some(), "should find hover for add");
        let hr = result.unwrap();
        assert!(
            hr.contents.contains("fn add(x: i32, y: i32)"),
            "should show function signature"
        );
    }

    #[test]
    fn format_fn_signature_inline_includes_param_names() {
        let sig = make_fn_sig(vec!["value"], vec![Ty::String], Ty::Bool);
        let text = format_fn_signature_inline("validate", &sig);
        assert_eq!(text, "fn validate(value: string) -> bool");
    }

    #[test]
    fn a_declaration_hover_shows_what_the_name_declares() {
        let source = "/// Module tidy.
fn tidy(wide: i64) {}
actor Svc {
    /// Method tidy.
    fn tidy(name: string) {}
    /// Handler tidy.
    receive fn sweep(count: i64) {}
}
trait Neat { /// Trait tidy.
    fn tidy(self); }
";
        let pr = hew_parser::parse(source);
        let tc = type_check(&pr);
        for (needle, doc, signature) in [
            ("tidy(wide", "Module tidy.", "fn tidy(wide: i64)"),
            ("tidy(name", "Method tidy.", "fn tidy(name: string)"),
        ] {
            let offset = source.find(needle).unwrap() + 1;
            let result = hover(source, &pr, Some(&tc), offset).expect(needle);
            assert!(result.contents.contains(doc), "{}", result.contents);
            assert!(result.contents.contains(signature), "{}", result.contents);
        }
        for needle in ["sweep(count", "tidy(self"] {
            let offset = source.find(needle).unwrap() + 1;
            let shown = hover(source, &pr, Some(&tc), offset).map(|result| result.contents);
            assert!(
                shown
                    .as_ref()
                    .is_none_or(|text| !text.contains("Module tidy.")),
                "{needle}: {shown:?}"
            );
        }
    }

    #[test]
    fn hover_shows_top_level_fn_param_type() {
        let source = "fn add(x: i32, y: i32) -> i32 {\n    x + y\n}";
        let pr = hew_parser::parse(source);
        let tc = type_check(&pr);
        let offset = source.find("x: i32").unwrap();
        let result = hover(source, &pr, Some(&tc), offset).unwrap();

        assert_eq!(result.contents, "```hew\nx: i32\n```");
        assert_eq!(
            result.span,
            Some(OffsetSpan {
                start: offset,
                end: offset + 1
            })
        );
    }

    #[test]
    fn hover_on_a_spread_operand_shows_the_operand_type() {
        // `..xs` splices a collection, so the useful hover is the collection's
        // own type, not the literal's.
        let source = "fn f(xs: Vec<i64>) -> Vec<i64> {\n    [..xs, 1]\n}";
        let pr = hew_parser::parse(source);
        assert!(pr.errors.is_empty(), "{:?}", pr.errors);
        let tc = type_check(&pr);
        let offset = source.rfind("xs").unwrap();
        let result = hover(source, &pr, Some(&tc), offset).unwrap();

        assert_eq!(result.contents, "```hew\nxs: Vec<i64>\n```");
    }

    #[test]
    fn hover_shows_actor_receive_param_type() {
        let source = "actor Worker {\n    receive fn handle(msg: string) {\n        msg\n    }\n}";
        let pr = hew_parser::parse(source);
        let tc = type_check(&pr);
        let offset = source.find("msg: string").unwrap();
        let result = hover(source, &pr, Some(&tc), offset).unwrap();

        assert_eq!(result.contents, "```hew\nmsg: string\n```");
        assert_eq!(
            result.span,
            Some(OffsetSpan {
                start: offset,
                end: offset + 3
            })
        );
    }

    #[test]
    fn hover_shows_method_param_type() {
        let source =
            "type Counter {}\nimpl Counter {\n    fn bump(counter: Counter, n: i32) -> i32 {\n        n\n    }\n}";
        let pr = hew_parser::parse(source);
        let tc = type_check(&pr);
        let offset = source.find("n: i32").unwrap();
        let result = hover(source, &pr, Some(&tc), offset).unwrap();

        assert_eq!(result.contents, "```hew\nn: i32\n```");
        assert_eq!(
            result.span,
            Some(OffsetSpan {
                start: offset,
                end: offset + 1
            })
        );
    }

    #[test]
    fn hover_param_does_not_shadow_fn_sig_lookup() {
        let source = "fn add(x: i32, y: i32) -> i32 {\n    x + y\n}";
        let pr = hew_parser::parse(source);
        let tc = type_check(&pr);
        let offset = source.find("add").unwrap();
        let result = hover(source, &pr, Some(&tc), offset).unwrap();

        assert!(result.contents.contains("fn add("));
        assert!(result.span.is_none());
    }

    #[test]
    fn hover_finds_type_def() {
        let source = "type Point {\n    x: f64;\n    y: f64;\n}\n";
        let pr = hew_parser::parse(source);
        let tc = type_check(&pr);
        let offset = source.find("Point").unwrap();
        let result = hover(source, &pr, Some(&tc), offset);
        assert!(result.is_some(), "should find hover for Point");
        let hr = result.unwrap();
        assert!(hr.contents.contains("type Point"));
    }

    #[test]
    fn hover_shows_struct_field_declaration_type() {
        let source =
            "type Point {\n    x: i32;\n    y: i32;\n}\n\nfn main() {\n    let p = Point { x: 1, y: 2 };\n    p.x\n}\n";
        let pr = hew_parser::parse(source);
        let tc = type_check(&pr);
        let offset = source.find("x: i32").unwrap();

        let result = hover(source, &pr, Some(&tc), offset).unwrap();
        assert_eq!(result.contents, "```hew\n(field) x: i32;\n```");
        assert_eq!(
            result.span,
            Some(OffsetSpan {
                start: offset,
                end: offset + 1
            })
        );
    }

    #[test]
    fn hover_shows_struct_field_access_type() {
        let source =
            "type Point {\n    x: i32;\n    y: i32;\n}\n\nfn main() {\n    let p = Point { x: 1, y: 2 };\n    p.x\n}\n";
        let pr = hew_parser::parse(source);
        let tc = type_check(&pr);
        let offset = source.rfind("p.x").unwrap() + 2;

        let result = hover(source, &pr, Some(&tc), offset).unwrap();
        assert_eq!(result.contents, "```hew\n(field) x: i32;\n```");
        assert_eq!(
            result.span,
            Some(OffsetSpan {
                start: offset,
                end: offset + 1
            })
        );
    }

    #[test]
    fn hover_falls_back_to_expr_type() {
        let source = "fn main() {\n    let x = 42;\n}";
        let pr = hew_parser::parse(source);
        let x_offset = source.find("let x").unwrap() + 4;
        let mut expr_types = HashMap::new();
        expr_types.insert(
            SpanKey {
                start: x_offset,
                end: x_offset + 1,
                module_idx: 0,
            },
            Ty::I32,
        );
        let tc = TypeCheckOutput {
            expr_types,
            resolved_expr_types: HashMap::new(),
            resolved_binding_types: HashMap::new(),
            is_type_patterns: HashMap::new(),
            assign_target_kinds: HashMap::new(),
            assign_target_shapes: HashMap::new(),
            errors: vec![],
            warnings: vec![],
            type_defs: HashMap::new(),
            fn_sigs: HashMap::new(),
            root_value_bindings: HashSet::new(),
            handle_bearing_structs: std::collections::HashSet::new(),
            resource_close: HashMap::new(),
            linear_abandon: HashMap::new(),
            opaque_resource_candidates: hew_types::check::OpaqueResourceCandidateGraph::default(),
            cycle_capable_actors: HashSet::new(),
            user_modules: HashSet::new(),
            call_type_args: HashMap::new(),
            record_init_type_args: HashMap::new(),
            intrinsic_declarations: HashMap::new(),
            stack_hints: Vec::new(),
            actor_handler_state_guards: HashMap::new(),
            supervisor_child_slots: HashMap::new(),
            children_sites: HashMap::new(),
            dyn_trait_coercions: HashMap::new(),
            error_conversions: HashMap::new(),
            dyn_trait_method_calls: HashMap::new(),
            closure_capture_facts: std::collections::HashMap::new(),
            closure_escape_facts: std::collections::HashMap::new(),
            method_call_receiver_kinds: HashMap::new(),
            lowering_facts: HashMap::new(),
            method_call_rewrites: HashMap::new(),
            width_cast_lowerings: HashMap::new(),
            try_width_cast_lowerings: HashMap::new(),
            actor_method_dispatch: HashMap::new(),
            actor_protocol_descriptors: HashMap::new(),
            machine_method_dispatch: HashMap::new(),
            tail_ok_coercions: std::collections::HashSet::new(),
            pattern_resolutions: HashMap::new(),
            pattern_plans: HashMap::new(),
            lang_items: hew_types::LangItemRegistry::new(),
            resolved_calls: HashMap::new(),
            user_clone_record_seeds: vec![],
            import_type_name_aliases: HashMap::new(),
            ..TypeCheckOutput::default()
        };
        let result = hover(source, &pr, Some(&tc), x_offset);
        assert!(result.is_some(), "should find hover via expr_types");
        let hr = result.unwrap();
        assert!(hr.contents.contains("i32"), "should show expression type");
    }

    #[test]
    fn hover_uses_root_type_when_imported_file_has_same_span() {
        let source = "fn main() { 42; }";
        let pr = hew_parser::parse(source);
        let offset = source.find("42").unwrap();
        let root_key = SpanKey {
            start: offset,
            end: offset + 2,
            module_idx: 0,
        };
        let imported_key = SpanKey {
            module_idx: 1,
            ..root_key.clone()
        };
        let tc = TypeCheckOutput {
            expr_types: HashMap::from([(root_key, Ty::I64), (imported_key, Ty::Bool)]),
            ..TypeCheckOutput::default()
        };

        let result = hover(source, &pr, Some(&tc), offset).expect("root literal hover");
        assert!(result.contents.contains("i64"), "{result:?}");
        assert!(!result.contents.contains("bool"), "{result:?}");
    }

    #[test]
    fn hover_same_named_fields_is_stable_by_declaring_type() {
        let source = "type A {\n    w: i64;\n}\n\ntype B {\n    w: bool;\n}\n\nfn main() {\n    let a = A { w: 1 };\n    let b = B { w: true };\n    println(a.w);\n    println(b.w);\n}\n";
        let parsed = hew_parser::parse(source);
        let output = type_check(&parsed);
        let a_offset = source.find("a.w").unwrap() + 2;
        let b_offset = source.find("b.w").unwrap() + 2;
        for _ in 0..20 {
            let a = hover(source, &parsed, Some(&output), a_offset).expect("A.w hover");
            let b = hover(source, &parsed, Some(&output), b_offset).expect("B.w hover");
            assert!(a.contents.contains("w: i64"), "{a:?}");
            assert!(b.contents.contains("w: bool"), "{b:?}");
        }
    }

    #[test]
    fn hover_shows_explicit_width_for_integer_types() {
        let source = "fn main() {\n    let count = 42;\n}";
        let pr = hew_parser::parse(source);
        let count_offset = source.find("count").unwrap();
        let mut expr_types = HashMap::new();
        expr_types.insert(
            SpanKey {
                start: count_offset,
                end: count_offset + "count".len(),
                module_idx: 0,
            },
            Ty::I64,
        );
        let tc = TypeCheckOutput {
            expr_types,
            resolved_expr_types: HashMap::new(),
            resolved_binding_types: HashMap::new(),
            is_type_patterns: HashMap::new(),
            assign_target_kinds: HashMap::new(),
            assign_target_shapes: HashMap::new(),
            errors: vec![],
            warnings: vec![],
            type_defs: HashMap::new(),
            fn_sigs: HashMap::new(),
            root_value_bindings: HashSet::new(),
            handle_bearing_structs: std::collections::HashSet::new(),
            resource_close: HashMap::new(),
            linear_abandon: HashMap::new(),
            opaque_resource_candidates: hew_types::check::OpaqueResourceCandidateGraph::default(),
            cycle_capable_actors: HashSet::new(),
            user_modules: HashSet::new(),
            call_type_args: HashMap::new(),
            record_init_type_args: HashMap::new(),
            intrinsic_declarations: HashMap::new(),
            stack_hints: Vec::new(),
            actor_handler_state_guards: HashMap::new(),
            supervisor_child_slots: HashMap::new(),
            children_sites: HashMap::new(),
            dyn_trait_coercions: HashMap::new(),
            error_conversions: HashMap::new(),
            dyn_trait_method_calls: HashMap::new(),
            closure_capture_facts: std::collections::HashMap::new(),
            closure_escape_facts: std::collections::HashMap::new(),
            method_call_receiver_kinds: HashMap::new(),
            lowering_facts: HashMap::new(),
            method_call_rewrites: HashMap::new(),
            width_cast_lowerings: HashMap::new(),
            try_width_cast_lowerings: HashMap::new(),
            actor_method_dispatch: HashMap::new(),
            actor_protocol_descriptors: HashMap::new(),
            machine_method_dispatch: HashMap::new(),
            tail_ok_coercions: std::collections::HashSet::new(),
            pattern_resolutions: HashMap::new(),
            pattern_plans: HashMap::new(),
            lang_items: hew_types::LangItemRegistry::new(),
            resolved_calls: HashMap::new(),
            user_clone_record_seeds: vec![],
            import_type_name_aliases: HashMap::new(),
            ..TypeCheckOutput::default()
        };

        let result = hover(source, &pr, Some(&tc), count_offset).unwrap();
        assert!(result.contents.contains("count: i64"));
    }

    #[test]
    fn hover_shows_unannotated_let_binding_type() {
        let source = "fn compute() -> i64 { 42 }\nfn main() {\n    let count = compute();\n}";
        let pr = hew_parser::parse(source);
        let tc = type_check(&pr);
        let offset = source.find("count").unwrap();

        let result = hover(source, &pr, Some(&tc), offset).unwrap();
        assert_eq!(result.contents, "```hew\ncount: i64\n```");
        assert_eq!(
            result.span,
            Some(OffsetSpan {
                start: offset,
                end: offset + "count".len()
            })
        );
    }

    #[test]
    fn hover_shows_annotated_var_binding_type() {
        let source = "fn main() {\n    var total: i64 = 0;\n}";
        let pr = hew_parser::parse(source);
        let tc = type_check(&pr);
        let offset = source.find("total").unwrap();

        let result = hover(source, &pr, Some(&tc), offset).unwrap();
        assert_eq!(result.contents, "```hew\ntotal: i64\n```");
        assert_eq!(
            result.span,
            Some(OffsetSpan {
                start: offset,
                end: offset + "total".len()
            })
        );
    }

    #[test]
    fn hover_shows_nested_let_binding_inside_if_body() {
        let source = "fn yes() -> bool { true }\nfn main() {\n    if true {\n        let flag = yes();\n    }\n}";
        let pr = hew_parser::parse(source);
        let tc = type_check(&pr);
        let offset = source.find("flag").unwrap();

        let result = hover(source, &pr, Some(&tc), offset).unwrap();
        assert_eq!(result.contents, "```hew\nflag: bool\n```");
        assert_eq!(
            result.span,
            Some(OffsetSpan {
                start: offset,
                end: offset + "flag".len()
            })
        );
    }

    #[test]
    fn hover_binding_does_not_fire_on_binding_use_in_expr() {
        let source = "fn main() {\n    let count = 42;\n    count + 1\n}";
        let pr = hew_parser::parse(source);
        let let_offset = source.find("count").unwrap();
        let use_offset = source.rfind("count").unwrap();
        let mut expr_types = HashMap::new();
        expr_types.insert(
            SpanKey {
                start: use_offset,
                end: use_offset + "count".len(),
                module_idx: 0,
            },
            Ty::I32,
        );
        let tc = TypeCheckOutput {
            expr_types,
            resolved_expr_types: HashMap::new(),
            resolved_binding_types: HashMap::new(),
            is_type_patterns: HashMap::new(),
            assign_target_kinds: HashMap::new(),
            assign_target_shapes: HashMap::new(),
            errors: vec![],
            warnings: vec![],
            type_defs: HashMap::new(),
            fn_sigs: HashMap::new(),
            root_value_bindings: HashSet::new(),
            handle_bearing_structs: std::collections::HashSet::new(),
            resource_close: HashMap::new(),
            linear_abandon: HashMap::new(),
            opaque_resource_candidates: hew_types::check::OpaqueResourceCandidateGraph::default(),
            cycle_capable_actors: HashSet::new(),
            user_modules: HashSet::new(),
            call_type_args: HashMap::new(),
            record_init_type_args: HashMap::new(),
            intrinsic_declarations: HashMap::new(),
            stack_hints: Vec::new(),
            actor_handler_state_guards: HashMap::new(),
            supervisor_child_slots: HashMap::new(),
            children_sites: HashMap::new(),
            dyn_trait_coercions: HashMap::new(),
            error_conversions: HashMap::new(),
            dyn_trait_method_calls: HashMap::new(),
            closure_capture_facts: std::collections::HashMap::new(),
            closure_escape_facts: std::collections::HashMap::new(),
            method_call_receiver_kinds: HashMap::new(),
            lowering_facts: HashMap::new(),
            method_call_rewrites: HashMap::new(),
            width_cast_lowerings: HashMap::new(),
            try_width_cast_lowerings: HashMap::new(),
            actor_method_dispatch: HashMap::new(),
            actor_protocol_descriptors: HashMap::new(),
            machine_method_dispatch: HashMap::new(),
            tail_ok_coercions: std::collections::HashSet::new(),
            pattern_resolutions: HashMap::new(),
            pattern_plans: HashMap::new(),
            lang_items: hew_types::LangItemRegistry::new(),
            resolved_calls: HashMap::new(),
            user_clone_record_seeds: vec![],
            import_type_name_aliases: HashMap::new(),
            ..TypeCheckOutput::default()
        };

        let result = hover(source, &pr, Some(&tc), use_offset).unwrap();
        assert_eq!(result.contents, "```hew\ncount: i32\n```");
        assert_eq!(
            result.span,
            Some(OffsetSpan {
                start: use_offset,
                end: use_offset + "count".len()
            })
        );
        assert_ne!(result.span.unwrap().start, let_offset);
    }

    #[test]
    fn hover_shows_for_pattern_binding_type() {
        let source = "fn main() {\n    for item in [1, 2] {\n        item\n    }\n}";
        let pr = hew_parser::parse(source);
        let tc = type_check(&pr);
        let offset = source.find("item in").unwrap();

        let result = hover(source, &pr, Some(&tc), offset).unwrap();
        assert_eq!(result.contents, "```hew\nitem: i64\n```");
        assert_eq!(
            result.span,
            Some(OffsetSpan {
                start: offset,
                end: offset + "item".len()
            })
        );
    }

    #[test]
    fn hover_shows_while_let_pattern_binding_type() {
        let source =
            "fn pair() -> (bool, i64) { (true, 1) }\nfn main() {\n    while let (flag, _) = pair() {\n        flag\n    }\n}";
        let pr = hew_parser::parse(source);
        let tc = type_check(&pr);
        let offset = source.find("flag, _").unwrap();

        let result = hover(source, &pr, Some(&tc), offset).unwrap();
        assert_eq!(result.contents, "```hew\nflag: bool\n```");
        assert_eq!(
            result.span,
            Some(OffsetSpan {
                start: offset,
                end: offset + "flag".len()
            })
        );
    }

    #[test]
    fn hover_shows_if_let_pattern_binding_type() {
        let source =
            "fn pair() -> (bool, i64) { (true, 1) }\nfn main() {\n    if let (flag, _) = pair() {\n        flag\n    }\n}";
        let pr = hew_parser::parse(source);
        let tc = type_check(&pr);
        let offset = source.find("flag, _").unwrap();

        let result = hover(source, &pr, Some(&tc), offset).unwrap();
        assert_eq!(result.contents, "```hew\nflag: bool\n```");
        assert_eq!(
            result.span,
            Some(OffsetSpan {
                start: offset,
                end: offset + "flag".len()
            })
        );
    }

    #[test]
    fn hover_prefers_local_over_global_name() {
        let source = "fn value() -> i64 { 1 }\nfn main() {\n    let value = 2;\n    value\n}";
        let pr = hew_parser::parse(source);
        let tc = type_check(&pr);
        let offset = source.rfind("value").unwrap();

        let result = hover(source, &pr, Some(&tc), offset).unwrap();
        assert!(
            result.contents.contains(": i64"),
            "local hover should render the local binding type: {result:?}"
        );
        assert_eq!(result.span.map(|span| span.start), Some(offset));
    }

    #[test]
    fn regex_object_hover_shows_the_checked_fields() {
        let source = r#"fn f(s: string) -> string {
    match s { re"(?P<first>a)(?P<last>b)?" as m => m.first, _ => "" }
}"#;
        let pr = hew_parser::parse(source);
        let tc = type_check(&pr);
        for offset in [
            source.find("as m").unwrap() + 3,
            source.find("m.first").unwrap(),
        ] {
            let result = hover(source, &pr, Some(&tc), offset).unwrap();
            assert!(
                result
                    .contents
                    .contains("m: { first: string, last: Option<string> }"),
                "{result:?}"
            );
        }
    }

    #[test]
    fn hover_shows_match_arm_pattern_binding_type() {
        let source =
            "fn pair() -> (bool, i64) { (true, 1) }\nfn main() {\n    match pair() {\n        (flag, _) => flag,\n    }\n}";
        let pr = hew_parser::parse(source);
        let tc = type_check(&pr);
        let offset = source.find("flag, _").unwrap();

        let result = hover(source, &pr, Some(&tc), offset).unwrap();
        assert_eq!(result.contents, "```hew\nflag: bool\n```");
        assert_eq!(
            result.span,
            Some(OffsetSpan {
                start: offset,
                end: offset + "flag".len()
            })
        );
    }

    #[test]
    fn hover_shows_settled_literal_types_and_widening_at_the_use() {
        let source = "fn wide(value: i64) {} fn narrow(value: i32) {}\n\
                      fn main() { let count = 5; wide(count); narrow(count); let half: f64 = 7 / 2; let untyped = 9; }\n\
                      fn peers(small: i16, large: i64) { let n = 300; let sum = large + n; let check = small < n; }";
        let parsed = hew_parser::parse(source);
        assert!(parsed.errors.is_empty(), "{:?}", parsed.errors);
        let checked = type_check(&parsed);
        assert!(checked.errors.is_empty(), "{:?}", checked.errors);
        let widened = "\n\nWidened to `i64` here.";
        for (needle, shown, note) in [
            ("count =", "count: i32", ""),
            ("5;", "5: i32", ""),
            ("count); narrow", "count: i32", widened),
            ("count); let", "count: i32", ""),
            ("7 /", "7: f64", ""),
            ("9;", "9: i64", ""),
            ("n = 300", "n: i64", ""),
            ("300;", "300: i64", ""),
            ("small <", "small: i16", widened),
        ] {
            let offset = source.find(needle).unwrap();
            let result = hover(source, &parsed, Some(&checked), offset).unwrap();
            assert_eq!(
                result.contents,
                format!("```hew\n{shown}\n```{note}"),
                "{needle}"
            );
        }
    }

    #[test]
    fn hover_expr_reports_resolved_ty_boundary_failure() {
        use hew_types::ty::TypeVar;

        let var = TypeVar::fresh();
        let rendered = render_expr_hover("value", &Ty::Var(var));
        let body = rendered.split("\n\n").next().unwrap();

        assert!(body.contains("value: <unknown>"));
        assert!(rendered.contains(&format!(
            "hover fallback: unresolved inference variable {var} leaked to boundary"
        )));
        assert!(!body.contains(&var.to_string()));
        assert!(!body.contains("<error>"));
    }

    #[test]
    fn hover_expr_masks_error_recovery_placeholder() {
        let rendered = render_expr_hover("value", &Ty::Error);
        let body = rendered.split("\n\n").next().unwrap();

        assert!(body.contains("value: <unknown>"));
        assert!(rendered.contains("hover fallback: error-recovery placeholder leaked to boundary"));
        assert!(!body.contains("<error>"));
    }

    #[test]
    fn hover_with_owned_checker_outputs_function_name() {
        let source = "fn greet(name: string) -> string { name }\n";
        let parse_result = hew_parser::parse(source);
        assert!(
            parse_result.errors.is_empty(),
            "unexpected parse errors: {:?}",
            parse_result.errors
        );
        let registry = hew_types::module_registry::ModuleRegistry::new(
            hew_types::module_registry::stdlib_search_paths(),
        );
        let mut checker = hew_types::Checker::new(registry);
        let type_check = checker.check_program(&parse_result.program);

        let greet_offset = source.find("greet").unwrap();

        let direct = super::hover(source, &parse_result, Some(&type_check), greet_offset)
            .expect("direct hover must produce a result for a known function name");
        assert!(
            direct.contents.contains("greet"),
            "expected function signature to mention the function name; got {}",
            direct.contents
        );
    }

    // ── machine / supervisor hover tests ────────────────────────────────

    #[test]
    fn hover_service_interface_uses_its_declaration_kind() {
        let source = "interface Reader { receive fn read() -> i32; }";
        let pr = hew_parser::parse(source);
        let tc = type_check(&pr);
        let result = hover(source, &pr, Some(&tc), source.find("Reader").unwrap()).unwrap();
        assert!(
            result.contents.contains("interface Reader"),
            "{}",
            result.contents
        );
    }

    #[test]
    fn hover_machine_declaration_name_shows_type_def() {
        // The machine desugars to an enum before it reaches `types`, so hover
        // renders the enum form with the machine's states.
        let source = concat!(
            "machine Counter {\n",
            "    events {\n",
            "        Start,\n",
            "    }\n",
            "    state Idle,\n",
            "    state Running,\n",
            "    on Start: Idle => Running,\n",
            "    on Start: Running => Running,\n",
            "}\n",
        );
        let pr = hew_parser::parse(source);
        let tc = type_check(&pr);
        let offset = source.find("Counter").unwrap();

        let result = hover(source, &pr, Some(&tc), offset);
        assert!(
            result.is_some(),
            "hover over machine name must produce a result; parse errors: {:?}",
            pr.errors
        );
        let hr = result.unwrap();
        assert!(
            hr.contents.contains("Counter")
                && hr.contents.contains("Idle")
                && hr.contents.contains("Running")
                && hr.contents.contains("state_name"),
            "hover should name the machine, its states and its step surface; got: {}",
            hr.contents
        );
    }

    #[test]
    fn hover_reports_machine_state_and_event_bindings() {
        // A machine body binds `state` and `event` and nothing else; the
        // editor reports the types the rule refines them to.
        let source = concat!(
            "machine Counter {\n",
            "    events { Tick { by: i64 } }\n",
            "    state Idle,\n",
            "    state Connection {\n",
            "        initial state Live { hits: i64 }\n",
            "        on Tick: _ => Live reenter { hits: state.hits + event.by }\n",
            "    }\n",
            "    on Tick: Idle => Live { hits: event.by }\n",
            "}\n",
        );
        let pr = hew_parser::parse(source);
        let tc = type_check(&pr);

        let state_offset = source.find("state.hits").unwrap();
        let state_hover = hover(source, &pr, Some(&tc), state_offset)
            .expect("hover over `state` in a transition body must resolve");
        assert!(
            state_hover.contents.contains("state: Counter.Connection"),
            "hover should name the refined source state; got: {}",
            state_hover.contents
        );

        let event_offset = source.rfind("event.by").unwrap();
        let event_hover = hover(source, &pr, Some(&tc), event_offset)
            .expect("hover over `event` in a transition body must resolve");
        assert!(
            event_hover.contents.contains("event: CounterEvent.Tick"),
            "hover should name the selected input; got: {}",
            event_hover.contents
        );
    }

    #[test]
    fn hover_shows_let_binding_inside_machine_transition_body() {
        // Let-binding hover works inside transition bodies.
        let source = concat!(
            "fn compute() -> i64 { 42 }\n",
            "machine Counter {\n",
            "    events {\n",
            "        Tick,\n",
            "    }\n",
            "    state Idle,\n",
            "    on Tick: Idle => Idle {\n",
            "        let result = compute();\n",
            "        Idle\n",
            "    }\n",
            "}\n",
        );
        let pr = hew_parser::parse(source);
        let tc = type_check(&pr);
        let offset = source.find("let result").unwrap() + 4; // offset of 'r' in 'result'

        let result = hover(source, &pr, Some(&tc), offset);
        assert!(
            result.is_some(),
            "hover inside machine transition body must find the let binding; \
             parse errors: {:?}",
            pr.errors
        );
        let hr = result.unwrap();
        assert!(
            hr.contents.contains("result"),
            "hover must name the binding; got: {}",
            hr.contents
        );
        assert!(
            hr.contents.contains("i64"),
            "hover must show the binding type i64; got: {}",
            hr.contents
        );
    }

    #[test]
    fn resource_job_hover_shows_the_loan_and_typed_outcome() {
        let source = r#"
            #[opaque] #[resource] type Conn {}
            impl Conn { fn close(consume self) {} }
            extern "C" {
                #[blocking_on(c, interrupt: wake)] fn read(c: Conn) -> i64;
                fn wake(c: Conn);
            }
            fn run(c: Conn) -> Result<i64, OffloadError> { unsafe { read(c) } }
            fn main() {}
        "#;
        let parsed = hew_parser::parse(source);
        let output = type_check(&parsed);
        assert!(output.errors.is_empty(), "{:?}", output.errors);
        for offset in [
            source.find("read(").unwrap(),
            source.rfind("read(").unwrap(),
        ] {
            let hover = hover(source, &parsed, Some(&output), offset).unwrap();
            assert!(
                hover
                    .contents
                    .contains("#[blocking_on(c, interrupt: wake)]"),
                "{hover:?}"
            );
            assert!(
                hover.contents.contains("Result<i64, OffloadError>"),
                "{hover:?}"
            );
        }
        assert!(hover(
            source,
            &parsed,
            Some(&output),
            source.find("blocking_on").unwrap()
        )
        .unwrap()
        .contents
        .contains("exclusive"));
    }

    #[test]
    fn consuming_parameters_appear_in_hover_and_signature_help() {
        let source = "fn forward(consume value: string) -> string { value }\nfn main() { let result = forward(\"hello\"); }";
        let pr = hew_parser::parse(source);
        assert!(pr.errors.is_empty(), "{:?}", pr.errors);
        let tc = type_check(&pr);
        assert!(tc.errors.is_empty(), "{:?}", tc.errors);
        let offset = source.find("forward(").unwrap();
        let result = hover(source, &pr, Some(&tc), offset).unwrap();
        assert!(
            result
                .contents
                .contains("fn forward(consume value: string) -> string"),
            "{}",
            result.contents
        );
        let offset = source.rfind("forward(").unwrap();
        let help =
            crate::signature_help::build_signature_help(source, &tc, offset + "forward(".len())
                .unwrap();
        let signature = &help.signatures[0];
        assert_eq!(
            signature.label,
            "fn forward(consume value: string) -> string"
        );
        let parameter = &signature.parameters[0];
        assert_eq!(
            &signature.label[parameter.label_start as usize..parameter.label_end as usize],
            "consume value: string"
        );
    }

    #[test]
    fn hover_resolves_a_call_in_a_child_backoff_clause() {
        let source = concat!(
            "type Policy { initial: duration; }\n",
            "fn quick() -> Policy { Policy { initial: 0ns } }\n",
            "actor Worker {}\n",
            "supervisor Team {\n",
            "    child worker: Worker restart: permanent backoff: quick();\n",
            "}\n",
        );
        let pr = hew_parser::parse(source);
        let tc = type_check(&pr);
        let offset = source.rfind("quick").unwrap();
        let result = hover(source, &pr, Some(&tc), offset).expect("hover on the policy call");
        assert!(result.contents.contains("Policy"), "{}", result.contents);
    }

    #[test]
    fn hover_supervisor_name_does_not_panic() {
        // Supervisors have no type_def in the checker, so None is acceptable;
        // hover must only not panic.
        let source = concat!(
            "actor Worker {\n",
            "    receive fn start() {}\n",
            "}\n",
            "supervisor Pool {\n",
            "    child w: Worker,\n",
            "}\n",
        );
        let pr = hew_parser::parse(source);
        let tc = type_check(&pr);
        let offset = source.find("Pool").unwrap();

        let _ = hover(source, &pr, Some(&tc), offset);
    }

    #[test]
    fn hover_for_loop_binding_over_iterator_uses_plan_item_type() {
        let source = concat!(
            "type PairIter {\n",
            "    remaining: i64;\n",
            "}\n",
            "impl Iterator for PairIter {\n",
            "    type Item = (i64, string);\n",
            "    fn next(var self) -> Option<(i64, string)> {\n",
            "        if self.remaining <= 0 {\n",
            "            .None\n",
            "        } else {\n",
            "            self.remaining = self.remaining - 1;\n",
            "            .Some((self.remaining, \"item\"))\n",
            "        }\n",
            "    }\n",
            "}\n",
            "fn main() {\n",
            "    let it = PairIter { remaining: 2 };\n",
            "    for (idx, word) in it {\n",
            "        let _ = idx;\n",
            "        let _ = word;\n",
            "    }\n",
            "}\n",
        );
        let pr = hew_parser::parse(source);
        assert!(pr.errors.is_empty(), "{:?}", pr.errors);
        let tc = type_check(&pr);
        assert!(tc.errors.is_empty(), "{:?}", tc.errors);

        let idx_offset = source.find("idx, word").unwrap();
        let idx_hover = hover(source, &pr, Some(&tc), idx_offset).expect("hover on idx");
        assert!(idx_hover.contents.contains("i64"), "{}", idx_hover.contents);

        let word_offset = source.find("word) in").unwrap();
        let word_hover = hover(source, &pr, Some(&tc), word_offset).expect("hover on word");
        assert!(
            word_hover.contents.contains("string"),
            "{}",
            word_hover.contents
        );
    }

    #[test]
    fn hover_param_in_specialised_impl_after_machine_resolves_checked_sig() {
        let source = concat!(
            "machine Gate {\n",
            "    events {\n",
            "        Toggle;\n",
            "    }\n",
            "    state Open;\n",
            "    state Closed;\n",
            "    on Toggle: Open => Closed;\n",
            "    on Toggle: Closed => Open;\n",
            "}\n",
            "trait Describe {\n",
            "    fn describe(self, item: i64) -> i64;\n",
            "}\n",
            "type Box<T> { value: T; }\n",
            "impl Describe for Box<i64> {\n",
            "    fn describe(self, item: i64) -> i64 { item + self.value }\n",
            "}\n",
            "impl Describe for Box<string> {\n",
            "    fn describe(self, item: i64) -> i64 { item }\n",
            "}\n",
        );
        let pr = hew_parser::parse(source);
        assert!(pr.errors.is_empty(), "{:?}", pr.errors);
        let tc = type_check(&pr);
        assert!(tc.errors.is_empty(), "{:?}", tc.errors);
        let first = source
            .find("fn describe(self, item: i64) -> i64 { item +")
            .unwrap()
            + "fn describe(self, ".len();
        let first_hover = hover(source, &pr, Some(&tc), first)
            .expect("parameter hover inside first specialized impl must succeed");
        assert!(
            first_hover.contents.contains("item: i64"),
            "{}",
            first_hover.contents
        );

        let second = source
            .rfind("fn describe(self, item: i64) -> i64 { item }")
            .unwrap()
            + "fn describe(self, ".len();
        let second_hover = hover(source, &pr, Some(&tc), second)
            .expect("parameter hover inside second specialized impl must succeed");
        assert!(
            second_hover.contents.contains("item: i64"),
            "{}",
            second_hover.contents
        );
    }

    #[test]
    fn hover_param_in_aliased_foreign_impl_resolves_checked_sig() {
        let imported_src = "pub type Foo {\n    n: i64;\n}\n";
        let root_src = concat!(
            "import shapes as s;\n",
            "trait Tagged {\n",
            "    fn tag(self, suffix: string) -> string;\n",
            "}\n",
            "impl Tagged for s.Foo {\n",
            "    fn tag(self, suffix: string) -> string { suffix }\n",
            "}\n",
            "fn main() {}\n",
        );
        let imported = hew_parser::parse(imported_src);
        assert!(imported.errors.is_empty(), "{:?}", imported.errors);
        let mut root = hew_parser::parse(root_src);
        assert!(root.errors.is_empty(), "{:?}", root.errors);

        let imported_id = hew_parser::module::ModulePath::new(["shapes"]);
        let root_id = hew_parser::module::ModulePath::root();
        let imported_items: Vec<_> = imported.program.items.clone();
        for (item, _) in &mut root.program.items {
            if let Item::Import(import) = item {
                if import.path.to_string() == "shapes" {
                    import.resolved_items = Some(imported_items.clone().into());
                }
            }
        }
        let mut graph = hew_parser::module::ModuleGraph::new(root_id.clone());
        graph
            .add_module(hew_parser::module::Module {
                id: imported_id.clone(),
                items: imported_items.into(),
                imports: Vec::new(),
                source_paths: Vec::new(),
                doc: None,
            })
            .expect("add shapes module");
        graph
            .add_module(hew_parser::module::Module {
                id: root_id.clone(),
                items: root.program.items.clone().into(),
                imports: Vec::new(),
                source_paths: Vec::new(),
                doc: None,
            })
            .expect("add root module");
        graph.topo_order = vec![imported_id, root_id];
        root.program.module_graph = Some(graph);

        let tc = type_check(&root);
        assert!(tc.errors.is_empty(), "{:?}", tc.errors);
        let offset = root_src.rfind("suffix: string").unwrap();
        let result = hover(root_src, &root, Some(&tc), offset)
            .expect("parameter hover inside aliased foreign impl must succeed");
        assert!(
            result.contents.contains("suffix: string"),
            "{}",
            result.contents
        );
    }

    #[test]
    fn hover_type_field_declaration_skips_preceding_comments() {
        let source = concat!(
            "type Point {\n",
            "    // x: horizontal coordinate (x)\n",
            "    x: i32;\n",
            "    /// y: vertical coordinate (y)\n",
            "    y: i64;\n",
            "    /* outer /* z: nested */ z comment */\n",
            "    z: f64;\n",
            "    w /* w */ : bool;\n",
            "}\n",
            "type label {\n",
            "    // label in comment\n",
            "    label: string;\n",
            "}\n",
        );
        let pr = hew_parser::parse(source);
        assert!(pr.errors.is_empty(), "{:?}", pr.errors);
        let tc = type_check(&pr);
        assert!(tc.errors.is_empty(), "{:?}", tc.errors);

        for (comment_needle, field_needle, name, expected_ty) in [
            ("x: horizontal", "x: i32;", "x", "i32"),
            ("y: vertical", "y: i64;", "y", "i64"),
            ("z: nested", "z: f64;", "z", "f64"),
            ("/* w */", "w /* w */", "w", "bool"),
        ] {
            let comment_offset = source.find(comment_needle).unwrap()
                + usize::from(comment_needle.starts_with("/* ")) * 3;
            assert!(
                hover(source, &pr, Some(&tc), comment_offset).is_none(),
                "hover inside comment mentioning `{name}` must not match field declaration"
            );

            let field_offset = source.find(field_needle).unwrap();
            let result = hover(source, &pr, Some(&tc), field_offset)
                .unwrap_or_else(|| panic!("hover on `{name}` field declaration must succeed"));
            assert_eq!(
                result.contents,
                format!("```hew\n(field) {name}: {expected_ty};\n```")
            );
            assert_eq!(
                result.span,
                Some(OffsetSpan {
                    start: field_offset,
                    end: field_offset + name.len(),
                })
            );
        }

        // Field sharing the declaring type's name after a comment mentioning it.
        let label_comment = source.find("label in comment").unwrap();
        let label_comment_hover = hover(source, &pr, Some(&tc), label_comment);
        assert!(
            label_comment_hover
                .as_ref()
                .is_none_or(|h| !h.contents.contains("(field) label")),
            "hover on `label` in comment must not match field declaration: {label_comment_hover:?}"
        );
        let label_field = source.find("label: string;").unwrap();
        let label_hover = hover(source, &pr, Some(&tc), label_field)
            .expect("hover on `label` field declaration must succeed");
        assert_eq!(label_hover.contents, "```hew\n(field) label: string;\n```");
        assert_eq!(
            label_hover.span,
            Some(OffsetSpan {
                start: label_field,
                end: label_field + "label".len(),
            })
        );
    }

    fn make_record_parse_result(source_len: usize, fields: Vec<(&str, &str, Span)>) -> ParseResult {
        use hew_parser::ast::{Path, Program, RecordDecl, RecordField, Visibility};

        let record_fields = fields
            .into_iter()
            .map(|(name, ty_name, ty_span)| RecordField {
                name: Ident::new(name),
                ty: (
                    TypeExpr::Named {
                        path: Path::single(Ident::new(ty_name), ty_span.clone()),
                        type_args: None,
                    },
                    ty_span,
                ),
                doc_comment: None,
                span: 0..0,
            })
            .collect();

        ParseResult {
            program: Program {
                items: vec![(
                    Item::Record(RecordDecl {
                        visibility: Visibility::Private,
                        name: Ident::new("Metric"),
                        type_params: None,
                        where_clause: None,
                        kind: RecordKind::Named(record_fields),
                        doc_comment: None,
                        span: 0..source_len,
                    }),
                    0..source_len,
                )],
                module_doc: None,
                module_graph: None,
                expansions: hew_parser::macro_syntax::ExpansionMap::default(),
            },
            errors: vec![],
            contextual_keyword_starts: vec![],
            recovered_spans: vec![],
        }
    }

    #[test]
    fn hover_record_field_declaration_skips_preceding_comments() {
        let source = concat!(
            "record Metric {\n",
            "    // count: sample count before declaration\n",
            "    count: i64;\n",
            "    /// /* nested /* label: tag */ */ label doc\n",
            "    /* label: block comment */\n",
            "    label: string;\n",
            "}\n",
        );
        let count_ty_start = source.find("i64;").unwrap();
        let label_ty_start = source.find("string;").unwrap();
        let count_comment = source.find("count: sample").unwrap();
        let count_decl = source.find("count: i64;").unwrap();
        let label_comment = source.find("label: block").unwrap();
        let label_decl = source.find("label: string;").unwrap();

        let tc = TypeCheckOutput::default();
        for (case, pr) in [
            (
                "with type spans",
                make_record_parse_result(
                    source.len(),
                    vec![
                        ("count", "i64", count_ty_start..count_ty_start + "i64".len()),
                        (
                            "label",
                            "string",
                            label_ty_start..label_ty_start + "string".len(),
                        ),
                    ],
                ),
            ),
            (
                "with synthetic spans",
                make_record_parse_result(
                    source.len(),
                    vec![("count", "i64", 0..0), ("label", "string", 0..0)],
                ),
            ),
        ] {
            for (comment_offset, name) in [(count_comment, "count"), (label_comment, "label")] {
                assert!(
                    hover(source, &pr, Some(&tc), comment_offset).is_none(),
                    "{case}: comment mentioning `{name}` must not hover as field"
                );
            }
            for (decl_offset, name, ty_name) in [
                (count_decl, "count", "i64"),
                (label_decl, "label", "string"),
            ] {
                let result = hover(source, &pr, Some(&tc), decl_offset)
                    .unwrap_or_else(|| panic!("{case}: hover on `{name}` must succeed"));
                assert_eq!(
                    result.contents,
                    format!("```hew\n(field) {name}: {ty_name};\n```")
                );
                assert_eq!(
                    result.span,
                    Some(OffsetSpan {
                        start: decl_offset,
                        end: decl_offset + name.len(),
                    })
                );
            }
        }
    }

    #[test]
    fn hover_ignores_out_of_bounds_and_mid_utf8_expr_spans() {
        let source = "fn main() { let s = \"café — 🦀\"; }";
        let pr = hew_parser::parse(source);
        let crab = source.find('🦀').expect("emoji present");
        let mut tc = TypeCheckOutput::default();
        // Mid-character UTF-8 span and out-of-range span must not panic.
        tc.expr_types.insert(
            SpanKey {
                start: crab + 1,
                end: crab + 3,
                module_idx: 0,
            },
            Ty::String,
        );
        tc.expr_types.insert(
            SpanKey {
                start: 0,
                end: source.len() + 20,
                module_idx: 0,
            },
            Ty::I64,
        );

        assert!(hover(source, &pr, Some(&tc), crab + 2).is_none());
        assert!(hover(source, &pr, Some(&tc), source.len() + 10).is_none());
    }

    #[test]
    fn hover_on_the_first_character_of_a_file() {
        let source = "import std.fs;\n\nfn main() {}\n";
        let parsed = hew_parser::parse(source);
        let mut checker = hew_types::Checker::new(ModuleRegistry::new(vec![]));
        let output = checker.check_program(&parsed.program);
        assert!(hover(source, &parsed, Some(&output), 0).is_none());
    }
}
