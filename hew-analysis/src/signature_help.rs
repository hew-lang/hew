//! Signature help analysis: determine the active function call and parameter at a cursor position.

use hew_types::check::scope::Resolution;
use hew_types::check::FnSig;
use hew_types::TypeCheckOutput;

use crate::method_lookup::{find_receiver_type, lookup_method_sig as lookup_receiver_method_sig};
use crate::{ParameterInfo, SignatureHelpResult, SignatureInfo};

struct CallContext {
    callee: String,
    callee_start: usize,
    callee_end: usize,
    receiver_end: Option<usize>,
    /// Source text of each argument up to the cursor; the last is the one
    /// the cursor is in.
    args: Vec<String>,
}

impl CallContext {
    /// The parameter the cursor's argument fills: the one it names, or its
    /// position when it names none.
    fn active_param(&self, sig: &FnSig) -> usize {
        let current = self.args.last().map_or("", String::as_str);
        argument_label(current)
            .and_then(|name| sig.param_names.iter().position(|param| param == name))
            .unwrap_or(self.args.len().saturating_sub(1))
    }
}

/// The parameter name an argument's text starts with, as in `timeout: 5s`.
/// Skips leading whitespace and comments so `/* comment */ name: expr` still
/// resolves its label.
fn argument_label(text: &str) -> Option<&str> {
    use hew_lexer::Token;

    let mut tokens = hew_lexer::lex_fragment(text)
        .into_iter()
        .filter(|(tok, _)| !matches!(tok, Token::DocComment(_) | Token::InnerDocComment(_)));
    let (first_tok, first_span) = tokens.next()?;
    if !hew_parser::parser::Parser::is_ident_token(&first_tok) {
        return None;
    }
    let (second_tok, _) = tokens.next()?;
    matches!(second_tok, Token::Colon).then(|| &text[first_span.start..first_span.end])
}

/// `name: ` completions for the parameters the call under the cursor has not
/// yet supplied, offered where an argument starts.
#[must_use]
pub fn named_argument_completions(
    source: &str,
    tc: &TypeCheckOutput,
    offset: usize,
) -> Vec<crate::CompletionItem> {
    let offset = crate::util::clamp_char_boundary(source, offset);
    let Some(context) = find_call_context(source, offset) else {
        return Vec::new();
    };
    let current = context.args.last().map_or("", String::as_str).trim_start();
    if !current.chars().all(|c| c.is_alphanumeric() || c == '_') {
        return Vec::new();
    }
    let Some(sig) = find_call_sig(&context, tc) else {
        return Vec::new();
    };
    let earlier = &context.args[..context.args.len() - 1];
    let positional = earlier
        .iter()
        .take_while(|arg| argument_label(arg).is_none())
        .count();
    let named: Vec<&str> = earlier
        .iter()
        .filter_map(|arg| argument_label(arg))
        .collect();
    sig.param_names
        .iter()
        .skip(positional)
        .filter(|name| !name.starts_with('_') && !named.contains(&name.as_str()))
        .map(|name| crate::CompletionItem {
            label: format!("{name}:"),
            kind: crate::CompletionKind::Variable,
            detail: Some("named argument".to_string()),
            documentation: None,
            insert_text: Some(format!("{name}: ")),
            insert_text_is_snippet: false,
            sort_text: Some(format!("0_{name}")),
        })
        .collect()
}

/// The type of the parameter that the argument at `offset` fills.
pub(crate) fn expected_argument(
    source: &str,
    tc: &TypeCheckOutput,
    offset: usize,
) -> Option<hew_types::Ty> {
    let context = find_call_context(source, offset)?;
    let sig = find_call_sig(&context, tc)?;
    Some(sig.params.get(context.active_param(&sig))?.ty.clone())
}

/// Build signature help at the given byte offset within `source`.
///
/// Returns a `SignatureHelpResult` with parameter label offsets, or `None` if the
/// cursor is not inside a recognized function call.
#[expect(
    clippy::cast_possible_truncation,
    reason = "active parameter index and label offsets fit in u32"
)]
#[must_use]
pub fn build_signature_help(
    source: &str,
    tc: &TypeCheckOutput,
    offset: usize,
) -> Option<SignatureHelpResult> {
    let offset = crate::util::clamp_char_boundary(source, offset);
    let context = find_call_context(source, offset)?;
    let actor_call = actor_call_signature(tc, |span| {
        span.start == context.callee_start && span.end >= offset
    });
    let sig = match actor_call {
        Some((_, sig)) => sig,
        None => find_call_sig(&context, tc)?,
    };
    let active_param = context.active_param(&sig);
    let label = format_sig_label(&context.callee, &sig);

    // Build parameter infos with byte-offset ranges within the label string.
    let mut params = Vec::new();
    for (name, ty) in sig.param_names.iter().zip(&sig.params) {
        let param_text = crate::hover::format_named_parameter(name, ty);
        if let Some(start) = label.find(&param_text) {
            params.push(ParameterInfo {
                label_start: start as u32,
                label_end: (start + param_text.len()) as u32,
            });
        }
    }

    Some(SignatureHelpResult {
        signatures: vec![SignatureInfo {
            label,
            documentation: sig.doc_comment.clone(),
            parameters: params,
        }],
        active_signature: Some(0),
        active_parameter: Some(active_param as u32),
    })
}

/// The handler that the innermost actor call selected by `covers` reaches, and
/// its signature as the caller sees it.
///
/// Checked actor dispatch identifies the handler through mailbox and policy
/// views. The checked call result is the value the caller receives.
pub(crate) fn actor_call_signature(
    tc: &TypeCheckOutput,
    covers: impl Fn(&hew_types::check::SpanKey) -> bool,
) -> Option<(hew_types::DefId, FnSig)> {
    use hew_types::check::ActorMethodKind;
    let (span, dispatch) = tc
        .actor_method_dispatch
        .iter()
        .filter(|(span, _)| span.module_idx == 0 && covers(span))
        .min_by_key(|(span, _)| span.end - span.start)?;
    let method = match dispatch {
        ActorMethodKind::Ask { method, .. }
        | ActorMethodKind::Message { method, .. }
        | ActorMethodKind::StreamProducer(method, _) => *method,
    };
    let mut sig = tc.fn_sigs.get(&method)?.clone();
    sig.return_type = tc.expr_types.get(span)?.clone();
    Some((method, sig))
}

fn find_call_sig(context: &CallContext, tc: &TypeCheckOutput) -> Option<FnSig> {
    let (start, end) = (context.callee_start, context.callee_end);
    let resolved = crate::identity::resolved_callee(tc, start, end);
    let mut sig = resolved
        .and_then(|resolution| crate::identity::declaration_signature(tc, resolution))
        .cloned()
        .or_else(|| find_receiver_method_sig(context, tc))
        .or_else(|| {
            crate::identity::lexical_signature(tc, resolved, &context.callee, start).cloned()
        })?;
    // Like the checker, append the operation option only at the call site.
    let offload = match resolved {
        Some(Resolution::Def(id) | Resolution::Member(id)) => {
            tc.extern_contracts.is_offload(tc.defs.callable(id))
        }
        _ => false,
    };
    if (sig.io_timeout || offload) && !sig.param_names.iter().any(|name| name == "timeout") {
        sig.param_names.push("timeout".into());
        sig.params
            .push(hew_parser::ast::CallableParameter::borrowed(
                hew_types::Ty::Duration,
            ));
        sig.param_defaults.push(None);
    }
    Some(sig)
}

enum OpenDelimiter {
    Paren {
        pos: usize,
        base: usize,
        commas: Vec<usize>,
    },
    Bracket,
    Brace,
    ClosurePipe,
}

/// Find the call the cursor is inside and its arguments up to the cursor.
fn find_call_context(source: &str, offset: usize) -> Option<CallContext> {
    let offset = crate::util::clamp_char_boundary(source, offset);
    let mut stack: Vec<OpenDelimiter> = Vec::new();
    let mut base = 0usize;

    // Lex forward up to the cursor so delimiters and commas inside strings,
    // character literals, comments, closure parameter lists and generic type
    // arguments never corrupt the active call frame. When the prefix ends
    // inside an unfinished `f"..."` interpolation, continue lexing inside the
    // open `{ ... }` expression.
    while let Some(next_base) = scan_call_delimiters(source, base, offset, &mut stack) {
        if next_base <= base || next_base > offset {
            break;
        }
        base = next_base;
    }

    let OpenDelimiter::Paren {
        pos: paren_pos,
        base: expr_base,
        commas,
    } = stack.pop()?
    else {
        return None;
    };

    let (callee, receiver_end, callee_start, callee_end) =
        extract_fn_name_before(source, expr_base, paren_pos)?;
    let bounds: Vec<usize> = std::iter::once(paren_pos)
        .chain(commas)
        .chain(std::iter::once(offset))
        .collect();
    let args = bounds
        .windows(2)
        .map(|pair| source[pair[0] + 1..pair[1]].to_string())
        .collect();
    Some(CallContext {
        callee,
        callee_start,
        callee_end,
        receiver_end,
        args,
    })
}

/// Scan `source[base..offset]` into `stack`, returning `Some(expr_start)` when
/// the slice ends inside an unclosed `f"..."` interpolation whose expression
/// begins at `expr_start`.
fn scan_call_delimiters(
    source: &str,
    base: usize,
    offset: usize,
    stack: &mut Vec<OpenDelimiter>,
) -> Option<usize> {
    use hew_lexer::{LexError, Token};

    let slice = &source[base..offset];
    let tokens: Vec<_> = if base == 0 {
        hew_lexer::Lexer::new(slice).collect()
    } else {
        hew_lexer::lex_fragment(slice)
    };
    let mut prev_idx: Option<usize> = None;
    let mut idx = 0usize;
    while idx < tokens.len() {
        let (token, span) = &tokens[idx];
        if matches!(token, Token::DocComment(_) | Token::InnerDocComment(_)) {
            idx += 1;
            continue;
        }
        let abs_start = base + span.start;
        match token {
            Token::Error(LexError::UnterminatedString)
                if slice[span.start..span.end].starts_with("f\"") =>
            {
                if let Some(expr_start) =
                    find_open_interpolation(source.as_bytes(), abs_start + 2, offset)
                {
                    stack.push(OpenDelimiter::Brace);
                    return Some(expr_start);
                }
            }
            Token::Less if prev_idx.is_some_and(|p| can_precede_generic_args(&tokens[p].0)) => {
                if let Some(close_idx) = generic_type_args_end(&tokens, idx) {
                    prev_idx = Some(close_idx);
                    idx = close_idx + 1;
                    continue;
                }
            }
            Token::Pipe => {
                if matches!(stack.last(), Some(OpenDelimiter::ClosurePipe)) {
                    stack.pop();
                } else if prev_idx.is_none_or(|p| !ends_value_expr(&tokens[p].0)) {
                    stack.push(OpenDelimiter::ClosurePipe);
                }
            }
            Token::LeftParen => stack.push(OpenDelimiter::Paren {
                pos: abs_start,
                base,
                commas: Vec::new(),
            }),
            Token::LeftBracket | Token::HashBracket => stack.push(OpenDelimiter::Bracket),
            Token::LeftBrace => stack.push(OpenDelimiter::Brace),
            Token::RightParen => {
                pop_to_delimiter(stack, |d| matches!(d, OpenDelimiter::Paren { .. }));
            }
            Token::RightBracket => pop_to_delimiter(stack, |d| matches!(d, OpenDelimiter::Bracket)),
            Token::RightBrace => pop_to_delimiter(stack, |d| matches!(d, OpenDelimiter::Brace)),
            Token::Comma => {
                if let Some(OpenDelimiter::Paren { commas, .. }) = stack.last_mut() {
                    commas.push(abs_start);
                }
            }
            _ => {}
        }
        prev_idx = Some(idx);
        idx += 1;
    }
    None
}

fn pop_to_delimiter(stack: &mut Vec<OpenDelimiter>, matches_open: impl Fn(&OpenDelimiter) -> bool) {
    if let Some(pos) = stack.iter().rposition(matches_open) {
        stack.truncate(pos);
    }
}

/// If `bytes[body_start..end]` (the body of an unclosed `f"..."` literal) has
/// an interpolation `{` still open at `end`, return the start offset of its
/// expression.
fn find_open_interpolation(bytes: &[u8], body_start: usize, end: usize) -> Option<usize> {
    let region = &bytes[..end];
    let mut i = body_start;
    while i < end {
        match region[i] {
            b'\\' => i = (i + 2).min(end),
            b'{' => {
                let close = hew_lexer::interpolation_end(region, i + 1);
                if close == end {
                    if region.get(i + 1) == Some(&b'{') {
                        // Escaped `{{` is literal text, not an open interpolation.
                        i += 2;
                    } else {
                        return Some(i + 1);
                    }
                } else {
                    i = close + 1;
                }
            }
            b'"' => return None,
            _ => i += 1,
        }
    }
    None
}

fn ends_value_expr(token: &hew_lexer::Token<'_>) -> bool {
    use hew_lexer::Token;

    hew_parser::parser::Parser::is_ident_token(token)
        || matches!(
            token,
            Token::Integer(_)
                | Token::Float(_)
                | Token::Duration(_)
                | Token::StringLit(_)
                | Token::RawString(_)
                | Token::InterpolatedString(_)
                | Token::CharLit(_)
                | Token::ByteStringLit(_)
                | Token::RegexLiteral(_)
                | Token::True
                | Token::False
                | Token::RightParen
                | Token::RightBracket
                | Token::RightBrace
                | Token::Question
        )
}

fn can_precede_generic_args(token: &hew_lexer::Token<'_>) -> bool {
    hew_parser::parser::Parser::is_ident_token(token)
        || matches!(token, hew_lexer::Token::DoubleColon)
}

fn is_type_arg_interior_token(token: &hew_lexer::Token<'_>) -> bool {
    use hew_lexer::Token;

    hew_parser::parser::Parser::is_ident_token(token)
        || matches!(
            token,
            Token::Comma
                | Token::Dot
                | Token::DoubleColon
                | Token::Semicolon
                | Token::Arrow
                | Token::Fn
                | Token::Ampersand
                | Token::Star
                | Token::Mut
                | Token::Dyn
                | Token::Impl
                | Token::Question
                | Token::Integer(_)
                | Token::DocComment(_)
                | Token::InnerDocComment(_)
        )
}

fn generic_args_followed_by_commit(next: Option<&hew_lexer::Token<'_>>) -> bool {
    use hew_lexer::Token;

    // Require an explicit following token so an unfinished comparison at the
    // cursor (`cmp_call(a < b, c > `) never commits as `<b, c>` type arguments.
    matches!(
        next,
        Some(
            Token::LeftParen
                | Token::Dot
                | Token::DoubleColon
                | Token::LeftBrace
                | Token::Semicolon
                | Token::Comma
                | Token::RightParen
                | Token::RightBracket
                | Token::RightBrace
                | Token::Pipe
                | Token::Question
        )
    )
}

/// If `tokens[start]` is `<` opening a balanced generic type-argument list that
/// commits (distinguishing `<T, U>(...)` from `a < b, c > d`), return the index
/// of its closing `>` or `>>` token.
fn generic_type_args_end(
    tokens: &[(hew_lexer::Token<'_>, hew_lexer::Span)],
    start: usize,
) -> Option<usize> {
    use hew_lexer::Token;

    if !matches!(tokens.get(start), Some((Token::Less, _))) {
        return None;
    }
    let mut angle_depth = 0usize;
    let mut paren_depth = 0usize;
    let mut bracket_depth = 0usize;
    let mut idx = start;
    while let Some((token, _)) = tokens.get(idx) {
        match token {
            Token::Less => angle_depth += 1,
            Token::Greater => {
                angle_depth = angle_depth.checked_sub(1)?;
                if angle_depth == 0 {
                    if paren_depth != 0 || bracket_depth != 0 {
                        return None;
                    }
                    return generic_args_followed_by_commit(tokens.get(idx + 1).map(|(t, _)| t))
                        .then_some(idx);
                }
            }
            Token::GreaterGreater if angle_depth >= 2 => {
                angle_depth -= 2;
                if angle_depth == 0 {
                    if paren_depth != 0 || bracket_depth != 0 {
                        return None;
                    }
                    return generic_args_followed_by_commit(tokens.get(idx + 1).map(|(t, _)| t))
                        .then_some(idx);
                }
            }
            Token::LeftParen => paren_depth += 1,
            Token::RightParen => paren_depth = paren_depth.checked_sub(1)?,
            Token::LeftBracket => bracket_depth += 1,
            Token::RightBracket => bracket_depth = bracket_depth.checked_sub(1)?,
            token if is_type_arg_interior_token(token) => {}
            _ => return None,
        }
        idx += 1;
    }
    None
}

/// Strip a balanced trailing `<...>` generic type-argument list from a callee
/// prefix (e.g. `pair<string, i64>` -> `pair`) without matching comparisons.
fn strip_trailing_type_args(before: &str) -> &str {
    use hew_lexer::Token;

    let tokens = hew_lexer::lex_fragment(before);
    if !matches!(
        tokens.last().map(|(tok, _)| tok),
        Some(Token::Greater | Token::GreaterGreater)
    ) {
        return before;
    }
    let mut angle_depth = 0usize;
    let mut paren_depth = 0usize;
    let mut bracket_depth = 0usize;
    for (token, span) in tokens.into_iter().rev() {
        match token {
            Token::Greater => angle_depth += 1,
            Token::GreaterGreater => angle_depth += 2,
            Token::Less => {
                let Some(next) = angle_depth.checked_sub(1) else {
                    return before;
                };
                angle_depth = next;
                if angle_depth == 0 {
                    if paren_depth != 0 || bracket_depth != 0 {
                        return before;
                    }
                    return before[..span.start].trim_end();
                }
            }
            Token::LessLess => {
                let Some(next) = angle_depth.checked_sub(2) else {
                    return before;
                };
                angle_depth = next;
                if angle_depth == 0 {
                    if paren_depth != 0 || bracket_depth != 0 {
                        return before;
                    }
                    return before[..span.start].trim_end();
                }
            }
            Token::RightParen => paren_depth += 1,
            Token::LeftParen => {
                let Some(next) = paren_depth.checked_sub(1) else {
                    return before;
                };
                paren_depth = next;
            }
            Token::RightBracket => bracket_depth += 1,
            Token::LeftBracket => {
                let Some(next) = bracket_depth.checked_sub(1) else {
                    return before;
                };
                bracket_depth = next;
            }
            token if is_type_arg_interior_token(&token) => {}
            _ => return before,
        }
    }
    before
}

/// Extract the function/method name immediately before the `(` at `paren_pos`
/// within the expression slice starting at `expr_base`.
fn extract_fn_name_before(
    source: &str,
    expr_base: usize,
    paren_pos: usize,
) -> Option<(String, Option<usize>, usize, usize)> {
    let before = strip_trailing_type_args(source[expr_base..paren_pos].trim_end());
    if before.is_empty() {
        return None;
    }
    let bytes = before.as_bytes();
    let end = bytes.len();
    let mut start = end;

    while start > 0 {
        let ch = bytes[start - 1];
        if ch.is_ascii_alphanumeric() || ch == b'_' || ch == b'.' || ch == b':' {
            start -= 1;
        } else {
            break;
        }
    }

    if start == end {
        return None;
    }

    let callee = before[start..end].to_string();
    let abs_start = expr_base + start;
    let abs_end = expr_base + end;
    let receiver_end = callee.rfind('.').map(|dot_pos| abs_start + dot_pos);

    Some((callee, receiver_end, abs_start, abs_end))
}

fn find_receiver_method_sig(context: &CallContext, tc: &TypeCheckOutput) -> Option<FnSig> {
    let receiver_end = context.receiver_end?;
    let method = hew_types::short_name(&context.callee);
    let receiver_ty = find_receiver_type(tc, receiver_end)?;
    lookup_receiver_method_sig(tc, receiver_ty, method)
}

/// Format signature label like `fn name(param1: Type, param2: Type) -> RetType`.
fn format_sig_label(name: &str, sig: &FnSig) -> String {
    let params: Vec<String> = sig
        .param_names
        .iter()
        .zip(&sig.params)
        .map(|(n, t)| crate::hover::format_named_parameter(n, t))
        .collect();
    let display_name = name
        .rsplit(['.', ':'])
        .find(|s| !s.is_empty())
        .unwrap_or(name);
    crate::hover::format_fn_sig_line(display_name, &params, sig)
}

#[cfg(test)]
mod tests {
    use super::*;
    use hew_types::check::{SpanKey, TypeDef, TypeDefKind};
    use hew_types::Ty;
    use rustc_hash::{FxHashMap as HashMap, FxHashSet as HashSet};

    fn make_tc_with_fn_sigs(fn_sigs: HashMap<String, FnSig>) -> TypeCheckOutput {
        let fn_sig_parts = hew_types::check::FnSigFixture::new(fn_sigs).into_parts();
        TypeCheckOutput {
            expr_types: HashMap::default(),
            resolved_expr_types: hew_types::LayeredMap::new(),
            resolved_binding_types: hew_types::LayeredMap::new(),
            is_type_patterns: HashMap::default(),
            assign_target_kinds: HashMap::default(),
            assign_target_shapes: HashMap::default(),
            errors: vec![],
            warnings: vec![],
            type_defs: hew_types::LayeredMap::new(),
            fn_sigs: fn_sig_parts.0,
            defs: fn_sig_parts.1,
            root_value_bindings: HashSet::default(),
            handle_bearing_structs: rustc_hash::FxHashSet::default(),
            resource_close: HashMap::default(),
            linear_abandon: HashMap::default(),
            opaque_resource_candidates: hew_types::check::OpaqueResourceCandidateGraph::default(),
            cycle_capable_actors: HashSet::default(),
            user_modules: HashSet::default(),
            call_type_args: HashMap::default(),
            record_init_type_args: HashMap::default(),
            intrinsic_declarations: HashMap::default(),
            stack_hints: Vec::new(),
            actor_handler_state_guards: HashMap::default(),
            supervisor_child_slots: HashMap::default(),
            children_sites: HashMap::default(),
            dyn_trait_coercions: HashMap::default(),
            error_conversions: HashMap::default(),
            dyn_trait_method_calls: HashMap::default(),
            closure_capture_facts: rustc_hash::FxHashMap::default(),
            closure_escape_facts: rustc_hash::FxHashMap::default(),
            method_call_receiver_kinds: HashMap::default(),
            lowering_facts: HashMap::default(),
            method_call_rewrites: HashMap::default(),
            width_cast_lowerings: HashMap::default(),
            try_width_cast_lowerings: HashMap::default(),
            actor_method_dispatch: HashMap::default(),
            actor_protocol_descriptors: HashMap::default(),
            machine_method_dispatch: HashMap::default(),
            tail_ok_coercions: rustc_hash::FxHashSet::default(),
            pattern_resolutions: HashMap::default(),
            pattern_plans: HashMap::default(),
            lang_items: hew_types::LangItemRegistry::new(),
            resolved_calls: HashMap::default(),
            user_clone_record_seeds: vec![],
            import_type_name_aliases: HashMap::default(),
            ..TypeCheckOutput::default()
        }
    }

    fn make_tc_with_fn(
        name: &str,
        param_names: Vec<&str>,
        params: Vec<Ty>,
        ret: Ty,
    ) -> TypeCheckOutput {
        let sig = FnSig {
            param_names: param_names.into_iter().map(String::from).collect(),
            params: params
                .into_iter()
                .map(hew_parser::ast::CallableParameter::borrowed)
                .collect(),
            return_type: ret,
            ..FnSig::default()
        };
        let mut fn_sigs = HashMap::default();
        fn_sigs.insert(name.to_string(), sig);
        make_tc_with_fn_sigs(fn_sigs)
    }

    /// Build a `TypeCheckOutput` with specific `fn_sigs`, `type_defs`, and
    /// `expr_types`; all other fields are defaulted via `make_tc_with_fn_sigs`.
    fn make_tc_with_fields(
        fn_sigs: HashMap<String, FnSig>,
        type_defs: HashMap<hew_types::NominalId, hew_types::check::TypeDef>,
        expr_types: HashMap<hew_types::check::SpanKey, Ty>,
    ) -> TypeCheckOutput {
        let mut tc = make_tc_with_fn_sigs(fn_sigs);
        tc.type_defs = type_defs.into();
        tc.expr_types = expr_types;
        tc
    }

    #[test]
    fn sig_help_first_param() {
        // Cursor right after the opening paren — first parameter active
        let source = "greet(";
        let tc = make_tc_with_fn("greet", vec!["name"], vec![Ty::String], Ty::Unit);
        let result = build_signature_help(source, &tc, source.len());
        assert!(result.is_some(), "should provide signature help");
        let sh = result.unwrap();
        assert_eq!(sh.active_parameter, Some(0));
        assert_eq!(sh.signatures.len(), 1);
        assert!(sh.signatures[0].label.contains("fn greet("));
    }

    #[test]
    fn sig_help_second_param() {
        // After the first comma — second parameter active
        let source = "add(1, ";
        let tc = make_tc_with_fn("add", vec!["x", "y"], vec![Ty::I32, Ty::I32], Ty::I32);
        let result = build_signature_help(source, &tc, source.len());
        assert!(result.is_some());
        let sh = result.unwrap();
        assert_eq!(sh.active_parameter, Some(1));
    }

    #[test]
    fn no_sig_help_outside_call() {
        let source = "let x = 42";
        let tc = make_tc_with_fn("greet", vec!["name"], vec![Ty::String], Ty::Unit);
        let result = build_signature_help(source, &tc, source.len());
        assert!(result.is_none(), "no signature help outside function call");
    }

    #[test]
    fn sig_help_follows_a_named_argument() {
        let source = "span(end: 9, start: ";
        let tc = make_tc_with_fn(
            "span",
            vec!["start", "end"],
            vec![Ty::I64, Ty::I64],
            Ty::String,
        );
        let sh = build_signature_help(source, &tc, source.len()).expect("signature help");
        assert_eq!(
            sh.active_parameter,
            Some(0),
            "`start:` names the first parameter"
        );
        let sh = build_signature_help(source, &tc, "span(end: ".len()).expect("signature help");
        assert_eq!(
            sh.active_parameter,
            Some(1),
            "`end:` names the second parameter"
        );
    }

    #[test]
    fn named_argument_completions_offer_unsupplied_parameters() {
        let tc = make_tc_with_fn(
            "connect",
            vec!["host", "port", "timeout", "_trace"],
            vec![Ty::String, Ty::I64, Ty::I64, Ty::Bool],
            Ty::Unit,
        );
        let source = "connect(\"db\", timeout: 5, ";
        let labels: Vec<String> = named_argument_completions(source, &tc, source.len())
            .into_iter()
            .map(|item| item.label)
            .collect();
        assert_eq!(
            labels,
            vec!["port:"],
            "host is positional, timeout named, _trace hidden"
        );
        let inside_value = "connect(\"db\", timeout: 5";
        assert!(
            named_argument_completions(inside_value, &tc, inside_value.len()).is_empty(),
            "no labels are offered inside an argument's value"
        );
    }

    fn check(source: &str) -> TypeCheckOutput {
        let parsed = hew_parser::parse(source);
        hew_types::Checker::new(hew_types::module_registry::ModuleRegistry::new(vec![]))
            .check_program(&parsed.program)
    }

    /// The parameter labels of a signature, as its label spells them.
    fn parameter_labels(help: &SignatureHelpResult) -> Vec<&str> {
        let signature = &help.signatures[0];
        signature
            .parameters
            .iter()
            .map(|param| &signature.label[param.label_start as usize..param.label_end as usize])
            .collect()
    }

    #[test]
    fn implicit_timeout_is_offered_once_and_selects_the_duration_parameter() {
        let source = "read(path: \"file\", timeout: 1s)";
        let mut tc = make_tc_with_fn("read", vec!["path"], vec![Ty::String], Ty::Unit);
        let offset = source.find("timeout").unwrap();
        assert!(named_argument_completions(source, &tc, offset).is_empty());
        let id = *tc.fn_sigs.keys().next().unwrap();
        tc.fn_sigs.get_mut(&id).unwrap().io_timeout = true;
        let items = named_argument_completions(source, &tc, offset);
        assert_eq!(items.len(), 1);
        assert_eq!(items[0].insert_text.as_deref(), Some("timeout: "));
        let help = build_signature_help(source, &tc, offset + 9).unwrap();
        assert_eq!(
            parameter_labels(&help),
            ["path: string", "timeout: duration"]
        );
        assert_eq!(help.active_parameter, Some(1));
        let supplied = "read(timeout: 1s, ";
        assert!(!named_argument_completions(supplied, &tc, supplied.len())
            .iter()
            .any(|item| item.label == "timeout:"));
    }

    #[test]
    fn offloaded_extern_offers_timeout_at_the_call_site() {
        let source = r#"extern "C" { #[offload] fn slow(n: i64) -> i64; }
            fn main() { unsafe { let _ = slow(1, timeout: 1s); } }"#;
        let tc = check(source);
        let help = build_signature_help(source, &tc, source.find("timeout").unwrap()).unwrap();
        assert_eq!(parameter_labels(&help), ["n: i64", "timeout: duration"]);
    }

    #[test]
    fn shutdown_offers_the_labels_it_has_not_been_given() {
        for (written, offered) in [
            ("fn main() { shutdown(", &["within:", "code:"][..]),
            ("fn main() { shutdown(within: 1s, ", &["code:"][..]),
            ("fn main() { shutdown(code: 2, w", &["within:"][..]),
        ] {
            let labels: Vec<_> =
                named_argument_completions(written, &check(written), written.len())
                    .into_iter()
                    .map(|item| item.label)
                    .collect();
            assert_eq!(labels, offered, "{written}");
        }
    }

    #[test]
    fn sig_help_shows_the_shutdown_parameters() {
        let source = "fn main() { shutdown(code: 2, within: 1s); }";
        let output = check(source);
        for (label, active) in [("code", 1), ("within", 0)] {
            let offset = source.find(label).expect("a written label") + label.len() + 1;
            let help = build_signature_help(source, &output, offset).expect("signature help");
            assert_eq!(parameter_labels(&help), ["within: duration", "code: i64"]);
            assert_eq!(help.active_parameter, Some(active), "{label}");
        }
    }

    #[test]
    fn sig_help_in_an_actor_shows_its_method_before_a_module_function() {
        let source = "fn tidy(wide: i64) {}
            actor Svc {
                fn tidy(name: string, count: i64) {}
                receive fn go() { tidy(\"x\", 1); }
            }
            fn main() { tidy(2); }";
        let output = check(source);
        assert!(output.errors.is_empty(), "{:?}", output.errors);
        for (call, labels) in [
            ("tidy(\"x\", ", &["name: string", "count: i64"][..]),
            ("tidy(2", &["wide: i64"][..]),
        ] {
            let offset = source.find(call).expect("a call") + call.len();
            let help = build_signature_help(source, &output, offset).expect("signature help");
            assert_eq!(parameter_labels(&help), labels, "{call}");
        }
    }

    #[test]
    fn an_unfinished_call_in_an_actor_offers_its_method_before_a_hidden_function() {
        for (before, module, method) in [
            ("shutdown(", "", "fn shutdown(name: string, count: i64) {}"),
            (
                "tidy(",
                "fn tidy(wide: i64) {}",
                "fn tidy(name: string, count: i64) {}",
            ),
            (
                "let held = [tidy(",
                "fn tidy(wide: i64) {}",
                "fn tidy(name: string, count: i64) -> i64 { count }",
            ),
            (
                "match held { 1 => tidy(",
                "fn tidy(wide: i64) {}",
                "fn tidy(name: string, count: i64) {}",
            ),
        ] {
            for after in [
                "",
                "\n}\n}\nfn main() {}\n",
                "\nlet next = 1;\n}\n}\n",
                ")\n}\n}\n",
            ] {
                let written =
                    format!("{module}\nactor Svc {{ {method} receive fn go() {{ {before}");
                let source = format!("{written}{after}");
                let output = check(&source);
                let labels: Vec<_> = named_argument_completions(&source, &output, written.len())
                    .into_iter()
                    .map(|item| item.label)
                    .collect();
                assert_eq!(labels, ["name:", "count:"], "{source}");
                let help = build_signature_help(&source, &output, written.len())
                    .unwrap_or_else(|| panic!("signature help: {source}"));
                assert_eq!(
                    parameter_labels(&help),
                    ["name: string", "count: i64"],
                    "{source}"
                );
            }
        }
    }

    #[test]
    fn a_local_callee_takes_no_signature_from_a_function_it_hides() {
        let source = "fn tidy(wide: i64) {}
            fn main() { let tidy = |x: i64| x; tidy(1); }";
        let output = check(source);
        assert!(output.errors.is_empty(), "{:?}", output.errors);
        let offset = source.find("tidy(1").expect("the call") + "tidy(".len();
        assert!(build_signature_help(source, &output, offset).is_none());
        assert!(named_argument_completions(source, &output, offset).is_empty());
    }

    #[test]
    fn sig_help_with_nested_parens() {
        // Inner call is closed — cursor is in the outer call's second parameter
        let source = "add(inner(1), ";
        let tc = make_tc_with_fn("add", vec!["x", "y"], vec![Ty::I32, Ty::I32], Ty::I32);
        let result = build_signature_help(source, &tc, source.len());
        assert!(result.is_some());
        let sh = result.unwrap();
        assert_eq!(sh.active_parameter, Some(1));
    }

    #[test]
    fn sig_help_parameter_labels_have_offsets() {
        let source = "greet(";
        let tc = make_tc_with_fn(
            "greet",
            vec!["name", "age"],
            vec![Ty::String, Ty::I32],
            Ty::Unit,
        );
        let result = build_signature_help(source, &tc, source.len());
        assert!(result.is_some());
        let sh = result.unwrap();
        let sig = &sh.signatures[0];
        assert!(
            !sig.parameters.is_empty(),
            "should have parameter info entries"
        );
        for param in &sig.parameters {
            assert!(
                param.label_end > param.label_start,
                "parameter label should have non-zero length"
            );
        }
    }

    #[test]
    fn sig_help_uses_int_alias() {
        let source = "sum(";
        let tc = make_tc_with_fn("sum", vec!["value"], vec![Ty::I64], Ty::I64);
        let result = build_signature_help(source, &tc, source.len()).unwrap();
        assert_eq!(result.signatures[0].label, "fn sum(value: i64) -> i64");
    }

    /// Signature help must label an `impl`-block method on a named type with
    /// its full parameter list and return type. This is the analysis-layer
    /// coverage the LSP relies on for imported stdlib method surfaces once the
    /// module is inlined (e.g. regex `captures(input: string) -> CaptureMatches`).
    #[test]
    fn sig_help_labels_impl_block_method_with_return_type() {
        let source = "\
type Caps {
    count: i64;
}

type Matcher {
    id: i64;
}

trait MatcherMethods {
    fn captures(self, input: string) -> Caps;
}

impl MatcherMethods for Matcher {
    fn captures(self, input: string) -> Caps {
        Caps { count: 0 }
    }
}

fn probe(mat: Matcher, s: string) {
    let c = mat.captures(s);
}
";
        let parse_result = hew_parser::parse(source);
        assert!(
            parse_result.errors.is_empty(),
            "parse errors: {:?}",
            parse_result.errors
        );
        let registry = hew_types::module_registry::ModuleRegistry::new(vec![]);
        let mut checker = hew_types::Checker::new(registry);
        let tc = checker.check_program(&parse_result.program);
        assert!(
            !tc.errors
                .iter()
                .any(|e| e.severity == hew_types::error::Severity::Error),
            "fixture must type-check cleanly: {:?}",
            tc.errors
        );
        let call = source.find("mat.captures").expect("call present");
        let paren = call + source[call..].find('(').unwrap() + 1;
        let sh = build_signature_help(source, &tc, paren)
            .expect("signature help should resolve the impl-block method");
        assert_eq!(
            sh.signatures[0].label, "fn captures(input: string) -> Caps",
            "signature label should include the param list and return type",
        );
    }

    #[test]
    fn incomplete_method_signature_help_prefers_local_receiver_over_module_alias() {
        use hew_parser::ast::Item;

        let source = r"
            import library as alias;
            type Receiver { value: i64; }
            impl Receiver { fn method(self, count: i32) {} }
            fn module_call() {}
            fn receiver_call(alias: Receiver) { let _ = alias.value; }
        ";
        let mut parsed = hew_parser::parse(source);
        assert!(parsed.errors.is_empty(), "{:?}", parsed.errors);
        let Item::Import(import) = &mut parsed.program.items[0].0 else {
            panic!("expected module import");
        };
        let library = hew_parser::parse("pub fn method(capacity: i64) {}");
        assert!(library.errors.is_empty(), "{:?}", library.errors);
        import.resolved_items = Some(library.program.items.into());
        let tc = hew_types::Checker::new(hew_types::module_registry::ModuleRegistry::new(vec![]))
            .check_program(&parsed.program);
        assert!(tc.errors.is_empty(), "{:?}", tc.errors);

        // The incomplete call has a checked receiver and no callee resolution.
        let receiver_end = source.find("alias.value").unwrap() + "alias.".len();
        let incomplete = format!("{}method(", &source[..receiver_end]);
        let local = build_signature_help(&incomplete, &tc, incomplete.len()).unwrap();
        assert_eq!(local.signatures[0].label, "fn method(count: i32)");

        let body_start = source.find("fn module_call() {").unwrap() + "fn module_call() {".len();
        let incomplete = format!("{} alias.method(", &source[..body_start]);
        let module = build_signature_help(&incomplete, &tc, incomplete.len()).unwrap();
        assert_eq!(module.signatures[0].label, "fn method(capacity: i64)");
    }

    #[test]
    fn method_call_sig_help_does_not_fall_back_to_unrelated_top_level_function() {
        let source = "value.foo(";

        let mut fn_sigs = HashMap::default();
        fn_sigs.insert(
            "foo".to_string(),
            FnSig {
                param_names: vec!["count".to_string()],
                params: vec![hew_parser::ast::CallableParameter::borrowed(Ty::I32)],
                return_type: Ty::Unit,
                ..FnSig::default()
            },
        );

        let mut type_defs = HashMap::default();
        type_defs.insert(
            hew_types::NominalId::for_test("Widget"),
            TypeDef {
                kind: TypeDefKind::Struct,
                name: "Widget".to_string(),
                type_params: vec![],
                bounds: hew_types::check::ParamBounds::default(),
                fields: HashMap::default(),
                field_order: vec![],
                variants: HashMap::default(),
                implicit_variant_fields: HashMap::default(),
                methods: HashMap::default(),
                doc_comment: None,
                is_indirect: false,
            },
        );

        let mut expr_types = HashMap::default();
        expr_types.insert(
            SpanKey {
                start: 0,
                end: 5,
                module_idx: 0,
            },
            Ty::named_for_test("Widget", vec![]),
        );

        let tc = make_tc_with_fields(fn_sigs, type_defs, expr_types);

        let result = build_signature_help(source, &tc, source.len());
        assert!(
            result.is_none(),
            "method-call syntax must not fall back to unrelated top-level `foo`"
        );
    }

    #[test]
    fn method_call_sig_help_without_receiver_type_does_not_fall_back_to_unrelated_top_level_function(
    ) {
        let source = "value.foo(";
        let tc = make_tc_with_fn("foo", vec!["count"], vec![Ty::I32], Ty::Unit);

        let result = build_signature_help(source, &tc, source.len());
        assert!(
            result.is_none(),
            "method-call syntax without receiver typing must not fall back to unrelated top-level `foo`"
        );
    }

    #[test]
    fn sig_help_carries_doc_comment() {
        // A function with a doc comment must surface that comment on the
        // signature's `documentation` field.
        let sig = FnSig {
            param_names: vec!["x".to_string()],
            params: vec![hew_parser::ast::CallableParameter::borrowed(Ty::I32)],
            return_type: Ty::I32,
            doc_comment: Some("Returns the square of x.".to_string()),
            ..FnSig::default()
        };
        let mut fn_sigs = HashMap::default();
        fn_sigs.insert("square".to_string(), sig);
        let tc = make_tc_with_fn_sigs(fn_sigs);
        let source = "square(";
        let result = build_signature_help(source, &tc, source.len());
        assert!(result.is_some(), "expected signature help");
        let sh = result.unwrap();
        assert_eq!(
            sh.signatures[0].documentation.as_deref(),
            Some("Returns the square of x."),
            "signature info should carry the doc comment; got: {:?}",
            sh.signatures[0].documentation
        );
    }

    #[test]
    fn sig_help_without_doc_comment_has_none_documentation() {
        // A function without a doc comment must yield `None` — not an empty string.
        let source = "add(";
        let tc = make_tc_with_fn("add", vec!["a", "b"], vec![Ty::I32, Ty::I32], Ty::I32);
        let result = build_signature_help(source, &tc, source.len());
        assert!(result.is_some());
        let sh = result.unwrap();
        assert_eq!(
            sh.signatures[0].documentation, None,
            "function without doc comment must have None documentation in sig help"
        );
    }

    #[test]
    fn sig_help_ignores_delimiters_in_strings_chars_and_comments() {
        let tc = make_tc_with_fn(
            "fmt",
            vec!["a", "b", "c"],
            vec![Ty::String, Ty::String, Ty::String],
            Ty::Unit,
        );

        // Commas and parens inside string literals must not corrupt call or parameter index.
        let s1 = r#"fmt("hello, (world)", "#;
        let sh1 = build_signature_help(s1, &tc, s1.len()).expect("sig help after string with ,()");
        assert_eq!(sh1.active_parameter, Some(1));

        // Closing paren inside a string literal must not balance away the call's `(`.
        let s2 = r#"fmt("a)b", "#;
        let sh2 = build_signature_help(s2, &tc, s2.len()).expect("sig help after string with )");
        assert_eq!(sh2.active_parameter, Some(1));

        // Cursor inside an unclosed string containing a comma stays on parameter 0.
        let s3 = r#"fmt("hello, "#;
        let sh3 = build_signature_help(s3, &tc, s3.len()).expect("sig help inside string");
        assert_eq!(sh3.active_parameter, Some(0));

        // Char literals containing `(`, `)` and `,` must not confuse delimiter depth.
        let s4 = "fmt('(', ',', ";
        let sh4 = build_signature_help(s4, &tc, s4.len()).expect("sig help after char literals");
        assert_eq!(sh4.active_parameter, Some(2));

        // Line and block comments containing `(`, `)` and `,` must be ignored.
        let s5 = "fmt(1, // ), (\n /* ( , ) */ ";
        let sh5 = build_signature_help(s5, &tc, s5.len()).expect("sig help after comments");
        assert_eq!(sh5.active_parameter, Some(1));

        // Cursor inside an unterminated block comment still resolves the active call.
        let s6 = "fmt(1, /* ( , ";
        let sh6 = build_signature_help(s6, &tc, s6.len()).expect("sig help inside block comment");
        assert_eq!(sh6.active_parameter, Some(1));
    }

    #[test]
    fn sig_help_and_named_completions_handle_mid_utf8_and_out_of_range_offsets() {
        let source = "greet(\"café — 🦀\", \"ok\")";
        let tc = make_tc_with_fn(
            "greet",
            vec!["greeting", "target"],
            vec![Ty::String, Ty::String],
            Ty::Unit,
        );
        for offset in 0..=source.len() + 6 {
            let _ = build_signature_help(source, &tc, offset);
            let _ = named_argument_completions(source, &tc, offset);
        }
        let crab = source.find('🦀').expect("emoji present");
        let sh = build_signature_help(source, &tc, crab + 2)
            .expect("mid-char offset inside first arg resolves active call");
        assert_eq!(sh.active_parameter, Some(0));
    }

    #[test]
    fn sig_help_and_named_completions_work_inside_unfinished_fstring_interpolation() {
        let source = r#"
fn inner(first: i64, second: i64) -> i64 { first + second }
fn outer(msg: string, count: i64) {}
fn main() {
    outer(f"{inner(1, 2)}", 3);
}
"#;
        let tc = check(source);
        assert!(tc.errors.is_empty(), "{:?}", tc.errors);
        let cursor = source.find("inner(1, 2").expect("inner call") + "inner(1, ".len();
        let sh = build_signature_help(source, &tc, cursor)
            .expect("signature help inside f-string interpolation");
        assert_eq!(
            sh.signatures[0].label,
            "fn inner(first: i64, second: i64) -> i64"
        );
        assert_eq!(sh.active_parameter, Some(1));

        let labels: Vec<_> = named_argument_completions(source, &tc, cursor)
            .into_iter()
            .map(|item| item.label)
            .collect();
        assert_eq!(labels, vec!["second:"]);
    }

    #[test]
    fn sig_help_handles_closures_generic_args_and_comparisons() {
        let source = r#"
fn apply(cb: fn(i64, i64) -> i64, value: i64) -> i64 { cb(value, value) }
fn pair<A, B>(left: A, right: B) -> B { right }
fn outer(first: i64, second: i64) -> i64 { first + second }
fn cmp_call(a: bool, b: bool) -> bool { a && b }
fn bitwise(x: i64, y: i64, z: i64) -> i64 { x + y + z }
fn main() {
    let _ = apply(|a, b| a + b, 1);
    let _ = outer(pair<string, i64>("a", 1), 3);
    let _ = pair<string, i64>("a", 1);
    let _ = cmp_call(1 < 2, 3 > 2);
    let _ = bitwise(1 | 2, 3 | 4, 5);
}
"#;
        let tc = check(source);
        assert!(tc.errors.is_empty(), "{:?}", tc.errors);

        let closure_offset =
            source.find("apply(|a, b| a + b, 1)").unwrap() + "apply(|a, b| a + b, ".len();
        let sh = build_signature_help(source, &tc, closure_offset).expect("apply sig help");
        assert!(sh.signatures[0].label.starts_with("fn apply("));
        assert_eq!(sh.active_parameter, Some(1));

        let outer_offset = source
            .find("outer(pair<string, i64>(\"a\", 1), 3)")
            .unwrap()
            + "outer(pair<string, i64>(\"a\", 1), ".len();
        let sh = build_signature_help(source, &tc, outer_offset).expect("outer sig help");
        assert!(sh.signatures[0].label.starts_with("fn outer("));
        assert_eq!(sh.active_parameter, Some(1));

        let generic_callee_offset =
            source.rfind("pair<string, i64>(\"a\", 1)").unwrap() + "pair<string, i64>(".len();
        let sh =
            build_signature_help(source, &tc, generic_callee_offset).expect("generic callee help");
        assert!(sh.signatures[0].label.starts_with("fn pair("));
        assert_eq!(sh.active_parameter, Some(0));

        let cmp_offset = source.find("cmp_call(1 < 2, 3 > 2)").unwrap() + "cmp_call(1 < 2, ".len();
        let sh = build_signature_help(source, &tc, cmp_offset).expect("cmp_call sig help");
        assert_eq!(sh.active_parameter, Some(1));

        let bit_offset =
            source.find("bitwise(1 | 2, 3 | 4, 5)").unwrap() + "bitwise(1 | 2, 3 | 4, ".len();
        let sh = build_signature_help(source, &tc, bit_offset).expect("bitwise sig help");
        assert_eq!(sh.active_parameter, Some(2));
    }

    #[test]
    fn sig_help_skips_leading_comment_before_named_argument_label() {
        let source = r#"outer(/*,*/ second: 1, first: "a")"#;
        let tc = make_tc_with_fn(
            "outer",
            vec!["first", "second"],
            vec![Ty::String, Ty::I64],
            Ty::Unit,
        );
        let offset = source.find("second: ").unwrap() + "second: ".len();
        let sh = build_signature_help(source, &tc, offset).expect("sig help with leading comment");
        assert_eq!(sh.active_parameter, Some(1));
    }

    #[test]
    fn sig_help_handles_generic_fstring_contextual_bitwise_and_unfinished_comparison() {
        // 1. Generic call inside an unfinished f-string interpolation.
        let fstring_src = r#"outer(f"{pair<string, i64>(x, "#;
        let pair_tc = make_tc_with_fn(
            "pair",
            vec!["left", "right"],
            vec![Ty::String, Ty::I64],
            Ty::I64,
        );
        let sh = build_signature_help(fstring_src, &pair_tc, fstring_src.len())
            .expect("generic call inside unfinished f-string interpolation");
        assert!(sh.signatures[0].label.starts_with("fn pair("));
        assert_eq!(sh.active_parameter, Some(1));

        // 2. Contextual keyword identifier (`state`) before bitwise OR `|` is not a closure.
        let bitwise_src = "bitwise(state | 2, ";
        let bit_tc = make_tc_with_fn(
            "bitwise",
            vec!["mask", "next"],
            vec![Ty::I64, Ty::I64],
            Ty::I64,
        );
        let sh = build_signature_help(bitwise_src, &bit_tc, bitwise_src.len())
            .expect("contextual keyword before bitwise OR");
        assert!(sh.signatures[0].label.starts_with("fn bitwise("));
        assert_eq!(sh.active_parameter, Some(1));

        // 3. Unfinished comparison `a < b, c > ` at the cursor must not commit as `<b, c>`.
        let cmp_src = "cmp_call(a < b, c > ";
        let cmp_tc = make_tc_with_fn(
            "cmp_call",
            vec!["first", "second"],
            vec![Ty::Bool, Ty::Bool],
            Ty::Bool,
        );
        let sh = build_signature_help(cmp_src, &cmp_tc, cmp_src.len())
            .expect("unfinished comparison in second argument");
        assert!(sh.signatures[0].label.starts_with("fn cmp_call("));
        assert_eq!(sh.active_parameter, Some(1));
    }
}
