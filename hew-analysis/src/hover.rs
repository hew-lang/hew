//! Hover analysis: produce rich hover information for identifiers and expressions.

use hew_parser::ast::{CallableParameter, Item, ParameterOwnership, Pattern, Span, Stmt};
use hew_parser::ParseResult;
use hew_types::check::scope::Resolution;
use hew_types::check::{FnSig, SpanKey};
use hew_types::{ResolvedTy, Ty, TypeCheckOutput};

use crate::ast_visit::{AstVisitor, VisitContext};
use crate::describe::{code, signature_text, ReadFile, Viewed};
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
    hover_in_project(source, parse_result, type_output, offset, None)
}

/// As [`hover`], with documentation from the files that `read` gives the text
/// of.
#[must_use]
pub fn hover_in_project(
    source: &str,
    parse_result: &hew_parser::ParseResult,
    type_output: Option<&TypeCheckOutput>,
    offset: usize,
    read: Option<ReadFile>,
) -> Option<HoverResult> {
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

    let word = crate::util::simple_word_at_offset(source, offset);
    if let Some((word, span)) = &word {
        let viewed = Viewed {
            source,
            parsed: parse_result,
            output: type_output,
            read,
        };
        let named = blocking_on_hover(source, parse_result, type_output, word, *span, offset)
            .or_else(|| regex_object_hover(type_output, word, *span))
            .or_else(|| hover_machine_binding(parse_result, word, *span, offset))
            .or_else(|| hover_actor_call(source, type_output, word, *span))
            .or_else(|| {
                let resolution = viewed.denoted(word, *span)?;
                Some(HoverResult {
                    contents: viewed.describe(word, *span, resolution)?,
                    span: Some(*span),
                })
            })
            .or_else(|| {
                Some(HoverResult {
                    contents: viewed.label(word, *span)?,
                    span: Some(*span),
                })
            })
            .or_else(|| hover_unresolved_binding(parse_result, type_output, word, *span))
            .or_else(|| hover_unresolved_member(source, type_output, word, *span, offset));
        if named.is_some() {
            return named;
        }
    }

    hover_expression(source, type_output, offset).or_else(|| {
        let (word, span) = word?;
        let sig = crate::identity::lexical_signature(type_output, None, &word, offset)?;
        Some(HoverResult {
            contents: signature_text(type_output, None, &word, sig, false),
            span: Some(span),
        })
    })
}

/// The narrowest expression at the cursor, with its type.
fn hover_expression(source: &str, output: &TypeCheckOutput, offset: usize) -> Option<HoverResult> {
    // The source passed to hover is the root editor buffer. An imported
    // module may have the same offsets with an unrelated type.
    let (key, ty) = output
        .expr_types
        .iter()
        .filter(|(key, _)| key.module_idx == 0 && key.start <= offset && offset <= key.end)
        .min_by_key(|(key, _)| (key.end - key.start, key.start))
        // The error on the expression says more than a type nobody knows.
        .filter(|(_, ty)| !matches!(ty, Ty::Error))?;
    let snippet = source.get(key.start..key.end)?.trim_end();
    let mut lines = snippet.lines();
    let first = lines.next()?;
    let shown = if lines.next().is_some() {
        // Only the start of an expression over several lines stands for the
        // whole of it: a type and its source on every line within say nothing
        // about the word there.
        if offset > key.start + first.len() {
            return None;
        }
        format!("{} …", first.trim_end_matches([' ', '{', '(', '[']))
    } else {
        first.to_string()
    };
    Some(HoverResult {
        contents: render_checked_expr_hover(output, key, &shown, ty),
        span: Some(OffsetSpan {
            start: key.start,
            end: key.start + snippet.len(),
        }),
    })
}

/// A call to an actor, with the outcome the call yields rather than the type
/// the handler returns.
fn hover_actor_call(
    source: &str,
    output: &TypeCheckOutput,
    word: &str,
    span: OffsetSpan,
) -> Option<HoverResult> {
    if !source[span.end..].trim_start().starts_with('(') {
        return None;
    }
    let (handler, sig) = crate::signature_help::actor_call_signature(output, |call| {
        call.start <= span.start && span.end <= call.end
    })?;
    (output.defs.name(handler).as_str() == word).then(|| HoverResult {
        contents: signature_text(output, None, word, &sig, false),
        span: Some(span),
    })
}

/// The `let` name at `span` with the type of its value. The checker sees a
/// machine's rule bodies as copies, and publishes no names for the original.
fn hover_unresolved_binding(
    parsed: &ParseResult,
    output: &TypeCheckOutput,
    word: &str,
    span: OffsetSpan,
) -> Option<HoverResult> {
    struct Binding<'a> {
        span: OffsetSpan,
        value: Option<&'a Span>,
    }
    impl<'a> AstVisitor<'a> for Binding<'a> {
        fn visit_stmt(&mut self, stmt: &'a Stmt, _: &'a Span, _: VisitContext<'a>) {
            if let Stmt::Let {
                pattern: (Pattern::Identifier(_), name),
                value: Some((_, value)),
                ..
            } = stmt
            {
                if name.start == self.span.start {
                    self.value = Some(value);
                }
            }
        }
    }
    let mut binding = Binding { span, value: None };
    crate::ast_visit::walk_parse_result(None, parsed, &mut binding);
    let ty = output
        .expr_types
        .get(&SpanKey::in_module(binding.value?, 0))
        .filter(|ty| !matches!(ty, Ty::Error))?;
    Some(HoverResult {
        contents: code(&format!("{word}: {}", ty.user_facing())),
        span: Some(span),
    })
}

/// A member that the checker resolved to no declaration: a method of a library
/// type, or a name in a statement that doesn't check.
fn hover_unresolved_member(
    source: &str,
    output: &TypeCheckOutput,
    word: &str,
    span: OffsetSpan,
    offset: usize,
) -> Option<HoverResult> {
    if source[..span.start].trim_end().ends_with("fn") {
        return None;
    }
    let called = source[span.end..].trim_start().starts_with('(');
    let shown = |contents| {
        Some(HoverResult {
            contents,
            span: Some(span),
        })
    };
    let receiver = crate::definition::find_field_receiver_end(source, span.start);
    let Some(receiver) = receiver else {
        let sig = called
            .then(|| crate::identity::lexical_signature(output, None, word, offset))
            .flatten()?;
        return shown(signature_text(output, None, word, sig, false));
    };
    let ty = crate::method_lookup::find_receiver_type(output, receiver)?;
    if called {
        let sig = crate::method_lookup::collect_method_sigs_for_receiver(output, ty)
            .into_iter()
            .find_map(|(name, sig)| (name == word).then_some(sig))?;
        return shown(signature_text(output, None, word, &sig, true));
    }
    let definition = output
        .type_defs
        .get(&ty.head()?.declaration(&output.defs)?)?;
    let field = definition.fields.get(word)?;
    shown(code(&format!("(field) {word}: {};", field.user_facing())))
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

/// A machine body binds `state` and `event` (HEW-SPEC-2026 §3.11.3). Show them
/// with the types the rule refines them to.
fn hover_machine_binding(
    parsed: &ParseResult,
    word: &str,
    span: OffsetSpan,
    offset: usize,
) -> Option<HoverResult> {
    let scope = parsed
        .program
        .items
        .iter()
        .find_map(|(item, _)| match item {
            Item::Machine(machine) => crate::machine_scope::scope_at(machine, offset),
            _ => None,
        })?;
    let binding = scope.bindings.iter().find(|binding| binding.name == word)?;
    Some(HoverResult {
        contents: code(&format!("{word}: {}", binding.ty)),
        span: Some(span),
    })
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

pub(crate) fn format_fn_hover_params(sig: &FnSig) -> Vec<String> {
    sig.params
        .iter()
        .enumerate()
        .map(|(index, ty)| match sig.param_names.get(index) {
            Some(name) if !name.is_empty() => format_named_parameter(name, ty),
            _ => format!("{}{}", parameter_prefix(ty.ownership), ty.ty.user_facing()),
        })
        .collect()
}

#[cfg(test)]
mod tests {
    use super::*;
    use hew_types::module_registry::ModuleRegistry;
    use rustc_hash::{FxHashMap as HashMap, FxHashSet as HashSet};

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
            ("room())", "fn room(self) -> i64", "Room left."),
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

    /// The hover text for the `nth` place where `source` has `needle`.
    fn text_at(source: &str, needle: &str, nth: usize) -> String {
        let parsed = hew_parser::parse(source);
        let output = type_check(&parsed);
        let (offset, _) = source
            .match_indices(needle)
            .nth(nth)
            .expect("the source has the needle");
        hover(source, &parsed, Some(&output), offset).map_or_else(String::new, |found| {
            found.contents.replace("```hew\n", "").replace("\n```", "")
        })
    }

    #[test]
    fn a_pattern_shows_what_each_name_denotes() {
        let source = "enum Shape { Dot; Line(i64); Box { width: i64; height: i64; } }\n\
            fn area(shape: Shape, limit: Result<i64, string>) -> i64 {\n\
                let most = match limit {\n\
                    .Ok(n) => n,\n\
                    .Err(problem) => { println(problem); 0 }\n\
                };\n\
                match shape {\n\
                    .Dot => most,\n\
                    .Line(length) => length,\n\
                    .Box { width, height: tall } => width * tall,\n\
                }\n\
            }\n\
            fn main() { println(area(.Line(2), .Ok(3))); }\n";
        for (needle, nth, expected) in [
            ("Ok", 0, "Result.Ok(T)"),
            ("Ok", 1, "Result.Ok(T)"),
            ("Err", 0, "Result.Err(E)"),
            ("problem", 0, "problem: string"),
            ("Dot", 0, "Shape.Dot"),
            ("Dot", 1, "Shape.Dot"),
            ("Line", 1, "Shape.Line(i64)"),
            ("Line", 2, "Shape.Line(i64)"),
            ("length", 0, "length: i64"),
            ("Box", 1, "Shape.Box { width: i64; height: i64; }"),
            ("width", 1, "width: i64"),
            ("tall", 0, "tall: i64"),
            // The word itself starts the expression, and stands for it.
            ("match shape", 0, "match shape \u{2026}: i64"),
        ] {
            assert_eq!(text_at(source, needle, nth), expected, "{needle} {nth}");
        }
    }

    #[test]
    fn a_declaration_reads_as_the_source_writes_it() {
        let source = "/// Has a size.\n\
            trait Sized { fn size(self) -> i64; fn grow(var self, by: i64) { let _ = by; } }\n\
            type Jar<T: Ord> { zebra: i64; apple: T; middle: bool; }\n\
            impl<T: Ord> Jar<T> {\n\
                fn weigh(self) -> i64 { LIMIT }\n\
                fn empty(consume self) -> T { self.apple }\n\
            }\n\
            /// The most a jar holds.\n\
            const LIMIT: i64 = 10;\n\
            enum Step { Zip; Alpha; Mid; }\n\
            fn first<A: Ord + Display>(value: A) -> A { value }\n\
            fn main() { println(first(LIMIT)); }\n";
        for (needle, nth, expected) in [
            (
                "Sized",
                0,
                "trait Sized {\n    fn size(self) -> i64;\n    fn grow(var self, by: i64);\n}\n\n---\n\nHas a size.",
            ),
            (
                "Jar",
                0,
                "type Jar<T: Ord> {\n    zebra: i64;\n    apple: T;\n    middle: bool;\n    fn empty(consume self) -> T\n    fn weigh(self) -> i64\n}",
            ),
            ("LIMIT", 1, "const LIMIT: i64 = 10\n\n---\n\nThe most a jar holds."),
            ("LIMIT", 2, "const LIMIT: i64 = 10\n\n---\n\nThe most a jar holds."),
            ("Step", 0, "enum Step {\n    Zip;\n    Alpha;\n    Mid;\n}"),
            ("first", 0, "fn first<A: Ord + Display>(value: A) -> A"),
            ("first", 1, "fn first<A: Ord + Display>(value: A) -> A"),
            ("A: Ord", 0, "(type parameter) A: Ord + Display"),
            ("Display", 0, "trait Display"),
        ] {
            let text = text_at(source, needle, nth);
            assert!(text.starts_with(expected), "{needle} {nth}: {text}");
        }
    }

    #[test]
    fn a_declaration_shows_its_own_documentation() {
        let source = "/// How to pay.\n\
            enum Pay {\n\
                /// By card.\n\
                #[deprecated]\n\
                Card(string);\n\
                Cash;\n\
            }\n\
            /// Up or down.\n\
            ///\n\
            /// Never both.\n\
            enum Way { Up; Down; }\n\
            /// Primes.\n\
            const PRIMES: [i64; 2] = [\n2, 3];\n\
            const SPLIT: string = \"a;b\"; // odd; but fine\n";
        for (needle, expected) in [
            ("Card", "Pay.Card(string)\n\n---\n\nBy card."),
            ("Cash", "Pay.Cash"),
            ("Up;", "Way.Up"),
            ("PRIMES", "const PRIMES: [i64; 2]\n\n---\n\nPrimes."),
            ("SPLIT", "const SPLIT: string = \"a;b\""),
        ] {
            assert_eq!(text_at(source, needle, 0), expected);
        }
    }

    #[test]
    fn a_label_shows_the_field_or_parameter_it_names() {
        let source = "enum Msg { Pair { left: i64; right: string; } Quit; }
fn scale(count: i64, by: f64) -> f64 { by }
fn main() {
    let pair = Msg.Pair { left: (1), right: \"b\" };
    match pair { .Pair { left, right: r } => println(f\"{left} {r}\"), .Quit => {} }
    println(scale(by: 0.5, count: [1, 2].len()));
}
";
        for (at, shown) in [
            ("left: i64", "(field) left: i64"),
            ("right: \"b\"", "(field) right: string"),
            ("right: r", "(field) right: string"),
            ("by: 0.5", "(parameter) by: f64"),
            ("count: [", "(parameter) count: i64"),
        ] {
            assert_eq!(text_at(source, at, 0), shown, "{at}");
        }
    }

    #[test]
    fn a_name_without_a_known_type_shows_nothing() {
        let source = "fn main() { let total = missing(2); println(total); }\n";
        assert_eq!(text_at(source, "missing", 0), "");
        assert_eq!(text_at(source, "total", 1), "");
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
        assert_eq!(result.span.map(|span| span.end - span.start), Some(3));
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
        let mut expr_types = HashMap::default();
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
            resolved_expr_types: hew_types::LayeredMap::new(),
            resolved_binding_types: hew_types::LayeredMap::new(),
            is_type_patterns: HashMap::default(),
            assign_target_kinds: HashMap::default(),
            assign_target_shapes: HashMap::default(),
            errors: vec![],
            warnings: vec![],
            type_defs: hew_types::LayeredMap::new(),
            fn_sigs: hew_types::LayeredMap::new(),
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
            expr_types: HashMap::from_iter([(root_key, Ty::I64), (imported_key, Ty::Bool)]),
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
        let mut expr_types = HashMap::default();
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
            resolved_expr_types: hew_types::LayeredMap::new(),
            resolved_binding_types: hew_types::LayeredMap::new(),
            is_type_patterns: HashMap::default(),
            assign_target_kinds: HashMap::default(),
            assign_target_shapes: HashMap::default(),
            errors: vec![],
            warnings: vec![],
            type_defs: hew_types::LayeredMap::new(),
            fn_sigs: hew_types::LayeredMap::new(),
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
        let mut expr_types = HashMap::default();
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
            resolved_expr_types: hew_types::LayeredMap::new(),
            resolved_binding_types: hew_types::LayeredMap::new(),
            is_type_patterns: HashMap::default(),
            assign_target_kinds: HashMap::default(),
            assign_target_shapes: HashMap::default(),
            errors: vec![],
            warnings: vec![],
            type_defs: hew_types::LayeredMap::new(),
            fn_sigs: hew_types::LayeredMap::new(),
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
            hr.contents.contains("machine Counter")
                && hr.contents.contains("state Idle;")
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

        for (comment_needle, field_needle, name, expected_ty, doc) in [
            ("x: horizontal", "x: i32;", "x", "i32", ""),
            (
                "y: vertical",
                "y: i64;",
                "y",
                "i64",
                "\n\n---\n\ny: vertical coordinate (y)",
            ),
            ("z: nested", "z: f64;", "z", "f64", ""),
            ("/* w */", "w /* w */", "w", "bool", ""),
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
                format!("```hew\n(field) {name}: {expected_ty};\n```{doc}")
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
