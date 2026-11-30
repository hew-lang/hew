//! Signature help analysis: determine the active function call and parameter at a cursor position.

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
fn argument_label(text: &str) -> Option<&str> {
    let text = text.trim_start();
    let end = text
        .find(|c: char| !(c.is_alphanumeric() || c == '_'))
        .unwrap_or(text.len());
    let rest = text[end..].trim_start();
    (end > 0 && rest.starts_with(':') && !rest.starts_with("::")).then(|| &text[..end])
}

/// `name: ` completions for the parameters the call under the cursor has not
/// yet supplied, offered where an argument starts.
#[must_use]
pub fn named_argument_completions(
    source: &str,
    tc: &TypeCheckOutput,
    offset: usize,
) -> Vec<crate::CompletionItem> {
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

/// Build signature help at the given byte offset within `source`.
///
/// Returns a `SignatureHelpResult` with parameter label offsets, or `None` if the
/// cursor is not inside a recognised function call.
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
    let context = find_call_context(source, offset)?;
    // Checked actor dispatch identifies the handler through mailbox and policy
    // views. The checked call result is the value the caller receives.
    let actor_call = tc
        .actor_method_dispatch
        .iter()
        .filter(|(span, _)| {
            span.module_idx == 0 && span.start == context.callee_start && span.end >= offset
        })
        .min_by_key(|(span, _)| span.end);
    let sig = if let Some((span, dispatch)) = actor_call {
        use hew_types::check::ActorMethodKind;
        let method = match dispatch {
            ActorMethodKind::Ask { method, .. }
            | ActorMethodKind::Message { method, .. }
            | ActorMethodKind::StreamProducer(method, _) => method,
        };
        let mut sig = tc.fn_sigs.get(method)?.clone();
        sig.return_type = tc.expr_types.get(span)?.clone();
        sig
    } else {
        find_call_sig(&context, tc)?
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

fn find_call_sig(context: &CallContext, tc: &TypeCheckOutput) -> Option<FnSig> {
    let (start, end) = (context.callee_start, context.callee_end);
    let resolved = crate::identity::resolved_callee(tc, start, end);
    resolved
        .and_then(|resolution| crate::identity::declaration_signature(tc, resolution))
        .cloned()
        .or_else(|| find_receiver_method_sig(context, tc))
        .or_else(|| {
            crate::identity::lexical_signature(tc, resolved, &context.callee, start).cloned()
        })
}

/// Find the call the cursor is inside and its arguments up to the cursor.
fn find_call_context(source: &str, offset: usize) -> Option<CallContext> {
    let bytes = &source.as_bytes()[..offset];
    let mut depth: i32 = 0;
    let mut commas = Vec::new();
    let mut i = bytes.len();

    while i > 0 {
        i -= 1;
        match bytes[i] {
            b')' | b']' | b'}' => depth += 1,
            b'(' => {
                if depth == 0 {
                    let (callee, receiver_end, callee_start, callee_end) =
                        extract_fn_name_before(source, i)?;
                    let bounds: Vec<usize> = std::iter::once(i)
                        .chain(commas.into_iter().rev())
                        .chain(std::iter::once(offset))
                        .collect();
                    let args = bounds
                        .windows(2)
                        .map(|pair| source[pair[0] + 1..pair[1]].to_string())
                        .collect();
                    return Some(CallContext {
                        callee,
                        callee_start,
                        callee_end,
                        receiver_end,
                        args,
                    });
                }
                depth -= 1;
            }
            b'[' | b'{' => {
                if depth == 0 {
                    return None;
                }
                depth -= 1;
            }
            b',' if depth == 0 => commas.push(i),
            _ => {}
        }
    }
    None
}

/// Extract the function/method name immediately before the `(` at `paren_pos`.
fn extract_fn_name_before(
    source: &str,
    paren_pos: usize,
) -> Option<(String, Option<usize>, usize, usize)> {
    let before = source[..paren_pos].trim_end();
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
    let receiver_end = callee.rfind('.').map(|dot_pos| start + dot_pos);

    Some((callee, receiver_end, start, end))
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
    use std::collections::{HashMap, HashSet};

    fn make_tc_with_fn_sigs(fn_sigs: HashMap<String, FnSig>) -> TypeCheckOutput {
        let fn_sig_parts = hew_types::check::FnSigFixture::new(fn_sigs).into_parts();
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
            method_call_consumes_receiver: HashSet::new(),
            method_call_preserves_receiver_identity: HashSet::new(),
            opaque_resource_candidates: hew_types::check::OpaqueResourceCandidateGraph::default(),
            cycle_capable_actors: HashSet::new(),
            user_modules: HashSet::new(),
            call_type_args: HashMap::new(),
            record_init_type_args: HashMap::new(),
            intrinsic_declarations: HashMap::new(),
            stack_hints: Vec::new(),
            actor_handler_state_guards: HashMap::new(),
            actor_max_heap: HashMap::new(),
            supervisor_child_slots: HashMap::new(),
            pool_accessor_sites: HashMap::new(),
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
        let mut fn_sigs = HashMap::new();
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
        tc.type_defs = type_defs;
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
            assert_eq!(parameter_labels(&help), ["within: duration", "code: i32"]);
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

        let mut fn_sigs = HashMap::new();
        fn_sigs.insert(
            "foo".to_string(),
            FnSig {
                param_names: vec!["count".to_string()],
                params: vec![hew_parser::ast::CallableParameter::borrowed(Ty::I32)],
                return_type: Ty::Unit,
                ..FnSig::default()
            },
        );

        let mut type_defs = HashMap::new();
        type_defs.insert(
            hew_types::NominalId::for_test("Widget"),
            TypeDef {
                kind: TypeDefKind::Struct,
                name: "Widget".to_string(),
                type_params: vec![],
                bounds: hew_types::check::ParamBounds::default(),
                fields: HashMap::new(),
                field_order: vec![],
                variants: HashMap::new(),
                implicit_variant_fields: HashMap::default(),
                methods: HashMap::new(),
                doc_comment: None,
                is_indirect: false,
            },
        );

        let mut expr_types = HashMap::new();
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
        let mut fn_sigs = HashMap::new();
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
}
