//! Completions analysis: build completion suggestions at a given cursor offset.

use rustc_hash::FxHashSet as HashSet;
use std::collections::BTreeSet;

use hew_parser::ast::{
    Block, ConditionItem, Expr, Item, Pattern, Span, Spanned, Stmt, StringPart, TraitItem,
};
use hew_types::check::{FnSig, TypeDefKind};
use hew_types::{method_resolution, TypeCheckOutput, VariantDef};

use crate::expected::{expected_variants, expects_type, starts_a_value, variants_of};
use crate::hover::format_fn_signature_inline;
use crate::method_lookup::{
    collect_method_sigs_for_receiver, find_receiver, lookup_type_def_for_receiver,
};
use crate::visible_from_root;
use crate::{CompletionItem, CompletionKind};

/// Build completion items at the given byte offset.
#[must_use]
pub fn complete(
    source: &str,
    parse_result: &hew_parser::ParseResult,
    type_output: Option<&TypeCheckOutput>,
    offset: usize,
) -> Vec<CompletionItem> {
    // The editor filters by what is typed of the word, so the answer depends
    // only on where the word starts.
    let offset = word_start(source, crate::util::clamp_char_boundary(source, offset));
    if !reads_code_at(source, offset) {
        return Vec::new();
    }
    if let Some(items) = try_dot_completions(source, parse_result, type_output, offset) {
        return items;
    }

    let spawning = source[..offset].trim_end().ends_with("spawn");
    if spawning {
        if let Some(items) = try_spawn_completions(parse_result, type_output) {
            return items;
        }
    }

    if let Some(items) = try_struct_init_completions(source, parse_result, type_output, offset) {
        return items;
    }

    if let Some(items) = try_enum_variant_completions(source, type_output, offset) {
        return items;
    }

    if let Some(items) = try_is_type_pattern_completions(source, type_output, offset) {
        return items;
    }

    if let Some(tc) = type_output.filter(|_| expects_type(source, offset)) {
        return type_completions(tc, parse_result);
    }

    names_and_keywords(source, parse_result, type_output, offset, spawning)
}

/// Whether a word written at `offset` would be code, and not part of a comment
/// or the text of a string. What a string without its closing quote holds
/// counts as code: an interpolation may be being typed in it.
fn reads_code_at(source: &str, offset: usize) -> bool {
    let written = format!("{} x{}", &source[..offset], &source[offset..]);
    hew_lexer::lex_with_interpolations(&written)
        .iter()
        .any(|(token, span)| {
            span.start == offset + 1
                || (matches!(token, hew_lexer::Token::Error(_))
                    && (span.start..span.end).contains(&offset))
        })
}

/// Where another import goes, and the text around it: after the last import, or
/// above the first item, below the comment that heads the file.
#[must_use]
pub fn import_insertion(
    source: &str,
    parsed: &hew_parser::ParseResult,
) -> (usize, &'static str, &'static str) {
    let last_import = parsed
        .program
        .items
        .iter()
        .filter(|(item, _)| matches!(item, Item::Import(_)))
        .map(|(_, span)| span.end)
        .max();
    if let Some(end) = last_import {
        return (end, "\n", "");
    }
    let mut start = 0;
    let mut heading = 0;
    for line in source.split_inclusive('\n') {
        start += line.len();
        let text = line.trim();
        if text.is_empty() || text.starts_with("//!") {
            heading = start;
        } else if !text.starts_with("//") || text.starts_with("///") {
            break;
        }
    }
    (heading, "", "\n\n")
}

/// Whether the word at `offset` can be the name of a module: it starts a type,
/// an expression or a statement.
#[must_use]
pub fn can_name_a_module(source: &str, offset: usize) -> bool {
    let start = word_start(source, crate::util::clamp_char_boundary(source, offset));
    !source[..start].trim_end().ends_with('.')
}

/// Everything that can start an expression or a statement at `offset`.
fn names_and_keywords(
    source: &str,
    parse_result: &hew_parser::ParseResult,
    type_output: Option<&TypeCheckOutput>,
    offset: usize,
    spawning: bool,
) -> Vec<CompletionItem> {
    let mut items = Vec::new();
    if let Some(tc) = type_output {
        items.extend(crate::signature_help::named_argument_completions(
            source, tc, offset,
        ));
        items.extend(imported_modules(tc));
    }

    add_source_items(&mut items, parse_result, spawning);

    if let Some(tc) = type_output {
        for id in tc.type_defs.keys() {
            if !visible_from_root(tc, id.declaration())
                || (spawning && crate::is_service_interface(tc, *id))
            {
                continue;
            }
            let path = tc.defs.path(id.declaration());
            for label in visible_type_labels(tc, path) {
                items.push(CompletionItem {
                    label,
                    kind: CompletionKind::Type,
                    detail: None,
                    documentation: None,
                    insert_text: None,
                    insert_text_is_snippet: false,
                    sort_text: None,
                });
            }
        }
        for (&id, sig) in &tc.fn_sigs {
            let leaf = tc.defs.name(id).as_str();
            if is_source_identifier(leaf)
                && tc.root_value_bindings.contains(leaf)
                && tc.defs.ident(id).ctx == hew_parser::ast::SyntaxContext::ROOT
                && tc.defs.module(id) == tc.defs.root_module()
                && matches!(
                    tc.defs.kind(id),
                    hew_types::DeclarationKind::Function
                        | hew_types::DeclarationKind::ExternFunction
                )
            {
                items.push(fn_sig_completion(leaf, sig));
            }
        }
        items.extend(imported_function_completions(tc));
        for (name, sig) in tc.sigs().builtin_entries() {
            if is_source_identifier(name.as_str())
                && !sig.is_builtin_variant
                && !sig.associated
                && hew_types::check::retired_builtin_call(name.as_str()).is_none()
            {
                items.push(fn_sig_completion(name.as_str(), sig));
            }
        }
    }

    for item in &mut items {
        // What the file or its imports name comes before the library, and
        // arguments, which name their own order, before both.
        if item.sort_text.is_none() {
            let rank = if named_here(parse_result, &item.label) {
                2
            } else {
                3
            };
            item.sort_text = Some(format!("{rank}_{}", item.label));
        }
    }
    items.extend(
        collect_locals_at(parse_result, offset)
            .into_iter()
            .map(|item| CompletionItem {
                sort_text: Some(format!("1_{}", item.label)),
                ..item
            }),
    );
    items.extend(hew_lexer::current_keywords().map(|keyword| CompletionItem {
        sort_text: Some(format!("4_{keyword}")),
        ..plain_item(keyword.to_string(), CompletionKind::Keyword)
    }));
    items.extend(keyword_snippets());

    // Deduplicate by label, preferring items with detail and/or documentation
    // (richer completions). Sort so that items with detail come first so that
    // `retain`'s first-seen rule retains the richest entry; types and
    // signatures come from hash tables, so the label settles the rest.
    items.sort_by(|a, b| {
        let a_rich = a.detail.is_some() || a.documentation.is_some();
        let b_rich = b.detail.is_some() || b.documentation.is_some();
        b_rich.cmp(&a_rich).then_with(|| a.label.cmp(&b.label))
    });
    let mut seen = HashSet::default();
    items.retain(|item| seen.insert(item.label.clone()));

    items
}

/// Where the word that ends at `offset` starts.
fn word_start(source: &str, offset: usize) -> usize {
    trailing_identifier(&source[..offset])
        // These are whole, and say what follows them.
        .filter(|word| !matches!(*word, "is" | "spawn"))
        .map_or(offset, |word| offset - word.len())
}

pub(crate) fn plain_item(label: String, kind: CompletionKind) -> CompletionItem {
    CompletionItem {
        label,
        kind,
        detail: None,
        documentation: None,
        insert_text: None,
        insert_text_is_snippet: false,
        sort_text: None,
    }
}

/// Whether this file declares or imports `label`.
fn named_here(parsed: &hew_parser::ParseResult, label: &str) -> bool {
    let head = label.split('.').next().unwrap_or(label);
    imports_name(parsed, head)
        || parsed.program.items.iter().any(|(item, _)| {
            !matches!(item, Item::Import(_))
                && item_name_and_kind(item).is_some_and(|(name, _)| name == head)
        })
}

/// Whether one of this file's imports binds `name`.
#[must_use]
pub fn imports_name(parsed: &hew_parser::ParseResult, name: &str) -> bool {
    parsed.program.items.iter().any(|(item, _)| {
        let Item::Import(import) = item else {
            return false;
        };
        import
            .module_binding()
            .is_some_and(|binding| binding.name.as_str() == name)
            || import.spec.as_ref().is_some_and(|spec| {
                spec.items()
                    .any(|item| item.alias.unwrap_or(item.name).name.as_str() == name)
            })
    })
}

/// The modules the file's imports name.
fn imported_modules(tc: &TypeCheckOutput) -> Vec<CompletionItem> {
    let scope = viewed_import_scope(tc);
    let mut names: Vec<_> = tc
        .module_import_bindings
        .keys()
        .filter(|(module, file, binding)| {
            (module.as_deref(), *file) == scope && is_source_identifier(binding)
        })
        .map(|(_, _, binding)| binding.clone())
        .collect();
    names.sort();
    names
        .into_iter()
        .map(|name| plain_item(name, CompletionKind::Module))
        .collect()
}

/// What can start a type: the types in scope and the modules that hold more.
fn type_completions(tc: &TypeCheckOutput, parsed: &hew_parser::ParseResult) -> Vec<CompletionItem> {
    let mut items: Vec<_> = tc
        .type_defs
        .keys()
        .filter(|id| visible_from_root(tc, id.declaration()))
        .flat_map(|id| visible_type_labels(tc, tc.defs.path(id.declaration())))
        .map(|label| plain_item(label, CompletionKind::Type))
        .chain(imported_modules(tc))
        .chain(
            hew_types::ty::PRIMITIVE_ALIASES
                .iter()
                .map(|(name, _)| *name)
                .filter(|name| is_source_identifier(name))
                .chain(["Vec", "HashMap", "HashSet", "Option", "Result"])
                .map(|name| plain_item(name.to_string(), CompletionKind::Type)),
        )
        .collect();
    for item in &mut items {
        let rank = if named_here(parsed, &item.label) {
            1
        } else {
            2
        };
        item.sort_text = Some(format!("{rank}_{}", item.label));
    }
    items.sort_by(|a, b| a.sort_text.cmp(&b.sort_text));
    items.dedup_by(|a, b| a.label == b.label);
    items
}

/// Import bindings retain the original file index after editor spans are re-keyed.
fn viewed_import_scope(tc: &TypeCheckOutput) -> (Option<&str>, u32) {
    let file = tc.focused_file_index;
    (tc.file_span_indices.module_name(file), file)
}

/// Explicit imports publish lexical bindings to canonical signatures.
fn imported_function_completions(tc: &TypeCheckOutput) -> Vec<CompletionItem> {
    let scope = viewed_import_scope(tc);
    tc.import_fn_name_aliases
        .keys()
        .filter(|(module, file, binding)| {
            (module.as_deref(), *file) == scope && is_source_identifier(binding)
        })
        .filter_map(|(_, _, binding)| {
            tc.visible_callable_signature(binding)
                .map(|sig| fn_sig_completion(binding, sig))
        })
        .collect()
}

/// Render type identities through the viewed file's import bindings.
fn visible_type_labels(tc: &TypeCheckOutput, path: &str) -> Vec<String> {
    if is_source_identifier(path) {
        return vec![path.to_string()];
    }
    let scope = viewed_import_scope(tc);
    let mut labels = Vec::new();
    for ((module, file, binding), owner) in &tc.import_type_name_aliases {
        if (module.as_deref(), *file) == scope && owner == path && is_source_identifier(binding) {
            labels.push(binding.clone());
        }
    }
    if let Some((owner, name)) = path.rsplit_once('.') {
        if is_source_identifier(name) {
            for ((module, file, binding), imported) in &tc.module_import_bindings {
                if (module.as_deref(), *file) == scope
                    && imported == owner
                    && is_source_identifier(binding)
                {
                    labels.push(format!("{binding}.{name}"));
                }
            }
            // The compiler publishes these known declarations in the prelude.
            if hew_types::actor_delivery::DECLARATIONS
                .iter()
                .any(|known| known.path() == path && owner == "std.builtins")
            {
                labels.push(name.to_string());
            }
        }
    }
    labels
}

fn try_is_type_pattern_completions(
    source: &str,
    type_output: Option<&TypeCheckOutput>,
    offset: usize,
) -> Option<Vec<CompletionItem>> {
    let offset = crate::util::clamp_char_boundary(source, offset);
    let before = &source[..offset];
    let trimmed = before.trim_end();
    if !trimmed.ends_with(" is") {
        return None;
    }
    let tc = type_output?;
    let mut items: Vec<_> = tc
        .type_defs
        .keys()
        .filter(|id| visible_from_root(tc, id.declaration()))
        .flat_map(|id| visible_type_labels(tc, tc.defs.path(id.declaration())))
        .map(|label| CompletionItem {
            label,
            kind: CompletionKind::Type,
            detail: None,
            documentation: None,
            insert_text: None,
            insert_text_is_snippet: false,
            sort_text: None,
        })
        .collect();
    // Builtin primitive type names: the `is` type-pattern resolver admits
    // them via `Ty::from_name`, so completion offers them even though the
    // checker later rejects primitives with `E_IS_VALUE_TYPE`.
    for (canonical, _aliases) in hew_types::ty::PRIMITIVE_ALIASES {
        if *canonical == "()" || *canonical == "!" {
            continue;
        }
        items.push(CompletionItem {
            label: (*canonical).to_string(),
            kind: CompletionKind::Type,
            detail: Some("builtin primitive type".to_string()),
            documentation: None,
            insert_text: None,
            insert_text_is_snippet: false,
            sort_text: None,
        });
    }
    items.sort_by(|a, b| a.label.cmp(&b.label));
    items.dedup_by(|a, b| a.label == b.label);
    (!items.is_empty()).then_some(items)
}

/// A `.retry()` or `.to(actor)` call the checker typed on a receiver.
#[derive(Clone, Copy)]
struct WrittenRecovery<'a> {
    readdresses: bool,
    result: &'a hew_types::Ty,
    destination: Option<&'a hew_types::Ty>,
}

/// The recovery call written directly on `receiver`, as the checker typed it.
fn written_recovery_call<'a>(
    tc: &'a TypeCheckOutput,
    receiver: &hew_types::check::SpanKey,
) -> Option<WrittenRecovery<'a>> {
    use hew_types::actor_delivery::ActorDeliveryCall;
    let (call, readdresses) = tc
        .actor_delivery_calls
        .iter()
        .filter(|(call, _)| {
            call.module_idx == receiver.module_idx
                && call.start == receiver.start
                && call.end > receiver.end
        })
        .filter_map(|(call, kind)| match kind {
            ActorDeliveryCall::Submit { .. } => Some((call, false)),
            ActorDeliveryCall::Readdress { .. } => Some((call, true)),
            ActorDeliveryCall::Resume { redirect, .. } => Some((call, *redirect)),
            _ => None,
        })
        .min_by_key(|(call, _)| call.end)?;
    // The destination is the widest expression between the receiver and the
    // call's end: the argument.
    let destination = readdresses
        .then(|| {
            tc.expr_types
                .iter()
                .filter(|(key, _)| {
                    key.module_idx == call.module_idx
                        && key.start > receiver.end
                        && key.end < call.end
                })
                .max_by_key(|(key, _)| key.end - key.start)
                .map(|(_, ty)| ty)
        })
        .flatten();
    Some(WrittenRecovery {
        readdresses,
        result: tc.expr_types.get(call)?,
        destination,
    })
}

/// The innermost literal or match containing the cursor. A recovered match
/// can have a gap where the user has typed just the dot of a new arm.
struct CursorContext<'a> {
    offset: usize,
    literal: Option<&'a Expr>,
    scrutinee: Option<&'a Span>,
}

impl<'a> CursorContext<'a> {
    fn at(parsed: &'a hew_parser::ParseResult, offset: usize) -> Self {
        let mut context = Self {
            offset,
            literal: None,
            scrutinee: None,
        };
        crate::ast_visit::walk_parse_result(None, parsed, &mut context);
        context
    }

    fn visit_match(&mut self, span: &Span, value: &'a Span, arms: &[hew_parser::ast::MatchArm]) {
        if span.contains(&self.offset) && value.end <= self.offset {
            self.scrutinee = (!arms
                .iter()
                .any(|arm| arm.pattern.1.start < self.offset && self.offset < arm.body.1.end))
            .then_some(value);
        }
    }
}

impl<'a> crate::ast_visit::AstVisitor<'a> for CursorContext<'a> {
    fn visit_expr(
        &mut self,
        expr: &'a Expr,
        span: &'a Span,
        _: crate::ast_visit::VisitContext<'a>,
    ) {
        match expr {
            Expr::StructInit { .. } if span.contains(&self.offset) => self.literal = Some(expr),
            Expr::Match { scrutinee, arms } => self.visit_match(span, &scrutinee.1, arms),
            _ => {}
        }
    }

    fn visit_stmt(
        &mut self,
        stmt: &'a Stmt,
        span: &'a Span,
        _: crate::ast_visit::VisitContext<'a>,
    ) {
        if let Stmt::Match { scrutinee, arms } = stmt {
            self.visit_match(span, &scrutinee.1, arms);
        }
    }
}

/// At an arm's leading dot the receiver is the matched expression.
fn match_arm_variants(
    source: &str,
    parsed: &hew_parser::ParseResult,
    tc: &TypeCheckOutput,
    dot: usize,
) -> Option<Vec<CompletionItem>> {
    if !source[..dot].trim_end().ends_with(['{', ',', '}']) {
        return None;
    }
    let span = CursorContext::at(parsed, dot).scrutinee?;
    let ty = tc
        .expr_types
        .get(&hew_types::check::SpanKey::in_module(span, 0))?;
    variants_of(tc, ty)
}

/// If the cursor is right after a `.`, find the receiver type and offer its methods/fields.
fn try_dot_completions(
    source: &str,
    parse_result: &hew_parser::ParseResult,
    type_output: Option<&TypeCheckOutput>,
    offset: usize,
) -> Option<Vec<CompletionItem>> {
    let bytes = source.as_bytes();
    let mut dot_pos = offset;
    while dot_pos > 0 && bytes[dot_pos - 1].is_ascii_whitespace() {
        dot_pos -= 1;
    }
    if dot_pos == 0 || bytes[dot_pos - 1] != b'.' {
        return None;
    }
    let receiver_end = dot_pos - 1;
    if source[..receiver_end].ends_with('.') {
        // `0..end` is a range.
        return None;
    }
    let tc = type_output?;
    if starts_a_value(source, receiver_end) {
        // Nothing else can follow this dot, even where no enum is known.
        return Some(
            match_arm_variants(source, parse_result, tc, receiver_end)
                .or_else(|| expected_variants(source, parse_result, tc, receiver_end))
                .unwrap_or_default(),
        );
    }
    let receiver =
        find_receiver(tc, receiver_end).filter(|(_, ty)| !matches!(ty, hew_types::Ty::Error));
    let Some((receiver, receiver_ty)) = receiver else {
        // No receiver TYPE: the token before the dot may name an imported
        // module rather than a value. Offer that module's members. Tried only
        // after the typed-receiver lookup, so a value always wins the dot.
        return module_member_completions(source, receiver_end, tc)
            .or_else(|| type_member_completions(source, receiver_end, tc));
    };

    Some(receiver_members(tc, receiver, receiver_ty))
}

/// The fields and methods of the value a dot follows.
fn receiver_members(
    tc: &TypeCheckOutput,
    receiver: &hew_types::check::SpanKey,
    receiver_ty: &hew_types::Ty,
) -> Vec<CompletionItem> {
    let mut items = Vec::new();
    let recovery = hew_types::actor_delivery::recovery_methods(receiver_ty);
    let written = written_recovery_call(tc, receiver);
    for method in &recovery {
        // A call already written here has the checker's answer for its own
        // destination.
        let checked = written.filter(|call| call.readdresses == method.parameter.is_some());
        let result = checked.map_or(&method.result, |call| call.result);
        let parameters = method
            .parameter
            .as_ref()
            .map(|(name, ty)| {
                let ty = checked.and_then(|call| call.destination).unwrap_or(ty);
                format!("{name}: {}", ty.user_facing())
            })
            .unwrap_or_default();
        let (insertion, snippet) = match &method.parameter {
            Some((name, _)) => (format!("{}(${{1:{name}}})", method.name), true),
            None => (format!("{}()", method.name), false),
        };
        items.push(CompletionItem {
            label: method.name.into(),
            kind: CompletionKind::Method,
            detail: Some(format!(
                "fn {}({parameters}) -> {}",
                method.name,
                result.user_facing()
            )),
            documentation: Some(method.documentation.into()),
            insert_text: Some(insertion),
            insert_text_is_snippet: snippet,
            sort_text: None,
        });
    }
    // Messages, requests and views are sealed: source reads none of their
    // fields. A SendFailure still exposes reason and message.
    if hew_types::actor_delivery::sealed_fields(receiver_ty).is_some() {
        return items;
    }
    if let Some(type_def) = lookup_type_def_for_receiver(tc, receiver_ty) {
        let nominal = receiver_ty
            .head()
            .and_then(|head| head.declaration(&tc.defs));
        // Fields read at the receiver's own type arguments.
        let arguments: rustc_hash::FxHashMap<hew_types::ParamHead, hew_types::Ty> =
            match receiver_ty {
                hew_types::Ty::Named { args, .. } => type_def
                    .type_params
                    .iter()
                    .copied()
                    .zip(args.iter().cloned())
                    .collect(),
                _ => rustc_hash::FxHashMap::default(),
            };
        for (field_name, field_ty) in &type_def.fields {
            let field_ty = field_ty.substitute_type_params_parallel(&arguments);
            if nominal.is_some_and(|id| {
                tc.defs
                    .inaccessible_record_field(id, field_name, tc.viewed_source())
                    .is_some()
            }) {
                continue;
            }
            items.push(CompletionItem {
                label: field_name.clone(),
                kind: CompletionKind::Field,
                detail: Some(field_ty.user_facing().to_string()),
                documentation: None,
                insert_text: None,
                insert_text_is_snippet: false,
                sort_text: None,
            });
        }
    }
    for (method_name, sig) in collect_method_sigs_for_receiver(tc, receiver_ty) {
        if !sig.associated {
            let mut item = fn_sig_completion(&method_name, &sig);
            item.kind = CompletionKind::Method;
            items.push(item);
        }
    }
    // Fields and methods come from hash tables; list them by label.
    items.sort_by(|a, b| a.label.cmp(&b.label));
    let mut seen = HashSet::default();
    items.retain(|item| seen.insert(item.label.clone()));
    items
}

/// Completions after `<module binding>.` — the members of the module that
/// binding names.
///
/// The checker keys `fn_sigs` and `type_defs` by the declaring module's
/// canonical path (`std.io.scanner.from_string`), while the editor buffer holds
/// the lexical import binding (`scanner.`). `module_import_bindings` is the
/// checker's record of which module each binding names, so the member set is
/// selected by declaration owner and offered under the leaf the user actually
/// types next — the same owner/binding relation `imported_actor_spawn_labels`
/// already applies to spawn candidates.
///
/// Without this, a module dot falls through to the global identifier list,
/// whose canonical keys (`std.io.scanner.from_string`) are not spellable after
/// `scanner.`.
fn module_member_completions(
    source: &str,
    receiver_end: usize,
    tc: &TypeCheckOutput,
) -> Option<Vec<CompletionItem>> {
    // `receiver_end` is the index OF the dot, so slice up to it exclusively.
    let before = source.get(..receiver_end)?.trim_end();
    let binding = trailing_identifier(before)?;
    if before[..before.len() - binding.len()]
        .trim_end()
        .ends_with('.')
    {
        return None;
    }
    let (module, file) = viewed_import_scope(tc);
    let owner =
        tc.module_import_bindings
            .get(&(module.map(str::to_owned), file, binding.to_string()))?;
    let prefix = format!("{owner}.");
    // A member is a DIRECT child of the owner: `std.io.scanner.from_string`
    // belongs to `scanner`, `std.io.scanner.inner.helper` does not.
    let direct_leaf = |key: &str| -> Option<String> {
        let leaf = key.strip_prefix(&prefix)?;
        (!leaf.is_empty() && !leaf.contains('.')).then(|| leaf.to_string())
    };

    let mut items = Vec::new();
    for (&id, sig) in &tc.fn_sigs {
        if let Some(leaf) = direct_leaf(tc.defs.path(id)).filter(|leaf| is_source_identifier(leaf))
        {
            if matches!(
                tc.defs.kind(id),
                hew_types::DeclarationKind::Function | hew_types::DeclarationKind::ExternFunction
            ) && visible_from_root(tc, id)
            {
                items.push(fn_sig_completion(&leaf, sig));
            }
        }
    }
    for id in tc.type_defs.keys() {
        let Some(leaf) =
            direct_leaf(tc.defs.path(id.declaration())).filter(|leaf| is_source_identifier(leaf))
        else {
            continue;
        };
        if !visible_from_root(tc, id.declaration()) {
            continue;
        }
        items.push(CompletionItem {
            label: leaf,
            kind: CompletionKind::Type,
            detail: None,
            documentation: None,
            insert_text: None,
            insert_text_is_snippet: false,
            sort_text: None,
        });
    }
    // Members come from hash tables; list them by label.
    items.sort_by(|a, b| a.label.cmp(&b.label));
    let mut seen = HashSet::default();
    items.retain(|item| seen.insert(item.label.clone()));
    Some(items)
}

/// Skip a trailing type-argument list while finding the type head before `.`.
fn type_head_before_arguments(source: &str) -> Option<&str> {
    use hew_lexer::Token;

    let tokens: Vec<_> = hew_lexer::Lexer::new(source).collect();
    if !matches!(tokens.last()?.0, Token::Greater | Token::GreaterGreater) {
        return None;
    }
    let mut depth = 0usize;
    for (token, span) in tokens.into_iter().rev() {
        match token {
            Token::Greater => depth += 1,
            Token::GreaterGreater => depth += 2,
            Token::Less | Token::LessLess => {
                depth = depth.checked_sub(if matches!(token, Token::Less) { 1 } else { 2 })?;
                if depth == 0 {
                    return Some(source[..span.start].trim_end());
                }
            }
            _ => {}
        }
    }
    None
}

/// Complete associated functions after a type name, never instance methods.
fn type_member_completions(
    source: &str,
    receiver_end: usize,
    tc: &TypeCheckOutput,
) -> Option<Vec<CompletionItem>> {
    let (name, nominal, module_qualified) = type_head_at(source.get(..receiver_end)?, tc)?;
    let mut methods = Vec::new();
    if let Some(id) = nominal {
        if !visible_from_root(
            tc,
            tc.defs.owner(id.declaration()).unwrap_or(id.declaration()),
        ) {
            return None;
        }
        if let Some(definition) = tc.type_defs.get(&id) {
            methods.extend(
                definition
                    .methods
                    .iter()
                    .filter(|(_, sig)| {
                        sig.associated
                            && sig
                                .impl_method
                                .as_ref()
                                .is_none_or(|method| visible_from_root(tc, method.declaration))
                    })
                    .map(|(name, sig)| (name.clone(), sig.clone())),
            );
        }
        methods.extend(
            tc.dispatch
                .methods_of(hew_types::TypeHead::of_declaration(&tc.defs, id))
                .filter_map(|(name, _, declaration)| {
                    tc.sigs()
                        .of(declaration)
                        .filter(|sig| sig.associated && visible_from_root(tc, declaration))
                        .map(|sig| (name.to_string(), sig.clone()))
                }),
        );
    }
    if !module_qualified
        && nominal.is_none_or(|id| tc.defs.declared_builtin(id.declaration()).is_some())
    {
        let prefix = format!("{name}::");
        methods.extend(tc.sigs().builtin_entries().filter_map(|(key, sig)| {
            let member = key.as_str().strip_prefix(&prefix)?;
            (sig.associated && is_source_identifier(member))
                .then(|| (member.to_string(), sig.clone()))
        }));
    }
    let mut items = if nominal.is_none() && !module_qualified {
        try_enum_variant_completions(source, Some(tc), receiver_end + 1).unwrap_or_default()
    } else {
        Vec::new()
    };
    if nominal.is_some_and(|id| {
        tc.defs
            .member_of_kind(
                id.declaration(),
                hew_parser::ast::sym::EVENT,
                hew_types::DeclarationKind::MachineEventType,
            )
            .is_some()
    }) {
        items.push(CompletionItem {
            label: "Event".into(),
            kind: CompletionKind::Type,
            detail: None,
            documentation: None,
            insert_text: None,
            insert_text_is_snippet: false,
            sort_text: None,
        });
    }
    if let Some(variants) = nominal
        .and_then(|id| tc.type_defs.get(&id))
        .and_then(enum_variants)
    {
        items.extend(variants);
    }
    items.extend(
        methods
            .into_iter()
            .filter(|(name, _)| is_source_identifier(name))
            .map(|(name, sig)| fn_sig_completion(&name, &sig)),
    );
    items.sort_by(|a, b| a.label.cmp(&b.label));
    items.dedup_by(|a, b| a.label == b.label);
    (nominal.is_some() || !items.is_empty()).then_some(items)
}

/// Resolve a type head in the viewed file using the checker's lexical import bindings.
pub(crate) fn type_head_at<'a>(
    source: &'a str,
    tc: &TypeCheckOutput,
) -> Option<(&'a str, Option<hew_types::NominalId>, bool)> {
    let before = source.trim_end();
    if let Some(owner) = before
        .strip_suffix("Event")
        .and_then(|prefix| prefix.trim_end().strip_suffix('.'))
    {
        if let Some((_, Some(machine), _)) = direct_type_head_at(owner, tc) {
            if let Some(event) = tc.defs.member_of_kind(
                machine.declaration(),
                hew_parser::ast::sym::EVENT,
                hew_types::DeclarationKind::MachineEventType,
            ) {
                return Some((
                    "Event",
                    Some(hew_types::NominalId::of_declaration(event)),
                    true,
                ));
            }
        }
    }
    direct_type_head_at(before, tc)
}

fn direct_type_head_at<'a>(
    source: &'a str,
    tc: &TypeCheckOutput,
) -> Option<(&'a str, Option<hew_types::NominalId>, bool)> {
    let before = source.trim_end();
    let before = type_head_before_arguments(before).unwrap_or(before);
    let name = trailing_identifier(before)?;
    let prefix = before[..before.len() - name.len()].trim_end();
    let module_qualified = prefix.ends_with('.');
    let head = if let Some(module_prefix) = prefix.strip_suffix('.') {
        let binding = trailing_identifier(module_prefix.trim_end())?;
        tc.visible_type_head(&format!("{binding}.{name}"))
    } else {
        tc.visible_type_head(name)
    };
    let nominal = head.and_then(|head| head.declaration(&tc.defs));
    Some((name, nominal, module_qualified))
}

fn is_source_identifier(name: &str) -> bool {
    let mut tokens = hew_lexer::Lexer::new(name);
    let Some((token, span)) = tokens.next() else {
        return false;
    };
    span.start == 0
        && span.end == name.len()
        && tokens.next().is_none()
        && hew_parser::parser::Parser::is_ident_token(&token)
}

/// The identifier ending at the end of `text`, if any.
pub(crate) fn trailing_identifier(text: &str) -> Option<&str> {
    let bytes = text.as_bytes();
    let end = bytes.len();
    let mut start = end;
    while start > 0 {
        let ch = bytes[start - 1];
        if ch.is_ascii_alphanumeric() || ch == b'_' {
            start -= 1;
        } else {
            break;
        }
    }
    (start < end).then(|| &text[start..end])
}

/// The record type whose literal `offset` is in, with the literal's `{`.
pub(crate) fn record_literal(
    source: &str,
    tc: &TypeCheckOutput,
    offset: usize,
) -> Option<(
    usize,
    hew_types::check::TypeDef,
    Option<hew_types::NominalId>,
)> {
    let bytes = source.as_bytes();
    let mut pos = offset;
    let mut brace_depth = 0_i32;
    let brace_pos = loop {
        if pos == 0 {
            return None;
        }
        pos -= 1;
        match bytes[pos] {
            b'}' => brace_depth += 1,
            b'{' if brace_depth > 0 => brace_depth -= 1,
            b'{' => break pos,
            _ => {}
        }
    };

    let type_name = extract_type_name_before(source, brace_pos)?;
    let type_end = source.get(..brace_pos)?.trim_end().len();
    if opens_a_body(&source[..type_end - type_name.len()]) {
        return None;
    }

    let checked = crate::identity::resolution_at(tc, 0, type_end.saturating_sub(1))
        .filter(|(span, _)| span.start >= type_end.saturating_sub(type_name.len()));
    let (type_def, nominal) = match checked {
        Some((_, hew_types::check::scope::Resolution::Nominal(id))) => {
            (tc.type_defs.get(&id).cloned()?, Some(id))
        }
        Some(_) => return None,
        None => {
            let head = tc.visible_type_head(type_name)?;
            (
                method_resolution::lookup_type_def(&tc.defs, &tc.type_defs, head)?,
                head.declaration(&tc.defs),
            )
        }
    };
    (!type_def.fields.is_empty()).then_some((brace_pos, type_def, nominal))
}

fn try_struct_init_completions(
    source: &str,
    parsed: &hew_parser::ParseResult,
    type_output: Option<&TypeCheckOutput>,
    offset: usize,
) -> Option<Vec<CompletionItem>> {
    let tc = type_output?;
    let (brace_pos, type_def, nominal) = record_literal(source, tc, offset)?;

    // Use parsed labels, so nested literals, strings and comments cannot
    // supply a field of this record. Keep the label being edited available.
    let mut supplied = HashSet::default();
    if let Some(Expr::StructInit {
        fields,
        field_labels,
        ..
    }) = CursorContext::at(parsed, brace_pos).literal
    {
        for ((name, (_, value)), label) in fields.iter().zip(field_labels) {
            if label.span.start <= offset && offset <= label.span.end {
                continue;
            }
            if label.span.end < offset && offset <= value.end {
                return None;
            }
            supplied.insert(name.name.as_str());
        }
    }
    let mut items: Vec<_> = type_def
        .fields
        .iter()
        .filter(|(name, _)| !supplied.contains(name.as_str()))
        .filter(|(name, _)| {
            nominal.is_none_or(|id| {
                tc.defs
                    .inaccessible_record_field(id, name, tc.viewed_source())
                    .is_none()
            })
        })
        .map(|(field_name, field_ty)| CompletionItem {
            label: field_name.clone(),
            kind: CompletionKind::Field,
            detail: Some(field_ty.user_facing().to_string()),
            documentation: None,
            insert_text: Some(format!("{field_name}: ")),
            insert_text_is_snippet: false,
            sort_text: None,
        })
        .collect();
    items.sort_by(|a, b| a.label.cmp(&b.label));

    Some(items)
}

/// Whether the `{` after a type name written after `before` opens a declaration
/// or function body rather than a record literal.
fn opens_a_body(before: &str) -> bool {
    let before = before.trim_end();
    before.ends_with("->")
        || trailing_identifier(before).is_some_and(|word| {
            matches!(
                word,
                "type" | "enum" | "actor" | "machine" | "trait" | "impl" | "for" | "fails"
            )
        })
}

fn try_enum_variant_completions(
    source: &str,
    type_output: Option<&TypeCheckOutput>,
    offset: usize,
) -> Option<Vec<CompletionItem>> {
    let bytes = source.as_bytes();
    let mut dot_pos = offset;
    while dot_pos > 0 && bytes[dot_pos - 1].is_ascii_whitespace() {
        dot_pos -= 1;
    }
    if dot_pos == 0 || bytes[dot_pos - 1] != b'.' {
        return None;
    }

    let type_name = extract_type_name_before(source, dot_pos - 1)?;
    let tc = type_output?;
    let head = tc.visible_type_head(type_name)?;
    let type_def = method_resolution::lookup_type_def(&tc.defs, &tc.type_defs, head)?;
    enum_variants(&type_def)
}

pub(crate) fn enum_variants(type_def: &hew_types::check::TypeDef) -> Option<Vec<CompletionItem>> {
    if type_def.kind != TypeDefKind::Enum {
        return None;
    }

    let mut items: Vec<_> = type_def
        .variants
        .iter()
        .map(|(variant_name, variant_def)| CompletionItem {
            label: variant_name.clone(),
            kind: CompletionKind::Constant,
            detail: variant_completion_detail(variant_def),
            documentation: None,
            insert_text: None,
            insert_text_is_snippet: false,
            sort_text: None,
        })
        .collect();
    items.sort_by(|a, b| a.label.cmp(&b.label));

    Some(items)
}

fn extract_type_name_before(source: &str, mut name_end: usize) -> Option<&str> {
    let bytes = source.as_bytes();
    while name_end > 0 && bytes[name_end - 1].is_ascii_whitespace() {
        name_end -= 1;
    }
    if name_end == 0 {
        return None;
    }

    let mut name_start = name_end;
    while name_start > 0
        && (bytes[name_start - 1].is_ascii_alphanumeric() || bytes[name_start - 1] == b'_')
    {
        name_start -= 1;
    }
    if name_start == name_end {
        return None;
    }

    let type_name = std::str::from_utf8(&bytes[name_start..name_end]).ok()?;
    type_name
        .starts_with(|c: char| c.is_uppercase())
        .then_some(type_name)
}

fn variant_completion_detail(variant_def: &VariantDef) -> Option<String> {
    match variant_def {
        VariantDef::Unit => None,
        VariantDef::Tuple(types) => Some(format!(
            "({})",
            types
                .iter()
                .map(|ty| ty.user_facing().to_string())
                .collect::<Vec<_>>()
                .join(", ")
        )),
        VariantDef::Struct(fields) => Some(format!(
            "{{ {} }}",
            fields
                .iter()
                .map(|(name, ty)| format!("{name}: {}", ty.user_facing()))
                .collect::<Vec<_>>()
                .join(", ")
        )),
    }
}

/// If the cursor is right after `spawn `, offer only actor and supervisor names.
/// Returns `None` if no actors/supervisors are found, falling through to general completions.
///
/// File-local actors keep their bare labels. Imported module actors surface
/// under their *lexical* `module.Actor` label, while the checker retains their
/// full declaration owner separately. This matters for package modules: the
/// actor identity may be `hew.bank.Account`, but the source spelling accepted
/// by the parser and checker is `bank.Account` (or an explicit import alias).
/// Two same-named actors from different modules consequently remain distinct
/// and directly insertable instead of leaking a canonical-only identity into
/// the editor.
fn try_spawn_completions(
    parse_result: &hew_parser::ParseResult,
    type_output: Option<&TypeCheckOutput>,
) -> Option<Vec<CompletionItem>> {
    let mut items = Vec::new();
    for (item, _span) in &parse_result.program.items {
        match item {
            Item::Actor(a) if !a.is_interface => {
                items.push(CompletionItem {
                    label: a.name.to_string(),
                    kind: CompletionKind::Actor,
                    detail: Some("actor".to_string()),
                    documentation: None,
                    insert_text: None,
                    insert_text_is_snippet: false,
                    sort_text: None,
                });
            }
            Item::Supervisor(s) => {
                items.push(CompletionItem {
                    label: s.name.to_string(),
                    kind: CompletionKind::Actor,
                    detail: Some("supervisor".to_string()),
                    documentation: None,
                    insert_text: None,
                    insert_text_is_snippet: false,
                    sort_text: None,
                });
            }
            _ => {}
        }
    }

    // Imported module actors live in `type_defs` under canonical identities
    // (`hew.bank.Account`) that the AST does not carry. Convert each through
    // the checker's lexical binding table, the same authority that resolves
    // `spawn bank.Account`; never infer a qualifier by trimming a package path.
    if let Some(output) = type_output {
        for label in imported_actor_spawn_labels(output) {
            items.push(CompletionItem {
                label,
                kind: CompletionKind::Actor,
                detail: Some("actor".to_string()),
                documentation: None,
                insert_text: None,
                insert_text_is_snippet: false,
                sort_text: None,
            });
        }
    }

    if items.is_empty() {
        None
    } else {
        Some(items)
    }
}

/// Return source-spellable completion labels for imported actors in the viewed file.
///
/// `TypeCheckOutput::type_defs` stores the canonical declaration identity, but
/// source code must use the import binding selected in
/// `module_import_bindings`. Keeping that conversion here makes completion
/// behaviour follow the same exact owner/binding relation as type resolution:
/// same-leaf package modules and explicit aliases cannot collapse into one
/// candidate or produce an unspellable fully canonical label.
fn imported_actor_spawn_labels(output: &TypeCheckOutput) -> Vec<String> {
    let scope = viewed_import_scope(output);
    let mut labels = BTreeSet::new();
    for (id, definition) in &output.type_defs {
        if definition.kind != TypeDefKind::Actor || crate::is_service_interface(output, *id) {
            continue;
        }
        let identity = output.defs.path(id.declaration());
        let Some((owner, actor_name)) = identity.rsplit_once('.') else {
            continue;
        };
        for ((importer, file, binding), bound_owner) in &output.module_import_bindings {
            if (importer.as_deref(), *file) == scope && bound_owner == owner {
                labels.insert(format!("{binding}.{actor_name}"));
            }
        }
    }
    labels.into_iter().collect()
}

/// Collect local variable names from function/actor bodies that are in scope at `offset`.
fn collect_locals_at(parse_result: &hew_parser::ParseResult, offset: usize) -> Vec<CompletionItem> {
    let mut locals = Vec::new();

    for (item, span) in &parse_result.program.items {
        // Skip items that don't contain the cursor. Treat empty/unset spans
        // (the parser doesn't always record item spans) as containing everything.
        let span_covers = span_contains_offset(span, offset);
        if !span_covers {
            continue;
        }
        match item {
            Item::Function(f) => {
                for p in &f.params {
                    locals.push(local_completion(p.name.name.as_str()));
                }
                collect_locals_from_block(&f.body, offset, &mut locals);
            }
            Item::Actor(a) => {
                for field in &a.fields {
                    locals.push(local_completion(field.name.name.as_str()));
                }
                if let Some(init) = &a.init {
                    for p in &init.params {
                        locals.push(local_completion(p.name.name.as_str()));
                    }
                    collect_locals_from_block(&init.body, offset, &mut locals);
                }
                for recv in &a.receive_fns {
                    if span_contains_offset(&recv.span, offset) {
                        for p in &recv.params {
                            locals.push(local_completion(p.name.name.as_str()));
                        }
                        collect_locals_from_block(&recv.body, offset, &mut locals);
                    }
                }
                for method in &a.methods {
                    if span_contains_offset(&method.fn_span, offset) {
                        for p in &method.params {
                            locals.push(local_completion(p.name.name.as_str()));
                        }
                        collect_locals_from_block(&method.body, offset, &mut locals);
                    }
                }
            }
            Item::Impl(i) => {
                for method in &i.methods {
                    if span_contains_offset(&method.fn_span, offset) {
                        for p in &method.params {
                            locals.push(local_completion(p.name.name.as_str()));
                        }
                        collect_locals_from_block(&method.body, offset, &mut locals);
                    }
                }
            }
            Item::Trait(t) => {
                for trait_item in &t.items {
                    if let TraitItem::Method(method) = trait_item {
                        if span_contains_offset(&method.span, offset) {
                            for p in &method.params {
                                locals.push(local_completion(p.name.name.as_str()));
                            }
                            if let Some(body) = &method.body {
                                collect_locals_from_block(body, offset, &mut locals);
                            }
                        }
                    }
                }
            }
            Item::Const(c) => {
                collect_locals_from_spanned_expr(&c.value, offset, &mut locals);
            }
            Item::Supervisor(s) => {
                for child in &s.children {
                    for arg in child.expressions() {
                        collect_locals_from_spanned_expr(arg, offset, &mut locals);
                    }
                }
            }
            Item::Machine(m) => collect_machine_locals(m, offset, &mut locals),
            Item::Record(_)
            | Item::TypeDecl(_)
            | Item::Macro(_)
            | Item::MacroCall(_)
            | Item::Import(_)
            | Item::ExternBlock(_)
            | Item::TypeAlias(_) => {}
        }
    }

    locals
}

/// Locals visible inside a machine body: the implicit `state` and `event`
/// bindings, any event-head binding, and ordinary bindings from the body.
///
/// `self` belongs to actors and methods and is never bound here
/// (HEW-SPEC-2026 §3.11.3), so it is never offered.
fn collect_machine_locals(
    machine: &hew_parser::ast::MachineDecl,
    offset: usize,
    locals: &mut Vec<CompletionItem>,
) {
    if let Some(scope) = crate::machine_scope::scope_at(machine, offset) {
        for binding in &scope.bindings {
            locals.push(typed_local_completion(binding.name, &binding.ty));
        }
        for name in &scope.head_bindings {
            locals.push(local_completion(name));
        }
    }
    for transition in machine.authored_transitions() {
        if let Some(guard) = &transition.guard {
            collect_locals_from_spanned_expr(guard, offset, locals);
        }
        collect_locals_from_spanned_expr(&transition.body, offset, locals);
    }
    for (_, hook) in machine.state_hooks() {
        collect_locals_from_block(hook, offset, locals);
    }
}

pub(crate) fn span_contains_offset(span: &Span, offset: usize) -> bool {
    span.is_empty() || (span.start <= offset && offset <= span.end)
}

fn collect_locals_from_block(block: &Block, offset: usize, locals: &mut Vec<CompletionItem>) {
    for (stmt, span) in &block.stmts {
        if span.start > offset {
            break;
        }
        collect_locals_from_stmt(stmt, span, offset, locals);
    }
    // Also walk the trailing expression — an `if`/`match` in tail position is
    // value-bearing and may introduce local bindings visible at `offset`.
    if let Some(trailing) = &block.trailing_expr {
        collect_locals_from_spanned_expr(trailing, offset, locals);
    }
}

fn collect_locals_from_stmt(
    stmt: &Stmt,
    stmt_span: &Span,
    offset: usize,
    locals: &mut Vec<CompletionItem>,
) {
    let in_stmt_scope = span_contains_offset(stmt_span, offset);
    match stmt {
        Stmt::Let { pattern, value, .. } => {
            if let Some(value) = value
                .as_ref()
                .filter(|value| span_contains_offset(&value.1, offset))
            {
                collect_locals_from_spanned_expr(value, offset, locals);
            } else {
                collect_pattern_names(&pattern.0, locals);
            }
        }
        Stmt::Var { name, value, .. } => {
            if let Some(value) = value
                .as_ref()
                .filter(|value| span_contains_offset(&value.1, offset))
            {
                collect_locals_from_spanned_expr(value, offset, locals);
            } else {
                locals.push(local_completion(name.name.as_str()));
            }
        }
        Stmt::For { pattern, body, .. } if in_stmt_scope => {
            collect_pattern_names(&pattern.0, locals);
            collect_locals_from_block(body, offset, locals);
        }
        Stmt::Loop { body, .. } | Stmt::While { body, .. } if in_stmt_scope => {
            collect_locals_from_block(body, offset, locals);
        }
        Stmt::WhileLet {
            conditions, body, ..
        } if in_stmt_scope => {
            collect_condition_names(conditions, locals);
            collect_locals_from_block(body, offset, locals);
        }
        Stmt::If {
            then_block,
            else_block,
            ..
        } if in_stmt_scope => {
            collect_locals_from_block(then_block, offset, locals);
            if let Some(eb) = else_block {
                if let Some(if_stmt) = &eb.if_stmt {
                    collect_locals_from_stmt(&if_stmt.0, &if_stmt.1, offset, locals);
                }
                if let Some(block) = &eb.block {
                    collect_locals_from_block(block, offset, locals);
                }
            }
        }
        Stmt::IfLet {
            conditions,
            body,
            else_body,
        } if in_stmt_scope => {
            collect_condition_names(conditions, locals);
            collect_locals_from_block(body, offset, locals);
            if let Some(else_expr) = else_body {
                collect_locals_from_expr(&else_expr.0, offset, locals);
            }
        }
        Stmt::Match { arms, .. } if in_stmt_scope => {
            for arm in arms {
                for expr in arm.guard.iter().chain(std::iter::once(&arm.body)) {
                    if span_contains_offset(&expr.1, offset) {
                        collect_pattern_names(&arm.pattern.0, locals);
                        collect_locals_from_expr(&expr.0, offset, locals);
                    }
                }
            }
        }
        Stmt::Defer { body: expr, .. } => {
            collect_locals_from_expr(&expr.0, offset, locals);
        }
        Stmt::Assign { value, .. } => {
            collect_locals_from_expr(&value.0, offset, locals);
        }
        Stmt::Return(Some(val)) => {
            collect_locals_from_expr(&val.0, offset, locals);
        }
        Stmt::Expression(expr) => {
            collect_locals_from_spanned_expr(expr, offset, locals);
        }
        _ => {}
    }
}

fn collect_locals_from_expr(expr: &Expr, offset: usize, locals: &mut Vec<CompletionItem>) {
    hew_parser::stack::ensure_sufficient_stack(|| {
        collect_locals_from_expr_inner(expr, offset, locals);
    });
}

#[allow(
    clippy::too_many_lines,
    reason = "exhaustive AST match — splitting would obscure the traversal"
)]
fn collect_locals_from_expr_inner(expr: &Expr, offset: usize, locals: &mut Vec<CompletionItem>) {
    match expr {
        Expr::With { bindings, body, .. } => {
            for binding in bindings {
                if span_contains_offset(&binding.value.1, offset) {
                    collect_locals_from_expr(&binding.value.0, offset, locals);
                    return;
                }
            }
            collect_locals_from_block(body, offset, locals);
        }
        Expr::Block(block) | Expr::Scope { body: block } => {
            collect_locals_from_block(block, offset, locals);
        }
        Expr::UnsafeBlock(block) => {
            collect_locals_from_block(block, offset, locals);
        }
        Expr::ForkChild { expr, .. } => collect_locals_from_expr(&expr.0, offset, locals),
        Expr::If {
            then_block,
            else_block,
            ..
        } => {
            if span_contains_offset(&then_block.1, offset) {
                collect_locals_from_expr(&then_block.0, offset, locals);
            }
            if let Some(else_expr) = else_block {
                if span_contains_offset(&else_expr.1, offset) {
                    collect_locals_from_expr(&else_expr.0, offset, locals);
                }
            }
        }
        Expr::IfLet {
            body, else_body, ..
        } => {
            collect_locals_from_block(body, offset, locals);
            if let Some(else_expr) = else_body {
                collect_locals_from_expr(&else_expr.0, offset, locals);
            }
        }
        Expr::Match { arms, .. } => {
            for arm in arms {
                for expr in arm.guard.iter().chain(std::iter::once(&arm.body)) {
                    if span_contains_offset(&expr.1, offset) {
                        collect_pattern_names(&arm.pattern.0, locals);
                        collect_locals_from_expr(&expr.0, offset, locals);
                    }
                }
            }
        }
        Expr::PostfixTry(inner) | Expr::Cast { expr: inner, .. } => {
            collect_locals_from_expr(&inner.0, offset, locals);
        }
        Expr::Call { function, args, .. } => {
            collect_locals_from_spanned_expr(function, offset, locals);
            for arg in args {
                collect_locals_from_spanned_expr(arg.expr(), offset, locals);
            }
        }
        Expr::MethodCall { receiver, args, .. } => {
            collect_locals_from_spanned_expr(receiver, offset, locals);
            for arg in args {
                collect_locals_from_spanned_expr(arg.expr(), offset, locals);
            }
        }
        Expr::Binary { first, steps } => {
            for operand in Expr::binary_operands(first, steps) {
                collect_locals_from_spanned_expr(operand, offset, locals);
            }
        }
        Expr::Coalesce { left, right }
        | Expr::OptionalChain {
            receiver: left,
            body: right,
        } => {
            collect_locals_from_spanned_expr(left, offset, locals);
            collect_locals_from_spanned_expr(right, offset, locals);
        }
        Expr::Handle {
            operand,
            error,
            body,
        } => {
            collect_locals_from_spanned_expr(operand, offset, locals);
            if span_contains_offset(&body.1, offset) {
                if let Some(name) = error.0 {
                    locals.push(local_completion(name.name.as_str()));
                }
                collect_locals_from_spanned_expr(body, offset, locals);
            }
        }
        Expr::Unary { operand, .. } => {
            collect_locals_from_spanned_expr(operand, offset, locals);
        }
        Expr::Tuple(exprs) => {
            for expr in exprs {
                collect_locals_from_spanned_expr(expr, offset, locals);
            }
        }
        Expr::Array(elements) => {
            for element in elements {
                collect_locals_from_spanned_expr(element.expr(), offset, locals);
            }
        }
        Expr::ArrayRepeat { value, count } => {
            collect_locals_from_spanned_expr(value, offset, locals);
            collect_locals_from_spanned_expr(count, offset, locals);
        }
        Expr::MapLiteral { entries } => {
            for (key, value) in entries {
                collect_locals_from_spanned_expr(key, offset, locals);
                collect_locals_from_spanned_expr(value, offset, locals);
            }
        }
        Expr::StructInit { fields, .. } => {
            for (_, value) in fields {
                collect_locals_from_spanned_expr(value, offset, locals);
            }
        }
        Expr::Spawn { target, args, .. } => {
            collect_locals_from_spanned_expr(target, offset, locals);
            for (_, arg) in args {
                collect_locals_from_spanned_expr(arg, offset, locals);
            }
        }
        Expr::SpawnLambdaActor { body, .. } | Expr::Lambda { body, .. } => {
            collect_locals_from_spanned_expr(body, offset, locals);
        }
        Expr::FieldAccess { object, .. } => {
            collect_locals_from_spanned_expr(object, offset, locals);
        }
        Expr::Index { object, index } => {
            collect_locals_from_spanned_expr(object, offset, locals);
            collect_locals_from_spanned_expr(index, offset, locals);
        }
        Expr::Await(inner) | Expr::ReturnError(inner) | Expr::Yield(Some(inner)) => {
            collect_locals_from_spanned_expr(inner, offset, locals);
        }
        Expr::Range { start, end, .. } => {
            if let Some(start) = start {
                collect_locals_from_spanned_expr(start, offset, locals);
            }
            if let Some(end) = end {
                collect_locals_from_spanned_expr(end, offset, locals);
            }
        }
        Expr::InterpolatedString(parts) => {
            for part in parts {
                if let StringPart::Expr(expr) | StringPart::StructuralExpr(expr) = part {
                    collect_locals_from_spanned_expr(expr, offset, locals);
                }
            }
        }
        Expr::Select { arms, timeout } => {
            for arm in arms {
                if span_contains_offset(&arm.body.1, offset) {
                    collect_pattern_names(&arm.binding.0, locals);
                    collect_locals_from_expr(&arm.body.0, offset, locals);
                }
            }
            if let Some(tc) = timeout {
                if span_contains_offset(&tc.body.1, offset) {
                    collect_locals_from_expr(&tc.body.0, offset, locals);
                }
            }
        }
        _ => {}
    }
}

fn collect_locals_from_spanned_expr(
    expr: &Spanned<Expr>,
    offset: usize,
    locals: &mut Vec<CompletionItem>,
) {
    if span_contains_offset(&expr.1, offset) {
        collect_locals_from_expr(&expr.0, offset, locals);
    }
}

/// Every name a pattern condition binds: one condition can carry several `let`
/// operands, and all of their binders are live in the then block.
fn collect_condition_names(conditions: &[ConditionItem], locals: &mut Vec<CompletionItem>) {
    for item in conditions {
        if let ConditionItem::Let { pattern, .. } = item {
            collect_pattern_names(&pattern.0, locals);
        }
    }
}

fn collect_pattern_names(pattern: &Pattern, locals: &mut Vec<CompletionItem>) {
    match pattern {
        Pattern::Identifier(name) => locals.push(local_completion(name.name.as_str())),
        Pattern::Tuple(patterns) => {
            for (p, _) in patterns {
                collect_pattern_names(p, locals);
            }
        }
        Pattern::NominalPath { payload, .. } => {
            if let Some(payload) = payload {
                collect_nominal_payload_names(payload, locals);
            }
        }
        Pattern::ContextVariant(context) => {
            if let Some(payload) = &context.payload {
                collect_nominal_payload_names(payload, locals);
            }
        }
        Pattern::RecordShorthand { fields, .. } => {
            for field in fields {
                if let Some((pattern, _)) = &field.pattern {
                    collect_pattern_names(pattern, locals);
                } else {
                    locals.push(local_completion(field.name.name.as_str()));
                }
            }
        }
        Pattern::Or(alternatives) => {
            for alternative in alternatives {
                collect_pattern_names(&alternative.0, locals);
            }
        }
        Pattern::Regex { binding, .. } => {
            if let Some((name, _)) = binding {
                locals.push(local_completion(name.name.as_str()));
            }
        }
        Pattern::Literal(_) | Pattern::Range { .. } | Pattern::Wildcard => {}
    }
}

fn collect_nominal_payload_names(
    payload: &hew_parser::ast::NominalPatternPayload,
    locals: &mut Vec<CompletionItem>,
) {
    match payload {
        hew_parser::ast::NominalPatternPayload::Tuple(patterns) => {
            for (pattern, _) in patterns {
                collect_pattern_names(pattern, locals);
            }
        }
        hew_parser::ast::NominalPatternPayload::Record { fields, .. } => {
            for field in fields {
                if let Some((pattern, _)) = &field.pattern {
                    collect_pattern_names(pattern, locals);
                } else {
                    locals.push(local_completion(field.name.name.as_str()));
                }
            }
        }
    }
}

fn local_completion(name: &str) -> CompletionItem {
    CompletionItem {
        label: name.to_string(),
        kind: CompletionKind::Variable,
        detail: None,
        documentation: None,
        insert_text: None,
        insert_text_is_snippet: false,
        sort_text: None,
    }
}

/// A local whose type the editor can show, such as a machine's `state`.
fn typed_local_completion(name: &str, ty: &str) -> CompletionItem {
    CompletionItem {
        detail: Some(format!("{name}: {ty}")),
        ..local_completion(name)
    }
}

/// Build a completion item from a function signature.
fn fn_sig_completion(name: &str, sig: &FnSig) -> CompletionItem {
    let detail = format_fn_signature_inline(name, sig);
    CompletionItem {
        label: name.to_string(),
        kind: CompletionKind::Function,
        detail: Some(detail),
        documentation: sig.doc_comment.clone(),
        insert_text: None,
        insert_text_is_snippet: false,
        sort_text: None,
    }
}

/// Snippet completions for common language constructs.
#[must_use]
pub fn keyword_snippets() -> Vec<CompletionItem> {
    let snippets = [
        (
            "fn",
            "fn ${1:name}(${2:param}: ${3:Type}) {\n\t$0\n}",
            "fn name(param: Type) { ... }",
        ),
        ("if", "if ${1:condition} {\n\t$0\n}", "if condition { ... }"),
        (
            "if else",
            "if ${1:condition} {\n\t$2\n} else {\n\t$0\n}",
            "if condition { ... } else { ... }",
        ),
        (
            "for",
            "for ${1:item} in ${2:collection} {\n\t$0\n}",
            "for item in collection { ... }",
        ),
        (
            "while",
            "while ${1:condition} {\n\t$0\n}",
            "while condition { ... }",
        ),
        (
            "match",
            "match ${1:value} {\n\t${2:pattern} => ${0:expr},\n}",
            "match value { pattern => expr }",
        ),
        (
            "mailbox",
            "mailbox { capacity: ${1:1024}; waiters: ${2:1024}; overflow: ${3:block}; }",
            "mailbox { capacity: n; waiters: m; overflow: block; }",
        ),
        ("actor", "actor ${1:Name} {\n\t$0\n}", "actor Name { ... }"),
        ("type", "type ${1:Name} {\n\t$0\n}", "type Name { ... }"),
        ("enum", "enum ${1:Name} {\n\t$0\n}", "enum Name { ... }"),
        ("impl", "impl ${1:Type} {\n\t$0\n}", "impl Type { ... }"),
        (
            "spawn",
            "let ${1:handle} = spawn ${2:Actor} { ${3:field}: ${4:value} };",
            "let handle = spawn Actor { field: value };",
        ),
        (
            "receive",
            "receive fn ${1:name}(${2:param}: ${3:Type}) {\n\t$0\n}",
            "receive fn name(param: Type) { ... }",
        ),
        ("loop", "loop {\n\t$0\n}", "loop { ... }"),
        (
            "supervisor",
            "supervisor ${1:Name} {\n\t$0\n}",
            "supervisor Name { ... }",
        ),
        ("trait", "trait ${1:Name} {\n\t$0\n}", "trait Name { ... }"),
        (
            "actor lambda",
            "let ${1:handle} = actor |${2:param}: ${3:Type}| {\n\t$0\n};",
            "let handle = actor |param: Type| { ... };",
        ),
        (
            "select",
            "select {\n\t${1:binding} from ${2:source} => ${3:expr},\n\tafter ${4:duration} => ${0:timeout_expr},\n}",
            "select { pattern from source => expr, after duration => expr }",
        ),
        (
            "select from",
            "select {\n\t${1:binding} from ${2:source} => ${3:expr},\n\tafter ${4:duration} => ${0:timeout_expr},\n}",
            "select { pattern from source => expr, after duration => expr }",
        ),
        ("defer", "defer ${0:expr};", "defer expr;"),
        (
            "while let",
            "while let ${1:Some(value)} = ${2:expr} {\n\t$0\n}",
            "while let pattern = expr { ... }",
        ),
        (
            "if let",
            "if let ${1:Some(value)} = ${2:expr} {\n\t$0\n}",
            "if let pattern = expr { ... }",
        ),
        ("scope", "scope {\n\t$0\n}", "scope { ... }"),
    ];
    snippets
        .into_iter()
        .map(|(label, snippet, detail)| CompletionItem {
            label: format!("{label}..."),
            kind: CompletionKind::Snippet,
            detail: Some(detail.to_string()),
            documentation: None,
            insert_text: Some(snippet.to_string()),
            insert_text_is_snippet: true,
            sort_text: Some(format!("5_{label}")),
        })
        .collect()
}

fn add_source_items(
    items: &mut Vec<CompletionItem>,
    parse_result: &hew_parser::ParseResult,
    spawning: bool,
) {
    for (item, _span) in &parse_result.program.items {
        if spawning && matches!(item, Item::Actor(a) if a.is_interface) {
            continue;
        }
        if let Some((name, kind)) = item_name_and_kind(item) {
            items.push(CompletionItem {
                label: name,
                kind,
                detail: None,
                documentation: None,
                insert_text: None,
                insert_text_is_snippet: false,
                sort_text: None,
            });
        }
    }
}

/// The names a file exports, for an import that selects some of them.
#[must_use]
pub fn public_items(parsed: &hew_parser::ParseResult) -> Vec<CompletionItem> {
    parsed
        .program
        .items
        .iter()
        .filter(|(item, _)| match item {
            Item::Function(item) => item.visibility.is_pub(),
            Item::Actor(item) => item.visibility.is_pub(),
            Item::Supervisor(item) => item.visibility.is_pub(),
            Item::Trait(item) => item.visibility.is_pub(),
            Item::Const(item) => item.visibility.is_pub(),
            Item::TypeDecl(item) => item.visibility.is_pub(),
            Item::TypeAlias(item) => item.visibility.is_pub(),
            Item::Machine(item) => item.visibility.is_pub(),
            Item::Record(item) => item.visibility.is_pub(),
            Item::Macro(_)
            | Item::MacroCall(_)
            | Item::Import(_)
            | Item::Impl(_)
            | Item::ExternBlock(_) => false,
        })
        .filter_map(|(item, _)| item_name_and_kind(item))
        .map(|(name, kind)| plain_item(name, kind))
        .collect()
}

fn item_name_and_kind(item: &Item) -> Option<(String, CompletionKind)> {
    let info = crate::ast_visit::top_level_item_info(item)?;
    if matches!(item, Item::Actor(a) if a.is_interface) {
        return Some((info.name.to_string(), CompletionKind::Type));
    }
    let kind = match info.kind {
        crate::ast_visit::TopLevelItemKind::Function => CompletionKind::Function,
        crate::ast_visit::TopLevelItemKind::Actor
        | crate::ast_visit::TopLevelItemKind::Supervisor => CompletionKind::Actor,
        crate::ast_visit::TopLevelItemKind::Const => CompletionKind::Constant,
        crate::ast_visit::TopLevelItemKind::Trait
        | crate::ast_visit::TopLevelItemKind::TypeDecl
        | crate::ast_visit::TopLevelItemKind::TypeAlias
        | crate::ast_visit::TopLevelItemKind::Machine
        | crate::ast_visit::TopLevelItemKind::Record => CompletionKind::Type,
    };
    Some((info.name.to_string(), kind))
}

#[cfg(test)]
mod tests {
    #[test]
    fn a_word_in_a_comment_or_a_string_is_not_code() {
        for (marked, code) in [
            ("fn main() { | }", true),
            ("fn main() { spawn| }", true),
            ("fn main() { let s = f\"a {|} b\"; }", true),
            ("fn main() { let s = f\"a {x.|} b\"; }", true),
            ("fn main() { let s = f\"a | {x} b\"; }", false),
            ("fn main() { let s = f\"a {x.|\n}", true),
            ("fn main() { let s = \"a | b\"; }", false),
            ("fn main() { // a | b\n}", false),
            ("/// a |\nfn main() {}", false),
            ("fn main() { /* a | b */ }", false),
        ] {
            let offset = marked.find('|').unwrap();
            let source = marked.replacen('|', "", 1);
            assert_eq!(super::reads_code_at(&source, offset), code, "{marked}");
        }
    }

    use super::*;

    #[test]
    fn general_completion_omits_retired_keywords() {
        let items = complete("", &hew_parser::parse(""), None, 0);
        assert!(items.iter().any(|item| item.label == "fn"));
        for retired in ["race", "simple_one_for_one"] {
            assert!(!items.iter().any(|item| item.label == retired), "{retired}");
        }
    }

    /// Every snippet, with its placeholders at their defaults, is source the
    /// parser accepts where the construct belongs.
    #[test]
    fn keyword_snippets_expand_to_source_the_parser_accepts() {
        fn expand(snippet: &str) -> String {
            let mut out = String::new();
            let mut rest = snippet;
            while let Some(at) = rest.find('$') {
                out.push_str(&rest[..at]);
                rest = &rest[at + 1..];
                if let Some(inner) = rest.strip_prefix('{') {
                    let close = inner.find('}').expect("closed placeholder");
                    let placeholder = &inner[..close];
                    out.push_str(placeholder.split_once(':').map_or("", |(_, text)| text));
                    rest = &inner[close + 1..];
                } else {
                    rest = rest.trim_start_matches(|c: char| c.is_ascii_digit());
                }
            }
            out.push_str(rest);
            out
        }
        let mut refused = Vec::new();
        for item in keyword_snippets() {
            let source = expand(item.insert_text.as_deref().expect("snippet text"));
            let accepted = [
                source.clone(),
                format!("fn main() {{\n{source}\n}}"),
                format!("actor Holder {{\n{source}\n}}"),
            ]
            .iter()
            .any(|candidate| hew_parser::parse(candidate).errors.is_empty());
            if !accepted {
                refused.push((item.label, source));
            }
        }
        assert!(
            refused.is_empty(),
            "snippets the parser refuses: {refused:#?}"
        );
    }

    #[test]
    fn callable_candidates_follow_the_source_context() {
        let source = r"type Boxed<T> { value: T; }
impl<T> Boxed<T> {
    fn new(value: T) -> Boxed<T> { Boxed { value } }
    fn get(self) -> T { self.value }
}
fn identity<T>(value: T) -> T { value }
fn main() {
    let b = Boxed.new(1);
    let n = b.get();
    println(identity(n));
}
";
        let tc = type_check(source);
        assert!(tc.errors.is_empty(), "{:?}", tc.errors);
        let parsed = hew_parser::parse(source);
        let global = complete(
            source,
            &parsed,
            Some(&tc),
            source.find("identity(n)").unwrap(),
        );
        assert!(global.iter().any(|item| item.label == "identity"));
        assert!(!global.iter().any(|item| item.label.contains("::")));
        let static_offset = source.find("Boxed.new").unwrap() + "Boxed.".len();
        let associated = complete(source, &parsed, Some(&tc), static_offset);
        assert!(associated.iter().any(|item| item.label == "new"));
        assert!(!associated.iter().any(|item| item.label == "get"));
        let instance_offset = source.find("b.get").unwrap() + "b.".len();
        let instance = complete(source, &parsed, Some(&tc), instance_offset);
        assert!(instance.iter().any(|item| item.label == "get"));
        assert!(!instance.iter().any(|item| item.label == "new"));
    }

    #[test]
    fn mailbox_completion_offers_public_controls() {
        let source = "actor A { receive fn run() { let _ = Mailbox.capacity(); } }";
        let tc = type_check(source);
        assert!(tc.errors.is_empty(), "{:?}", tc.errors);
        let offset = source.find("Mailbox.").unwrap() + "Mailbox.".len();
        let items = complete(source, &hew_parser::parse(source), Some(&tc), offset);
        for label in [
            "capacity",
            "waiters",
            "set_capacity",
            "set_waiters",
            "set_limits",
        ] {
            assert!(
                items.iter().any(|item| item.label == label),
                "{label}: {items:?}"
            );
        }
        assert!(!items.iter().any(|item| item.label == "change"));
    }

    #[test]
    fn builtin_type_completion_offers_associated_constructor() {
        let source = "fn main() { let values: Vec<i64> = Vec.new(); let _ = values.len(); }";
        let tc = type_check(source);
        assert!(tc.errors.is_empty(), "{:?}", tc.errors);
        let offset = source.find("Vec.new").unwrap() + "Vec.".len();
        let items = complete(source, &hew_parser::parse(source), Some(&tc), offset);
        assert!(items.iter().any(|item| item.label == "new"));
        assert!(!items.iter().any(|item| item.label == "push"));
    }

    #[test]
    fn explicitly_parameterized_type_offers_its_associated_function() {
        for type_name in ["Vec<i64>", "Vec<Vec<i64>>"] {
            let source =
                format!("fn main() {{ let values = {type_name}.new(); println(values.len()); }}");
            let tc = type_check(&source);
            assert!(tc.errors.is_empty(), "{:?}", tc.errors);
            let offset = source.find(&format!("{type_name}.new")).unwrap() + type_name.len() + 1;
            let items = complete(&source, &hew_parser::parse(&source), Some(&tc), offset);
            assert!(items.iter().any(|item| item.label == "new"), "{items:?}");
            assert!(!items.iter().any(|item| item.label == "push"), "{items:?}");
        }
    }

    #[test]
    fn imported_type_associated_completion_uses_the_module_binding() {
        let root = "fn main() { let value = ledger.Boxed.new(3); println(value.get()); }";
        let module = "pub type Boxed<T> { value: T; } impl<T> Boxed<T> { pub fn new(value: T) -> Boxed<T> { Boxed { value } } pub fn get(self) -> T { self.value } fn hidden(self) -> T { self.value } fn empty() -> i64 { 0 } }";
        let tc = type_check_with_modules(root, &[(&["hew", "models"], Some("ledger"), module)]);
        assert!(tc.errors.is_empty(), "{:?}", tc.errors);
        let offset = root.find("ledger.Boxed.new").unwrap() + "ledger.Boxed.".len();
        let items = complete(root, &hew_parser::parse(root), Some(&tc), offset);
        assert!(items.iter().any(|item| item.label == "new"), "{items:?}");
        assert!(!items.iter().any(|item| item.label == "get"), "{items:?}");
        assert!(!items.iter().any(|item| item.label == "empty"), "{items:?}");
        let offset = root.find("value.get").unwrap() + "value.".len();
        let items = complete(root, &hew_parser::parse(root), Some(&tc), offset);
        assert!(items.iter().any(|item| item.label == "get"), "{items:?}");
        assert!(
            !items.iter().any(|item| item.label == "hidden"),
            "{items:?}"
        );
    }

    #[test]
    fn user_function_can_shadow_a_retired_builtin() {
        let source = "fn close(n: i64) -> i64 { n } fn main() { println(close(3)); }";
        let tc = type_check(source);
        assert!(tc.errors.is_empty(), "{:?}", tc.errors);
        let offset = source.rfind("close(3)").unwrap();
        let items = complete(source, &hew_parser::parse(source), Some(&tc), offset);
        assert!(items.iter().any(|item| item.label == "close"
            && item
                .detail
                .as_deref()
                .is_some_and(|detail| detail.contains("i64"))));
    }

    #[test]
    fn module_completions_exclude_private_functions_and_unqualified_variants() {
        let root = "fn main() { println(ledger.go()); }";
        let module =
            "fn hidden() -> i64 { 1 } pub fn go() -> i64 { hidden() } pub enum Colour { Red; }";
        let tc = type_check_with_modules(root, &[(&["hew", "models"], Some("ledger"), module)]);
        assert!(tc.errors.is_empty(), "{:?}", tc.errors);
        let offset = root.find("ledger.go").unwrap() + "ledger.".len();
        let items = complete(root, &hew_parser::parse(root), Some(&tc), offset);
        assert!(items.iter().any(|item| item.label == "go"), "{items:?}");
        assert!(items.iter().any(|item| item.label == "Colour"), "{items:?}");
        assert!(
            !items
                .iter()
                .any(|item| item.label == "hidden" || item.label == "Red"),
            "{items:?}"
        );
    }

    const CURSOR: &str = "/*cursor*/";

    fn items_at_cursor(
        source_with_cursor: &str,
        type_output: Option<&TypeCheckOutput>,
    ) -> Vec<CompletionItem> {
        let offset = source_with_cursor
            .find(CURSOR)
            .expect("test source must contain cursor marker");
        let source = source_with_cursor.replacen(CURSOR, "", 1);
        let parse_result = hew_parser::parse(&source);
        assert!(
            parse_result.errors.is_empty(),
            "unexpected parse errors: {:?}",
            parse_result.errors
        );

        complete(&source, &parse_result, type_output, offset)
    }

    const MACHINE_SOURCE: &str = concat!(
        "machine Counter {\n",
        "    events { Tick { by: i64; } }\n",
        "    state Idle;\n",
        "    state Live { hits: i64; }\n",
        "    on Tick { by }: Idle => Live { hits: by }\n",
        "    on Tick: Live => Live reenter {\n",
        "        /*cursor*/\n",
        "        Live { hits: state.hits + event.by }\n",
        "    }\n",
        "}\n",
    );

    #[test]
    fn machine_transition_body_offers_state_and_event_never_self() {
        let items = items_at_cursor(MACHINE_SOURCE, None);
        let state = items
            .iter()
            .find(|item| item.label == "state")
            .expect("a transition body binds `state`");
        assert_eq!(state.detail.as_deref(), Some("state: Counter.Live"));
        let event = items
            .iter()
            .find(|item| item.label == "event")
            .expect("a transition body binds `event`");
        assert_eq!(event.detail.as_deref(), Some("event: CounterEvent.Tick"));
        assert!(
            !items.iter().any(|item| item.label == "self"),
            "`self` is an actor receiver and is never bound in a machine body"
        );
    }

    #[test]
    fn machine_event_head_binding_is_a_local() {
        let source = concat!(
            "machine Counter {\n",
            "    events { Tick { by: i64; } }\n",
            "    state Idle;\n",
            "    state Live { hits: i64; }\n",
            "    on Tick { by }: Idle => Live {\n",
            "        hits: /*cursor*/by\n",
            "    }\n",
            "    on Tick: Live => Live reenter { hits: state.hits }\n",
            "}\n",
        );
        assert!(labels_at_cursor(source).contains(&"by".to_string()));
    }

    fn labels_at_cursor(source_with_cursor: &str) -> Vec<String> {
        items_at_cursor(source_with_cursor, None)
            .into_iter()
            .map(|item| item.label)
            .collect()
    }

    fn type_check(source: &str) -> TypeCheckOutput {
        let parse_result = hew_parser::parse(source);
        assert!(
            parse_result.errors.is_empty(),
            "unexpected parse errors: {:?}",
            parse_result.errors
        );
        let registry = hew_types::module_registry::ModuleRegistry::new(vec![]);
        let mut checker = hew_types::Checker::new(registry);
        checker.check_program(&parse_result.program)
    }

    /// Type-check `root_source` together with pre-resolved module imports
    /// (`(path, lexical_alias, module_source)` triples), the shape
    /// `hew-compile` hands the checker for package imports.
    fn type_check_with_modules(
        root_source: &str,
        modules: &[(&[&str], Option<&str>, &str)],
    ) -> TypeCheckOutput {
        use hew_parser::ast::{ImportDecl, Program};
        let mut items: Vec<Spanned<Item>> = modules
            .iter()
            .map(|(path, module_alias, module_source)| {
                let parsed = hew_parser::parse(module_source);
                assert!(
                    parsed.errors.is_empty(),
                    "module parse errors: {:?}",
                    parsed.errors
                );
                (
                    Item::Import(ImportDecl {
                        path: hew_parser::ast::Path::from_spellings(path),
                        spec: None,
                        selection_trailing_comma: false,
                        module_alias: module_alias.map(hew_parser::ast::Ident::new),
                        file_path: None,
                        resolved_items: Some(parsed.program.items.into()),
                        resolved_item_source_paths: Vec::new(),
                        resolved_source_paths: Vec::new(),
                    }),
                    0..0,
                )
            })
            .collect();
        let root = hew_parser::parse(root_source);
        assert!(
            root.errors.is_empty(),
            "root parse errors: {:?}",
            root.errors
        );
        items.extend(root.program.items);
        let program = Program {
            expansions: hew_parser::macro_syntax::ExpansionMap::default(),
            items,
            module_doc: None,
            module_graph: None,
        };
        let registry = hew_types::module_registry::ModuleRegistry::new(vec![]);
        let mut checker = hew_types::Checker::new(registry);
        checker.check_program(&program)
    }

    #[test]
    fn spawn_excludes_local_and_imported_service_interfaces() {
        let local = "interface Local { receive fn read() -> i32; }";
        let api = "pub interface Remote { receive fn read() -> i32; }
                   pub actor Worker { receive fn read() -> i32 { 42 } }";
        let output = type_check_with_modules(local, &[(&["hew", "api"], None, api)]);
        let src = format!("{local} fn main() {{ let x = spawn  }}");
        let offset = src.find("spawn ").unwrap() + 6;
        let parsed = hew_parser::parse(&src);
        let items = complete(&src, &parsed, Some(&output), offset);
        assert!(items.iter().any(|item| item.label == "api.Worker"));
        let only_interface = type_check(local);
        for checked in [Some(&output), Some(&only_interface), None] {
            let items = complete(&src, &parsed, checked, offset);
            assert!(!items
                .iter()
                .any(|item| matches!(item.label.as_str(), "Local" | "api.Remote")));
        }
    }

    /// Two same-named imported actors surface as two distinct
    /// module-qualified spawn completions (`bank.Account`, `store.Account`);
    /// the file-local actor keeps its bare label.
    #[test]
    fn spawn_completions_disambiguate_same_named_module_actors() {
        let actor_src = "pub actor Account {\n    var n: i64 = 0;\n    receive fn who() -> i64 {\n        1\n    }\n}\n";
        // Checked program (parsable shape) supplies the imported actors.
        let output = type_check_with_modules(
            "actor Local {}\nfn main() { }\n",
            &[
                (&["hew", "bank"], None, actor_src),
                (&["hew", "store"], None, actor_src),
            ],
        );
        // Editor buffer mid-keystroke (parse errors tolerated, as in the
        // LSP's own spawn completion test).
        let cursor_src = "actor Local {}\nfn main() { let h = spawn  }\n";
        let offset = cursor_src.find("spawn ").unwrap() + 6;
        let parse_result = hew_parser::parse(cursor_src);
        let labels: Vec<String> = complete(cursor_src, &parse_result, Some(&output), offset)
            .into_iter()
            .map(|item| item.label)
            .collect();
        assert!(
            labels.contains(&"bank.Account".to_string())
                && labels.contains(&"store.Account".to_string()),
            "both module-qualified actors must surface: {labels:?}"
        );
        assert!(
            labels.contains(&"Local".to_string()),
            "the file-local actor keeps its bare label: {labels:?}"
        );
        assert!(
            !labels.contains(&"Account".to_string()),
            "no ambiguous bare entry for module actors: {labels:?}"
        );
    }

    /// Completion labels must preserve the importer's lexical module aliases,
    /// rather than exposing the checker's full package owners. The aliases are
    /// the only spellings a subsequent `spawn` expression can resolve through.
    #[test]
    fn spawn_completions_use_lexical_module_aliases() {
        let actor_src = "pub actor Account { receive fn who() -> i64 { 1 } }";
        let output = type_check_with_modules(
            "fn main() { }",
            &[
                (&["hew", "bank"], Some("ledger"), actor_src),
                (&["hew", "store"], Some("vault"), actor_src),
            ],
        );
        let cursor_src = "fn main() { let h = spawn  }\n";
        let offset = cursor_src.find("spawn ").unwrap() + 6;
        let parse_result = hew_parser::parse(cursor_src);
        let labels: BTreeSet<String> = complete(cursor_src, &parse_result, Some(&output), offset)
            .into_iter()
            .map(|item| item.label)
            .collect();

        assert!(
            labels.contains("ledger.Account") && labels.contains("vault.Account"),
            "spawn completion must offer the exact import bindings: {labels:?}"
        );
        assert!(
            !labels.contains("hew.bank.Account") && !labels.contains("hew.store.Account"),
            "canonical owners are not valid source spellings: {labels:?}"
        );
    }

    /// Dot-completion surfaces `impl`-block methods on a named type with their
    /// return-type detail (the shape of regex `Pattern.captures`).
    #[test]
    fn completions_surface_impl_block_methods_with_return_type() {
        let source = "\
type Caps {
    count: i64;
}

type Matcher {
    id: i64;
}

trait MatcherMethods {
    fn captures(self, input: string) -> Caps;
    fn find_all(self, input: string) -> Vec<string>;
}

impl MatcherMethods for Matcher {
    fn captures(self, input: string) -> Caps {
        Caps { count: 0 }
    }
    fn find_all(self, input: string) -> Vec<string> {
        Vec.new()
    }
}

fn probe(mat: Matcher, s: string) {
    let c = mat.captures(s);
}
";
        let tc = type_check(source);
        assert!(
            !tc.errors
                .iter()
                .any(|e| e.severity == hew_types::error::Severity::Error),
            "fixture must type-check cleanly: {:?}",
            tc.errors
        );
        let dot = source.find("mat.captures").expect("receiver present") + "mat.".len();
        let parse_result = hew_parser::parse(source);
        let items = complete(source, &parse_result, Some(&tc), dot);
        let captures = items
            .iter()
            .find(|i| i.label == "captures")
            .expect("captures method should appear in completions");
        assert!(
            captures
                .detail
                .as_deref()
                .is_some_and(|d| d.contains("Caps")),
            "captures completion should carry its `-> Caps` return type, got: {:?}",
            captures.detail,
        );
        assert!(
            items.iter().any(|i| i.label == "find_all"),
            "sibling impl method find_all should also be surfaced, got: {:?}",
            items.iter().map(|i| &i.label).collect::<Vec<_>>(),
        );
    }

    #[test]
    fn local_handler_completions_include_only_the_lexical_error_binding() {
        let inside = labels_at_cursor("fn f(value: Result<i64, string>) { let answer = value handle problem { /*cursor*/ 7 }; answer }");
        assert!(inside.iter().any(|name| name == "problem"));
        assert!(!inside.iter().any(|name| name == "answer"));
        let outside = labels_at_cursor("fn f(value: Result<i64, string>) { let answer = value handle problem { 7 }; /*cursor*/ answer }");
        assert!(outside.iter().any(|name| name == "answer"));
        assert!(!outside.iter().any(|name| name == "problem"));
    }

    #[test]
    fn completions_include_locals_inside_call_argument_blocks() {
        let labels = labels_at_cursor(
            r"fn example() {
    foo({
        let arg_local = 5;
        /*cursor*/
        arg_local
    });
}",
        );

        assert!(labels.iter().any(|label| label == "arg_local"));
    }

    #[test]
    fn completions_include_locals_inside_a_spread_operand() {
        // A spread operand is an ordinary expression position: completion sees
        // the same locals it would anywhere else in the literal.
        let labels = labels_at_cursor(
            r"fn example() {
    let outer = 5;
    let joined = [1, ..{
        let spread_local = 7;
        /*cursor*/
        spread_local
    }];
}",
        );

        assert!(labels.iter().any(|label| label == "spread_local"));
        assert!(labels.iter().any(|label| label == "outer"));
    }

    #[test]
    fn completions_do_not_leak_call_argument_block_locals_after_statement() {
        let labels = labels_at_cursor(
            r"fn example() {
    foo({
        let arg_local = 5;
        arg_local
    });
    let outside = 1;
    /*cursor*/
    outside
}",
        );

        assert!(labels.iter().any(|label| label == "outside"));
        assert!(!labels.iter().any(|label| label == "arg_local"));
    }

    #[test]
    fn completions_include_locals_inside_method_call_receivers() {
        let labels = labels_at_cursor(
            r"fn example() {
    ({
        let receiver_local = 5;
        /*cursor*/
        receiver_local
    }).display();
}",
        );

        assert!(labels.iter().any(|label| label == "receiver_local"));
    }

    #[test]
    fn record_completions_respect_the_fields_defining_module() {
        let declaration = "pub type Entry { label: i64; private hidden: i64; } pub fn entry() -> Entry { Entry { label: 1, hidden: 2 } }";
        for source in [
            "fn main() { let e = records.entry(); let x = e./*cursor*/label; }",
            "fn main() { let e = records.Entry { /*cursor*/label: 4, ..records.entry() }; }",
        ] {
            let output = type_check_with_modules(
                &source.replace(CURSOR, ""),
                &[(&["records"], None, declaration)],
            );
            assert!(output.errors.is_empty(), "{:?}", output.errors);
            let items = items_at_cursor(source, Some(&output));
            assert!(items.iter().any(|item| item.label == "label"), "{items:?}");
            assert!(items.iter().all(|item| item.label != "hidden"), "{items:?}");
        }
        let local =
            format!("{declaration} fn main() {{ let e = entry(); let x = e./*cursor*/hidden; }}");
        let output = type_check(&local.replace(CURSOR, ""));
        assert!(items_at_cursor(&local, Some(&output))
            .iter()
            .any(|item| item.label == "hidden"));
    }

    #[test]
    fn struct_init_completions_offer_field_names() {
        let source = r"type Point {
    x: i32;
    y: i32;
}

fn example() {
    let point = Point { /*cursor*/  };
}
";
        let tc = type_check(&source.replace(CURSOR, ""));
        let labels: Vec<_> = items_at_cursor(source, Some(&tc))
            .into_iter()
            .map(|item| item.label)
            .collect();

        assert_eq!(labels, vec!["x".to_string(), "y".to_string()]);
    }

    #[test]
    fn struct_init_completions_include_field_type_detail() {
        let source = r"type Point {
    x: i32;
}

fn example() {
    let point = Point { /*cursor*/  };
}
";
        let tc = type_check(&source.replace(CURSOR, ""));
        let items = items_at_cursor(source, Some(&tc));

        assert_eq!(items[0].label, "x");
        assert_eq!(items[0].detail.as_deref(), Some("i32"));
        assert_eq!(items[0].insert_text.as_deref(), Some("x: "));
    }

    #[test]
    fn struct_init_completions_do_not_fire_in_a_declaration_or_a_body() {
        let source = "type Point { x: i64; }\nfn make() -> Point { Point { x: 1 } }\n";
        let parsed = hew_parser::parse(source);
        let tc = type_check(source);
        for (at, is_literal) in [
            ("Point { x: i64", false),
            ("Point { Point", false),
            ("Point { x: 1", true),
        ] {
            let offset = source.find(at).unwrap() + "Point { ".len();
            let items = complete(source, &parsed, Some(&tc), offset);
            assert_eq!(
                items.iter().all(|item| item.kind == CompletionKind::Field),
                is_literal,
                "{at}"
            );
        }
    }

    #[test]
    fn a_dot_before_the_next_statement_offers_members() {
        let source = "type Point { x: i64; }\nfn main() {\n    let p = Point { x: 1 };\n    p.\n    let next = 1;\n}\n";
        let parsed = hew_parser::parse(source);
        let registry = hew_types::module_registry::ModuleRegistry::new(vec![]);
        let tc = hew_types::Checker::new(registry).check_program(&parsed.program);
        let offset = source.find("p.\n").unwrap() + 2;
        let items = complete(source, &parsed, Some(&tc), offset);
        assert_eq!(
            items
                .iter()
                .map(|item| item.label.as_str())
                .collect::<Vec<_>>(),
            ["x"]
        );
    }

    #[test]
    fn struct_init_completions_do_not_fire_for_block_expressions() {
        let source = r"fn example() {
    /*cursor*/
}";
        let tc = type_check(&source.replace(CURSOR, ""));
        let labels: Vec<_> = items_at_cursor(source, Some(&tc))
            .into_iter()
            .map(|item| item.label)
            .collect();

        assert!(labels.iter().any(|label| label == "fn"));
    }

    #[test]
    fn struct_init_completions_do_not_fire_for_unknown_type() {
        let source = r"fn example() {
    let point = Unknown { /*cursor*/ };
}";
        let tc = type_check(&source.replace(CURSOR, ""));
        let labels: Vec<_> = items_at_cursor(source, Some(&tc))
            .into_iter()
            .map(|item| item.label)
            .collect();

        assert!(labels.iter().any(|label| label == "fn"));
    }

    #[test]
    fn struct_init_completions_do_not_fire_for_enum_types() {
        let source = r"enum Color {
    Red;
    Blue;
}

fn example() {
    let color = Color { /*cursor*/  };
}
";
        let tc = type_check(&source.replace(CURSOR, ""));
        let labels: Vec<_> = items_at_cursor(source, Some(&tc))
            .into_iter()
            .map(|item| item.label)
            .collect();

        assert!(labels.iter().any(|label| label == "fn"));
        assert!(labels.iter().any(|label| label == "Color"));
    }

    #[test]
    fn enum_variant_completions_offer_all_variants() {
        let source = r"enum Color {
    Blue;
    Point { x: i32; y: i32;  }
    Rgb(u8, u8, u8);
}

fn example() {
    let color = Color. /*cursor*/ Blue;
}
";
        let tc = type_check(&source.replace(CURSOR, ""));
        let labels: Vec<_> = items_at_cursor(source, Some(&tc))
            .into_iter()
            .map(|item| item.label)
            .collect();

        assert_eq!(
            labels,
            vec!["Blue".to_string(), "Point".to_string(), "Rgb".to_string()]
        );
    }

    #[test]
    fn machine_event_completions_follow_the_companion_type() {
        let source = "machine Facing { events { left; right; } state North; default { state } }
fn main() { let _ = Facing.Event.left; }";
        let tc = type_check(source);
        for (cursor, expected, hidden) in [
            ("Facing.", &["Event", "North"][..], &["left", "right"][..]),
            ("Facing.Event.", &["left", "right"][..], &["North"][..]),
            ("fn main() { ", &["Facing"][..], &["left", "right"][..]),
        ] {
            let offset = source.rfind(cursor).unwrap() + cursor.len();
            let items = complete(source, &hew_parser::parse(source), Some(&tc), offset);
            let labels: Vec<_> = items.iter().map(|item| item.label.as_str()).collect();
            assert!(
                expected.iter().all(|name| labels.contains(name)),
                "{cursor}: {labels:?}"
            );
            assert!(
                hidden.iter().all(|name| !labels.contains(name)),
                "{cursor}: {labels:?}"
            );
        }
    }

    #[test]
    fn enum_variant_completions_do_not_fire_for_struct_type() {
        let source = r"type Point {
    x: i32;
}

fn example() {
    let point = Point. /*cursor*/ new();
}
";
        let tc = type_check(&source.replace(CURSOR, ""));
        let labels: Vec<_> = items_at_cursor(source, Some(&tc))
            .into_iter()
            .map(|item| item.label)
            .collect();

        assert!(labels.is_empty());
    }

    #[test]
    fn enum_variant_completions_do_not_fire_for_unknown_type() {
        let source = r"fn example() {
    let value = Unknown./*cursor*/Missing;
}";
        let tc = type_check(&source.replace(CURSOR, ""));
        let labels: Vec<_> = items_at_cursor(source, Some(&tc))
            .into_iter()
            .map(|item| item.label)
            .collect();

        assert!(labels.is_empty());
        assert!(!labels.iter().any(|label| label == "Missing"));
    }

    #[test]
    fn enum_variant_completions_include_payload_detail() {
        let source = r"enum Color {
    Blue;
    Point { x: i32; y: i32;  }
    Rgb(u8, u8, u8);
}

fn example() {
    let color = Color. /*cursor*/ Blue;
}
";
        let tc = type_check(&source.replace(CURSOR, ""));
        let items = items_at_cursor(source, Some(&tc));

        assert_eq!(
            items
                .iter()
                .find(|item| item.label == "Blue")
                .unwrap()
                .detail,
            None
        );
        assert_eq!(
            items
                .iter()
                .find(|item| item.label == "Point")
                .unwrap()
                .detail,
            Some("{ x: i32, y: i32 }".to_string())
        );
        assert_eq!(
            items
                .iter()
                .find(|item| item.label == "Rgb")
                .unwrap()
                .detail,
            Some("(u8, u8, u8)".to_string())
        );
    }

    #[test]
    fn sibling_impl_method_params_do_not_leak() {
        let labels = labels_at_cursor(
            r"type Box {}

impl Box {
    fn a(x: i32) {}
    fn b(y: i32) {
        /*cursor*/
        y
    }
}",
        );

        assert!(labels.iter().any(|label| label == "y"));
        assert!(!labels.iter().any(|label| label == "x"));
    }

    #[test]
    fn own_impl_method_params_are_suggested() {
        let labels = labels_at_cursor(
            r"type Box {}

impl Box {
    fn a(x: i32) {}
    fn b(y: i32) {
        /*cursor*/
        y
    }
}",
        );

        assert!(labels.iter().any(|label| label == "y"));
    }

    #[test]
    fn sibling_actor_method_params_do_not_leak() {
        let labels = labels_at_cursor(
            r"actor Worker {
    fn a(x: i32) {}
    fn b(y: i32) {
        /*cursor*/
        y
    }
}",
        );

        assert!(labels.iter().any(|label| label == "y"));
        assert!(!labels.iter().any(|label| label == "x"));
    }

    #[test]
    fn sibling_receive_fn_params_do_not_leak() {
        let labels = labels_at_cursor(
            r"actor Worker {
    receive fn a(x: i32) {}
    receive fn b(y: i32) {
        /*cursor*/
        y
    }
}",
        );

        assert!(labels.iter().any(|label| label == "y"));
        assert!(!labels.iter().any(|label| label == "x"));
    }

    #[test]
    fn sibling_trait_method_params_do_not_leak() {
        let labels = labels_at_cursor(
            r"trait Greeter {
    fn a(x: i32) {}
    fn b(y: i32) {
        /*cursor*/
        y
    }
}",
        );

        assert!(labels.iter().any(|label| label == "y"));
        assert!(!labels.iter().any(|label| label == "x"));
    }

    #[test]
    fn spawn_completions_fall_through_when_no_actors() {
        // With no actors or supervisors, spawn completions return None and
        // fall back to general completions.
        let items = items_at_cursor(
            r"fn example() {
    let x = spawn /*cursor*/ id;
}",
            None,
        );

        assert!(
            items.len() > 5,
            "should fall through to keyword/snippet completions when no actors exist, got {} items",
            items.len()
        );
    }

    // ── Span-parity: tail-promoted if/if-let branch blocks ───────────────────
    //
    // A tail-promoted `Stmt::If`/`Stmt::IfLet` wraps its branch blocks in
    // `Expr::Block` nodes with empty spans, because `Stmt::If` does not store
    // block spans. `span_contains_offset` treats an empty span as containing
    // every offset, so completions walk both branches regardless of cursor,
    // as `collect_locals_from_stmt` does for a non-promoted `Stmt::If`.

    #[test]
    fn completions_inside_tail_promoted_if_then_branch_include_outer_locals() {
        let labels = labels_at_cursor(
            r"fn example(cond: bool) {
    let outer = 1;
    if cond {
        let inner = 2;
        /*cursor*/
        inner
    } else {
        0
    }
}",
        );
        assert!(
            labels.iter().any(|l| l == "outer"),
            "outer local must be visible inside tail-promoted if then-branch; got: {labels:?}",
        );
    }

    #[test]
    fn completions_inside_tail_promoted_if_else_branch_include_outer_locals() {
        let labels = labels_at_cursor(
            r"fn example(cond: bool) {
    let outer = 1;
    if cond {
        0
    } else {
        let inner = 2;
        /*cursor*/
        inner
    }
}",
        );
        assert!(
            labels.iter().any(|l| l == "outer"),
            "outer local must be visible inside tail-promoted if else-branch; got: {labels:?}",
        );
    }

    #[test]
    fn regex_completions_distinguish_the_binding_from_its_fields() {
        let source = r#"fn f(s: string) -> string {
    match s { re"(?P<first>a)(?P<last>b)?" as m if /*cursor*/m.first == "a" => m.first, _ => "" }
}"#;
        let locals = labels_at_cursor(source);
        assert!(locals.iter().any(|label| label == "m"), "{locals:?}");
        assert!(!locals
            .iter()
            .any(|label| label == "first" || label == "last"));
        let source = source.replace("/*cursor*/m.", "m./*cursor*/");
        let tc = type_check(&source.replace(CURSOR, ""));
        let fields = items_at_cursor(&source, Some(&tc));
        for name in ["first", "last"] {
            assert!(fields.iter().any(|field| field.label == name), "{fields:?}");
        }
    }

    #[test]
    fn record_field_dot_completions_are_listed_by_label() {
        // Fields live in a hash table; the response must not follow its order.
        let fields: Vec<String> = (0..12)
            .map(|index| format!("field_{index:02}: i64;"))
            .collect();
        let inits: Vec<String> = (0..12)
            .map(|index| format!("field_{index:02}: 0"))
            .collect();
        let source = format!(
            "type Wide {{ {} }}\nfn main() {{\n    let wide = Wide {{ {} }};\n    let _ = wide./*cursor*/field_00;\n}}\n",
            fields.join(" "),
            inits.join(", ")
        );
        let tc = type_check(&source.replace(CURSOR, ""));
        let labels: Vec<String> = items_at_cursor(&source, Some(&tc))
            .into_iter()
            .map(|item| item.label)
            .filter(|label| label.starts_with("field_"))
            .collect();
        let expected: Vec<String> = (0..12).map(|index| format!("field_{index:02}")).collect();
        assert_eq!(labels, expected);
    }

    #[test]
    fn actor_handle_dot_completions_include_receive_handler_and_exclude_internal_fields() {
        // Dot-completing on a `Counter` actor handle must offer the actor's
        // declared receive handler (`increment`) and must NOT leak the actor's
        // internal struct fields (`count`).
        //
        // `tell` is covered by the stdlib-loaded hew-lsp integration test.
        let source = r"actor Counter {
    let count: i64;
    receive fn increment(n: i64) {
        count = count + n;
    }
}

fn main() {
    let c = spawn Counter { count: 0 };
    c. /*cursor*/ increment(1);
}
";
        let tc = type_check(&source.replace(CURSOR, ""));
        let items = items_at_cursor(source, Some(&tc));
        let labels: Vec<&str> = items.iter().map(|i| i.label.as_str()).collect();
        assert!(
            labels.contains(&"increment"),
            "expected receive handler `increment` in actor-handle completions; got: {labels:?}"
        );
        assert!(
            !labels.contains(&"count"),
            "internal actor field `count` must not appear in handle completions; got: {labels:?}"
        );
    }

    #[test]
    fn rejected_completion_offers_recovery_without_exposing_payload_fields() {
        let source = r#"actor Worker {
    receive fn echo(value: string) -> string {
        value
    }
}

fn main() {
    let worker = policy(spawn Worker, on_full: .Reject);
    let result = worker.echo("hello");
    match result {
        .Err(ActorError.Rejected(failure)) => {
            let _ = failure.message. /*cursor*/ retry();
        }
        _ => {}
    }
}
"#;
        let tc = type_check(&source.replace(CURSOR, ""));
        assert!(tc.errors.is_empty(), "{:?}", tc.errors);
        let items = items_at_cursor(source, Some(&tc));
        let labels: Vec<_> = items.iter().map(|item| item.label.as_str()).collect();
        assert!(
            labels.contains(&"retry") && labels.contains(&"to"),
            "{labels:?}"
        );
        assert!(
            !labels.contains(&"payload") && !labels.contains(&"target"),
            "{labels:?}"
        );
        assert!(items.iter().all(|item| item
            .detail
            .as_ref()
            .is_some_and(|detail| detail.contains("Result<string"))));
    }

    #[test]
    fn rejected_tell_offers_recovery_with_the_checker_signatures() {
        let source = r#"actor Sink {
    mailbox { capacity: 1; overflow: fail; }
    receive fn take(payload: string) {}
}

fn fill(me: Sink) {
    let inbox = mailbox(me, on_full: .Reject);
    match inbox.take("one") {
        .Err(ActorError.Rejected(rejected)) => {
            let _ = rejected.message. /*cursor*/ retry();
        }
        _ => {}
    }
}
"#;
        let tc = type_check(&source.replace(CURSOR, ""));
        assert!(tc.errors.is_empty(), "{:?}", tc.errors);
        let items = items_at_cursor(source, Some(&tc));
        let detail = |label: &str| {
            items
                .iter()
                .find(|item| item.label == label)
                .and_then(|item| item.detail.clone())
                .unwrap_or_else(|| panic!("`{label}` should be offered; got {items:?}"))
        };
        assert!(detail("retry").starts_with("fn retry() -> Result<Delivery"));
        assert!(detail("to").starts_with("fn to(actor: Sink) -> Result<Delivery"));
        let to = items.iter().find(|item| item.label == "to").unwrap();
        assert!(to.insert_text_is_snippet);
        assert_eq!(to.insert_text.as_deref(), Some("to(${1:actor})"));
    }

    fn detail_of(items: &[CompletionItem], label: &str) -> String {
        items
            .iter()
            .find(|item| item.label == label)
            .and_then(|item| item.detail.clone())
            .unwrap_or_else(|| panic!("`{label}` should be offered; got {items:?}"))
    }

    /// Before a destination is written, a request's `to` accepts any actor
    /// with a compatible handler, so its signature names no destination.
    #[test]
    fn an_unwritten_request_redirect_leaves_the_destination_open() {
        let source = r#"actor Worker { receive fn echo(value: string) -> string { value } }
fn main() {
    let worker = policy(spawn Worker, on_full: .Reject);
    match worker.echo("owned") {
        .Err(ActorError.Rejected(failure)) => {
            let _ = failure./*cursor*/reason;
        }
        _ => {}
    }
}
"#;
        let tc = type_check(&source.replace(CURSOR, ""));
        assert!(tc.errors.is_empty(), "{:?}", tc.errors);
        let items = items_at_cursor(source, Some(&tc));
        // Both signatures show the source spelling for the sealed request.
        assert_eq!(
            detail_of(&items, "to"),
            "fn to(actor: _) -> Result<string, ActorError<Never, _>>"
        );
        assert_eq!(
            detail_of(&items, "retry"),
            "fn retry() -> Result<string, ActorError<Never, _>>"
        );
    }

    /// A written `.to(actor)` shows the checker's signature for that
    /// destination: another actor with a compatible handler, or a mailbox
    /// view whose policy the resubmission takes.
    #[test]
    fn written_recovery_calls_show_the_checked_destination() {
        let request = r#"actor Worker { receive fn echo(value: string) -> string { value } }
actor Spare { receive fn echo(value: string) -> string { value } }
fn main() {
    let worker = policy(spawn Worker, on_full: .Reject);
    let spare = spawn Spare;
    match worker.echo("owned") {
        .Err(ActorError.Rejected(failure)) => {
            let _ = failure./*cursor*/to(spare);
        }
        _ => {}
    }
}
"#;
        let tc = type_check(&request.replace(CURSOR, ""));
        assert!(tc.errors.is_empty(), "{:?}", tc.errors);
        let items = items_at_cursor(request, Some(&tc));
        let to = detail_of(&items, "to");
        assert!(to.starts_with("fn to(actor: Spare) -> "), "{to}");
        assert!(to.contains("Spare") && !to.contains("Worker"), "{to}");

        let message = r#"actor Worker { receive fn process(value: string) {} }
fn main() {
    let worker = mailbox(spawn Worker, on_full: .Reject);
    let backup = mailbox(spawn Worker);
    match worker.process("work") {
        .Err(ActorError.Rejected(rejected)) => {
            let _ = rejected.message./*cursor*/to(backup);
        }
        _ => {}
    }
}
"#;
        let tc = type_check(&message.replace(CURSOR, ""));
        assert!(tc.errors.is_empty(), "{:?}", tc.errors);
        let items = items_at_cursor(message, Some(&tc));
        let to = detail_of(&items, "to");
        assert!(
            to.contains("DeclaredSend") && !to.contains("RejectSend"),
            "{to}"
        );
        // The returned message is sealed: no addressing or payload fields.
        let labels: Vec<_> = items.iter().map(|item| item.label.as_str()).collect();
        for sealed in ["payload", "target", "message_id"] {
            assert!(!labels.contains(&sealed), "{labels:?}");
        }
    }

    /// A generic record's fields read at the receiver's type arguments.
    #[test]
    fn send_failure_fields_show_the_instantiated_message() {
        let source = r#"actor Worker { receive fn process(value: string) {} }
fn main() {
    let worker = mailbox(spawn Worker, on_full: .Reject);
    match worker.process("work") {
        .Err(ActorError.Rejected(rejected)) => {
            let _ = rejected./*cursor*/reason;
        }
        _ => {}
    }
}
"#;
        let tc = type_check(&source.replace(CURSOR, ""));
        assert!(tc.errors.is_empty(), "{:?}", tc.errors);
        let items = items_at_cursor(source, Some(&tc));
        let message = detail_of(&items, "message");
        assert!(message.contains("RejectSend"), "{message}");
    }

    /// A local declared INSIDE the tail-promoted then-branch must be visible at
    /// the cursor: the empty wrapper span contains every offset, so
    /// `collect_locals_from_expr` descends into it.
    #[test]
    fn completions_inside_tail_promoted_if_branch_see_locals_declared_in_branch() {
        let labels = labels_at_cursor(
            r"fn example(cond: bool) {
    if cond {
        let inner = 2;
        /*cursor*/
        inner
    } else { 0 }
}",
        );
        assert!(
            labels.iter().any(|l| l == "inner"),
            "local declared inside tail-promoted then-branch must be visible at cursor; got: {labels:?}",
        );
    }

    #[test]
    fn fn_completion_carries_doc_comment() {
        // A function with a doc comment must surface that comment on the
        // completion item's `documentation` field so editors can display it.
        let source = "/// Computes the sum of two integers.\nfn add(x: i64, y: i64) -> i64 { x + y }\nfn main() { /*cursor*/ }";
        let tc = type_check(&source.replace(CURSOR, ""));
        let items = items_at_cursor(source, Some(&tc));
        let add = items
            .iter()
            .find(|item| item.label == "add")
            .expect("completion for `add` not found");
        assert_eq!(
            add.documentation.as_deref(),
            Some("Computes the sum of two integers."),
            "completion item should carry the doc comment; got: {:?}",
            add.documentation
        );
    }

    #[test]
    fn fn_completion_without_doc_comment_has_none_documentation() {
        // A function with no doc comment must yield `None` for `documentation`
        // rather than an empty string.
        let source = r"fn bare(x: i64) -> i64 { x }
fn main() { /*cursor*/ }";
        let tc = type_check(&source.replace(CURSOR, ""));
        let items = items_at_cursor(source, Some(&tc));
        let bare = items
            .iter()
            .find(|item| item.label == "bare")
            .expect("completion for `bare` not found");
        assert_eq!(
            bare.documentation, None,
            "function without doc comment must have None documentation"
        );
    }

    #[test]
    fn complete_handles_mid_utf8_and_out_of_range_offsets() {
        for source in [
            "fn main() { let s = \"café — 🦀\"; }",
            "fn main() { let _ = \"🦀\" is ",
            "fn main() { spawn \"é\" }",
        ] {
            let pr = hew_parser::parse(source);
            let tc =
                hew_types::Checker::new(hew_types::module_registry::ModuleRegistry::new(vec![]))
                    .check_program(&pr.program);
            for offset in 0..=source.len() + 5 {
                let _ = complete(source, &pr, Some(&tc), offset);
            }
        }
    }

    /// The labels offered at `|` in `source`, in the order an editor lists them.
    fn offered(source: &str) -> Vec<String> {
        let at = source.find('|').expect("the source has a cursor");
        let text = source.replacen('|', "", 1);
        let parsed = hew_parser::parse(&text);
        let output =
            hew_types::Checker::new(hew_types::module_registry::ModuleRegistry::new(vec![]))
                .check_program(&parsed.program);
        let mut items = complete(&text, &parsed, Some(&output), at);
        items.sort_by_key(|item| item.sort_text.clone().unwrap_or_else(|| item.label.clone()));
        items.into_iter().map(|item| item.label).collect()
    }

    const PAINT: &str = "enum Shade { Dark; Light(i64); }
type Wall { shade: Shade; width: i64; }
fn paint(shade: Shade, coats: i64) {}
";

    #[test]
    fn a_half_typed_member_gets_the_members_of_what_precedes_the_dot() {
        let source = format!("{PAINT}fn show(wall: Wall) {{ let w = wall.wi|; }}");
        assert_eq!(offered(&source), ["shade", "width"]);
        let source = format!("{PAINT}fn show() {{ let s = Shade.Da|; }}");
        assert_eq!(offered(&source), ["Dark", "Light"]);
    }

    #[test]
    fn a_leading_dot_gets_the_variants_of_the_expected_enum() {
        for body in [
            "paint(.|)",
            "paint(coats: 1, shade: .|)",
            "let shade: Shade = .Li|;",
            "let wall = Wall { shade: .|, width: 1 };",
            "let same = wall.shade == .Da|;",
            "let same = wall.shade == .|;",
            "let same = wall.shade != .|\n let next = 1;",
            "if wall.shade == .| { }",
            "if wall.width == 1 && wall.shade == .| { }",
            "return .|;",
        ] {
            let source = format!("{PAINT}fn show(wall: Wall) -> Shade {{ {body} }}");
            assert_eq!(offered(&source), ["Dark", "Light"], "{body}");
        }
        let source = "fn find() -> Option<i64> { return .|; }";
        assert_eq!(offered(source), ["None", "Some"]);
        // No enum is expected, and nothing else can follow the dot.
        assert_eq!(offered("fn main() { let x = .|; }"), [""; 0]);
    }

    #[test]
    fn a_type_position_offers_types_alone() {
        for source in [
            "fn show(wall: |) {}",
            "fn show<T>(count: i64, wall: Wa|) {}",
            "fn show() -> | {}",
            "type House { front: | }",
            "fn show() { let wall: |; }",
        ] {
            let labels = offered(&format!("{PAINT}{source}"));
            let named = labels
                .iter()
                .take(3)
                .filter(|label| ["Shade", "Wall"].contains(&label.as_str()));
            assert_eq!(named.count(), 2, "{source}: {labels:?}");
            assert!(labels.iter().any(|label| label == "i64"), "{source}");
            assert!(
                !labels
                    .iter()
                    .any(|label| label == "paint" || label == "for"),
                "{source}"
            );
        }
        let value = offered(&format!("{PAINT}fn show() {{ paint(coats: |) }}"));
        assert!(value.iter().any(|label| label == "paint"));
    }

    #[test]
    fn names_nearest_the_cursor_come_first() {
        let labels = offered(&format!("{PAINT}fn show(wall: Wall) {{ let tone = 1; | }}"));
        assert_eq!(
            labels[..6],
            ["tone", "wall", "Shade", "Wall", "paint", "show"],
            "{labels:?}"
        );
        let place = |label: &str| labels.iter().position(|found| found == label).unwrap();
        assert!(place("show") < place("println") && place("println") < place("for"));
    }
}
