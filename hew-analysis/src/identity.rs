//! Editor queries over the checker's published source resolutions.
//!
//! A [`hew_types::check::SpanKey`] includes the source module index.
//! Equal byte offsets in different files therefore never name the same
//! occurrence, and declaration identity comes from the checker rather than
//! from a rendered name.

use std::collections::BTreeSet;

use hew_parser::ast::{FnDecl, Item, Param, RecordKind, Symbol, TraitItem, TypeBodyItem};
use hew_parser::ParseResult;
use hew_types::check::scope::{Binding, Resolution};
use hew_types::check::{FnSig, SpanKey};
use hew_types::TypeCheckOutput;
use hew_types::{DeclarationKind, DeclarationOccurrence, DefId};
use std::path::PathBuf;

use crate::OffsetSpan;

/// Recover source identities even when imports or types produce diagnostics.
#[must_use]
pub fn source_identities(parsed: &ParseResult) -> TypeCheckOutput {
    let mut checker =
        hew_types::Checker::new(hew_types::module_registry::ModuleRegistry::new(Vec::new()));
    checker.check_program(&parsed.program)
}

/// Re-key the checker facts so the open document's own file is index 0.
///
/// Analysis queries read the open buffer's spans at index 0. For a file of an
/// assembled directory module, swap its spans with the root's and keep the
/// original file index for queries over import bindings.
pub fn focus_file(output: &mut TypeCheckOutput, file: u32) {
    if file == 0 {
        return;
    }
    output.focused_file_index = file;
    output.focused_file = output
        .file_span_indices
        .file_path(file)
        .and_then(|path| output.defs.module_for_source(path));
    let swap = |key: &mut SpanKey| {
        if key.module_idx == file {
            key.module_idx = 0;
        } else if key.module_idx == 0 {
            key.module_idx = file;
        }
    };
    output.expr_types = std::mem::take(&mut output.expr_types)
        .into_iter()
        .map(|(mut key, ty)| {
            swap(&mut key);
            (key, ty)
        })
        .collect();
    output.for_loop_plans = std::mem::take(&mut output.for_loop_plans)
        .into_iter()
        .map(|(mut key, plan)| {
            swap(&mut key);
            (key, plan)
        })
        .collect();
    output.resolved_annotation_types = std::mem::take(&mut output.resolved_annotation_types)
        .into_iter()
        .map(|(mut key, ty)| {
            swap(&mut key);
            (key, ty)
        })
        .collect();
    output.input_references = std::mem::take(&mut output.input_references)
        .into_iter()
        .map(|(mut key, input)| {
            swap(&mut key);
            (key, input)
        })
        .collect();
    output.resolutions = std::mem::take(&mut output.resolutions)
        .into_iter()
        .map(|(mut key, resolution)| {
            swap(&mut key);
            (key, resolution)
        })
        .collect();
    output.argument_labels = std::mem::take(&mut output.argument_labels)
        .into_iter()
        .map(|(mut key, parameter)| {
            swap(&mut key);
            (key, parameter)
        })
        .collect();
    output.shorthand_field_labels = std::mem::take(&mut output.shorthand_field_labels)
        .into_iter()
        .map(|(mut key, field)| {
            swap(&mut key);
            (key, field)
        })
        .collect();
}

/// An offset on a boundary belongs to the segment on its left, as it does in
/// the parser's source spans. If malformed or synthesized spans overlap, the
/// narrowest segment wins so an inner member is preferred over its container.
#[must_use]
pub fn resolution_at(
    output: &TypeCheckOutput,
    module_idx: u32,
    offset: usize,
) -> Option<(OffsetSpan, Resolution)> {
    output
        .resolutions
        .iter()
        .filter(|(key, _)| {
            key.module_idx == module_idx
                && key.start < key.end
                && key.start <= offset
                && offset <= key.end
        })
        .min_by_key(|(key, _)| (key.end - key.start, key.start, key.end))
        .map(|(key, resolution)| (span_of(key), *resolution))
}

/// What the checker resolved a written callee to.
pub(crate) fn resolved_callee(
    output: &TypeCheckOutput,
    start: usize,
    end: usize,
) -> Option<Resolution> {
    let (span, resolution) = resolution_at(output, 0, end.checked_sub(1)?)?;
    (start <= span.start && span.end <= end).then_some(resolution)
}

/// The signature of the declaration a resolved callee names.
pub(crate) fn declaration_signature(
    output: &TypeCheckOutput,
    resolution: Resolution,
) -> Option<&FnSig> {
    let (Resolution::Def(id) | Resolution::Member(id)) = resolution else {
        return None;
    };
    output.sigs().of(output.defs.callable(id))
}

/// The signature of a callee the checker resolved to no declaration. A value
/// has none. A name it recorded nothing for, as in a statement that does not
/// parse, is the method of the actor around it before the file's callable of
/// that spelling.
pub(crate) fn lexical_signature<'a>(
    output: &'a TypeCheckOutput,
    resolved: Option<Resolution>,
    spelling: &str,
    offset: usize,
) -> Option<&'a FnSig> {
    if let Some(Resolution::Local(_) | Resolution::Field(..) | Resolution::Param(_)) = resolved {
        return None;
    }
    enclosing_actor_method(output, spelling, offset)
        .and_then(|method| output.sigs().of(method))
        .or_else(|| output.visible_callable_signature(spelling))
}

/// The method a bare name denotes in the bodies of the actor around `offset`.
fn enclosing_actor_method(
    output: &TypeCheckOutput,
    spelling: &str,
    offset: usize,
) -> Option<DefId> {
    let name = Symbol::intern(spelling);
    let file = output.viewed_source();
    output
        .defs
        .ids()
        .filter(|id| output.defs.kind(*id) == DeclarationKind::Actor)
        .find(|id| {
            output.defs.site(*id).is_some_and(|site| {
                site.module() == file && site.span().start <= offset && offset < site.span().end
            })
        })
        .and_then(|actor| {
            output
                .defs
                .member_of_kind(actor, name, DeclarationKind::ActorMethod)
        })
}

/// Whether a checked source segment is exactly one authored identifier token.
/// Some expression resolutions include trailing punctuation or whitespace.
#[must_use]
pub fn is_identifier_span(source: &str, span: OffsetSpan) -> bool {
    let Some(text) = source.get(span.start..span.end) else {
        return false;
    };
    matches!(hew_lexer::lex_fragment(text).as_slice(), [(word, token)]
        if hew_parser::parser::Parser::is_ident_token(word)
            && token.start == 0
            && token.end == text.len())
}

/// Whether two resolutions name one declaration. A bare call of an actor's
/// method names it as an item and its declaration token as a member.
fn same_declaration(left: Resolution, right: Resolution) -> bool {
    match (left, right) {
        (
            Resolution::Def(left) | Resolution::Member(left),
            Resolution::Def(right) | Resolution::Member(right),
        ) => left == right,
        _ => left == right,
    }
}

/// Whether a resolution names an actor's method. Only the actor's own bodies
/// can, so every reference to it is in the file that declares it.
#[must_use]
pub fn is_actor_method(output: &TypeCheckOutput, resolution: Resolution) -> bool {
    matches!(
        resolution,
        Resolution::Def(id) | Resolution::Member(id)
            if output.defs.kind(id) == DeclarationKind::ActorMethod
    )
}

/// Every resolved source segment in one file that names the same declaration.
///
/// This includes the queried segment if it is present in the checker table.
/// Callers can add the declaration site when requested; they must not collect
/// more occurrences by comparing source spellings.
#[must_use]
pub fn reference_spans(
    output: &TypeCheckOutput,
    module_idx: u32,
    resolution: Resolution,
) -> Vec<OffsetSpan> {
    let mut spans: Vec<_> = output
        .resolutions
        .iter()
        .filter(|(key, value)| {
            key.module_idx == module_idx
                && key.start < key.end
                && same_declaration(**value, resolution)
        })
        .map(|(key, _)| span_of(key))
        .collect();
    spans.sort_by_key(|span| (span.start, span.end));
    spans.dedup();
    spans
}

/// Resolved segments in every source file checked in this compilation.
#[must_use]
pub fn all_reference_spans(
    output: &TypeCheckOutput,
    resolution: Resolution,
) -> Vec<(u32, OffsetSpan)> {
    let mut spans: Vec<_> = output
        .resolutions
        .iter()
        .filter(|(key, value)| key.start < key.end && same_declaration(**value, resolution))
        .map(|(key, _)| (key.module_idx, span_of(key)))
        .collect();
    spans.sort_by_key(|(module, span)| (*module, span.start, span.end));
    spans.dedup();
    spans
}

/// Shorthand initializer labels (`Point { x }`) naming the field `resolution`,
/// in every source file checked in this compilation.
///
/// Each span is the shorthand token, which is also a use of the value binding
/// of the same spelling. A rename of the field keeps that binding by writing
/// the label out (`Point { y: x }`) instead of replacing the token.
#[must_use]
pub fn all_shorthand_label_spans(
    output: &TypeCheckOutput,
    resolution: Resolution,
) -> Vec<(u32, OffsetSpan)> {
    let Resolution::Field(owner, index) = resolution else {
        return Vec::new();
    };
    let mut spans: Vec<_> = output
        .shorthand_field_labels
        .iter()
        .filter(|(key, field)| key.start < key.end && **field == (owner, index))
        .map(|(key, _)| (key.module_idx, span_of(key)))
        .collect();
    spans.sort_by_key(|(module, span)| (*module, span.start, span.end));
    spans.dedup();
    spans
}

/// True when `span` in `module_idx` is a shorthand initializer token: a use
/// of a binding that also labels the field of the same spelling.
#[must_use]
pub fn is_shorthand_label(output: &TypeCheckOutput, module_idx: u32, span: OffsetSpan) -> bool {
    output.shorthand_field_labels.contains_key(&SpanKey {
        start: span.start,
        end: span.end,
        module_idx,
    })
}

/// The declaration that an argument label's callee names, and the name of the
/// parameter the label fills.
#[must_use]
pub fn argument_label_at(
    output: &TypeCheckOutput,
    module_idx: u32,
    offset: usize,
) -> Option<(OffsetSpan, DeclarationTarget, &str)> {
    let (key, (callee, name)) = output.argument_labels.iter().find(|(key, _)| {
        key.module_idx == module_idx && key.start <= offset && offset <= key.end
    })?;
    let target = declaration_target(output, Resolution::Member(*callee))?;
    Some((span_of(key), target, name))
}

/// Locate a parameter's name in the source of the callable `target` selects.
#[must_use]
pub fn parameter_name_span(
    parsed: &ParseResult,
    target: &DeclarationTarget,
    name: &str,
) -> Option<OffsetSpan> {
    let within = target.occurrence.span();
    let ordinal = target.occurrence.ordinal() as usize;
    let (item, _) = parsed
        .program
        .items
        .iter()
        .find(|(_, span)| span.start <= within.start && within.end <= span.end)?;
    let method = |methods: &'_ [FnDecl]| {
        methods
            .iter()
            .position(|method| method.fn_span == within)
            .unwrap_or(ordinal)
    };
    let params: &[Param] = match (target.occurrence.kind(), item) {
        (DeclarationKind::Function, Item::Function(decl)) => &decl.params,
        (DeclarationKind::ExternFunction, Item::ExternBlock(block)) => {
            &block.functions.get(ordinal)?.params
        }
        (DeclarationKind::ImplMethod, Item::Impl(decl)) => {
            &decl.methods.get(method(&decl.methods))?.params
        }
        (DeclarationKind::ActorMethod, Item::Actor(decl)) => {
            &decl.methods.get(method(&decl.methods))?.params
        }
        (DeclarationKind::ActorInit, Item::Actor(decl)) => &decl.init.as_ref()?.params,
        (DeclarationKind::SupervisorBootstrap, Item::Supervisor(decl)) => &decl.params,
        (DeclarationKind::ActorReceive, Item::Actor(decl)) => {
            &decl.receive_fns.get(ordinal)?.params
        }
        (DeclarationKind::TraitMethod, Item::Trait(decl)) => {
            &decl
                .items
                .iter()
                .filter_map(|part| match part {
                    TraitItem::Method(method) => Some(method),
                    TraitItem::AssociatedType { .. } => None,
                })
                .nth(ordinal)?
                .params
        }
        _ => return None,
    };
    params
        .iter()
        .find(|param| param.name.name.as_str() == name)
        .map(|param| OffsetSpan {
            start: param.name_span.start,
            end: param.name_span.end,
        })
}

/// Every parameter that the callables of this file declare.
pub(crate) fn parameters(parsed: &ParseResult) -> Vec<&Param> {
    fn methods(methods: &[FnDecl]) -> Vec<&Param> {
        methods.iter().flat_map(|method| &method.params).collect()
    }
    parsed
        .program
        .items
        .iter()
        .flat_map(|(item, _)| match item {
            Item::Function(decl) => decl.params.iter().collect(),
            Item::ExternBlock(block) => block
                .functions
                .iter()
                .flat_map(|decl| &decl.params)
                .collect(),
            Item::Impl(decl) => methods(&decl.methods),
            Item::Actor(decl) => methods(&decl.methods)
                .into_iter()
                .chain(decl.receive_fns.iter().flat_map(|decl| &decl.params))
                .chain(decl.init.iter().flat_map(|init| &init.params))
                .collect(),
            Item::Supervisor(decl) => decl.params.iter().collect(),
            Item::Trait(decl) => decl
                .items
                .iter()
                .filter_map(|part| match part {
                    TraitItem::Method(method) => Some(&method.params),
                    TraitItem::AssociatedType { .. } => None,
                })
                .flatten()
                .collect(),
            _ => Vec::new(),
        })
        .collect()
}

/// Whether `span` is the name of a parameter that a call can label.
#[must_use]
pub fn is_callable_parameter(parsed: &ParseResult, span: OffsetSpan) -> bool {
    parameters(parsed)
        .iter()
        .any(|param| param.name_span.start == span.start && param.name_span.end == span.end)
}

/// Whether `span` names a parameter that constructs an actor or a supervisor.
#[must_use]
pub fn is_constructor_parameter(parsed: &ParseResult, span: OffsetSpan) -> bool {
    let declares = |params: &[Param]| {
        params
            .iter()
            .any(|param| param.name_span.start == span.start && param.name_span.end == span.end)
    };
    parsed.program.items.iter().any(|(item, _)| match item {
        Item::Actor(decl) => decl.init.iter().any(|init| declares(&init.params)),
        Item::Supervisor(decl) => declares(&decl.params),
        _ => false,
    })
}

/// Whether an actor's state field is declared at `span`.
#[must_use]
pub fn is_state_field(parsed: &ParseResult, span: OffsetSpan) -> bool {
    parsed.program.items.iter().any(|(item, _)| {
        matches!(item, Item::Actor(decl) if decl.fields.iter().any(|field| {
            field.name_span.start == span.start && field.name_span.end == span.end
        }))
    })
}

/// Whether an argument label is a shorthand (`spawn Feed { start }`), which
/// also uses a binding of the same name.
fn labels_a_binding(output: &TypeCheckOutput, label: &SpanKey) -> bool {
    matches!(output.resolutions.get(label), Some(Resolution::Local(_)))
}

/// The argument labels in this file that name a parameter declared at one of
/// `declarations` in the same file.
#[must_use]
pub fn argument_label_spans(
    output: &TypeCheckOutput,
    parsed: &ParseResult,
    declarations: &[OffsetSpan],
) -> Vec<OffsetSpan> {
    output
        .argument_labels
        .iter()
        .filter(|(key, _)| key.module_idx == 0 && !labels_a_binding(output, key))
        .filter(|(_, (callee, name))| {
            declaration_target(output, Resolution::Member(*callee))
                .filter(|target| target.occurrence.module() == output.viewed_source())
                .and_then(|target| parameter_name_span(parsed, &target, name))
                .is_some_and(|parameter| declarations.contains(&parameter))
        })
        .map(|(key, _)| span_of(key))
        .collect()
}

/// Map a field declaration token to the same nominal/index identity used by
/// checked projections and initializer labels. Field declarations are not
/// expressions, so the checker need not duplicate these source tokens in its
/// resolution table.
#[must_use]
pub fn field_declaration_at(
    output: &TypeCheckOutput,
    source: &str,
    parsed: &ParseResult,
    offset: usize,
) -> Option<(OffsetSpan, Resolution)> {
    let (word, _) = crate::util::simple_word_at_offset(source, offset)?;
    for (owner, definition) in &output.type_defs {
        for (index, name) in definition.field_order.iter().enumerate() {
            if *name != word {
                continue;
            }
            let resolution = Resolution::Field(*owner, u32::try_from(index).ok()?);
            let Some(target) = declaration_target(output, resolution) else {
                continue;
            };
            if target.source.is_some() && target.occurrence.module() != output.defs.root_module() {
                continue;
            }
            let Some(span) = declaration_name_span(source, parsed, &target) else {
                continue;
            };
            if span.start <= offset && offset < span.end {
                return Some((span, resolution));
            }
        }
    }
    None
}

/// The checked identity of a declaration token in the root source.
#[must_use]
pub fn declaration_at(
    output: &TypeCheckOutput,
    source: &str,
    parsed: &ParseResult,
    offset: usize,
) -> Option<(OffsetSpan, Resolution)> {
    if let Some(field) = field_declaration_at(output, source, parsed, offset) {
        return Some(field);
    }
    let (word, _) = crate::util::simple_word_at_offset(source, offset)?;
    let named = |id: &DefId| output.defs.name(*id).as_str() == word;
    let declared = |id: DefId, resolution: Resolution| {
        let target = declaration_target(output, resolution)?;
        if target.occurrence.module() != output.defs.root_module() {
            return None;
        }
        let span = declaration_name_span(source, parsed, &target)?;
        (output.defs.site(id).is_some() && span.start <= offset && offset <= span.end)
            .then_some((span, resolution))
    };
    output
        .defs
        .ids()
        .filter(named)
        .find_map(|id| {
            let resolution = match Binding::of_item(&output.defs, id) {
                Some(Binding::Type(owner) | Binding::Actor(owner)) => Resolution::Nominal(owner),
                Some(
                    Binding::Fn(id)
                    | Binding::Const(id)
                    | Binding::Trait(id)
                    | Binding::Predicate(id),
                ) => Resolution::Def(id),
                None if matches!(
                    output.defs.kind(id),
                    DeclarationKind::ActorReceive
                        | DeclarationKind::ActorMethod
                        | DeclarationKind::ImplMethod
                        | DeclarationKind::TraitMethod
                ) =>
                {
                    Resolution::Member(id)
                }
                Some(Binding::Module(_) | Binding::Builtin(_)) | None => return None,
            };
            declared(id, resolution)
        })
        // A handler's message variant is written where the handler is, so the
        // handler comes first.
        .or_else(|| {
            output.defs.ids().filter(named).find_map(|id| {
                if !matches!(
                    output.defs.kind(id),
                    DeclarationKind::Variant | DeclarationKind::MachineState
                ) {
                    return None;
                }
                let owner = hew_types::NominalId::of_declaration(output.defs.owner(id)?);
                let head = hew_types::TypeHead::of_declaration(&output.defs, owner);
                declared(
                    id,
                    Resolution::Variant(head, output.defs.site(id)?.ordinal()),
                )
            })
        })
}

/// The methods of the type that declares `method`.
#[must_use]
pub fn sibling_methods(output: &TypeCheckOutput, method: DefId) -> Option<BTreeSet<String>> {
    let owner = output.defs.owner(method)?;
    let mut names: BTreeSet<String> = output
        .defs
        .members_of_kind(owner, DeclarationKind::ImplMethod)
        .map(|id| output.defs.name(id).to_string())
        .collect();
    if let Some(definition) = output
        .type_defs
        .get(&hew_types::NominalId::of_declaration(owner))
    {
        names.extend(definition.methods.keys().cloned());
    }
    Some(names)
}

/// Whether a type with these `methods` declares every method of the trait that
/// `slot` belongs to: such a type satisfies the trait without an `impl`, and a
/// call through the trait can reach the type's method.
#[must_use]
pub fn can_fill_slot(output: &TypeCheckOutput, methods: &BTreeSet<String>, slot: DefId) -> bool {
    output.defs.owner(slot).is_some_and(|owner| {
        output
            .defs
            .members_of_kind(owner, DeclarationKind::TraitMethod)
            .all(|id| methods.contains(output.defs.name(id).as_str()))
    })
}

/// A checker-owned declaration, with its physical source when available.
/// The caller supplies that source's current parsed text, so unsaved editor
/// buffers take precedence over bytes on disk.
#[derive(Debug, Clone)]
pub struct DeclarationTarget {
    pub source: Option<PathBuf>,
    pub occurrence: DeclarationOccurrence,
    pub name: String,
    pub field_index: Option<u32>,
    /// The authored declaration a generated machine variant stands for.
    pub authored: Option<OffsetSpan>,
}

#[must_use]
pub fn declaration_target(
    output: &TypeCheckOutput,
    resolution: Resolution,
) -> Option<DeclarationTarget> {
    let (id, field_index) = match resolution {
        Resolution::Def(id) | Resolution::Member(id) => (id, None),
        Resolution::Nominal(id) => (id.declaration(), None),
        Resolution::Field(id, index) => (id.declaration(), Some(index)),
        Resolution::Variant(head, index) => {
            let owner = head.declaration(&output.defs)?.declaration();
            let id = [
                hew_types::DeclarationKind::Variant,
                hew_types::DeclarationKind::MachineState,
            ]
            .into_iter()
            .flat_map(|kind| output.defs.members_of_kind(owner, kind))
            .find(|id| {
                output
                    .defs
                    .site(*id)
                    .is_some_and(|site| site.ordinal() == index)
            })?;
            (id, None)
        }
        Resolution::Param(_)
        | Resolution::Local(_)
        | Resolution::Module(_)
        | Resolution::Builtin(_) => return None,
    };
    let occurrence = output.defs.site(id)?;
    let source = occurrence
        .module()
        .and_then(|module| output.defs.module_source(module))
        .map(PathBuf::from);
    let name = if let Some(index) = field_index {
        output
            .type_defs
            .get(&hew_types::NominalId::of_declaration(id))?
            .field_order
            .get(index as usize)?
            .clone()
    } else {
        output.defs.name(id).to_string()
    };
    let authored = output
        .authored_declarations
        .get(&id)
        .map(|span| OffsetSpan {
            start: span.start,
            end: span.end,
        });
    Some(DeclarationTarget {
        source,
        occurrence,
        name,
        field_index,
        authored,
    })
}

/// Locate the exact token within the declaration selected by the checker.
#[must_use]
pub fn declaration_name_span(
    source: &str,
    parsed: &ParseResult,
    target: &DeclarationTarget,
) -> Option<OffsetSpan> {
    if let Some(authored) = &target.authored {
        return find_identifier(source, authored.start..authored.end, &target.name);
    }
    let item_span = target.occurrence.span();
    let (item, enclosing_span) = parsed
        .program
        .items
        .iter()
        .find(|(_, span)| span.start <= item_span.start && item_span.end <= span.end)?;
    let ordinal = target.occurrence.ordinal() as usize;
    let kind = target.occurrence.kind();
    if let Some(index) = target.field_index {
        let field_name = target.name.as_str();
        let range = match item {
            Item::TypeDecl(decl) => {
                let (_, ty) = decl
                    .body
                    .iter()
                    .filter_map(|part| match part {
                        TypeBodyItem::Field { name, ty, .. } => Some((name, ty)),
                        TypeBodyItem::Variant(_) => None,
                    })
                    .nth(index as usize)?;
                enclosing_span.start..ty.1.start
            }
            Item::Record(decl) => {
                let RecordKind::Named(fields) = &decl.kind else {
                    return None;
                };
                let field = fields.get(index as usize)?;
                field.span.start..field.ty.1.start
            }
            Item::Actor(decl) => {
                let field = decl.fields.get(index as usize)?;
                field.span.start..field.ty.1.start
            }
            _ => return None,
        };
        return find_last_identifier(source, range, field_name);
    }
    let range = match (kind, item) {
        (DeclarationKind::Function, Item::Function(decl)) => decl.decl_span.clone(),
        (DeclarationKind::ExternFunction, Item::ExternBlock(block)) => {
            block.functions.get(ordinal)?.span.clone()
        }
        (DeclarationKind::ImplMethod, Item::Impl(decl)) => decl
            .methods
            .iter()
            .find(|method| method.fn_span == item_span)
            .or_else(|| decl.methods.get(ordinal))?
            .decl_span
            .clone(),
        (DeclarationKind::ActorMethod, Item::Actor(decl)) => decl
            .methods
            .iter()
            .find(|method| method.fn_span == item_span)
            .or_else(|| decl.methods.get(ordinal))?
            .decl_span
            .clone(),
        (DeclarationKind::ActorReceive, Item::Actor(decl)) => {
            decl.receive_fns.get(ordinal)?.span.clone()
        }
        (DeclarationKind::TraitMethod, Item::Trait(decl)) => decl
            .items
            .iter()
            .filter_map(|part| match part {
                TraitItem::Method(method) => Some(method),
                TraitItem::AssociatedType { .. } => None,
            })
            .nth(ordinal)?
            .span
            .clone(),
        (DeclarationKind::Variant, Item::TypeDecl(decl)) => decl
            .body
            .iter()
            .filter_map(|part| match part {
                TypeBodyItem::Variant(variant) => Some(variant),
                TypeBodyItem::Field { .. } => None,
            })
            .nth(ordinal)?
            .span
            .clone(),
        _ => item_span,
    };
    find_identifier(source, range, &target.name)
}

/// The first `name` token in `range`. Comments and strings hold no such token.
fn find_identifier(source: &str, range: std::ops::Range<usize>, name: &str) -> Option<OffsetSpan> {
    identifiers(source, range, name).next()
}

fn find_last_identifier(
    source: &str,
    range: std::ops::Range<usize>,
    name: &str,
) -> Option<OffsetSpan> {
    identifiers(source, range, name).last()
}

fn identifiers<'a>(
    source: &'a str,
    range: std::ops::Range<usize>,
    name: &'a str,
) -> impl Iterator<Item = OffsetSpan> + 'a {
    let start = range.start;
    let text = source.get(range).unwrap_or_default();
    hew_lexer::Lexer::new(text)
        .filter(move |(_, span)| text.get(span.start..span.end) == Some(name))
        .map(move |(_, span)| OffsetSpan {
            start: start + span.start,
            end: start + span.end,
        })
}

fn span_of(key: &SpanKey) -> OffsetSpan {
    OffsetSpan {
        start: key.start,
        end: key.end,
    }
}

#[cfg(test)]
mod tests {
    use std::collections::HashMap;

    use hew_types::check::scope::Resolution;
    use hew_types::check::SpanKey;
    use hew_types::BuiltinType;
    use hew_types::TypeCheckOutput;

    use super::{all_reference_spans, reference_spans, resolution_at};

    #[test]
    fn source_resolution_keeps_module_indices_distinct() {
        let left = Resolution::Builtin(BuiltinType::Option);
        let right = Resolution::Builtin(BuiltinType::Result);
        let output = TypeCheckOutput {
            resolutions: HashMap::from([
                (
                    SpanKey {
                        start: 4,
                        end: 8,
                        module_idx: 0,
                    },
                    left,
                ),
                (
                    SpanKey {
                        start: 4,
                        end: 8,
                        module_idx: 1,
                    },
                    right,
                ),
                (
                    SpanKey {
                        start: 14,
                        end: 18,
                        module_idx: 0,
                    },
                    left,
                ),
            ]),
            ..TypeCheckOutput::default()
        };

        assert_eq!(resolution_at(&output, 0, 5).map(|(_, id)| id), Some(left));
        assert_eq!(resolution_at(&output, 1, 5).map(|(_, id)| id), Some(right));
        assert_eq!(reference_spans(&output, 0, left).len(), 2);
        assert_eq!(reference_spans(&output, 1, left).len(), 0);
        assert_eq!(all_reference_spans(&output, left).len(), 2);
        assert_eq!(all_reference_spans(&output, right)[0].0, 1);
    }
}
