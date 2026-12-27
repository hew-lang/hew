use tower_lsp_server::jsonrpc::{Error, ErrorCode, Result};
use tower_lsp_server::ls_types::{
    GotoDefinitionParams, GotoDefinitionResponse, Location, PartialResultParams, Position,
    PrepareRenameResponse, Range, ReferenceParams, RenameParams, TextDocumentIdentifier,
    TextDocumentPositionParams, Uri, WorkDoneProgressParams, WorkspaceEdit,
};

use std::collections::HashSet;

use hew_analysis::OffsetSpan;
use hew_parser::ast::Item;
use hew_types::check::scope::Resolution;
use hew_types::check::SpanKey;

use super::super::unexplained::{identifiers, reference_leaf, tokens, Place};
use super::super::{
    collect_import_items, find_cross_file_definition, find_definition_in_ast,
    find_stdlib_definition, non_empty, offset_range_to_lsp, position_to_offset, word_at_offset,
    DocumentState, HewLanguageServer,
};

fn source_definition_location(
    uri: &tower_lsp_server::ls_types::Uri,
    doc: &DocumentState,
    word: &str,
    offset: usize,
) -> Option<Location> {
    let span = hew_analysis::definition::find_local_binding_definition(
        &doc.source,
        &doc.parse_result,
        word,
        offset,
    )
    .or_else(|| hew_analysis::definition::find_param_definition(&doc.parse_result, word, offset));
    let range = if let Some(span) = span {
        offset_range_to_lsp(&doc.source, &doc.line_offsets, span.start, span.end)
    } else {
        find_definition_in_ast(&doc.source, &doc.line_offsets, &doc.parse_result, word)?
    };
    Some(Location {
        uri: uri.clone(),
        range,
    })
}

pub(crate) fn rename_error_to_jsonrpc(
    err: &hew_analysis::RenameError,
) -> tower_lsp_server::jsonrpc::Error {
    let message: String = match err {
        hew_analysis::RenameError::InvalidIdentifier { message, .. }
        | hew_analysis::RenameError::Builtin { message, .. } => message.clone(),
        hew_analysis::RenameError::Conflicts { conflicts } => {
            let first = conflicts
                .first()
                .map_or_else(|| "rename conflict".to_string(), |c| c.message.clone());
            if conflicts.len() > 1 {
                format!("{first} (+{} more)", conflicts.len() - 1)
            } else {
                first
            }
        }
        hew_analysis::RenameError::Io { path, message } => {
            format!("rename failed: {path}: {message}")
        }
        _ => "rename failed".to_string(),
    };
    Error {
        code: ErrorCode::ServerError(-32803),
        message: message.into(),
        data: None,
    }
}

#[expect(
    clippy::too_many_lines,
    reason = "keeps checked identity and ordered source-location fallbacks in one request"
)]
pub(crate) fn goto_definition(
    server: &HewLanguageServer,
    params: &GotoDefinitionParams,
) -> Option<GotoDefinitionResponse> {
    let uri = &params.text_document_position_params.text_document.uri;
    let position = params.text_document_position_params.position;

    let doc = server.documents.get(uri)?;

    let offset = position_to_offset(&doc.source, &doc.line_offsets, position);
    if let Some((_, input)) = doc
        .type_output
        .as_ref()
        .and_then(|output| output.source_input_at(0, offset))
    {
        use super::super::uri::FileUriExt;
        let uri = tower_lsp_server::ls_types::Uri::from_checked_file_path(&input.path)?;
        return Some(GotoDefinitionResponse::Scalar(Location {
            uri,
            range: Range::default(),
        }));
    }
    if let Some(locations) =
        super::super::navigation::macro_definition_locations(uri, &doc, offset, &server.documents)
    {
        return Some(GotoDefinitionResponse::Array(locations));
    }
    if let Some(location) =
        super::super::navigation::identity_definition_location(uri, &doc, offset, &server.documents)
    {
        return Some(GotoDefinitionResponse::Scalar(location));
    }
    if let Some(output) = &doc.type_output {
        if let Some((_, resolution)) = hew_analysis::identity::resolution_at(output, 0, offset) {
            let authored_declaration = match resolution {
                Resolution::Def(id) | Resolution::Member(id) => output.defs.site(id).is_some(),
                Resolution::Nominal(id) => output.defs.site(id.declaration()).is_some(),
                Resolution::Variant(head, _) => head
                    .declaration(&output.defs)
                    .is_some_and(|id| output.defs.site(id.declaration()).is_some()),
                Resolution::Local(_) | Resolution::Field(_, _) => true,
                Resolution::Param(_) | Resolution::Module(_) | Resolution::Builtin(_) => false,
            };
            if authored_declaration {
                // The checker made a positive identity claim. A missing source
                // location is a mapping gap, not permission to pick a namesake.
                return None;
            }
        }
    }
    let word = word_at_offset(&doc.source, offset)?;

    // The same `self` marker may occur in several selections. Only the
    // declaration under the cursor identifies the target module.
    if word == "self" {
        for (import, span) in collect_import_items(&doc.parse_result) {
            if !span.contains(&offset) {
                continue;
            }
            if import
                .spec
                .as_ref()
                .is_some_and(hew_parser::ast::ImportSpec::has_module_marker)
            {
                let qualifier = import.module_binding()?;
                drop(doc);
                let (uri, range) = find_cross_file_definition(
                    uri,
                    &[import],
                    qualifier.name.as_str(),
                    &server.documents,
                    &server.extra_pkg_paths,
                )?;
                return Some(GotoDefinitionResponse::Scalar(Location { uri, range }));
            }
        }
    }

    if let Some(location) = source_definition_location(uri, &doc, &word, offset) {
        return Some(GotoDefinitionResponse::Scalar(location));
    }

    if let Some(method) = word.rsplit('.').next() {
        if method != word {
            if let Some(range) =
                find_definition_in_ast(&doc.source, &doc.line_offsets, &doc.parse_result, method)
            {
                return Some(GotoDefinitionResponse::Scalar(Location {
                    uri: uri.clone(),
                    range,
                }));
            }
        }
    }

    let imports: Vec<hew_parser::ast::ImportDecl> = collect_import_items(&doc.parse_result)
        .into_iter()
        .map(|(import, _)| import)
        .collect();

    // Compute before dropping doc: locals and params are fully resolved in the
    // current file; the stdlib workspace fallback must not redirect goto-def on
    // them to an unrelated top-level definition in another file.
    let is_local_or_param = hew_analysis::definition::find_local_binding_definition(
        &doc.source,
        &doc.parse_result,
        &word,
        offset,
    )
    .is_some()
        || hew_analysis::definition::find_param_definition(&doc.parse_result, &word, offset)
            .is_some();
    drop(doc);

    if let Some((target_uri, range)) = find_cross_file_definition(
        uri,
        &imports,
        &word,
        &server.documents,
        &server.extra_pkg_paths,
    ) {
        return Some(GotoDefinitionResponse::Scalar(Location {
            uri: target_uri,
            range,
        }));
    }

    if let Some((prefix, _)) = word.split_once('.') {
        if let Some((target_uri, range)) = find_cross_file_definition(
            uri,
            &imports,
            prefix,
            &server.documents,
            &server.extra_pkg_paths,
        ) {
            return Some(GotoDefinitionResponse::Scalar(Location {
                uri: target_uri,
                range,
            }));
        }
    }

    // Fallback: search the whole workspace for a definition.  This catches
    // stdlib builtins (e.g. `println`) that are always in scope but never
    // explicitly imported, so the import-gated paths above will not find them.
    // Skip for locally-bound names and params: those are resolved in-file and
    // must not jump to an unrelated top-level definition in another file.
    if !is_local_or_param {
        if let Some((target_uri, range)) = find_stdlib_definition(
            uri,
            &imports,
            &word,
            &server.documents,
            &server.workspace_index,
        ) {
            return Some(GotoDefinitionResponse::Scalar(Location {
                uri: target_uri,
                range,
            }));
        }
    }

    None
}

pub(crate) fn references(
    server: &HewLanguageServer,
    params: &ReferenceParams,
) -> Option<Vec<Location>> {
    let Uses {
        mut references,
        guesses,
        ..
    } = uses(server, params)?;
    references.extend(guesses);
    super::super::navigation::sort_and_dedup_locations(&mut references);
    non_empty(references)
}

/// What a search for the uses of a name found.
#[derive(Default)]
pub(crate) struct Uses {
    pub(crate) references: Vec<Location>,
    /// Identifiers the checker did not explain, which a search by name takes
    /// to the same declaration.
    pub(crate) guesses: Vec<Location>,
    /// The other identifiers that can be uses for all the checker knows.
    pub(crate) unresolved: Vec<Location>,
}

/// Find the uses of what a position names in the analyzed documents.
pub(crate) fn uses(server: &HewLanguageServer, params: &ReferenceParams) -> Option<Uses> {
    let uri = &params.text_document_position.text_document.uri;
    let position = params.text_document_position.position;

    let doc = server.documents.get(uri)?;

    let offset = position_to_offset(&doc.source, &doc.line_offsets, position);
    let include_declaration = params.context.include_declaration;
    let references = super::super::build_reference_locations(
        uri,
        &doc,
        offset,
        include_declaration,
        &server.documents,
        &server.workspace_index,
    );
    drop(doc);
    let declaration = sole_definition(server, uri, position);
    let mut found = Uses {
        references,
        ..Uses::default()
    };
    find_by_name(server, uri, position, declaration.as_ref(), &mut found);
    if let Some(declaration) = declaration {
        if include_declaration {
            found.references.push(declaration);
        } else {
            found.references.retain(|location| *location != declaration);
        }
    }
    super::super::navigation::sort_and_dedup_locations(&mut found.references);
    Some(found)
}

/// The one declaration that go-to-definition gives for a position. A position
/// that only leads to a file, such as an import path, has none.
fn sole_definition(server: &HewLanguageServer, uri: &Uri, position: Position) -> Option<Location> {
    let answer = goto_definition(
        server,
        &GotoDefinitionParams {
            text_document_position_params: TextDocumentPositionParams {
                text_document: TextDocumentIdentifier { uri: uri.clone() },
                position,
            },
            work_done_progress_params: WorkDoneProgressParams::default(),
            partial_result_params: PartialResultParams::default(),
        },
    )?;
    match answer {
        GotoDefinitionResponse::Scalar(location) if location.range != Range::default() => {
            Some(location)
        }
        _ => None,
    }
}

/// The names a use of what a position names can have: as written there, as
/// declared, and for a parameter `_depth` the label `depth`.
pub(crate) fn spellings(
    server: &HewLanguageServer,
    uri: &Uri,
    position: Position,
    declaration: Option<&Location>,
) -> Vec<String> {
    let mut names = Vec::new();
    for (uri, position) in std::iter::once((uri, position))
        .chain(declaration.map(|location| (&location.uri, location.range.start)))
    {
        let Some(name) = server.documents.get(uri).and_then(|doc| {
            let offset = position_to_offset(&doc.source, &doc.line_offsets, position);
            hew_analysis::util::simple_word_at_offset(&doc.source, offset).map(|(name, _)| name)
        }) else {
            continue;
        };
        let label = name.strip_prefix('_').map(str::to_string);
        names.extend(label.filter(|label| !label.is_empty()));
        names.push(name);
    }
    names.sort();
    names.dedup();
    names
}

/// The item that declares a local, and whether calls can label the local.
struct LocalScope {
    uri: Uri,
    item: std::ops::Range<usize>,
    labelled: bool,
}

fn local_scope(
    server: &HewLanguageServer,
    uri: &Uri,
    position: Position,
    declaration: &Location,
) -> Option<LocalScope> {
    let is_local = server.documents.get(uri).is_some_and(|doc| {
        let offset = position_to_offset(&doc.source, &doc.line_offsets, position);
        doc.type_output.as_ref().is_some_and(|output| {
            matches!(
                hew_analysis::identity::resolution_at(output, 0, offset),
                Some((_, Resolution::Local(_) | Resolution::Param(_)))
            )
        })
    });
    let doc = server.documents.get(&declaration.uri)?;
    let at = |position| position_to_offset(&doc.source, &doc.line_offsets, position);
    let name = OffsetSpan {
        start: at(declaration.range.start),
        end: at(declaration.range.end),
    };
    let labelled = hew_analysis::identity::is_callable_parameter(&doc.parse_result, name);
    if !is_local && !labelled {
        return None;
    }
    let item = doc
        .parse_result
        .program
        .items
        .iter()
        .map(|(_, span)| span.clone())
        .find(|span| span.start <= name.start && name.end <= span.end)?;
    Some(LocalScope {
        uri: declaration.uri.clone(),
        item,
        labelled,
    })
}

/// Sort every identifier in the analyzed documents that is spelled like the
/// name at a position. Each document is checked on its own, so the
/// declaration's place in its file is the identity that they share. This is
/// what finds qualified calls and methods used from another file.
fn find_by_name(
    server: &HewLanguageServer,
    uri: &Uri,
    position: Position,
    declaration: Option<&Location>,
    found: &mut Uses,
) {
    let names = spellings(server, uri, position, declaration);
    let local = declaration.and_then(|declaration| local_scope(server, uri, position, declaration));
    let candidates: Vec<(Location, Option<Place>)> = server
        .documents
        .iter()
        .filter(|doc| names.iter().any(|name| doc.source.contains(name)))
        .flat_map(|doc| {
            let tokens = tokens(&doc.source);
            let output = doc.type_output.as_ref();
            let resolved: HashSet<usize> = output
                .into_iter()
                .flat_map(|output| {
                    output
                        .resolutions
                        .keys()
                        .chain(output.argument_labels.keys())
                        .chain(output.shorthand_field_labels.keys())
                })
                .filter(|key| key.module_idx == 0)
                .filter_map(|key| {
                    let whole = OffsetSpan {
                        start: key.start,
                        end: key.end,
                    };
                    reference_leaf(&tokens, whole).map(|leaf| leaf.start)
                })
                .collect();
            let declared = |span: OffsetSpan| {
                output.is_some_and(|output| {
                    hew_analysis::identity::declaration_at(
                        output,
                        &doc.source,
                        &doc.parse_result,
                        span.start,
                    )
                    .is_some_and(|(declared, _)| declared == span)
                })
            };
            identifiers(
                &doc,
                &tokens,
                |name| names.iter().any(|wanted| wanted == name),
                |span| resolved.contains(&span.start) || declared(span),
            )
            .into_iter()
            .filter(|(span, place)| {
                place.is_none_or(|place| {
                    local.as_ref().is_none_or(|local| {
                        let beside = local.uri == *doc.key() && local.item.contains(&span.start);
                        place.can_name_local(local.labelled, beside)
                    })
                })
            })
            .map(|(span, place)| {
                let range =
                    offset_range_to_lsp(&doc.source, &doc.line_offsets, span.start, span.end);
                (
                    Location {
                        uri: doc.key().clone(),
                        range,
                    },
                    place,
                )
            })
            .collect::<Vec<_>>()
        })
        .collect();
    let implemented = declaration.and_then(|declaration| implemented_trait(server, declaration));
    for (candidate, place) in candidates {
        if declaration == Some(&candidate) || found.references.contains(&candidate) {
            continue;
        }
        let target = declaration
            .and_then(|_| sole_definition(server, &candidate.uri, candidate.range.start));
        // `Point { x }` names a field as well as the binding.
        if declaration.is_some() && shorthand_field(server, &candidate).as_ref() == declaration {
            found.references.push(candidate);
            continue;
        }
        if target.is_some() && target.as_ref() == declaration {
            if place.is_none() {
                found.references.push(candidate);
            } else {
                found.guesses.push(candidate);
            }
        } else if place.is_some()
            || target.is_some_and(|target| {
                // A call through the trait can reach this implementation.
                target != candidate
                    && implemented
                        .as_ref()
                        .is_some_and(|(uri, body)| *uri == target.uri && holds(body, &target.range))
            })
        {
            found.unresolved.push(candidate);
        }
    }
}

/// The declaration of the field that a shorthand label names.
fn shorthand_field(server: &HewLanguageServer, label: &Location) -> Option<Location> {
    let doc = server.documents.get(&label.uri)?;
    let output = doc.type_output.as_ref()?;
    let at = |position| position_to_offset(&doc.source, &doc.line_offsets, position);
    let (owner, index) = output.shorthand_field_labels.get(&SpanKey {
        start: at(label.range.start),
        end: at(label.range.end),
        module_idx: 0,
    })?;
    let target =
        hew_analysis::identity::declaration_target(output, Resolution::Field(*owner, *index))?;
    super::super::navigation::declaration_location(&label.uri, &doc, &target, &server.documents)
}

fn holds(outer: &Range, inner: &Range) -> bool {
    outer.start <= inner.start && inner.end <= outer.end
}

/// The trait whose method `declaration` implements.
fn implemented_trait(server: &HewLanguageServer, declaration: &Location) -> Option<(Uri, Range)> {
    let bound = {
        let doc = server.documents.get(&declaration.uri)?;
        let at = position_to_offset(&doc.source, &doc.line_offsets, declaration.range.start);
        let bound = doc
            .parse_result
            .program
            .items
            .iter()
            .find_map(|(item, span)| {
                let Item::Impl(block) = item else { return None };
                (span.contains(&at)
                    && block
                        .methods
                        .iter()
                        .any(|method| method.fn_span.contains(&at)))
                .then_some(block.trait_bound.as_ref())?
            })?;
        let name = bound.path.segments.last()?.1.clone();
        offset_range_to_lsp(&doc.source, &doc.line_offsets, name.start, name.end).start
    };
    let name = sole_definition(server, &declaration.uri, bound)?;
    let doc = server.documents.get(&name.uri)?;
    let at = position_to_offset(&doc.source, &doc.line_offsets, name.range.start);
    let (_, span) = doc
        .parse_result
        .program
        .items
        .iter()
        .find(|(item, span)| matches!(item, Item::Trait(_)) && span.contains(&at))?;
    Some((
        name.uri.clone(),
        offset_range_to_lsp(&doc.source, &doc.line_offsets, span.start, span.end),
    ))
}

pub(crate) fn prepare_rename(
    server: &HewLanguageServer,
    params: &tower_lsp_server::ls_types::TextDocumentPositionParams,
) -> Option<PrepareRenameResponse> {
    super::super::project_rename::prepare(server, &params.text_document.uri, params.position)
}

pub(crate) async fn rename(
    server: &HewLanguageServer,
    params: &RenameParams,
) -> Result<Option<WorkspaceEdit>> {
    let uri = &params.text_document_position.text_document.uri;

    match super::super::project_rename::rename(
        server,
        uri,
        params.text_document_position.position,
        &params.new_name,
    )
    .await
    {
        Ok(edit) => Ok(edit),
        Err(err) => Err(rename_error_to_jsonrpc(&err)),
    }
}
