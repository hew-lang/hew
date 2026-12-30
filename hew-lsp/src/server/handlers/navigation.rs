use tower_lsp_server::jsonrpc::{Error, ErrorCode, Result};
use tower_lsp_server::ls_types::{
    GotoDefinitionParams, GotoDefinitionResponse, Location, PartialResultParams, Position,
    PrepareRenameResponse, Range, ReferenceParams, RenameParams, TextDocumentIdentifier,
    TextDocumentPositionParams, Uri, WorkDoneProgressParams, WorkspaceEdit,
};

use std::collections::{BTreeSet, HashMap, HashSet};

use hew_analysis::OffsetSpan;
use hew_parser::ast::Item;
use hew_types::check::scope::Resolution;
use hew_types::check::SpanKey;
use hew_types::{DeclarationKind, TypeCheckOutput};

use super::super::query::Session;
use super::super::schedule::Need;
use super::super::unexplained::{
    identifiers, reference_leaf, runtime_callees, tokens, Parameter, Place, TokenRole,
};
use super::super::{
    collect_import_items, find_cross_file_definition, find_definition_in_ast,
    find_stdlib_definition, non_empty, offset_range_to_lsp, position_to_offset, span_to_range,
    word_at_offset, DocumentState, HewLanguageServer,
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
                Resolution::Variant(..) | Resolution::Local(_) | Resolution::Field(_, _) => true,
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

    // `total` in `import app.sums.{total as sum}` is a name of the other file.
    if let Some(import) = import_of_aliased(&doc, offset, &word) {
        drop(doc);
        let (uri, range) = find_cross_file_definition(
            uri,
            &[import],
            &word,
            &server.documents,
            &server.extra_pkg_paths,
        )?;
        return Some(GotoDefinitionResponse::Scalar(Location { uri, range }));
    }

    // No declaration in this file is the callee of a call that the checker gave
    // to the runtime, even when it has the same name.
    let calls_runtime = !word.contains('.')
        && hew_analysis::util::simple_word_at_offset(&doc.source, offset)
            .is_some_and(|(_, name)| runtime_callees(&doc).contains(&name.start));
    if calls_runtime {
        let imports: Vec<_> = collect_import_items(&doc.parse_result)
            .into_iter()
            .map(|(import, _)| import)
            .collect();
        drop(doc);
        let (uri, range) = find_stdlib_definition(
            uri,
            &imports,
            &word,
            &server.documents,
            &server.workspace_index,
        )?;
        return Some(GotoDefinitionResponse::Scalar(Location { uri, range }));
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

/// Find the uses in every file of the workspace, open or not.
pub(crate) async fn project_references(
    server: &HewLanguageServer,
    params: ReferenceParams,
) -> Option<Vec<Location>> {
    let analysis = server.all_checked(Need::Now).await;
    let TextDocumentPositionParams {
        text_document: TextDocumentIdentifier { uri },
        position,
    } = &params.text_document_position;
    let stays_in_file = sole_definition(server, uri, *position)
        .and_then(|declaration| local_scope(server, uri, *position, &declaration))
        .is_some_and(|scope| scope.parameter.is_none());
    let mut roots = server.workspace_roots.read().ok()?.clone();
    if roots.is_empty() {
        roots.extend(super::super::workspace::find_workspace_root_for_uri(uri));
    }
    if stays_in_file || roots.is_empty() {
        return references(server, &params);
    }
    let documents = server
        .documents
        .iter()
        .map(|document| (document.key().clone(), document.clone()))
        .collect();
    drop(analysis);
    let permit = std::sync::Arc::clone(&server.rename_jobs)
        .acquire_owned()
        .await
        .ok()?;
    let pkg_paths = server.extra_pkg_paths.clone();
    tokio::task::spawn_blocking(move || {
        let _permit = permit;
        Session::of_editor(roots, pkg_paths, documents).editor_references(&params)
    })
    .await
    .ok()?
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
    let implementations = declaration
        .as_ref()
        .map_or_else(Vec::new, |declaration| implementations(server, declaration));
    find_by_name(
        server,
        uri,
        position,
        declaration.as_ref(),
        &implementations,
        &mut found,
    );
    let declarations: Vec<_> = declaration.into_iter().chain(implementations).collect();
    if include_declaration {
        found.references.extend(declarations);
    } else {
        found
            .references
            .retain(|location| !declarations.contains(location));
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

/// The import that gives `name` at `offset` another name, as it would be
/// without the alias.
fn import_of_aliased(
    doc: &DocumentState,
    offset: usize,
    name: &str,
) -> Option<hew_parser::ast::ImportDecl> {
    let (mut import, _) = collect_import_items(&doc.parse_result)
        .into_iter()
        .find(|(_, span)| span.contains(&offset))?;
    let mut item = import
        .spec
        .as_ref()?
        .items()
        .find(|item| item.alias.is_some() && item.name.name.as_str() == name)?
        .clone();
    item.alias = None;
    import.spec = Some(hew_parser::ast::ImportSpec::Names(vec![item]));
    Some(import)
}

/// The other names that a file's imports give to `names`.
fn aliases(doc: &DocumentState, names: &[String]) -> Vec<String> {
    let mut aliases: Vec<String> = collect_import_items(&doc.parse_result)
        .iter()
        .filter_map(|(import, _)| import.spec.as_ref())
        .flat_map(hew_parser::ast::ImportSpec::items)
        .filter(|item| names.iter().any(|name| name == item.name.name.as_str()))
        .filter_map(|item| Some(item.alias?.name.to_string()))
        .filter(|alias| !names.contains(alias))
        .collect();
    aliases.sort();
    aliases.dedup();
    aliases
}

/// The item that declares a local, and whether other items can name the local.
struct LocalScope {
    uri: Uri,
    item: std::ops::Range<usize>,
    parameter: Option<Parameter>,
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
    let parameter = Parameter::at(&doc.parse_result, name);
    if !is_local && parameter.is_none() {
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
        parameter,
    })
}

fn declares_state_field(server: &HewLanguageServer, declaration: &Location) -> bool {
    server.documents.get(&declaration.uri).is_some_and(|doc| {
        let at = |position| position_to_offset(&doc.source, &doc.line_offsets, position);
        let name = OffsetSpan {
            start: at(declaration.range.start),
            end: at(declaration.range.end),
        };
        hew_analysis::identity::is_state_field(&doc.parse_result, name)
    })
}

/// An identifier spelled like the name a search is about.
struct Candidate {
    location: Location,
    /// The declarations it stands for, as the checker resolved it.
    declarations: Vec<Location>,
    /// It calls a trait method that the declaration can implement.
    through_trait: bool,
    unexplained: bool,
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
    implementations: &[Location],
    found: &mut Uses,
) {
    let names = spellings(server, uri, position, declaration);
    let local = declaration.and_then(|declaration| local_scope(server, uri, position, declaration));
    let state_field =
        declaration.is_some_and(|declaration| declares_state_field(server, declaration));
    let methods = declaration.and_then(|declaration| methods_beside(server, declaration));
    let implemented = declaration.and_then(|declaration| implemented_trait(server, declaration));
    let uris: Vec<Uri> = server
        .documents
        .iter()
        .filter(|doc| names.iter().any(|name| doc.source.contains(name)))
        .map(|doc| doc.key().clone())
        .collect();
    let mut candidates = Vec::new();
    for uri in uris {
        let Some(doc) = server.documents.get(&uri) else {
            continue;
        };
        let mut names = names.clone();
        names.extend(aliases(&doc, &names));
        candidates.extend(
            candidates_in(server, &uri, &doc, &names, methods.as_ref())
                .into_iter()
                .filter(|(_, span, place)| {
                    place.is_none_or(|place| {
                        local
                            .as_ref()
                            .map_or(place.can_name_item(state_field), |local| {
                                let beside = local.uri == uri && local.item.contains(&span.start);
                                place.can_name_local(local.parameter, beside)
                            })
                    })
                })
                .map(|(candidate, ..)| candidate),
        );
    }
    // What a search by name says about a place that the checker explained
    // does not count.
    let of_runtime = server.documents.get(uri).is_some_and(|doc| {
        let offset = position_to_offset(&doc.source, &doc.line_offsets, position);
        hew_analysis::util::simple_word_at_offset(&doc.source, offset)
            .is_some_and(|(_, name)| runtime_callees(&doc).contains(&name.start))
    });
    let explained: HashSet<_> = candidates
        .iter()
        .filter(|candidate| {
            declaration.is_some()
                || (of_runtime && !candidate.declarations.is_empty())
                || (!candidate.declarations.is_empty() && candidate.location.uri != *uri)
        })
        .map(|candidate| key(&candidate.location))
        .collect();
    found
        .references
        .retain(|location| !explained.contains(&key(location)));
    for candidate in candidates {
        let Candidate {
            location,
            declarations,
            through_trait,
            unexplained,
        } = candidate;
        if declaration
            .into_iter()
            .chain(implementations)
            .any(|it| *it == location || declarations.contains(it))
        {
            found.references.push(location);
        } else if unexplained {
            let guess = declaration.is_some()
                && sole_definition(server, &location.uri, location.range.start).as_ref()
                    == declaration;
            if guess {
                found.guesses.push(location);
            } else if !found.references.contains(&location) {
                found.unresolved.push(location);
            }
        } else if through_trait
            || implemented.as_ref().is_some_and(|(uri, body)| {
                // A call through the trait can reach this implementation.
                declarations
                    .iter()
                    .any(|it| *it != location && *uri == it.uri && holds(body, &it.range))
            })
        {
            found.unresolved.push(location);
        }
    }
}

fn key(location: &Location) -> (String, u32, u32) {
    let start = location.range.start;
    (
        location.uri.as_str().to_string(),
        start.line,
        start.character,
    )
}

/// What the checker resolved each identifier of a file to, by where the
/// identifier starts.
fn resolved_names(
    output: &TypeCheckOutput,
    tokens: &[(TokenRole, OffsetSpan)],
) -> HashMap<usize, Resolution> {
    let mut resolved: HashMap<usize, (usize, Resolution)> = HashMap::new();
    for (key, resolution) in &output.resolutions {
        if key.module_idx != 0 {
            continue;
        }
        let whole = OffsetSpan {
            start: key.start,
            end: key.end,
        };
        let length = key.end - key.start;
        if let Some(leaf) = reference_leaf(tokens, whole) {
            let entry = resolved.entry(leaf.start).or_insert((length, *resolution));
            if length < entry.0 {
                *entry = (length, *resolution);
            }
        }
    }
    resolved
        .into_iter()
        .map(|(start, (_, resolution))| (start, resolution))
        .collect()
}

fn candidates_in(
    server: &HewLanguageServer,
    uri: &Uri,
    doc: &DocumentState,
    names: &[String],
    methods: Option<&BTreeSet<String>>,
) -> Vec<(Candidate, OffsetSpan, Option<Place>)> {
    let tokens = tokens(&doc.source);
    let output = doc.type_output.as_ref();
    let resolved = output.map_or_else(HashMap::new, |output| resolved_names(output, &tokens));
    let label = |span: OffsetSpan| SpanKey {
        start: span.start,
        end: span.end,
        module_idx: 0,
    };
    let declared = |span: OffsetSpan| {
        let (declared, _) = hew_analysis::identity::declaration_at(
            output?,
            &doc.source,
            &doc.parse_result,
            span.start,
        )?;
        (declared == span).then_some(())
    };
    let found = identifiers(
        doc,
        &tokens,
        |name| names.iter().any(|wanted| wanted == name),
        |span| {
            resolved.contains_key(&span.start)
                || output.is_some_and(|output| {
                    output.argument_labels.contains_key(&label(span))
                        || output.shorthand_field_labels.contains_key(&label(span))
                })
                || declared(span).is_some()
        },
    );
    let imports: Vec<_> = doc
        .parse_result
        .program
        .items
        .iter()
        .filter(|(item, _)| matches!(item, Item::Import(_)))
        .map(|(_, span)| span.clone())
        .collect();
    let runtime = runtime_callees(doc);
    let mut builtins: HashMap<&str, Option<Location>> = HashMap::new();
    // Many uses share a resolution, and finding a declaration reads its file.
    let mut known: HashMap<Resolution, Option<Location>> = HashMap::new();
    let mut declaration_of = |span: OffsetSpan| {
        let identity = || {
            super::super::navigation::identity_definition_location(
                uri,
                doc,
                span.start,
                &server.documents,
            )
        };
        match resolved.get(&span.start) {
            Some(resolution) => known.entry(*resolution).or_insert_with(identity).clone(),
            None => identity(),
        }
    };
    found
        .into_iter()
        .map(|(span, place)| {
            let location = Location {
                uri: uri.clone(),
                range: offset_range_to_lsp(&doc.source, &doc.line_offsets, span.start, span.end),
            };
            let mut declarations = Vec::new();
            if place.is_none() {
                declarations.extend(declaration_of(span));
                // `Point { x }` names a field as well as the binding.
                declarations.extend(shorthand_field(server, &location));
                // So does a key that is a shorthand, `spawn Feed { start }`.
                declarations.extend(super::super::navigation::labelled_parameter_location(
                    uri,
                    doc,
                    span.start,
                    &server.documents,
                ));
                // The checker gives an import and a call of a builtin function
                // no identity. The name of a builtin method says little.
                let by_name = || sole_definition(server, uri, location.range.start);
                let unnamed = declarations.is_empty();
                if unnamed && imports.iter().any(|import| import.contains(&span.start)) {
                    declarations.extend(by_name());
                } else if unnamed
                    && runtime.contains(&span.start)
                    && !doc.source[..span.start].trim_end().ends_with('.')
                {
                    let name = &doc.source[span.start..span.end];
                    declarations.extend(builtins.entry(name).or_insert_with(by_name).clone());
                }
            }
            let through_trait = methods.zip(output).is_some_and(|(methods, output)| {
                fills_a_slot(output, methods, resolved.get(&span.start))
            });
            let candidate = Candidate {
                location,
                declarations,
                through_trait,
                unexplained: place.is_some(),
            };
            (candidate, span, place)
        })
        .collect()
}

/// Whether a use names a trait method that a type with `methods` can implement.
fn fills_a_slot(
    output: &TypeCheckOutput,
    methods: &BTreeSet<String>,
    resolution: Option<&Resolution>,
) -> bool {
    matches!(
        resolution,
        Some(Resolution::Def(slot) | Resolution::Member(slot))
            if output.defs.kind(*slot) == DeclarationKind::TraitMethod
                && hew_analysis::identity::can_fill_slot(output, methods, *slot)
    )
}

/// The methods of the type whose method `declaration` names.
fn methods_beside(server: &HewLanguageServer, declaration: &Location) -> Option<BTreeSet<String>> {
    let doc = server.documents.get(&declaration.uri)?;
    let output = doc.type_output.as_ref()?;
    let at = position_to_offset(&doc.source, &doc.line_offsets, declaration.range.start);
    match hew_analysis::identity::declaration_at(output, &doc.source, &doc.parse_result, at)? {
        (_, Resolution::Member(id)) if output.defs.kind(id) == DeclarationKind::ImplMethod => {
            hew_analysis::identity::sibling_methods(output, id)
        }
        _ => None,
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

/// The methods in the analyzed documents that implement the trait method that
/// `declaration` names.
fn implementations(server: &HewLanguageServer, declaration: &Location) -> Vec<Location> {
    let name = {
        let Some(doc) = server.documents.get(&declaration.uri) else {
            return Vec::new();
        };
        let at = position_to_offset(&doc.source, &doc.line_offsets, declaration.range.start);
        let declares_slot = doc.type_output.as_ref().is_some_and(|output| {
            matches!(
                hew_analysis::identity::declaration_at(output, &doc.source, &doc.parse_result, at),
                Some((_, Resolution::Member(id)))
                    if output.defs.kind(id) == DeclarationKind::TraitMethod
            )
        });
        if !declares_slot {
            return Vec::new();
        }
        let Some((name, _)) = hew_analysis::util::simple_word_at_offset(&doc.source, at) else {
            return Vec::new();
        };
        name
    };
    let mut methods = Vec::new();
    for doc in server.documents.iter() {
        for (item, _) in &doc.parse_result.program.items {
            let Item::Impl(block) = item else { continue };
            if block.trait_bound.is_none() {
                continue;
            }
            methods.extend(
                block
                    .methods
                    .iter()
                    .filter(|method| method.name.name.as_str() == name)
                    .map(|method| Location {
                        uri: doc.key().clone(),
                        range: span_to_range(&doc.source, &doc.line_offsets, &method.decl_span),
                    }),
            );
        }
    }
    methods.retain(|method| {
        implemented_trait(server, method)
            .is_some_and(|(uri, body)| uri == declaration.uri && holds(&body, &declaration.range))
    });
    methods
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

    let rename = super::super::project_rename::rename(
        server,
        uri,
        params.text_document_position.position,
        &params.new_name,
    );
    server
        .with_progress(format!("Renaming to `{}`", params.new_name), rename)
        .await
        .ok_or_else(Error::request_cancelled)?
        .map_err(|error| rename_error_to_jsonrpc(&error))
}
