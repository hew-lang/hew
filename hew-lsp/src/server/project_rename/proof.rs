//! The proof that a rename keeps what every name means.
//!
//! Each file a rename could affect is checked as written, which gives the uses
//! to edit, and again as edited, before the edits are published. An identifier
//! spelled like the old or the new name must stand for the same declaration in
//! both, and one the checker cannot explain refuses the rename. Declarations
//! are compared by where their names are written, because each frontend run
//! mints its own IDs.

use std::collections::{BTreeMap, HashMap, HashSet};
use std::path::{Path, PathBuf};

use hew_analysis::identity;
use hew_analysis::util::compute_line_offsets;
use hew_analysis::{OffsetSpan, RenameEdit, RenameError};
use hew_parser::ast::Item;
use hew_types::check::scope::{Binding, Resolution};
use hew_types::check::SpanKey;
use hew_types::{DeclarationKind, TypeCheckOutput};
use tower_lsp_server::ls_types::{TextEdit, Uri, WorkspaceEdit};

use super::{
    apply, physical_path, project_sources, refused, source_snapshot, verify_source_snapshot,
    Checked, Checks, OpenDocument, PlannedRename, ProjectSnapshot, Source,
};
use crate::server::navigation::find_named_import_spans;
use crate::server::unexplained::{identifiers, reference_leaf, Parameter, Place, TokenRole};
use crate::server::uri::FileUriExt;
use crate::server::{offset_range_to_lsp, position_to_offset};

/// What a name stands for.
#[derive(Debug, Clone, PartialEq, Eq)]
enum Referent {
    /// The declaration whose name is written here.
    Written(PathBuf, OffsetSpan),
    /// Something with no name in a source file, such as a builtin.
    Unwritten(String),
}

/// What one identifier stands for. A shorthand label (`Point { x }`) is both
/// a binding and a field.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
struct Meaning {
    name: Option<Referent>,
    label: Option<Referent>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Spelling {
    Old,
    /// `depth`, the label of a parameter declared `_depth`.
    OldLabel,
    New,
}

struct Sighting {
    span: OffsetSpan,
    line: usize,
    spelling: Spelling,
    meaning: Meaning,
    /// Set when neither part of the meaning is known and the identifier can
    /// be a use of something.
    unexplained: Option<Place>,
    /// A colon follows, so a label here stands beside its value.
    labels: bool,
    /// A dot stands before it.
    is_member: bool,
}

/// A name in the braces of an import.
struct ImportedName {
    span: OffsetSpan,
    /// The name that the file uses, when the import gives it one.
    alias: Option<String>,
    /// The files of the module it comes from.
    from: Vec<PathBuf>,
}

/// The identifiers in one file that a rename concerns.
pub(super) struct Sightings {
    tokens: Vec<Sighting>,
    /// Each method that implements a trait's, with the trait's own.
    implements: Vec<(Referent, Referent)>,
    /// Each `old` in the braces of an import.
    imports: Vec<ImportedName>,
    /// The own methods with one of the names that impls use for a trait's
    /// method, with that trait method.
    own_method_slots: Vec<(Referent, Referent)>,
    failure: Option<String>,
    errors: usize,
}

/// The old and the new name.
#[derive(Debug, Clone)]
pub(super) struct Names {
    pub(super) old: String,
    pub(super) new: String,
}

impl Names {
    fn spelling(&self, text: &str) -> Option<Spelling> {
        if text == self.old {
            Some(Spelling::Old)
        } else if text == self.new {
            Some(Spelling::New)
        } else if self.old.strip_prefix('_') == Some(text) {
            Some(Spelling::OldLabel)
        } else {
            None
        }
    }

    fn spelled(&self, spelling: Spelling) -> &str {
        match spelling {
            Spelling::Old => &self.old,
            Spelling::OldLabel => self.old.trim_start_matches('_'),
            Spelling::New => &self.new,
        }
    }

    /// Whether some identifier of `source` has one of the names.
    pub(super) fn occur_in(&self, source: &str) -> bool {
        (source.contains(&self.old)
            || source.contains(&self.new)
            || self
                .old
                .strip_prefix('_')
                .is_some_and(|label| source.contains(label)))
            && hew_lexer::lex_with_interpolations(source)
                .iter()
                .any(|(token, span)| {
                    hew_parser::parser::Parser::is_ident_token(token)
                        && self.spelling(&source[span.start..span.end]).is_some()
                })
    }
}

/// The declaration a rename changes.
#[derive(Debug, Clone)]
pub(super) struct Target {
    source: PathBuf,
    span: OffsetSpan,
    kind: TargetKind,
}

#[derive(Debug, Clone)]
enum TargetKind {
    /// A binding or a parameter. Nothing outside the top-level item around it
    /// is a use, except a label of an argument for a parameter.
    Local {
        item: std::ops::Range<usize>,
        parameter: Option<Parameter>,
    },
    /// Imports can name it.
    Item,
    /// An impl can use a type's own method, so a file can depend on this name
    /// without writing it.
    Method {
        /// A trait or an implementation of one declares it.
        in_trait: bool,
    },
    /// An actor's field, which `wired_to` can fill.
    StateField,
    /// A field, a variant or a handler.
    Member,
}

impl Target {
    /// Whether an unexplained identifier can be a use of this declaration.
    fn admits(&self, path: &Path, sighting: &Sighting) -> bool {
        let Some(place) = sighting.unexplained else {
            return false;
        };
        match &self.kind {
            TargetKind::Local { item, parameter } => {
                let beside = path == self.source && item.contains(&sighting.span.start);
                place.can_name_local(*parameter, beside)
            }
            kind => place.can_name_item(matches!(kind, TargetKind::StateField)),
        }
    }

    /// Whether a file can name it.
    fn is_seen_from(&self, path: &Path, checked: &Checked) -> bool {
        *path == self.source
            // An implementation can start the rename of a method that
            // files without it use through the trait.
            || matches!(self.kind, TargetKind::Method { in_trait: true })
            || !checked.resolved
            || checked.dependencies.contains(&self.source)
    }

    /// Whether a file that never sees the type can hold a trait whose method
    /// this one supplies.
    fn is_reached_through_trait(&self, checked: &Checked, names: &Names) -> bool {
        matches!(self.kind, TargetKind::Method { .. }) && names.occur_in(&checked.doc.source)
    }

    /// Whether other files can use it.
    fn is_shared(&self) -> bool {
        !matches!(
            self.kind,
            TargetKind::Local {
                parameter: None,
                ..
            }
        )
    }

    /// Every declaration that takes the new name together with this one: a
    /// trait's method, the methods that implement it and the types' own methods
    /// that impls use for it.
    fn family(&self, files: &BTreeMap<PathBuf, Sightings>) -> Vec<Referent> {
        let own = Referent::Written(self.source.clone(), self.span);
        let implements = || {
            files
                .values()
                .flat_map(|found| found.implements.iter().chain(&found.own_method_slots))
        };
        let slot = implements()
            .find(|(method, _)| *method == own)
            .map_or(own, |(_, slot)| slot.clone());
        let methods: Vec<_> = implements()
            .filter(|(_, of)| *of == slot)
            .map(|(method, _)| method.clone())
            .collect();
        std::iter::once(slot).chain(methods).collect()
    }
}

fn text_of(overlay: &hew_compile::SourceSet, path: &Path) -> Option<String> {
    overlay
        .get(path)
        .map(str::to_string)
        .or_else(|| std::fs::read_to_string(path).ok())
}

/// Reads what the identifiers of one checked file mean.
struct Reader<'a> {
    path: &'a Path,
    checked: &'a Checked,
    output: &'a TypeCheckOutput,
    overlay: &'a hew_compile::SourceSet,
    /// This file's resolved segments, by the identifier each one ends in.
    resolutions: HashMap<(usize, usize), (usize, Resolution)>,
    /// Where each local and type parameter is first written.
    bindings: HashMap<Resolution, OffsetSpan>,
    referents: HashMap<Resolution, Option<Referent>>,
    parsed: HashMap<PathBuf, Option<(String, hew_parser::ParseResult)>>,
}

impl<'a> Reader<'a> {
    fn new(
        path: &'a Path,
        checked: &'a Checked,
        overlay: &'a hew_compile::SourceSet,
    ) -> Option<Self> {
        let output = checked.doc.type_output.as_ref()?;
        let mut resolutions = HashMap::new();
        let mut bindings: HashMap<Resolution, OffsetSpan> = HashMap::new();
        for (key, resolution) in &output.resolutions {
            if key.module_idx != 0 {
                continue;
            }
            let whole = OffsetSpan {
                start: key.start,
                end: key.end,
            };
            let Some(leaf) = reference_leaf(&checked.tokens, whole) else {
                continue;
            };
            let length = key.end - key.start;
            resolutions
                .entry((leaf.start, leaf.end))
                .and_modify(|found: &mut (usize, Resolution)| {
                    if length < found.0 {
                        *found = (length, *resolution);
                    }
                })
                .or_insert((length, *resolution));
            if matches!(resolution, Resolution::Local(_) | Resolution::Param(_)) {
                bindings
                    .entry(*resolution)
                    .and_modify(|first| {
                        if leaf.start < first.start {
                            *first = leaf;
                        }
                    })
                    .or_insert(leaf);
            }
        }
        Some(Self {
            path,
            checked,
            output,
            overlay,
            resolutions,
            bindings,
            referents: HashMap::new(),
            parsed: HashMap::new(),
        })
    }

    fn resolution(&self, token: OffsetSpan) -> Option<Resolution> {
        self.resolutions
            .get(&(token.start, token.end))
            .map(|(_, resolution)| *resolution)
            .or_else(|| {
                identity::declaration_at(
                    self.output,
                    &self.checked.doc.source,
                    &self.checked.doc.parse_result,
                    token.start,
                )
                .filter(|(span, _)| *span == token)
                .map(|(_, resolution)| resolution)
            })
    }

    fn key(token: OffsetSpan) -> SpanKey {
        SpanKey {
            start: token.start,
            end: token.end,
            module_idx: 0,
        }
    }

    fn meaning(&mut self, token: OffsetSpan) -> Meaning {
        let name = self
            .resolution(token)
            .and_then(|resolution| self.referent(resolution));
        let label = if let Some((owner, index)) =
            self.output.shorthand_field_labels.get(&Self::key(token))
        {
            self.referent(Resolution::Field(*owner, *index))
        } else {
            self.parameter(token)
        };
        Meaning { name, label }
    }

    /// The parameter an argument label names.
    fn parameter(&mut self, token: OffsetSpan) -> Option<Referent> {
        let (callee, name) = self.output.argument_labels.get(&Self::key(token))?;
        let resolution = Resolution::Member(*callee);
        let written = identity::declaration_target(self.output, resolution).and_then(|target| {
            let source = self.source_of(&target);
            let (_, parsed) = self.parsed(&source)?;
            let span = identity::parameter_name_span(parsed, &target, name)?;
            Some(Referent::Written(source, span))
        });
        Some(written.unwrap_or_else(|| {
            Referent::Unwritten(format!("{}({name}:)", self.output.defs.path(*callee)))
        }))
    }

    /// The file that declares `target`, as the edits name it. An unsaved
    /// buffer has no physical path, so `self.path` is not one there.
    fn source_of(&self, target: &identity::DeclarationTarget) -> PathBuf {
        target
            .source
            .as_deref()
            .map(physical_path)
            .filter(|source| *source != physical_path(self.path))
            .unwrap_or_else(|| self.path.to_path_buf())
    }

    fn parsed(&mut self, source: &Path) -> Option<&(String, hew_parser::ParseResult)> {
        self.parsed
            .entry(source.to_path_buf())
            .or_insert_with(|| {
                let text = text_of(self.overlay, source)?;
                let parsed = hew_parser::parse(&text);
                Some((text, parsed))
            })
            .as_ref()
    }

    /// What a name in the braces of an import stands for.
    fn imported(&mut self, token: OffsetSpan, name: &str) -> Option<Resolution> {
        let from = imports_of(self.checked, name)
            .into_iter()
            .find(|import| import.span == token)?
            .from;
        let defs = &self.output.defs;
        defs.ids()
            .filter(|id| defs.name(*id).as_str() == name)
            .filter_map(|id| match Binding::of_item(defs, id)? {
                Binding::Type(id) | Binding::Actor(id) => Some(Resolution::Nominal(id)),
                Binding::Fn(id) | Binding::Const(id) | Binding::Trait(id) => {
                    Some(Resolution::Def(id))
                }
                _ => None,
            })
            .find(|resolution| {
                identity::declaration_target(self.output, *resolution)
                    .and_then(|target| target.source)
                    .is_some_and(|source| from.contains(&physical_path(&source)))
            })
    }

    /// The methods named `name` in this file that implement a trait's, each
    /// with the declaration in the trait.
    fn implements(&mut self, name: &str) -> Vec<(Referent, Referent)> {
        let checked = self.checked;
        let mut found = Vec::new();
        for (item, _) in &checked.doc.parse_result.program.items {
            let Item::Impl(implementation) = item else {
                continue;
            };
            let Some(bound) = &implementation.trait_bound else {
                continue;
            };
            let Some(method) = implementation
                .methods
                .iter()
                .find(|method| method.name.name.as_str() == name)
            else {
                continue;
            };
            let written = bound.path.segments.last().map(|(_, span)| OffsetSpan {
                start: span.start,
                end: span.end,
            });
            let Some(Resolution::Def(declared)) =
                written.and_then(|written| self.resolution(written))
            else {
                continue;
            };
            let defs = &self.output.defs;
            let slot = defs
                .members_of_kind(declared, DeclarationKind::TraitMethod)
                .find(|id| defs.name(*id).as_str() == name);
            if let Some(slot) = slot.and_then(|id| self.referent(Resolution::Member(id))) {
                found.push((
                    Referent::Written(
                        self.path.to_path_buf(),
                        OffsetSpan {
                            start: method.decl_span.start,
                            end: method.decl_span.end,
                        },
                    ),
                    slot,
                ));
            }
        }
        found
    }

    fn own_method_slots(&mut self, names: &Names) -> Vec<(Referent, Referent)> {
        let output = self.output;
        output
            .own_method_slots
            .iter()
            .filter(|(own, _)| {
                [&names.old, &names.new]
                    .iter()
                    .any(|name| *name == output.defs.name(*own).as_str())
            })
            .filter_map(|(own, slot)| {
                Some((
                    self.referent(Resolution::Member(*own))?,
                    self.referent(Resolution::Member(*slot))?,
                ))
            })
            .collect()
    }

    fn referent(&mut self, resolution: Resolution) -> Option<Referent> {
        if let Some(known) = self.referents.get(&resolution) {
            return known.clone();
        }
        let defs = &self.output.defs;
        let referent = match resolution {
            Resolution::Local(_) | Resolution::Param(_) => self
                .bindings
                .get(&resolution)
                .map(|span| Referent::Written(self.path.to_path_buf(), *span)),
            Resolution::Module(module) => Some(Referent::Unwritten(format!(
                "module {}",
                defs.module_path(module)
            ))),
            Resolution::Builtin(builtin) => Some(Referent::Unwritten(format!("{builtin:?}"))),
            Resolution::Def(_)
            | Resolution::Member(_)
            | Resolution::Nominal(_)
            | Resolution::Field(..)
            | Resolution::Variant(..) => {
                let written =
                    identity::declaration_target(self.output, resolution).and_then(|target| {
                        let source = self.source_of(&target);
                        let (text, parsed) = self.parsed(&source)?;
                        let span = identity::declaration_name_span(text, parsed, &target)?;
                        Some(Referent::Written(source, span))
                    });
                Some(written.unwrap_or_else(|| {
                    Referent::Unwritten(match resolution {
                        Resolution::Def(id) | Resolution::Member(id) => {
                            self.output.defs.path(id).to_string()
                        }
                        Resolution::Nominal(id) => {
                            self.output.defs.path(id.declaration()).to_string()
                        }
                        Resolution::Field(id, index) => {
                            format!("{}.{index}", self.output.defs.path(id.declaration()))
                        }
                        other => format!("{other:?}"),
                    })
                }))
            }
        };
        self.referents.insert(resolution, referent.clone());
        referent
    }
}

/// Whether some checked name can be another spelling of a method that a trait
/// and its implementations share.
fn is_method(output: &TypeCheckOutput, resolution: Resolution) -> bool {
    matches!(resolution, Resolution::Def(id) | Resolution::Member(id)
    if matches!(
        output.defs.kind(id),
        DeclarationKind::TraitMethod | DeclarationKind::ImplMethod
    ))
}

fn line_of(source: &str, offset: usize) -> usize {
    source[..offset].matches('\n').count() + 1
}

/// Read every identifier in a checked file that has one of the names.
pub(super) fn sightings(
    path: &Path,
    checked: &Checked,
    overlay: &hew_compile::SourceSet,
    names: &Names,
) -> Result<Sightings, RenameError> {
    let source = &checked.doc.source;
    let mut reader = Reader::new(path, checked, overlay)
        .ok_or_else(|| refused(path, "the checker published no declaration identities"))?;
    let found = identifiers(
        &checked.doc,
        &checked.tokens,
        |name| names.spelling(name).is_some(),
        |span| reader.meaning(span) != Meaning::default(),
    );
    let dot_precedes = |span: OffsetSpan| {
        let at = checked
            .tokens
            .partition_point(|(_, token)| token.start < span.start);
        at > 0 && checked.tokens[at - 1].0 == TokenRole::Dot
    };
    let colon_follows = |span: OffsetSpan| {
        let after = checked
            .tokens
            .partition_point(|(_, token)| token.start < span.end);
        matches!(checked.tokens.get(after), Some((TokenRole::Colon, _)))
    };
    let tokens = found
        .into_iter()
        .filter_map(|(span, unexplained)| {
            Some(Sighting {
                span,
                line: line_of(source, span.start),
                spelling: names.spelling(&source[span.start..span.end])?,
                unexplained,
                labels: colon_follows(span),
                is_member: dot_precedes(span),
                meaning: reader.meaning(span),
            })
        })
        .collect();
    Ok(Sightings {
        tokens,
        implements: reader.implements(&names.old),
        imports: imports_of(checked, &names.old),
        own_method_slots: reader.own_method_slots(names),
        failure: checked.failure.clone(),
        errors: checked.errors,
    })
}

/// Where this file's imports write `name`.
fn imports_of(checked: &Checked, name: &str) -> Vec<ImportedName> {
    let source = &checked.doc.source;
    checked
        .imports
        .iter()
        .flat_map(|(import, span)| {
            import
                .spec
                .iter()
                .flat_map(hew_parser::ast::ImportSpec::items)
                .filter(|item| item.name.name.as_str() == name)
                .filter_map(move |item| {
                    let from = &import.resolved_source_paths;
                    Some(ImportedName {
                        span: find_named_import_spans(source, span, item)?.0,
                        alias: item.alias.map(|alias| alias.name.as_str().to_string()),
                        from: from.iter().map(|path| physical_path(path)).collect(),
                    })
                })
        })
        .collect()
}

impl Sightings {
    /// Refuse an identifier that has one of the names and that the checker
    /// could not explain, when it can be a use of what the rename changes.
    /// A use of an exported function passes no `target`: it can be anywhere.
    pub(super) fn refuse_unexplained(
        &self,
        path: &Path,
        names: &Names,
        target: Option<&Target>,
        edits: &Edits,
    ) -> Result<(), RenameError> {
        for sighting in &self.tokens {
            if sighting.spelling == Spelling::OldLabel
                || edits.touches(path, sighting.span)
                || !target.map_or(
                    sighting
                        .unexplained
                        .is_some_and(|place| place.can_name_item(false)),
                    |target| target.admits(path, sighting),
                )
            {
                continue;
            }
            let line = sighting.line;
            let advice = if self.failure.is_some() {
                "fix the errors in this file first"
            } else {
                "rename it by hand"
            };
            return Err(refused(
                path,
                if sighting.spelling == Spelling::New {
                    format!(
                        "cannot tell whether line {line} would use the renamed `{}`; {advice}",
                        names.new
                    )
                } else {
                    format!(
                        "cannot tell whether line {line} uses this `{}`; {advice}",
                        names.old
                    )
                },
            ));
        }
        Ok(())
    }

    /// The edits that give every use of `target` in this file its new name.
    fn uses(&self, names: &Names, target: &Target, family: &[Referent]) -> Vec<RenameEdit> {
        let imports: Vec<_> = self
            .imports
            .iter()
            .filter(|import| {
                matches!(target.kind, TargetKind::Item) && import.from.contains(&target.source)
            })
            .collect();
        let imported = |span: OffsetSpan| imports.iter().any(|import| import.span == span);
        // `import m.{f as f}` gives the file a name of its own.
        let aliased = imports
            .iter()
            .any(|import| import.alias.as_ref() == Some(&names.old));
        self.tokens
            .iter()
            .filter(|sighting| sighting.spelling != Spelling::New)
            .filter(|sighting| !aliased || sighting.is_member || imported(sighting.span))
            .filter_map(|sighting| {
                let stands_for = |referent: &Option<Referent>| {
                    referent
                        .as_ref()
                        .is_some_and(|referent| family.contains(referent))
                };
                let old = names.spelled(sighting.spelling);
                let new = match sighting.spelling {
                    Spelling::OldLabel => names.new.strip_prefix('_').unwrap_or(&names.new),
                    Spelling::Old | Spelling::New => &names.new,
                };
                let Meaning { name, label } = &sighting.meaning;
                let new_text = match (stands_for(name), stands_for(label)) {
                    // A shorthand is written out to keep its other half.
                    (true, false) if label.is_some() && !sighting.labels => {
                        format!("{old}: {new}")
                    }
                    (false, true) if name.is_some() && !sighting.labels => {
                        format!("{new}: {old}")
                    }
                    (false, false) if !imported(sighting.span) => return None,
                    _ => new.to_string(),
                };
                Some(RenameEdit {
                    span: sighting.span,
                    new_text,
                })
            })
            .collect()
    }

    /// Refuse edits after which some identifier stands for something else.
    pub(super) fn verify(
        &self,
        path: &Path,
        edited: &Checked,
        overlay: &hew_compile::SourceSet,
        names: &Names,
        edits: &Edits,
    ) -> Result<(), RenameError> {
        if let Some(failure) = edited
            .failure
            .as_ref()
            .filter(|_| self.failure.is_none() || edited.errors > self.errors)
        {
            return Err(refused(
                path,
                format!("rename would introduce a conflict: {failure}"),
            ));
        }
        let mut reader = Reader::new(path, edited, overlay)
            .ok_or_else(|| refused(path, "the checker published no declaration identities"))?;
        let moved = |referent: &Referent| match referent {
            Referent::Written(source, span) => {
                let (_, name) = edits.landed(source, *span);
                Referent::Written(source.clone(), name)
            }
            Referent::Unwritten(_) => referent.clone(),
        };
        // No name in the impl shows that it uses a method, so the loop below
        // cannot see one that starts or stops being used.
        let expected: Vec<_> = self
            .own_method_slots
            .iter()
            .map(|(own, slot)| (moved(own), moved(slot)))
            .collect();
        let found = reader.own_method_slots(names);
        if expected.iter().any(|slot| !found.contains(slot))
            || found.iter().any(|slot| !expected.contains(slot))
        {
            return Err(refused(
                path,
                format!(
                    "renaming `{}` to `{}` would change which method an impl uses",
                    names.old, names.new
                ),
            ));
        }
        for sighting in &self.tokens {
            let unexplained = sighting.meaning == Meaning::default();
            if unexplained && edits.touches(path, sighting.span) {
                continue;
            }
            let (label, name) = edits.landed(path, sighting.span);
            let mut found = reader.meaning(name);
            if let Some(label) = label {
                // The shorthand was written out, so its label is a name too.
                found.label = reader.meaning(label).name;
            }
            let expected = Meaning {
                name: sighting.meaning.name.as_ref().map(moved),
                label: sighting.meaning.label.as_ref().map(moved),
            };
            if found != expected {
                let spelled = names.spelled(sighting.spelling);
                return Err(refused(
                    path,
                    format!(
                        "renaming `{}` to `{}` would change what `{spelled}` on line {} means",
                        names.old, names.new, sighting.line
                    ),
                ));
            }
        }
        Ok(())
    }
}

/// The edits of a rename by file, in source order.
#[derive(Debug, Default)]
pub(super) struct Edits(BTreeMap<PathBuf, Vec<RenameEdit>>);

impl Edits {
    pub(super) fn insert(&mut self, path: PathBuf, mut edits: Vec<RenameEdit>) {
        edits.sort_by_key(|edit| (edit.span.start, edit.span.end));
        self.0.insert(path, edits);
    }

    fn of(&self, path: &Path) -> &[RenameEdit] {
        self.0.get(path).map_or(&[], Vec::as_slice)
    }

    fn touches(&self, path: &Path, span: OffsetSpan) -> bool {
        self.of(path)
            .iter()
            .any(|edit| edit.span.start == span.start)
    }

    /// Where an identifier is after the edits, and the label written before it
    /// when the edits spell out a shorthand (`x` as `y: x`).
    fn landed(&self, path: &Path, span: OffsetSpan) -> (Option<OffsetSpan>, OffsetSpan) {
        let at = |start: usize, length: usize| OffsetSpan {
            start,
            end: start + length,
        };
        let mut start = span.start;
        let mut length = span.end - span.start;
        let mut label = None;
        for edit in self.of(path) {
            if edit.span.start == span.start {
                let written = edit.new_text.split_once(": ");
                if let Some((name, _)) = written {
                    label = Some(at(start, name.len()));
                    start += name.len() + ": ".len();
                }
                if edit.span == span {
                    length = written.map_or(edit.new_text.len(), |(_, value)| value.len());
                }
            } else if edit.span.end <= span.start {
                start = start + edit.new_text.len() - (edit.span.end - edit.span.start);
            }
        }
        (label, at(start, length))
    }
}

/// A planned rename whose edits are not proved yet.
pub(super) struct Proof {
    planned: PlannedRename,
    names: Names,
    target: Option<Target>,
    edits: Edits,
    /// The file the rename was asked in, as planning checked it.
    queried: (PathBuf, Checked),
    /// The files to check: those with one of the names, and for a method
    /// every file.
    files: BTreeMap<PathBuf, Source>,
    overlay: hew_compile::SourceSet,
    /// Everything a use from another file depends on.
    project: Option<Project>,
}

struct Project {
    open: BTreeMap<PathBuf, Source>,
    sources: BTreeMap<PathBuf, Source>,
    root_paths: Vec<PathBuf>,
}

/// The declaration that the identifier at `token` stands for, and whether
/// other files can use it.
fn target(
    query: &Source,
    checked: &Checked,
    overlay: &hew_compile::SourceSet,
    token: OffsetSpan,
) -> Option<Target> {
    let mut reader = Reader::new(&query.path, checked, overlay)?;
    let output = reader.output;
    let resolution = reader
        .resolution(token)
        .or_else(|| reader.imported(token, &query.text[token.start..token.end]));
    let named = resolution.and_then(|resolution| reader.referent(resolution));
    let (resolution, Referent::Written(source, span)) = (match named {
        Some(written @ Referent::Written(..)) => (resolution, written),
        // An argument label stands for a parameter and nothing else.
        _ => (None, reader.parameter(token)?),
    }) else {
        return None;
    };
    let (_, parsed) = reader.parsed(&source)?;
    let items = &parsed.program.items;
    let around = items
        .iter()
        .find(|(_, item)| item.start <= span.start && span.end <= item.end);
    let kind = match resolution {
        None | Some(Resolution::Local(_) | Resolution::Param(_)) => TargetKind::Local {
            item: around.map_or(0..usize::MAX, |(_, item)| item.clone()),
            parameter: Parameter::at(parsed, span),
        },
        Some(resolution) if is_method(output, resolution) => TargetKind::Method {
            in_trait: around.is_some_and(|(item, _)| match item {
                Item::Trait(_) => true,
                Item::Impl(item) => item.trait_bound.is_some(),
                _ => false,
            }),
        },
        Some(Resolution::Def(_) | Resolution::Nominal(_)) => TargetKind::Item,
        Some(_) if identity::is_state_field(parsed, span) => TargetKind::StateField,
        Some(_) => TargetKind::Member,
    };
    Some(Target { source, span, kind })
}

/// Whether `token` is an import alias: a name of its own, which only its file
/// can use.
fn is_import_alias(checked: &Checked, name: &str, token: OffsetSpan) -> bool {
    checked
        .imports
        .iter()
        .filter_map(|(import, _)| import.spec.as_ref())
        .flat_map(hew_parser::ast::ImportSpec::items)
        .any(|item| item.alias.is_some_and(|alias| alias.name.as_str() == name))
        && !checked
            .tokens
            .iter()
            .rfind(|(_, before)| before.end <= token.start)
            .is_some_and(|(role, _)| *role == TokenRole::Dot)
}

/// The identifier at `offset`, when the checker explains what a rename of it
/// changes.
pub(super) fn renames(
    query: &Source,
    checked: &Checked,
    overlay: &hew_compile::SourceSet,
    offset: usize,
) -> Option<OffsetSpan> {
    let (name, token) = hew_analysis::util::simple_word_at_offset(&query.text, offset)?;
    (!is_import_alias(checked, &name, token) && target(query, checked, overlay, token).is_some())
        .then_some(token)
}

/// Collect what a rename reads: the declaration it changes, or for a name the
/// checker does not explain the edits from `plan`. Without either there is
/// nothing to prove.
pub(super) fn prepare(
    plan: impl FnOnce(&Checked) -> Result<PlannedRename, RenameError>,
    query: &Source,
    checked: Checked,
    offset: usize,
    new_name: &str,
    snapshot: &HashMap<Uri, OpenDocument>,
    workspace_roots: Option<&[PathBuf]>,
) -> Result<Result<Proof, PlannedRename>, RenameError> {
    let Some((old, token)) = hew_analysis::util::simple_word_at_offset(&query.text, offset)
        .filter(|(old, _)| old != new_name)
    else {
        return Ok(Err(plan(&checked)?));
    };
    let (open, mut overlay) = source_snapshot(snapshot)?;
    overlay.insert(query.path.clone(), query.text.clone());
    let names = Names {
        old,
        new: new_name.to_string(),
    };
    let target = if is_import_alias(&checked, &names.old, token) {
        None
    } else {
        target(query, &checked, &overlay, token)
    };
    let mut files = BTreeMap::from([(query.path.clone(), query.clone())]);
    let mut edits = Edits::default();
    // A name the checker explains is renamed where it explains it. The
    // editor-level plan is for the others.
    let planned = if target.is_some() {
        hew_analysis::rename::validate_new_name(new_name)?;
        PlannedRename {
            edit: None,
            roots: None,
            path: query.path.clone(),
            physical_snapshot: None,
        }
    } else {
        plan(&checked)?
    };
    let changes = planned.edit.as_ref().and_then(|edit| edit.changes.clone());
    if target.is_none() && changes.is_none() {
        return Ok(Err(planned));
    }
    for (source, planned) in planned_edits(changes.unwrap_or_default(), query, &overlay)? {
        edits.insert(source.path.clone(), planned);
        files.entry(source.path.clone()).or_insert(source);
    }
    if (names.old == "fmt" || names.new == "fmt")
        && target
            .as_ref()
            .is_some_and(|target| matches!(target.kind, TargetKind::Method { in_trait: false }))
    {
        return Err(refused(
            &query.path,
            "a type with a method `fmt` can implement `Display`, so this rename could change \
             what the program prints",
        ));
    }
    let shared = target.as_ref().is_some_and(Target::is_shared)
        && query.uri.to_checked_file_path().is_some();
    let project = if shared {
        let mut root_paths = workspace_roots
            .ok_or_else(|| refused(&query.path, "workspace roots are unavailable"))?
            .to_vec();
        if root_paths.is_empty() {
            root_paths.extend(crate::server::workspace::find_workspace_root_for_uri(
                &query.uri,
            ));
        }
        let sources = project_sources(&root_paths, &open, &mut overlay)?;
        // Files the rename cannot see may use what an outside file exports.
        if !root_paths.is_empty()
            && !sources.contains_key(&query.path)
            && super::exported_declaration_at(&checked, offset)
        {
            return Err(refused(
                &query.path,
                "this file is outside the workspace folders, so the uses of what it exports \
                 cannot be found",
            ));
        }
        for (path, source) in &sources {
            if !files.contains_key(path) && may_use(source, target.as_ref(), &names) {
                files.insert(path.clone(), source.clone());
            }
        }
        Some(Project {
            open,
            sources,
            root_paths,
        })
    } else {
        None
    };
    Ok(Ok(Proof {
        planned,
        names,
        target,
        edits,
        queried: (query.path.clone(), checked),
        files,
        overlay,
        project,
    }))
}

/// The files that an editor-level plan changes, each with its edits.
fn planned_edits(
    changes: HashMap<Uri, Vec<TextEdit>>,
    query: &Source,
    overlay: &hew_compile::SourceSet,
) -> Result<Vec<(Source, Vec<RenameEdit>)>, RenameError> {
    changes
        .into_iter()
        .map(|(uri, changes)| {
            let path = uri
                .to_checked_file_path()
                .map_or_else(|| query.path.clone(), |path| physical_path(&path));
            let text = text_of(overlay, &path)
                .ok_or_else(|| refused(&path, "cannot read a file this rename changes"))?;
            let lines = compute_line_offsets(&text);
            let edits = changes
                .into_iter()
                .map(|edit| RenameEdit {
                    span: OffsetSpan {
                        start: position_to_offset(&text, &lines, edit.range.start),
                        end: position_to_offset(&text, &lines, edit.range.end),
                    },
                    new_text: edit.new_text,
                })
                .collect();
            Ok((Source { uri, path, text }, edits))
        })
        .collect()
}

/// Whether another file of the project can use the name.
fn may_use(source: &Source, target: Option<&Target>, names: &Names) -> bool {
    let Some(target) = target else {
        return names.occur_in(&source.text);
    };
    source.path == target.source
        || match target.kind {
            TargetKind::Method { .. } => true,
            // Only an argument label names a parameter from another file.
            TargetKind::Local { .. } => {
                names.occur_in(&source.text) && labels_an_argument(&source.text, names)
            }
            _ => names.occur_in(&source.text),
        }
}

fn labels_an_argument(source: &str, names: &Names) -> bool {
    let parsed = hew_parser::parse(source);
    let matches = |label: &hew_parser::ast::Span| {
        names
            .spelling(source.get(label.clone()).unwrap_or_default())
            .is_some()
    };
    let wired = |key: &str| names.spelling(key).is_some();
    hew_analysis::calls::collect_calls_in_parse_result(&parsed)
        .iter()
        .flat_map(|call| &call.labels)
        .any(matches)
        || hew_analysis::calls::spawn_labels(&parsed)
            .iter()
            .any(matches)
        || parsed.program.items.iter().any(|(item, _)| {
            matches!(item, Item::Supervisor(supervisor)
                if supervisor
                    .children
                    .iter()
                    .filter_map(|child| child.wired_to.as_ref())
                    .flatten()
                    .any(|(key, _)| wired(key)))
        })
}

fn superseded(path: &Path) -> RenameError {
    refused(
        path,
        "open documents changed during rename; retry the request",
    )
}

/// Check independent roots concurrently, but consume their evidence in source
/// order. Each worker owns its batch and can have just one result outstanding.
/// Dropping the receivers on refusal releases every waiting worker.
pub(super) fn check_files(
    sources: &[&Source],
    overlay: &hew_compile::SourceSet,
    pkg_paths: &[PathBuf],
    checkpoint: Option<&hew_compile::SourceAnalysisBatch>,
    current: &(dyn Fn() -> bool + Sync),
    mut visit: impl FnMut(&Path, &Checked) -> Result<(), RenameError>,
) -> Result<(), RenameError> {
    // Each worker retains its own dependency checkpoints and compiler stack.
    const MAX_WORKERS: usize = 8;
    let workers = std::thread::available_parallelism()
        .map_or(1, usize::from)
        .min(MAX_WORKERS)
        .min(sources.len());
    if workers < 2 {
        let mut checks = Checks::new(overlay, pkg_paths, checkpoint);
        for source in sources {
            if !current() {
                return Err(superseded(&source.path));
            }
            visit(&source.path, &checks.check(source))?;
        }
        return Ok(());
    }

    // Seal the first dependency closure once before the workers fork. In
    // particular a hundred importers must not bootstrap it eight times.
    let mut initial = Checks::new(overlay, pkg_paths, checkpoint);
    let (first, sources) = sources.split_first().expect("multiple sources");
    if !current() {
        return Err(superseded(&first.path));
    }
    visit(&first.path, &initial.check(first))?;
    let checkpoint = Some(&initial.batch);

    // Assign roots in turn, keeping adjacent directory peers together. This
    // only routes work. Checks still decides which results a peer may use.
    let options = super::frontend_options(overlay, pkg_paths);
    let mut queues = Vec::with_capacity(workers);
    let mut order = Vec::with_capacity(sources.len());
    let mut previous = None;
    let mut worker = 0;
    for &source in sources {
        if !current() {
            return Err(superseded(&source.path));
        }
        let entry = hew_compile::module_membership(&source.path, &options)
            .filter(hew_types::module_registry::ModuleMembership::checks_as_directory_module)
            .map(|module| module.entry);
        if !order.is_empty() && (entry.is_none() || entry != previous) {
            worker = (worker + 1) % workers;
        }
        previous = entry;
        if worker == queues.len() {
            queues.push(Vec::new());
        }
        queues[worker].push(source);
        order.push(worker);
    }
    std::thread::scope(|scope| {
        let mut results = Vec::new();
        for queue in queues {
            let (send, receive) = std::sync::mpsc::sync_channel(0);
            let path = &queue[0].path;
            std::thread::Builder::new()
                .stack_size(hew_compile::COMPILER_STACK_SIZE)
                .spawn_scoped(scope, move || {
                    let mut checks = Checks::new(overlay, pkg_paths, checkpoint);
                    for source in queue {
                        if !current() || send.send(Box::new(checks.check(source))).is_err() {
                            break;
                        }
                    }
                })
                .map_err(|error| refused(path, error.to_string()))?;
            results.push(receive);
        }
        for (source, worker) in sources.iter().zip(order) {
            let checked = results[worker]
                .recv()
                .map_err(|_| superseded(&source.path))?;
            if !current() {
                return Err(superseded(&source.path));
            }
            visit(&source.path, &checked)?;
        }
        Ok(())
    })
}

impl Proof {
    /// Whether the proof reads only files that the rename already read.
    pub(super) fn is_small(&self) -> bool {
        self.files
            .keys()
            .all(|path| *path == self.planned.path || !self.edits.of(path).is_empty())
    }

    /// Every declaration that takes the new name must be in a file that this
    /// rename can edit.
    fn refuse_declarations_left(&self, family: &[Referent]) -> Result<(), RenameError> {
        for declaration in family {
            if let Referent::Written(source, span) = declaration {
                if !self.edits.touches(source, *span) {
                    return Err(refused(
                        source,
                        format!(
                            "`{}` is declared here, outside the files this rename can change",
                            self.names.old
                        ),
                    ));
                }
            }
        }
        Ok(())
    }

    /// The proved edits as the client applies them.
    fn workspace_edit(&self) -> WorkspaceEdit {
        let changes = self
            .files
            .iter()
            .filter(|(path, _)| !self.edits.of(path).is_empty())
            .map(|(path, source)| {
                let lines = compute_line_offsets(&source.text);
                let edits = self
                    .edits
                    .of(path)
                    .iter()
                    .map(|edit| TextEdit {
                        range: offset_range_to_lsp(
                            &source.text,
                            &lines,
                            edit.span.start,
                            edit.span.end,
                        ),
                        new_text: edit.new_text.clone(),
                    })
                    .collect();
                (source.uri.clone(), edits)
            })
            .collect();
        WorkspaceEdit {
            changes: Some(changes),
            ..WorkspaceEdit::default()
        }
    }

    /// Edit every use of the declaration, and accept the edits when they change
    /// what no name means.
    pub(super) fn prove(
        mut self,
        roots: Option<Vec<PathBuf>>,
        pkg_paths: &[PathBuf],
        current: &(dyn Fn() -> bool + Sync),
    ) -> Result<PlannedRename, RenameError> {
        let mut before = BTreeMap::new();
        // Files that only a trait can tie to the target.
        let mut beside = HashSet::new();
        // Any other file can only depend on a method through its name, or
        // through a trait that declares it.
        let by_name_only = self.project.as_ref().is_some_and(|project| {
            !super::traits::declare_method(&self.names, &project.sources, &self.overlay, pkg_paths)
        });
        // The file that was asked about is checked already, and holds what most
        // often refuses a rename.
        let (queried, others): (Vec<_>, Vec<_>) = self
            .files
            .values()
            .filter(|source| {
                !by_name_only
                    || !self.edits.of(&source.path).is_empty()
                    || self.names.occur_in(&source.text)
            })
            .partition(|source| source.path == self.queried.0);
        let mut observe = |path: &Path, checked: &Checked| {
            let edited = !self.edits.of(path).is_empty();
            if let Some(target) = self.target.as_ref().filter(|_| !edited) {
                if !target.is_seen_from(path, checked) {
                    if !target.is_reached_through_trait(checked, &self.names) {
                        return Ok(());
                    }
                    beside.insert(path.to_path_buf());
                }
            }
            let found = sightings(path, checked, &self.overlay, &self.names)?;
            // Another file that does not resolve cannot be shown to use the
            // new name either, but it is not this rename that breaks it.
            if edited || checked.resolved || found.has_old_name() {
                before.insert(path.to_path_buf(), found);
            }
            Ok(())
        };
        for source in queried {
            let path = &source.path;
            if !current() {
                return Err(superseded(path));
            }
            observe(path, &self.queried.1)?;
        }
        let checkpoint = self.queried.1.checkpoint.as_ref();
        check_files(
            &others,
            &self.overlay,
            pkg_paths,
            checkpoint,
            current,
            observe,
        )?;
        if let Some(target) = &self.target {
            let family = target.family(&before);
            for (path, found) in &before {
                self.edits
                    .insert(path.clone(), found.uses(&self.names, target, &family));
            }
            self.refuse_declarations_left(&family)?;
            before.retain(|path, _| !beside.contains(path) || !self.edits.of(path).is_empty());
        }
        for (path, found) in &before {
            found.refuse_unexplained(path, &self.names, self.target.as_ref(), &self.edits)?;
        }
        self.planned.edit = Some(self.workspace_edit());
        let mut overlay = self.overlay;
        let mut proposed = self.files;
        for (path, source) in &mut proposed {
            source.text = apply(&source.text, self.edits.of(path));
            if let Some(spelled) = source.uri.to_checked_file_path() {
                overlay.insert(spelled.into_owned(), source.text.clone());
            }
            overlay.insert(path.clone(), source.text.clone());
        }
        let sources: Vec<_> = before.keys().map(|path| &proposed[path]).collect();
        check_files(
            &sources,
            &overlay,
            pkg_paths,
            checkpoint,
            current,
            |path, checked| before[path].verify(path, checked, &overlay, &self.names, &self.edits),
        )?;
        let Some(project) = self.project else {
            return Ok(self.planned);
        };
        verify_source_snapshot(
            &self.planned.path,
            &project.sources,
            &project.root_paths,
            &project.open,
        )?;
        Ok(PlannedRename {
            roots,
            physical_snapshot: Some(ProjectSnapshot {
                roots: project
                    .root_paths
                    .iter()
                    .map(|root| physical_path(root))
                    .collect(),
                sources: project.sources,
                root_paths: project.root_paths,
            }),
            ..self.planned
        })
    }
}

impl Sightings {
    fn has_old_name(&self) -> bool {
        self.tokens
            .iter()
            .any(|sighting| sighting.spelling != Spelling::New)
    }
}
