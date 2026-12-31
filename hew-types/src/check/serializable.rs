//! Checker entry points to the one serialization admission check,
//! `TypeFactService::data_error`, and the per-declaration serial layouts it
//! and every codec read. The facade bound, the remote-actor gates and the
//! `#[wire]` declaration check all ask it, so SIR's codec plan never meets a
//! value the checker admitted without a shape.

use rustc_hash::{FxHashMap as HashMap, FxHashSet as HashSet};
use std::collections::BTreeMap;

use hew_codec::Member;
use hew_parser::ast::{SerialField, Span, TypeBodyItem, TypeDecl, VariantKind};

use super::{Checker, TypeErrorKind};
use crate::data_shape::{NotData, SerialLayout, SerialMember};
use crate::traits::MarkerTrait;
use crate::{ResolvedTy, Ty, TypeFactService};

impl Checker {
    /// What the data checks read. It copies the declaration tables, so one
    /// value serves every type of a declaration.
    pub(super) fn data_facts(&self) -> TypeFactService {
        TypeFactService::new(self.type_fact_context(), BTreeMap::new())
    }

    fn data_error(
        &self,
        facts: &TypeFactService,
        ty: &ResolvedTy,
        tagged: bool,
    ) -> Option<NotData> {
        let param = |param: crate::ParamHead, marker: MarkerTrait| {
            self.param_carries_marker(param.id, marker)
        };
        facts.data_error(ty, tagged, &param)
    }

    /// Whether the codecs can encode and decode the concrete `ty`.
    pub(super) fn is_serializable(&self, ty: &ResolvedTy) -> bool {
        self.data_error(&self.data_facts(), ty, false).is_none()
    }

    pub(super) fn is_generatable(&self, ty: &ResolvedTy) -> bool {
        self.data_facts().property_error(ty).is_none()
    }

    /// Why `ty` cannot cross to a remote actor: it is not data, or a record
    /// or enum it reaches has no `#[wire]` tags.
    pub(super) fn remote_payload_error(
        &self,
        facts: &TypeFactService,
        ty: &ResolvedTy,
    ) -> Option<NotData> {
        self.data_error(facts, ty, true)
    }

    /// `ty: Serializable` in bound position.
    pub(super) fn satisfies_serializable(&self, ty: &Ty) -> bool {
        let ty = self.subst.resolve(ty).materialize_literal_defaults();
        // An unsettled type is decided when inference settles; an errored
        // one already carries its diagnostic.
        if ty.has_inference_var() || matches!(ty, Ty::Error) {
            return true;
        }
        let ty = self.normalize_for_use(&ty);
        ResolvedTy::from_ty(&ty).is_ok_and(|ty| self.is_serializable(&ty))
    }

    /// Why a checked type failed its `Serializable` bound.
    pub(super) fn not_serializable_explanation(&self, ty: &Ty) -> Option<String> {
        let ty = self.normalize_for_use(&self.subst.resolve(ty).materialize_literal_defaults());
        let concrete = ResolvedTy::from_ty(&ty).ok()?;
        self.data_error(&self.data_facts(), &concrete, false)
            .map(|error| Self::not_data_reason(&format!("`{}`", ty.user_facing()), &error))
    }

    /// The `E_NOT_SERIALIZABLE` message for `owner` reaching `error`.
    pub(super) fn not_data_message(owner: &str, error: &NotData) -> String {
        format!(
            "E_NOT_SERIALIZABLE: {}",
            Self::not_data_reason(owner, error)
        )
    }

    /// Why `owner` is not data: the value it reaches and where.
    pub(super) fn not_data_reason(owner: &str, error: &NotData) -> String {
        format!(
            "{owner} reaches `{}`{}, {}",
            error.ty.user_facing(),
            if error.path.is_empty() {
                String::new()
            } else {
                format!(" at `{}`", error.path)
            },
            error.describe()
        )
    }

    /// Refuse a `#[wire]` declaration whose members are not data.
    pub(super) fn validate_wire_type_encoding(
        &mut self,
        identity: &str,
        members: Vec<(String, Ty, hew_parser::ast::Span)>,
    ) {
        let facts = self.data_facts();
        for (member, ty, span) in members {
            let ty = self.normalize_for_use(&ty);
            // A declaration fixes member identities; its concrete instantiation
            // fixes payload encodability. Codec calls and actor boundaries check
            // the substituted shape through the same data admission service.
            if ty.has_type_parameters() {
                continue;
            }
            let Ok(ty) = ResolvedTy::from_ty(&ty) else {
                continue;
            };
            if let Some(error) = self.data_error(&facts, &ty, false) {
                self.report_error(
                    TypeErrorKind::BoundsNotSatisfied,
                    &span,
                    Self::not_data_message(
                        &format!(
                            "{member} of `#[wire]` type `{}`",
                            crate::short_name(identity)
                        ),
                        &error,
                    ),
                );
            }
        }
    }

    /// Publish the text keys, tags and flags of a data record or enum. A
    /// resource, linear or opaque declaration has none and is never data.
    #[expect(
        clippy::too_many_lines,
        reason = "fields and variants share the declaration's case, tags and presence rules"
    )]
    pub(super) fn register_serial_layout(&mut self, td: &TypeDecl) {
        if self.refuse_repeated_members(td) {
            return;
        }
        if td.resource_marker != hew_parser::ast::ResourceMarker::None || td.is_opaque {
            return;
        }
        let Some(declaration) = self
            .type_declaration_identity(td)
            .map(crate::NominalId::of_declaration)
        else {
            return;
        };
        let Some(type_def) = self.type_defs.get(&declaration).cloned() else {
            return;
        };
        let case = td.serial_case;
        let key = |name: &str| serial_key(name, case);
        let is_option = |ty: Option<&Ty>| ty.is_some_and(|ty| ty.as_option().is_some());
        let tagged = td.wire.is_some();
        let mut members = Vec::new();
        let mut field_tags = td.wire.iter().flat_map(|wire| wire.field_meta.iter());
        for item in &td.body {
            match item {
                TypeBodyItem::Field {
                    name,
                    attributes,
                    ty,
                    ..
                } => {
                    let options = SerialField::of(attributes);
                    let field_ty = type_def.fields.get(name.name.as_str());
                    let meta = field_tags.next();
                    let mut flags = match meta {
                        Some(meta) if meta.is_optional => Member::ACCEPT_ABSENT | Member::OMIT_NULL,
                        None if is_option(field_ty) => Member::ACCEPT_ABSENT,
                        _ => 0,
                    };
                    if options.skip {
                        if !is_option(field_ty) {
                            self.report_error(
                                TypeErrorKind::SerialSkip,
                                &ty.1,
                                format!(
                                    "`#[serial(skip)]` field `{name}` must be an \
                                     `Option`: a skipped field decodes as `None`"
                                ),
                            );
                        }
                        flags |= Member::SKIP | Member::ACCEPT_ABSENT;
                    }
                    members.push(SerialMember {
                        key: options.key.unwrap_or_else(|| key(name.name.as_str())),
                        tag: meta.map_or(0, |meta| u64::from(meta.field_number)),
                        flags,
                        fields: Vec::new(),
                    });
                }
                TypeBodyItem::Variant(variant) => {
                    if !tagged && variant.tag.is_some() {
                        self.report_error(
                            TypeErrorKind::WireVariantTag,
                            &variant.span,
                            format!(
                                "variant `{}` has a tag but `{}` is not `#[wire]`. Remove the tag \
                                 or mark the enum with `#[wire]`",
                                variant.name, td.name
                            ),
                        );
                    }
                    let fields = match type_def.variants.get(variant.name.name.as_str()) {
                        Some(super::VariantDef::Struct(fields)) => fields
                            .iter()
                            .map(|(field, field_ty)| SerialMember {
                                key: key(field),
                                tag: 0,
                                flags: if is_option(Some(field_ty)) {
                                    Member::ACCEPT_ABSENT
                                } else {
                                    0
                                },
                                fields: Vec::new(),
                            })
                            .collect(),
                        _ => Vec::new(),
                    };
                    members.push(SerialMember {
                        key: key(variant.name.name.as_str()),
                        tag: variant.tag.map_or(0, u64::from),
                        flags: if matches!(variant.kind, VariantKind::Unit) {
                            0
                        } else {
                            Member::PAYLOAD
                        },
                        fields,
                    });
                }
            }
        }
        self.refuse_key_collisions(td, &members);
        let mut reserved = td
            .wire
            .iter()
            .flat_map(|wire| &wire.reserved)
            .flat_map(|group| group.numbers.iter().copied().map(u64::from))
            .collect::<Vec<_>>();
        reserved.sort_unstable();
        self.serial_layouts.insert(
            declaration,
            SerialLayout {
                tagged,
                reserved,
                version: td.wire.as_ref().and_then(|wire| wire.version),
                open: tagged && td.is_open,
                positional: false,
                members,
            },
        );
    }

    /// A positional record encodes as a sequence of its fields; a named one
    /// as a record keyed by its field names.
    pub(super) fn register_record_serial_layout(
        &mut self,
        identity: &str,
        positional: bool,
        type_def: &super::TypeDef,
    ) {
        if let Some(declaration) = self
            .lookup_declaration(identity)
            .map(crate::NominalId::of_declaration)
        {
            let members = type_def
                .field_order
                .iter()
                .map(|name| SerialMember {
                    key: name.clone(),
                    tag: 0,
                    flags: if type_def
                        .fields
                        .get(name)
                        .is_some_and(|ty| ty.as_option().is_some())
                    {
                        Member::ACCEPT_ABSENT
                    } else {
                        0
                    },
                    fields: Vec::new(),
                })
                .collect();
            self.serial_layouts.insert(
                declaration,
                SerialLayout {
                    tagged: false,
                    version: None,
                    reserved: Vec::new(),
                    open: false,
                    positional,
                    members,
                },
            );
        }
    }

    /// Refuse a field or variant declared twice. A type with one has no
    /// layout: its two members would answer to one name.
    fn refuse_repeated_members(&mut self, td: &TypeDecl) -> bool {
        let mut seen: HashMap<&str, &Span> = HashMap::default();
        let mut repeated = false;
        for item in &td.body {
            let (what, name, span) = match item {
                TypeBodyItem::Field { name, span, .. } => ("field", name, span),
                TypeBodyItem::Variant(variant) => ("variant", &variant.name, &variant.span),
            };
            if let Some(first) = seen.get(name.name.as_str()) {
                repeated = true;
                self.report_error_with_note(
                    TypeErrorKind::DuplicateDefinition,
                    span,
                    format!("type `{}` declares {what} `{name}` twice", td.name),
                    first,
                    "first declared here".to_string(),
                );
            } else {
                seen.insert(name.name.as_str(), span);
            }
        }
        repeated
    }

    fn refuse_key_collisions(&mut self, td: &TypeDecl, members: &[SerialMember]) {
        let mut seen = HashSet::default();
        for member in members {
            if !seen.insert(member.key.as_str()) {
                let (what, help) = if td.kind == hew_parser::ast::TypeDeclKind::Enum {
                    ("variants", "rename one variant so the two text keys differ")
                } else {
                    (
                        "fields",
                        "give one field a unique text key with `#[serial(key = \"other_name\")]`",
                    )
                };
                let span = self
                    .type_def_spans
                    .get(td.name.name.as_str())
                    .cloned()
                    .unwrap_or(0..0);
                self.report_error_with_suggestions(
                    TypeErrorKind::SerialKeyCollision,
                    &span,
                    format!(
                        "two {what} of `{}` share the text key `{}`",
                        td.name, member.key
                    ),
                    vec![help.to_string()],
                );
            }
        }
    }
}

/// A declared name's text key under the type's `#[serial(case)]`.
fn serial_key(name: &str, case: Option<hew_parser::ast::NamingCase>) -> String {
    use heck::{ToKebabCase, ToLowerCamelCase, ToShoutySnakeCase, ToSnakeCase, ToUpperCamelCase};
    use hew_parser::ast::NamingCase;
    match case {
        None => name.to_owned(),
        Some(NamingCase::CamelCase) => name.to_lower_camel_case(),
        Some(NamingCase::PascalCase) => name.to_upper_camel_case(),
        Some(NamingCase::SnakeCase) => name.to_snake_case(),
        Some(NamingCase::ScreamingSnake) => name.to_shouty_snake_case(),
        Some(NamingCase::KebabCase) => name.to_kebab_case(),
    }
}
