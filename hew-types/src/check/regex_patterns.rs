//! An arm can bind a single record whose fields are its named groups.

use super::{
    ArmResolution, Checker, PatternKind, PayloadBinding, ScrutineeRead, Span, SpanKey, Ty, TypeDef,
    TypeDefKind, TypeErrorKind,
};
use crate::{DeclarationKind, DeclarationOccurrence, NominalHead, NominalId, TypeHead};
use hew_parser::ast::{Ident, Spanned};

impl Checker {
    pub(super) fn bind_regex_pattern(
        &mut self,
        pattern: &str,
        groups: &[hew_parser::ast::RegexCapture],
        binding: Option<&Spanned<Ident>>,
        ty: &Ty,
        span: &Span,
        alternative: Option<&Ty>,
    ) {
        if !matches!(ty, Ty::String | Ty::Var(_) | Ty::Error) {
            self.report_error(
                TypeErrorKind::RegexPatternNotString {
                    actual_ty: ty.user_facing().to_string(),
                },
                span,
                format!(
                    "regex pattern requires a string, got `{}`",
                    ty.user_facing()
                ),
            );
        }
        let mut payload_bindings = Vec::new();
        let mut group_indices = Vec::new();
        let mut fields = Vec::new();
        match regex::Regex::new(pattern) {
            Ok(_) => {
                for group in groups {
                    let name = group.name.name.as_str();
                    let tokens = hew_lexer::lex(name);
                    if name == "_"
                        || !matches!(&tokens[..], [(token, token_span)] if token_span.start == 0 && token_span.end == name.len() && hew_parser::parser::Parser::is_ident_token(token))
                    {
                        let error = format!("regex capture `{name}` needs a valid Hew field name");
                        self.report_error(
                            TypeErrorKind::InvalidRegexLiteral {
                                pattern: pattern.to_owned(),
                                error: error.clone(),
                            },
                            &group.span,
                            error,
                        );
                        continue;
                    }
                    if binding.is_none() {
                        continue;
                    }
                    let capture_ty = if group.required {
                        Ty::String
                    } else {
                        Ty::option(Ty::String)
                    };
                    group_indices.push(group.index);
                    fields.push((name.to_owned(), capture_ty));
                }
                if let Some((name, definition)) = binding {
                    // Each alternative uses the first record's layout, but its
                    // own engine indices (including any unnamed groups).
                    let object = if let Some((object, indices)) = alternative.and_then(|object| {
                        let record = self.head_type_def(object.head()?)?;
                        if record.fields.len() != fields.len() {
                            return None;
                        }
                        let indices = record
                            .field_order
                            .iter()
                            .map(|name| {
                                let index = fields.iter().position(|(field, ty)| {
                                    field == name && ty == &record.fields[name]
                                })?;
                                Some(group_indices[index])
                            })
                            .collect::<Option<Vec<_>>>()?;
                        Some((object.clone(), indices))
                    }) {
                        group_indices = indices;
                        object
                    } else {
                        self.regex_match_type(definition, fields)
                    };
                    self.env
                        .define_with_span(*name, object.clone(), false, definition.clone());
                    self.record_local_resolution(*name, definition);
                    payload_bindings.push(PayloadBinding {
                        field_idx: 0,
                        binding_name: name.to_string(),
                        def_span: Some(definition.clone()),
                        ty: object,
                    });
                }
            }
            Err(error) => self.report_error(
                TypeErrorKind::InvalidRegexLiteral {
                    pattern: pattern.to_owned(),
                    error: error.to_string(),
                },
                span,
                format!("invalid regex pattern: {error}"),
            ),
        }
        self.pending_pattern_resolutions.insert(
            SpanKey::in_module(span, self.current_module_idx),
            ArmResolution {
                pattern_kind: PatternKind::Regex { group_indices },
                variant_match: None,
                payload_bindings,
                payload_variant_patterns: Vec::new(),
                scrutinee_read: ScrutineeRead::Value,
            },
        );
    }

    pub(super) fn is_regex_match_object(&self, ty: &Ty) -> bool {
        self.pending_pattern_resolutions.values().any(|resolution| {
            matches!(resolution.pattern_kind, PatternKind::Regex { .. })
                && resolution
                    .payload_bindings
                    .first()
                    .is_some_and(|binding| &binding.ty == ty)
        })
    }

    /// Use the binding occurrence as the record identity. Its internal path
    /// cannot be spelled in source. Ordinary record lookup, layout and drop
    /// then share the same ordered field table.
    fn regex_match_type(&mut self, span: &Span, fields: Vec<(String, Ty)>) -> Ty {
        let module = self.current_declaration_module();
        let occurrence = DeclarationOccurrence::new(module, span, DeclarationKind::Record, 0);
        let path = format!(
            "$regex_match_{}_{}_{}",
            self.current_module_idx, span.start, span.end
        );
        let id = self
            .defs
            .declare(occurrence, Ident::new("RegexMatch"), None, path.clone())
            .expect("a regex binding owns one synthetic record");
        let nominal = NominalId::of_declaration(id);
        let members = fields
            .iter()
            .map(|(name, ty)| format!("{name}: {}", ty.user_facing()))
            .collect::<Vec<_>>()
            .join(", ");
        let spelling = format!("regex match object {{ {members} }}");
        self.type_defs.insert(
            nominal,
            TypeDef {
                kind: TypeDefKind::Record,
                name: path,
                type_params: Vec::new(),
                bounds: super::ParamBounds::default(),
                field_order: fields.iter().map(|(name, _)| name.clone()).collect(),
                fields: fields.into_iter().collect(),
                variants: std::collections::HashMap::new(),
                implicit_variant_fields: std::collections::HashMap::new(),
                methods: std::collections::HashMap::new(),
                doc_comment: None,
                is_indirect: false,
            },
        );
        Ty::named_head(
            TypeHead::Nominal(NominalHead::new(nominal, &spelling)),
            Vec::new(),
        )
    }
}
