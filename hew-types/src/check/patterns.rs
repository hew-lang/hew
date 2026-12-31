#[allow(
    clippy::wildcard_imports,
    reason = "submodules mirror the legacy check namespace during the split"
)]
use super::*;

fn or_branch_bound_names(
    before: &crate::env::TypeEnv,
    after: &crate::env::TypeEnv,
) -> HashSet<String> {
    // The set of names an or-pattern branch introduced is computed from the
    // authoritative binding result — the delta between the env before binding
    // the branch and the env after — rather than re-derived from pattern syntax
    // by casing. This removes the case heuristic from the binding-consistency
    // path entirely: a bare identifier counts as a binder iff
    // `bind_pattern` actually defined it (which it does only when the name does
    // not resolve as a constructor of the scrutinee type), so uppercase binders
    // (`FOO | BAR`) are detected and inconsistent constructors (`Red | Green`,
    // which bind nothing) are not. Regex match objects, struct-field shorthands, and
    // nested payload binders are all captured uniformly, with no duplication of
    // `bind_pattern`'s type recursion.
    //
    // A name counts as newly bound when it is absent from `before` or rebound to
    // a fresh binding id (shadowing within the same scope), so a branch that
    // re-binds an outer name to a different type is still observed.
    let before_ids: HashMap<Ident, crate::env::TypeBindingId> =
        before.current_scope_bindings().collect();
    after
        .current_scope_bindings()
        .filter(|(name, id)| before_ids.get(name) != Some(id))
        .map(|(name, _)| name.to_string())
        .collect()
}

fn sorted_pattern_bound_names(names: &HashSet<String>) -> Vec<String> {
    let mut names: Vec<_> = names.iter().cloned().collect();
    names.sort();
    names
}

/// The numeric value of a range-pattern bound: an integer, or a `char` as its
/// scalar value.
pub(super) fn range_bound_value(literal: &Literal) -> Option<i128> {
    match literal {
        Literal::Integer { value, .. } => Some(*value),
        Literal::Char(ch) => Some(i128::from(u32::from(*ch))),
        _ => None,
    }
}

/// A range pattern as written, for diagnostics.
pub(super) fn range_pattern_spelling(start: &Literal, end: &Literal, inclusive: bool) -> String {
    let bound = |literal: &Literal| match literal {
        Literal::Integer { value, .. } => value.to_string(),
        Literal::Char(ch) => format!("{ch:?}"),
        _ => String::new(),
    };
    let operator = if inclusive { "..=" } else { ".." };
    format!("{}{operator}{}", bound(start), bound(end))
}

fn literal_pattern_label(literal: &Literal) -> &'static str {
    match literal {
        Literal::Integer { .. } => "integer literal",
        Literal::Float(_) => "float literal",
        Literal::String(_) => "string literal",
        Literal::Bool(_) => "bool literal",
        Literal::Char(_) => "char literal",
        Literal::Duration(_) => "duration literal",
    }
}

fn literal_pattern_matches_type(literal: &Literal, ty: &Ty) -> bool {
    match literal {
        Literal::Integer { .. } => ty.is_integer(),
        Literal::Float(_) => ty.is_float(),
        Literal::String(_) => matches!(ty, Ty::String),
        Literal::Bool(_) => matches!(ty, Ty::Bool),
        Literal::Char(_) => matches!(ty, Ty::Char),
        Literal::Duration(_) => matches!(ty, Ty::Duration),
    }
}

/// Retain the scrutinee's inference identity from this elaboration. Nested
/// variant, field and tuple patterns reach this point with their payload type.
#[derive(Clone, Debug)]
pub(super) struct DeferredLiteralPattern {
    literal: Literal,
    scrutinee: Ty,
    span: Span,
    source_module: Option<String>,
}

/// Validate a literal pattern once its scrutinee has a concrete type.
fn literal_pattern_error(
    literal: &Literal,
    ty: &Ty,
    span: &Span,
    pointer_width: u8,
) -> Option<TypeError> {
    if matches!(ty, Ty::Error | Ty::Var(_)) {
        return None;
    }
    let expected = ty.user_facing().to_string();
    let invalid = |message| TypeError::new(TypeErrorKind::RangePattern, span.clone(), message);
    if let Literal::Integer { value, .. } = literal {
        if let Some((lo, hi)) = integer_type_range(ty, pointer_width) {
            if *value < 0 && ty.is_unsigned() {
                return Some(invalid(format!(
                    "negative literal `{value}` cannot be used as pattern for unsigned scrutinee type `{expected}`"
                )));
            }
            if !integer_fits_type(*value, ty, pointer_width) {
                return Some(invalid(format!(
                    "integer literal `{value}` does not fit in match scrutinee type `{expected}` (range {lo}..={hi})"
                )));
            }
        }
    }
    if let Literal::Float(value) = literal {
        if !ty.is_float() {
            return Some(invalid(format!(
                "float literal pattern cannot be used for scrutinee type `{expected}`"
            )));
        }
        if !super::util::float_fits_type(*value, ty) {
            return Some(invalid(format!(
                "float literal `{value}` does not fit in match scrutinee type `{expected}`"
            )));
        }
    }
    if literal_pattern_matches_type(literal, ty) {
        return None;
    }
    let actual = literal_pattern_label(literal);
    let message = format!("literal pattern `{actual}` cannot match scrutinee type `{expected}`");
    Some(TypeError::new(
        TypeErrorKind::Mismatch {
            expected,
            actual: actual.to_owned(),
        },
        span.clone(),
        message,
    ))
}

/// The place an enum pattern tests, resolved before its binders are in scope.
struct VariantPlace {
    owner: crate::env::TypeBindingId,
    path: crate::env::PlacePath,
    /// Whether the owner tracks a move out of `path`.
    tracked: bool,
}

impl Checker {
    fn check_literal_pattern(&mut self, literal: &Literal, scrutinee: &Ty, span: &Span) {
        let source_module = self.current_diagnostic_source_module();
        if scrutinee.is_numeric_literal() || matches!(scrutinee, Ty::Var(_)) {
            match literal {
                Literal::Integer { .. } => self.require_integer_class(scrutinee, span),
                Literal::Float(_) => self.expect_type(&Ty::float_literal(), scrutinee, span),
                _ => {}
            }
            self.deferred_literal_patterns.push(DeferredLiteralPattern {
                literal: literal.clone(),
                scrutinee: scrutinee.clone(),
                span: span.clone(),
                source_module,
            });
        } else if let Some(mut error) =
            literal_pattern_error(literal, scrutinee, span, self.pointer_width())
        {
            error.source_module = source_module;
            self.errors.push(error);
        }
    }

    pub(super) fn check_settled_literal_patterns(&mut self) {
        let mut reported = HashSet::default();
        for pattern in std::mem::take(&mut self.deferred_literal_patterns) {
            let scrutinee = self
                .subst
                .resolve(&pattern.scrutinee)
                .materialize_literal_defaults();
            if let Some(mut error) = literal_pattern_error(
                &pattern.literal,
                &scrutinee,
                &pattern.span,
                self.pointer_width(),
            ) {
                if !reported.insert((
                    pattern.source_module.clone(),
                    pattern.span,
                    error.message.clone(),
                )) {
                    continue;
                }
                error.source_module = pattern.source_module;
                self.errors.push(error);
            }
        }
    }
}

/// Extract the single binding name introduced by a sub-pattern, if any.
///
/// Returns `Some(name)` for any plain unqualified `Identifier` — both
/// lowercase and uppercase — because qualified names (containing `::`) are
/// always constructor paths, while bare names (of any casing) bind a new
/// variable.
///
/// Returns `None` for wildcards, literals, qualified identifiers,
/// constructors, structs, tuples, and or-patterns — those either introduce
/// no name, or introduce names the caller handles recursively.
///
/// This is intentionally shallow (top-level only) so the caller decides
/// whether to recurse into constructor payloads.
fn binding_name_for_pattern(pattern: &Pattern) -> Option<Ident> {
    match pattern {
        Pattern::Identifier(name) if !name.name.as_str().contains("::") => Some(*name),
        _ => None,
    }
}

pub(super) fn nominal_path_leaf(path: &hew_parser::ast::Path) -> Option<&str> {
    path.segments.last().map(|(ident, _)| ident.name.as_str())
}

/// The forms a tuple variant's payload holds, shown with every refusal of one.
const PAYLOAD_SUBPATTERN_NOTE: &str = "a variant payload holds bindings (`x`), wildcards \
     (`_`), literals, constructor patterns, and tuple or record destructures made of \
     bindings, wildcards and further destructures; test any other part with an arm guard";

/// The forms a struct variant's fields hold, shown with every refusal of one.
const STRUCT_VARIANT_FIELD_NOTE: &str = "a struct variant's fields hold bindings (`x`), \
     wildcards (`_`), literals, constructor patterns, and tuple or record destructures made \
     of bindings, wildcards and further destructures; test any other part with an arm guard";

/// The supported forms inside a nested constructor's payload.
const NESTED_CONSTRUCTOR_PAYLOAD_NOTE: &str = "a nested constructor's payload supports bindings \
     (`x`), wildcards (`_`), literal predicates and further nested constructors; test any \
     other part with an arm guard";

/// Classify the payload subpattern kind label for use in
/// `UnsupportedPayloadSubpattern` diagnostics.
///
/// Returns `None` when the subpattern is a supported binding, wildcard, or
/// literal predicate.
/// Returns `Some(label)` for unsupported forms that must be rejected.
fn unsupported_payload_subpattern_label(
    checker: &mut Checker,
    pattern: &Pattern,
) -> Option<&'static str> {
    match pattern {
        // Qualified identifier — always a constructor path in subpattern position.
        // Bare identifiers (any casing) are resolved against the slot type by the
        // CALL SITE via `resolve_variant_match` before this function is reached.
        // Returning `None` here is the safe default for any call site that has not
        // yet added the resolution guard (false-accept rather than false-reject).
        Pattern::Identifier(name) if name.name.as_str().contains("::") => {
            Some("nested constructor")
        }
        // Plain binding (bare identifier), wildcard and literal predicates are
        // supported or deferred to the call site.
        Pattern::Wildcard
        | Pattern::Literal(_)
        | Pattern::Range { .. }
        | Pattern::Identifier(_) => None,
        // Named aggregate payload destructures are supported when they cannot
        // fail: HIR binds the aggregate slot to a temp and destructures it into
        // plain bindings, so every leaf inside must be a binding or wildcard.
        // Shorthand `{ a, b }` has no such HIR route, so it stays refused.
        Pattern::Tuple(elements) => elements
            .iter()
            .find_map(|(element, _)| refutable_destructure_leaf_label(checker, element)),
        Pattern::NominalPath {
            path,
            payload: Some(payload),
        } if checker.pattern_names_record(path) => payload
            .record_fields()
            .iter()
            .filter_map(|field| field.pattern.as_ref())
            .find_map(|(field, _)| refutable_destructure_leaf_label(checker, field)),
        Pattern::RecordShorthand { .. } => Some("record shorthand"),
        Pattern::NominalPath { .. } | Pattern::ContextVariant(_) => Some("nested constructor"),
        Pattern::Or(_) => Some("or-pattern"),
        // Regex literals are only legal as top-level match-arm predicates
        // (scrutinee must be `string`). A regex in payload subpattern
        // position makes no semantic sense; reject as unsupported.
        Pattern::Regex { .. } => Some("regex pattern"),
    }
}

/// Name the form a nested constructor's payload refuses: anything but a
/// binding, a wildcard, a literal or a further constructor.
fn nested_constructor_payload_label(checker: &mut Checker, pattern: &Pattern) -> &'static str {
    match pattern {
        Pattern::NominalPath {
            path,
            payload: Some(_),
        } if checker.pattern_names_record(path) => "record destructure",
        Pattern::RecordShorthand { .. } => "record shorthand",
        Pattern::Tuple(_) => "tuple destructure",
        Pattern::Or(_) => "or-pattern",
        Pattern::Regex { .. } => "regex pattern",
        Pattern::NominalPath { .. } | Pattern::ContextVariant(_) | Pattern::Identifier(_) => {
            "nested constructor"
        }
        Pattern::Wildcard => "wildcard",
        Pattern::Literal(_) => "literal",
        Pattern::Range { .. } => "range",
    }
}

/// Classify a pattern nested inside a payload aggregate destructure.
///
/// The destructure binds every element unconditionally, so only bindings,
/// wildcards and further destructures of the same kind are admitted. A
/// refutable leaf (literal, constructor, or-pattern or regex) would need a
/// predicate on a projection path, which the match lowering does not carry.
fn refutable_destructure_leaf_label(
    checker: &mut Checker,
    pattern: &Pattern,
) -> Option<&'static str> {
    match pattern {
        Pattern::Wildcard | Pattern::Identifier(_) => None,
        Pattern::Tuple(_) => unsupported_payload_subpattern_label(checker, pattern),
        Pattern::NominalPath {
            path,
            payload: Some(_),
        } if checker.pattern_names_record(path) => {
            unsupported_payload_subpattern_label(checker, pattern)
        }
        Pattern::RecordShorthand { .. } => Some("record shorthand"),
        Pattern::Literal(_) => Some("literal inside a destructure"),
        Pattern::Range { .. } => Some("range inside a destructure"),
        Pattern::NominalPath { .. } | Pattern::ContextVariant(_) => {
            Some("constructor inside a destructure")
        }
        Pattern::Or(_) => Some("or-pattern inside a destructure"),
        Pattern::Regex { .. } => Some("regex inside a destructure"),
    }
}

/// Classify subpatterns that are not yet safe for plain record/tuple project
/// patterns.
///
/// Literal predicates and nested variant patterns are supported for plain
/// record/tuple projects; call sites classify the latter through
/// [`Checker::nested_constructor_parts`] before reaching this function. The
/// constructor arms here catch a path that names no variant of the slot type.
/// Nested aggregate subpatterns remain fail-closed.
fn unsupported_project_subpattern_label(
    checker: &mut Checker,
    pattern: &Pattern,
) -> Option<&'static str> {
    match pattern {
        // Qualified identifier — always a constructor path in project position.
        // Bare identifiers are resolved against the slot type by the CALL SITE
        // via `resolve_variant_match` before this function is reached; returning
        // `None` here is the safe default for call sites that skip that guard.
        Pattern::Identifier(name) if name.name.as_str().contains("::") => {
            Some("nested constructor")
        }
        // Wildcard and bare identifiers: allowed or deferred to call site.
        Pattern::Wildcard
        | Pattern::Identifier(_)
        | Pattern::Literal(_)
        | Pattern::Range { .. } => None,
        Pattern::Tuple(pats) if pats.is_empty() => None,
        Pattern::NominalPath {
            path,
            payload: Some(_),
        } if checker.pattern_names_record(path) => Some("record destructure"),
        Pattern::NominalPath { .. } | Pattern::ContextVariant(_) => Some("nested constructor"),
        Pattern::RecordShorthand { .. } => Some("record shorthand"),
        Pattern::Tuple(_) => Some("tuple destructure"),
        Pattern::Or(_) => Some("or-pattern"),
        Pattern::Regex { .. } => Some("regex pattern"),
    }
}

/// Payload shape of one enum variant for exhaustiveness coverage.
pub(super) enum VariantPayloadShape {
    Unit,
    Tuple(Vec<Ty>),
    /// Struct-variant fields with their (substituted) resolved types, in
    /// declaration order, so coverage opens one column per field against its
    /// real payload type.
    Struct(Vec<(String, Ty)>),
}

#[derive(Clone, Copy)]
enum NestedConstructorPayload<'p> {
    Tuple(&'p [Spanned<Pattern>]),
    Record(&'p [hew_parser::ast::PatternField]),
}

impl Checker {
    /// Plain bindings must match every value of their checked product type.
    /// Match/if-let/let-else own explicit alternatives and use the same pattern
    /// checker without this admission rule.
    pub(super) fn binding_refutable_kind(
        &self,
        pattern: &Pattern,
        ty: &Ty,
    ) -> Option<&'static str> {
        let ty = self.normalize_for_use(ty);
        if matches!(ty, Ty::Error | Ty::Var(_)) {
            return None;
        }
        let fields = match pattern {
            Pattern::Wildcard => return None,
            Pattern::Identifier(name) => {
                return self
                    .let_identifier_is_unit_variant(name.name.as_str())
                    .then_some("enum variant pattern")
            }
            Pattern::Literal(_) => return Some("literal pattern"),
            Pattern::Range { .. } => return Some("range pattern"),
            Pattern::Regex { .. } => return Some("regex pattern"),
            Pattern::Or(_) => return Some("or-pattern"),
            Pattern::Tuple(elements) => {
                if let Ty::Tuple(types) = &ty {
                    return elements
                        .iter()
                        .zip(types)
                        .find_map(|((pattern, _), ty)| self.binding_refutable_kind(pattern, ty));
                }
                return None;
            }
            Pattern::NominalPath {
                payload: Some(payload),
                ..
            } if matches!(
                payload,
                hew_parser::ast::NominalPatternPayload::Record { .. }
            ) || self.is_record_ty(&ty) =>
            {
                payload.record_fields()
            }
            Pattern::RecordShorthand { fields, .. } => fields.as_slice().into(),
            Pattern::ContextVariant(_) | Pattern::NominalPath { .. } => {
                return Some("enum variant pattern")
            }
        };
        let definition = self.ty_type_def(&ty)?;
        if !matches!(definition.kind, TypeDefKind::Record | TypeDefKind::Struct) {
            // A braced path over an enum names one of its struct variants,
            // which can fail to match. Any other braced pattern over an enum
            // is refused for its shape when it is bound.
            return match pattern {
                Pattern::NominalPath { path, .. }
                    if nominal_path_leaf(path)
                        .is_some_and(|leaf| self.names_struct_variant_of(leaf, &ty)) =>
                {
                    Some("enum variant pattern")
                }
                _ => None,
            };
        }
        let args = match &ty {
            Ty::Named { args, .. } => args.as_slice(),
            _ => &[],
        };
        fields.iter().find_map(|field| {
            let (pattern, _) = field.pattern.as_ref()?;
            let field_ty = definition.fields.get(field.name.name.as_str())?;
            let field_ty =
                self.instantiate_type_def_member(field_ty, &definition.type_params, args);
            self.binding_refutable_kind(pattern, &field_ty)
        })
    }

    pub(super) fn require_irrefutable_binding(
        &mut self,
        pattern: &Spanned<Pattern>,
        ty: &Ty,
        context: &str,
    ) {
        if let Some(kind) = self.binding_refutable_kind(&pattern.0, ty) {
            self.report_error_with_suggestions(TypeErrorKind::RefutableFor, &pattern.1,
                format!("`{context}` requires an irrefutable binding; this {kind} can fail to match"),
                vec![format!("bind the complete value, then use `if let` or `match` inside the `{context}` body to select variants or values")]);
        }
    }

    /// Whether a record pattern's type name resolves to the scrutinee's own
    /// declaration. A scrutinee that is not a resolved nominal is left to the
    /// other pattern checks.
    fn record_pattern_names_scrutinee(
        &mut self,
        path: &hew_parser::ast::Path,
        ty: &Ty,
        span: &Span,
    ) -> bool {
        let Ty::Named { head, .. } = self.subst.resolve(ty) else {
            return true;
        };
        // An undeclared scrutinee type is reported by the field binding below.
        if !matches!(head, crate::TypeHead::Nominal(_)) || self.type_def_view().of(head).is_none() {
            return true;
        }
        let Some(written) = self.resolve_type_path_head(path) else {
            return false;
        };
        if let crate::TypeHead::Nominal(nominal) = written {
            if path.segments.len() > 1
                && !self.check_declaration_visible(nominal.id.declaration(), span)
            {
                return true; // The visibility diagnostic owns recovery.
            }
        }
        written == head
    }

    /// Whether `pattern` takes a value of the record type `ty` apart by its
    /// unnamed fields.
    pub(super) fn destructures_record(&self, pattern: &Pattern, ty: &Ty) -> bool {
        matches!(
            pattern,
            Pattern::NominalPath {
                payload: Some(_),
                ..
            }
        ) && self.is_record_ty(ty)
    }

    pub(super) fn is_record_ty(&self, ty: &Ty) -> bool {
        self.ty_type_def(ty).is_some_and(|definition| {
            matches!(definition.kind, TypeDefKind::Record | TypeDefKind::Struct)
        })
    }

    /// Whether a `Name { ... }` pattern names a record type, by the
    /// declaration its path resolves to. A struct variant is not a type, so
    /// its path never resolves to one, bare or qualified.
    fn pattern_names_record(&mut self, path: &hew_parser::ast::Path) -> bool {
        let Some(head) = self.resolve_type_path_head(path) else {
            return false;
        };
        self.type_def_view().of(head).is_some_and(|definition| {
            matches!(definition.kind, TypeDefKind::Record | TypeDefKind::Struct)
        })
    }

    /// Refuse a braced pattern on an enum, `Option`, `Result` or machine
    /// scrutinee that names none of its struct variants: a unit or tuple
    /// variant, a variant the type does not declare, the type's own name
    /// written as a record pattern, or record shorthand. Returns whether the
    /// pattern was refused, after its one diagnostic. A bare `Name { .. }`
    /// that names some other type is left to the record-pattern checks, which
    /// name both types.
    fn refuse_braced_variant_shape(
        &mut self,
        pattern: &Pattern,
        variant: &str,
        ty: &Ty,
        span: &Span,
    ) -> bool {
        let Some(variants) = self.enum_variant_payloads(ty) else {
            return false;
        };
        let scrutinee = ty.user_facing().to_string();
        if matches!(pattern, Pattern::RecordShorthand { .. }) {
            self.report_error_with_suggestions(
                TypeErrorKind::Mismatch {
                    expected: "record type".to_string(),
                    actual: scrutinee.clone(),
                },
                span,
                format!(
                    "record shorthand pattern cannot match `{scrutinee}`, which is not a \
                     record type"
                ),
                vec![format!(
                    "match the variants of `{scrutinee}`, such as `.Variant {{ .. }}` for a \
                     variant with named fields"
                )],
            );
            return true;
        }
        let shape = variants
            .into_iter()
            .find_map(|(name, shape)| (name == variant).then_some(shape));
        match shape {
            Some(VariantPayloadShape::Struct(_)) => false,
            Some(VariantPayloadShape::Unit) => {
                self.report_error_with_suggestions(
                    TypeErrorKind::PathKindMismatch,
                    span,
                    format!("variant `{variant}` of `{scrutinee}` has no fields to match"),
                    vec![format!("write `.{variant}` without braces")],
                );
                true
            }
            Some(VariantPayloadShape::Tuple(values)) => {
                let blanks = vec!["_"; values.len()].join(", ");
                self.report_error_with_suggestions(
                    TypeErrorKind::PathKindMismatch,
                    span,
                    format!(
                        "variant `{variant}` of `{scrutinee}` carries positional values, \
                         not named fields"
                    ),
                    vec![format!(
                        "match its values by position, as in `.{variant}({blanks})`"
                    )],
                );
                true
            }
            None => {
                let names_scrutinee = match pattern {
                    Pattern::NominalPath { path, .. } if path.segments.len() == 1 => {
                        if self.resolve_type_path_head(path) != ty.head() {
                            return false;
                        }
                        true
                    }
                    _ => false,
                };
                if names_scrutinee {
                    self.report_error_with_suggestions(
                        TypeErrorKind::Mismatch {
                            expected: "record type".to_string(),
                            actual: scrutinee.clone(),
                        },
                        span,
                        format!("record pattern names `{scrutinee}`, which is not a record type"),
                        vec![format!(
                            "match the variants of `{scrutinee}`, such as `.Variant {{ .. }}` \
                             for a variant with named fields"
                        )],
                    );
                } else {
                    self.report_error(
                        TypeErrorKind::PathMemberNotFound,
                        span,
                        format!("type `{scrutinee}` has no variant `{variant}`"),
                    );
                }
                true
            }
        }
    }

    /// Enumerate `(variant_name, payload_shape)` for an enum-like scrutinee
    /// type: builtin `Option` / `Result`, user enums, and machine state
    /// enums. Returns `None` for non-enum types.
    pub(super) fn enum_variant_payloads(
        &self,
        ty: &Ty,
    ) -> Option<Vec<(String, VariantPayloadShape)>> {
        if let Some(inner) = ty.as_option() {
            return Some(vec![
                (
                    "Some".to_string(),
                    VariantPayloadShape::Tuple(vec![inner.clone()]),
                ),
                ("None".to_string(), VariantPayloadShape::Unit),
            ]);
        }
        if let Some((ok, err)) = ty.as_result() {
            return Some(vec![
                (
                    "Ok".to_string(),
                    VariantPayloadShape::Tuple(vec![ok.clone()]),
                ),
                (
                    "Err".to_string(),
                    VariantPayloadShape::Tuple(vec![err.clone()]),
                ),
            ]);
        }
        let td = self.ty_type_def(ty)?.clone();

        if td.variants.is_empty() {
            return None;
        }
        let type_params = td.type_params.clone();
        let type_args = if let Ty::Named { args, .. } = ty {
            args.clone()
        } else {
            vec![]
        };
        Some(
            td.variants
                .iter()
                .map(|(name, def)| {
                    let shape = match def {
                        VariantDef::Unit => VariantPayloadShape::Unit,
                        VariantDef::Tuple(fields) => VariantPayloadShape::Tuple(
                            fields
                                .iter()
                                .map(|f| {
                                    self.instantiate_type_def_member(f, &type_params, &type_args)
                                })
                                .collect(),
                        ),
                        VariantDef::Struct(fields) => VariantPayloadShape::Struct(
                            fields
                                .iter()
                                .map(|(name, f)| {
                                    (
                                        name.clone(),
                                        self.instantiate_type_def_member(
                                            f,
                                            &type_params,
                                            &type_args,
                                        ),
                                    )
                                })
                                .collect(),
                        ),
                    };
                    (name.clone(), shape)
                })
                .collect(),
        )
    }

    /// Resolution-aware catch-all test for top-level arm patterns.
    ///
    /// A pattern is a catch-all (covers every value of the scrutinee type) when:
    /// - It is a wildcard `_`, OR
    /// - It is an unqualified plain identifier that does **not** resolve as a
    ///   variant of `scrutinee_ty` — i.e., it is a binding, not a constructor.
    ///
    /// Qualified identifiers (containing `::`) are always constructor paths
    /// and are never catch-alls.  An unresolved scrutinee type (`Ty::Var`)
    /// causes `resolve_variant_match` to return `None`, conservatively treating
    /// the identifier as a binder; this avoids false exhaustiveness errors when
    /// the scrutinee type is not yet fully known.
    pub(super) fn is_catch_all_for_scrutinee(&self, pattern: &Pattern, scrutinee_ty: &Ty) -> bool {
        match pattern {
            Pattern::Wildcard => true,
            Pattern::Identifier(name) => {
                if name.name.as_str().contains("::") {
                    return false;
                }
                let resolved = self.normalize_for_use(scrutinee_ty);
                self.resolve_variant_match(name.name.as_str(), &resolved)
                    .is_none()
            }
            _ => false,
        }
    }

    /// The diagnostic for an or-pattern alternative that binds different names,
    /// types or mutability from the first alternative.
    fn or_pattern_mismatch(
        &self,
        span: &Span,
        (a, left_env, left_names): (&Spanned<Pattern>, &crate::env::TypeEnv, &HashSet<String>),
        (b, right_env, right_names): (&Spanned<Pattern>, &crate::env::TypeEnv, &HashSet<String>),
    ) -> TypeError {
        let mut error = TypeError::or_pattern_binding_mismatch(
            span.clone(),
            a.1.clone(),
            &sorted_pattern_bound_names(left_names),
            b.1.clone(),
            &sorted_pattern_bound_names(right_names),
        );
        if left_names == right_names {
            for name in sorted_pattern_bound_names(left_names) {
                let left_binding = left_env.lookup_ref(Ident::new(&name));
                let right_binding = right_env.lookup_ref(Ident::new(&name));
                if let (Some(left_binding), Some(right_binding)) = (left_binding, right_binding) {
                    let left_ty = self.subst.resolve(&left_binding.ty);
                    let right_ty = self.subst.resolve(&right_binding.ty);
                    if left_ty != right_ty {
                        error = error
                            .with_note(
                                a.1.clone(),
                                format!(
                                    "left branch binds `{name}` as `{}`",
                                    left_ty.user_facing()
                                ),
                            )
                            .with_note(
                                b.1.clone(),
                                format!(
                                    "right branch binds `{name}` as `{}`",
                                    right_ty.user_facing()
                                ),
                            );
                    }
                    if left_binding.is_mutable != right_binding.is_mutable {
                        error = error
                            .with_note(
                                a.1.clone(),
                                format!(
                                    "left branch binds `{name}` as {}",
                                    if left_binding.is_mutable {
                                        "mutable"
                                    } else {
                                        "immutable"
                                    }
                                ),
                            )
                            .with_note(
                                b.1.clone(),
                                format!(
                                    "right branch binds `{name}` as {}",
                                    if right_binding.is_mutable {
                                        "mutable"
                                    } else {
                                        "immutable"
                                    }
                                ),
                            );
                    }
                }
            }
            // Both branches bind the same names, so the two "binds `x`" notes
            // say nothing; the type or mutability notes carry the mismatch.
            if error.notes.len() > 2 {
                error.notes.drain(..2);
                error.message =
                    "or-pattern branches must give each name the same type and mutability"
                        .to_string();
            }
        }
        if let Some(module_name) = &self.current_module {
            error.source_module = Some(module_name.clone());
        }
        error
    }

    pub(super) fn or_pattern_bindings_match(
        &mut self,
        left_env: &crate::env::TypeEnv,
        right_env: &crate::env::TypeEnv,
        left_names: &HashSet<String>,
        right_names: &HashSet<String>,
    ) -> bool {
        if left_names != right_names {
            return false;
        }
        left_names.iter().all(|name| {
            let left = left_env.lookup_ref(Ident::new(name));
            let right = right_env.lookup_ref(Ident::new(name));
            // A branch refused for its own shape binds its names at the error
            // type, which agrees with any type the other branch gives them.
            matches!(
                (left, right),
                (Some(left_binding), Some(right_binding))
                    if left_binding.is_mutable == right_binding.is_mutable
                        && (matches!(self.subst.resolve(&left_binding.ty), Ty::Error)
                            || matches!(self.subst.resolve(&right_binding.ty), Ty::Error)
                            || self.same_type_joining_literals(
                                &left_binding.ty,
                                &right_binding.ty,
                            ))
            )
        })
    }

    fn bind_struct_field_placeholders(
        &mut self,
        fields: &[hew_parser::ast::PatternField],
        ty: &Ty,
        is_mutable: bool,
        span: &Span,
    ) {
        for pf in fields {
            if let Some((pat, ps)) = &pf.pattern {
                self.bind_pattern(pat, ty, is_mutable, ps);
            } else {
                self.check_shadowing(pf.name, span);
                self.env
                    .define_with_span(pf.name, ty.clone(), is_mutable, span.clone());
            }
        }
    }

    /// Bind a written positional payload `(p, ...)` against the values its
    /// variant declares. The pattern lists one subpattern per declared value;
    /// any other count is one error, after which every written subpattern
    /// binds at the error type so its names stay defined and no later stage
    /// reads a pattern that disagrees with its declaration.
    fn bind_variant_payload(
        &mut self,
        variant: &str,
        declared: &[Ty],
        patterns: &[Spanned<Pattern>],
        is_mutable: bool,
        span: &Span,
    ) {
        if declared.len() == patterns.len() {
            for ((pattern, pattern_span), ty) in patterns.iter().zip(declared) {
                self.bind_pattern(pattern, ty, is_mutable, pattern_span);
            }
            return;
        }
        let plural = |count: usize, noun: &str| {
            if count == 1 {
                format!("1 {noun}")
            } else {
                format!("{count} {noun}s")
            }
        };
        let (message, suggestion) = if declared.is_empty() {
            (
                format!(
                    "variant `{variant}` carries no payload, but the pattern lists {}",
                    plural(patterns.len(), "subpattern")
                ),
                format!("write `.{variant}` without parentheses"),
            )
        } else {
            (
                format!(
                    "variant `{variant}` carries {}, but the pattern lists {}",
                    plural(declared.len(), "value"),
                    plural(patterns.len(), "subpattern")
                ),
                format!(
                    "list one subpattern for each value, `_` for any you do not need, or write \
                     `.{variant}` alone to match it whatever it carries"
                ),
            )
        };
        self.report_error_with_suggestions(
            TypeErrorKind::ArityMismatch,
            span,
            message,
            vec![suggestion],
        );
        self.bind_payload_at_error(patterns, is_mutable);
    }

    /// Report a struct variant written with a positional payload, as in
    /// `.Slide(x, y)`, naming the braces it takes. Returns whether `variant`
    /// is a struct variant of `ty`.
    fn report_parenthesized_struct_variant(&mut self, variant: &str, ty: &Ty, span: &Span) -> bool {
        if !self.names_struct_variant_of(variant, ty) {
            return false;
        }
        let scrutinee = ty.user_facing().to_string();
        self.report_error_with_suggestions(
            TypeErrorKind::PathKindMismatch,
            span,
            format!(
                "variant `{variant}` of `{scrutinee}` has named fields, not positional \
                 values"
            ),
            vec![format!(
                "match its fields by name, as in `.{variant} {{ .. }}`"
            )],
        );
        true
    }

    /// Bind the subpatterns of a payload that names no declared value, so
    /// their names stay defined after the payload's own error.
    fn bind_payload_at_error(&mut self, patterns: &[Spanned<Pattern>], is_mutable: bool) {
        for (pattern, pattern_span) in patterns {
            self.bind_pattern(pattern, &Ty::Error, is_mutable, pattern_span);
        }
    }

    /// Whether `name` is a struct-variant of `ty`'s definition — the test that
    /// separates a struct-variant pattern (`Shape { … }` where `Shape` names a
    /// variant) from a record destructure (`Point { … }` where it names the
    /// scrutinee's own type). Resolution decides it, never casing.
    pub(super) fn names_struct_variant_of(&self, name: &str, ty: &Ty) -> bool {
        let resolved = self.normalize_for_use(ty);
        let Ty::Named { .. } = resolved else {
            return false;
        };
        let short_name = name.rsplit("::").next().unwrap_or(name);
        self.ty_type_def(&resolved)
            .cloned()
            .is_some_and(|td| matches!(td.variants.get(short_name), Some(VariantDef::Struct(_))))
    }

    #[expect(
        clippy::too_many_lines,
        reason = "building the canonical plan keeps validation, declaration ordering, and subpattern classification in one authority"
    )]
    pub(super) fn prepare_record_pattern_plan(&mut self, pattern: &Pattern, ty: &Ty, span: &Span) {
        let key = super::types::SpanKey::in_module(span, self.current_module_idx);
        if self.pending_pattern_plans.contains_key(&key)
            || self.invalid_pattern_plan_spans.contains(&key)
        {
            return;
        }

        let resolved = self.normalize_for_use(ty);
        let positional = matches!(
            pattern,
            Pattern::NominalPath {
                payload: Some(hew_parser::ast::NominalPatternPayload::Tuple(_)),
                ..
            }
        );
        if positional && !self.is_record_ty(&resolved) {
            return;
        }

        // Records name their full type path; variants name a member of
        // their owning enum. Both retain source segments through resolution.
        let (pattern_name, fields, rest) = match pattern {
            Pattern::NominalPath { path, payload } => match payload.as_ref() {
                Some(payload) => (
                    nominal_path_leaf(path).unwrap_or_default(),
                    payload.record_fields(),
                    match payload {
                        hew_parser::ast::NominalPatternPayload::Record { rest, .. } => {
                            rest.as_ref()
                        }
                        hew_parser::ast::NominalPatternPayload::Tuple(_) => None,
                    },
                ),
                None => return,
            },
            Pattern::ContextVariant(context) => match context.payload.as_ref() {
                Some(hew_parser::ast::NominalPatternPayload::Record { fields, rest }) => (
                    context.name.name.as_str(),
                    fields.as_slice().into(),
                    rest.as_ref(),
                ),
                _ => return,
            },
            Pattern::RecordShorthand { fields, rest } => {
                ("record shorthand", fields.as_slice().into(), rest.as_ref())
            }
            _ => return,
        };
        let fields = &*fields;

        if self.reject_sealed_delivery_access(&resolved, span) {
            self.invalid_pattern_plan_spans.insert(key);
            return;
        }

        let Ty::Named { head, .. } = &resolved else {
            return;
        };
        let td = self.ty_type_def(&resolved).cloned();
        let scrutinee_is_record = td.as_ref().is_some_and(|definition| {
            matches!(definition.kind, TypeDefKind::Record | TypeDefKind::Struct)
        });
        if let Pattern::NominalPath { path, .. } = pattern {
            let owner_matches = if scrutinee_is_record {
                self.record_pattern_names_scrutinee(path, &resolved, span)
            } else if path.segments.len() > 1 {
                self.variant_path_owner_matches(path, &resolved)
            } else {
                self.variant_surface_owner_matches(pattern_name, &resolved)
            };
            if !owner_matches {
                self.invalid_pattern_plan_spans.insert(key);
                return;
            }
        }
        if !scrutinee_is_record
            && self.refuse_braced_variant_shape(pattern, pattern_name, &resolved, span)
        {
            self.invalid_pattern_plan_spans.insert(key);
            return;
        }
        let Some(td) = td else {
            return;
        };
        if scrutinee_is_record && self.refuse_record_pattern_form(pattern, &resolved, &td, span) {
            self.invalid_pattern_plan_spans.insert(key);
            return;
        }
        let type_args = if let Ty::Named { args, .. } = &resolved {
            args.clone()
        } else {
            vec![]
        };
        let short_name = pattern_name.rsplit("::").next().unwrap_or(pattern_name);
        // A struct variant lists its own fields; a record, written by name
        // or as shorthand, lists the type's fields in declaration order.
        let variant_fields = match pattern {
            Pattern::NominalPath { .. } | Pattern::ContextVariant(_) => {
                match td.variants.get(short_name) {
                    Some(VariantDef::Struct(variant_fields)) => Some(variant_fields.clone()),
                    _ => None,
                }
            }
            Pattern::RecordShorthand { .. } => None,
            _ => unreachable!("only record-shaped patterns reach the field plan"),
        };
        let names_record_fields = variant_fields.is_none();
        let declared: Vec<(String, Ty)> = variant_fields.unwrap_or_else(|| {
            let order = if td.field_order.is_empty() {
                let mut names: Vec<String> = td.fields.keys().cloned().collect();
                names.sort();
                names
            } else {
                td.field_order.clone()
            };
            order
                .into_iter()
                .filter_map(|name| {
                    td.fields
                        .get(&name)
                        .map(|field_ty| (name, field_ty.clone()))
                })
                .collect()
        });
        let canonical_fields: Vec<(String, Ty)> = declared
            .into_iter()
            .map(|(name, field_ty)| {
                let field_ty =
                    self.instantiate_type_def_member(&field_ty, &td.type_params, &type_args);
                (name, field_ty)
            })
            .collect();

        if canonical_fields.is_empty() && !fields.is_empty() {
            return;
        }

        let canonical_names: HashSet<&str> = canonical_fields
            .iter()
            .map(|(name, _)| name.as_str())
            .collect();
        let mut seen = HashSet::default();
        let mut invalid = false;
        for field in fields {
            if !self.check_record_field_visible(*head, field.name.name.as_str(), &field.name_span) {
                invalid = true;
            }
            if !seen.insert(field.name.name.as_str()) {
                self.report_error(
                    TypeErrorKind::DuplicateField,
                    span,
                    format!("duplicate field `{}` in record pattern", field.name),
                );
                invalid = true;
                continue;
            }
            if !canonical_names.contains(field.name.name.as_str()) {
                self.report_error_with_suggestions_at(
                    TypeErrorKind::UndefinedField,
                    span,
                    Some(&field.name_span),
                    format!(
                        "no field `{}` in record pattern `{pattern_name}`",
                        field.name
                    ),
                    crate::error::find_similar(
                        field.name.name.as_str(),
                        canonical_fields.iter().map(|(name, _)| name.as_str()),
                    ),
                );
                invalid = true;
            }
        }

        let specified: HashSet<&str> = fields
            .iter()
            .map(|field| field.name.name.as_str())
            .collect();
        // A field the compiler adds to a variant, such as a machine's saved
        // history, is not written in source and so is never named.
        let implicit: HashSet<usize> = td
            .implicit_variant_fields
            .get(short_name)
            .into_iter()
            .flatten()
            .map(|field| field.field_index)
            .collect();
        let missing: Vec<&str> = canonical_fields
            .iter()
            .enumerate()
            .filter(|(index, (name, _))| {
                !implicit.contains(index) && !specified.contains(name.as_str())
            })
            .map(|(_, (name, _))| name.as_str())
            .collect();
        if rest.is_none() && !missing.is_empty() {
            let shape = if scrutinee_is_record {
                "record"
            } else {
                "variant"
            };
            self.report_error(
                TypeErrorKind::PatternMissingFields,
                span,
                format!(
                    "{shape} pattern `{pattern_name}` omits field(s) {}; name them, or end the pattern with `..` to ignore them",
                    missing.join(", ")
                ),
            );
            invalid = true;
        }

        if invalid {
            self.invalid_pattern_plan_spans.insert(key);
            return;
        }

        if names_record_fields {
            self.record_pattern_field_resolutions(fields, *head);
        }

        let listed: HashMap<&str, &hew_parser::ast::PatternField> = fields
            .iter()
            .map(|field| (field.name.name.as_str(), field))
            .collect();
        let plan_fields = canonical_fields
            .into_iter()
            .enumerate()
            .map(|(decl_idx, (name, field_ty))| {
                let (sub, field_span) = if let Some(field) = listed.get(name.as_str()) {
                    match &field.pattern {
                        None => (PlanSub::Binding(field.name), field.name_span.clone()),
                        Some((Pattern::Wildcard, sub_span)) => {
                            (PlanSub::Wildcard, sub_span.clone())
                        }
                        Some((
                            pattern @ (Pattern::Literal(_) | Pattern::Range { .. }),
                            sub_span,
                        )) => {
                            let test = LiteralTest::of_pattern(pattern)
                                .expect("a literal or range pattern makes a literal test");
                            (PlanSub::Literal(test), sub_span.clone())
                        }
                        Some((Pattern::Identifier(binding), sub_span)) => {
                            let resolved_field = self.normalize_for_use(&field_ty);
                            if binding.name.as_str().contains("::")
                                || self
                                    .resolve_variant_match(binding.name.as_str(), &resolved_field)
                                    .is_some()
                            {
                                (
                                    PlanSub::Nested(super::types::SpanKey::in_module(
                                        sub_span,
                                        self.current_module_idx,
                                    )),
                                    sub_span.clone(),
                                )
                            } else {
                                (PlanSub::Binding(*binding), sub_span.clone())
                            }
                        }
                        Some((_, sub_span)) => (
                            PlanSub::Nested(super::types::SpanKey::in_module(
                                sub_span,
                                self.current_module_idx,
                            )),
                            sub_span.clone(),
                        ),
                    }
                } else {
                    (
                        PlanSub::Wildcard,
                        rest.cloned().unwrap_or_else(|| span.clone()),
                    )
                };
                PlanField {
                    name,
                    decl_idx: u32::try_from(decl_idx).expect("record field count exceeds u32"),
                    ty: field_ty,
                    sub,
                    span: field_span,
                }
            })
            .collect();
        self.pending_pattern_plans.insert(
            key,
            PatternPlan {
                fields: plan_fields,
            },
        );
    }

    /// Refuse braces on a type with unnamed fields, parentheses on one with
    /// named fields, and the wrong number of unnamed fields. Returns whether
    /// the pattern was refused.
    fn refuse_record_pattern_form(
        &mut self,
        pattern: &Pattern,
        ty: &Ty,
        definition: &TypeDef,
        span: &Span,
    ) -> bool {
        let Pattern::NominalPath {
            path,
            payload: Some(payload),
        } = pattern
        else {
            return false;
        };
        let name = ty.user_facing();
        let arity = definition.field_order.len();
        match payload {
            hew_parser::ast::NominalPatternPayload::Tuple(patterns)
                if definition.has_unnamed_fields() =>
            {
                if patterns.len() == arity {
                    return false;
                }
                self.report_error(
                    TypeErrorKind::ArityMismatch,
                    span,
                    format!(
                        "`{name}` has {arity} field{}, but the pattern has {}",
                        if arity == 1 { "" } else { "s" },
                        patterns.len()
                    ),
                );
            }
            hew_parser::ast::NominalPatternPayload::Record { .. }
                if definition.has_unnamed_fields() =>
            {
                self.report_error_with_suggestions(
                    TypeErrorKind::PathKindMismatch,
                    span,
                    format!("the fields of `{name}` have no names"),
                    vec![format!(
                        "match them by position, as in `{path}({})`",
                        vec!["_"; arity].join(", ")
                    )],
                );
            }
            hew_parser::ast::NominalPatternPayload::Tuple(_) => {
                self.report_error_with_suggestions(
                    TypeErrorKind::PathKindMismatch,
                    span,
                    format!("the fields of `{name}` have names"),
                    vec![format!(
                        "match them by name, as in `{path} {{ {} }}`",
                        if arity == 0 {
                            "..".to_string()
                        } else {
                            definition.field_order.join(", ")
                        }
                    )],
                );
            }
            hew_parser::ast::NominalPatternPayload::Record { .. } => return false,
        }
        true
    }

    /// One field of the place a pattern destructures.
    fn place_field(
        place: Option<&(Ident, crate::env::PlacePath)>,
        field: &str,
    ) -> Option<(Ident, crate::env::PlacePath)> {
        place.map(|(root, path)| {
            let mut path = path.clone();
            path.push(field.to_string());
            (*root, path)
        })
    }

    fn bind_record_pattern_plan(
        &mut self,
        pattern: &Pattern,
        plan: &PatternPlan,
        is_mutable: bool,
        span: &Span,
    ) {
        let scrutinee_place = self.pattern_place.take();
        let Some(source_fields) = pattern.record_fields() else {
            return;
        };
        for field in &plan.fields {
            match &field.sub {
                PlanSub::Binding(name) => {
                    if let Some((root, path)) =
                        Self::place_field(scrutinee_place.as_ref(), &field.name)
                    {
                        self.record_pattern_place_transfer(root, path, &field.ty, &field.span);
                    }
                    self.check_shadowing(*name, &field.span);
                    self.env.define_with_span(
                        *name,
                        field.ty.clone(),
                        is_mutable,
                        field.span.clone(),
                    );
                    self.record_local_resolution(*name, &field.span);
                }
                // A wildcard field names nothing, so it takes nothing: the
                // field stays owned by the place the pattern destructures.
                PlanSub::Wildcard => {}
                PlanSub::Literal(test) => {
                    self.bind_pattern(
                        &test.to_pattern(&field.span),
                        &field.ty,
                        is_mutable,
                        &field.span,
                    );
                }
                PlanSub::Nested(_) => {
                    if let Some((subpattern, sub_span)) = source_fields
                        .iter()
                        .find(|source| source.name.name.as_str() == field.name)
                        .and_then(|source| source.pattern.as_ref())
                    {
                        self.pattern_place =
                            Self::place_field(scrutinee_place.as_ref(), &field.name);
                        self.bind_pattern(subpattern, &field.ty, is_mutable, sub_span);
                        self.pattern_place = None;
                    } else {
                        self.report_error(
                            TypeErrorKind::CheckerInvariant,
                            span,
                            format!(
                                "internal pattern plan for field `{}` has no source subpattern; report this compiler bug",
                                field.name
                            ),
                        );
                    }
                }
            }
        }
    }

    /// Check a range pattern: each bound as a literal pattern of the
    /// scrutinee type, which must be an integer or `char`, and a range that
    /// holds at least one value.
    fn check_range_pattern(
        &mut self,
        start: &Spanned<Literal>,
        end: &Spanned<Literal>,
        inclusive: bool,
        ty: &Ty,
        span: &Span,
    ) {
        let resolved = self.subst.resolve(ty);
        let ranged = matches!(resolved, Ty::Char | Ty::Var(_) | Ty::Error) || resolved.is_integer();
        if !ranged {
            self.report_error(
                TypeErrorKind::RangePattern,
                span,
                format!(
                    "a range pattern matches an integer or `char`, not `{}`",
                    resolved.user_facing()
                ),
            );
            return;
        }
        let errors = self.errors.len();
        for (literal, bound_span) in [start, end] {
            self.bind_pattern_inner(&Pattern::Literal(literal.clone()), ty, false, bound_span);
        }
        if self.errors.len() > errors {
            return;
        }
        let (Some(low), Some(high)) = (range_bound_value(&start.0), range_bound_value(&end.0))
        else {
            return;
        };
        if low > high || (!inclusive && low == high) {
            let rule = if inclusive {
                "an inclusive range's start must not be above its end"
            } else {
                "an exclusive range's start must be below its end"
            };
            self.report_error(
                TypeErrorKind::RangePattern,
                span,
                format!(
                    "range pattern `{}` matches no value; {rule}",
                    range_pattern_spelling(&start.0, &end.0, inclusive)
                ),
            );
        }
    }

    pub(super) fn bind_pattern(
        &mut self,
        pattern: &Pattern,
        ty: &Ty,
        is_mutable: bool,
        span: &Span,
    ) {
        self.prepare_record_pattern_plan(pattern, ty, span);
        // An enum node over a place binds through a borrow of it; it takes
        // the place only when it binds a payload by value.
        let variant_place = self
            .pattern_place
            .clone()
            .filter(|_| !matches!(pattern, Pattern::Wildcard))
            .filter(|_| self.is_variant_ty(&self.normalize_for_use(ty)))
            // Name the owner now: a binder may shadow it.
            .and_then(|(root, path)| self.variant_place(root, path));
        let bound_before: HashSet<crate::env::TypeBindingId> = if variant_place.is_some() {
            self.env
                .current_scope_bindings()
                .map(|(_, id)| id)
                .collect()
        } else {
            HashSet::default()
        };
        let destructures = match pattern {
            Pattern::RecordShorthand { .. }
            | Pattern::NominalPath {
                payload: Some(hew_parser::ast::NominalPatternPayload::Record { .. }),
                ..
            } => true,
            Pattern::NominalPath {
                payload: Some(hew_parser::ast::NominalPatternPayload::Tuple(_)),
                ..
            } => self.is_record_ty(&self.subst.resolve(ty)),
            _ => false,
        };
        if destructures && self.pattern_takes_whole(&self.subst.resolve(ty)) {
            self.opened_owner.get_or_insert_with(|| span.clone());
        }
        self.bind_pattern_node(pattern, ty, is_mutable, span);
        if let Some(place) = variant_place {
            self.take_variant_place(pattern, ty, span, place, &bound_before);
        }
    }

    /// The place `root.path` an arm may take an enum out of.
    fn variant_place(&self, root: Ident, path: crate::env::PlacePath) -> Option<VariantPlace> {
        let owner = self.env.lookup_ref(root)?.id;
        (self.is_kept_place(owner) || self.owns_scrutinee_place(root, &path)).then(|| {
            VariantPlace {
                owner,
                tracked: self.tracks_place_transfer(root, &path)
                    && self.tracks_partial_transfer(root, &path),
                path,
            }
        })
    }

    /// A variant node that bound a payload which may own takes the place it
    /// tests, on this pattern's path only. A whole binder (`o => …`) has
    /// already taken it as its own transfer.
    fn take_variant_place(
        &mut self,
        pattern: &Pattern,
        ty: &Ty,
        span: &Span,
        place: VariantPlace,
        bound_before: &HashSet<crate::env::TypeBindingId>,
    ) {
        let bound: Vec<Ident> = self
            .env
            .current_scope_bindings()
            .filter(|(_, id)| !bound_before.contains(id))
            .map(|(name, _)| name)
            .collect();
        let takes = bound.into_iter().any(|name| {
            self.env
                .lookup_ref(name)
                .is_some_and(|binding| self.binder_may_own(&binding.ty))
        });
        if !takes {
            return;
        }
        if !matches!(pattern, Pattern::Identifier(_))
            && place.tracked
            && self.place_read_transfers_ownership(ty)
        {
            self.move_owned_place(place.owner, place.path, span);
        }
        self.mark_arm_reads(pattern, span, ScrutineeRead::Take);
    }

    fn bind_pattern_node(&mut self, pattern: &Pattern, ty: &Ty, is_mutable: bool, span: &Span) {
        hew_parser::stack::ensure_sufficient_stack(|| {
            self.bind_pattern_inner(pattern, ty, is_mutable, span);
        });
    }

    /// Pattern binding
    #[expect(
        clippy::too_many_lines,
        reason = "impl method resolution requires many cases"
    )]
    pub(super) fn bind_pattern_inner(
        &mut self,
        pattern: &Pattern,
        ty: &Ty,
        is_mutable: bool,
        span: &Span,
    ) {
        let resolved_ty = self.normalize_for_use(ty);
        let ty = &resolved_ty;
        // The place this pattern node destructures, if any. Taking it here is
        // what stops it leaking into a shape that is not a field of it: only
        // the aggregate arms below hand it on to their own subpatterns.
        let scrutinee_place = self.pattern_place.take();

        // Qualified variants retain their enum-owner path. Plain records
        // use the shared record arm, including module-qualified type paths.
        let qualified_path = match pattern {
            Pattern::NominalPath { path, payload }
                if path.segments.len() > 1 && !(payload.is_some() && self.is_record_ty(ty)) =>
            {
                Some((path, payload))
            }
            _ => None,
        };
        if let Some((path, payload)) = qualified_path {
            self.publish_variant_pattern_path(path);
            match payload.as_ref() {
                None => {
                    if self.resolve_variant_path_match(path, ty).is_none()
                        && !matches!(ty, Ty::Var(_) | Ty::Error)
                    {
                        let expected = ty.user_facing().to_string();
                        let actual = path.to_string();
                        self.report_error(
                            TypeErrorKind::Mismatch {
                                expected: expected.clone(),
                                actual: actual.clone(),
                            },
                            span,
                            format!(
                                "variant `{actual}` is not a member of scrutinee type `{expected}`"
                            ),
                        );
                    }
                }
                Some(hew_parser::ast::NominalPatternPayload::Tuple(patterns)) => {
                    if let Some(payload_tys) =
                        self.lookup_variant_path_types(path, ty, patterns.len())
                    {
                        self.bind_variant_payload(
                            nominal_path_leaf(path).unwrap_or_default(),
                            &payload_tys,
                            patterns,
                            is_mutable,
                            span,
                        );
                    } else {
                        let struct_variant = self.variant_path_owner_matches(path, ty)
                            && self.report_parenthesized_struct_variant(
                                nominal_path_leaf(path).unwrap_or_default(),
                                ty,
                                span,
                            );
                        if !struct_variant && !matches!(ty, Ty::Var(_) | Ty::Error) {
                            let expected = ty.user_facing().to_string();
                            let actual = path.to_string();
                            self.report_error(
                                TypeErrorKind::Mismatch {
                                    expected: expected.clone(),
                                    actual: actual.clone(),
                                },
                                span,
                                format!("constructor pattern `{actual}` cannot match `{expected}`"),
                            );
                        }
                        self.bind_payload_at_error(patterns, is_mutable);
                    }
                }
                Some(hew_parser::ast::NominalPatternPayload::Record { fields, .. }) => {
                    if !self.variant_path_owner_matches(path, ty) {
                        let expected = ty.user_facing().to_string();
                        let actual = path.to_string();
                        self.report_error(
                            TypeErrorKind::Mismatch {
                                expected: expected.clone(),
                                actual: actual.clone(),
                            },
                            span,
                            format!(
                                "struct-variant pattern `{actual}` does not belong to scrutinee type `{expected}`"
                            ),
                        );
                        self.bind_struct_field_placeholders(fields, &Ty::Error, is_mutable, span);
                        return;
                    }
                    let key = super::types::SpanKey::in_module(span, self.current_module_idx);
                    if self.invalid_pattern_plan_spans.contains(&key) {
                        self.bind_struct_field_placeholders(fields, &Ty::Error, is_mutable, span);
                    } else if let Some(plan) = self.pending_pattern_plans.get(&key).cloned() {
                        self.bind_record_pattern_plan(pattern, &plan, is_mutable, span);
                    } else {
                        self.report_error(
                            TypeErrorKind::CheckerInvariant,
                            span,
                            format!("nominal record pattern `{path}` has no field plan; report this compiler bug"),
                        );
                        self.bind_struct_field_placeholders(fields, &Ty::Error, is_mutable, span);
                    }
                }
            }
            return;
        }

        if let Pattern::ContextVariant(context) = pattern {
            if self.context_variant_expected_owner(ty, span).is_none() {
                match context.payload.as_ref() {
                    Some(hew_parser::ast::NominalPatternPayload::Tuple(patterns)) => {
                        self.bind_payload_at_error(patterns, is_mutable);
                    }
                    Some(hew_parser::ast::NominalPatternPayload::Record { fields, .. }) => {
                        self.bind_struct_field_placeholders(fields, &Ty::Error, is_mutable, span);
                    }
                    None => {}
                }
                return;
            }
            self.record_context_variant_resolution(ty, context.name.name, &context.name_span);
            match context.payload.as_ref() {
                None => {
                    if self
                        .resolve_variant_match(context.name.name.as_str(), ty)
                        .is_none()
                        && !matches!(ty, Ty::Var(_) | Ty::Error)
                    {
                        let advice = self.variant_advice(ty, context.name.name.as_str());
                        self.report_error_with_suggestions_at(
                            TypeErrorKind::PathMemberNotFound,
                            span,
                            Some(span),
                            format!(
                                "type `{}` has no variant `{}`",
                                ty.user_facing(),
                                context.name
                            ),
                            advice,
                        );
                    }
                }
                Some(hew_parser::ast::NominalPatternPayload::Tuple(patterns)) => {
                    if let Some(payload_tys) =
                        self.lookup_variant_types(context.name.name.as_str(), ty, patterns.len())
                    {
                        self.bind_variant_payload(
                            context.name.name.as_str(),
                            &payload_tys,
                            patterns,
                            is_mutable,
                            span,
                        );
                    } else {
                        if !matches!(ty, Ty::Var(_) | Ty::Error)
                            && !self.report_parenthesized_struct_variant(
                                context.name.name.as_str(),
                                ty,
                                span,
                            )
                        {
                            self.report_error(
                                TypeErrorKind::PathMemberNotFound,
                                span,
                                format!(
                                    "type `{}` has no variant `{}` with a payload in parentheses",
                                    ty.user_facing(),
                                    context.name
                                ),
                            );
                        }
                        self.bind_payload_at_error(patterns, is_mutable);
                    }
                }
                Some(hew_parser::ast::NominalPatternPayload::Record { fields, .. }) => {
                    let key = super::types::SpanKey::in_module(span, self.current_module_idx);
                    if self.invalid_pattern_plan_spans.contains(&key) {
                        self.bind_struct_field_placeholders(fields, &Ty::Error, is_mutable, span);
                    } else if let Some(plan) = self.pending_pattern_plans.get(&key).cloned() {
                        self.bind_record_pattern_plan(pattern, &plan, is_mutable, span);
                    } else {
                        self.report_error(
                            TypeErrorKind::CheckerInvariant,
                            span,
                            format!(
                                "contextual record pattern `.{}` has no field plan; report this compiler bug",
                                context.name
                            ),
                        );
                        self.bind_struct_field_placeholders(fields, &Ty::Error, is_mutable, span);
                    }
                }
            }
            return;
        }
        match pattern {
            Pattern::Wildcard => {}
            Pattern::Literal(literal) => self.check_literal_pattern(literal, ty, span),
            Pattern::Range {
                start,
                end,
                inclusive,
            } => self.check_range_pattern(start, end, *inclusive, ty, span),
            Pattern::Identifier(name) => {
                if self
                    .canonicalize_source_lifecycle_value_path(name.name.as_str(), span)
                    .is_err()
                {
                    return;
                }
                // Determine if this identifier names a constructor (unit variant) so we
                // can resolve the constructor. Never decide by casing:
                // a bare name is a constructor only if `resolve_variant_match` returns a
                // match; otherwise it is a plain binding regardless of case.
                let is_constructor_like = if name.name.as_str().contains("::") {
                    if self.resolve_variant_match(name.name.as_str(), ty).is_none()
                        && !matches!(ty, Ty::Var(_) | Ty::Error)
                    {
                        let expected = ty.user_facing().to_string();
                        self.report_error(
                            TypeErrorKind::Mismatch {
                                expected: expected.clone(),
                                actual: name.to_string(),
                            },
                            span,
                            format!(
                                "variant `{name}` is not a member of scrutinee type `{expected}`"
                            ),
                        );
                    }
                    true
                } else {
                    self.resolve_variant_match(name.name.as_str(), ty).is_some()
                };
                if is_constructor_like {
                    if !name.name.as_str().contains("::") {
                        self.report_bare_variant_pattern(name.name.as_str(), span);
                    }
                    // A constructor pattern introduces no binding.
                    return;
                }
                if let Some((root, path)) = scrutinee_place {
                    self.record_pattern_place_transfer(root, path, ty, span);
                }
                self.check_shadowing(*name, span);
                self.env
                    .define_with_span(*name, ty.clone(), is_mutable, span.clone());
                self.env.set_binding_declaration(
                    *name,
                    crate::env::BindingDeclaration {
                        name_span: span.start..span.start + name.name.as_str().len(),
                        keyword_span: None,
                        initializer_site: None,
                    },
                );
                self.record_local_resolution(*name, span);
            }
            Pattern::NominalPath {
                path: one_path,
                payload: Some(hew_parser::ast::NominalPatternPayload::Tuple(patterns)),
            } if one_path.segments.len() == 1 && !self.is_record_ty(ty) => {
                let name = &one_path.to_string();
                if self
                    .canonicalize_source_lifecycle_value_path(name, span)
                    .is_err()
                {
                    return;
                }
                if let Some(payload_tys) = self.lookup_variant_types(name, ty, patterns.len()) {
                    if !name.contains("::") {
                        self.report_bare_variant_pattern(name, span);
                    }
                    self.bind_variant_payload(name, &payload_tys, patterns, is_mutable, span);
                } else {
                    match ty {
                        _ if self.report_parenthesized_struct_variant(name, ty, span) => {}
                        Ty::Named { head, .. } => {
                            let type_name = head.registry_key();
                            let container_kind = self.head_type_def(*head).map_or("enum", |td| {
                                if td.kind == TypeDefKind::Machine {
                                    "machine"
                                } else {
                                    "enum"
                                }
                            });
                            self.report_error(
                                TypeErrorKind::Mismatch {
                                    expected: type_name.to_string(),
                                    actual: name.clone(),
                                },
                                span,
                                format!(
                                    "variant `{name}` is not a member of {container_kind} `{type_name}`"
                                ),
                            );
                        }
                        Ty::Var(_) | Ty::Error => {}
                        _ => {
                            let expected = ty.user_facing().to_string();
                            self.report_error(
                                TypeErrorKind::Mismatch {
                                    expected: expected.clone(),
                                    actual: name.clone(),
                                },
                                span,
                                format!(
                                    "constructor pattern `{name}` cannot match non-enum type `{expected}`"
                                ),
                            );
                        }
                    }
                    self.bind_payload_at_error(patterns, is_mutable);
                }
            }
            Pattern::NominalPath {
                path: one_path,
                payload: Some(payload),
            } => {
                let fields = &*payload.record_fields();
                let name = &one_path.to_string();
                if self
                    .canonicalize_source_lifecycle_value_path(name, span)
                    .is_err()
                {
                    return;
                }
                if !self.variant_surface_owner_matches(name, ty) {
                    let expected = ty.user_facing().to_string();
                    self.report_error(
                        TypeErrorKind::Mismatch {
                            expected: expected.clone(),
                            actual: name.clone(),
                        },
                        span,
                        format!(
                            "struct-variant pattern `{name}` does not belong to scrutinee type `{expected}`"
                        ),
                    );
                    self.bind_struct_field_placeholders(fields, &Ty::Error, is_mutable, span);
                    return;
                }
                // A record pattern names its type, and that type must be the
                // scrutinee's declaration (R5): `Other { x, .. }` never
                // matches a `Point` by field shape.
                if !self.names_struct_variant_of(name, ty)
                    && !self.record_pattern_names_scrutinee(one_path, ty, span)
                {
                    let expected = ty.user_facing().to_string();
                    self.report_error(
                        TypeErrorKind::Mismatch {
                            expected: expected.clone(),
                            actual: name.clone(),
                        },
                        span,
                        format!("pattern names `{name}`, scrutinee is `{expected}`"),
                    );
                    self.bind_struct_field_placeholders(fields, &Ty::Error, is_mutable, span);
                    return;
                }
                // A struct-variant pattern names a variant, so the bare
                // spelling is refused on the same footing as the unit and tuple
                // forms. Reported before the record-plan hand-off below, which
                // returns early for exactly these patterns. The record
                // destructure that shares `Pattern::Struct` is unaffected: its
                // name is a type, not a variant of the scrutinee.
                if !name.contains("::") && self.names_struct_variant_of(name, ty) {
                    self.report_bare_variant_pattern(name, span);
                }
                let key = super::types::SpanKey::in_module(span, self.current_module_idx);
                if self.invalid_pattern_plan_spans.contains(&key) {
                    self.bind_struct_field_placeholders(fields, &Ty::Error, is_mutable, span);
                    return;
                }
                if let Some(plan) = self.pending_pattern_plans.get(&key).cloned() {
                    // Variant payloads belong to the selected enum value;
                    // they are not independently movable fields of its place.
                    if !self.names_struct_variant_of(name, ty) {
                        self.pattern_place.clone_from(&scrutinee_place);
                    }
                    self.bind_record_pattern_plan(pattern, &plan, is_mutable, span);
                    return;
                }
                let type_name_opt = ty.type_name();
                if let Some(type_name) = type_name_opt {
                    if let Some(td) = self.ty_type_def(ty).cloned() {
                        // Strip enum prefix for qualified patterns (e.g. "Shape::Move" → "Move")
                        let short_name = name.rsplit("::").next().unwrap_or(name);
                        if let Some(VariantDef::Struct(variant_fields)) =
                            td.variants.get(short_name).cloned()
                        {
                            // Substitute the scrutinee's concrete type args into field types
                            // so generic enum struct-variants bind with the concrete type.
                            let type_params = td.type_params.clone();
                            let type_args = if let Ty::Named { args, .. } = ty {
                                args.clone()
                            } else {
                                vec![]
                            };

                            for pf in fields {
                                if let Some((_, raw_field_ty)) = variant_fields
                                    .iter()
                                    .find(|(field_name, _)| field_name == pf.name.name.as_str())
                                {
                                    let field_ty = self.instantiate_type_def_member(
                                        raw_field_ty,
                                        &type_params,
                                        &type_args,
                                    );
                                    if let Some((pat, ps)) = &pf.pattern {
                                        self.bind_pattern(pat, &field_ty, is_mutable, ps);
                                    } else {
                                        self.check_shadowing(pf.name, span);
                                        self.env.define_with_span(
                                            pf.name,
                                            field_ty,
                                            is_mutable,
                                            span.clone(),
                                        );
                                    }
                                } else {
                                    let known: Vec<&str> =
                                        variant_fields.iter().map(|(n, _)| n.as_str()).collect();
                                    let similar =
                                        crate::error::find_similar(pf.name.name.as_str(), known);
                                    self.report_error_with_suggestions_at(
                                        TypeErrorKind::UndefinedField,
                                        span,
                                        Some(&pf.name_span),
                                        format!("no field `{}` on variant `{name}`", pf.name),
                                        similar,
                                    );
                                }
                            }
                        } else {
                            let type_params = td.type_params.clone();
                            let type_args = if let Ty::Named { args, .. } = ty {
                                args.clone()
                            } else {
                                vec![]
                            };
                            for pf in fields {
                                if let Some(raw_field_ty) = td.fields.get(pf.name.name.as_str()) {
                                    let field_ty = self.instantiate_type_def_member(
                                        raw_field_ty,
                                        &type_params,
                                        &type_args,
                                    );
                                    if let Some((pat, ps)) = &pf.pattern {
                                        self.bind_pattern(pat, &field_ty, is_mutable, ps);
                                    } else {
                                        self.check_shadowing(pf.name, span);
                                        self.env.define_with_span(
                                            pf.name,
                                            field_ty,
                                            is_mutable,
                                            span.clone(),
                                        );
                                    }
                                } else {
                                    let similar = crate::error::find_similar(
                                        pf.name.name.as_str(),
                                        td.fields.keys().map(String::as_str),
                                    );
                                    self.report_error_with_suggestions_at(
                                        TypeErrorKind::UndefinedField,
                                        span,
                                        Some(&pf.name_span),
                                        format!("no field `{}` on type `{name}`", pf.name),
                                        similar,
                                    );
                                }
                            }
                        }
                    } else {
                        self.report_error(
                            TypeErrorKind::UndefinedType,
                            span,
                            format!("type `{type_name}` is not defined for type pattern `{name}`"),
                        );
                        self.bind_struct_field_placeholders(fields, &Ty::Error, is_mutable, span);
                    }
                } else if matches!(ty, Ty::Var(_) | Ty::Error) {
                    self.bind_struct_field_placeholders(fields, ty, is_mutable, span);
                } else {
                    let expected = ty.user_facing().to_string();
                    self.report_error(
                        TypeErrorKind::Mismatch {
                            expected: expected.clone(),
                            actual: name.clone(),
                        },
                        span,
                        format!("type pattern `{name}` cannot match value of type `{expected}`"),
                    );
                    self.bind_struct_field_placeholders(fields, &Ty::Error, is_mutable, span);
                }
            }
            // Shorthand record destructure `{ a, b }` — no type name in the pattern.
            // Use the scrutinee's type directly to look up field types, identical to
            // the `Pattern::Struct` fields-only path but without the variant-name check.
            Pattern::RecordShorthand { fields, .. } => {
                let key = super::types::SpanKey::in_module(span, self.current_module_idx);
                if self.invalid_pattern_plan_spans.contains(&key) {
                    self.bind_struct_field_placeholders(fields, &Ty::Error, is_mutable, span);
                    return;
                }
                if let Some(plan) = self.pending_pattern_plans.get(&key).cloned() {
                    self.pattern_place.clone_from(&scrutinee_place);
                    self.bind_record_pattern_plan(pattern, &plan, is_mutable, span);
                    return;
                }
                let type_name_opt = ty.type_name();
                if let Some(type_name) = type_name_opt {
                    if let Some(td) = self.ty_type_def(ty).cloned() {
                        let type_params = td.type_params.clone();
                        let type_args = if let Ty::Named { args, .. } = ty {
                            args.clone()
                        } else {
                            vec![]
                        };
                        for pf in fields {
                            if let Some(raw_field_ty) = td.fields.get(pf.name.name.as_str()) {
                                let field_ty = self.instantiate_type_def_member(
                                    raw_field_ty,
                                    &type_params,
                                    &type_args,
                                );
                                if let Some((pat, ps)) = &pf.pattern {
                                    self.bind_pattern(pat, &field_ty, is_mutable, ps);
                                } else {
                                    self.check_shadowing(pf.name, span);
                                    self.env.define_with_span(
                                        pf.name,
                                        field_ty,
                                        is_mutable,
                                        span.clone(),
                                    );
                                }
                            } else {
                                let similar = crate::error::find_similar(
                                    pf.name.name.as_str(),
                                    td.fields.keys().map(String::as_str),
                                );
                                self.report_error_with_suggestions_at(
                                    TypeErrorKind::UndefinedField,
                                    span,
                                    Some(&pf.name_span),
                                    format!("no field `{}` on type `{type_name}`", pf.name),
                                    similar,
                                );
                            }
                        }
                    } else {
                        self.report_error(
                            TypeErrorKind::UndefinedType,
                            span,
                            format!(
                                "type `{type_name}` is not defined for record shorthand pattern"
                            ),
                        );
                        self.bind_struct_field_placeholders(fields, &Ty::Error, is_mutable, span);
                    }
                } else if matches!(ty, Ty::Var(_) | Ty::Error) {
                    self.bind_struct_field_placeholders(fields, ty, is_mutable, span);
                } else {
                    let expected = ty.user_facing().to_string();
                    self.report_error(
                        TypeErrorKind::Mismatch {
                            expected: expected.clone(),
                            actual: "{ .. }".to_string(),
                        },
                        span,
                        format!(
                            "record shorthand pattern cannot match non-record type `{expected}`"
                        ),
                    );
                    self.bind_struct_field_placeholders(fields, &Ty::Error, is_mutable, span);
                }
            }
            Pattern::Tuple(pats) => match ty {
                // `()` as a pattern (empty tuple) is the unit literal; accept
                // it against unit-typed payloads, e.g. `Ok(())` on
                // `Result<(), E>`.
                Ty::Unit if pats.is_empty() => {}
                Ty::Tuple(tys) => {
                    if pats.len() != tys.len() {
                        self.report_error(
                            TypeErrorKind::ArityMismatch,
                            span,
                            format!(
                                "tuple pattern has {} elements but type has {}",
                                pats.len(),
                                tys.len()
                            ),
                        );
                    }
                    for (index, (p, t)) in pats.iter().zip(tys.iter()).enumerate() {
                        self.pattern_place =
                            Self::place_field(scrutinee_place.as_ref(), &index.to_string());
                        self.bind_pattern(&p.0, t, is_mutable, &p.1);
                    }
                    self.pattern_place = None;
                }
                Ty::Var(_) | Ty::Error => {
                    for p in pats {
                        self.bind_pattern(&p.0, &Ty::Error, is_mutable, &p.1);
                    }
                }
                _ => {
                    let expected = ty.user_facing().to_string();
                    self.report_error(
                        TypeErrorKind::Mismatch {
                            expected: expected.clone(),
                            actual: "tuple".to_string(),
                        },
                        span,
                        format!("tuple pattern cannot match non-tuple type `{expected}`"),
                    );
                    for p in pats {
                        self.bind_pattern(&p.0, &Ty::Error, is_mutable, &p.1);
                    }
                }
            },
            Pattern::Regex {
                pattern,
                captures,
                binding,
            } => {
                self.bind_regex_pattern(pattern, captures, binding.as_ref(), ty, span, None);
            }
            Pattern::Or(alternatives) => {
                let env_before = self.env.clone();
                let Some((first, rest)) = alternatives.split_first() else {
                    return;
                };
                self.bind_pattern(&first.0, ty, is_mutable, &first.1);
                let first_env = self.env.clone();
                let first_names = or_branch_bound_names(&env_before, &first_env);
                // An unresolvable scrutinee type (an earlier error, or a
                // not-yet-inferred variable) cannot classify a bare identifier
                // as constructor or binder, so the branch binder sets are
                // unreliable and a consistency verdict would be a cascade off an
                // already-broken scrutinee. Every alternative still binds for
                // recovery, the first one's names stay in scope, and nothing is
                // reported, matching the Constructor/Tuple/Struct arms.
                let unresolved = matches!(ty, Ty::Var(_) | Ty::Error);
                let mut consistent = true;
                for alternative in rest {
                    self.env = env_before.clone();
                    if let (
                        Pattern::Regex {
                            binding: Some((name, _)),
                            ..
                        },
                        Pattern::Regex {
                            pattern,
                            captures,
                            binding,
                            ..
                        },
                    ) = (&first.0, &alternative.0)
                    {
                        self.bind_regex_pattern(
                            pattern,
                            captures,
                            binding.as_ref(),
                            ty,
                            &alternative.1,
                            first_env.lookup_ref(*name).map(|binding| &binding.ty),
                        );
                    } else {
                        self.bind_pattern(&alternative.0, ty, is_mutable, &alternative.1);
                    }
                    let names = or_branch_bound_names(&env_before, &self.env);
                    let alternative_env = self.env.clone();
                    if unresolved
                        || self.or_pattern_bindings_match(
                            &first_env,
                            &alternative_env,
                            &first_names,
                            &names,
                        )
                    {
                        continue;
                    }
                    consistent = false;
                    let error = self.or_pattern_mismatch(
                        span,
                        (first, &first_env, &first_names),
                        (alternative, &alternative_env, &names),
                    );
                    self.errors.push(error);
                }
                self.env = if consistent { first_env } else { env_before };
                // A failed object join still introduces the name for error
                // recovery. Do not report its uses as undefined as well.
                if !consistent {
                    if let Pattern::Regex {
                        binding: Some((name, definition)),
                        ..
                    } = &first.0
                    {
                        self.env
                            .define_with_span(*name, Ty::Error, false, definition.clone());
                    }
                }
            }
            Pattern::NominalPath { .. } | Pattern::ContextVariant(_) => {
                unreachable!("handled before checker dispatch")
            }
        }
    }

    /// A struct variant at an arm's root, contextual (`.Moved { .. }`) or
    /// qualified (`Move.Moved { .. }`). The same checked record plan owns its
    /// bindings and nested predicates as when the variant sits in a payload.
    fn struct_variant_arm_resolution(
        &mut self,
        variant_match: Option<VariantMatch>,
        fields: &[hew_parser::ast::PatternField],
        pattern_span: &Span,
        scrutinee_ty: &Ty,
    ) -> Option<ArmResolution> {
        let payload = self.build_record_payload_variant_pattern(
            None,
            scrutinee_ty.clone(),
            variant_match?,
            fields,
            pattern_span,
            pattern_span,
        )?;
        Some(ArmResolution {
            pattern_kind: PatternKind::VariantCtor,
            variant_match: Some(payload.variant_match),
            payload_bindings: payload.bindings,
            payload_variant_patterns: payload.nested,
            scrutinee_read: ScrutineeRead::Value,
        })
    }

    fn tuple_variant_arm_resolution(
        &mut self,
        name: &str,
        patterns: &[Spanned<Pattern>],
        pattern_span: &Span,
        scrutinee_ty: &Ty,
    ) -> Option<ArmResolution> {
        let short_name = name.rsplit("::").next().unwrap_or(name);
        let variant_match = self.resolve_variant_match(name, scrutinee_ty);
        let payload_tys = self
            .lookup_variant_types(name, scrutinee_ty, patterns.len())
            .unwrap_or_else(|| vec![Ty::Error; patterns.len()]);
        let mut ctor_field_idxs = HashSet::default();
        let mut payload_variant_patterns = Vec::new();
        for (field_idx, (sub_pattern, sub_span)) in patterns.iter().enumerate() {
            let payload_ty = payload_tys.get(field_idx).cloned().unwrap_or(Ty::Error);
            let resolved_payload = self.normalize_for_use(&payload_ty);
            let nested_constructor = self.nested_constructor_parts(sub_pattern, &resolved_payload);
            if let Some((constructor_name, inner_patterns)) = nested_constructor {
                ctor_field_idxs.insert(field_idx);
                let nested = self.build_payload_variant_pattern(
                    field_idx,
                    &payload_ty,
                    constructor_name,
                    inner_patterns,
                    sub_span,
                    pattern_span,
                )?;
                payload_variant_patterns.push(nested);
            } else if !matches!(sub_pattern, Pattern::Identifier(_)) {
                if let Some(label) = unsupported_payload_subpattern_label(self, sub_pattern) {
                    self.report_error_with_note(
                        crate::error::TypeErrorKind::UnsupportedPayloadSubpattern {
                            variant_name: short_name.to_string(),
                            kind_label: label.to_string(),
                        },
                        sub_span,
                        format!(
                            "payload subpattern `{label}` in `{short_name}(...)` is unsupported"
                        ),
                        pattern_span,
                        PAYLOAD_SUBPATTERN_NOTE.to_string(),
                    );
                    return None;
                }
            }
        }
        let payload_bindings = patterns
            .iter()
            .zip(payload_tys.iter())
            .enumerate()
            .filter_map(|(field_idx, ((sub_pattern, _), ty))| {
                if ctor_field_idxs.contains(&field_idx) {
                    return None;
                }
                let Pattern::Identifier(binding_name) = sub_pattern else {
                    return None;
                };
                Some(PayloadBinding {
                    field_idx,
                    binding_name: binding_name.to_string(),
                    def_span: self
                        .env
                        .lookup_ref(*binding_name)
                        .and_then(|binding| binding.def_span.clone()),
                    ty: self.project_assoc_types(ty),
                })
            })
            .collect();
        Some(ArmResolution {
            pattern_kind: PatternKind::VariantCtor,
            variant_match,
            payload_bindings,
            payload_variant_patterns,
            scrutinee_read: ScrutineeRead::Value,
        })
    }

    /// Check an `if` / `while` pattern condition (§12.5).
    ///
    /// Opens one scope for the whole condition, then checks the operands left
    /// to right: each `let` binds its pattern before the operands to its right
    /// are checked, so a later operand sees the names an earlier one bound.
    /// The scope stays open for the caller to check the then block in; the
    /// caller pops it, which is what keeps the condition's bindings out of the
    /// `else` arm.
    ///
    /// Returns the ownership state where the condition fails: the join of
    /// each operand's failure, after its scrutinee or test ran and before a
    /// `let` takes anything.
    pub(super) fn check_condition(
        &mut self,
        conditions: &[ConditionItem],
        span: &Span,
    ) -> crate::env::OwnershipSnapshot {
        self.env.push_scope();
        let mut failures = Vec::with_capacity(conditions.len());
        for item in conditions {
            match item {
                ConditionItem::Let { pattern, expr } => {
                    let scrutinee_ty = self.synthesize(&expr.0, &expr.1);
                    let place = self.expr_place(&expr.0);
                    let loan = self.reads_affine_loan(&expr.0, &expr.1);
                    self.record_scrutinee_take(expr, &scrutinee_ty, loan, [pattern]);
                    failures.push(self.env.ownership_snapshot());
                    self.bind_scrutinee_pattern(pattern, &scrutinee_ty, false, place, loan);
                    // Record the pattern resolution so HIR lowering consumes the
                    // same `pattern_resolutions` side-table that powers `match`.
                    self.record_arm_resolution(&pattern.0, &pattern.1, &scrutinee_ty);
                    self.record_pattern_value_sources(pattern, &scrutinee_ty, expr);
                    self.record_pattern_discard_cleanups(pattern, &scrutinee_ty, expr, loan);
                    self.enter_generator_pattern_discards(pattern, &scrutinee_ty, expr, loan);
                    self.record_refutable_pattern_mismatch_cleanups(
                        pattern,
                        &scrutinee_ty,
                        expr,
                        loan,
                    );
                }
                ConditionItem::Expr(expr) => {
                    self.check_against(&expr.0, &expr.1, &Ty::Bool);
                    failures.push(self.env.ownership_snapshot());
                }
            }
        }
        let success = self.env.ownership_snapshot();
        let Some((first, _)) = failures.split_first() else {
            return success;
        };
        if failures.len() == 1 {
            return first.clone();
        }
        let first = first.clone();
        let arms: Vec<super::branch_join::BranchArmExit> = failures
            .into_iter()
            .map(|ownership| super::branch_join::BranchArmExit {
                ownership,
                diverges: false,
            })
            .collect();
        self.join_branch_ownership(&first, &arms, span);
        let failure = self.env.ownership_snapshot();
        self.env.restore_ownership(&success);
        failure
    }

    /// Classify an arm pattern into an [`ArmResolution`] and record it in
    /// `pending_pattern_resolutions` keyed by the arm's pattern span.
    ///
    /// Called from both `check_match_stmt` and `check_match_expr` *after*
    /// `bind_pattern` has already accepted the arm (so the scrutinee type is
    /// known and the payload bindings are sound).
    ///
    /// `Pattern::Or` records each leaf under that leaf's own span. The enclosing
    /// or-node has no resolution entry because downstream expansion consumes the
    /// independently classified leaves.
    #[expect(
        clippy::too_many_lines,
        reason = "pattern classification requires one branch per AST variant; extraction would hide the shape"
    )]
    pub(super) fn record_arm_resolution(
        &mut self,
        pattern: &Pattern,
        pattern_span: &Span,
        scrutinee_ty: &Ty,
    ) {
        // A pattern refused while binding has had its diagnostic; it
        // publishes no resolution and is not classified a second time.
        if self.pattern_has_error(pattern_span) {
            return;
        }
        // Use the same expanded type as pattern binding. HIR needs the
        // constructor of the enum even when its use site names an alias.
        let scrutinee_ty = &self.normalize_for_use(scrutinee_ty);
        let key = super::types::SpanKey::in_module(pattern_span, self.current_module_idx);

        let mut resolution = match pattern {
            Pattern::Wildcard => ArmResolution {
                pattern_kind: PatternKind::Wildcard,
                variant_match: None,
                payload_bindings: vec![],
                payload_variant_patterns: vec![],
                scrutinee_read: ScrutineeRead::Value,
            },
            Pattern::Literal(_) | Pattern::Range { .. } => ArmResolution {
                pattern_kind: PatternKind::Literal,
                variant_match: None,
                payload_bindings: vec![],
                payload_variant_patterns: vec![],
                scrutinee_read: ScrutineeRead::Value,
            },
            Pattern::Identifier(name) => {
                // Resolve whether this identifier names a unit-variant constructor
                // or is a plain binder.  Path-qualified names (`name.contains("::")`)
                // are always constructors (a binder cannot contain `::`). For bare
                // names, use scope resolution against the scrutinee type, never
                // casing: if the name resolves to
                // a known unit-variant, classify it as a VariantCtor; otherwise it
                // is a Binding regardless of case. This allows uppercase plain
                // binders like `INF` or `MAX` against non-enum types.
                if name.name.as_str().contains("::") {
                    let variant_match =
                        self.resolve_variant_match(name.name.as_str(), scrutinee_ty);
                    ArmResolution {
                        pattern_kind: PatternKind::VariantCtor,
                        variant_match,
                        payload_bindings: vec![],
                        payload_variant_patterns: vec![],
                        scrutinee_read: ScrutineeRead::Value,
                    }
                } else {
                    let variant_match =
                        self.resolve_variant_match(name.name.as_str(), scrutinee_ty);
                    if variant_match.is_some() {
                        ArmResolution {
                            pattern_kind: PatternKind::VariantCtor,
                            variant_match,
                            payload_bindings: vec![],
                            payload_variant_patterns: vec![],
                            scrutinee_read: ScrutineeRead::Value,
                        }
                    } else {
                        ArmResolution {
                            pattern_kind: PatternKind::Binding,
                            variant_match: None,
                            payload_bindings: vec![],
                            payload_variant_patterns: vec![],
                            scrutinee_read: ScrutineeRead::Value,
                        }
                    }
                }
            }
            Pattern::NominalPath {
                path: one_path,
                payload: Some(hew_parser::ast::NominalPatternPayload::Tuple(patterns)),
            } if one_path.segments.len() == 1 && !self.is_record_ty(scrutinee_ty) => {
                let Some(resolution) = self.tuple_variant_arm_resolution(
                    &one_path.to_string(),
                    patterns,
                    pattern_span,
                    scrutinee_ty,
                ) else {
                    return;
                };
                resolution
            }
            Pattern::NominalPath {
                path: one_path,
                payload: Some(payload),
            } if self.is_record_ty(scrutinee_ty) => {
                let fields = &*payload.record_fields();
                // A record destructure. A struct variant, however it is
                // spelled, takes the variant arm below.
                let name = &one_path.to_string();
                let (field_tys, field_order) =
                    if self.record_pattern_names_scrutinee(one_path, scrutinee_ty, pattern_span) {
                        if let Some(td) = self.ty_type_def(scrutinee_ty).cloned() {
                            // Plain record struct — TypeDef::field_order is the
                            // canonical ABI order used by MIR/codegen. Synthetic
                            // test TypeDefs may leave it empty, in which case we
                            // fall back to sorted field names only for recovery.
                            let type_params = td.type_params.clone();
                            let type_args = if let Ty::Named { args, .. } = scrutinee_ty {
                                args.clone()
                            } else {
                                vec![]
                            };
                            let ftm: rustc_hash::FxHashMap<String, Ty> = td
                                .fields
                                .iter()
                                .map(|(fname, fty)| {
                                    (
                                        fname.clone(),
                                        self.instantiate_type_def_member(
                                            fty,
                                            &type_params,
                                            &type_args,
                                        ),
                                    )
                                })
                                .collect();
                            let order = if td.field_order.is_empty() {
                                let mut names: Vec<String> = ftm.keys().cloned().collect();
                                names.sort();
                                names
                            } else {
                                td.field_order.clone()
                            };
                            (ftm, Some(order))
                        } else {
                            (rustc_hash::FxHashMap::default(), None)
                        }
                    } else {
                        (rustc_hash::FxHashMap::default(), None)
                    };

                // Compute field_idx using declaration order. Missing-field
                // validation and rest erasure are owned by PatternPlan.
                let ordered_field_names: Vec<String> = field_order.unwrap_or_else(|| {
                    let mut names: Vec<String> = field_tys.keys().cloned().collect();
                    names.sort();
                    names
                });
                let mut ctor_field_idxs: HashSet<usize> = HashSet::default();
                let mut payload_variant_patterns: Vec<PayloadVariantPattern> = Vec::new();
                for pf in fields {
                    let Some((sub_pat, sub_span)) = &pf.pattern else {
                        continue;
                    };
                    let field_ty = field_tys
                        .get(pf.name.name.as_str())
                        .cloned()
                        .unwrap_or(Ty::Error);
                    let resolved_field = self.normalize_for_use(&field_ty);
                    if let Some((ctor_name, inner_patterns)) =
                        self.nested_constructor_parts(sub_pat, &resolved_field)
                    {
                        let Some(field_idx) = ordered_field_names
                            .iter()
                            .position(|n| n == pf.name.name.as_str())
                        else {
                            continue;
                        };
                        ctor_field_idxs.insert(field_idx);
                        let Some(pvp) = self.build_payload_variant_pattern(
                            field_idx,
                            &field_ty,
                            ctor_name,
                            inner_patterns,
                            sub_span,
                            pattern_span,
                        ) else {
                            return;
                        };
                        payload_variant_patterns.push(pvp);
                        continue;
                    }
                    if let Some(label) = unsupported_project_subpattern_label(self, sub_pat) {
                        self.report_error_with_note(
                            crate::error::TypeErrorKind::DestructurePattern,
                            sub_span,
                            format!(
                                "field subpattern `{label}` in `{}` is unsupported; bind the field to a name and match it separately",
                                match payload {
                                    hew_parser::ast::NominalPatternPayload::Record { .. } => {
                                        format!("{name} {{ {} }}", pf.name)
                                    }
                                    hew_parser::ast::NominalPatternPayload::Tuple(_) => {
                                        format!("{name}(..)")
                                    }
                                }
                            ),
                            pattern_span,
                            "record match destructure supports field bindings (`x`), \
                             explicit binding aliases (`x: y`), wildcards (`x: _`), \
                             literal field predicates and nested variant patterns \
                             (`x: .Some(v)`); nested aggregate field patterns remain \
                             unsupported"
                                .to_string(),
                        );
                        return;
                    }
                }
                let payload_bindings: Vec<PayloadBinding> = fields
                    .iter()
                    .filter_map(|pf| {
                        let field_idx = ordered_field_names
                            .iter()
                            .position(|n| n == pf.name.name.as_str())?;
                        if ctor_field_idxs.contains(&field_idx) {
                            return None; // Handled as a nested variant pattern above.
                        }
                        let ty = field_tys.get(pf.name.name.as_str()).cloned()?;
                        // Only emit a PayloadBinding for the concrete binding
                        // name, not for sub-patterns (those are handled by
                        // recursion in bind_pattern, not recorded here).
                        let binding_name = if let Some((sub_pat, _)) = &pf.pattern {
                            binding_name_for_pattern(sub_pat)
                        } else {
                            Some(pf.name)
                        };
                        binding_name.map(|binding_name| PayloadBinding {
                            field_idx,
                            def_span: self
                                .env
                                .lookup_ref(binding_name)
                                .and_then(|binding| binding.def_span.clone()),
                            binding_name: binding_name.to_string(),
                            ty: self.project_assoc_types(&ty),
                        })
                    })
                    .collect();

                ArmResolution {
                    pattern_kind: PatternKind::StructPattern,
                    variant_match: None,
                    payload_bindings,
                    payload_variant_patterns,
                    scrutinee_read: ScrutineeRead::Value,
                }
            }
            // Shorthand `{ a, b }` stands only where a binding cannot fail, in
            // a `let` or `for` binding: a match arm, `if let`, `while let` and
            // `let … else` refuse it here.
            Pattern::RecordShorthand { .. } => {
                self.report_error(
                    crate::error::TypeErrorKind::DestructurePattern,
                    pattern_span,
                    "record shorthand pattern `{ .. }` stands only in a `let` or `for` \
                     binding; write the record type before the braces"
                        .to_string(),
                );
                return;
            }
            Pattern::Tuple(pats) => {
                // Compute element types before the subpattern validation loop so we can
                // resolve bare identifier subpatterns against their slot types.
                let elem_tys: Vec<Ty> = if let Ty::Tuple(tys) = scrutinee_ty {
                    tys.clone()
                } else {
                    vec![Ty::Error; pats.len()]
                };
                let mut ctor_field_idxs: HashSet<usize> = HashSet::default();
                let mut payload_variant_patterns: Vec<PayloadVariantPattern> = Vec::new();
                for (field_idx, (sub_pat, sub_span)) in pats.iter().enumerate() {
                    let elem_ty = elem_tys.get(field_idx).cloned().unwrap_or(Ty::Error);
                    let resolved_elem = self.normalize_for_use(&elem_ty);
                    if let Some((ctor_name, inner_patterns)) =
                        self.nested_constructor_parts(sub_pat, &resolved_elem)
                    {
                        ctor_field_idxs.insert(field_idx);
                        let Some(pvp) = self.build_payload_variant_pattern(
                            field_idx,
                            &elem_ty,
                            ctor_name,
                            inner_patterns,
                            sub_span,
                            pattern_span,
                        ) else {
                            return;
                        };
                        payload_variant_patterns.push(pvp);
                        continue;
                    }
                    if let Some(label) = unsupported_project_subpattern_label(self, sub_pat) {
                        self.report_error_with_note(
                            crate::error::TypeErrorKind::DestructurePattern,
                            sub_span,
                            format!(
                                "tuple subpattern `{label}` in match destructure is unsupported; bind the element to a name and match it separately"
                            ),
                            pattern_span,
                            "tuple match destructure supports element bindings (`x`), wildcards (`_`), \
                             unit subpatterns (`()`), literal element predicates and nested variant \
                             patterns (`.Some(v)`); nested aggregate element patterns remain unsupported"
                                .to_string(),
                        );
                        return;
                    }
                }
                let payload_bindings: Vec<PayloadBinding> = pats
                    .iter()
                    .zip(elem_tys.iter())
                    .enumerate()
                    .filter_map(|(field_idx, ((sub_pat, _sub_span), ty))| {
                        if ctor_field_idxs.contains(&field_idx) {
                            return None; // Handled as a nested variant pattern above.
                        }
                        binding_name_for_pattern(sub_pat).map(|binding_name| PayloadBinding {
                            field_idx,
                            def_span: self
                                .env
                                .lookup_ref(binding_name)
                                .and_then(|binding| binding.def_span.clone()),
                            binding_name: binding_name.to_string(),
                            ty: self.project_assoc_types(ty),
                        })
                    })
                    .collect();
                ArmResolution {
                    pattern_kind: PatternKind::TuplePattern,
                    variant_match: None,
                    payload_bindings,
                    payload_variant_patterns,
                    scrutinee_read: ScrutineeRead::Value,
                }
            }
            Pattern::Or(alternatives) => {
                for alternative in alternatives {
                    self.record_arm_resolution(&alternative.0, &alternative.1, scrutinee_ty);
                }
                return;
            }
            // Binding the pattern records its checked captures and their types.
            Pattern::Regex { .. } => return,
            Pattern::ContextVariant(context) => match context.payload.as_ref() {
                None => ArmResolution {
                    pattern_kind: PatternKind::VariantCtor,
                    variant_match: self
                        .resolve_variant_match(context.name.name.as_str(), scrutinee_ty),
                    payload_bindings: Vec::new(),
                    payload_variant_patterns: Vec::new(),
                    scrutinee_read: ScrutineeRead::Value,
                },
                Some(hew_parser::ast::NominalPatternPayload::Tuple(patterns)) => {
                    let Some(resolution) = self.tuple_variant_arm_resolution(
                        context.name.name.as_str(),
                        patterns,
                        pattern_span,
                        scrutinee_ty,
                    ) else {
                        return;
                    };
                    resolution
                }
                Some(hew_parser::ast::NominalPatternPayload::Record { fields, .. }) => {
                    let Some(resolution) = self.struct_variant_arm_resolution(
                        self.resolve_variant_match(context.name.name.as_str(), scrutinee_ty),
                        fields,
                        pattern_span,
                        scrutinee_ty,
                    ) else {
                        return;
                    };
                    resolution
                }
            },
            Pattern::NominalPath { path, payload } => {
                let Some(name) = nominal_path_leaf(path) else {
                    return;
                };
                if self.variant_path_owner_matches(path, scrutinee_ty) {
                    match payload.as_ref() {
                        None => ArmResolution {
                            pattern_kind: PatternKind::VariantCtor,
                            variant_match: self.resolve_variant_path_match(path, scrutinee_ty),
                            payload_bindings: Vec::new(),
                            payload_variant_patterns: Vec::new(),
                            scrutinee_read: ScrutineeRead::Value,
                        },
                        Some(hew_parser::ast::NominalPatternPayload::Tuple(patterns)) => {
                            let Some(resolution) = self.tuple_variant_arm_resolution(
                                name,
                                patterns,
                                pattern_span,
                                scrutinee_ty,
                            ) else {
                                return;
                            };
                            resolution
                        }
                        Some(hew_parser::ast::NominalPatternPayload::Record { fields, .. }) => {
                            let Some(resolution) = self.struct_variant_arm_resolution(
                                self.resolve_variant_path_match(path, scrutinee_ty),
                                fields,
                                pattern_span,
                                scrutinee_ty,
                            ) else {
                                return;
                            };
                            resolution
                        }
                    }
                } else {
                    ArmResolution {
                        pattern_kind: PatternKind::VariantCtor,
                        variant_match: None,
                        payload_bindings: Vec::new(),
                        payload_variant_patterns: Vec::new(),
                        scrutinee_read: ScrutineeRead::Value,
                    }
                }
            }
        };

        resolution.scrutinee_read = self
            .pattern_reads
            .remove(&key)
            .unwrap_or(ScrutineeRead::Value);
        self.pending_pattern_resolutions.insert(key, resolution);
    }

    /// Resolve a slot's constructor against its checked type. Record payloads
    /// use the same declaration-order field plan as top-level record patterns.
    fn nested_constructor_parts<'p>(
        &self,
        sub_pattern: &'p Pattern,
        slot_ty: &Ty,
    ) -> Option<(&'p str, NestedConstructorPayload<'p>)> {
        use hew_parser::ast::NominalPatternPayload;
        let (name, payload) = match sub_pattern {
            Pattern::Identifier(name) => {
                return (name.name.as_str().contains("::")
                    || self
                        .resolve_variant_match(name.name.as_str(), slot_ty)
                        .is_some())
                .then_some((name.name.as_str(), NestedConstructorPayload::Tuple(&[])));
            }
            Pattern::ContextVariant(context) => {
                (context.name.name.as_str(), context.payload.as_ref())
            }
            Pattern::NominalPath { path, payload }
                if self.resolve_variant_path_match(path, slot_ty).is_some() =>
            {
                (nominal_path_leaf(path)?, payload.as_ref())
            }
            _ => return None,
        };
        let payload = match payload {
            None => NestedConstructorPayload::Tuple(&[]),
            Some(NominalPatternPayload::Tuple(patterns)) => {
                NestedConstructorPayload::Tuple(patterns)
            }
            Some(NominalPatternPayload::Record { fields, .. }) => {
                NestedConstructorPayload::Record(fields)
            }
        };
        Some((name, payload))
    }

    #[expect(
        clippy::too_many_lines,
        reason = "inline resolution logic for nested constructor subpatterns requires \
                  one branch per sub-pattern shape; extraction would hide the control flow"
    )]
    fn build_payload_variant_pattern(
        &mut self,
        field_idx: usize,
        payload_ty: &Ty,
        ctor_name: &str,
        payload: NestedConstructorPayload<'_>,
        sub_span: &Span,
        pattern_span: &Span,
    ) -> Option<PayloadVariantPattern> {
        let resolved_payload_ty = self.normalize_for_use(payload_ty);
        let short_name = ctor_name.rsplit("::").next().unwrap_or(ctor_name);
        let Some(variant_match) = self.resolve_variant_match(ctor_name, &resolved_payload_ty)
        else {
            // `bind_pattern` already reported a mismatch for
            // `Pattern::Constructor` shapes (it recursed through the payload),
            // but constructor-like identifiers (unit variants) take the plain
            // binding path there and arrive unvalidated — report here so the
            // arm fails closed with a named diagnostic either way.
            if matches!(payload, NestedConstructorPayload::Tuple(patterns) if patterns.is_empty()) {
                self.report_error(
                    crate::error::TypeErrorKind::Mismatch {
                        expected: resolved_payload_ty.user_facing().to_string(),
                        actual: ctor_name.to_string(),
                    },
                    sub_span,
                    format!(
                        "variant `{ctor_name}` is not a member of `{}`",
                        resolved_payload_ty.user_facing()
                    ),
                );
            }
            return None;
        };
        let inner_patterns = match payload {
            NestedConstructorPayload::Tuple(patterns) => patterns,
            NestedConstructorPayload::Record(fields) => {
                return self.build_record_payload_variant_pattern(
                    Some(field_idx),
                    resolved_payload_ty,
                    variant_match,
                    fields,
                    sub_span,
                    pattern_span,
                );
            }
        };
        let inner_payload_tys = self
            .lookup_variant_types(ctor_name, &resolved_payload_ty, inner_patterns.len())
            .unwrap_or_else(|| vec![Ty::Error; inner_patterns.len()]);
        let mut bindings: Vec<PayloadBinding> = Vec::new();
        let mut nested: Vec<PayloadVariantPattern> = Vec::new();
        let mut literals = Vec::new();
        for (inner_idx, (sub_pat, inner_span)) in inner_patterns.iter().enumerate() {
            let inner_ty = inner_payload_tys
                .get(inner_idx)
                .cloned()
                .unwrap_or(Ty::Error);
            let resolved_inner = self.normalize_for_use(&inner_ty);
            if let Some((inner_ctor, inner_subs)) =
                self.nested_constructor_parts(sub_pat, &resolved_inner)
            {
                let pvp = self.build_payload_variant_pattern(
                    inner_idx,
                    &inner_ty,
                    inner_ctor,
                    inner_subs,
                    inner_span,
                    pattern_span,
                )?;
                nested.push(pvp);
                continue;
            }
            match sub_pat {
                Pattern::Wildcard => {}
                Pattern::Tuple(pats) if pats.is_empty() => {}
                Pattern::Literal(_) | Pattern::Range { .. } => {
                    literals.push(PayloadLiteralPattern {
                        field_idx: inner_idx,
                        literal: LiteralTest::of_pattern(sub_pat)
                            .expect("a literal or range pattern makes a literal test"),
                        ty: resolved_inner,
                    });
                }
                Pattern::Identifier(binding_name) => {
                    // All plain identifiers (including uppercase ones that did
                    // not resolve as constructors above) are plain bindings.
                    bindings.push(PayloadBinding {
                        field_idx: inner_idx,
                        binding_name: binding_name.to_string(),
                        def_span: self
                            .env
                            .lookup_ref(*binding_name)
                            .and_then(|binding| binding.def_span.clone()),
                        ty: self.project_assoc_types(&inner_ty),
                    });
                }
                other => {
                    // Aggregate destructures, or-patterns and regex subpatterns
                    // require their own checked projection contracts.
                    let label = nested_constructor_payload_label(self, other);
                    self.report_error_with_note(
                        crate::error::TypeErrorKind::UnsupportedPayloadSubpattern {
                            variant_name: short_name.to_string(),
                            kind_label: label.to_string(),
                        },
                        inner_span,
                        format!(
                            "payload subpattern `{label}` in `{short_name}(...)` is unsupported"
                        ),
                        pattern_span,
                        NESTED_CONSTRUCTOR_PAYLOAD_NOTE.to_string(),
                    );
                    return None;
                }
            }
        }
        Some(PayloadVariantPattern {
            field_idx,
            payload_ty: resolved_payload_ty,
            variant_match,
            bindings,
            literals,
            nested,
        })
    }

    fn build_record_payload_variant_pattern(
        &mut self,
        payload_slot: Option<usize>,
        payload_ty: Ty,
        variant_match: VariantMatch,
        fields: &[hew_parser::ast::PatternField],
        sub_span: &Span,
        pattern_span: &Span,
    ) -> Option<PayloadVariantPattern> {
        let key = super::types::SpanKey::in_module(sub_span, self.current_module_idx);
        let plan = self.pending_pattern_plans.get(&key)?.clone();
        let mut bindings = Vec::new();
        let mut literals = Vec::new();
        let mut nested = Vec::new();
        for field in plan.fields {
            let field_idx = field.decl_idx as usize;
            let ty = self.normalize_for_use(&field.ty);
            match field.sub {
                PlanSub::Binding(binding_name) => bindings.push(PayloadBinding {
                    field_idx,
                    def_span: self
                        .env
                        .lookup_ref(binding_name)
                        .and_then(|binding| binding.def_span.clone()),
                    binding_name: binding_name.to_string(),
                    ty,
                }),
                PlanSub::Wildcard => {}
                PlanSub::Literal(literal) => literals.push(PayloadLiteralPattern {
                    field_idx,
                    literal,
                    ty,
                }),
                PlanSub::Nested(_) => {
                    let (pattern, span) = fields
                        .iter()
                        .find(|source| source.name.name.as_str() == field.name)
                        .and_then(|source| source.pattern.as_ref())?;
                    // Root aggregates already have a checked PatternPlan and
                    // HIR's typed destructure prelude. Recursive constructor
                    // predicates have no aggregate projection contract yet.
                    if let Some((name, payload)) = self.nested_constructor_parts(pattern, &ty) {
                        nested.push(self.build_payload_variant_pattern(
                            field_idx,
                            &ty,
                            name,
                            payload,
                            span,
                            pattern_span,
                        )?);
                    } else {
                        // At an arm's root a field also holds a destructure of
                        // bindings; inside a payload it holds no destructure.
                        let (label, note) = if payload_slot.is_some() {
                            (
                                Some(nested_constructor_payload_label(self, pattern)),
                                NESTED_CONSTRUCTOR_PAYLOAD_NOTE,
                            )
                        } else {
                            (
                                unsupported_payload_subpattern_label(self, pattern),
                                STRUCT_VARIANT_FIELD_NOTE,
                            )
                        };
                        if let Some(label) = label {
                            let variant = &variant_match.variant_name;
                            self.report_error_with_note(
                                TypeErrorKind::UnsupportedPayloadSubpattern {
                                    variant_name: variant.clone(),
                                    kind_label: label.to_string(),
                                },
                                span,
                                format!(
                                    "payload subpattern `{label}` in `{variant} {{ {} }}` is unsupported",
                                    field.name
                                ),
                                pattern_span,
                                note.to_string(),
                            );
                            return None;
                        }
                    }
                }
            }
        }
        Some(PayloadVariantPattern {
            // An arm root has no enclosing payload slot; its caller publishes
            // the bindings and predicates directly from this checked record.
            field_idx: payload_slot.unwrap_or_default(),
            payload_ty,
            variant_match,
            bindings,
            literals,
            nested,
        })
    }

    /// Resolve the source variant-match descriptor for a constructor written at
    /// `variant_surface_name` against `scrutinee_ty`. Returns `None` only for
    /// built-in types whose variant resolution failed (which also fails
    /// `bind_pattern`), so callers can treat `None` as "checker already emitted
    /// an error for this arm".
    pub(super) fn resolve_variant_match(
        &self,
        variant_surface_name: &str,
        scrutinee_ty: &Ty,
    ) -> Option<VariantMatch> {
        if !self.variant_surface_owner_matches(variant_surface_name, scrutinee_ty) {
            return None;
        }
        let short_name = variant_surface_name
            .rsplit("::")
            .next()
            .unwrap_or(variant_surface_name);
        // Built-in Option<T>
        if scrutinee_ty.as_option().is_some() {
            return match short_name {
                "Some" | "None" => Some(VariantMatch {
                    type_name: "Option".to_string(),
                    variant_name: short_name.to_string(),
                }),
                _ => None,
            };
        }
        // Built-in Result<T, E>
        if scrutinee_ty.as_result().is_some() {
            return match short_name {
                "Ok" | "Err" => Some(VariantMatch {
                    type_name: "Result".to_string(),
                    variant_name: short_name.to_string(),
                }),
                _ => None,
            };
        }
        // User enum
        if let Some(type_name) = scrutinee_ty.type_name() {
            if let Some(td) = self.ty_type_def(scrutinee_ty).cloned() {
                if td.variants.contains_key(short_name) {
                    return Some(VariantMatch {
                        type_name: type_name.to_string(),
                        variant_name: short_name.to_string(),
                    });
                }
            }
        }
        None
    }

    /// Publish what each segment of a qualified variant pattern names, as a
    /// written path elsewhere does: `Shape.Circle(r)` names the enum and its
    /// variant.
    fn publish_variant_pattern_path(&mut self, path: &hew_parser::ast::Path) {
        let Some(site) = self.scope_site() else {
            return;
        };
        // Segments past the longest resolvable prefix stay unpublished; the
        // variant check below reports a path that names nothing.
        let _ = self.scopes.resolve_prefix(
            &self.env,
            site,
            super::scope::Namespace::Type,
            &path.segments,
        );
    }

    fn resolve_variant_path_match(
        &self,
        path: &hew_parser::ast::Path,
        scrutinee_ty: &Ty,
    ) -> Option<VariantMatch> {
        if !self.variant_path_owner_matches(path, scrutinee_ty) {
            return None;
        }
        self.resolve_variant_match(nominal_path_leaf(path)?, scrutinee_ty)
    }

    pub(super) fn lookup_variant_path_types(
        &self,
        path: &hew_parser::ast::Path,
        enum_ty: &Ty,
        fallback_arity: usize,
    ) -> Option<Vec<Ty>> {
        if !self.variant_path_owner_matches(path, enum_ty) {
            return None;
        }
        self.lookup_variant_types(nominal_path_leaf(path)?, enum_ty, fallback_arity)
    }

    pub(super) fn lookup_variant_types(
        &self,
        variant_name: &str,
        enum_ty: &Ty,
        fallback_arity: usize,
    ) -> Option<Vec<Ty>> {
        if !self.variant_surface_owner_matches(variant_name, enum_ty) {
            return None;
        }
        // Strip enum prefix from qualified names (e.g., "Option::Some" -> "Some")
        let short_name = variant_name.rsplit("::").next().unwrap_or(variant_name);
        if let Some(inner) = enum_ty.as_option() {
            return match short_name {
                "Some" => Some(vec![inner.clone()]),
                "None" => Some(vec![]),
                _ => None,
            };
        }
        if let Some((ok, err)) = enum_ty.as_result() {
            return match short_name {
                "Ok" => Some(vec![ok.clone()]),
                "Err" => Some(vec![err.clone()]),
                _ => None,
            };
        }
        let type_name_opt = enum_ty.type_name();
        if type_name_opt.is_some() {
            if let Some(td) = self.ty_type_def(enum_ty).cloned() {
                // Substitute the scrutinee's concrete type args into tuple-variant
                // payload types so generic enum tuple variants bind with the
                // concrete type rather than the enum's free type parameters.
                let type_params = td.type_params.clone();
                let type_args = if let Ty::Named { args, .. } = enum_ty {
                    args.clone()
                } else {
                    vec![]
                };
                let subst_fields = |fields: &[Ty]| -> Vec<Ty> {
                    fields
                        .iter()
                        .map(|f| self.instantiate_type_def_member(f, &type_params, &type_args))
                        .collect()
                };
                if let Some(v) = td.variants.get(short_name) {
                    return match v {
                        VariantDef::Unit => Some(vec![]),
                        VariantDef::Tuple(fields) => Some(subst_fields(fields)),
                        VariantDef::Struct(_) if Self::variant_is_source_unit(&td, short_name) => {
                            Some(vec![])
                        }
                        VariantDef::Struct(_) => None,
                    };
                }
                if let Some(v) = td.variants.get(variant_name) {
                    return match v {
                        VariantDef::Unit => Some(vec![]),
                        VariantDef::Tuple(fields) => Some(subst_fields(fields)),
                        VariantDef::Struct(_)
                            if Self::variant_is_source_unit(&td, variant_name) =>
                        {
                            Some(vec![])
                        }
                        VariantDef::Struct(_) => None,
                    };
                }
                // Scrutinee type is a known enum — variant not found in it.
                // Do NOT fall through to global search; that would let
                // variants from unrelated enums silently type-check.
                if !td.variants.is_empty() {
                    return None;
                }
            }
        }
        // If the scrutinee is still unknown, keep constructor payloads flexible.
        if let Ty::Var(_) = enum_ty {
            return Some(
                (0..fallback_arity)
                    .map(|_| Ty::Var(TypeVar::fresh()))
                    .collect(),
            );
        }
        // Preserve payload bindings for recovery, but fail closed: an already
        // errored scrutinee must not seed fresh inference variables.
        if let Ty::Error = enum_ty {
            return Some(vec![Ty::Error; fallback_arity]);
        }
        None
    }
}
