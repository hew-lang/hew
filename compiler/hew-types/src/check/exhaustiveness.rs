//! Match exhaustiveness: one column-wise coverage authority.
//!
//! A `match` is exhaustive when its arms leave no value of the scrutinee type
//! uncovered, and a non-exhaustive `match` is an error for every scrutinee:
//! a run-time fallthrough reaches no arm at all.
//!
//! Coverage is decided on a pattern matrix — one row per unguarded arm leaf
//! (or-patterns flattened), one column per live slot. Column zero is split
//! over its type's constructor space: `bool`, enum variants, and the single
//! tuple/record constructor are enumerable, so when the rows already name
//! every constructor each one is recursed into with the columns it opens.
//! Integers, floats, strings, chars and opaque types have no enumerable
//! space, so only a wildcard or binding row covers them, unless a row tests
//! an integer or `char` column with a range pattern: then the column's values
//! split into intervals at every literal and range bound, and each interval
//! is a constructor that a literal or range row covers. When the rows leave
//! a constructor unnamed, coverage falls to the rows that admit any value —
//! the wildcard rows — and the unnamed constructors become the missing
//! shapes.
//!
//! The result is the missing shapes rendered as arm patterns, so both the
//! diagnostic text and its editor quick fix can name what to add.

use super::patterns::{nominal_path_leaf, range_bound_value, VariantPayloadShape};
#[allow(
    clippy::wildcard_imports,
    reason = "submodules mirror the legacy check namespace during the split"
)]
use super::*;
use hew_parser::ast::{NominalPatternPayload, PatternField};

/// The wildcard a specialized row borrows for a slot its pattern left open.
static WILDCARD: Pattern = Pattern::Wildcard;

/// One row of the pattern matrix: one pattern per live column.
type Row<'pattern> = Vec<&'pattern Pattern>;

/// One uncovered value shape, with prose and executable source spellings.
/// Both are rendered from the same constructor witness in the coverage walk.
#[derive(Clone, PartialEq, Eq)]
pub(super) struct MatchWitness {
    pub display: String,
    pub pattern: String,
}

impl MatchWitness {
    fn wildcard() -> Self {
        Self {
            display: "_".into(),
            pattern: "_".into(),
        }
    }
}

/// A constructor of one column's value space.
#[derive(Clone, PartialEq, Eq)]
enum Ctor {
    Bool(bool),
    /// A future variant has no source spelling.
    Unknown(String),
    /// A named variant of an enum, `Option`, `Result` or machine state.
    Variant(String),
    /// The single constructor of a tuple or record type.
    Product,
    /// The integers or `char` scalar values from the first bound to the
    /// second, inclusive: one interval of a column split by range patterns.
    Interval {
        low: i128,
        high: i128,
        char: bool,
    },
}

/// A constructor together with the columns it opens and how it is spelled.
struct CtorInfo {
    ctor: Ctor,
    /// Slot types in match order.
    slots: Vec<Ty>,
    /// Field names when the payload is a record shape, in declaration order.
    fields: Option<Vec<String>>,
    /// Surface head of a record product (`Point`); a tuple product has none.
    head: Option<String>,
    /// Bare source patterns ignore internal fields without erasing physical slots.
    source_unit: bool,
}

impl CtorInfo {
    fn variant(name: String, shape: &VariantPayloadShape, source_unit: bool) -> Self {
        let ctor = Ctor::Variant(name);
        match shape {
            VariantPayloadShape::Unit => Self {
                ctor,
                slots: Vec::new(),
                fields: None,
                head: None,
                source_unit,
            },
            VariantPayloadShape::Tuple(types) => Self {
                ctor,
                slots: types.clone(),
                fields: None,
                head: None,
                source_unit,
            },
            VariantPayloadShape::Struct(fields) => Self {
                ctor,
                slots: fields.iter().map(|(_, ty)| ty.clone()).collect(),
                fields: Some(fields.iter().map(|(name, _)| name.clone()).collect()),
                head: None,
                source_unit,
            },
        }
    }

    /// Spell this constructor as an arm pattern over its slot witnesses.
    fn render(&self, slots: &[MatchWitness]) -> MatchWitness {
        let render = |source: bool| {
            let spellings = slots
                .iter()
                .map(|slot| {
                    if source {
                        slot.pattern.as_str()
                    } else {
                        slot.display.as_str()
                    }
                })
                .collect::<Vec<_>>();
            let record = |head: &str| {
                let body = self.fields.as_ref().map_or_else(String::new, |fields| {
                    fields
                        .iter()
                        .zip(&spellings)
                        .map(|(field, witness)| format!("{field}: {witness}"))
                        .collect::<Vec<_>>()
                        .join(", ")
                });
                format!("{head} {{ {body} }}")
            };
            match &self.ctor {
                Ctor::Unknown(name) => {
                    if source {
                        "_".into()
                    } else {
                        format!("_ (open enum `{name}`)")
                    }
                }
                Ctor::Bool(value) => value.to_string(),
                Ctor::Interval { low, high, char } => {
                    let spell = |value: i128| {
                        if *char {
                            u32::try_from(value)
                                .ok()
                                .and_then(char::from_u32)
                                .map_or_else(|| value.to_string(), |ch| format!("{ch:?}"))
                        } else {
                            value.to_string()
                        }
                    };
                    if low == high {
                        spell(*low)
                    } else {
                        format!("{}..={}", spell(*low), spell(*high))
                    }
                }
                Ctor::Variant(name) => {
                    let head = if source {
                        format!(".{name}")
                    } else {
                        name.clone()
                    };
                    if self.source_unit {
                        head
                    } else if self.fields.is_some() {
                        record(&head)
                    } else if self.slots.is_empty() {
                        head
                    } else {
                        format!("{head}({})", spellings.join(", "))
                    }
                }
                Ctor::Product => match &self.head {
                    Some(head) if self.fields.is_some() => record(head),
                    Some(head) => format!("{head}({})", spellings.join(", ")),
                    None => format!("({})", spellings.join(", ")),
                },
            }
        };
        MatchWitness {
            display: render(false),
            pattern: render(true),
        }
    }

    /// This constructor with every slot left open. A tuple or record that no
    /// row takes apart is `_`: a nested one can't always be written out.
    fn open(&self) -> MatchWitness {
        if self.ctor == Ctor::Product {
            return MatchWitness::wildcard();
        }
        self.render(&vec![MatchWitness::wildcard(); self.slots.len()])
    }
}

impl Checker {
    /// The arm shapes `arms` leaves uncovered for `scrutinee_ty`, rendered as
    /// arm patterns. An empty result means the match is exhaustive.
    pub(super) fn missing_match_shapes(
        &self,
        arms: &[MatchArm],
        scrutinee_ty: &Ty,
    ) -> Vec<MatchWitness> {
        let leaves = Self::unguarded_leaf_patterns(arms);
        let rows: Vec<Row<'_>> = leaves.iter().map(|pattern| vec![*pattern]).collect();
        let mut shapes = Vec::new();
        for witness in self.missing_rows(&rows, std::slice::from_ref(scrutinee_ty)) {
            let shape = witness
                .into_iter()
                .next()
                .unwrap_or_else(MatchWitness::wildcard);
            if !shapes.contains(&shape) {
                shapes.push(shape);
            }
        }
        shapes
    }

    /// Warn at every arm after the first unguarded arm that matches every
    /// value, a `_` or a binding: arms are tested in order, so none of the
    /// later ones can run.
    pub(super) fn warn_unreachable_arms(&mut self, arms: &[MatchArm], scrutinee_ty: &Ty) {
        let Some(covering) = arms.iter().position(|arm| {
            arm.guard.is_none() && self.arm_admits_anything(&arm.pattern.0, scrutinee_ty)
        }) else {
            return;
        };
        let covering_span = arms[covering].pattern.1.clone();
        for arm in &arms[covering + 1..] {
            self.warnings.push(TypeError {
                fixes: Vec::new(),
                severity: crate::error::Severity::Warning,
                kind: TypeErrorKind::UnreachableCode,
                span: arm.pattern.1.clone(),
                message: "unreachable match arm: an earlier arm matches every value".to_string(),
                notes: vec![(
                    covering_span.clone(),
                    "this arm has no guard and matches every value".to_string(),
                    None,
                )],
                suggestions: vec![
                    "remove the arm, or move it above the arm that matches every value".to_string(),
                ],
                source_module: self.current_module.clone(),
            });
        }
    }

    /// The witnesses `rows` leaves uncovered over the column types `tys`.
    /// Each witness carries one rendered pattern per column.
    fn missing_rows(&self, rows: &[Row<'_>], tys: &[Ty]) -> Vec<Vec<MatchWitness>> {
        let Some((column_ty, rest_tys)) = tys.split_first() else {
            // No columns left: an empty matrix covers nothing, any row covers
            // everything.
            return if rows.is_empty() {
                vec![Vec::new()]
            } else {
                Vec::new()
            };
        };
        let space = self
            .interval_space(rows, column_ty)
            .or_else(|| self.ctor_space(column_ty));
        if space.as_ref().is_some_and(Vec::is_empty) {
            // An uninhabited column has no reachable value to cover.
            return Vec::new();
        }
        let space = space.unwrap_or_default();
        let named: Vec<bool> = space
            .iter()
            .map(|info| {
                rows.iter().any(|row| {
                    !self.is_catch_all_for_scrutinee(row[0], column_ty)
                        && self.specialize(row[0], column_ty, info).is_some()
                })
            })
            .collect();
        // The rows that admit any value cover the constructors no row names, or
        // the whole column when its values can't be listed.
        let open_tails = if space.is_empty() || !named.iter().all(|named| *named) {
            let rows: Vec<Row<'_>> = rows
                .iter()
                .filter(|row| self.is_catch_all_for_scrutinee(row[0], column_ty))
                .map(|row| row[1..].to_vec())
                .collect();
            // With no such row every later column is open too, so one witness
            // per constructor says all there is to say.
            let tails = if rows.is_empty() {
                vec![vec![MatchWitness::wildcard(); rest_tys.len()]]
            } else {
                self.missing_rows(&rows, rest_tys)
            };
            if tails.is_empty() {
                // These rows cover the named constructors as well.
                return Vec::new();
            }
            tails
        } else {
            Vec::new()
        };
        let with_open_tails = |head: MatchWitness| {
            open_tails.iter().map(move |tail| {
                let mut witness = vec![head.clone()];
                witness.extend_from_slice(tail);
                witness
            })
        };
        if space.is_empty() {
            return with_open_tails(MatchWitness::wildcard()).collect();
        }
        let mut missing = Vec::new();
        for (info, named) in space.iter().zip(named) {
            if named {
                missing.extend(self.missing_in_constructor(rows, info, column_ty, rest_tys));
            } else {
                missing.extend(with_open_tails(info.open()));
            }
        }
        missing
    }

    /// The witnesses `rows` leaves uncovered where column zero is `info`.
    fn missing_in_constructor(
        &self,
        rows: &[Row<'_>],
        info: &CtorInfo,
        column_ty: &Ty,
        rest_tys: &[Ty],
    ) -> Vec<Vec<MatchWitness>> {
        let mut next_rows = Vec::new();
        for row in rows {
            if let Some(mut prefix) = self.specialize(row[0], column_ty, info) {
                prefix.extend_from_slice(&row[1..]);
                next_rows.push(prefix);
            }
        }
        let mut next_tys = info.slots.clone();
        next_tys.extend_from_slice(rest_tys);
        self.missing_rows(&next_rows, &next_tys)
            .into_iter()
            .map(|witness| {
                let (slots, tail) = witness.split_at(info.slots.len());
                let mut row = vec![info.render(slots)];
                row.extend_from_slice(tail);
                row
            })
            .collect()
    }

    pub(super) fn is_open_wire_enum(&self, ty: &Ty) -> bool {
        let Ty::Named { head, .. } = ty else {
            return false;
        };
        head.declaration(&self.defs)
            .and_then(|id| self.serial_layouts.get(&id))
            .is_some_and(|layout| layout.open)
    }

    pub(super) fn external_open_enum(&self, ty: &Ty) -> Option<String> {
        let Ty::Named { head, .. } = ty else {
            return None;
        };
        let id = head.declaration(&self.defs)?;
        if !self.open_enums.contains(&id) {
            return None;
        }
        let declaration = id.declaration();
        if let (Some(owner), Some(site)) = (self.defs.module(declaration), self.scope_site()) {
            if self.defs.same_package(owner, site.file) {
                return None;
            }
        }
        Some(self.defs.name(declaration).to_string())
    }

    /// The constructor space of `ty`, or `None` when the space is unbounded
    /// (integers, floats, strings, chars, opaque and handle types) and only a
    /// wildcard or binding covers it. `Some(empty)` means uninhabited.
    fn ctor_space(&self, ty: &Ty) -> Option<Vec<CtorInfo>> {
        let ty = self.normalize_for_use(ty);
        match &ty {
            Ty::Never => return Some(Vec::new()),
            // Unit has exactly one value, spelled `()`.
            Ty::Unit => {
                return Some(vec![CtorInfo {
                    ctor: Ctor::Product,
                    slots: Vec::new(),
                    fields: None,
                    head: None,
                    source_unit: false,
                }])
            }
            Ty::Bool => {
                return Some(
                    [true, false]
                        .into_iter()
                        .map(|value| CtorInfo {
                            ctor: Ctor::Bool(value),
                            slots: Vec::new(),
                            fields: None,
                            head: None,
                            source_unit: false,
                        })
                        .collect(),
                )
            }
            Ty::Tuple(items) => {
                return Some(vec![CtorInfo {
                    ctor: Ctor::Product,
                    slots: items.clone(),
                    fields: None,
                    head: None,
                    source_unit: false,
                }])
            }
            _ => {}
        }
        let open = self.external_open_enum(&ty);
        let variants = self.enum_variant_payloads(&ty);
        if variants.is_some() || open.is_some() {
            // `Option` and `Result` are listed in their declaration order;
            // every other enum comes out of a hash map, so name order keeps
            // the diagnostic stable.
            let mut variants = variants.unwrap_or_default();
            if ty.as_option().is_none() && ty.as_result().is_none() {
                variants.sort_by(|(left, _), (right, _)| left.cmp(right));
            }
            return Some(
                variants
                    .into_iter()
                    .filter(|(_, shape)| !self.variant_is_unconstructable(shape))
                    .map(|(name, shape)| {
                        let source_unit = self
                            .ty_type_def(&ty)
                            .is_some_and(|td| Self::variant_is_source_unit(td, &name));
                        CtorInfo::variant(name, &shape, source_unit)
                    })
                    .chain(open.map(|name| CtorInfo {
                        ctor: Ctor::Unknown(name),
                        slots: Vec::new(),
                        fields: None,
                        head: None,
                        source_unit: true,
                    }))
                    .collect(),
            );
        }
        let td = self.ty_type_def(&ty)?.clone();
        match td.kind {
            TypeDefKind::Struct | TypeDefKind::Record => {
                let args = match &ty {
                    Ty::Named { args, .. } => args.clone(),
                    _ => Vec::new(),
                };
                let slots = td
                    .field_order
                    .iter()
                    .map(|field| {
                        td.fields
                            .get(field)
                            .map(|ty| self.instantiate_type_def_member(ty, &td.type_params, &args))
                    })
                    .collect::<Option<Vec<_>>>()?;
                Some(vec![CtorInfo {
                    ctor: Ctor::Product,
                    slots,
                    fields: (!td.has_unnamed_fields()).then(|| td.field_order.clone()),
                    head: Some(td.name.clone()),
                    source_unit: false,
                }])
            }
            _ => None,
        }
    }

    /// The intervals an integer or `char` column splits into when a row tests
    /// it with a range pattern, or `None` when no row does. Every literal and
    /// range bound of the column's rows starts or ends an interval, so each
    /// row's literal or range covers whole intervals.
    fn interval_space(&self, rows: &[Row<'_>], ty: &Ty) -> Option<Vec<CtorInfo>> {
        let ty = self.normalize_for_use(ty);
        let mut heads = Vec::new();
        for row in rows {
            Self::collect_scalar_heads(row[0], &mut heads);
        }
        if !heads.iter().any(|(_, ranged)| *ranged) {
            return None;
        }
        let is_char = matches!(ty, Ty::Char);
        let domain: Vec<(i128, i128)> = if is_char {
            vec![(0, 0xD7FF), (0xE000, 0x10_FFFF)]
        } else {
            // An integer literal no use constrains is an `i64`.
            let ty = if matches!(ty, Ty::IntLiteral { .. }) {
                Ty::I64
            } else {
                ty
            };
            vec![integer_type_range(&ty, self.pointer_width())?]
        };
        let mut cuts: Vec<i128> = heads
            .iter()
            .flat_map(|((low, high), _)| [*low, high.saturating_add(1)])
            .collect();
        cuts.sort_unstable();
        cuts.dedup();
        let mut space = Vec::new();
        for (domain_low, domain_high) in domain {
            let mut low = domain_low;
            for &cut in cuts
                .iter()
                .filter(|cut| **cut > domain_low && **cut <= domain_high)
            {
                space.push((low, cut - 1));
                low = cut;
            }
            space.push((low, domain_high));
        }
        Some(
            space
                .into_iter()
                .map(|(low, high)| CtorInfo {
                    ctor: Ctor::Interval {
                        low,
                        high,
                        char: is_char,
                    },
                    slots: Vec::new(),
                    fields: None,
                    head: None,
                    source_unit: false,
                })
                .collect(),
        )
    }

    /// The closed interval each literal or range head of a scalar column
    /// covers, flagged when the head is a range.
    fn collect_scalar_heads(head: &Pattern, out: &mut Vec<((i128, i128), bool)>) {
        match head {
            Pattern::Literal(literal) => {
                if let Some(value) = range_bound_value(literal) {
                    out.push(((value, value), false));
                }
            }
            Pattern::Range {
                start,
                end,
                inclusive,
            } => {
                if let (Some(low), Some(end)) =
                    (range_bound_value(&start.0), range_bound_value(&end.0))
                {
                    let high = if *inclusive { end } else { end - 1 };
                    if low <= high {
                        out.push(((low, high), true));
                    }
                }
            }
            _ => {}
        }
    }

    /// True when an arm's pattern matches every value: a wildcard, a binding,
    /// or an or-pattern with such an alternative.
    fn arm_admits_anything(&self, pattern: &Pattern, ty: &Ty) -> bool {
        match pattern {
            Pattern::Or(alternatives) => alternatives
                .iter()
                .any(|(alternative, _)| self.is_catch_all_for_scrutinee(alternative, ty)),
            _ => self.is_catch_all_for_scrutinee(pattern, ty),
        }
    }

    /// The sub-row `head` opens for `info`, or nothing when the head cannot
    /// match this constructor. An or-pattern stands only at the top of an arm,
    /// where it became one row per alternative.
    fn specialize<'pattern>(
        &self,
        head: &'pattern Pattern,
        ty: &Ty,
        info: &CtorInfo,
    ) -> Option<Row<'pattern>> {
        let open = || Some(vec![&WILDCARD; info.slots.len()]);
        let variant_name = match &info.ctor {
            Ctor::Variant(name) => Some(name.as_str()),
            _ => None,
        };
        match head {
            Pattern::Wildcard | Pattern::Identifier(_) => open(),
            Pattern::Literal(Literal::Bool(value)) if info.ctor == Ctor::Bool(*value) => {
                Some(Vec::new())
            }
            Pattern::Literal(_) | Pattern::Range { .. } => {
                let Ctor::Interval { low, high, .. } = info.ctor else {
                    return None;
                };
                let mut covered = Vec::new();
                Self::collect_scalar_heads(head, &mut covered);
                covered
                    .iter()
                    .any(|((from, to), _)| *from <= low && high <= *to)
                    .then(Vec::new)
            }
            Pattern::Tuple(patterns) => Self::positional_row(patterns, info),
            Pattern::NominalPath {
                payload: Some(hew_parser::ast::NominalPatternPayload::Tuple(patterns)),
                ..
            } if info.ctor == Ctor::Product => Self::positional_row(patterns, info),
            // A record column's constructor is the record itself: pattern
            // checking already tied the written type, bare or qualified, to
            // the scrutinee's declaration.
            Pattern::NominalPath {
                payload: Some(NominalPatternPayload::Record { fields, .. }),
                ..
            } if info.ctor == Ctor::Product => Self::named_row(fields, info),
            Pattern::ContextVariant(context)
                if variant_name == Some(context.name.name.as_str()) =>
            {
                Self::payload_row(context.payload.as_ref(), info)
            }
            Pattern::NominalPath { path, payload }
                if variant_name == nominal_path_leaf(path)
                    && self.variant_path_owner_matches(path, ty) =>
            {
                Self::payload_row(payload.as_ref(), info)
            }
            _ => None,
        }
    }

    fn payload_row<'pattern>(
        payload: Option<&'pattern NominalPatternPayload>,
        info: &CtorInfo,
    ) -> Option<Row<'pattern>> {
        match payload {
            // A variant named without a payload matches it whatever it carries.
            None => Some(vec![&WILDCARD; info.slots.len()]),
            Some(NominalPatternPayload::Tuple(patterns)) => Self::positional_row(patterns, info),
            Some(NominalPatternPayload::Record { fields, .. }) => Self::named_row(fields, info),
        }
    }

    fn positional_row<'pattern>(
        patterns: &'pattern [Spanned<Pattern>],
        info: &CtorInfo,
    ) -> Option<Row<'pattern>> {
        (patterns.len() == info.slots.len())
            .then(|| patterns.iter().map(|(pattern, _)| pattern).collect())
    }

    /// Map a record-shaped pattern onto its constructor's declared field
    /// order. An omitted field, a `..` rest and a shorthand binder all leave
    /// their slot open.
    fn named_row<'pattern>(
        fields: &'pattern [PatternField],
        info: &CtorInfo,
    ) -> Option<Row<'pattern>> {
        let declared = info.fields.as_ref()?;
        Some(
            declared
                .iter()
                .map(|name| {
                    fields
                        .iter()
                        .find(|field| field.name.name.as_str() == *name)
                        .and_then(|field| field.pattern.as_ref())
                        .map_or(&WILDCARD, |(pattern, _)| pattern)
                })
                .collect(),
        )
    }
}
