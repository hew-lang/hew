//! Numeric literals: their open types, the types their uses select, and the
//! check that each value fits the type it ends with.
//!
//! A literal written without a contextual type has an open type
//! ([`Ty::IntLiteral`] or [`Ty::FloatLiteral`]) whose inference identity every
//! value built from it shares. Unification gives that identity the type its
//! value requires. A read of an immutable literal binding can widen, so its
//! contextual type constrains the binding by a lossless conversion. An identity no use
//! constrains defaults to `i64` or `f64`.

use super::types::ConstValue;
use super::util::{
    extract_float_literal_value, extract_integer_literal_value, float_fits_type, integer_fits_type,
    integer_type_range, is_integer_literal,
};
use super::{
    Checker, Expr, HashMap, Ident, MethodCallRewrite, ResolvedTy, Span, SpanKey, Symbol,
    TryConversionKind, TryWidthCastLowering, Ty, TypeError, TypeErrorKind, TypeVar, UnaryOp,
    WidthCastLowering,
};
use crate::ty::Substitution;

/// Widening constraints are attached to individual reads of immutable literal
/// bindings. All other values (including aggregates) retain invariant types.
#[derive(Clone, Debug, Default)]
pub(super) struct LiteralInference {
    pub(super) bindings: std::collections::HashSet<crate::env::TypeBindingId>,
    reads: std::collections::BTreeMap<SpanKey, LiteralRead>,
    peers: Vec<(Ty, Ty)>,
    lookups: HashMap<LookupSite, Vec<(Ty, Ty)>>,
    pub(super) lookup_widths: LookupWidths,
}

#[derive(Clone, Debug)]
struct LiteralRead {
    binding: Ty,
    operand: Ty,
    peer: Option<Ty>,
    source_module: Option<String>,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub(super) enum WidthUse {
    Method(Symbol),
    Dyn,
    Failure,
    ExternSymbol,
    NumericPeer,
    OpenArithmetic,
}

type LookupSite = (SpanKey, WidthUse);
pub(super) type LookupWidths = HashMap<LookupSite, Vec<Option<Ty>>>;

/// Integer range containment on every supported target. In particular, a u32
/// read can widen to i64; an i32 read cannot widen to u32.
fn widens_to(from: &Ty, to: &Ty) -> bool {
    from == to
        || [32, 64].into_iter().all(|width| {
            integer_type_range(from, width)
                .zip(integer_type_range(to, width))
                .is_some_and(|((lo, hi), (target_lo, target_hi))| {
                    lo >= target_lo && hi <= target_hi
                })
        })
}

fn narrowest(demands: &[Ty]) -> Option<Ty> {
    let candidate = demands
        .iter()
        .reduce(|a, b| if widens_to(b, a) { b } else { a })?;
    demands
        .iter()
        .all(|ty| widens_to(candidate, ty))
        .then(|| candidate.clone())
}

fn widest(operands: &[Ty]) -> Option<Ty> {
    let candidate = operands
        .iter()
        .reduce(|a, b| if widens_to(a, b) { b } else { a })?;
    operands
        .iter()
        .all(|ty| widens_to(ty, candidate))
        .then(|| candidate.clone())
}

struct OperandGroup {
    ty: Ty,
    site: SpanKey,
    owners: Vec<TypeVar>,
}

/// A common operand with no explicit width connects the literal bindings
/// feeding it. Walk each component of otherwise unconstrained bindings once.
/// Its neighbouring constrained operands supply the required widths; an
/// isolated component takes its literal default.
fn infer_connected_widths(
    owners: &[(TypeVar, Ty)],
    neighbours: &HashMap<TypeVar, Vec<TypeVar>>,
    groups: &HashMap<TypeVar, OperandGroup>,
    widths: &mut HashMap<TypeVar, Ty>,
) {
    let mut visited = std::collections::HashSet::new();
    let mut visited_groups = std::collections::HashSet::new();
    for (owner, ty) in owners {
        if widths.contains_key(owner) || !visited.insert(*owner) {
            continue;
        }
        let mut component = vec![*owner];
        let mut cursor = 0;
        let mut required = Vec::new();
        let mut needs_float = ty.is_float_literal();
        while cursor < component.len() {
            let current = component[cursor];
            cursor += 1;
            for group in neighbours.get(&current).into_iter().flatten() {
                if !visited_groups.insert(*group) {
                    continue;
                }
                let group = &groups[group];
                needs_float |= group.ty.is_float_literal();
                let mut boundary = Vec::new();
                for neighbour in &group.owners {
                    if let Some(width) = widths.get(neighbour) {
                        boundary.push(width.clone());
                    } else if visited.insert(*neighbour) {
                        component.push(*neighbour);
                    }
                }
                if let Some(width) = widest(&boundary) {
                    required.push(width);
                }
            }
        }
        let width = narrowest(&required)
            .or_else(|| required.first().cloned())
            .unwrap_or(if needs_float { Ty::F64 } else { Ty::I64 });
        for member in component {
            widths.insert(member, width.clone());
        }
    }
}

/// A method rewrite whose types held an open literal when it was recorded.
#[derive(Debug, Clone)]
pub(super) struct OpenRewrite {
    key: SpanKey,
    types: Vec<Ty>,
}

/// A literal whose type was open when it was checked.
#[derive(Debug, Clone)]
pub(super) struct OpenLiteral {
    file: Option<crate::ModuleId>,
    span: Span,
    value: ConstValue,
    source_module: Option<String>,
}

fn literal_value(expr: &Expr) -> Option<ConstValue> {
    extract_integer_literal_value(expr)
        .map(ConstValue::Integer)
        .or_else(|| extract_float_literal_value(expr).map(ConstValue::Float))
}

impl Checker {
    /// A numeric binder has no lossless ordering with any concrete width. All
    /// unconstrained reads can therefore share it immediately, so an inferred
    /// result mentioning the binder is instantiated in the callee's scope.
    pub(super) fn constrain_num_literal(
        &mut self,
        expected: &Ty,
        actual: &Ty,
        span: &Span,
    ) -> bool {
        if !matches!(actual, Ty::IntLiteral { widens: true, .. })
            || !self.is_numeric_parameter(expected)
        {
            return false;
        }
        let key = SpanKey::in_module(span, self.current_module_idx);
        let Some(read) = self.literal_inference.reads.get(&key) else {
            return self.select_literal_width(actual, expected);
        };
        let owner = read.binding.clone();
        let mut linked = vec![owner.clone()];
        linked.extend(
            self.literal_inference
                .reads
                .values()
                .filter(|other| other.binding == owner)
                .map(|other| other.operand.clone()),
        );
        for ty in linked {
            let resolved = self.subst.resolve(&ty);
            if matches!(resolved, Ty::IntLiteral { widens: true, .. }) {
                self.select_literal_width(&resolved, expected);
            }
        }
        true
    }

    /// A numeric parameter here was admitted in the generic declaration's
    /// scope. Integer-spelled literals must fit every one of its instances.
    fn select_literal_width(&mut self, literal: &Ty, width: &Ty) -> bool {
        if let Ty::IntLiteral { var, widens: true } = literal {
            if self.bound_parameter(width).is_some() {
                return self.subst.insert(*var, width).is_ok();
            }
        }
        crate::unify::unify(&mut self.subst, literal, width).is_ok()
    }

    pub(super) fn literal_binding_read(
        &mut self,
        binding: crate::env::TypeBindingId,
        ty: &Ty,
        span: &Span,
    ) -> Ty {
        if !ty.is_numeric_literal() || !self.literal_inference.bindings.contains(&binding) {
            return ty.clone();
        }
        let resolved = self.subst.resolve(ty);
        if self.bound_parameter(&resolved).is_some() {
            return resolved;
        }
        let key = SpanKey::in_module(span, self.current_module_idx);
        let source_module = self.current_diagnostic_source_module();
        self.literal_inference
            .reads
            .entry(key)
            .or_insert_with(|| LiteralRead {
                binding: ty.clone(),
                operand: if ty.is_float_literal() {
                    Ty::float_literal()
                } else {
                    Ty::int_literal()
                },
                peer: None,
                source_module,
            })
            .operand
            .clone()
    }

    /// Give each read its operand width and publish any widening from the
    /// binding's width. Invariant contexts such as generic calls and fields
    /// constrain the same operand through ordinary unification.
    pub(super) fn settle_literal_constraints(&mut self) {
        self.settle_numeric_peers();
        let reads = std::mem::take(&mut self.literal_inference.reads);
        let mut demands: HashMap<TypeVar, (Vec<Ty>, Vec<Ty>)> = HashMap::new();
        let mut groups: HashMap<TypeVar, OperandGroup> = HashMap::new();
        let mut neighbours: HashMap<TypeVar, Vec<TypeVar>> = HashMap::new();
        let mut owners = Vec::new();
        for (key, read) in &reads {
            let owner = read.binding.literal_var().expect("literal binding");
            let (required, preferences) = demands.entry(owner).or_insert_with(|| {
                owners.push((owner, read.binding.clone()));
                (Vec::new(), Vec::new())
            });
            if let Some(peer) = &read.peer {
                preferences.push(peer.clone());
            }
            let operand = self.subst.resolve(&read.operand);
            if let Some(id) = operand.literal_var() {
                let group = groups.entry(id).or_insert_with(|| OperandGroup {
                    ty: operand,
                    site: key.clone(),
                    owners: Vec::new(),
                });
                group.owners.push(owner);
                neighbours.entry(owner).or_default().push(id);
            } else if operand.is_numeric() || self.bound_parameter(&operand).is_some() {
                required.push(operand);
            }
        }

        let mut widths: HashMap<_, _> = demands
            .iter()
            .filter_map(|(id, (required, preferences))| {
                let types = if required.is_empty() {
                    preferences
                } else {
                    required
                };
                // An incompatible read gets a diagnostic at its own span.
                narrowest(types)
                    .or_else(|| types.first().cloned())
                    .map(|ty| (*id, ty))
            })
            .collect();
        infer_connected_widths(&owners, &neighbours, &groups, &mut widths);
        for (owner, ty) in &owners {
            let width = widths.get_mut(owner).expect("every owner has a width");
            let actual = self.subst.resolve(ty);
            if !actual.is_numeric_literal() {
                *width = actual;
            } else if !self.select_literal_width(&actual, width) {
                // A float literal or integer-only operator excludes this
                // class. Check its incompatible reads at their source spans.
                *width = actual.materialize_literal_defaults();
                self.select_literal_width(&actual, width);
            }
        }
        let mut groups: Vec<_> = groups.into_values().collect();
        groups.sort_by(|left, right| left.site.cmp(&right.site));
        for group in groups {
            let operands: Vec<_> = group.owners.iter().map(|id| widths[id].clone()).collect();
            let common = widest(&operands);
            if common
                .as_ref()
                .is_some_and(|ty| self.select_literal_width(&group.ty, ty))
            {
                continue;
            }
            let read = &reads[&group.site];
            let conflict = operands
                .iter()
                .map(|ty| ty.user_facing().to_string())
                .collect::<std::collections::BTreeSet<_>>()
                .into_iter()
                .collect::<Vec<_>>()
                .join(", ");
            let mut error = TypeError::new(TypeErrorKind::BinaryOperandTypes,
                group.site.start..group.site.end,
                format!("the operand widths ({conflict}) have no common required type for this expression; use an explicit cast"));
            error.source_module.clone_from(&read.source_module);
            self.errors.push(error);
        }
        for (key, read) in reads {
            let source = self
                .subst
                .resolve(&read.binding)
                .materialize_literal_defaults();
            let target = self.subst.resolve(&read.operand);
            if target.is_numeric_literal() || source == target {
                continue;
            }
            if widens_to(&source, &target) {
                self.numeric_operand_coercions.insert(key, target);
            } else {
                let mut error =
                    super::coerce::numeric_mismatch(&source, &target, &(key.start..key.end));
                error.source_module = read.source_module;
                self.errors.push(error);
            }
        }
    }

    /// Arithmetic on concrete integers already promotes the narrower operand.
    /// An open operand can take its peer's type if no exact use fixes it.
    /// Reading the peer must not commit an exact local or a shared call result.
    pub(super) fn numeric_peer_operand(&mut self, operand: &Ty, peer: &Ty, span: &Span) -> Ty {
        let key = SpanKey::in_module(span, self.current_module_idx);
        if let Some(read) = self.literal_inference.reads.get_mut(&key) {
            read.peer = Some(peer.clone());
        } else {
            self.literal_inference
                .peers
                .push((operand.clone(), peer.clone()));
        }
        self.lookup_type_with_fallback(operand, span, WidthUse::NumericPeer, Some(peer))
    }

    /// An open expression made with a binding computes at the binding's
    /// settled width. If the surrounding expression would have widened the
    /// operation itself, elaborate it at that width before widening its result.
    pub(super) fn open_arithmetic_operand(&mut self, operand: &Ty, span: &Span) -> Ty {
        let key = SpanKey::in_module(span, self.current_module_idx);
        let Some(read) = self.literal_inference.reads.get(&key) else {
            return operand.clone();
        };
        let site = (key, WidthUse::OpenArithmetic);
        let selected = self
            .literal_inference
            .lookup_widths
            .get(&site)
            .and_then(|slots| slots.first())
            .and_then(Option::as_ref)
            .unwrap_or(operand)
            .clone();
        self.literal_inference
            .lookups
            .insert(site, vec![(read.binding.clone(), selected.clone())]);
        selected
    }

    pub(super) fn common_integer_operands(
        &self,
        left: (&Ty, &Span),
        right: (&Ty, &Span),
    ) -> Option<Ty> {
        super::coerce::common_integer_type(left.0, right.0, self.pointer_width()).or_else(|| {
            [(left, right), (right, left)]
                .into_iter()
                .find_map(|((ty, span), (peer, _))| {
                    let key = SpanKey::in_module(span, self.current_module_idx);
                    (self.literal_inference.reads.contains_key(&key) && widens_to(ty, peer))
                        .then(|| peer.clone())
                })
        })
    }

    fn settle_numeric_peers(&mut self) {
        let mut groups: HashMap<TypeVar, (Ty, Vec<Ty>)> = HashMap::new();
        for (operand, peer) in std::mem::take(&mut self.literal_inference.peers) {
            let operand = self.subst.resolve(&operand);
            if let Some(var) = operand.literal_var() {
                groups
                    .entry(var)
                    .or_insert_with(|| (operand, Vec::new()))
                    .1
                    .push(peer);
            }
        }
        for (operand, peers) in groups.into_values() {
            if let Some(width) = narrowest(&peers) {
                // An integer-only operation or a float literal can exclude
                // the peer's class. Its own type then governs the operator.
                let _ = crate::unify::unify(&mut self.subst, &operand, &width);
            }
        }
    }

    /// Only width-dependent choices need elaboration after constraints settle.
    /// The provisional lookup never constrains its input. Record precisely the
    /// slots it observed so a changed width can reselect the implementation.
    pub(super) fn literal_lookup_type(&mut self, ty: &Ty, span: &Span, operation: WidthUse) -> Ty {
        self.lookup_type_with_fallback(ty, span, operation, None)
    }

    fn lookup_type_with_fallback(
        &mut self,
        ty: &Ty,
        span: &Span,
        operation: WidthUse,
        fallback: Option<&Ty>,
    ) -> Ty {
        fn collect(ty: &Ty, slots: &mut Vec<Ty>) {
            if ty.is_numeric_literal() || matches!(ty, Ty::Var(_)) {
                if !slots.contains(ty) {
                    slots.push(ty.clone());
                }
            } else {
                ty.for_each_child(&mut |child| collect(child, slots));
            }
        }
        let resolved = self.subst.resolve(ty);
        let mut slots = Vec::new();
        collect(&resolved, &mut slots);
        if slots.is_empty() {
            return resolved;
        }
        let site = (SpanKey::in_module(span, self.current_module_idx), operation);
        let hints = self.literal_inference.lookup_widths.get(&site);
        let mut selected = Substitution::new();
        let mut observed = Vec::with_capacity(slots.len());
        for (index, slot) in slots.iter().enumerate() {
            let width = hints
                .and_then(|hints| hints.get(index))
                .and_then(Option::as_ref)
                .or(fallback)
                .cloned()
                .unwrap_or_else(|| slot.materialize_literal_defaults());
            observed.push((slot.clone(), width.clone()));
            if width != *slot {
                let var = match slot {
                    Ty::Var(v) => *v,
                    other => other.literal_var().expect("literal slot"),
                };
                selected.insert(var, &width).expect("numeric width");
            }
        }
        self.literal_inference.lookups.insert(site, observed);
        selected.resolve(&resolved)
    }

    /// Widths for another elaboration if a dispatch decision has changed.
    pub(super) fn revised_lookup_widths(&self) -> Option<LookupWidths> {
        let mut revised = self.literal_inference.lookup_widths.clone();
        let mut changed = false;
        for (site, slots) in &self.literal_inference.lookups {
            let mut settled = Vec::new();
            let mut changed_site = false;
            for (slot, chosen) in slots {
                let ty = self.subst.resolve(slot).materialize_literal_defaults();
                let chosen = self.subst.resolve(chosen).materialize_literal_defaults();
                let numeric = ty.is_numeric() || self.bound_parameter(&ty).is_some();
                changed_site |= numeric && chosen != ty;
                settled.push(numeric.then_some(ty));
            }
            if changed_site {
                revised.insert(site.clone(), settled);
                changed = true;
            }
        }
        changed.then_some(revised)
    }

    /// Remember a literal expression whose type is still open, so its value is
    /// checked against the type its uses settle on.
    pub(super) fn note_open_literal(&mut self, expr: &Expr, span: &Span) {
        let Some(value) = literal_value(expr) else {
            return;
        };
        self.open_literals.insert(
            SpanKey::in_module(span, self.current_module_idx),
            OpenLiteral {
                file: self.current_declaration_module(),
                span: span.clone(),
                value,
                source_module: self.current_diagnostic_source_module(),
            },
        );
    }

    /// Type a literal expression no context constrains.
    pub(super) fn synthesize_numeric_literal(&mut self, expr: &Expr, span: &Span) -> Ty {
        let ty = if is_integer_literal(expr) {
            Ty::int_literal()
        } else {
            Ty::float_literal()
        };
        self.note_open_literal(expr, span);
        self.record_literal_type(expr, span, &ty);
        ty
    }

    /// Record a literal's type, and its operand's for a negated literal.
    pub(super) fn record_literal_type(&mut self, expr: &Expr, span: &Span, ty: &Ty) {
        self.record_type(span, ty);
        if let Expr::Unary {
            op: UnaryOp::Negate,
            operand,
        } = expr
        {
            self.record_type(&operand.1, ty);
        }
    }

    /// Report every literal whose value does not fit the type its uses settled
    /// on.
    pub(super) fn report_literal_misfits(&mut self, expr_types: &HashMap<SpanKey, Ty>) {
        let mut literals: Vec<_> = std::mem::take(&mut self.open_literals)
            .into_iter()
            .collect();
        literals.sort_by_key(|(key, _)| (key.module_idx, key.start, key.end));
        for (key, literal) in literals {
            let Some(ty) = expr_types.get(&key).map(Ty::materialize_literal_defaults) else {
                continue;
            };
            let foreign_parameter = self.bound_parameter(&ty).filter(|parameter| {
                let source = self
                    .associated_schema_parameters
                    .parameter_source(*parameter);
                literal.file.is_none_or(|file| {
                    !self
                        .scopes
                        .parameter_visible_at(source.id, file, &literal.span)
                })
            });
            let misfit = foreign_parameter.map_or_else(
                || self.numeric_misfit(&literal.value, None, &ty),
                |parameter| Some(format!(
                    "this literal cannot take the caller's type parameter `{}`; declare its function's result type",
                    parameter.spelling
                )),
            );
            if let Some(message) = misfit {
                let mut error =
                    TypeError::new(TypeErrorKind::InvalidOperation, literal.span, message);
                error.source_module = literal.source_module;
                self.errors.push(error);
            }
        }
    }

    /// Why a numeric value cannot have type `ty`, if it cannot.
    fn numeric_misfit(
        &self,
        value: &ConstValue,
        constant: Option<Ident>,
        ty: &Ty,
    ) -> Option<String> {
        let ptr_width = self.pointer_width();
        let name = ty.user_facing();
        match *value {
            ConstValue::Integer(value) if self.bound_parameter(ty).is_some() && !(0..=127).contains(&value) =>
                Some(format!("integer literal `{value}` for a `Num` parameter must be in 0..=127 to fit every signed, unsigned and floating-point instance")),
            ConstValue::Integer(value) if ty.is_integer() => {
                if integer_fits_type(value, ty, ptr_width) {
                    return None;
                }
                if value < 0 && ty.is_unsigned() {
                    let subject = constant.map_or_else(
                        || format!("negative literal `{value}`"),
                        |constant| format!("constant `{constant}` (value {value})"),
                    );
                    return Some(format!(
                        "{subject} cannot be assigned to unsigned type `{name}`"
                    ));
                }
                let subject = constant.map_or_else(
                    || format!("integer literal `{value}`"),
                    |constant| format!("constant `{constant}` (value {value})"),
                );
                let (lo, hi) = integer_type_range(ty, ptr_width).unwrap_or((0, 0));
                Some(format!(
                    "{subject} does not fit in `{name}` (range {lo}..={hi})"
                ))
            }
            ConstValue::Float(value) if ty.is_float() && !float_fits_type(value, ty) => {
                let subject = constant.map_or_else(
                    || format!("float literal `{value}`"),
                    |constant| format!("constant `{constant}` (value {value})"),
                );
                Some(format!("{subject} does not fit in `{name}`"))
            }
            _ => None,
        }
    }

    /// Check a literal against a concrete contextual type.
    pub(super) fn require_literal_fit(&mut self, expr: &Expr, ty: &Ty, span: &Span) -> bool {
        let Some(value) = literal_value(expr) else {
            return true;
        };
        let misfit = self.numeric_misfit(&value, None, ty);
        self.require_fit(misfit, span)
    }

    fn require_fit(&mut self, misfit: Option<String>, span: &Span) -> bool {
        let Some(message) = misfit else {
            return true;
        };
        self.report_error(TypeErrorKind::InvalidOperation, span, message);
        false
    }

    /// The name and value of the constant `expr` names when it was declared
    /// with its literal's default width, which converts to a contextual type
    /// the value fits.
    pub(super) fn numeric_constant(
        &mut self,
        expr: &Expr,
        span: &Span,
    ) -> Option<(Ident, ConstValue)> {
        let (name, id) = match expr {
            Expr::Ident(name) => (*name, self.constant_declaration(*name)?),
            Expr::FieldAccess { object, field } => {
                let mut path = super::nominal_identity::value_path(&object.0, &object.1)?;
                path.push((field.0, span.clone()));
                let site = super::scope::ScopeSite {
                    publish: false,
                    ..self.scope_site()?
                };
                let resolved =
                    self.scopes
                        .resolve(&self.env, site, super::scope::Namespace::Value, &path);
                let Ok(super::scope::Resolution::Def(id)) = resolved else {
                    return None;
                };
                (field.0, id)
            }
            _ => return None,
        };
        let value = self.source_constants.get(&id)?.value.clone()?;
        Some((name, value))
    }

    /// Check a default-width numeric constant against a concrete numeric type.
    /// The declaration keeps its own type; HIR converts the value at this use.
    pub(super) fn check_numeric_constant(
        &mut self,
        (name, value): (Ident, ConstValue),
        expr: &Expr,
        span: &Span,
        expected: &Ty,
    ) -> Ty {
        let misfit = self.numeric_misfit(&value, Some(name), expected);
        if !self.require_fit(misfit, span) {
            return Ty::Error;
        }
        let actual = self.synthesize(expr, span);
        let actual = self.subst.resolve(&actual);
        if matches!(actual, Ty::Error)
            || (matches!(value, ConstValue::Float(_)) && !expected.is_float())
        {
            self.expect_type(expected, &actual, span);
            return actual;
        }
        if actual != *expected {
            self.numeric_operand_coercions.insert(
                SpanKey::in_module(span, self.current_module_idx),
                expected.clone(),
            );
        }
        self.record_type(span, expected);
        expected.clone()
    }

    /// Whether an operand of type `ty` fixes the type of a literal beside it.
    /// Two open literals meet through their common type instead.
    pub(super) fn fixes_literal_operand(&self, ty: &Ty) -> bool {
        (ty.is_numeric() && !ty.is_numeric_literal()) || self.is_numeric_parameter(ty)
    }

    /// Settle both operands of one operator on their common numeric type: an
    /// open literal takes it, and a concrete operand of another type publishes
    /// the conversion HIR inserts.
    pub(super) fn settle_numeric_operands(
        &mut self,
        common_ty: &Ty,
        left: (&Span, &Ty),
        right: (&Span, &Ty),
    ) {
        for (span, operand_ty) in [left, right] {
            let resolved = self.subst.resolve(operand_ty);
            if resolved.is_numeric() && !resolved.is_numeric_literal() && resolved != *common_ty {
                self.numeric_operand_coercions.insert(
                    SpanKey::in_module(span, self.current_module_idx),
                    common_ty.clone(),
                );
            } else {
                self.expect_type(common_ty, operand_ty, span);
            }
        }
    }

    /// The substitution to restore if relating two types fails. A literal makes
    /// one binding or none, and a live snapshot would copy the whole
    /// substitution for it.
    pub(super) fn relation_snapshot(&self, expected: &Ty, actual: &Ty) -> Option<Substitution> {
        (!expected.is_numeric_literal() && !actual.is_numeric_literal())
            .then(|| self.subst.snapshot())
    }

    /// Whether two types are one type, making the open literals in them meet.
    pub(super) fn same_type_joining_literals(&mut self, left: &Ty, right: &Ty) -> bool {
        let left = self.subst.resolve(left);
        let right = self.subst.resolve(right);
        left == right
            || ((left.contains_open_literal() || right.contains_open_literal())
                && Self::try_unify_invariant(&mut self.subst, &left, &right))
    }

    /// Restrict bitwise and wrapping operations to integer widths.
    pub(super) fn integer_result(&mut self, common_ty: &Ty) -> Ty {
        let Ty::IntLiteral { var, widens: true } = self.subst.resolve(common_ty) else {
            return self.subst.resolve(common_ty);
        };
        let result = Ty::IntLiteral {
            var: TypeVar::fresh(),
            widens: false,
        };
        self.subst
            .insert(var, &result)
            .expect("a fresh literal identity is acyclic");
        result
    }

    /// Record a method rewrite that carries the types it operates on. Open
    /// literals among them are read again once every use is known.
    pub(super) fn record_typed_rewrite(
        &mut self,
        span: &Span,
        types: &[Ty],
        rewrite: impl FnOnce(Vec<ResolvedTy>) -> MethodCallRewrite,
    ) -> bool {
        let types: Vec<Ty> = types.iter().map(|ty| self.subst.resolve(ty)).collect();
        let Ok(resolved) = types
            .iter()
            .map(|ty| ResolvedTy::from_ty(&ty.materialize_literal_defaults()))
            .collect::<Result<Vec<_>, _>>()
        else {
            return false;
        };
        self.record_method_call_rewrite(span, rewrite(resolved));
        if types.iter().any(Ty::contains_open_literal) {
            self.open_rewrites.push(OpenRewrite {
                key: SpanKey::in_module(span, self.current_module_idx),
                types,
            });
        }
        true
    }

    /// Give each recorded rewrite the types its literals settled on.
    pub(super) fn settle_open_rewrites(&mut self) {
        for OpenRewrite { key, types } in std::mem::take(&mut self.open_rewrites) {
            let mut settled = types.iter().map(|ty| {
                ResolvedTy::from_ty(&self.finalize_type_for_handoff(ty))
                    .expect("a rewrite type was resolved when it was recorded")
            });
            let slots: Vec<ResolvedTy> = settled.by_ref().collect();
            let mut slots = slots.into_iter();
            let mut next = || {
                slots
                    .next()
                    .expect("a rewrite settles every type it carries")
            };
            match self.method_call_rewrites.get_mut(&key) {
                Some(
                    MethodCallRewrite::RcIntrinsic { payload_ty: ty, .. }
                    | MethodCallRewrite::GeneratorNext { yield_ty: ty }
                    | MethodCallRewrite::RecordFnFieldCall { field_ty: ty },
                ) => *ty = next(),
                Some(MethodCallRewrite::BuiltinVecHigherOrder {
                    elem_ty, out_ty, ..
                }) => {
                    *elem_ty = next();
                    *out_ty = next();
                }
                _ => {}
            }
        }
    }

    /// The integer conversions, from the widths their receivers settled on.
    pub(super) fn width_cast_lowerings(&mut self) -> HashMap<SpanKey, WidthCastLowering> {
        let ptr_width = self.pointer_width();
        std::mem::take(&mut self.width_casts)
            .into_iter()
            .map(|(key, (from_ty, to_ty, kind))| {
                let from_ty = self.finalize_type_for_handoff(&from_ty);
                let lowering = WidthCastLowering {
                    kind,
                    from_range: integer_type_range(&from_ty, ptr_width),
                    to_range: integer_type_range(&to_ty, ptr_width),
                    from_ty,
                    to_ty,
                };
                (key, lowering)
            })
            .collect()
    }

    /// The exact conversions, from the types their receivers settled on.
    pub(super) fn try_width_cast_lowerings(&mut self) -> HashMap<SpanKey, TryWidthCastLowering> {
        let ptr_width = self.pointer_width();
        std::mem::take(&mut self.try_width_casts)
            .into_iter()
            .map(|(key, (from_ty, to_ty))| {
                let from_ty = self.finalize_type_for_handoff(&from_ty);
                let lowering = TryWidthCastLowering {
                    kind: match (from_ty.is_integer(), to_ty.is_integer()) {
                        (true, true) => TryConversionKind::IntToInt,
                        (false, true) => TryConversionKind::FloatToInt,
                        (true, false) => TryConversionKind::IntToFloat,
                        (false, false) => TryConversionKind::FloatToFloat,
                    },
                    from_range: integer_type_range(&from_ty, ptr_width),
                    to_range: integer_type_range(&to_ty, ptr_width),
                    from_ty,
                    to_ty,
                };
                (key, lowering)
            })
            .collect()
    }

    /// Instance-specific methods read their selected widths. A parametric method
    /// retains its open element types so its arguments can constrain them.
    pub(super) fn method_receiver_type(&mut self, receiver: &Ty, method: &str, span: &Span) -> Ty {
        let resolved = self.subst.resolve(receiver);
        if resolved.is_numeric_literal()
            || matches!(resolved, Ty::Var(_))
            || (resolved.contains_open_literal()
                && self.dispatch_receiver(&resolved).is_some_and(|(head, _)| {
                    self.dispatch
                        .selects_by_instance(head, Symbol::intern(method))
                }))
        {
            self.literal_lookup_type(&resolved, span, WidthUse::Method(Symbol::intern(method)))
        } else {
            resolved
        }
    }
}
