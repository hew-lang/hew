//! Numeric literals: their open types, the types their uses select, and the
//! check that each value fits the type it ends with.
//!
//! A literal written without a contextual type has an open type
//! ([`Ty::IntLiteral`] or [`Ty::FloatLiteral`]) whose inference identity every
//! value built from it shares. Unification gives that identity the type the
//! first constraining use selects, so a binding, an aggregate or a call result
//! takes one width at its declaration and at every use. An identity no use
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

/// A method rewrite whose types held an open literal when it was recorded.
#[derive(Debug, Clone)]
pub(super) struct OpenRewrite {
    key: SpanKey,
    types: Vec<Ty>,
}

/// A literal whose type was open when it was checked.
#[derive(Debug, Clone)]
pub(super) struct OpenLiteral {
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
    /// Remember a literal expression whose type is still open, so its value is
    /// checked against the type its uses settle on.
    pub(super) fn note_open_literal(&mut self, expr: &Expr, span: &Span) {
        let Some(value) = literal_value(expr) else {
            return;
        };
        self.open_literals.insert(
            SpanKey::in_module(span, self.current_module_idx),
            OpenLiteral {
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
            if let Some(message) = self.numeric_misfit(&literal.value, None, &ty) {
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
                let spelled = float_spelling(value);
                let subject = constant.map_or_else(
                    || format!("float literal `{spelled}`"),
                    |constant| format!("constant `{constant}` (value {spelled})"),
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

    /// Check `expr` as an operand whose other side is fixed at `target`: the
    /// right side of a compound assignment, or an index. A concrete numeric
    /// value that meets `target` at `target` (a narrower integer of the same
    /// signedness, or an `f32` beside an `f64`) widens to it exactly; any
    /// other value must already have the type.
    pub(super) fn check_widening_operand(&mut self, expr: &Expr, span: &Span, target: &Ty) -> Ty {
        if self.is_coercible_numeric(expr, span) {
            return self.check_against(expr, span, target);
        }
        let actual = self.synthesize(expr, span);
        let resolved = self.subst.resolve(&actual);
        if resolved.is_numeric()
            && !resolved.is_numeric_literal()
            && resolved != *target
            && super::coerce::common_numeric_type(&resolved, target, self.pointer_width()).as_ref()
                == Some(target)
        {
            self.numeric_operand_coercions.insert(
                SpanKey::in_module(span, self.current_module_idx),
                target.clone(),
            );
            return target.clone();
        }
        self.expect_type(target, &actual, span);
        actual
    }

    /// Whether `expr`, when it names a default-width numeric constant, holds a
    /// value that fits `ty`. Beside an operand of a type its value does not
    /// fit, a constant keeps its declared type and meets that operand by the
    /// ordinary operand rule. Anything else is not a constant and passes.
    pub(super) fn constant_fits(&mut self, expr: &Expr, span: &Span, ty: &Ty) -> bool {
        self.numeric_constant(expr, span)
            .is_none_or(|(name, value)| self.numeric_misfit(&value, Some(name), ty).is_none())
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

    /// Settle the integer that scales a `duration` (`d * n`, `n * d`,
    /// `d / n`) at `i64`, the duration's count type: a literal takes it and a
    /// narrower signed integer widens to it as an operand does. Any other
    /// integer is refused, and `false` returned.
    pub(super) fn settle_duration_count(
        &mut self,
        op: hew_parser::ast::BinaryOp,
        span: &Span,
        count: &Ty,
    ) -> bool {
        let resolved = self.subst.resolve(count);
        if !resolved.is_integer() || resolved == Ty::I64 {
            return true;
        }
        if resolved.is_integer_literal() {
            self.expect_type(&Ty::I64, count, span);
            return true;
        }
        if super::coerce::common_integer_type(&resolved, &Ty::I64, self.pointer_width())
            == Some(Ty::I64)
        {
            self.numeric_operand_coercions
                .insert(SpanKey::in_module(span, self.current_module_idx), Ty::I64);
            return true;
        }
        self.report_error(
            TypeErrorKind::BinaryOperandTypes,
            span,
            format!(
                "cannot apply `{op}` to `duration` and `{}`; a duration is scaled by an \
                 `i64`, so convert with `as i64`",
                resolved.user_facing()
            ),
        );
        false
    }

    /// Convert the integer result of literal arithmetic where a float is
    /// expected, as its literals would have widened there.
    pub(super) fn convert_integer_result(
        &mut self,
        expected: &Ty,
        actual: &Ty,
        span: &Span,
    ) -> bool {
        let converts =
            matches!(actual, Ty::IntLiteral { widens: false, .. }) && expected.is_float();
        if converts {
            self.numeric_operand_coercions.insert(
                SpanKey::in_module(span, self.current_module_idx),
                expected.clone(),
            );
        }
        converts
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

    /// The type of integer arithmetic over operands settled on `common_ty`.
    /// Arithmetic on open literals is integer arithmetic whatever its context,
    /// so its result takes an integer width and never becomes a float.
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

    /// The type a primitive receiver's impl is looked up at. An aggregate keeps
    /// its open literals: its impl serves every element type.
    pub(super) fn scalar_dispatch_receiver(receiver: &Ty) -> Ty {
        if receiver.is_numeric_literal() {
            receiver.materialize_literal_defaults()
        } else {
            receiver.clone()
        }
    }

    /// Selecting a method written for one instance of the receiver's type
    /// reads the receiver's arguments, so it fixes the literals among them.
    pub(super) fn commit_receiver_instance(&mut self, receiver: &Ty, method: &str) {
        let resolved = self.subst.resolve(receiver);
        if resolved.contains_open_literal()
            && self.dispatch_receiver(&resolved).is_some_and(|(head, _)| {
                self.dispatch
                    .selects_by_instance(head, Symbol::intern(method))
            })
        {
            self.commit_literal_defaults(&resolved);
        }
    }

    /// Fix every open literal in `ty` at its default. A decision that reads a
    /// concrete width, such as selecting an impl, commits the literal to the
    /// width it read.
    pub(super) fn commit_literal_defaults(&mut self, ty: &Ty) -> Ty {
        let resolved = self.subst.resolve(ty);
        self.commit_resolved_literals(&resolved);
        resolved.materialize_literal_defaults()
    }

    fn commit_resolved_literals(&mut self, ty: &Ty) {
        if let Some(var) = ty.literal_var() {
            self.subst
                .insert(var, &ty.materialize_literal_defaults())
                .expect("a literal default is acyclic");
        } else {
            ty.for_each_child(&mut |child| self.commit_resolved_literals(child));
        }
    }
}

/// The shortest Hew spelling that reads back as `value`: an exponent where
/// the plain form would be long, with the fractional part Hew requires
/// before it (`1.0e-39`, not `1e-39`).
fn float_spelling(value: f64) -> String {
    let shortest = format!("{value:?}");
    match shortest.split_once('e') {
        Some((mantissa, exponent)) if !mantissa.contains('.') => {
            format!("{mantissa}.0e{exponent}")
        }
        _ => shortest,
    }
}
