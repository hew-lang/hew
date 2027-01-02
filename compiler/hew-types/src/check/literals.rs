//! Numeric literals: their open types, the types their uses select, and the
//! check that each value fits the type it ends with.
//!
//! A literal written without a contextual type has an open type
//! ([`Ty::IntLiteral`] or [`Ty::FloatLiteral`]) whose inference identity every
//! value built from it shares. Exact uses, operand preferences and integer
//! operations constrain that identity. A read of an immutable literal binding
//! can widen independently of its storage type. Settlement picks the widths
//! before publishing conversions. Unconstrained literals default to `i64` or
//! `f64`.

pub(super) mod methods;
mod solve;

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
use solve::{Graph, Relation};

/// Widening constraints are attached to individual reads of immutable literal
/// bindings. All other values (including aggregates) retain invariant types.
#[derive(Clone, Debug, Default)]
pub(super) struct LiteralInference {
    pub(super) bindings: rustc_hash::FxHashSet<crate::env::TypeBindingId>,
    reads: std::collections::BTreeMap<SpanKey, Vec<LiteralRead>>,
    relations: crate::layered::Rows<Relation>,
    pub(super) methods: methods::DeferredMethods,
    integer_uses: crate::layered::Rows<(Ty, SpanKey)>,
}

impl LiteralInference {
    /// See [`Checker::fork`].
    pub(super) fn freeze(&mut self) {
        self.relations.freeze();
        self.integer_uses.freeze();
    }
}

#[derive(Clone, Debug)]
struct LiteralRead {
    binding: Ty,
    operand: Ty,
    source_module: Option<String>,
}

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

/// A concrete signed integer narrower than `i64`, which an index widens to
/// the runtime's `i64` exactly.
fn is_narrower_signed_int(ty: &Ty) -> bool {
    matches!(ty, Ty::I8 | Ty::I16 | Ty::I32)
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
    let fits = |from: &Ty, to: &Ty| widens_to(from, to) || (*from == Ty::F32 && *to == Ty::F64);
    let candidate = operands
        .iter()
        .reduce(|a, b| if fits(a, b) { b } else { a })?;
    operands
        .iter()
        .all(|ty| fits(ty, candidate))
        .then(|| candidate.clone())
}

#[derive(Clone, Debug)]
pub(super) struct NumericSite {
    pub(super) key: SpanKey,
    pub(super) module: Option<String>,
}

impl NumericSite {
    fn error(&self, checker: &mut Checker, kind: TypeErrorKind, message: String) {
        let mut error = TypeError::new(kind, self.key.start..self.key.end, message);
        error.source_module.clone_from(&self.module);
        checker.errors.push(error);
    }

    fn mismatch(&self, checker: &mut Checker, from: &Ty, to: &Ty) {
        self.mismatch_settled_by(checker, from, to, None);
    }

    /// A mismatch between widths that another use settled. `settled_by`
    /// names that use and the width it settled, so the error shows both sides
    /// of the conflict.
    fn mismatch_settled_by(
        &self,
        checker: &mut Checker,
        from: &Ty,
        to: &Ty,
        settled_by: Option<(&NumericSite, &Ty)>,
    ) {
        let span = self.key.start..self.key.end;
        let mut error = if (from.is_numeric() || checker.bound_parameter(from).is_some())
            && (to.is_numeric() || checker.bound_parameter(to).is_some())
        {
            super::coerce::numeric_mismatch(from, to, &span)
        } else {
            TypeError::mismatch(span, to, from)
        };
        error.source_module.clone_from(&self.module);
        let note = settled_by.map(|(site, width)| {
            (
                site.key.start..site.key.end,
                format!("this use settles the value as `{}`", width.user_facing()),
                site.module.clone(),
            )
        });
        if let Some(existing) = checker.errors.iter_mut().find(|e| {
            e.span == error.span && e.kind == error.kind && e.source_module == error.source_module
        }) {
            if let Some(note) = note.filter(|note| !existing.notes.contains(note)) {
                existing.notes.push(note);
            }
        } else {
            error.notes.extend(note);
            checker.errors.push(error);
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
    ty: Ty,
    value: ConstValue,
    source_module: Option<String>,
}

fn literal_value(expr: &Expr) -> Option<ConstValue> {
    extract_integer_literal_value(expr)
        .map(ConstValue::Integer)
        .or_else(|| extract_float_literal_value(expr).map(ConstValue::Float))
}

impl Checker {
    /// An open integer literal and a numeric type parameter meet at the
    /// parameter in either order. Its declaration identity carries the bound
    /// after the checker leaves the generic scope. The width solver sees this
    /// equality through the same operand as every other exact requirement.
    pub(super) fn meet_num_literal(&mut self, left: &Ty, right: &Ty) -> Option<Ty> {
        let ((literal @ Ty::IntLiteral { widens: true, .. }, parameter)
        | (parameter, literal @ Ty::IntLiteral { widens: true, .. })) = (left, right)
        else {
            return None;
        };
        if self.bound_parameter(parameter).is_some() && self.relate_in_scope(literal, parameter) {
            Some(parameter.clone())
        } else {
            None
        }
    }

    pub(super) fn require_integer_class(&mut self, ty: &Ty, span: &Span) {
        let key = SpanKey::in_module(span, self.current_module_idx);
        self.literal_inference.integer_uses.push((ty.clone(), key));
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
        let visits = self.literal_inference.reads.entry(key).or_default();
        if let Some(read) = visits.iter().find(|read| read.binding == *ty) {
            return read.operand.clone();
        }
        let operand = if ty.is_float_literal() {
            Ty::float_literal()
        } else {
            Ty::int_literal()
        };
        visits.push(LiteralRead {
            binding: ty.clone(),
            operand: operand.clone(),
            source_module,
        });
        operand
    }

    pub(super) fn numeric_site(&self, span: &Span) -> NumericSite {
        NumericSite {
            key: SpanKey::in_module(span, self.current_module_idx),
            module: self.current_diagnostic_source_module(),
        }
    }

    fn literal_read(&self, ty: &Ty, key: &SpanKey) -> Option<&LiteralRead> {
        self.literal_inference
            .reads
            .get(key)?
            .iter()
            .rev()
            .find(|read| read.operand == *ty || self.subst.resolve(&read.operand) == *ty)
    }

    pub(super) fn numeric_operand_source(&self, ty: &Ty, span: &Span) -> Ty {
        let key = SpanKey::in_module(span, self.current_module_idx);
        self.literal_read(ty, &key)
            .map_or_else(|| ty.clone(), |r| r.binding.clone())
    }

    /// Indexing requires an integer. A narrower signed integer widens to the
    /// runtime's `i64` at the bracket; that conversion is published after
    /// inference, not demanded of the index's storage.
    pub(super) fn check_numeric_index(&mut self, expr: &Expr, span: &Span) {
        let ty = self.synthesize(expr, span);
        let resolved = self.subst.resolve(&ty);
        let site = self.numeric_site(span);
        if resolved.is_numeric_literal() {
            let binding = self.literal_read(&ty, &site.key).is_some();
            self.literal_inference.relations.push(Relation::Index {
                operand: ty,
                binding,
                site,
            });
        } else if is_narrower_signed_int(&resolved) {
            self.numeric_operand_coercions.insert(site.key, Ty::I64);
        } else {
            self.expect_type(&Ty::I64, &ty, span);
        }
    }

    pub(super) fn numeric_operation(
        &mut self,
        inputs: &[(&Ty, &Span)],
        integer: bool,
        span: &Span,
    ) -> Ty {
        let mut floating = false;
        let operands = inputs
            .iter()
            .map(|(ty, sp)| {
                let key = SpanKey::in_module(sp, self.current_module_idx);
                let input = self.numeric_operand_source(ty, sp);
                floating |= self.subst.resolve(&input).is_float();
                (input, key.clone(), self.literal_read(ty, &key).is_some())
            })
            .collect();
        let result = if floating && !integer {
            Ty::float_literal()
        } else {
            Ty::int_literal()
        };
        let site = self.numeric_site(span);
        self.literal_inference.relations.push(Relation::Operator {
            operands,
            result: result.clone(),
            integer,
            site,
        });
        result
    }

    /// Project the receiver's open leaves into the registered instance keys.
    /// Every alternative is a real impl. No Cartesian product of candidate
    /// widths is needed for a receiver with multiple type arguments.
    fn dependent_method_position(
        &mut self,
        receiver: &Ty,
        choices: &[(Ty, Ty)],
        span: &Span,
    ) -> Ty {
        fn slots(open: &Ty, candidate: &Ty, out: &mut Vec<(Ty, Ty)>) -> bool {
            if open.is_numeric_literal() || matches!(open, Ty::Var(_)) {
                out.push((open.clone(), candidate.clone()));
                true
            } else if open.map_children(&mut |_| Ty::Unit)
                == candidate.map_children(&mut |_| Ty::Unit)
            {
                let mut pairs = Vec::new();
                candidate.for_each_child(&mut |ty| pairs.push(ty));
                let mut children = pairs.into_iter();
                let mut ok = true;
                open.for_each_child(&mut |child| {
                    ok &= children
                        .next()
                        .is_some_and(|other| slots(child, other, out));
                });
                ok
            } else {
                false
            }
        }
        let mut inputs = Vec::new();
        let mut outputs = Vec::new();
        for (instance, output) in choices {
            let mut matched = Vec::new();
            if slots(receiver, instance, &mut matched) && !matched.is_empty() {
                if inputs.is_empty() {
                    inputs.extend(matched.iter().map(|(slot, _)| slot.clone()));
                }
                outputs.push((
                    matched.into_iter().map(|(_, key)| key).collect(),
                    if output == receiver {
                        instance.clone()
                    } else {
                        output.clone()
                    },
                ));
            }
        }
        let result = if choices.iter().all(|(_, ty)| ty.is_float()) {
            Ty::float_literal()
        } else if choices.iter().all(|(_, ty)| ty.is_numeric()) {
            Ty::int_literal()
        } else {
            Ty::Var(TypeVar::fresh())
        };
        let site = self.numeric_site(span);
        self.literal_inference.relations.push(Relation::Dispatch {
            receivers: inputs,
            result: result.clone(),
            choices: outputs,
            site,
        });
        result
    }

    pub(super) fn require_literal_width(&mut self, operand: Ty, expected: Ty, span: &Span) {
        let site = self.numeric_site(span);
        self.literal_inference.relations.push(Relation::Required {
            operand,
            expected,
            site,
        });
    }

    /// Instantiate only literal slots in a generic declaration's inferred
    /// result. The callee's parameter identity can become known after the
    /// call has already supplied a concrete result context.
    pub(super) fn instantiate_result_literals(
        &mut self,
        declaration: &Ty,
        arguments: &HashMap<crate::ParamHead, Ty>,
        site: &NumericSite,
    ) -> Ty {
        if !declaration.contains_open_literal() || arguments.is_empty() {
            return declaration.clone();
        }
        if declaration.is_numeric_literal() {
            let result = if declaration.is_float_literal() {
                Ty::float_literal()
            } else {
                Ty::int_literal()
            };
            self.literal_inference.relations.push(Relation::Instance {
                declaration: declaration.clone(),
                result: result.clone(),
                arguments: arguments
                    .iter()
                    .map(|(parameter, argument)| (Ty::param(*parameter), argument.clone()))
                    .collect(),
                site: site.clone(),
            });
            return result;
        }
        declaration
            .map_children(&mut |child| self.instantiate_result_literals(child, arguments, site))
    }

    pub(super) fn settle_literal_constraints(&mut self) {
        let mut graph = Graph::default();
        for (ty, _) in std::mem::take(&mut self.literal_inference.integer_uses) {
            graph.integer(self, &ty);
        }
        for (key, visits) in std::mem::take(&mut self.literal_inference.reads) {
            for read in visits {
                graph.add(
                    self,
                    Relation::Read {
                        binding: read.binding,
                        operand: read.operand,
                        site: NumericSite {
                            key: key.clone(),
                            module: read.source_module,
                        },
                    },
                );
            }
        }
        for relation in std::mem::take(&mut self.literal_inference.relations) {
            graph.add(self, relation);
        }
        let cycles = graph.settle(self);
        self.finish_numeric_methods();
        for cycle in cycles {
            cycle.report(self);
        }
    }

    pub(super) fn common_integer_operands(
        &self,
        left: (&Ty, &Span),
        right: (&Ty, &Span),
    ) -> Option<Ty> {
        super::coerce::common_integer_type(left.0, right.0, self.pointer_width()).or_else(|| {
            [(left, right), (right, left)]
                .into_iter()
                .find_map(|((ty, sp), (peer, _))| {
                    let key = SpanKey::in_module(sp, self.current_module_idx);
                    (self.literal_read(ty, &key).is_some() && widens_to(ty, peer))
                        .then(|| peer.clone())
                })
        })
    }

    /// Remember a literal expression whose type is still open, so its value is
    /// checked against the type its uses settle on.
    pub(super) fn note_open_literal(&mut self, expr: &Expr, span: &Span, ty: &Ty) {
        let Some(value) = literal_value(expr) else {
            return;
        };
        self.open_literals.push(OpenLiteral {
            ty: ty.clone(),
            file: self.current_declaration_module(),
            span: span.clone(),
            value,
            source_module: self.current_diagnostic_source_module(),
        });
    }

    /// Type a literal expression no context constrains.
    pub(super) fn synthesize_numeric_literal(&mut self, expr: &Expr, span: &Span) -> Ty {
        let ty = if is_integer_literal(expr) {
            Ty::int_literal()
        } else {
            Ty::float_literal()
        };
        self.note_open_literal(expr, span, &ty);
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
    pub(super) fn report_literal_misfits(&mut self) {
        let mut reported = rustc_hash::FxHashSet::default();
        for literal in self.open_literals.take_rows() {
            let ty = self
                .subst
                .resolve(&literal.ty)
                .materialize_literal_defaults();
            if matches!(literal.value, ConstValue::Float(_)) && ty.is_integer() {
                let mut error = super::coerce::numeric_mismatch(&Ty::F64, &ty, &literal.span);
                if reported.insert((literal.file, literal.span, error.message.clone())) {
                    error.source_module = literal.source_module;
                    self.errors.push(error);
                }
                continue;
            }
            let foreign_parameter = self.bound_parameter(&ty).filter(|parameter| {
                let source = self.registry.associated_types.parameter_source(*parameter);
                literal.file.is_none_or(|file| {
                    !self
                        .scopes
                        .parameter_visible_at(source.id, file, &literal.span)
                })
            });
            let (kind, message) = if let Some(parameter) = foreign_parameter {
                (TypeErrorKind::InferenceFailed, format!(
                    "this literal cannot take the caller's type parameter `{}`; declare its function's result type",
                    parameter.spelling
                ))
            } else if let Some(message) = self.numeric_misfit(&literal.value, None, &ty) {
                (TypeErrorKind::LiteralOutOfRange, message)
            } else {
                continue;
            };
            if reported.insert((literal.file, literal.span.clone(), message.clone())) {
                let mut error = TypeError::new(kind, literal.span, message);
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
                Some(format!("integer literal `{value}` for a `Num` parameter must be in 0..=127 to fit every signed, unsigned and floating-point instance; use a value in that range or choose a concrete type")),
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
                        "{subject} cannot be assigned to unsigned type `{name}`; use a non-negative value or a signed type"
                    ));
                }
                let subject = constant.map_or_else(
                    || format!("integer literal `{value}`"),
                    |constant| format!("constant `{constant}` (value {value})"),
                );
                let (lo, hi) = integer_type_range(ty, ptr_width).unwrap_or((0, 0));
                Some(format!(
                    "{subject} does not fit in `{name}` (range {lo}..={hi}); use a value in that range or a type that can hold it"
                ))
            }
            ConstValue::Float(value) if ty.is_float() && !float_fits_type(value, ty) => {
                let spelled = float_spelling(value);
                let subject = constant.map_or_else(
                    || format!("float literal `{spelled}`"),
                    |constant| format!("constant `{constant}` (value {spelled})"),
                );
                Some(format!("{subject} does not fit in `{name}`; reduce its magnitude or use a type that can hold it"))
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
        self.report_error(TypeErrorKind::LiteralOutOfRange, span, message);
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
        let constant = self.typed_constants.get(&id)?;
        let value = match (&constant.ty, &constant.value) {
            (ResolvedTy::I64, crate::compile_time::ConstantValue::Integer(value)) => {
                ConstValue::Integer(*value)
            }
            (ResolvedTy::F64, crate::compile_time::ConstantValue::Float(value)) => {
                ConstValue::Float(*value)
            }
            _ => return None,
        };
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

    /// Whether the literal or default-width constant `expr` takes the type
    /// `ty` of the operand beside it. Two open literals meet through their
    /// common type instead, and a constant whose value does not fit `ty`
    /// keeps its declared type and meets `ty` by the ordinary operand rule.
    pub(super) fn takes_operand_type(&mut self, expr: &Expr, span: &Span, ty: &Ty) -> bool {
        ((ty.is_numeric() && !ty.is_numeric_literal()) || self.is_numeric_parameter(ty))
            && self
                .numeric_constant(expr, span)
                .is_none_or(|(name, value)| self.numeric_misfit(&value, Some(name), ty).is_none())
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
        if resolved.is_numeric_literal() {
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
        // A rewrite carries resolved types, so a projection takes its binder now.
        let types: Vec<Ty> = types
            .iter()
            .map(|ty| self.intern_associated_schema_type(ty))
            .collect();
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
            let Some(mut rewrite) = self.method_call_rewrites.remove(&key) else {
                continue;
            };
            match &mut rewrite {
                MethodCallRewrite::RcIntrinsic { payload_ty: ty, .. }
                | MethodCallRewrite::GeneratorNext { yield_ty: ty }
                | MethodCallRewrite::RecordFnFieldCall { field_ty: ty } => *ty = next(),
                MethodCallRewrite::BuiltinVecHigherOrder {
                    elem_ty,
                    out_ty,
                    source_clone,
                    ..
                } => {
                    *elem_ty = next();
                    *out_ty = next();
                    source_clone.type_args = vec![self.ty_to_dispatch_pattern(&elem_ty.to_ty())];
                }
                _ => {}
            }
            self.method_call_rewrites.insert(key, rewrite);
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

    /// A generic method retains its open element types so checking its
    /// arguments can constrain the receiver. Instance selection is deferred.
    pub(super) fn method_receiver_type(&self, receiver: &Ty, method: &str, _: &Span) -> Ty {
        let ty = self.subst.resolve(receiver);
        if self.width_dependent_receiver(&ty, method) {
            ty.materialize_literal_defaults()
        } else {
            ty
        }
    }

    pub(super) fn width_dependent_receiver(&self, ty: &Ty, method: &str) -> bool {
        ty.is_numeric_literal()
            || matches!(ty, Ty::Var(_))
            || (ty.contains_open_literal()
                && self.dispatch_receiver(ty).is_some_and(|(head, _)| {
                    self.dispatch
                        .instances(head, Symbol::intern(method))
                        .any(|instance| {
                            probe_method_receiver(ty, instance)
                                .is_some_and(|(_, depends_on_width)| depends_on_width)
                        })
                }))
    }
}

/// Probe the width constraints implied by a filed method pattern. Bind its
/// parameters with scratch variables so a fixed sibling argument does not
/// interfere with normal contextual typing of an open numeric argument.
fn probe_method_receiver(open: &Ty, instance: &crate::ReceiverInstance) -> Option<(Ty, bool)> {
    fn open_parameters(ty: &Ty, parameters: &mut HashMap<crate::ParamHead, Ty>) -> Ty {
        if let Some(parameter) = Checker::bare_param(ty) {
            return parameters
                .entry(parameter)
                .or_insert_with(|| Ty::Var(TypeVar::fresh()))
                .clone();
        }
        ty.map_children(&mut |child| open_parameters(child, parameters))
    }

    fn changes_width(ty: &Ty, subst: &Substitution) -> bool {
        (ty.is_numeric_literal() && subst.resolve(ty) != *ty)
            || ty.any_child(&|child| changes_width(child, subst))
    }

    let pattern = open_parameters(&instance.to_resolved_ty().to_ty(), &mut HashMap::default());
    let mut subst = Substitution::new();
    crate::unify::unify(&mut subst, open, &pattern).ok()?;
    Some((subst.resolve(open), changes_width(open, &subst)))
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
