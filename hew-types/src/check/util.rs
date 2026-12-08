#[allow(
    clippy::wildcard_imports,
    reason = "submodules mirror the legacy check namespace during the split"
)]
use super::*;

pub(super) fn collect_unresolved_inference_vars(ty: &Ty, vars: &mut HashSet<TypeVar>) {
    match ty {
        Ty::GenericCallable {
            parameters,
            callable,
        } => {
            collect_unresolved_inference_vars(callable, vars);
            for parameter in parameters {
                for bound in &parameter.bounds {
                    for ty in bound
                        .args
                        .iter()
                        .chain(bound.assoc_bindings.iter().map(|(_, ty)| ty))
                    {
                        collect_unresolved_inference_vars(ty, vars);
                    }
                }
            }
        }
        Ty::Var(var) => {
            vars.insert(*var);
        }
        Ty::Tuple(elems) => {
            for elem in elems {
                collect_unresolved_inference_vars(elem, vars);
            }
        }
        Ty::Array(elem, _) | Ty::Slice(elem) | Ty::Pointer { pointee: elem, .. } => {
            collect_unresolved_inference_vars(elem, vars);
        }
        Ty::Named { args, .. } => {
            for arg in args {
                collect_unresolved_inference_vars(arg, vars);
            }
        }
        Ty::Function { params, ret, .. } => {
            for param in params {
                collect_unresolved_inference_vars(&param.ty, vars);
            }
            collect_unresolved_inference_vars(ret, vars);
        }
        Ty::Closure {
            params,
            ret,
            captures,
            ..
        } => {
            for param in params {
                collect_unresolved_inference_vars(&param.ty, vars);
            }
            collect_unresolved_inference_vars(ret, vars);
            for capture in captures {
                collect_unresolved_inference_vars(capture, vars);
            }
        }
        Ty::TraitObject { traits } => {
            for bound in traits {
                for arg in &bound.args {
                    collect_unresolved_inference_vars(arg, vars);
                }
                for (_, ty) in &bound.assoc_bindings {
                    collect_unresolved_inference_vars(ty, vars);
                }
            }
        }
        _ => {}
    }
}

pub(super) fn lookup_scoped_item<'a, T>(
    items: &'a HashMap<String, T>,
    module_name: Option<&str>,
    name: &str,
) -> Option<&'a T> {
    if let Some(module_name) = module_name {
        let qualified = format!("{module_name}.{name}");
        items.get(&qualified).or_else(|| items.get(name))
    } else {
        items.get(name)
    }
}

pub(super) fn scoped_module_item_name(module_name: Option<&str>, name: &str) -> Option<String> {
    if name.contains("::") || name.contains('.') {
        return None;
    }
    module_name.map(|module_name| format!("{module_name}.{name}"))
}

pub(super) fn first_infer_span_in_type_expr(type_expr: &Spanned<TypeExpr>) -> Option<Span> {
    match &type_expr.0 {
        TypeExpr::Infer => Some(type_expr.1.clone()),
        TypeExpr::Named { type_args, .. } => type_args
            .as_ref()
            .and_then(|args| args.iter().find_map(first_infer_span_in_type_expr)),
        TypeExpr::QualifiedAssocPath(path) => {
            path.type_exprs().find_map(first_infer_span_in_type_expr)
        }
        TypeExpr::Result { ok, err }
        | TypeExpr::Fallible {
            success: ok,
            error: err,
        } => first_infer_span_in_type_expr(ok).or_else(|| first_infer_span_in_type_expr(err)),
        TypeExpr::Option(inner)
        | TypeExpr::Slice(inner)
        | TypeExpr::Array { element: inner, .. }
        | TypeExpr::Pointer { pointee: inner, .. }
        | TypeExpr::Borrow(inner) => first_infer_span_in_type_expr(inner),
        TypeExpr::Tuple(elems) => elems.iter().find_map(first_infer_span_in_type_expr),
        TypeExpr::Function {
            params,
            return_type,
            ..
        } => params
            .iter()
            .find_map(|parameter| first_infer_span_in_type_expr(&parameter.ty))
            .or_else(|| first_infer_span_in_type_expr(return_type)),
        TypeExpr::ActorFn {
            params,
            return_type,
        } => params
            .iter()
            .find_map(first_infer_span_in_type_expr)
            .or_else(|| first_infer_span_in_type_expr(return_type)),
        TypeExpr::TraitObject(bounds) => bounds.iter().find_map(|bound| {
            bound
                .type_args
                .as_ref()
                .and_then(|args| args.iter().find_map(first_infer_span_in_type_expr))
        }),
    }
}

pub(super) fn first_infer_span_in_extern_fn(function: &ExternFnDecl) -> Option<Span> {
    function
        .params
        .iter()
        .find_map(|param| first_infer_span_in_type_expr(&param.ty))
        .or_else(|| {
            function
                .return_type
                .as_ref()
                .and_then(first_infer_span_in_type_expr)
        })
}

/// Classify a concrete integer type into `(width, signed)`.
///
/// `ptr_width` is the target pointer width in bits (32 on `wasm32`, 64 on
/// native targets), sourced from the checker's target (`Checker::pointer_width`).
/// It governs the resolved `width` of the platform-sized `Isize`/`Usize` arms;
/// every fixed-width arm ignores it. Threading the target width here — rather
/// than a host `cfg!(target_pointer_width)` — keeps `isize`/`usize`
/// classification correct under cross-compilation.
pub(super) fn integer_type_info(ty: &Ty, ptr_width: u8) -> Option<IntegerTypeInfo> {
    match ty {
        Ty::I8 => Some(IntegerTypeInfo {
            width: 8,
            signed: true,
        }),
        Ty::I16 => Some(IntegerTypeInfo {
            width: 16,
            signed: true,
        }),
        Ty::I32 => Some(IntegerTypeInfo {
            width: 32,
            signed: true,
        }),
        Ty::I64 => Some(IntegerTypeInfo {
            width: 64,
            signed: true,
        }),
        Ty::U8 => Some(IntegerTypeInfo {
            width: 8,
            signed: false,
        }),
        Ty::U16 => Some(IntegerTypeInfo {
            width: 16,
            signed: false,
        }),
        Ty::U32 => Some(IntegerTypeInfo {
            width: 32,
            signed: false,
        }),
        Ty::U64 => Some(IntegerTypeInfo {
            width: 64,
            signed: false,
        }),
        Ty::Isize => Some(IntegerTypeInfo {
            width: ptr_width,
            signed: true,
        }),
        Ty::Usize => Some(IntegerTypeInfo {
            width: ptr_width,
            signed: false,
        }),
        _ => None,
    }
}

/// Check if an expression is an integer literal (including negated integer literals).
pub(super) fn is_integer_literal(expr: &Expr) -> bool {
    match expr {
        Expr::Literal(Literal::Integer { .. }) => true,
        Expr::Unary {
            op: UnaryOp::Negate,
            operand,
        } => matches!(operand.0, Expr::Literal(Literal::Integer { .. })),
        _ => false,
    }
}

/// Check if an expression is a float literal (including negated float literals).
pub(super) fn is_float_literal(expr: &Expr) -> bool {
    match expr {
        Expr::Literal(Literal::Float(_)) => true,
        Expr::Unary {
            op: UnaryOp::Negate,
            operand,
        } => matches!(operand.0, Expr::Literal(Literal::Float(_))),
        _ => false,
    }
}

/// Extract the value from an integer literal expression (including negated).
pub(super) fn extract_integer_literal_value(expr: &Expr) -> Option<i128> {
    match expr {
        Expr::Literal(Literal::Integer { value, .. }) => Some(*value),
        Expr::Unary {
            op: UnaryOp::Negate,
            operand,
        } => {
            if let Expr::Literal(Literal::Integer { value, .. }) = &operand.0 {
                value.checked_neg()
            } else {
                None
            }
        }
        _ => None,
    }
}

/// Extract the value from a float literal expression (including negated).
pub(super) fn extract_float_literal_value(expr: &Expr) -> Option<f64> {
    match expr {
        Expr::Literal(Literal::Float(v)) => Some(*v),
        Expr::Unary {
            op: UnaryOp::Negate,
            operand,
        } => {
            if let Expr::Literal(Literal::Float(v)) = &operand.0 {
                Some(-v)
            } else {
                None
            }
        }
        _ => None,
    }
}

/// Check if an integer value fits in a specific integer type.
///
/// `ptr_width` (32 on `wasm32`, 64 native) determines the bounds of the
/// platform-sized `Isize`/`Usize` arms: a 32-bit target bounds `isize` to the
/// `i32` range and `usize` to the `u32` range, matching the LLVM width codegen
/// emits for the target. [`integer_type_range`] is the single bounds
/// authority; the `i128` literal carrier represents every value in it.
pub(super) fn integer_fits_type(value: i128, ty: &Ty, ptr_width: u8) -> bool {
    integer_type_range(ty, ptr_width).is_some_and(|(lo, hi)| (lo..=hi).contains(&value))
}

/// Whether a float value fits `ty`. The value is rounded to the type; it
/// fits unless it rounds to infinity, or is non-zero and rounds to zero.
/// A subnormal result fits. The `f64` bound is checked on the literal
/// itself, so every `f64` value here already fits `f64`.
pub(super) fn float_fits_type(value: f64, ty: &Ty) -> bool {
    match ty {
        Ty::F32 => {
            if value.is_infinite() || value.is_nan() || value == 0.0 {
                return true;
            }
            #[expect(
                clippy::cast_possible_truncation,
                reason = "the literal is rounded to `f32` to test what it becomes"
            )]
            let rounded = value as f32;
            rounded.is_finite() && rounded != 0.0
        }
        Ty::F64 => true,
        _ => false,
    }
}

/// Get the min/max range description for an integer type (for error messages).
///
/// `ptr_width` (32 on `wasm32`, 64 native) selects the platform-sized
/// `Isize`/`Usize` bounds so the "does not fit" diagnostic reports the range
/// the target actually enforces (matching [`integer_fits_type`]).
pub(super) fn integer_type_range(ty: &Ty, ptr_width: u8) -> Option<(i128, i128)> {
    match ty {
        Ty::I8 => Some((i128::from(i8::MIN), i128::from(i8::MAX))),
        Ty::I16 => Some((i128::from(i16::MIN), i128::from(i16::MAX))),
        Ty::I32 => Some((i128::from(i32::MIN), i128::from(i32::MAX))),
        Ty::I64 => Some((i128::from(i64::MIN), i128::from(i64::MAX))),
        Ty::U8 => Some((0, i128::from(u8::MAX))),
        Ty::U16 => Some((0, i128::from(u16::MAX))),
        Ty::U32 => Some((0, i128::from(u32::MAX))),
        Ty::U64 => Some((0, i128::from(u64::MAX))),
        Ty::Isize => {
            if ptr_width == 32 {
                Some((i128::from(i32::MIN), i128::from(i32::MAX)))
            } else {
                Some((i128::from(i64::MIN), i128::from(i64::MAX)))
            }
        }
        Ty::Usize => {
            if ptr_width == 32 {
                Some((0, i128::from(u32::MAX)))
            } else {
                Some((0, i128::from(u64::MAX)))
            }
        }
        _ => None,
    }
}
