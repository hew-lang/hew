//! Compile-time scalar evaluation.
//!
//! Scalar operators consume checked types and declaration-resolved values.
//! Integer operations share one target-width range and overflow authority;
//! ordinary source functions are never executed by this evaluator.

use hew_parser::ast::BinaryOp;

mod scalar;
pub use scalar::{eval_scalar_const_expr, integer_literal_as_float, ScalarFacts};

/// Why an expression has no constant value.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum ConstEvalError {
    /// The expression shape is not in the constexpr allow-list (e.g.
    /// a function call, a method invocation, a struct literal).
    NotConstant,
    /// A target-typed arithmetic operation overflowed its declared integer
    /// domain.
    ArithmeticOverflow,
    /// A target-typed division or remainder used zero as its divisor.
    DivisionByZero,
    /// A shift count is negative or not less than the operand's width in bits.
    ShiftOutOfRange,
    /// The completed value does not fit in the declared integer type.
    OutOfRange,
    /// An identifier reference is not a known constant.
    UnknownConst(String),
}

/// The range of an integer type.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct ConstIntegerTarget {
    min: i128,
    max: i128,
}

impl ConstIntegerTarget {
    /// Build a target from a checker-resolved integer type. `ptr_width` is a
    /// compilation target fact, never the host width, so `isize`/`usize` stay
    /// correct under WASM cross-compilation.
    #[must_use]
    pub fn from_resolved_ty(ty: &crate::ResolvedTy, ptr_width: u8) -> Option<Self> {
        use crate::ResolvedTy;

        #[allow(
            clippy::match_same_arms,
            reason = "platform-sized arms intentionally state the target-width contract beside fixed-width types"
        )]
        let (min, max) = match ty {
            ResolvedTy::I8 => (i128::from(i8::MIN), i128::from(i8::MAX)),
            ResolvedTy::I16 => (i128::from(i16::MIN), i128::from(i16::MAX)),
            ResolvedTy::I32 => (i128::from(i32::MIN), i128::from(i32::MAX)),
            ResolvedTy::I64 => (i128::from(i64::MIN), i128::from(i64::MAX)),
            ResolvedTy::U8 => (0, i128::from(u8::MAX)),
            ResolvedTy::U16 => (0, i128::from(u16::MAX)),
            ResolvedTy::U32 => (0, i128::from(u32::MAX)),
            ResolvedTy::U64 => (0, i128::from(u64::MAX)),
            ResolvedTy::Isize if ptr_width == 32 => (i128::from(i32::MIN), i128::from(i32::MAX)),
            ResolvedTy::Isize => (i128::from(i64::MIN), i128::from(i64::MAX)),
            ResolvedTy::Usize if ptr_width == 32 => (0, i128::from(u32::MAX)),
            ResolvedTy::Usize => (0, i128::from(u64::MAX)),
            _ => return None,
        };
        Some(Self { min, max })
    }

    const fn contains(self, value: i128) -> bool {
        value >= self.min && value <= self.max
    }

    fn shift_count(self, count: i128) -> Result<u32, ConstEvalError> {
        let bits = (self.max - self.min).count_ones();
        u32::try_from(count)
            .ok()
            .filter(|count| *count < bits)
            .ok_or(ConstEvalError::ShiftOutOfRange)
    }

    const fn wrap(self, value: i128) -> i128 {
        let mask = self.max - self.min;
        let bits = value & mask;
        if bits > self.max {
            bits - (mask + 1)
        } else {
            bits
        }
    }
}

fn eval_binary(
    op: BinaryOp,
    l: i128,
    r: i128,
    target: ConstIntegerTarget,
) -> Result<i128, ConstEvalError> {
    let value = match op {
        BinaryOp::Add => l.checked_add(r).ok_or(ConstEvalError::ArithmeticOverflow)?,
        BinaryOp::Subtract => l.checked_sub(r).ok_or(ConstEvalError::ArithmeticOverflow)?,
        BinaryOp::Multiply => l.checked_mul(r).ok_or(ConstEvalError::ArithmeticOverflow)?,
        BinaryOp::Divide => {
            if r == 0 {
                return Err(ConstEvalError::DivisionByZero);
            }
            l.checked_div(r).ok_or(ConstEvalError::ArithmeticOverflow)?
        }
        BinaryOp::Modulo => {
            if r == 0 {
                return Err(ConstEvalError::DivisionByZero);
            }
            // The running program divides to find the remainder, which
            // overflows here.
            if r == -1 && l == target.min {
                return Err(ConstEvalError::ArithmeticOverflow);
            }
            l.checked_rem(r).ok_or(ConstEvalError::ArithmeticOverflow)?
        }
        BinaryOp::Shl => target.wrap(l << target.shift_count(r)?),
        BinaryOp::Shr => l >> target.shift_count(r)?,
        BinaryOp::BitAnd => l & r,
        BinaryOp::BitOr => l | r,
        BinaryOp::BitXor => l ^ r,
        BinaryOp::WrappingAdd => target.wrap(l.wrapping_add(r)),
        BinaryOp::WrappingSub => target.wrap(l.wrapping_sub(r)),
        BinaryOp::WrappingMul => target.wrap(l.wrapping_mul(r)),
        // Comparisons, boolean operators and ranges are not constant: the
        // constexpr surface is intentionally arithmetic-only.
        BinaryOp::Equal
        | BinaryOp::NotEqual
        | BinaryOp::Less
        | BinaryOp::LessEqual
        | BinaryOp::Greater
        | BinaryOp::GreaterEqual
        | BinaryOp::And
        | BinaryOp::Or
        | BinaryOp::Range
        | BinaryOp::RangeInclusive => return Err(ConstEvalError::NotConstant),
    };
    if target.contains(value) {
        Ok(value)
    } else {
        Err(ConstEvalError::ArithmeticOverflow)
    }
}
