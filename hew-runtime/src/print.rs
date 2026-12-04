//! Hew runtime: `print` module.
//!
//! Compiled Hew programs call a generic C ABI print entrypoint with a type tag
//! plus payload bits. The value is rendered here and its bytes join the one
//! ordered output queue ([`crate::output`]).

use hew_cabi::string::{string_as_bytes, HewString};

#[repr(u8)]
enum PrintKind {
    I32 = 0,
    I64 = 1,
    F64 = 2,
    Bool = 3,
    Str = 4,
    U32 = 5,
    U64 = 6,
    U8 = 7,
}

impl PrintKind {
    fn from_abi(kind: u8) -> Option<Self> {
        match kind {
            0 => Some(Self::I32),
            1 => Some(Self::I64),
            2 => Some(Self::F64),
            3 => Some(Self::Bool),
            4 => Some(Self::Str),
            5 => Some(Self::U32),
            6 => Some(Self::U64),
            7 => Some(Self::U8),
            _ => None,
        }
    }
}

fn decode_low_u32(bits: u64) -> u32 {
    u32::try_from(bits & u64::from(u32::MAX)).expect("masked to 32 bits")
}

fn decode_low_i32(bits: u64) -> i32 {
    decode_low_u32(bits).cast_signed()
}

fn decode_i64(bits: u64) -> i64 {
    i64::from_ne_bytes(bits.to_ne_bytes())
}

/// A float's display text, held on the stack: at most a sign, six digits, a
/// point and a four-character exponent.
pub(crate) struct FloatText {
    bytes: [u8; 16],
    len: usize,
}

impl FloatText {
    const fn new() -> Self {
        Self {
            bytes: [0; 16],
            len: 0,
        }
    }

    fn push(&mut self, byte: u8) {
        self.bytes[self.len] = byte;
        self.len += 1;
    }

    fn push_all(&mut self, bytes: &[u8]) {
        for &byte in bytes {
            self.push(byte);
        }
    }

    pub(crate) fn as_str(&self) -> &str {
        std::str::from_utf8(&self.bytes[..self.len]).expect("float text is ASCII")
    }
}

impl std::fmt::Write for FloatText {
    fn write_str(&mut self, text: &str) -> std::fmt::Result {
        if self.len + text.len() > self.bytes.len() {
            return Err(std::fmt::Error);
        }
        self.push_all(text.as_bytes());
        Ok(())
    }
}

/// Render a float as Hew displays it: six significant digits, rounded to
/// nearest with ties to even on the exact binary value, trailing zeros and a
/// trailing point dropped, and exponent form when the rounded exponent is
/// below -4 or at least 6. Every NaN is `nan`, whatever its sign or payload.
/// The sandbox VM's `renderF64` implements the same rule.
pub(crate) fn render_f64(value: f64) -> FloatText {
    use std::fmt::Write as _;
    let mut text = FloatText::new();
    if value.is_nan() {
        text.push_all(b"nan");
        return text;
    }
    if value.is_sign_negative() {
        text.push(b'-');
    }
    if value.is_infinite() {
        text.push_all(b"inf");
        return text;
    }
    if value == 0.0 {
        text.push(b'0');
        return text;
    }
    // Rust's exponent form rounds the exact value to the requested digits,
    // ties to even, and both the fixed and the exponent form of `%g` round
    // at that same digit.
    let mut scientific = FloatText::new();
    write!(scientific, "{:.5e}", value.abs()).expect("six digits and an exponent fit");
    let (mantissa, exponent) = scientific
        .as_str()
        .split_once('e')
        .expect("exponent form has an exponent");
    let exponent: i32 = exponent.parse().expect("exponent is an integer");
    let mut digits = [0_u8; 6];
    for (slot, digit) in digits
        .iter_mut()
        .zip(mantissa.bytes().filter(u8::is_ascii_digit))
    {
        *slot = digit;
    }
    let significant = digits
        .iter()
        .rposition(|&digit| digit != b'0')
        .map_or(1, |last| last + 1);
    let digits = &digits[..significant];
    if (-4..6).contains(&exponent) {
        let whole = usize::try_from(exponent + 1).unwrap_or(0);
        if whole == 0 {
            text.push_all(b"0.");
            for _ in exponent + 1..0 {
                text.push(b'0');
            }
            text.push_all(digits);
        } else if digits.len() <= whole {
            text.push_all(digits);
            for _ in digits.len()..whole {
                text.push(b'0');
            }
        } else {
            text.push_all(&digits[..whole]);
            text.push(b'.');
            text.push_all(&digits[whole..]);
        }
    } else {
        text.push(digits[0]);
        if digits.len() > 1 {
            text.push(b'.');
            text.push_all(&digits[1..]);
        }
        write!(
            text,
            "e{}{:02}",
            if exponent < 0 { '-' } else { '+' },
            exponent.unsigned_abs()
        )
        .expect("an exponent fits");
    }
    text
}

/// Print a Hew value using the generic runtime print dispatcher.
///
/// # Safety
///
/// Called from compiled Hew programs via C ABI. `kind` and `bits` must match
/// the payload encoding emitted by the compiler.
#[no_mangle]
pub unsafe extern "C" fn hew_print_value(kind: u8, bits: u64, newline: bool) {
    let Some(kind) = PrintKind::from_abi(kind) else {
        // Fail closed on an ABI mismatch rather than silently emitting the wrong
        // value format.
        std::process::abort();
    };
    let mut text = match kind {
        PrintKind::I32 => decode_low_i32(bits).to_string().into_bytes(),
        PrintKind::I64 => decode_i64(bits).to_string().into_bytes(),
        // The compiler stores u8 zero-extended in the u64 bits field.
        PrintKind::U8 => (bits & 0xFF).to_string().into_bytes(),
        PrintKind::F64 => render_f64(f64::from_bits(bits))
            .as_str()
            .as_bytes()
            .to_vec(),
        PrintKind::Bool => if bits != 0 { "true" } else { "false" }.into(),
        PrintKind::Str => {
            let Ok(ptr_bits) = usize::try_from(bits) else {
                std::process::abort();
            };
            // SAFETY: the compiler supplies a live managed string handle; null
            // is empty.
            unsafe { string_as_bytes(ptr_bits as *const HewString) }.to_vec()
        }
        PrintKind::U32 => decode_low_u32(bits).to_string().into_bytes(),
        PrintKind::U64 => bits.to_string().into_bytes(),
    };
    if newline {
        text.push(b'\n');
    }
    crate::output::write(crate::output::Stream::Out, &text);
}

#[cfg(test)]
mod tests {
    use super::render_f64;

    #[test]
    fn f64_rendering_keeps_six_significant_digits() {
        for (value, text) in [
            (42.5, "42.5"),
            (1e21, "1e+21"),
            (0.1, "0.1"),
            (0.1 + 0.2, "0.3"),
            (100_000.0, "100000"),
            (1_000_000.0, "1e+06"),
            (999_999.5, "1e+06"),
            (0.0001, "0.0001"),
            (0.000_099_999_95, "0.0001"),
            (0.000_015, "1.5e-05"),
            (123_456_789.125, "1.23457e+08"),
            (-1.5, "-1.5"),
            (5e-324, "4.94066e-324"),
            (f64::MAX, "1.79769e+308"),
            (-0.0, "-0"),
            (0.0, "0"),
            (f64::INFINITY, "inf"),
            (f64::NEG_INFINITY, "-inf"),
        ] {
            assert_eq!(render_f64(value).as_str(), text, "{value:e}");
        }
    }

    #[test]
    fn f64_rendering_rounds_exact_ties_to_even() {
        for (value, text) in [
            (100_000.5, "100000"),
            (100_001.5, "100002"),
            (123_456.5, "123456"),
            (262_144.5, "262144"),
            (1_234_565.0, "1.23456e+06"),
            (1_234_575.0, "1.23458e+06"),
            (0.000_012_5, "1.25e-05"),
            (0.001_953_125, "0.00195312"),
            (0.001_953_175, "0.00195318"),
        ] {
            assert_eq!(render_f64(value).as_str(), text, "{value:e}");
        }
    }

    #[test]
    fn f64_rendering_shows_every_nan_unsigned() {
        for bits in [
            0x7ff8_0000_0000_0000,
            0xfff8_0000_0000_0042,
            0x7ff0_0000_0000_0001,
        ] {
            assert_eq!(render_f64(f64::from_bits(bits)).as_str(), "nan");
        }
    }
}
