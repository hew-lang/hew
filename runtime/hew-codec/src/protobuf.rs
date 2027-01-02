//! Schema-less Protocol Buffers messages shared by Hew hosts.

// ---------------------------------------------------------------------------
// Wire-format constants
// ---------------------------------------------------------------------------

/// Protobuf wire type: variable-length integer.
const WIRE_VARINT: u32 = 0;
/// Protobuf wire type: 64-bit fixed.
const WIRE_FIXED64: u32 = 1;
/// Protobuf wire type: length-delimited (bytes, strings, nested messages).
const WIRE_LEN: u32 = 2;
/// Protobuf wire type: 32-bit fixed.
const WIRE_FIXED32: u32 = 5;
/// Maximum frame size accepted by the decoder.
pub const MAX_FRAME_SIZE: usize = 1 << 30;
/// Maximum field number allowed by the protobuf wire format.
pub const MAX_FIELD_NUMBER: u64 = (1 << 29) - 1;

// ---------------------------------------------------------------------------
// Types
// ---------------------------------------------------------------------------

/// A decoded protobuf message — a collection of fields.
#[derive(Debug, Default)]
pub struct Message {
    fields: Vec<ProtoField>,
}

#[derive(Debug, Clone)]
struct ProtoField {
    field_number: u32,
    value: Value,
}

#[derive(Debug, Clone)]
pub enum Value {
    Varint(u64),
    Fixed64(u64),
    Fixed32(u32),
    Bytes(Vec<u8>),
}

#[derive(Debug, PartialEq, Eq)]
pub enum DecodeError {
    TruncatedVarint { offset: usize },
    VarintOverflow { offset: usize },
    LengthTooLargeForPlatform { length: u64, max: usize },
    LengthExceedsRemaining { length: usize, remaining: usize },
    FixedWidthExceedsRemaining { width: usize, remaining: usize },
    FrameTooLarge { value: u64, max: usize },
    OffsetOverflow { offset: usize, addition: usize },
    InvalidFieldNumber { field_number: u64 },
    InvalidWireType { field_number: u32, wire_type: u32 },
}

impl std::fmt::Display for DecodeError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::TruncatedVarint { offset } => {
                write!(f, "truncated varint at byte offset {offset}")
            }
            Self::VarintOverflow { offset } => {
                write!(f, "varint at byte offset {offset} exceeds u64 range")
            }
            Self::LengthTooLargeForPlatform { length, max } => write!(
                f,
                "length field {length} exceeds platform usize capacity {max}"
            ),
            Self::LengthExceedsRemaining { length, remaining } => write!(
                f,
                "length field {length} exceeds remaining buffer {remaining}"
            ),
            Self::FixedWidthExceedsRemaining { width, remaining } => write!(
                f,
                "{width}-byte fixed-width field exceeds remaining buffer {remaining}"
            ),
            Self::FrameTooLarge { value, max } => {
                write!(f, "varint length {value} exceeds MAX_FRAME_SIZE {max}")
            }
            Self::OffsetOverflow { offset, addition } => {
                write!(f, "offset {offset} + length {addition} overflows usize")
            }
            Self::InvalidFieldNumber { field_number } => {
                write!(
                    f,
                    "tag field number {field_number} exceeds protobuf maximum {MAX_FIELD_NUMBER}"
                )
            }
            Self::InvalidWireType {
                field_number,
                wire_type,
            } => write!(
                f,
                "field {field_number} uses unsupported wire type {wire_type}"
            ),
        }
    }
}

// ---------------------------------------------------------------------------
// Varint helpers
// ---------------------------------------------------------------------------

/// Encode a `u64` as a protobuf base-128 varint, appending to `buf`.
fn encode_varint(mut val: u64, buf: &mut Vec<u8>) {
    loop {
        let byte = (val & 0x7F) as u8;
        val >>= 7;
        if val == 0 {
            buf.push(byte);
            return;
        }
        buf.push(byte | 0x80);
    }
}

/// Decode a base-128 varint from `data` starting at `pos`.
/// Returns `(value, new_pos)` or a typed decode error on truncation / overflow.
fn decode_varint(data: &[u8], mut pos: usize) -> Result<(u64, usize), DecodeError> {
    let mut result: u64 = 0;
    let mut shift: u32 = 0;
    let start = pos;
    loop {
        let Some(&byte) = data.get(pos) else {
            return Err(DecodeError::TruncatedVarint { offset: start });
        };
        pos += 1;
        if shift == 63 && byte & 0x7E != 0 {
            return Err(DecodeError::VarintOverflow { offset: start });
        }
        result |= u64::from(byte & 0x7F) << shift;
        if byte & 0x80 == 0 {
            return Ok((result, pos));
        }
        shift += 7;
        if shift >= 64 {
            return Err(DecodeError::VarintOverflow { offset: start });
        }
    }
}

fn checked_end(pos: usize, len: usize, data_len: usize) -> Result<usize, DecodeError> {
    let end = pos.checked_add(len).ok_or(DecodeError::OffsetOverflow {
        offset: pos,
        addition: len,
    })?;
    if end > data_len {
        return Err(DecodeError::LengthExceedsRemaining {
            length: len,
            remaining: data_len.saturating_sub(pos),
        });
    }
    Ok(end)
}

fn checked_fixed_end(pos: usize, width: usize, data_len: usize) -> Result<usize, DecodeError> {
    let end = pos.checked_add(width).ok_or(DecodeError::OffsetOverflow {
        offset: pos,
        addition: width,
    })?;
    if end > data_len {
        return Err(DecodeError::FixedWidthExceedsRemaining {
            width,
            remaining: data_len.saturating_sub(pos),
        });
    }
    Ok(end)
}

// ---------------------------------------------------------------------------
// Encoding / decoding
// ---------------------------------------------------------------------------

impl Message {
    /// Encode all fields into protobuf wire format.
    #[must_use]
    pub fn encode(&self) -> Vec<u8> {
        let mut buf = Vec::new();
        for f in &self.fields {
            let wire_type = match &f.value {
                Value::Varint(_) => WIRE_VARINT,
                Value::Fixed64(_) => WIRE_FIXED64,
                Value::Fixed32(_) => WIRE_FIXED32,
                Value::Bytes(_) => WIRE_LEN,
            };
            let tag = (u64::from(f.field_number) << 3) | u64::from(wire_type);
            encode_varint(tag, &mut buf);
            match &f.value {
                Value::Varint(v) => encode_varint(*v, &mut buf),
                Value::Fixed64(v) => buf.extend_from_slice(&v.to_le_bytes()),
                Value::Fixed32(v) => buf.extend_from_slice(&v.to_le_bytes()),
                Value::Bytes(b) => {
                    encode_varint(b.len() as u64, &mut buf);
                    buf.extend_from_slice(b);
                }
            }
        }
        buf
    }

    /// Decode a protobuf wire-format buffer into a message.
    ///
    /// # Errors
    /// Returns the first malformed tag, unsupported wire type or invalid length.
    pub fn decode(data: &[u8]) -> Result<Self, DecodeError> {
        let mut fields = Vec::new();
        let mut pos = 0;
        while pos < data.len() {
            let (tag, new_pos) = decode_varint(data, pos)?;
            pos = new_pos;
            let field_number = tag >> 3;
            if field_number == 0 || field_number > MAX_FIELD_NUMBER {
                return Err(DecodeError::InvalidFieldNumber { field_number });
            }
            #[expect(
                clippy::cast_possible_truncation,
                reason = "validated against protobuf field-number bound above"
            )]
            let field_number = field_number as u32;
            let wire_type = (tag & 0x07) as u32;
            let value = match wire_type {
                WIRE_VARINT => {
                    let (v, new_pos) = decode_varint(data, pos)?;
                    pos = new_pos;
                    Value::Varint(v)
                }
                WIRE_FIXED64 => {
                    let end = checked_fixed_end(pos, 8, data.len())?;
                    let bytes = &data[pos..end];
                    let v = u64::from_le_bytes(
                        <[u8; 8]>::try_from(bytes)
                            .expect("checked_fixed_end guarantees an 8-byte slice"),
                    );
                    pos = end;
                    Value::Fixed64(v)
                }
                WIRE_LEN => {
                    let (len, new_pos) = decode_varint(data, pos)?;
                    pos = new_pos;
                    if len > MAX_FRAME_SIZE as u64 {
                        return Err(DecodeError::FrameTooLarge {
                            value: len,
                            max: MAX_FRAME_SIZE,
                        });
                    }
                    let len = usize::try_from(len).map_err(|_| {
                        DecodeError::LengthTooLargeForPlatform {
                            length: len,
                            max: usize::MAX,
                        }
                    })?;
                    let end = checked_end(pos, len, data.len())?;
                    let v = data[pos..end].to_vec();
                    pos = end;
                    Value::Bytes(v)
                }
                WIRE_FIXED32 => {
                    let end = checked_fixed_end(pos, 4, data.len())?;
                    let bytes = &data[pos..end];
                    let v = u32::from_le_bytes(
                        <[u8; 4]>::try_from(bytes)
                            .expect("checked_fixed_end guarantees a 4-byte slice"),
                    );
                    pos = end;
                    Value::Fixed32(v)
                }
                _ => {
                    return Err(DecodeError::InvalidWireType {
                        field_number,
                        wire_type,
                    });
                }
            };
            fields.push(ProtoField {
                field_number,
                value,
            });
        }
        Ok(Self { fields })
    }

    /// Find the last field with the given number (protobuf "last wins" semantics).
    #[must_use]
    pub fn field(&self, field_number: u32) -> Option<&Value> {
        self.fields
            .iter()
            .rev()
            .find(|f| f.field_number == field_number)
            .map(|f| &f.value)
    }

    /// Read a varint, falling back if the field is absent or has a different type.
    #[must_use]
    pub fn varint(&self, number: u32, fallback: u64) -> u64 {
        match self.field(number) {
            Some(Value::Varint(value)) => *value,
            _ => fallback,
        }
    }

    /// A string is a length-delimited field containing valid UTF-8.
    #[must_use]
    pub fn string(&self, number: u32) -> Option<&str> {
        match self.field(number) {
            Some(Value::Bytes(bytes)) => std::str::from_utf8(bytes).ok(),
            _ => None,
        }
    }

    /// The bytes a heap budget charges for the message's fields: a fixed
    /// entry per field plus a length-delimited field's payload.
    #[must_use]
    pub fn retained_bytes(&self) -> u64 {
        self.fields
            .iter()
            .map(|field| field_bytes(&field.value))
            .sum()
    }

    /// [`Self::retained_bytes`] after `set_field(field_number, value)`.
    #[must_use]
    pub fn retained_bytes_with(&self, field_number: u32, value: &Value) -> u64 {
        self.fields
            .iter()
            .filter(|field| field.field_number != field_number)
            .map(|field| field_bytes(&field.value))
            .sum::<u64>()
            .saturating_add(field_bytes(value))
    }

    /// Set a field, replacing any existing field with the same number.
    pub fn set_field(&mut self, field_number: u32, value: Value) {
        self.fields.retain(|f| f.field_number != field_number);
        self.fields.push(ProtoField {
            field_number,
            value,
        });
    }
}

/// One field's charge: a fixed entry, plus a length-delimited payload.
fn field_bytes(value: &Value) -> u64 {
    const ENTRY: u64 = 32;
    match value {
        Value::Bytes(bytes) => ENTRY.saturating_add(bytes.len() as u64),
        Value::Varint(_) | Value::Fixed64(_) | Value::Fixed32(_) => ENTRY,
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    // ----- Internal varint helpers -----

    #[test]
    fn varint_encode_decode_boundary_values() {
        for &val in &[0u64, 1, 127, 128, 16383, 16384, u64::MAX] {
            let mut buf = Vec::new();
            encode_varint(val, &mut buf);
            let (decoded, end) = decode_varint(&buf, 0).expect("roundtrip varint should decode");
            assert_eq!(decoded, val, "roundtrip failed for {val}");
            assert_eq!(end, buf.len(), "consumed wrong number of bytes for {val}");
        }
    }

    #[test]
    fn decode_varint_empty_returns_typed_error() {
        assert_eq!(
            decode_varint(&[], 0),
            Err(DecodeError::TruncatedVarint { offset: 0 })
        );
    }

    #[test]
    fn decode_varint_truncated_returns_typed_error() {
        // High bit set but no continuation byte.
        assert_eq!(
            decode_varint(&[0x80], 0),
            Err(DecodeError::TruncatedVarint { offset: 0 })
        );
        assert_eq!(
            decode_varint(&[0x80, 0x80], 0),
            Err(DecodeError::TruncatedVarint { offset: 0 })
        );
    }
}
