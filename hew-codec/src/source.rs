//! The decode half of the event ABI.

use core::fmt::{self, Write as _};

use base64::Engine as _;

use crate::formats::parse;
use crate::table::{Member, Table};
use crate::value::{duplicate_key, Label, Node, Text, Value};
use crate::{DecodeError, Format};

/// Hands a parsed document to a decode walk one pull at a time, tracking the
/// path of the value being read so every error names it.
///
/// Pulls follow the same grammar as [`crate::Sink`] events. A record hands
/// out every member exactly once, in declaration order: a present key, or
/// `null` for an absent `ACCEPT_ABSENT` or `SKIP` member, so the walk never
/// tracks presence itself. Unknown keys are skipped unless the caller selects
/// [`Source::reject_unknown_fields`]. After any error the walk
/// abandons the source.
#[derive(Debug)]
pub struct Source<'t> {
    format: Format,
    reject_unknown_fields: bool,
    input: Option<Box<str>>,
    stack: Vec<Frame<'t>>,
    staged: Option<Node>,
    path: Vec<Segment<'t>>,
}

/// One step of the path. Only an error renders it, so a clean decode never
/// formats a path.
#[derive(Debug)]
enum Segment<'t> {
    Member(&'t str),
    Index(usize),
    Key(Label),
}

impl Segment<'_> {
    fn write_to(&self, formatter: &mut fmt::Formatter<'_>, input: &str) -> fmt::Result {
        match self {
            Self::Member(name) => write!(formatter, ".{name}"),
            Self::Index(index) => write!(formatter, "[{index}]"),
            Self::Key(label) => {
                formatter.write_str("[")?;
                label.write_to(formatter, input)?;
                formatter.write_str("]")
            }
        }
    }
}

#[derive(Debug)]
enum Frame<'t> {
    Seq {
        items: std::vec::IntoIter<Node>,
        index: usize,
        open: bool,
        /// The element last staged, for [`Source::duplicate`].
        label: Label,
    },
    Map {
        entries: std::vec::IntoIter<(Node, Node)>,
        state: MapState,
        /// The key last staged, for its value's path and [`Source::duplicate`].
        label: Label,
    },
    Record {
        table: Table<'t>,
        values: Vec<Option<Node>>,
        next: usize,
        open: bool,
    },
    Variant {
        payload: bool,
    },
}

#[derive(Debug)]
enum MapState {
    Idle,
    Key(Node),
    Value,
}

fn int_target(min: i128, max: i128) -> String {
    let named = [
        (i128::from(i8::MIN), i128::from(i8::MAX), "i8"),
        (i128::from(i16::MIN), i128::from(i16::MAX), "i16"),
        (i128::from(i32::MIN), i128::from(i32::MAX), "i32"),
        (i128::from(i64::MIN), i128::from(i64::MAX), "i64"),
        (0, i128::from(u8::MAX), "u8"),
        (0, i128::from(u16::MAX), "u16"),
        (0, i128::from(u32::MAX), "u32"),
        (0, i128::from(u64::MAX), "u64"),
    ];
    named
        .iter()
        .find(|(lo, hi, _)| *lo == min && *hi == max)
        .map_or_else(
            || format!("integer in {min}..={max}"),
            |(_, _, name)| (*name).to_owned(),
        )
}

impl<'t> Source<'t> {
    /// Parse `input` as one complete document.
    ///
    /// # Errors
    /// `DecodeError::Syntax` when the input is malformed, has a duplicate key,
    /// or nests deeper than [`crate::MAX_DEPTH`].
    pub fn new(format: Format, input: &[u8]) -> Result<Self, DecodeError> {
        if format == Format::Json {
            return Self::json(input);
        }
        Ok(Self::from_node(format, parse(format, input)?, None))
    }

    /// Parse a complete JSON document without retaining other format parsers.
    ///
    /// # Errors
    /// Returns the same structured syntax errors as [`Self::new`].
    pub fn json(input: &[u8]) -> Result<Self, DecodeError> {
        if let Ok(text) = core::str::from_utf8(input) {
            return Self::json_str(text);
        }
        Ok(Self::from_node(
            Format::Json,
            crate::json::parse_bytes(input)?,
            None,
        ))
    }

    /// Parse a complete UTF-8 JSON string, keeping unescaped string values
    /// borrowed as spans into a single owned copy of the input.
    ///
    /// # Errors
    /// Returns the same structured syntax errors as [`Self::json`].
    pub fn json_str(input: &str) -> Result<Self, DecodeError> {
        let owned: Box<str> = input.into();
        let node = crate::json::parse_str(&owned)?;
        Ok(Self::from_node(Format::Json, node, Some(owned)))
    }

    /// Decode an already-parsed document (a dynamic value) as `format` would.
    #[must_use]
    pub fn from_value(format: Format, value: Value) -> Self {
        Self::from_node(format, value.map_str(&mut Text::Owned), None)
    }

    fn from_node(format: Format, value: Node, input: Option<Box<str>>) -> Self {
        Self {
            format,
            reject_unknown_fields: false,
            input,
            stack: Vec::new(),
            staged: Some(value),
            path: Vec::new(),
        }
    }

    fn input_str(&self) -> &str {
        self.input.as_deref().unwrap_or("")
    }

    /// Require every record key to belong to its checked table, recursively.
    /// Ordinary user data keeps its evolving unknown-field behaviour by default.
    #[must_use]
    pub fn reject_unknown_fields(mut self) -> Self {
        self.reject_unknown_fields = true;
        self
    }

    /// The path of the value being read: `.field`, `[index]`, `["key"]`,
    /// `.Variant`; empty at the root.
    #[must_use]
    pub fn path(&self) -> String {
        struct DisplaySegment<'a>(&'a Segment<'a>, &'a str);
        impl fmt::Display for DisplaySegment<'_> {
            fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
                self.0.write_to(formatter, self.1)
            }
        }
        let input = self.input_str();
        let mut path = String::new();
        for segment in &self.path {
            write!(path, "{}", DisplaySegment(segment, input))
                .expect("writing to a string cannot fail");
        }
        path
    }

    fn take(&mut self) -> Node {
        self.staged
            .take()
            .expect("hew-codec: a read with no value staged")
    }

    fn type_error(&self, expected: impl Into<String>, found: impl Into<String>) -> DecodeError {
        DecodeError::Type {
            path: self.path(),
            expected: expected.into(),
            found: found.into(),
        }
    }

    fn mismatch(&self, expected: &str, found: &Node) -> DecodeError {
        self.type_error(expected, found.kind())
    }

    /// A value was fully read: advance the enclosing container.
    fn complete(&mut self) {
        match self.stack.last_mut() {
            Some(Frame::Seq { open, .. } | Frame::Record { open, .. }) => {
                if *open {
                    *open = false;
                    self.path.pop();
                }
            }
            Some(Frame::Map { state, label, .. }) => {
                match core::mem::replace(state, MapState::Idle) {
                    MapState::Key(value) => {
                        *state = MapState::Value;
                        self.staged = Some(value);
                        self.path.push(Segment::Key(label.clone()));
                    }
                    MapState::Value => {
                        self.path.pop();
                    }
                    MapState::Idle => panic!("hew-codec: a map value read without `map_next`"),
                }
            }
            Some(Frame::Variant { .. }) | None => {}
        }
    }

    #[expect(
        clippy::unnecessary_wraps,
        reason = "every read arm returns through it"
    )]
    fn finish_read<T>(&mut self, value: T) -> Result<T, DecodeError> {
        self.complete();
        Ok(value)
    }

    /// `null` is consumed and reported; any other value stays staged.
    ///
    /// # Errors
    /// Never; the `Result` keeps every pull uniform.
    pub fn is_null(&mut self) -> Result<bool, DecodeError> {
        if matches!(self.staged, Some(Node::Null)) {
            self.staged = None;
            self.complete();
            Ok(true)
        } else {
            Ok(false)
        }
    }

    /// The unit value, written as null.
    ///
    /// # Errors
    /// `Type` for anything but null.
    pub fn read_unit(&mut self) -> Result<(), DecodeError> {
        match self.take() {
            Node::Null => self.finish_read(()),
            other => Err(self.mismatch("null", &other)),
        }
    }

    /// # Errors
    /// `Type` when the value is not a boolean.
    pub fn read_bool(&mut self) -> Result<bool, DecodeError> {
        match self.take() {
            Node::Bool(value) => self.finish_read(value),
            other => Err(self.mismatch("bool", &other)),
        }
    }

    fn read_int(&mut self, min: i128, max: i128) -> Result<i128, DecodeError> {
        match self.take() {
            Node::Int(value) if (min..=max).contains(&value) => self.finish_read(value),
            Node::Int(value) => Err(DecodeError::Range {
                path: self.path(),
                value: value.to_string(),
                target: int_target(min, max),
            }),
            other => Err(self.mismatch("integer", &other)),
        }
    }

    /// An integer within `min..=max`.
    ///
    /// # Errors
    /// `Type` for a non-integer (a fraction included), `Range` when it does
    /// not fit.
    pub fn read_i64(&mut self, min: i64, max: i64) -> Result<i64, DecodeError> {
        self.read_int(min.into(), max.into())
            .map(|value| i64::try_from(value).unwrap_or_default())
    }

    /// An integer within `0..=max`.
    ///
    /// # Errors
    /// `Type` for a non-integer, `Range` when it does not fit.
    pub fn read_u64(&mut self, max: u64) -> Result<u64, DecodeError> {
        self.read_int(0, max.into())
            .map(|value| u64::try_from(value).unwrap_or_default())
    }

    /// A number. JSON also accepts `"NaN"`, `"Infinity"` and `"-Infinity"`.
    ///
    /// # Errors
    /// `Type` when the value is not a number.
    pub fn read_f64(&mut self) -> Result<f64, DecodeError> {
        let number = self.take_number()?;
        self.finish_read(number)
    }

    /// A number as the nearest `f32`, widened back to `f64`. A finite number
    /// past the `f32` range has no nearest `f32` and is refused, as an integer
    /// past its target type is.
    ///
    /// A text format's decimal has already been rounded to `f64`, so this
    /// rounds it twice: a value within half an `f64` unit of an `f32`
    /// midpoint may round differently from direct decimal-to-`f32` parsing,
    /// and one just below the overflow midpoint is refused.
    ///
    /// # Errors
    /// `Type` when the value is not a number, `Range` when it does not fit.
    #[expect(
        clippy::cast_possible_truncation,
        reason = "the narrowing is the read; an overflow to infinity is refused"
    )]
    pub fn read_f32(&mut self) -> Result<f64, DecodeError> {
        let number = self.take_number()?;
        let narrowed = number as f32;
        if number.is_finite() && narrowed.is_infinite() {
            return Err(DecodeError::Range {
                path: self.path(),
                value: format!("{number:e}"),
                target: "f32".into(),
            });
        }
        self.finish_read(f64::from(narrowed))
    }

    #[expect(
        clippy::cast_precision_loss,
        reason = "an integer written for a float field reads as the nearest float"
    )]
    fn take_number(&mut self) -> Result<f64, DecodeError> {
        let value = self.take();
        Ok(match &value {
            Node::Float(number) => *number,
            Node::Int(number) => *number as f64,
            Node::Str(text) if self.format == Format::Json => match text.as_str(self.input_str()) {
                "NaN" => f64::NAN,
                "Infinity" => f64::INFINITY,
                "-Infinity" => f64::NEG_INFINITY,
                _ => return Err(self.mismatch("float", &value)),
            },
            _ => return Err(self.mismatch("float", &value)),
        })
    }

    /// # Errors
    /// `Type` when the value is not a string.
    pub fn read_str(&mut self) -> Result<String, DecodeError> {
        match self.take() {
            Node::Str(text) => {
                let text = text.into_string(self.input_str());
                self.finish_read(text)
            }
            other => Err(self.mismatch("string", &other)),
        }
    }

    /// Read a string by borrowing its UTF-8 text without allocating a `String`.
    ///
    /// # Errors
    /// `Type` when the value is not a string.
    pub fn with_str<R>(&mut self, f: impl FnOnce(&str) -> R) -> Result<R, DecodeError> {
        match self.take() {
            Node::Str(text) => {
                let out = f(text.as_str(self.input_str()));
                self.finish_read(out)
            }
            other => Err(self.mismatch("string", &other)),
        }
    }

    /// A string of exactly one Unicode scalar.
    ///
    /// # Errors
    /// `Type` for anything else.
    pub fn read_char(&mut self) -> Result<char, DecodeError> {
        let value = self.take();
        if let Node::Str(text) = &value {
            let mut chars = text.as_str(self.input_str()).chars();
            if let (Some(ch), None) = (chars.next(), chars.next()) {
                return self.finish_read(ch);
            }
        }
        Err(self.mismatch("char", &value))
    }

    /// Binary formats read a byte string; text formats read padded base64.
    ///
    /// # Errors
    /// `Type` for anything else.
    pub fn read_bytes(&mut self) -> Result<Vec<u8>, DecodeError> {
        let value = self.take();
        let bytes = match value {
            Node::Bytes(bytes) if !self.format.is_text() => bytes,
            Node::Str(text) if self.format.is_text() => {
                match base64::engine::general_purpose::STANDARD
                    .decode(text.as_str(self.input_str()).as_bytes())
                {
                    Ok(bytes) => bytes,
                    Err(_) => return Err(self.type_error("base64 string", "string")),
                }
            }
            other => {
                let expected = if self.format.is_text() {
                    "base64 string"
                } else {
                    "bytes"
                };
                return Err(self.mismatch(expected, &other));
            }
        };
        self.finish_read(bytes)
    }

    /// Any value, for a dynamic target (`json.Value` and its peers).
    ///
    /// # Errors
    /// Never.
    pub fn read_any(&mut self) -> Result<Value, DecodeError> {
        let value = self.take();
        let input = self.input_str();
        let value = value.map_str(&mut |text| text.into_string(input));
        self.finish_read(value)
    }

    fn open_seq(&mut self) -> Result<Vec<Node>, DecodeError> {
        match self.take() {
            Node::Seq(items) => Ok(items),
            other => Err(self.mismatch("sequence", &other)),
        }
    }

    fn push_seq(&mut self, items: Vec<Node>) -> usize {
        let len = items.len();
        self.stack.push(Frame::Seq {
            items: items.into_iter(),
            index: 0,
            open: false,
            label: Label::Kind(""),
        });
        len
    }

    /// A sequence of any length (`Vec`); returns its length.
    ///
    /// # Errors
    /// `Type` when the value is not a sequence.
    pub fn seq_begin(&mut self) -> Result<usize, DecodeError> {
        let items = self.open_seq()?;
        Ok(self.push_seq(items))
    }

    /// A sequence of exactly `len` values (a tuple or fixed array).
    ///
    /// # Errors
    /// `Type` when the value is not a sequence of that length.
    pub fn tuple_begin(&mut self, len: usize) -> Result<(), DecodeError> {
        let items = self.open_seq()?;
        if items.len() != len {
            return Err(self.type_error(
                format!("sequence of {len}"),
                format!("sequence of {}", items.len()),
            ));
        }
        self.push_seq(items);
        Ok(())
    }

    /// A set; returns its length.
    ///
    /// # Errors
    /// `Type` when the value is not a sequence, `Duplicate` when an element
    /// repeats.
    pub fn set_begin(&mut self) -> Result<usize, DecodeError> {
        let items = self.open_seq()?;
        let pairs: Vec<(Node, Node)> = items.into_iter().map(|item| (item, Node::Null)).collect();
        let input = self.input_str();
        if let Some((first, _)) = duplicate_key(&pairs, input) {
            return Err(DecodeError::Duplicate {
                path: self.path(),
                key: pairs[first].0.render_key(input),
            });
        }
        Ok(self.push_seq(pairs.into_iter().map(|(item, _)| item).collect()))
    }

    /// Stage the next element; `false` closes the sequence.
    ///
    /// # Errors
    /// Never.
    pub fn seq_next(&mut self) -> Result<bool, DecodeError> {
        let Some(Frame::Seq {
            items,
            index,
            open: open @ false,
            label,
        }) = self.stack.last_mut()
        else {
            panic!("hew-codec: `seq_next` outside a sequence or before its element was read");
        };
        if let Some(item) = items.next() {
            *label = Label::new(&item);
            let segment = Segment::Index(*index);
            *index += 1;
            *open = true;
            self.staged = Some(item);
            self.path.push(segment);
            Ok(true)
        } else {
            self.stack.pop();
            self.complete();
            Ok(false)
        }
    }

    /// A map; returns its entry count. In text formats a map without
    /// `string` keys is the `[key, value]` pair sequence the sink writes.
    ///
    /// # Errors
    /// `Type` when the value is not the map form its keys select, `Duplicate`
    /// for a repeated key in the pair form.
    pub fn map_begin(&mut self, string_keys: bool) -> Result<usize, DecodeError> {
        let pairs = self.format.is_text() && !string_keys;
        let entries = match self.take() {
            Node::Map(entries) if !pairs => entries,
            Node::Seq(pairs) if self.format.is_text() && !string_keys => {
                let mut entries = Vec::with_capacity(pairs.len());
                for (index, pair) in pairs.into_iter().enumerate() {
                    match pair {
                        Node::Seq(pair) if pair.len() == 2 => {
                            let mut pair = pair.into_iter();
                            if let (Some(key), Some(value)) = (pair.next(), pair.next()) {
                                entries.push((key, value));
                            }
                        }
                        other => {
                            self.path.push(Segment::Index(index));
                            return Err(self.mismatch("[key, value] pair", &other));
                        }
                    }
                }
                let input = self.input_str();
                if let Some((first, _)) = duplicate_key(&entries, input) {
                    return Err(DecodeError::Duplicate {
                        path: self.path(),
                        key: entries[first].0.render_key(input),
                    });
                }
                entries
            }
            other => {
                let expected = if pairs {
                    "sequence of [key, value] pairs"
                } else {
                    "map"
                };
                return Err(self.mismatch(expected, &other));
            }
        };
        let len = entries.len();
        self.stack.push(Frame::Map {
            entries: entries.into_iter(),
            state: MapState::Idle,
            label: Label::Kind(""),
        });
        Ok(len)
    }

    /// Stage the next key; once it is read, its value is staged. `false`
    /// closes the map.
    ///
    /// # Errors
    /// Never.
    pub fn map_next(&mut self) -> Result<bool, DecodeError> {
        let Some(Frame::Map {
            entries,
            state: state @ MapState::Idle,
            label,
        }) = self.stack.last_mut()
        else {
            panic!("hew-codec: `map_next` outside a map or before its entry was read");
        };
        if let Some((key, value)) = entries.next() {
            *label = Label::new(&key);
            *state = MapState::Key(value);
            self.staged = Some(key);
            Ok(true)
        } else {
            self.stack.pop();
            self.complete();
            Ok(false)
        }
    }

    /// A walk found the element or key it just read already present in the
    /// collection it is building (equal under the type's own `Eq`). Names the
    /// innermost open collection's own element or key, whatever was read
    /// inside it.
    #[must_use]
    pub fn duplicate(&self) -> DecodeError {
        let label = self
            .stack
            .iter()
            .rev()
            .find_map(|frame| match frame {
                Frame::Seq { label, .. } | Frame::Map { label, .. } => Some(label),
                Frame::Record { .. } | Frame::Variant { .. } => None,
            })
            .expect("hew-codec: `duplicate` outside a collection");
        DecodeError::Duplicate {
            path: self.path(),
            key: label.render(self.input_str()),
        }
    }

    /// The key a record field or variant is read under matches `member`.
    fn is_key(&self, table: &Table<'_>, member: &Member<'_>, key: &Node) -> bool {
        match key {
            Node::Int(tag) if table.tagged && !self.format.is_text() => {
                *tag == i128::from(member.tag)
            }
            Node::Str(text) if !table.tagged || self.format.is_text() => {
                text.as_str(self.input_str()) == member.key()
            }
            _ => false,
        }
    }

    /// # Errors
    /// `Type` when the value is not a map.
    pub fn record_begin(&mut self, table: Table<'t>) -> Result<(), DecodeError> {
        let entries = match self.take() {
            Node::Map(entries) => entries,
            other => return Err(self.mismatch("map", &other)),
        };
        let input = self.input_str();
        let tagged = table.tagged && !self.format.is_text();
        let mut values: Vec<Option<Node>> = vec![None; table.members().len()];
        for (key, value) in entries {
            let index = match &key {
                Node::Int(tag) if tagged => table
                    .members()
                    .iter()
                    .position(|m| !m.has(Member::SKIP) && *tag == i128::from(m.tag)),
                Node::Str(text) if !tagged => {
                    let name = text.as_str(input);
                    table
                        .members()
                        .iter()
                        .position(|m| !m.has(Member::SKIP) && name == m.key())
                }
                _ => None,
            };
            if let Some(index) = index {
                values[index] = Some(value);
            } else if self.reject_unknown_fields {
                return Err(DecodeError::Invalid {
                    path: self.path(),
                    reason: format!("unknown record field {}", key.render_key(input)),
                });
            }
        }
        self.stack.push(Frame::Record {
            table,
            values,
            next: 0,
            open: false,
        });
        Ok(())
    }

    /// Stage the next field and return its index; `None` closes the record.
    ///
    /// # Errors
    /// `Missing` for an absent member without `ACCEPT_ABSENT` or `SKIP`.
    pub fn record_next(&mut self) -> Result<Option<usize>, DecodeError> {
        let Some(Frame::Record {
            table,
            values,
            next,
            open: open @ false,
        }) = self.stack.last_mut()
        else {
            panic!("hew-codec: `record_next` outside a record or before its field was read");
        };
        let index = *next;
        let Some(member) = table.members().get(index) else {
            self.stack.pop();
            self.complete();
            return Ok(None);
        };
        *next += 1;
        let segment = Segment::Member(member.key());
        let value = match values[index].take() {
            Some(value) => value,
            None if member.has(Member::ACCEPT_ABSENT) || member.has(Member::SKIP) => Node::Null,
            None => {
                return Err(DecodeError::Missing {
                    path: format!("{}.{}", self.path(), member.key()),
                })
            }
        };
        *open = true;
        self.staged = Some(value);
        self.path.push(segment);
        Ok(Some(index))
    }

    /// Read a variant of `table` and return its index. A `PAYLOAD` variant
    /// stages its payload for the walk; `variant_end` closes it either way.
    ///
    /// # Errors
    /// `UnknownVariant` for a name or tag that matches nothing, `Type` for a
    /// value of the wrong form or a payload mismatch.
    pub fn variant(&mut self, table: Table<'t>) -> Result<usize, DecodeError> {
        let value = self.take();
        let (key, payload) = match value {
            Node::Map(entries) if entries.len() == 1 => {
                let mut entries = entries.into_iter();
                let (key, payload) = entries.next().unwrap_or((Node::Null, Node::Null));
                (key, Some(payload))
            }
            Node::Map(entries) => {
                return Err(self.type_error("map of one entry", format!("map of {}", entries.len())))
            }
            Node::Str(_) | Node::Int(_) => (value, None),
            other => return Err(self.mismatch("variant", &other)),
        };
        let Some(index) = table
            .members()
            .iter()
            .position(|member| self.is_key(&table, member, &key))
        else {
            // The hidden case owns one opaque byte string. Use the same
            // binary representation for all readers so equality and hashing
            // include both the unsigned tag and any payload, even null.
            if table.open
                && table.tagged
                && !self.format.is_text()
                && matches!(key, Node::Int(tag) if u64::try_from(tag).is_ok())
            {
                let input = self.input_str();
                let mut to_owned = |text: Text| text.into_string(input);
                let unknown = match payload {
                    Some(value) => Value::Map(vec![(
                        key.map_str(&mut to_owned),
                        value.map_str(&mut to_owned),
                    )]),
                    None => key.map_str(&mut to_owned),
                };
                self.staged = Some(Node::Bytes(crate::formats::write(Format::Cbor, &unknown)));
                self.path.push(Segment::Member("<unknown>"));
                self.stack.push(Frame::Variant { payload: true });
                return Ok(table.members().len());
            }
            let input = self.input_str();
            return Err(DecodeError::UnknownVariant {
                path: self.path(),
                name: match key {
                    Node::Str(name) => name.into_string(input),
                    other => other.render_key(input),
                },
            });
        };
        let member = &table.members()[index];
        match (member.has(Member::PAYLOAD), payload) {
            (true, Some(payload)) => {
                self.path.push(Segment::Member(member.key()));
                self.staged = Some(payload);
                self.stack.push(Frame::Variant { payload: true });
            }
            (false, None) => self.stack.push(Frame::Variant { payload: false }),
            (true, None) => {
                return Err(self.type_error(format!("{} with a payload", member.key()), key.kind()))
            }
            (false, Some(_)) => {
                return Err(self.type_error(format!("unit variant {}", member.key()), "map"))
            }
        }
        Ok(index)
    }

    /// # Errors
    /// Never.
    pub fn variant_end(&mut self) -> Result<(), DecodeError> {
        let Some(Frame::Variant { payload }) = self.stack.pop() else {
            panic!("hew-codec: `variant_end` without an open variant");
        };
        if payload {
            self.path.pop();
        }
        self.complete();
        Ok(())
    }
}
