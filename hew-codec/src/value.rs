//! The in-memory document tree shared by every format.

use core::cmp::Ordering;
use core::fmt;
use std::borrow::Cow;
use std::sync::Arc;

use serde::de::{self, DeserializeSeed, MapAccess, SeqAccess, Visitor};
use serde::ser::{SerializeMap, SerializeSeq};

use crate::MAX_DEPTH;

/// A parsed or about-to-be-written document. Map entries keep their input
/// order; the sink orders them canonically before writing.
#[derive(Debug, Clone, PartialEq)]
pub enum Value<S = String> {
    Null,
    Bool(bool),
    Int(i128),
    Float(f64),
    Str(S),
    Bytes(Vec<u8>),
    Seq(Vec<Value<S>>),
    Map(Vec<(Value<S>, Value<S>)>),
}

/// String storage inside a parsed [`Node`]: a byte span into the `Source`'s
/// owned UTF-8 input when unescaped, or an owned `String` when unescaping or
/// another format produced it.
#[derive(Debug, Clone)]
pub(crate) enum Text {
    Span(usize, usize),
    Owned(String),
}

impl Text {
    pub(crate) fn as_str<'a>(&'a self, input: &'a str) -> &'a str {
        match self {
            Self::Span(start, end) => &input[*start..*end],
            Self::Owned(text) => text.as_str(),
        }
    }

    pub(crate) fn into_string(self, input: &str) -> String {
        match self {
            Self::Span(start, end) => input[start..end].to_owned(),
            Self::Owned(text) => text,
        }
    }
}

/// Internal decode tree shared across formats. Keeps JSON strings borrowed from
/// `Source`'s owned input buffer without exposing lifetimes across FFI.
pub(crate) type Node = Value<Text>;

impl<S> Value<S> {
    /// Transform every string leaf while preserving structure.
    pub(crate) fn map_str<T>(self, f: &mut impl FnMut(S) -> T) -> Value<T> {
        match self {
            Self::Null => Value::Null,
            Self::Bool(v) => Value::Bool(v),
            Self::Int(v) => Value::Int(v),
            Self::Float(v) => Value::Float(v),
            Self::Str(v) => Value::Str(f(v)),
            Self::Bytes(v) => Value::Bytes(v),
            Self::Seq(items) => Value::Seq(items.into_iter().map(|i| i.map_str(f)).collect()),
            Self::Map(entries) => Value::Map(
                entries
                    .into_iter()
                    .map(|(k, v)| (k.map_str(f), v.map_str(f)))
                    .collect(),
            ),
        }
    }

    /// The kind name used in `Type` errors.
    #[must_use]
    pub fn kind(&self) -> &'static str {
        match self {
            Self::Null => "null",
            Self::Bool(_) => "bool",
            Self::Int(_) => "integer",
            Self::Float(_) => "float",
            Self::Str(_) => "string",
            Self::Bytes(_) => "bytes",
            Self::Seq(_) => "sequence",
            Self::Map(_) => "map",
        }
    }

    fn rank(&self) -> u8 {
        match self {
            Self::Null => 0,
            Self::Bool(_) => 1,
            Self::Int(_) => 2,
            Self::Float(_) => 3,
            Self::Str(_) => 4,
            Self::Bytes(_) => 5,
            Self::Seq(_) => 6,
            Self::Map(_) => 7,
        }
    }
}

impl Node {
    /// The form in which keys compare. Only a collection can hold a map whose
    /// entries need ordering, so a scalar key is compared in place.
    fn comparison_key(&self, input: &str) -> Cow<'_, Self> {
        if matches!(self, Self::Seq(_) | Self::Map(_)) {
            let mut normalized = self.clone();
            normalized.normalize_key(input);
            Cow::Owned(normalized)
        } else {
            Cow::Borrowed(self)
        }
    }

    /// Normalize a comparison copy bottom-up, so sorting never recursively
    /// sorts the same child maps again. The parsed document keeps input order.
    fn normalize_key(&mut self, input: &str) {
        match self {
            Self::Seq(items) => {
                for item in items {
                    item.normalize_key(input);
                }
            }
            Self::Map(entries) => {
                for (key, value) in entries.iter_mut() {
                    key.normalize_key(input);
                    value.normalize_key(input);
                }
                entries.sort_by(|(ak, av), (bk, bv)| {
                    ak.total_cmp(bk, input)
                        .then_with(|| av.total_cmp(bv, input))
                });
            }
            _ => {}
        }
    }

    /// A total order over normalized values, used to find duplicate keys.
    pub(crate) fn total_cmp(&self, other: &Self, input: &str) -> Ordering {
        match (self, other) {
            (Self::Bool(a), Self::Bool(b)) => a.cmp(b),
            (Self::Int(a), Self::Int(b)) => a.cmp(b),
            (Self::Float(a), Self::Float(b)) => a.total_cmp(b),
            (Self::Str(a), Self::Str(b)) => a.as_str(input).cmp(b.as_str(input)),
            (Self::Bytes(a), Self::Bytes(b)) => a.cmp(b),
            (Self::Seq(a), Self::Seq(b)) => {
                cmp_iter(a.iter(), b.iter(), |x, y| x.total_cmp(y, input))
            }
            (Self::Map(a), Self::Map(b)) => cmp_iter(a.iter(), b.iter(), |(ak, av), (bk, bv)| {
                ak.total_cmp(bk, input)
                    .then_with(|| av.total_cmp(bv, input))
            }),
            _ => self.rank().cmp(&other.rank()),
        }
    }

    /// Equality for non-collection keys, matching `total_cmp(...) == Equal`.
    fn scalar_eq(&self, other: &Self, input: &str) -> bool {
        match (self, other) {
            (Self::Null, Self::Null) => true,
            (Self::Bool(a), Self::Bool(b)) => a == b,
            (Self::Int(a), Self::Int(b)) => a == b,
            (Self::Float(a), Self::Float(b)) => a.to_bits() == b.to_bits(),
            (Self::Str(a), Self::Str(b)) => a.as_str(input) == b.as_str(input),
            (Self::Bytes(a), Self::Bytes(b)) => a == b,
            _ => false,
        }
    }

    /// Short rendering of a key for paths and messages.
    pub(crate) fn render_key(&self, input: &str) -> String {
        Label::new(self).render(input)
    }
}

/// What a key or element needs to be named in a path or message after its
/// value has moved on.
#[derive(Debug, Clone)]
pub(crate) enum Label {
    Span(usize, usize),
    Owned(Arc<str>),
    Int(i128),
    Bool(bool),
    Kind(&'static str),
}

impl Label {
    pub(crate) fn new(value: &Node) -> Self {
        match value {
            Node::Str(Text::Span(start, end)) => Self::Span(*start, *end),
            Node::Str(Text::Owned(text)) => Self::Owned(text.as_str().into()),
            Node::Int(value) => Self::Int(*value),
            Node::Bool(value) => Self::Bool(*value),
            other => Self::Kind(other.kind()),
        }
    }

    pub(crate) fn write_to(&self, formatter: &mut fmt::Formatter<'_>, input: &str) -> fmt::Result {
        match self {
            Self::Span(start, end) => write!(formatter, "{:?}", &input[*start..*end]),
            Self::Owned(text) => write!(formatter, "{text:?}"),
            Self::Int(value) => write!(formatter, "{value}"),
            Self::Bool(value) => write!(formatter, "{value}"),
            Self::Kind(kind) => formatter.write_str(kind),
        }
    }

    pub(crate) fn render(&self, input: &str) -> String {
        struct DisplayLabel<'a>(&'a Label, &'a str);
        impl fmt::Display for DisplayLabel<'_> {
            fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
                self.0.write_to(formatter, self.1)
            }
        }
        DisplayLabel(self, input).to_string()
    }
}

fn cmp_iter<T>(
    mut a: impl Iterator<Item = T>,
    mut b: impl Iterator<Item = T>,
    cmp: impl Fn(&T, &T) -> Ordering,
) -> Ordering {
    loop {
        match (a.next(), b.next()) {
            (Some(x), Some(y)) => match cmp(&x, &y) {
                Ordering::Equal => {}
                other => return other,
            },
            (None, None) => return Ordering::Equal,
            (None, Some(_)) => return Ordering::Less,
            (Some(_), None) => return Ordering::Greater,
        }
    }
}

const SMALL_DUPLICATE_LIMIT: usize = 16;

/// Entry indices `(first, second)` of the smallest key that occurs twice in
/// `entries`, if any. Small maps with only scalar keys prove uniqueness in
/// place without heap allocation, and fall through to sorting if a duplicate
/// exists so the reported key and offset match large maps.
pub(crate) fn duplicate_key(entries: &[(Node, Node)], input: &str) -> Option<(usize, usize)> {
    if entries.len() < 2 {
        return None;
    }
    if entries.len() <= SMALL_DUPLICATE_LIMIT
        && entries
            .iter()
            .all(|(key, _)| !matches!(key, Value::Seq(_) | Value::Map(_)))
    {
        let mut has_dup = false;
        'scan: for i in 1..entries.len() {
            for j in 0..i {
                if entries[j].0.scalar_eq(&entries[i].0, input) {
                    has_dup = true;
                    break 'scan;
                }
            }
        }
        if !has_dup {
            return None;
        }
    }
    let mut order: Vec<_> = entries
        .iter()
        .enumerate()
        .map(|(index, (key, _))| (index, key.comparison_key(input)))
        .collect();
    order.sort_by(|(ai, a), (bi, b)| a.total_cmp(b, input).then_with(|| ai.cmp(bi)));
    order
        .windows(2)
        .find(|pair| pair[0].1.total_cmp(&pair[1].1, input) == Ordering::Equal)
        .map(|pair| (pair[0].0, pair[1].0))
}

impl serde::Serialize for Value {
    fn serialize<S: serde::Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
        match self {
            Self::Null => serializer.serialize_unit(),
            Self::Bool(value) => serializer.serialize_bool(*value),
            Self::Int(value) => {
                if let Ok(small) = i64::try_from(*value) {
                    serializer.serialize_i64(small)
                } else if let Ok(unsigned) = u64::try_from(*value) {
                    serializer.serialize_u64(unsigned)
                } else {
                    serializer.serialize_i128(*value)
                }
            }
            Self::Float(value) => serializer.serialize_f64(*value),
            Self::Str(value) => serializer.serialize_str(value),
            Self::Bytes(value) => serializer.serialize_bytes(value),
            Self::Seq(items) => {
                let mut seq = serializer.serialize_seq(Some(items.len()))?;
                for item in items {
                    seq.serialize_element(item)?;
                }
                seq.end()
            }
            Self::Map(entries) => {
                let mut map = serializer.serialize_map(Some(entries.len()))?;
                for (key, value) in entries {
                    map.serialize_entry(key, value)?;
                }
                map.end()
            }
        }
    }
}

/// Deserializes one value from a serde-based parser, refusing duplicate keys
/// and nesting deeper than [`MAX_DEPTH`]. `depth` counts enclosing containers.
#[derive(Clone, Copy)]
pub(crate) struct ValueSeed {
    pub depth: usize,
}

impl ValueSeed {
    fn enter<E: de::Error>(self) -> Result<Self, E> {
        if self.depth >= MAX_DEPTH {
            return Err(E::custom(format_args!(
                "nesting exceeds the limit of {MAX_DEPTH}"
            )));
        }
        Ok(Self {
            depth: self.depth + 1,
        })
    }
}

impl<'de> DeserializeSeed<'de> for ValueSeed {
    type Value = Node;

    fn deserialize<D: de::Deserializer<'de>>(self, deserializer: D) -> Result<Node, D::Error> {
        deserializer.deserialize_any(self)
    }
}

impl<'de> Visitor<'de> for ValueSeed {
    type Value = Node;

    fn expecting(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        formatter.write_str("a data value")
    }

    fn visit_unit<E>(self) -> Result<Node, E> {
        Ok(Node::Null)
    }

    fn visit_none<E>(self) -> Result<Node, E> {
        Ok(Node::Null)
    }

    fn visit_some<D: de::Deserializer<'de>>(self, deserializer: D) -> Result<Node, D::Error> {
        self.deserialize(deserializer)
    }

    fn visit_newtype_struct<D: de::Deserializer<'de>>(
        self,
        deserializer: D,
    ) -> Result<Node, D::Error> {
        self.deserialize(deserializer)
    }

    fn visit_bool<E>(self, value: bool) -> Result<Node, E> {
        Ok(Node::Bool(value))
    }

    fn visit_i64<E>(self, value: i64) -> Result<Node, E> {
        Ok(Node::Int(value.into()))
    }

    fn visit_u64<E>(self, value: u64) -> Result<Node, E> {
        Ok(Node::Int(value.into()))
    }

    fn visit_i128<E>(self, value: i128) -> Result<Node, E> {
        Ok(Node::Int(value))
    }

    fn visit_u128<E: de::Error>(self, value: u128) -> Result<Node, E> {
        i128::try_from(value)
            .map(Node::Int)
            .map_err(|_| E::custom("integer exceeds 128 bits"))
    }

    fn visit_f64<E>(self, value: f64) -> Result<Node, E> {
        Ok(Node::Float(value))
    }

    fn visit_char<E>(self, value: char) -> Result<Node, E> {
        Ok(Node::Str(Text::Owned(value.to_string())))
    }

    fn visit_str<E>(self, value: &str) -> Result<Node, E> {
        Ok(Node::Str(Text::Owned(value.to_owned())))
    }

    fn visit_string<E>(self, value: String) -> Result<Node, E> {
        Ok(Node::Str(Text::Owned(value)))
    }

    fn visit_bytes<E>(self, value: &[u8]) -> Result<Node, E> {
        Ok(Node::Bytes(value.to_vec()))
    }

    fn visit_byte_buf<E>(self, value: Vec<u8>) -> Result<Node, E> {
        Ok(Node::Bytes(value))
    }

    fn visit_seq<A: SeqAccess<'de>>(self, mut seq: A) -> Result<Node, A::Error> {
        let inner = self.enter()?;
        // The size hint is the length the input declares, not what it holds:
        // reserving from it lets a few header bytes per nesting level claim
        // megabytes. Growth stays proportional to the elements actually read.
        let mut items = Vec::new();
        while let Some(item) = seq.next_element_seed(inner)? {
            items.push(item);
        }
        Ok(Node::Seq(items))
    }

    fn visit_map<A: MapAccess<'de>>(self, mut map: A) -> Result<Node, A::Error> {
        let inner = self.enter()?;
        let mut entries = Vec::new();
        while let Some(key) = map.next_key_seed(inner)? {
            let value = map.next_value_seed(inner)?;
            entries.push((key, value));
        }
        if let Some((first, _)) = duplicate_key(&entries, "") {
            return Err(de::Error::custom(format_args!(
                "duplicate key {}",
                entries[first].0.render_key("")
            )));
        }
        Ok(Node::Map(entries))
    }
}
