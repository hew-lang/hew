//! Copy-on-write JSON value tree with inline short strings and shared subtrees.
//!
//! Short strings (<= 22 UTF-8 bytes) live inline in [`JsonStr`] with zero heap
//! allocations; longer strings share an `Arc<str>`. Parsed containers pack up
//! to 8 entries into single-allocation `Arc<[T]>` slices (`Frozen`) and spill
//! larger containers into `Arc<Vec<JsonValue>>` / `Arc<BTreeMap<JsonStr, JsonValue>>`
//! (`Owned`). Parsing and serialization delegate directly to `serde_json` via
//! `serde::Deserialize` and `serde::Serialize` so grammar, numbers, limits and
//! error messages stay identical to `serde_json::Value`.

use core::borrow::Borrow;
use core::cmp::Ordering;
use core::fmt;
use core::hash::{Hash, Hasher};
use std::collections::BTreeMap;
use std::io::Write;
use std::sync::Arc;

use serde::de::{self, Deserializer, MapAccess, SeqAccess, Visitor};
use serde::ser::{SerializeMap, SerializeSeq, Serializer};
use serde::{Deserialize, Serialize};

use crate::managed_tree::{HANDLE_BYTES, JSON_NODE_BYTES};

/// Maximum UTF-8 byte length stored inline in [`JsonStr`].
pub const INLINE_STR_CAP: usize = 22;

/// Short inline UTF-8 string (<= 22 bytes) or shared immutable `Arc<str>`.
#[derive(Clone)]
pub enum JsonStr {
    Inline { len: u8, buf: [u8; INLINE_STR_CAP] },
    Heap(Arc<str>),
}

const _: () = {
    assert!(core::mem::size_of::<JsonStr>() <= 24);
};

impl JsonStr {
    /// Construct a [`JsonStr`], storing short strings inline without allocating.
    #[inline]
    #[must_use]
    pub fn new(s: &str) -> Self {
        if s.len() <= INLINE_STR_CAP {
            let mut buf = [0u8; INLINE_STR_CAP];
            buf[..s.len()].copy_from_slice(s.as_bytes());
            #[expect(
                clippy::cast_possible_truncation,
                reason = "s.len() <= INLINE_STR_CAP (22) fits in u8"
            )]
            Self::Inline {
                len: s.len() as u8,
                buf,
            }
        } else {
            Self::Heap(Arc::from(s))
        }
    }

    /// Borrow the string's UTF-8 text.
    #[inline]
    #[must_use]
    pub fn as_str(&self) -> &str {
        match self {
            Self::Inline { len, buf } => {
                core::str::from_utf8(&buf[..usize::from(*len)]).expect("inline JsonStr is UTF-8")
            }
            Self::Heap(text) => text,
        }
    }

    /// Bytes charged inline to the containing handle or backing when inline.
    #[inline]
    #[must_use]
    pub fn inline_bytes(&self) -> u64 {
        match self {
            Self::Inline { len, .. } => u64::from(*len),
            Self::Heap(_) => 0,
        }
    }

    /// Backing identity and byte length when heap-allocated (`> 22` bytes).
    #[inline]
    #[must_use]
    pub fn heap_storage(&self) -> Option<(usize, u64)> {
        match self {
            Self::Inline { .. } => None,
            Self::Heap(arc) => Some((
                Arc::as_ptr(arc).cast::<()>() as usize,
                u64::try_from(arc.len()).ok()?,
            )),
        }
    }
}

impl From<&str> for JsonStr {
    #[inline]
    fn from(s: &str) -> Self {
        Self::new(s)
    }
}

impl fmt::Debug for JsonStr {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        fmt::Debug::fmt(self.as_str(), f)
    }
}

impl PartialEq for JsonStr {
    #[inline]
    fn eq(&self, other: &Self) -> bool {
        self.as_str() == other.as_str()
    }
}

impl Eq for JsonStr {}

impl PartialOrd for JsonStr {
    #[inline]
    fn partial_cmp(&self, other: &Self) -> Option<Ordering> {
        Some(self.cmp(other))
    }
}

impl Ord for JsonStr {
    #[inline]
    fn cmp(&self, other: &Self) -> Ordering {
        self.as_str().cmp(other.as_str())
    }
}

impl Hash for JsonStr {
    #[inline]
    fn hash<H: Hasher>(&self, state: &mut H) {
        self.as_str().hash(state);
    }
}

impl Borrow<str> for JsonStr {
    #[inline]
    fn borrow(&self) -> &str {
        self.as_str()
    }
}

impl Serialize for JsonStr {
    fn serialize<S: Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
        serializer.serialize_str(self.as_str())
    }
}

impl<'de> Deserialize<'de> for JsonStr {
    fn deserialize<D: Deserializer<'de>>(deserializer: D) -> Result<Self, D::Error> {
        struct JsonStrVisitor;
        impl Visitor<'_> for JsonStrVisitor {
            type Value = JsonStr;

            fn expecting(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
                f.write_str("a JSON string")
            }

            fn visit_str<E: de::Error>(self, value: &str) -> Result<Self::Value, E> {
                Ok(JsonStr::new(value))
            }

            fn visit_string<E: de::Error>(self, value: String) -> Result<Self::Value, E> {
                Ok(JsonStr::new(&value))
            }
        }
        deserializer.deserialize_str(JsonStrVisitor)
    }
}

/// Copy-on-write JSON array backing.
#[derive(Clone, Debug)]
pub enum JsonArray {
    Empty,
    /// Immutable array parsed from JSON (single allocation).
    Frozen(Arc<[JsonValue]>),
    /// Mutable array built via `array()` / `push`, COW-shared on clone/extract.
    Owned(Arc<Vec<JsonValue>>),
}

impl JsonArray {
    /// Borrow elements as a contiguous slice.
    #[inline]
    #[must_use]
    pub fn as_slice(&self) -> &[JsonValue] {
        match self {
            Self::Empty => &[],
            Self::Frozen(slice) => slice,
            Self::Owned(vec) => vec.as_slice(),
        }
    }

    /// Logical element capacity used for managed heap accounting.
    #[inline]
    #[must_use]
    pub fn capacity(&self) -> usize {
        match self {
            Self::Empty => 0,
            Self::Frozen(slice) => slice.len(),
            Self::Owned(vec) => vec.capacity(),
        }
    }

    /// Stable backing identity for managed heap DAG accounting.
    #[inline]
    #[must_use]
    pub fn backing_identity(&self) -> Option<usize> {
        match self {
            Self::Empty => None,
            Self::Frozen(arc) => Some(Arc::as_ptr(arc).cast::<()>() as usize),
            Self::Owned(arc) => Some(Arc::as_ptr(arc).cast::<()>() as usize),
        }
    }

    /// Whether this array has no other live owners (can mutate in place).
    #[inline]
    #[must_use]
    pub fn is_unique(&self) -> bool {
        match self {
            Self::Empty => true,
            Self::Frozen(arc) => Arc::strong_count(arc) == 1,
            Self::Owned(arc) => Arc::strong_count(arc) == 1,
        }
    }

    /// Shallow byte size charged to this array backing (slot capacity plus
    /// inline bytes of direct inline-string elements).
    #[must_use]
    pub fn shallow_bytes(&self) -> Option<u64> {
        let cap = u64::try_from(self.capacity()).ok()?;
        let mut total = cap.checked_mul(JSON_NODE_BYTES)?;
        for elem in self.as_slice() {
            if let JsonValue::String(s) = elem {
                total = total.checked_add(s.inline_bytes())?;
            }
        }
        Some(total)
    }

    /// Compute the canonical element capacity after one push, shared by both
    /// native checked edits and the sandbox bridge.
    #[must_use]
    pub fn next_capacity(&self, unique: bool) -> Option<usize> {
        match self {
            Self::Empty => Some(4),
            Self::Frozen(slice) => Some(slice.len().checked_mul(2)?.max(4)),
            Self::Owned(arc) if unique => {
                if arc.len() < arc.capacity() {
                    Some(arc.capacity())
                } else {
                    Some(arc.capacity().checked_mul(2)?.max(4))
                }
            }
            Self::Owned(arc) => {
                let needed = arc.len().checked_add(1)?;
                if needed > arc.capacity() {
                    Some(arc.capacity().checked_mul(2)?.max(4))
                } else {
                    Some(arc.capacity().max(4))
                }
            }
        }
    }

    /// Reconstruct a [`JsonArray`] with exact retained capacity or frozen state
    /// for the sandbox codec bridge. Returns `None` on capacity overflow.
    #[must_use]
    pub fn from_parts(items: Vec<JsonValue>, capacity: usize, frozen: bool) -> Option<Self> {
        if items.is_empty() && capacity == 0 {
            return Some(Self::Empty);
        }
        if frozen {
            return Some(Self::Frozen(Arc::from(items)));
        }
        let mut vec = Vec::new();
        vec.try_reserve_exact(capacity.max(items.len())).ok()?;
        vec.extend(items);
        Some(Self::Owned(Arc::new(vec)))
    }

    /// Append an element using the exact canonical capacity policy
    /// (`next_capacity`), returning `false` on capacity overflow.
    pub fn push_checked_capacity(&mut self, child: JsonValue, detach: bool) -> bool {
        let unique = !detach && self.is_unique();
        let Some(new_cap) = self.next_capacity(unique) else {
            return false;
        };
        match self {
            Self::Empty => {
                let mut vec = Vec::new();
                if vec.try_reserve_exact(new_cap).is_err() {
                    return false;
                }
                vec.push(child);
                *self = Self::Owned(Arc::new(vec));
            }
            Self::Frozen(slice) => {
                let mut vec = Vec::new();
                if vec.try_reserve_exact(new_cap).is_err() {
                    return false;
                }
                vec.extend(slice.iter().cloned());
                vec.push(child);
                *self = Self::Owned(Arc::new(vec));
            }
            Self::Owned(arc) if unique => {
                let vec = Arc::get_mut(arc).expect("unique owned JSON array");
                if vec.len() == vec.capacity() {
                    let mut replacement = Vec::new();
                    if replacement.try_reserve_exact(new_cap).is_err() {
                        return false;
                    }
                    replacement.append(vec);
                    *vec = replacement;
                }
                vec.push(child);
            }
            Self::Owned(arc) => {
                let mut vec = Vec::new();
                if vec.try_reserve_exact(new_cap).is_err() {
                    return false;
                }
                vec.extend(arc.iter().cloned());
                vec.push(child);
                *arc = Arc::new(vec);
            }
        }
        true
    }

    /// Append an element on the unbounded fast path, detaching only if shared.
    pub fn push_unbounded(&mut self, child: JsonValue) {
        match self {
            Self::Empty => {
                let mut vec = Vec::with_capacity(4);
                vec.push(child);
                *self = Self::Owned(Arc::new(vec));
            }
            Self::Frozen(slice) => {
                let mut vec = Vec::with_capacity(slice.len().saturating_mul(2).max(4));
                vec.extend(slice.iter().cloned());
                vec.push(child);
                *self = Self::Owned(Arc::new(vec));
            }
            Self::Owned(arc) => {
                if let Some(vec) = Arc::get_mut(arc) {
                    vec.push(child);
                } else {
                    let mut vec = Vec::with_capacity(arc.len().saturating_add(1).max(4));
                    vec.extend(arc.iter().cloned());
                    vec.push(child);
                    *arc = Arc::new(vec);
                }
            }
        }
    }
}

impl PartialEq for JsonArray {
    fn eq(&self, other: &Self) -> bool {
        match (self, other) {
            (Self::Frozen(a), Self::Frozen(b)) if Arc::ptr_eq(a, b) => true,
            (Self::Owned(a), Self::Owned(b)) if Arc::ptr_eq(a, b) => true,
            _ => self.as_slice() == other.as_slice(),
        }
    }
}

/// Copy-on-write JSON object backing (entries kept sorted by key).
#[derive(Clone, Debug)]
pub enum JsonObject {
    Empty,
    /// Immutable sorted key/value slice parsed from JSON (single allocation).
    Frozen(Arc<[(JsonStr, JsonValue)]>),
    /// Mutable sorted map built via `object()` / `set`, COW-shared on clone/extract.
    Owned(Arc<BTreeMap<JsonStr, JsonValue>>),
}

impl JsonObject {
    /// Number of key/value entries.
    #[inline]
    #[must_use]
    pub fn len(&self) -> usize {
        match self {
            Self::Empty => 0,
            Self::Frozen(entries) => entries.len(),
            Self::Owned(map) => map.len(),
        }
    }

    /// Whether the object has no entries.
    #[inline]
    #[must_use]
    pub fn is_empty(&self) -> bool {
        self.len() == 0
    }

    /// Look up a field by key.
    #[inline]
    #[must_use]
    pub fn get(&self, key: &str) -> Option<&JsonValue> {
        match self {
            Self::Empty => None,
            Self::Frozen(entries) => {
                if entries.len() <= 8 {
                    entries
                        .iter()
                        .find(|(k, _)| k.as_str() == key)
                        .map(|(_, v)| v)
                } else {
                    entries
                        .binary_search_by(|(k, _)| k.as_str().cmp(key))
                        .ok()
                        .map(|idx| &entries[idx].1)
                }
            }
            Self::Owned(map) => map.get(key),
        }
    }

    /// Iterate entries in sorted key order.
    #[must_use]
    pub fn iter(&self) -> JsonObjectIter<'_> {
        match self {
            Self::Empty => JsonObjectIter::Empty,
            Self::Frozen(entries) => JsonObjectIter::Frozen(entries.iter()),
            Self::Owned(map) => JsonObjectIter::Owned(map.iter()),
        }
    }

    /// Stable backing identity for managed heap DAG accounting.
    #[inline]
    #[must_use]
    pub fn backing_identity(&self) -> Option<usize> {
        match self {
            Self::Empty => None,
            Self::Frozen(arc) => Some(Arc::as_ptr(arc).cast::<()>() as usize),
            Self::Owned(arc) => Some(Arc::as_ptr(arc).cast::<()>() as usize),
        }
    }

    /// Whether this object has no other live owners (can mutate in place).
    #[inline]
    #[must_use]
    pub fn is_unique(&self) -> bool {
        match self {
            Self::Empty => true,
            Self::Frozen(arc) => Arc::strong_count(arc) == 1,
            Self::Owned(arc) => Arc::strong_count(arc) == 1,
        }
    }

    /// Shallow byte size charged to this object backing (entry overhead plus
    /// inline bytes of direct inline keys and inline-string values).
    #[must_use]
    pub fn shallow_bytes(&self) -> Option<u64> {
        let mut total = 0u64;
        for (k, v) in self {
            total = total
                .checked_add(HANDLE_BYTES + JSON_NODE_BYTES)?
                .checked_add(k.inline_bytes())?;
            if let JsonValue::String(s) = v {
                total = total.checked_add(s.inline_bytes())?;
            }
        }
        Some(total)
    }

    /// Reconstruct a [`JsonObject`] from sorted entries for the sandbox bridge.
    #[must_use]
    pub fn from_entries(entries: Vec<(JsonStr, JsonValue)>, frozen: bool) -> Self {
        if entries.is_empty() {
            return Self::Empty;
        }
        if frozen {
            Self::Frozen(Arc::from(entries))
        } else {
            Self::Owned(Arc::new(entries.into_iter().collect()))
        }
    }

    /// Insert or overwrite a key on the unbounded fast path, detaching only if shared.
    pub fn insert_unbounded(&mut self, key: &str, child: JsonValue) {
        match self {
            Self::Empty => {
                let mut map = BTreeMap::new();
                map.insert(JsonStr::new(key), child);
                *self = Self::Owned(Arc::new(map));
            }
            Self::Frozen(entries) => {
                let mut map: BTreeMap<JsonStr, JsonValue> = entries.iter().cloned().collect();
                if let Some(slot) = map.get_mut(key) {
                    *slot = child;
                } else {
                    map.insert(JsonStr::new(key), child);
                }
                *self = Self::Owned(Arc::new(map));
            }
            Self::Owned(arc) => {
                if let Some(map) = Arc::get_mut(arc) {
                    if let Some(slot) = map.get_mut(key) {
                        *slot = child;
                    } else {
                        map.insert(JsonStr::new(key), child);
                    }
                } else {
                    let mut map = (**arc).clone();
                    if let Some(slot) = map.get_mut(key) {
                        *slot = child;
                    } else {
                        map.insert(JsonStr::new(key), child);
                    }
                    *arc = Arc::new(map);
                }
            }
        }
    }
}

impl<'a> IntoIterator for &'a JsonObject {
    type Item = (&'a JsonStr, &'a JsonValue);
    type IntoIter = JsonObjectIter<'a>;

    fn into_iter(self) -> Self::IntoIter {
        self.iter()
    }
}

/// Iterator over sorted key/value entries of a [`JsonObject`].
#[derive(Debug)]
pub enum JsonObjectIter<'a> {
    Empty,
    Frozen(core::slice::Iter<'a, (JsonStr, JsonValue)>),
    Owned(std::collections::btree_map::Iter<'a, JsonStr, JsonValue>),
}

impl<'a> Iterator for JsonObjectIter<'a> {
    type Item = (&'a JsonStr, &'a JsonValue);

    #[inline]
    fn next(&mut self) -> Option<Self::Item> {
        match self {
            Self::Empty => None,
            Self::Frozen(iter) => iter.next().map(|(k, v)| (k, v)),
            Self::Owned(iter) => iter.next(),
        }
    }
}

impl PartialEq for JsonObject {
    fn eq(&self, other: &Self) -> bool {
        match (self, other) {
            (Self::Frozen(a), Self::Frozen(b)) if Arc::ptr_eq(a, b) => true,
            (Self::Owned(a), Self::Owned(b)) if Arc::ptr_eq(a, b) => true,
            _ => {
                if self.len() != other.len() {
                    return false;
                }
                self.iter()
                    .zip(other.iter())
                    .all(|((ak, av), (bk, bv))| ak == bk && av == bv)
            }
        }
    }
}

/// Copy-on-write JSON value with shared immutable subtrees.
#[derive(Clone, Debug, PartialEq)]
pub enum JsonValue {
    Null,
    Bool(bool),
    Number(serde_json::Number),
    String(JsonStr),
    Array(JsonArray),
    Object(JsonObject),
}

impl JsonValue {
    /// Return the boolean if this is a JSON boolean.
    #[inline]
    #[must_use]
    pub fn as_bool(&self) -> Option<bool> {
        match self {
            Self::Bool(b) => Some(*b),
            _ => None,
        }
    }

    /// Return the signed 64-bit integer if representable as `i64`.
    #[inline]
    #[must_use]
    pub fn as_i64(&self) -> Option<i64> {
        match self {
            Self::Number(n) => n.as_i64(),
            _ => None,
        }
    }

    /// Return the unsigned 64-bit integer if representable as `u64`.
    #[inline]
    #[must_use]
    pub fn as_u64(&self) -> Option<u64> {
        match self {
            Self::Number(n) => n.as_u64(),
            _ => None,
        }
    }

    /// Return the floating-point value if this is a JSON number.
    #[inline]
    #[must_use]
    pub fn as_f64(&self) -> Option<f64> {
        match self {
            Self::Number(n) => n.as_f64(),
            _ => None,
        }
    }

    /// Borrow string contents if this is a JSON string.
    #[inline]
    #[must_use]
    pub fn as_str(&self) -> Option<&str> {
        match self {
            Self::String(s) => Some(s.as_str()),
            _ => None,
        }
    }

    /// Borrow array elements as a slice if this is a JSON array.
    #[inline]
    #[must_use]
    pub fn as_array(&self) -> Option<&[JsonValue]> {
        match self {
            Self::Array(arr) => Some(arr.as_slice()),
            _ => None,
        }
    }

    /// Borrow object backing if this is a JSON object.
    #[inline]
    #[must_use]
    pub fn as_object(&self) -> Option<&JsonObject> {
        match self {
            Self::Object(obj) => Some(obj),
            _ => None,
        }
    }

    /// Look up an object field by key.
    #[inline]
    #[must_use]
    pub fn get(&self, key: &str) -> Option<&Self> {
        self.as_object().and_then(|obj| obj.get(key))
    }

    /// Bytes charged directly on the outer handle itself (canonical node width
    /// plus inline string payload when the root itself is an inline string).
    #[inline]
    #[must_use]
    pub fn handle_self_bytes(&self) -> Option<u64> {
        match self {
            Self::String(s) => JSON_NODE_BYTES.checked_add(s.inline_bytes()),
            _ => Some(JSON_NODE_BYTES),
        }
    }
}

impl From<i64> for JsonValue {
    fn from(v: i64) -> Self {
        Self::Number(serde_json::Number::from(v))
    }
}

impl From<u64> for JsonValue {
    fn from(v: u64) -> Self {
        Self::Number(serde_json::Number::from(v))
    }
}

impl Serialize for JsonValue {
    fn serialize<S: Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
        match self {
            Self::Null => serializer.serialize_unit(),
            Self::Bool(b) => serializer.serialize_bool(*b),
            Self::Number(n) => n.serialize(serializer),
            Self::String(s) => serializer.serialize_str(s.as_str()),
            Self::Array(arr) => {
                let slice = arr.as_slice();
                let mut seq = serializer.serialize_seq(Some(slice.len()))?;
                for elem in slice {
                    seq.serialize_element(elem)?;
                }
                seq.end()
            }
            Self::Object(obj) => {
                let mut map = serializer.serialize_map(Some(obj.len()))?;
                for (k, v) in obj {
                    map.serialize_entry(k, v)?;
                }
                map.end()
            }
        }
    }
}

const STACK_FAST_CAP: usize = 8;

struct JsonValueVisitor;

impl<'de> Visitor<'de> for JsonValueVisitor {
    type Value = JsonValue;

    fn expecting(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str("any valid JSON value")
    }

    fn visit_bool<E: de::Error>(self, v: bool) -> Result<Self::Value, E> {
        Ok(JsonValue::Bool(v))
    }

    fn visit_i64<E: de::Error>(self, v: i64) -> Result<Self::Value, E> {
        Ok(JsonValue::Number(serde_json::Number::from(v)))
    }

    fn visit_u64<E: de::Error>(self, v: u64) -> Result<Self::Value, E> {
        Ok(JsonValue::Number(serde_json::Number::from(v)))
    }

    fn visit_f64<E: de::Error>(self, v: f64) -> Result<Self::Value, E> {
        serde_json::Number::from_f64(v)
            .map(JsonValue::Number)
            .ok_or_else(|| de::Error::custom("number out of range"))
    }

    fn visit_str<E: de::Error>(self, v: &str) -> Result<Self::Value, E> {
        Ok(JsonValue::String(JsonStr::new(v)))
    }

    fn visit_string<E: de::Error>(self, v: String) -> Result<Self::Value, E> {
        Ok(JsonValue::String(JsonStr::new(&v)))
    }

    fn visit_none<E: de::Error>(self) -> Result<Self::Value, E> {
        Ok(JsonValue::Null)
    }

    fn visit_unit<E: de::Error>(self) -> Result<Self::Value, E> {
        Ok(JsonValue::Null)
    }

    fn visit_seq<A: SeqAccess<'de>>(self, mut seq: A) -> Result<Self::Value, A::Error> {
        let mut stack: [Option<JsonValue>; STACK_FAST_CAP] = [const { None }; STACK_FAST_CAP];
        let mut count = 0usize;
        let mut spilled: Option<Vec<JsonValue>> = None;

        while let Some(elem) = seq.next_element::<JsonValue>()? {
            if let Some(vec) = &mut spilled {
                vec.push(elem);
            } else if count < STACK_FAST_CAP {
                stack[count] = Some(elem);
                count += 1;
            } else {
                let mut vec = Vec::with_capacity(STACK_FAST_CAP * 2);
                for slot in &mut stack {
                    vec.push(slot.take().expect("filled stack slot"));
                }
                vec.push(elem);
                spilled = Some(vec);
            }
        }

        if let Some(vec) = spilled {
            Ok(JsonValue::Array(JsonArray::Owned(Arc::new(vec))))
        } else if count == 0 {
            Ok(JsonValue::Array(JsonArray::Empty))
        } else {
            let slice: Arc<[JsonValue]> = stack
                .into_iter()
                .take(count)
                .map(|slot| slot.expect("filled stack slot"))
                .collect();
            Ok(JsonValue::Array(JsonArray::Frozen(slice)))
        }
    }

    fn visit_map<A: MapAccess<'de>>(self, mut map: A) -> Result<Self::Value, A::Error> {
        let mut stack: [Option<(JsonStr, JsonValue)>; STACK_FAST_CAP] =
            [const { None }; STACK_FAST_CAP];
        let mut count = 0usize;
        let mut spilled: Option<BTreeMap<JsonStr, JsonValue>> = None;

        while let Some((key, value)) = map.next_entry::<JsonStr, JsonValue>()? {
            if let Some(tree) = &mut spilled {
                tree.insert(key, value);
            } else if let Some(existing) = stack[..count]
                .iter_mut()
                .find(|entry| entry.as_ref().is_some_and(|(k, _)| *k == key))
            {
                // Duplicate JSON key: last value wins, matching serde_json::Map.
                existing.as_mut().expect("matched entry").1 = value;
            } else if count < STACK_FAST_CAP {
                stack[count] = Some((key, value));
                count += 1;
            } else {
                let mut tree = BTreeMap::new();
                for slot in &mut stack {
                    let (k, v) = slot.take().expect("filled stack slot");
                    tree.insert(k, v);
                }
                tree.insert(key, value);
                spilled = Some(tree);
            }
        }

        if let Some(tree) = spilled {
            Ok(JsonValue::Object(JsonObject::Owned(Arc::new(tree))))
        } else if count == 0 {
            Ok(JsonValue::Object(JsonObject::Empty))
        } else {
            // Keep frozen entries sorted by key to match BTreeMap order and
            // enable binary search on lookup.
            stack[..count].sort_unstable_by(|a, b| {
                a.as_ref()
                    .expect("filled slot")
                    .0
                    .cmp(&b.as_ref().expect("filled slot").0)
            });
            let entries: Arc<[(JsonStr, JsonValue)]> = stack
                .into_iter()
                .take(count)
                .map(|slot| slot.expect("filled stack slot"))
                .collect();
            Ok(JsonValue::Object(JsonObject::Frozen(entries)))
        }
    }
}

impl<'de> Deserialize<'de> for JsonValue {
    fn deserialize<D: Deserializer<'de>>(deserializer: D) -> Result<Self, D::Error> {
        deserializer.deserialize_any(JsonValueVisitor)
    }
}

/// Parse a JSON document through `serde_json` directly into [`JsonValue`].
///
/// # Errors
///
/// Returns `serde_json`'s diagnostic unmodified.
pub fn parse(input: &str) -> Result<JsonValue, serde_json::Error> {
    serde_json::from_str(input)
}

const STACK_SERIALIZE_CAP: usize = 512;

#[expect(
    clippy::large_enum_variant,
    reason = "stack-local serialize buffer avoids heap allocation for small JSON documents"
)]
enum SerializeSink {
    Stack {
        buf: [u8; STACK_SERIALIZE_CAP],
        len: usize,
    },
    Heap(Vec<u8>),
}

impl SerializeSink {
    fn new() -> Self {
        Self::Stack {
            buf: [0u8; STACK_SERIALIZE_CAP],
            len: 0,
        }
    }

    #[inline]
    fn as_bytes(&self) -> &[u8] {
        match self {
            Self::Stack { buf, len } => &buf[..*len],
            Self::Heap(vec) => vec.as_slice(),
        }
    }
}

impl Write for SerializeSink {
    fn write(&mut self, bytes: &[u8]) -> std::io::Result<usize> {
        match self {
            Self::Stack { buf, len } if *len + bytes.len() <= STACK_SERIALIZE_CAP => {
                buf[*len..*len + bytes.len()].copy_from_slice(bytes);
                *len += bytes.len();
            }
            Self::Stack { buf, len } => {
                let cap = (*len + bytes.len()).max(STACK_SERIALIZE_CAP * 2);
                let mut vec = Vec::with_capacity(cap);
                vec.extend_from_slice(&buf[..*len]);
                vec.extend_from_slice(bytes);
                *self = Self::Heap(vec);
            }
            Self::Heap(vec) => vec.extend_from_slice(bytes),
        }
        Ok(bytes.len())
    }

    fn flush(&mut self) -> std::io::Result<()> {
        Ok(())
    }
}

/// Serialize a [`JsonValue`] through `serde_json::to_writer` into a stack-first
/// buffer and pass the UTF-8 text to `f`.
///
/// # Errors
///
/// Returns `serde_json`'s serialization error if formatting fails.
pub fn stringify_with<R>(
    value: &JsonValue,
    f: impl FnOnce(&str) -> R,
) -> Result<R, serde_json::Error> {
    let mut sink = SerializeSink::new();
    serde_json::to_writer(&mut sink, value)?;
    let json = core::str::from_utf8(sink.as_bytes()).expect("serde_json emits valid UTF-8");
    Ok(f(json))
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::MAX_DEPTH;

    use core::fmt::Write as _;

    fn make_array(n: usize) -> String {
        let mut s = String::from("[");
        for i in 0..n {
            if i > 0 {
                s.push(',');
            }
            let _ = write!(s, "{i}");
        }
        s.push(']');
        s
    }

    fn make_object(n: usize) -> String {
        let mut s = String::from("{");
        for i in 0..n {
            if i > 0 {
                s.push(',');
            }
            // Reverse keys so sorting is exercised across both Frozen and Owned paths.
            let key_num = n - i;
            let _ = write!(s, "\"k{key_num:02}\":{i}");
        }
        s.push('}');
        s
    }

    #[test]
    fn json_value_matches_serde_json_value_across_corpus_and_boundaries() {
        let valid_cases = vec![
            "null".to_owned(),
            "true".to_owned(),
            "false".to_owned(),
            // Escapes and surrogate pairs (including NUL, control chars, BMP, supplementary).
            r#""\"\\\/\b\f\n\r\t\u0000\u001f\u00e9\uD83D\uDE00""#.to_owned(),
            // Negative zero and float/int edges.
            "-0".to_owned(),
            "-0.0".to_owned(),
            "0.0".to_owned(),
            "-9223372036854775808".to_owned(),
            "9223372036854775807".to_owned(),
            "9223372036854775808".to_owned(),
            "18446744073709551615".to_owned(),
            "18446744073709551616".to_owned(),
            "1.0".to_owned(),
            "1.25".to_owned(),
            "1e308".to_owned(),
            "1.7976931348623157e308".to_owned(),
            // Duplicate keys (both <= 8 and > 8 entries).
            r#"{"z":1,"a":2,"z":3}"#.to_owned(),
            r#"{"k0":0,"k1":1,"k2":2,"k3":3,"k4":4,"k5":5,"k6":6,"k7":7,"k8":8,"k3":33,"k0":99}"#
                .to_owned(),
            // Exact STACK_FAST_CAP boundary (8), spill (9), and larger (20).
            make_array(8),
            make_array(9),
            make_array(20),
            make_object(8),
            make_object(9),
            make_object(20),
            // Exact nesting limit (MAX_DEPTH = 127).
            format!("{}1{}", "[".repeat(MAX_DEPTH), "]".repeat(MAX_DEPTH)),
            format!("{}1{}", "{\"a\":".repeat(MAX_DEPTH), "}".repeat(MAX_DEPTH)),
        ];

        for doc in &valid_cases {
            let expected: serde_json::Value =
                serde_json::from_str(doc).unwrap_or_else(|e| panic!("serde failed on {doc}: {e}"));
            let actual = parse(doc).unwrap_or_else(|e| panic!("JsonValue failed on {doc}: {e}"));

            let expected_text = serde_json::to_string(&expected).expect("serde stringify");
            let actual_text = stringify_with(&actual, str::to_owned).expect("JsonValue stringify");
            assert_eq!(
                actual_text, expected_text,
                "serialized text mismatch for {doc}"
            );

            let reparsed = parse(&actual_text).expect("reparse JsonValue");
            assert_eq!(reparsed, actual, "roundtrip equality mismatch for {doc}");
        }

        // Cross-value equality rules match serde_json::Value: -0.0 == 0.0, 1 != 1.0.
        assert_eq!(parse("-0.0").unwrap(), parse("0.0").unwrap());
        assert_eq!(parse("-0").unwrap(), parse("0.0").unwrap());
        assert_ne!(parse("1").unwrap(), parse("1.0").unwrap());

        let invalid_cases = vec![
            String::new(),
            r#""\uD800""#.to_owned(),
            r#""\uDC00""#.to_owned(),
            r#""\uD83D\u0041""#.to_owned(),
            "1e9999".to_owned(),
            "01".to_owned(),
            r#"{"a":1,}"#.to_owned(),
            "true trailing".to_owned(),
            format!(
                "{}1{}",
                "[".repeat(MAX_DEPTH + 1),
                "]".repeat(MAX_DEPTH + 1)
            ),
            format!(
                "{}1{}",
                "{\"a\":".repeat(MAX_DEPTH + 1),
                "}".repeat(MAX_DEPTH + 1)
            ),
        ];

        for doc in &invalid_cases {
            let expected_err = serde_json::from_str::<serde_json::Value>(doc)
                .expect_err("serde must reject invalid doc")
                .to_string();
            let actual_err = parse(doc)
                .expect_err("JsonValue must reject invalid doc")
                .to_string();
            assert_eq!(actual_err, expected_err, "error text mismatch for {doc:?}");
        }
    }
}
