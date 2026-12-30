//! Copy-on-write JSON value tree with inline short strings, shared subtrees,
//! and O(1) cached logical payload sizes matching `serde_json::Value`.
//!
//! Short strings (<= 22 UTF-8 bytes) live inline in [`JsonStr`] with zero heap
//! allocations; longer strings share an `Arc<str>`. Non-empty containers share
//! `Arc` backings and detach on mutation only when shared or compact. Each
//! container caches both its actual logical descendant bytes (including array
//! slot capacity) and its compact logical descendant bytes (capacity == len),
//! so logical handle accounting stays O(1) and byte-identical to
//! `serde_json::Value`.

use core::borrow::Borrow;
use core::cmp::Ordering;
use core::fmt;
use core::hash::{Hash, Hasher};
use std::collections::BTreeMap;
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

    /// UTF-8 byte length.
    #[inline]
    #[must_use]
    pub fn len(&self) -> usize {
        match self {
            Self::Inline { len, .. } => usize::from(*len),
            Self::Heap(text) => text.len(),
        }
    }

    /// Whether the string is empty.
    #[inline]
    #[must_use]
    pub fn is_empty(&self) -> bool {
        self.len() == 0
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

fn slot_bytes(count: usize, width: u64) -> Option<u64> {
    u64::try_from(count).ok()?.checked_mul(width)
}

fn entry_overhead(key_len: usize) -> Option<u64> {
    u64::try_from(key_len)
        .ok()?
        .checked_add(HANDLE_BYTES + JSON_NODE_BYTES)
}

#[derive(Debug)]
struct ArrayBacking {
    items: Vec<JsonValue>,
    /// Logical descendant bytes using `logical_cap` and each child's `actual_desc`.
    /// `None` denotes u64 overflow (permitted in unbounded actors, refused in bounded ones).
    actual_desc: Option<u64>,
    /// Logical descendant bytes assuming every array in this subtree is compact (`cap == len`).
    compact_desc: Option<u64>,
    /// Logical element capacity matching `serde_json::Value::Array`'s `Vec::capacity()`.
    logical_cap: usize,
}

/// Planned array push result: new logical payload size and cached backing metadata.
#[derive(Debug, Clone, Copy)]
pub struct PushPlan {
    new_cap: usize,
    new_actual_desc: Option<u64>,
    new_compact_desc: Option<u64>,
    planned_payload: Option<u64>,
}

impl PushPlan {
    /// Complete logical payload size of the array handle after this push (`None` on u64 overflow).
    #[inline]
    #[must_use]
    pub fn planned_payload(&self) -> Option<u64> {
        self.planned_payload
    }
}

/// Copy-on-write JSON array backing with O(1) cached logical payload sizes.
#[derive(Clone, Debug)]
pub struct JsonArray(JsonArrayRepr);

#[derive(Clone, Debug)]
enum JsonArrayRepr {
    Empty,
    /// Non-compact view: logical capacity is `backing.logical_cap`, descendants use `actual_desc`.
    Owned(Arc<ArrayBacking>),
    /// Compact view (produced by clone/extract): logical capacity equals `len`,
    /// and all descendants are logically compact (`compact_desc`).
    Compact(Arc<ArrayBacking>),
}

impl JsonArray {
    /// An empty JSON array with zero heap allocation.
    #[inline]
    #[must_use]
    pub const fn empty() -> Self {
        Self(JsonArrayRepr::Empty)
    }

    /// Construct a [`JsonArray`] from a finished `Vec` and its logical capacity.
    #[must_use]
    pub fn from_vec(items: Vec<JsonValue>, logical_cap: usize) -> Self {
        if items.is_empty() && logical_cap == 0 {
            return Self(JsonArrayRepr::Empty);
        }
        let cap = logical_cap.max(items.len());
        let mut actual_desc = slot_bytes(cap, JSON_NODE_BYTES);
        let mut compact_desc = slot_bytes(items.len(), JSON_NODE_BYTES);
        for item in &items {
            actual_desc =
                actual_desc.and_then(|acc| acc.checked_add(item.descendants_bytes(false)?));
            compact_desc =
                compact_desc.and_then(|acc| acc.checked_add(item.descendants_bytes(true)?));
        }
        Self(JsonArrayRepr::Owned(Arc::new(ArrayBacking {
            items,
            actual_desc,
            compact_desc,
            logical_cap: cap,
        })))
    }

    /// Construct a compact [`JsonArray`] whose logical capacity equals `items.len()`.
    #[must_use]
    pub fn from_compact_vec(items: Vec<JsonValue>) -> Self {
        let len = items.len();
        Self::from_vec(items, len)
    }

    /// Borrow elements as a contiguous slice.
    #[inline]
    #[must_use]
    pub fn as_slice(&self) -> &[JsonValue] {
        match &self.0 {
            JsonArrayRepr::Empty => &[],
            JsonArrayRepr::Owned(b) | JsonArrayRepr::Compact(b) => b.items.as_slice(),
        }
    }

    /// Logical element capacity matching `serde_json::Value::Array::capacity`.
    #[inline]
    #[must_use]
    pub fn logical_capacity(&self) -> usize {
        match &self.0 {
            JsonArrayRepr::Empty => 0,
            JsonArrayRepr::Owned(b) => b.logical_cap,
            JsonArrayRepr::Compact(b) => b.items.len(),
        }
    }

    /// Cached logical descendant bytes (`copy = true` returns compact bytes).
    #[inline]
    #[must_use]
    pub fn descendants_bytes(&self, copy: bool) -> Option<u64> {
        match &self.0 {
            JsonArrayRepr::Empty => Some(0),
            JsonArrayRepr::Owned(b) => {
                if copy {
                    b.compact_desc
                } else {
                    b.actual_desc
                }
            }
            JsonArrayRepr::Compact(b) => b.compact_desc,
        }
    }

    /// Share this array as a logically compact copy in O(1).
    #[inline]
    #[must_use]
    pub fn compact_share(&self) -> Self {
        match &self.0 {
            JsonArrayRepr::Empty => Self(JsonArrayRepr::Empty),
            JsonArrayRepr::Owned(b) | JsonArrayRepr::Compact(b) => {
                Self(JsonArrayRepr::Compact(Arc::clone(b)))
            }
        }
    }

    /// Compute the exact post-push capacity and cached sizes in O(1) without mutating.
    /// Returns `None` only when `new_cap` overflows `usize`.
    #[must_use]
    pub fn plan_push(&self, child: &JsonValue) -> Option<PushPlan> {
        let child_actual = child.descendants_bytes(false);
        let child_compact = child.descendants_bytes(true);
        let (new_cap, new_actual_desc, new_compact_desc) = match &self.0 {
            JsonArrayRepr::Empty => {
                let new_cap = 4usize;
                let actual =
                    slot_bytes(new_cap, JSON_NODE_BYTES).and_then(|s| s.checked_add(child_actual?));
                let compact = child_compact.and_then(|c| JSON_NODE_BYTES.checked_add(c));
                (new_cap, actual, compact)
            }
            JsonArrayRepr::Owned(b) => {
                let len = b.items.len();
                let cap = b.logical_cap;
                let (new_cap, added_slots) = if len < cap {
                    (cap, Some(0u64))
                } else {
                    let grown = cap.checked_mul(2)?.max(4);
                    (grown, slot_bytes(grown - cap, JSON_NODE_BYTES))
                };
                let actual = b
                    .actual_desc
                    .and_then(|a| a.checked_add(added_slots?)?.checked_add(child_actual?));
                let compact = b
                    .compact_desc
                    .and_then(|c| c.checked_add(JSON_NODE_BYTES)?.checked_add(child_compact?));
                (new_cap, actual, compact)
            }
            JsonArrayRepr::Compact(b) => {
                let len = b.items.len();
                let new_cap = len.checked_mul(2)?.max(4);
                let added_slots = slot_bytes(new_cap - len, JSON_NODE_BYTES);
                let actual = b
                    .compact_desc
                    .and_then(|c| c.checked_add(added_slots?)?.checked_add(child_actual?));
                let compact = b
                    .compact_desc
                    .and_then(|c| c.checked_add(JSON_NODE_BYTES)?.checked_add(child_compact?));
                (new_cap, actual, compact)
            }
        };
        let planned_payload = new_actual_desc.and_then(|d| JSON_NODE_BYTES.checked_add(d));
        Some(PushPlan {
            new_cap,
            new_actual_desc,
            new_compact_desc,
            planned_payload,
        })
    }

    /// Commit a planned push, detaching only this container when shared or compact.
    pub fn apply_push(&mut self, plan: PushPlan, child: JsonValue) {
        match &mut self.0 {
            JsonArrayRepr::Empty => {
                let mut items = Vec::with_capacity(plan.new_cap);
                items.push(child);
                self.0 = JsonArrayRepr::Owned(Arc::new(ArrayBacking {
                    items,
                    actual_desc: plan.new_actual_desc,
                    compact_desc: plan.new_compact_desc,
                    logical_cap: plan.new_cap,
                }));
            }
            JsonArrayRepr::Owned(arc) => {
                if let Some(backing) = Arc::get_mut(arc) {
                    if backing.items.capacity() < plan.new_cap {
                        let extra = plan.new_cap - backing.items.len();
                        backing.items.reserve_exact(extra);
                    }
                    backing.items.push(child);
                    backing.logical_cap = plan.new_cap;
                    backing.actual_desc = plan.new_actual_desc;
                    backing.compact_desc = plan.new_compact_desc;
                } else {
                    let mut items = Vec::with_capacity(plan.new_cap);
                    items.extend(arc.items.iter().cloned());
                    items.push(child);
                    self.0 = JsonArrayRepr::Owned(Arc::new(ArrayBacking {
                        items,
                        actual_desc: plan.new_actual_desc,
                        compact_desc: plan.new_compact_desc,
                        logical_cap: plan.new_cap,
                    }));
                }
            }
            JsonArrayRepr::Compact(arc) => {
                let mut items = Vec::with_capacity(plan.new_cap);
                items.extend(arc.items.iter().map(JsonValue::compact_share));
                items.push(child);
                self.0 = JsonArrayRepr::Owned(Arc::new(ArrayBacking {
                    items,
                    actual_desc: plan.new_actual_desc,
                    compact_desc: plan.new_compact_desc,
                    logical_cap: plan.new_cap,
                }));
            }
        }
    }

    /// Append an element without a budget check (unbounded path).
    pub fn push_unbounded(&mut self, child: JsonValue) {
        let plan = self
            .plan_push(&child)
            .expect("JSON array capacity overflow");
        self.apply_push(plan, child);
    }
}

impl PartialEq for JsonArray {
    fn eq(&self, other: &Self) -> bool {
        match (&self.0, &other.0) {
            (
                JsonArrayRepr::Owned(a) | JsonArrayRepr::Compact(a),
                JsonArrayRepr::Owned(b) | JsonArrayRepr::Compact(b),
            ) if Arc::ptr_eq(a, b) => true,
            _ => self.as_slice() == other.as_slice(),
        }
    }
}

#[derive(Debug)]
struct ObjectBacking {
    entries: BTreeMap<JsonStr, JsonValue>,
    actual_desc: Option<u64>,
    compact_desc: Option<u64>,
}

impl ObjectBacking {
    /// Descendant bytes with the entry `key` kept but its value `old` removed.
    /// A total that overflowed is summed again: `old` may have been the reason.
    fn without(&self, key: &str, old: &JsonValue, copy: bool) -> Option<u64> {
        let total = if copy {
            self.compact_desc
        } else {
            self.actual_desc
        };
        if let Some(total) = total {
            return total.checked_sub(old.descendants_bytes(copy)?);
        }
        self.entries.iter().try_fold(0u64, |sum, (name, value)| {
            let sum = sum.checked_add(entry_overhead(name.len())?)?;
            if name.as_str() == key {
                Some(sum)
            } else {
                sum.checked_add(value.descendants_bytes(copy)?)
            }
        })
    }
}

/// Planned object insertion result: new logical payload size and cached backing metadata.
#[derive(Debug, Clone, Copy)]
pub struct SetPlan {
    new_actual_desc: Option<u64>,
    new_compact_desc: Option<u64>,
    planned_payload: Option<u64>,
}

impl SetPlan {
    /// Complete logical payload size of the object handle after this edit (`None` on u64 overflow).
    #[inline]
    #[must_use]
    pub fn planned_payload(&self) -> Option<u64> {
        self.planned_payload
    }
}

/// Copy-on-write JSON object backing (entries sorted by key) with O(1) cached logical sizes.
#[derive(Clone, Debug)]
pub struct JsonObject(JsonObjectRepr);

#[derive(Clone, Debug)]
enum JsonObjectRepr {
    Empty,
    /// Non-compact view: descendants use `actual_desc`.
    Owned(Arc<ObjectBacking>),
    /// Compact view (produced by clone/extract): all descendants are logically compact.
    Compact(Arc<ObjectBacking>),
}

impl JsonObject {
    /// An empty JSON object with zero heap allocation.
    #[inline]
    #[must_use]
    pub const fn empty() -> Self {
        Self(JsonObjectRepr::Empty)
    }

    /// Construct a [`JsonObject`] from a finished `BTreeMap`.
    #[must_use]
    pub fn from_map(entries: BTreeMap<JsonStr, JsonValue>) -> Self {
        if entries.is_empty() {
            return Self(JsonObjectRepr::Empty);
        }
        let mut actual_desc = Some(0u64);
        let mut compact_desc = Some(0u64);
        for (k, v) in &entries {
            let oh = entry_overhead(k.len());
            actual_desc = actual_desc.and_then(|acc| {
                acc.checked_add(oh?)?
                    .checked_add(v.descendants_bytes(false)?)
            });
            compact_desc = compact_desc.and_then(|acc| {
                acc.checked_add(oh?)?
                    .checked_add(v.descendants_bytes(true)?)
            });
        }
        Self(JsonObjectRepr::Owned(Arc::new(ObjectBacking {
            entries,
            actual_desc,
            compact_desc,
        })))
    }

    /// Number of key/value entries.
    #[inline]
    #[must_use]
    pub fn len(&self) -> usize {
        match &self.0 {
            JsonObjectRepr::Empty => 0,
            JsonObjectRepr::Owned(b) | JsonObjectRepr::Compact(b) => b.entries.len(),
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
        match &self.0 {
            JsonObjectRepr::Empty => None,
            JsonObjectRepr::Owned(b) | JsonObjectRepr::Compact(b) => b.entries.get(key),
        }
    }

    /// Iterate entries in sorted key order.
    pub fn iter(&self) -> impl Iterator<Item = (&JsonStr, &JsonValue)> {
        match &self.0 {
            JsonObjectRepr::Empty => None,
            JsonObjectRepr::Owned(b) | JsonObjectRepr::Compact(b) => Some(b.entries.iter()),
        }
        .into_iter()
        .flatten()
    }

    /// Cached logical descendant bytes (`copy = true` returns compact bytes).
    #[inline]
    #[must_use]
    pub fn descendants_bytes(&self, copy: bool) -> Option<u64> {
        match &self.0 {
            JsonObjectRepr::Empty => Some(0),
            JsonObjectRepr::Owned(b) => {
                if copy {
                    b.compact_desc
                } else {
                    b.actual_desc
                }
            }
            JsonObjectRepr::Compact(b) => b.compact_desc,
        }
    }

    /// Share this object as a logically compact copy in O(1).
    #[inline]
    #[must_use]
    pub fn compact_share(&self) -> Self {
        match &self.0 {
            JsonObjectRepr::Empty => Self(JsonObjectRepr::Empty),
            JsonObjectRepr::Owned(b) | JsonObjectRepr::Compact(b) => {
                Self(JsonObjectRepr::Compact(Arc::clone(b)))
            }
        }
    }

    /// Compute the exact post-insert cached sizes in O(1) without mutating.
    #[must_use]
    pub fn plan_set(&self, key: &str, child: &JsonValue) -> SetPlan {
        let child_actual = child.descendants_bytes(false);
        let child_compact = child.descendants_bytes(true);
        let oh = entry_overhead(key.len());
        let (new_actual_desc, new_compact_desc) = match &self.0 {
            JsonObjectRepr::Empty => (
                oh.and_then(|o| o.checked_add(child_actual?)),
                oh.and_then(|o| o.checked_add(child_compact?)),
            ),
            JsonObjectRepr::Owned(b) => match b.entries.get(key) {
                Some(old) => (
                    b.without(key, old, false)
                        .and_then(|a| a.checked_add(child_actual?)),
                    b.without(key, old, true)
                        .and_then(|c| c.checked_add(child_compact?)),
                ),
                None => (
                    b.actual_desc
                        .and_then(|a| a.checked_add(oh?)?.checked_add(child_actual?)),
                    b.compact_desc
                        .and_then(|c| c.checked_add(oh?)?.checked_add(child_compact?)),
                ),
            },
            JsonObjectRepr::Compact(b) => match b.entries.get(key) {
                Some(old) => {
                    let rest = b.without(key, old, true);
                    (
                        rest.and_then(|c| c.checked_add(child_actual?)),
                        rest.and_then(|c| c.checked_add(child_compact?)),
                    )
                }
                None => (
                    b.compact_desc
                        .and_then(|c| c.checked_add(oh?)?.checked_add(child_actual?)),
                    b.compact_desc
                        .and_then(|c| c.checked_add(oh?)?.checked_add(child_compact?)),
                ),
            },
        };
        let planned_payload = new_actual_desc.and_then(|d| JSON_NODE_BYTES.checked_add(d));
        SetPlan {
            new_actual_desc,
            new_compact_desc,
            planned_payload,
        }
    }

    /// Commit a planned key insertion/overwrite, detaching only this container when shared or compact.
    pub fn apply_set(&mut self, plan: SetPlan, key: &str, child: JsonValue) {
        match &mut self.0 {
            JsonObjectRepr::Empty => {
                let mut entries = BTreeMap::new();
                entries.insert(JsonStr::new(key), child);
                self.0 = JsonObjectRepr::Owned(Arc::new(ObjectBacking {
                    entries,
                    actual_desc: plan.new_actual_desc,
                    compact_desc: plan.new_compact_desc,
                }));
            }
            JsonObjectRepr::Owned(arc) => {
                if let Some(backing) = Arc::get_mut(arc) {
                    if let Some(slot) = backing.entries.get_mut(key) {
                        *slot = child;
                    } else {
                        backing.entries.insert(JsonStr::new(key), child);
                    }
                    backing.actual_desc = plan.new_actual_desc;
                    backing.compact_desc = plan.new_compact_desc;
                } else {
                    let mut entries = arc.entries.clone();
                    if let Some(slot) = entries.get_mut(key) {
                        *slot = child;
                    } else {
                        entries.insert(JsonStr::new(key), child);
                    }
                    self.0 = JsonObjectRepr::Owned(Arc::new(ObjectBacking {
                        entries,
                        actual_desc: plan.new_actual_desc,
                        compact_desc: plan.new_compact_desc,
                    }));
                }
            }
            JsonObjectRepr::Compact(arc) => {
                let mut entries: BTreeMap<JsonStr, JsonValue> = arc
                    .entries
                    .iter()
                    .map(|(k, v)| (k.clone(), v.compact_share()))
                    .collect();
                if let Some(slot) = entries.get_mut(key) {
                    *slot = child;
                } else {
                    entries.insert(JsonStr::new(key), child);
                }
                self.0 = JsonObjectRepr::Owned(Arc::new(ObjectBacking {
                    entries,
                    actual_desc: plan.new_actual_desc,
                    compact_desc: plan.new_compact_desc,
                }));
            }
        }
    }

    /// Insert or overwrite a key without a budget check (unbounded path).
    pub fn insert_unbounded(&mut self, key: &str, child: JsonValue) {
        let plan = self.plan_set(key, &child);
        self.apply_set(plan, key, child);
    }
}

impl PartialEq for JsonObject {
    fn eq(&self, other: &Self) -> bool {
        match (&self.0, &other.0) {
            (
                JsonObjectRepr::Owned(a) | JsonObjectRepr::Compact(a),
                JsonObjectRepr::Owned(b) | JsonObjectRepr::Compact(b),
            ) if Arc::ptr_eq(a, b) => true,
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

/// Copy-on-write JSON value with shared immutable subtrees and O(1) logical size.
#[derive(Clone, Debug, PartialEq)]
pub enum JsonValue {
    Null,
    Bool(bool),
    Number(serde_json::Number),
    String(JsonStr),
    Array(JsonArray),
    Object(JsonObject),
}

// `Vec<JsonValue>` must share `serde_json::Value`'s `RawVec::MIN_NON_ZERO_CAP` (4)
// so deserialized arrays observe identical capacities.
const _: () = {
    assert!(core::mem::size_of::<JsonValue>() > 1);
    assert!(core::mem::size_of::<JsonValue>() <= 1024);
};

impl JsonValue {
    /// Share this value as a logically compact copy in O(1), matching
    /// `serde_json::Value::clone()`'s compact capacities for budget accounting.
    #[inline]
    #[must_use]
    pub fn compact_share(&self) -> Self {
        match self {
            Self::Null => Self::Null,
            Self::Bool(b) => Self::Bool(*b),
            Self::Number(n) => Self::Number(n.clone()),
            Self::String(s) => Self::String(s.clone()),
            Self::Array(arr) => Self::Array(arr.compact_share()),
            Self::Object(obj) => Self::Object(obj.compact_share()),
        }
    }

    /// Cached logical descendant bytes (`copy = true` returns compact bytes).
    #[inline]
    #[must_use]
    pub fn descendants_bytes(&self, copy: bool) -> Option<u64> {
        match self {
            Self::Null | Self::Bool(_) | Self::Number(_) => Some(0),
            Self::String(s) => u64::try_from(s.len()).ok(),
            Self::Array(arr) => arr.descendants_bytes(copy),
            Self::Object(obj) => obj.descendants_bytes(copy),
        }
    }

    /// Complete logical payload bytes for this handle, matching
    /// `hew_codec::managed_tree::json_payload_bytes` in O(1).
    #[inline]
    #[must_use]
    pub fn payload_bytes(&self, copy: bool) -> Option<u64> {
        JSON_NODE_BYTES.checked_add(self.descendants_bytes(copy)?)
    }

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

    #[inline]
    fn is_nonempty_container(&self) -> bool {
        matches!(
            self,
            Self::Array(JsonArray(
                JsonArrayRepr::Owned(_) | JsonArrayRepr::Compact(_)
            )) | Self::Object(JsonObject(
                JsonObjectRepr::Owned(_) | JsonObjectRepr::Compact(_)
            ))
        )
    }

    fn drain_unique_children(&mut self, stack: &mut Vec<Self>) {
        match self {
            Self::Array(arr) => {
                if let JsonArrayRepr::Owned(arc) | JsonArrayRepr::Compact(arc) =
                    core::mem::replace(&mut arr.0, JsonArrayRepr::Empty)
                {
                    if let Some(mut backing) = Arc::into_inner(arc) {
                        for item in backing.items.drain(..) {
                            if item.is_nonempty_container() {
                                stack.push(item);
                            }
                        }
                    }
                }
            }
            Self::Object(obj) => {
                if let JsonObjectRepr::Owned(arc) | JsonObjectRepr::Compact(arc) =
                    core::mem::replace(&mut obj.0, JsonObjectRepr::Empty)
                {
                    if let Some(backing) = Arc::into_inner(arc) {
                        for (_, value) in backing.entries {
                            if value.is_nonempty_container() {
                                stack.push(value);
                            }
                        }
                    }
                }
            }
            _ => {}
        }
    }
    fn drop_bounded(&mut self, depth: u8) {
        if depth >= 16 {
            let mut stack = Vec::new();
            self.drain_unique_children(&mut stack);
            while let Some(mut node) = stack.pop() {
                node.drain_unique_children(&mut stack);
            }
            return;
        }
        match self {
            Self::Array(arr) => {
                if let JsonArrayRepr::Owned(arc) | JsonArrayRepr::Compact(arc) =
                    core::mem::replace(&mut arr.0, JsonArrayRepr::Empty)
                {
                    if let Some(mut backing) = Arc::into_inner(arc) {
                        for mut item in backing.items.drain(..) {
                            if item.is_nonempty_container() {
                                item.drop_bounded(depth + 1);
                            }
                        }
                    }
                }
            }
            Self::Object(obj) => {
                if let JsonObjectRepr::Owned(arc) | JsonObjectRepr::Compact(arc) =
                    core::mem::replace(&mut obj.0, JsonObjectRepr::Empty)
                {
                    if let Some(backing) = Arc::into_inner(arc) {
                        for (_, mut value) in backing.entries {
                            if value.is_nonempty_container() {
                                value.drop_bounded(depth + 1);
                            }
                        }
                    }
                }
            }
            _ => {}
        }
    }
}

/// Bounded-depth drop keeps deep JSON trees off the native call stack without
/// allocating a worklist for normal-depth documents. `Arc::into_inner` gives
/// the backing to exactly one of several threads that drop the last handles.
impl Drop for JsonValue {
    fn drop(&mut self) {
        if self.is_nonempty_container() {
            self.drop_bounded(0);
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
                for (k, v) in obj.iter() {
                    map.serialize_entry(k, v)?;
                }
                map.end()
            }
        }
    }
}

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
        let mut items = Vec::new();
        while let Some(elem) = seq.next_element::<JsonValue>()? {
            items.push(elem);
        }
        let cap = items.capacity();
        Ok(JsonValue::Array(JsonArray::from_vec(items, cap)))
    }

    fn visit_map<A: MapAccess<'de>>(self, mut map: A) -> Result<Self::Value, A::Error> {
        let mut entries = BTreeMap::new();
        while let Some((key, value)) = map.next_entry::<JsonStr, JsonValue>()? {
            entries.insert(key, value);
        }
        Ok(JsonValue::Object(JsonObject::from_map(entries)))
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

/// Serialize a [`JsonValue`] through `serde_json::to_string`.
///
/// # Errors
///
/// Returns `serde_json`'s serialization error if formatting fails.
pub fn to_string(value: &JsonValue) -> Result<String, serde_json::Error> {
    serde_json::to_string(value)
}

#[cfg(test)]
mod tests {
    use core::fmt::Write as _;

    use super::*;
    use crate::managed_tree::json_payload_bytes;
    use crate::MAX_DEPTH;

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
            r#""\"\\\/\b\f\n\r\t\u0000\u001f\u00e9\uD83D\uDE00""#.to_owned(),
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
            r#"{"z":1,"a":2,"z":3}"#.to_owned(),
            r#"{"k0":0,"k1":1,"k2":2,"k3":3,"k4":4,"k5":5,"k6":6,"k7":7,"k8":8,"k3":33,"k0":99}"#
                .to_owned(),
            make_array(0),
            make_array(1),
            make_array(4),
            make_array(5),
            make_array(8),
            make_array(9),
            make_array(20),
            make_object(0),
            make_object(8),
            make_object(9),
            make_object(20),
            format!("{}1{}", "[".repeat(MAX_DEPTH), "]".repeat(MAX_DEPTH)),
            format!("{}1{}", "{\"a\":".repeat(MAX_DEPTH), "}".repeat(MAX_DEPTH)),
        ];

        for doc in &valid_cases {
            let expected: serde_json::Value =
                serde_json::from_str(doc).unwrap_or_else(|e| panic!("serde failed on {doc}: {e}"));
            let actual = parse(doc).unwrap_or_else(|e| panic!("JsonValue failed on {doc}: {e}"));

            assert_eq!(
                actual.payload_bytes(false),
                json_payload_bytes(&expected, false),
                "actual payload_bytes mismatch for {doc}"
            );
            assert_eq!(
                actual.payload_bytes(true),
                json_payload_bytes(&expected, true),
                "compact payload_bytes mismatch for {doc}"
            );
            let cloned = actual.compact_share();
            assert_eq!(
                cloned.payload_bytes(false),
                json_payload_bytes(&expected.clone(), false),
                "compact_share payload_bytes mismatch for {doc}"
            );

            let expected_text = serde_json::to_string(&expected).expect("serde stringify");
            let actual_text = to_string(&actual).expect("JsonValue stringify");
            assert_eq!(
                actual_text, expected_text,
                "serialized text mismatch for {doc}"
            );

            let reparsed = parse(&actual_text).expect("reparse JsonValue");
            assert_eq!(reparsed, actual, "roundtrip equality mismatch for {doc}");
        }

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

    #[test]
    fn compact_share_pushed_replaced_and_mutated_matches_serde_to_the_byte() {
        // Non-compact array: len=5, cap=8.
        let mut s_arr: serde_json::Value = serde_json::from_str("[1,2,3,4,5]").unwrap();
        let mut j_arr = parse("[1,2,3,4,5]").unwrap();
        assert_eq!(
            j_arr.payload_bytes(false),
            json_payload_bytes(&s_arr, false)
        );

        // Clone (compact: len=5, cap=5), then push (cap grows 5 -> 10 on both).
        let mut s_copy = s_arr.clone();
        let mut j_copy = j_arr.compact_share();
        assert_eq!(
            j_copy.payload_bytes(false),
            json_payload_bytes(&s_copy, false)
        );

        // Drop original so compact copy has strong_count == 1, then push!
        let mut s_outer = serde_json::json!({"orig": s_arr.clone(), "copy": s_copy.clone()});
        let mut j_outer = JsonValue::Object(JsonObject::empty());
        if let JsonValue::Object(o) = &mut j_outer {
            o.insert_unbounded("orig", j_arr.compact_share());
            o.insert_unbounded("copy", j_copy.compact_share());
        }
        assert_eq!(
            j_outer.payload_bytes(false),
            json_payload_bytes(&s_outer, false)
        );

        // Mutate original (non-compact len=5, cap=8 -> push stays cap=8).
        s_arr.as_array_mut().unwrap().push(serde_json::json!(6));
        if let JsonValue::Array(a) = &mut j_arr {
            a.push_unbounded(JsonValue::from(6i64));
        }
        assert_eq!(
            j_arr.payload_bytes(false),
            json_payload_bytes(&s_arr, false)
        );

        // Mutate compact copy (len=5, cap=5 -> push grows cap=10).
        {
            let v = s_copy.as_array_mut().unwrap();
            let mut next = Vec::new();
            next.try_reserve_exact(v.capacity() * 2).unwrap();
            next.append(v);
            *v = next;
            v.push(serde_json::json!(99));
        }
        if let JsonValue::Array(a) = &mut j_copy {
            a.push_unbounded(JsonValue::from(99i64));
        }
        assert_eq!(
            j_copy.payload_bytes(false),
            json_payload_bytes(&s_copy, false)
        );

        // Put non-compact j_arr into an object, clone object (compact), mutate cloned object,
        // then overwrite the key.
        let mut s_holder = serde_json::json!({});
        s_holder
            .as_object_mut()
            .unwrap()
            .insert("k".to_owned(), s_arr);
        let mut j_holder = JsonValue::Object(JsonObject::empty());
        if let JsonValue::Object(o) = &mut j_holder {
            o.insert_unbounded("k", j_arr);
        }
        assert_eq!(
            j_holder.payload_bytes(false),
            json_payload_bytes(&s_holder, false)
        );

        let mut s_holder2 = s_holder.clone();
        let mut j_holder2 = j_holder.compact_share();
        assert_eq!(
            j_holder2.payload_bytes(false),
            json_payload_bytes(&s_holder2, false)
        );
        s_holder2
            .as_object_mut()
            .unwrap()
            .insert("m".to_owned(), serde_json::json!(7));
        if let JsonValue::Object(o) = &mut j_holder2 {
            o.insert_unbounded("m", JsonValue::from(7i64));
        }
        assert_eq!(
            j_holder2.payload_bytes(false),
            json_payload_bytes(&s_holder2, false)
        );
        s_holder2
            .as_object_mut()
            .unwrap()
            .insert("k".to_owned(), serde_json::json!(42));
        if let JsonValue::Object(o) = &mut j_holder2 {
            o.insert_unbounded("k", JsonValue::from(42i64));
        }
        assert_eq!(
            j_holder2.payload_bytes(false),
            json_payload_bytes(&s_holder2, false)
        );

        // Also overwrite in original non-compact holder.
        s_holder
            .as_object_mut()
            .unwrap()
            .insert("k".to_owned(), serde_json::json!(42));
        if let JsonValue::Object(o) = &mut j_holder {
            o.insert_unbounded("k", JsonValue::from(42i64));
        }
        assert_eq!(
            j_holder.payload_bytes(false),
            json_payload_bytes(&s_holder, false)
        );
        // Clean up unused outer test variables.
        s_outer.as_object_mut().unwrap().clear();
        assert_eq!(json_payload_bytes(&s_outer, false), Some(12));
    }

    #[test]
    fn dag_nesting_saturates_to_none_without_wrapping_or_panicking() {
        let mut v = JsonValue::Array(JsonArray::empty());
        for _ in 0..70 {
            let c = v.compact_share();
            if let JsonValue::Array(a) = &mut v {
                a.push_unbounded(c);
            }
        }
        assert_eq!(v.payload_bytes(false), None);
        assert_eq!(v.payload_bytes(true), None);

        // Replacing the oversized entry makes the size known again.
        let mut doc = JsonObject::empty();
        doc.insert_unbounded("n", JsonValue::from(1i64));
        doc.insert_unbounded("k", v);
        assert_eq!(doc.descendants_bytes(false), None);
        let mut copy = doc.compact_share();
        doc.insert_unbounded("k", JsonValue::Null);
        copy.insert_unbounded("k", JsonValue::Null);
        let expected =
            crate::managed_tree::json_payload_bytes(&serde_json::json!({"k": null, "n": 1}), false);
        assert_eq!(JsonValue::Object(doc).payload_bytes(false), expected);
        assert_eq!(JsonValue::Object(copy).payload_bytes(false), expected);
    }

    #[test]
    fn deep_chain_drops_without_stack_overflow() {
        let mut v = JsonValue::Array(JsonArray::empty());
        for _ in 0..50_000 {
            let mut next = JsonArray::empty();
            next.push_unbounded(v);
            v = JsonValue::Array(next);
        }
        drop(v);
    }
}
