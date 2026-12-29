//! Portable service contracts. Graph edges name concrete types, never local
//! dispatch slots. Both comparison and validation use iterative graph walks.

use serde::{Deserialize, Serialize};
use std::collections::{BTreeMap, BTreeSet};

pub const VERSION: u8 = 2;
pub const MAX_OPERATIONS: usize = 256;
/// Bound the complete CBOR offer. Its two 16-byte node IDs, integer
/// values, map keys and byte-string headers fit in 128 bytes at full width.
pub const MAX_OFFER_BYTES: usize = 65_536;
pub const MAX_BYTES: usize = MAX_OFFER_BYTES - 128;

#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
pub struct Contract {
    pub version: u8,
    pub owner: String,
    pub operations: BTreeMap<String, Signature>,
    pub schemas: BTreeMap<String, Shape>,
}

#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
pub struct Signature {
    pub arguments: Vec<String>,
    pub request: Vec<String>,
    pub reply: String,
    pub fails: bool,
}

#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
pub enum Shape {
    Scalar(Option<u8>),
    Unit,
    Tuple(Vec<String>),
    PositionalRecord(Vec<String>),
    Array(String, u64),
    Vector(String),
    Set(String),
    Map(String, String),
    Option(String),
    Timestamp(u64),
    Record(Table<String>),
    Enum(Table<Payload>),
}

#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
pub struct Table<T> {
    pub tagged: bool,
    pub open: bool,
    pub version: Option<u32>,
    pub reserved: Vec<u64>,
    pub members: Vec<Member<T>>,
}

#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
pub enum Payload {
    Unit,
    Single(String),
    Tuple(Vec<String>),
    Record(Vec<Member<String>>),
}

#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
pub struct Member<T> {
    /// The declared name. Admission pairs tagged members by number and name.
    /// Text members carry their encoded key.
    pub label: String,
    pub key: Key,
    pub flags: u32,
    pub value: T,
}

#[derive(Clone, Debug, PartialEq, Eq, PartialOrd, Ord, Serialize, Deserialize)]
pub enum Key {
    Tag(u64),
    Text(String),
}

fn valid_members<T>(members: &[Member<T>], tagged: bool, reserved: &[u64]) -> bool {
    // Admission pairs tagged members by name as well as by number.
    let mut labels = BTreeSet::new();
    members.windows(2).all(|pair| pair[0].key < pair[1].key)
        && members
            .iter()
            .all(|member| !member.label.is_empty() && labels.insert(member.label.as_str()))
        && members.iter().all(|member| match &member.key {
            Key::Tag(tag) => {
                tagged && u32::try_from(*tag).is_ok() && reserved.binary_search(tag).is_err()
            }
            Key::Text(key) => !tagged && !key.is_empty(),
        })
}

impl<T> Table<T> {
    fn valid(&self) -> bool {
        (self.tagged || (!self.open && self.reserved.is_empty()))
            && self.reserved.windows(2).all(|pair| pair[0] < pair[1])
            && self.reserved.iter().all(|tag| u32::try_from(*tag).is_ok())
            && valid_members(&self.members, self.tagged, &self.reserved)
    }
}

impl Shape {
    fn children(&self) -> Vec<&str> {
        let mut children = Vec::new();
        match self {
            Self::Scalar(_) | Self::Unit | Self::Timestamp(_) => {}
            Self::Tuple(items) | Self::PositionalRecord(items) => {
                children.extend(items.iter().map(String::as_str));
            }
            Self::Array(item, _) | Self::Vector(item) | Self::Set(item) | Self::Option(item) => {
                children.push(item.as_str());
            }
            Self::Map(key, value) => children.extend([key.as_str(), value.as_str()]),
            Self::Record(table) => children.extend(table.members.iter().map(|m| m.value.as_str())),
            Self::Enum(table) => {
                for member in &table.members {
                    match &member.value {
                        Payload::Unit => {}
                        Payload::Single(item) => children.push(item),
                        Payload::Tuple(items) => children.extend(items.iter().map(String::as_str)),
                        Payload::Record(items) => {
                            children.extend(items.iter().map(|m| m.value.as_str()));
                        }
                    }
                }
            }
        }
        children
    }

    fn valid(&self, name: &str, schemas: &BTreeMap<String, Self>) -> bool {
        let field = |m: &Member<String>| {
            let optional = crate::Member::ACCEPT_ABSENT
                | if matches!(m.key, Key::Tag(_)) {
                    crate::Member::OMIT_NULL
                } else {
                    0
                };
            m.flags == 0
                || m.flags == optional && matches!(schemas.get(&m.value), Some(Self::Option(_)))
        };
        match self {
            Self::Scalar(width) => match name {
                "usize" | "isize" => matches!(width, Some(32 | 64)),
                "i8" | "i16" | "i32" | "i64" | "u8" | "u16" | "u32" | "u64" | "f32" | "f64"
                | "bool" | "char" | "duration" | "string" | "bytes" => width.is_none(),
                _ => false,
            },
            Self::Unit => name == "unit",
            Self::Record(table) => table.valid() && !table.open && table.members.iter().all(field),
            Self::Enum(table) => {
                table.valid()
                    && table.members.iter().all(|m| match &m.value {
                        Payload::Unit => m.flags == 0,
                        Payload::Record(fields) => {
                            m.flags == crate::Member::PAYLOAD
                                && valid_members(fields, false, &[])
                                && fields.iter().all(field)
                        }
                        Payload::Tuple(types) => {
                            m.flags == crate::Member::PAYLOAD && types.len() >= 2
                        }
                        Payload::Single(_) => m.flags == crate::Member::PAYLOAD,
                    })
            }
            Self::Option(item) => {
                name == format!("Option<{item}>")
                    && !matches!(schemas.get(item), Some(Self::Option(_)))
            }
            Self::Array(item, len) => name == format!("[{item};{len}]"),
            Self::Vector(item) => name == format!("Vec<{item}>"),
            Self::Set(item) => name == format!("HashSet<{item}>"),
            Self::Map(key, value) => name == format!("HashMap<{key},{value}>"),
            Self::Timestamp(limit) => *limit == 999_999_999,
            Self::Tuple(items) => name == format!("({})", items.join(",")),
            Self::PositionalRecord(items) => {
                !items.iter().any(|item| item == name)
                    && !name.starts_with('(')
                    && name != "unit"
                    && !Self::Scalar(None).valid(name, schemas)
                    && !matches!(name, "isize" | "usize")
            }
        }
    }
}

impl Contract {
    /// Start a service with one checked operation.
    ///
    /// # Errors
    /// A declaration needs a dotted owner and operation.
    pub fn single(
        declaration: &str,
        signature: Signature,
        schemas: BTreeMap<String, Shape>,
    ) -> Result<Self, String> {
        let (owner, _) = declaration
            .rsplit_once('.')
            .ok_or("missing service owner")?;
        Ok(Self {
            version: VERSION,
            owner: owner.into(),
            operations: BTreeMap::from([(declaration.to_owned(), signature)]),
            schemas,
        })
    }

    /// Join checked operations and intern shared payloads once per service.
    ///
    /// # Errors
    /// Refuses inconsistent owners, duplicate operations or ambiguous payloads.
    pub fn extend(&mut self, other: Self) -> Result<(), String> {
        if self.owner != other.owner
            || other
                .operations
                .keys()
                .any(|key| self.operations.contains_key(key))
        {
            return Err("conflicting service declarations".into());
        }
        for (key, shape) in other.schemas {
            if self.schemas.get(&key).is_some_and(|old| *old != shape) {
                return Err(format!("ambiguous service payload `{key}`"));
            }
            self.schemas.insert(key, shape);
        }
        self.operations.extend(other.operations);
        Ok(())
    }

    /// Restrict an admitted provider to the operations requested by a handle.
    #[must_use]
    pub fn projection(&self, required: &Self) -> Self {
        let mut selected = self.clone();
        selected
            .operations
            .retain(|name, _| required.operations.contains_key(name));
        selected.retain_reachable();
        selected
    }

    /// Remove plans reached only through skipped fields.
    pub fn retain_reachable(&mut self) {
        let reachable = self
            .reachable()
            .into_iter()
            .map(str::to_owned)
            .collect::<BTreeSet<_>>();
        self.schemas.retain(|name, _| reachable.contains(name));
    }

    fn roots<'a>(&'a self, sig: &'a Signature) -> impl Iterator<Item = &'a str> {
        sig.request
            .iter()
            .chain([&sig.reply])
            .chain(
                sig.arguments
                    .iter()
                    .filter(|arg| self.schemas.contains_key(*arg)),
            )
            .map(String::as_str)
    }

    fn reachable(&self) -> BTreeSet<&str> {
        let mut work: Vec<_> = self
            .operations
            .values()
            .flat_map(|sig| self.roots(sig))
            .collect();
        let mut seen = BTreeSet::new();
        while let Some(name) = work.pop() {
            if seen.insert(name) {
                if let Some(shape) = self.schemas.get(name) {
                    work.extend(shape.children());
                }
            }
        }
        seen
    }

    #[must_use]
    pub fn valid(&self) -> bool {
        self.version == VERSION
            && (1..=MAX_OPERATIONS).contains(&self.operations.len())
            && self.owner.split('.').all(|part| !part.is_empty())
            && self.operations.iter().all(|(name, sig)| {
                name.len() <= 4096
                    && !name.contains(['#', '\0'])
                    && name
                        .rsplit_once('.')
                        .is_some_and(|(owner, method)| owner == self.owner && !method.is_empty())
                    && sig.arguments.iter().all(|arg| !arg.is_empty())
                    && (!sig.fails
                        || matches!(self.schemas.get(&sig.reply), Some(Shape::Enum(_)))
                            && sig.reply.starts_with("Result<"))
            })
            && self
                .schemas
                .iter()
                .all(|(name, shape)| !name.is_empty() && shape.valid(name, &self.schemas))
            && self
                .reachable()
                .into_iter()
                .eq(self.schemas.keys().map(String::as_str))
    }

    /// # Errors
    /// Refuses malformed or oversized graphs.
    pub fn encode(&self) -> Result<Vec<u8>, String> {
        if self.operations.len() > MAX_OPERATIONS {
            return Err(format!(
                "{} operations exceed the limit of {MAX_OPERATIONS}",
                self.operations.len()
            ));
        }
        if !self.valid() {
            return Err("invalid service contract".into());
        }
        let data = rmp_serde::to_vec(self).map_err(|e| e.to_string())?;
        if data.len() > MAX_BYTES {
            return Err(format!(
                "{} encoded bytes exceed the limit of {MAX_BYTES}",
                data.len()
            ));
        }
        Ok(data)
    }

    /// # Errors
    /// Only the canonical encoding is admitted. Re-encoding also rejects
    /// duplicate keys, unknown fields and trailing bytes before admission.
    pub fn decode(bytes: &[u8]) -> Result<Self, String> {
        if bytes.len() > MAX_BYTES {
            return Err("oversized service contract".into());
        }
        let contract: Self = rmp_serde::from_slice(bytes).map_err(|e| e.to_string())?;
        if contract.encode()? != bytes {
            return Err("noncanonical service contract".into());
        }
        Ok(contract)
    }
}

/// A failure can be attached to an operation or a standalone schema family.
#[derive(Debug, PartialEq, Eq)]
pub struct Difference {
    pub operation: Option<String>,
    pub path: Vec<String>,
    pub reason: String,
}

impl Difference {
    fn new(path: Vec<String>, reason: String) -> Self {
        Self {
            operation: None,
            path,
            reason,
        }
    }
}

/// Source checks cover the encoded text keys as well as binary tags. A
/// running service exchanges tagged CBOR and has no baseline ordering.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Comparison {
    Against,
    Admission,
}

fn removed_kind(variant: bool, flags: u32) -> &'static str {
    if variant {
        "variant"
    } else if flags & crate::Member::OMIT_NULL != 0 {
        "optional field without reservation"
    } else if flags & crate::Member::ACCEPT_ABSENT != 0 {
        "optional field"
    } else {
        "required field"
    }
}

/// A tagged member is identified by its number and its name together. A
/// name found at another number moved, even when both numbers are still in
/// use on each side, as when two same-typed fields exchange numbers.
fn moved_member<T>(name: &str, old: &Table<T>, new: &Table<T>) -> Result<(), Difference> {
    for before in &old.members {
        let (Key::Tag(from), Some(Key::Tag(to))) = (
            &before.key,
            new.members
                .iter()
                .find(|m| m.label == before.label)
                .map(|m| &m.key),
        ) else {
            continue;
        };
        if from != to {
            let label = &before.label;
            return Err(Difference::new(
                vec![name.into(), label.clone()],
                format!("changed tag of `{name}.{label}` from @{from} to @{to}"),
            ));
        }
    }
    Ok(())
}

fn missing_member<T>(
    name: &str,
    before: &Member<T>,
    new: &Table<T>,
    variant: bool,
    unordered: bool,
) -> Result<(), Difference> {
    let label = &before.label;
    let issue = |reason| Difference::new(vec![name.into(), label.clone()], reason);
    let tag = match before.key {
        Key::Tag(from) => {
            let reserved = new.reserved.binary_search(&from).is_ok();
            if before.flags & crate::Member::OMIT_NULL != 0 && (reserved || unordered)
                || new.open && unordered && !reserved
            {
                return Ok(());
            }
            format!(" @{from}")
        }
        Key::Text(_) => String::new(),
    };
    let what = removed_kind(variant, before.flags);
    Err(issue(format!("removed {what} `{name}.{label}{tag}`")))
}

fn compare_table<T: PartialEq>(
    name: &str,
    old: &Table<T>,
    new: &Table<T>,
    mode: Comparison,
    variant: bool,
    describe: impl Fn(&T) -> String,
) -> Result<(), Difference> {
    let issue = |reason| Difference::new(vec![name.into()], reason);
    let item = |label: &str, reason| Difference::new(vec![name.into(), label.into()], reason);
    if old.tagged != new.tagged {
        return Err(issue(format!("changed encoding of `{name}`")));
    }
    // Versions order reservation history within this table only. Without
    // that evidence a fresh optional number can be on either side.
    let (old, new) = if mode == Comparison::Admission
        && old.version.zip(new.version).is_some_and(|(a, b)| a > b)
    {
        (new, old)
    } else {
        (old, new)
    };
    let unordered =
        mode == Comparison::Admission && old.version.zip(new.version).is_none_or(|(a, b)| a == b);
    moved_member(name, old, new)?;
    for before in &old.members {
        let label = &before.label;
        let path = format!("{name}.{label}");
        let tag = match before.key {
            Key::Tag(n) => format!(" @{n}"),
            Key::Text(_) => String::new(),
        };
        let Ok(index) = new.members.binary_search_by(|m| m.key.cmp(&before.key)) else {
            missing_member(name, before, new, variant, unordered)?;
            continue;
        };
        let after = &new.members[index];
        if mode == Comparison::Against && before.label != after.label {
            return Err(item(
                label,
                format!("changed text key of `{path}{tag}` to `{}`", after.label),
            ));
        }
        if before.value != after.value {
            return Err(item(
                label,
                format!(
                    "changed payload of `{path}` from `{}` to `{}` ({path}{tag})",
                    describe(&before.value),
                    describe(&after.value)
                ),
            ));
        }
        if before.flags != after.flags {
            return Err(item(
                label,
                format!("changed field presence for `{path}{tag}`"),
            ));
        }
    }
    for added in &new.members {
        if old
            .members
            .binary_search_by(|m| m.key.cmp(&added.key))
            .is_ok()
        {
            continue;
        }
        if unordered {
            // Neither side establishes history. Apply the same moved-label
            // and reservation checks to a number unique to either table.
            missing_member(name, added, old, variant, true)?;
            continue;
        }
        let label = &added.label;
        let tag = match added.key {
            Key::Tag(n) if old.reserved.binary_search(&n).is_ok() => {
                return Err(item(
                    label,
                    format!("reused reserved number `{name}.{label} @{n}`"),
                ));
            }
            Key::Tag(n) => format!(" @{n}"),
            Key::Text(_) => String::new(),
        };
        if variant && !old.open || !variant && added.flags & crate::Member::OMIT_NULL == 0 {
            let what = if variant { "variant" } else { "required field" };
            return Err(item(label, format!("added {what} `{name}.{label}{tag}`")));
        }
    }
    if old.open != new.open {
        return Err(issue(format!("changed openness of `{name}`")));
    }
    if !unordered {
        if let Some(tag) = old
            .reserved
            .iter()
            .find(|n| new.reserved.binary_search(n).is_err())
        {
            return Err(issue(format!(
                "removed a reservation in `{name}` for @{tag}"
            )));
        }
    }
    Ok(())
}

/// Compare a single pair of checked nodes, including generic schema families.
///
/// # Errors
/// Returns the first incompatible member or declaration.
pub fn compare_shape(
    name: &str,
    old: &Shape,
    new: &Shape,
    mode: Comparison,
) -> Result<(), Difference> {
    match (old, new) {
        (Shape::Record(a), Shape::Record(b)) => {
            compare_table(name, a, b, mode, false, String::clone)
        }
        (Shape::Enum(a), Shape::Enum(b)) => {
            compare_table(name, a, b, mode, true, |payload| format!("{payload:?}"))
        }
        _ if old == new => Ok(()),
        _ => Err(Difference::new(
            vec![name.into()],
            format!("changed schema of `{name}`"),
        )),
    }
}

impl Contract {
    /// The provider must supply every requested operation even when it has
    /// the older payload definitions. Each shared node has its own history.
    ///
    /// # Errors
    /// Returns a declaration and member path for a breaking difference.
    pub fn compare(&self, required: &Self, mode: Comparison) -> Result<(), Difference> {
        let mut roots = Vec::new();
        for (operation, want) in &required.operations {
            let issue = |reason| Difference {
                operation: Some(operation.clone()),
                path: Vec::new(),
                reason,
            };
            let Some(have) = self.operations.get(operation) else {
                return Err(issue(format!("missing service operation `{operation}`")));
            };
            if have != want
                || have
                    .arguments
                    .iter()
                    .any(|arg| self.schemas.contains_key(arg) != required.schemas.contains_key(arg))
            {
                return Err(issue(format!("changed signature of `{operation}`")));
            }
            // Generic source families have symbolic roots. Their declaration
            // tables are compared separately, before concrete substitution.
            if mode == Comparison::Against
                && self.schemas.is_empty()
                && required.schemas.is_empty()
                && !want.arguments.is_empty()
            {
                continue;
            }
            roots.extend(required.roots(want).map(|name| (operation, name)));
        }
        let mut seen = BTreeSet::new();
        let mut work = roots;
        while let Some((operation, name)) = work.pop() {
            // Portable names must agree on each shared edge. The name
            // therefore identifies the pair, including for recursive data.
            if !seen.insert(name) {
                continue;
            }
            let (Some(before), Some(after)) = (required.schemas.get(name), self.schemas.get(name))
            else {
                return Err(Difference {
                    operation: Some(operation.clone()),
                    path: vec![name.into()],
                    reason: format!("missing payload `{name}`"),
                });
            };
            compare_shape(name, before, after, mode).map_err(|mut difference| {
                difference.operation = Some(operation.clone());
                difference
            })?;
            let children: BTreeSet<_> = after.children().into_iter().collect();
            work.extend(
                before
                    .children()
                    .into_iter()
                    .filter(|child| children.contains(child))
                    .map(|child| (operation, child)),
            );
        }
        Ok(())
    }
}
