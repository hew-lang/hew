//! The portable contract of a concrete service operation. Local dispatch
//! numbers, storage layouts and source file names never enter this description.

use crate::data_plan::{DataKind, DataPayload, DataTable};
use crate::{DefTable, PointerWidth, ResolvedTy, TypeFactService};
use serde::Serialize;
use sha2::{Digest, Sha256};
use std::collections::BTreeMap;
use std::fmt::Write as _;

/// A finite graph keyed by portable type names, including recursive schemas.
/// Keep the revision in the identity in sync with this encoding.
#[derive(Debug, Serialize)]
pub struct Operation {
    pub declaration: String,
    pub arguments: Vec<String>,
    pub request: Vec<String>,
    pub reply: String,
    pub fails: bool,
    schemas: BTreeMap<String, Shape>,
}

#[derive(Debug, PartialEq, Serialize)]
enum Shape {
    Scalar(Option<u8>),
    Unit,
    Tuple(Vec<String>),
    Array(String, u64),
    Vector(String),
    Set(String),
    Map(String, String),
    Option(String),
    Timestamp(u64),
    Record(Vec<Member<String>>),
    Enum(Vec<Member<Payload>>),
    OpenEnum(Vec<Member<Payload>>),
}

#[derive(Debug, PartialEq, Serialize)]
enum Payload {
    Unit,
    Single(String),
    Tuple(Vec<String>),
    Record(Vec<Member<String>>),
}

#[derive(Debug, Serialize)]
struct Member<T> {
    // Tagged member names explain changes but never identify a CBOR member.
    #[serde(skip)]
    label: String,
    key: Key,
    flags: u32,
    value: T,
}

impl<T: PartialEq> PartialEq for Member<T> {
    fn eq(&self, other: &Self) -> bool {
        self.key == other.key && self.flags == other.flags && self.value == other.value
    }
}

#[derive(Debug, PartialEq, Eq, PartialOrd, Ord, Serialize)]
enum Key {
    Tag(u64),
    Text(String),
}

fn members<T, U>(
    table: &DataTable,
    values: &[T],
    mut encode: impl FnMut(&T) -> Result<U, String>,
) -> Result<Vec<Member<U>>, String> {
    if table.members.len() != values.len() {
        return Err("service schema disagrees with its codec table".into());
    }
    let mut result = Vec::new();
    for index in table.encode_members(crate::CodecFormat::Cbor) {
        let member = &table.members[index];
        result.push(Member {
            label: member.key.clone(),
            key: if table.tagged {
                Key::Tag(member.tag)
            } else {
                Key::Text(member.key.clone())
            },
            flags: member.flags,
            value: encode(&values[index])?,
        });
    }
    result.sort_by(|a, b| a.key.cmp(&b.key));
    Ok(result)
}

fn portable(defs: &DefTable, ty: &crate::Ty) -> crate::Ty {
    let mut ty = ty.map_children_pub(&|child| portable(defs, child));
    if let crate::Ty::Named {
        head: crate::TypeHead::Nominal(nominal) | crate::TypeHead::Actor(nominal),
        ..
    } = &mut ty
    {
        *nominal =
            crate::NominalHead::new(nominal.id, defs.name(nominal.id.declaration()).as_str());
    }
    ty
}

impl TypeFactService {
    /// Describe a checked, fully substituted handler using the codec's own plans.
    ///
    /// # Errors
    /// Returns an error if a payload cannot be planned or has ambiguous names.
    pub fn service_operation(
        &self,
        declaration: &str,
        arguments: &[ResolvedTy],
        request: &[ResolvedTy],
        reply: &ResolvedTy,
        fails: bool,
        width: PointerWidth,
    ) -> Result<Operation, String> {
        let name = |ty: &ResolvedTy| {
            ResolvedTy::from_ty(&portable(self.defs(), &ty.to_ty()))
                .map(|ty| ty.canonical_string())
                .map_err(|error| error.to_string())
        };
        let names = |types: &[ResolvedTy]| types.iter().map(name).collect::<Result<Vec<_>, _>>();
        let mut schemas = BTreeMap::new();
        // A generic argument can travel inside opaque bytes (std.work), or
        // name local state that never crosses the wire. Only data has a codec.
        let data_arguments = arguments
            .iter()
            .filter(|ty| self.data_error(ty, false, &|_, _| false).is_none());
        for root in request.iter().chain([reply]).chain(data_arguments) {
            for (ty, plan) in self.data_plans(root, false)?.plans {
                let shape = match &plan.kind {
                    DataKind::Scalar => Shape::Scalar(
                        matches!(ty, ResolvedTy::Usize | ResolvedTy::Isize).then(|| width.bits()),
                    ),
                    DataKind::Unit => Shape::Unit,
                    DataKind::Tuple(fields)
                    | DataKind::Record {
                        table: None,
                        fields,
                        ..
                    } => Shape::Tuple(names(fields)?),
                    DataKind::Array { element, len } => Shape::Array(name(element)?, *len),
                    DataKind::Vector(value) => Shape::Vector(name(value)?),
                    DataKind::Set(value) => Shape::Set(name(value)?),
                    DataKind::Map { key, value } => Shape::Map(name(key)?, name(value)?),
                    DataKind::Option { value, .. } => Shape::Option(name(value)?),
                    DataKind::Timestamp {
                        nanoseconds_max, ..
                    } => Shape::Timestamp(*nanoseconds_max),
                    DataKind::Record {
                        table: Some(table),
                        fields,
                        ..
                    } => Shape::Record(members(table, fields, name)?),
                    DataKind::Enum {
                        table, variants, ..
                    } => {
                        let cases = members(table, variants, |payload| {
                            Ok(match payload {
                                DataPayload::Unit => Payload::Unit,
                                DataPayload::Single(value) => Payload::Single(name(value)?),
                                DataPayload::Tuple(fields) => Payload::Tuple(names(fields)?),
                                DataPayload::Record { table, fields } => {
                                    Payload::Record(members(table, fields, name)?)
                                }
                            })
                        })?;
                        if table.open {
                            Shape::OpenEnum(cases)
                        } else {
                            Shape::Enum(cases)
                        }
                    }
                };
                let key = name(&ty)?;
                if let Some(previous) = schemas.get(&key) {
                    if previous != &shape {
                        return Err(format!("ambiguous service payload `{key}`"));
                    }
                } else {
                    schemas.insert(key, shape);
                }
            }
        }
        Ok(Operation {
            declaration: declaration.into(),
            arguments: names(arguments)?,
            request: names(request)?,
            reply: name(reply)?,
            fails,
            schemas,
        })
    }
}

// Members are already in codec key order. Use labels only to explain a
// missing tag when the same field or variant is now encoded at another tag.
fn member_change<T: PartialEq>(
    name: &str,
    before: &[Member<T>],
    after: &[Member<T>],
    describe: impl Fn(&T) -> String,
) -> String {
    for old in before {
        let path = &old.label;
        match after.binary_search_by(|member| member.key.cmp(&old.key)) {
            Ok(i) if old == &after[i] => {}
            Ok(i) if old.value != after[i].value => {
                return format!(
                    "changed payload of `{name}.{path}` from `{}` to `{}`",
                    describe(&old.value),
                    describe(&after[i].value)
                )
            }
            Ok(_) => return format!("changed encoding rules for `{name}.{path}`"),
            Err(_) => {
                if let Key::Tag(from) = old.key {
                    if let Some(Key::Tag(to)) = after
                        .iter()
                        .find(|member| member.label == old.label)
                        .map(|member| &member.key)
                    {
                        return format!("changed tag of `{name}.{path}` from @{from} to @{to}");
                    }
                }
                return format!("removed `{name}.{path}`");
            }
        }
    }
    if let Some(added) = after.iter().find(|new| {
        before
            .binary_search_by(|member| member.key.cmp(&new.key))
            .is_err()
    }) {
        return format!("added `{name}.{}`", added.label);
    }
    format!("changed schema of `{name}`")
}

impl Operation {
    /// Whether a changed operation differs only by additions to open wire
    /// enums and the new payloads those cases introduce. Runtime identity
    /// still includes every member of the published contract.
    #[must_use]
    pub fn extends_open_enums(&self, baseline: &Self) -> bool {
        if self.declaration != baseline.declaration
            || self.arguments != baseline.arguments
            || self.request != baseline.request
            || self.reply != baseline.reply
            || self.fails != baseline.fails
        {
            return false;
        }
        let mut added = false;
        for (name, old) in &baseline.schemas {
            let Some(new) = self.schemas.get(name) else {
                return false;
            };
            if old == new {
                continue;
            }
            let (Shape::OpenEnum(before), Shape::OpenEnum(after)) = (old, new) else {
                return false;
            };
            // Members are sorted by wire key. An existing tag keeps its payload.
            if !before.iter().all(|member| {
                after
                    .binary_search_by(|candidate| candidate.key.cmp(&member.key))
                    .is_ok_and(|index| after[index] == *member)
            }) {
                return false;
            }
            added = true;
        }
        added
    }

    /// Explain the first difference in each shared payload schema. The
    /// operation identity remains the authority for admission.
    pub fn schema_changes<'a>(&'a self, baseline: &'a Self) -> impl Iterator<Item = String> + 'a {
        baseline.schemas.iter().filter_map(|(name, before)| {
            let after = self.schemas.get(name)?;
            if before == after {
                return None;
            }
            Some(match (before, after) {
                (Shape::Record(old), Shape::Record(new)) => {
                    member_change(name, old, new, String::clone)
                }
                (Shape::Enum(old), Shape::Enum(new))
                | (Shape::OpenEnum(old), Shape::OpenEnum(new)) => {
                    member_change(name, old, new, |payload| match payload {
                        Payload::Unit => "unit".into(),
                        Payload::Single(value) => value.clone(),
                        Payload::Tuple(fields) => format!("({})", fields.join(", ")),
                        Payload::Record(fields) => fields
                            .iter()
                            .map(|field| format!("{}: {}", field.label, field.value))
                            .collect::<Vec<_>>()
                            .join(", "),
                    })
                }
                _ => format!("changed schema of `{name}`"),
            })
        })
    }

    /// Bounded wire identity used for both grant selection and dispatch.
    ///
    /// # Errors
    /// Returns an error if the contract cannot be encoded.
    pub fn identity(&self) -> Result<String, String> {
        let bytes = serde_json::to_vec(self).map_err(|error| error.to_string())?;
        let digest = Sha256::digest(bytes);
        let mut identity = format!("{}#1:", self.declaration);
        for byte in digest {
            write!(identity, "{byte:02x}").map_err(|error| error.to_string())?;
        }
        Ok(identity)
    }
}
