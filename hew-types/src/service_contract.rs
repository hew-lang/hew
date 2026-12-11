//! The portable contract of a concrete service operation. Local dispatch
//! numbers, storage layouts and source file names never enter this description.

use crate::data_plan::{DataKind, DataPayload, DataTable};
use crate::{DefTable, PointerWidth, ResolvedTy, TypeFactService};
use serde::Serialize;
use sha2::{Digest, Sha256};
use std::collections::BTreeMap;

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
}

#[derive(Debug, PartialEq, Serialize)]
enum Payload {
    Unit,
    Single(String),
    Tuple(Vec<String>),
    Record(Vec<Member<String>>),
}

#[derive(Debug, PartialEq, Serialize)]
struct Member<T> {
    key: Key,
    flags: u32,
    value: T,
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
        *nominal = crate::NominalHead::new(
            nominal.id,
            &defs.dotted_declaration_path(nominal.id.declaration()),
        );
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
                    } => Shape::Enum(members(table, variants, |payload| {
                        Ok(match payload {
                            DataPayload::Unit => Payload::Unit,
                            DataPayload::Single(value) => Payload::Single(name(value)?),
                            DataPayload::Tuple(fields) => Payload::Tuple(names(fields)?),
                            DataPayload::Record { table, fields } => {
                                Payload::Record(members(table, fields, name)?)
                            }
                        })
                    })?),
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

impl Operation {
    /// Bounded wire identity used for both grant selection and dispatch.
    ///
    /// # Errors
    /// Returns an error if the contract cannot be encoded.
    pub fn identity(&self) -> Result<String, String> {
        let bytes = serde_json::to_vec(self).map_err(|error| error.to_string())?;
        let digest = Sha256::digest(bytes);
        use std::fmt::Write as _;
        let mut identity = format!("{}#1:", self.declaration);
        for byte in digest {
            write!(identity, "{byte:02x}").map_err(|error| error.to_string())?;
        }
        Ok(identity)
    }
}
