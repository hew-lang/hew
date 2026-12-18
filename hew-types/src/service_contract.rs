//! The portable contract of a concrete service operation. Local dispatch
//! numbers, storage layouts and source file names never enter this description.

use crate::data_plan::{DataKind, DataPayload, DataTable};
use crate::{DefTable, PointerWidth, ResolvedTy, TypeFactService};
use hew_codec::contract::{Contract, Key, Member, Payload, Shape, Signature, Table};
use std::collections::BTreeMap;

fn schema_table<T>(table: &DataTable, members: Vec<Member<T>>) -> Table<T> {
    Table {
        tagged: table.tagged,
        open: table.open,
        version: table.version,
        reserved: table.reserved.clone(),
        members,
    }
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
    ) -> Result<Contract, String> {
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
            let plans = self.data_plans(root, false)?;
            for (ty, plan) in plans.plans {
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
                    } => Shape::Record(schema_table(table, members(table, fields, name)?)),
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
                        Shape::Enum(schema_table(table, cases))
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
        let mut contract = Contract::single(
            declaration,
            Signature {
                arguments: names(arguments)?,
                request: names(request)?,
                reply: name(reply)?,
                fails,
            },
            schemas,
        )?;
        contract.retain_reachable();
        Ok(contract)
    }
}
