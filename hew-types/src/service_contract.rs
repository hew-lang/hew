//! The portable contract of a concrete service operation. Local dispatch
//! numbers, storage layouts and source file names never enter this description.

use crate::data_plan::{DataKind, DataPayload, DataTable};
use crate::{DefTable, PointerWidth, ResolvedTy, TypeFactService};
use hew_codec::contract::{Contract, Key, Member, Payload, Shape, Signature, Table};
use std::collections::{BTreeMap, BTreeSet};

/// Flat projections keep their public names. When two declarations share
/// one spelling, their checked module paths distinguish every graph edge.
#[derive(Debug, Default)]
pub struct Payloads(BTreeMap<hew_parser::ast::Symbol, BTreeSet<crate::NominalId>>);

impl Payloads {
    /// Follow each declaration once, including recursive schemas.
    pub fn collect(&mut self, ty: &ResolvedTy, facts: &TypeFactService) {
        let children = match ty {
            ResolvedTy::Named { head, args, .. } => {
                if let crate::TypeHead::Nominal(nominal) = head {
                    let name = facts.defs().name(nominal.id.declaration());
                    if self.0.entry(name).or_default().insert(nominal.id) {
                        if let Some(declaration) = facts.context().declarations().get(&nominal.id) {
                            for member in &declaration.members {
                                self.collect(member, facts);
                            }
                        }
                    }
                }
                args
            }
            ResolvedTy::Tuple(items) => items,
            ResolvedTy::Array(element, _) => return self.collect(element, facts),
            _ => return,
        };
        for child in children {
            self.collect(child, facts);
        }
    }

    pub fn declarations(&self) -> impl Iterator<Item = crate::NominalId> + '_ {
        self.0.values().flatten().copied()
    }

    #[must_use]
    pub fn contains(&self, defs: &DefTable, id: crate::NominalId) -> bool {
        self.0
            .get(&defs.name(id.declaration()))
            .is_some_and(|ids| ids.contains(&id))
    }

    #[must_use]
    pub fn has_name(&self, name: hew_parser::ast::Symbol) -> bool {
        self.0.contains_key(&name)
    }

    #[must_use]
    pub fn name(&self, defs: &DefTable, id: crate::NominalId) -> String {
        let name = defs.name(id.declaration());
        if self.0.get(&name).is_some_and(|ids| ids.len() > 1) {
            defs.dotted_declaration_path(id.declaration())
        } else {
            name.to_string()
        }
    }

    /// # Errors
    /// A standalone module cannot declare two types with one name.
    pub fn require_flat(&self, defs: &DefTable) -> Result<(), String> {
        for (name, ids) in &self.0 {
            let mut ids = ids.iter();
            if let (Some(a), Some(b)) = (ids.next(), ids.next()) {
                return Err(format!(
                    "ambiguous wire name `{name}`: `{}` and `{}`",
                    defs.path(a.declaration()),
                    defs.path(b.declaration())
                ));
            }
        }
        Ok(())
    }
}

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

fn clear_labels<T>(members: &mut [Member<T>]) {
    for member in members {
        member.label.clear();
    }
}

fn portable(defs: &DefTable, payloads: &Payloads, ty: &crate::Ty) -> crate::Ty {
    let mut ty = ty.map_children_pub(&|child| portable(defs, payloads, child));
    if let crate::Ty::Named {
        head: crate::TypeHead::Nominal(nominal) | crate::TypeHead::Actor(nominal),
        ..
    } = &mut ty
    {
        *nominal = crate::NominalHead::new(nominal.id, &payloads.name(defs, nominal.id));
    }
    ty
}

impl TypeFactService {
    pub(crate) fn service_descriptor(
        &self,
        protocol: &crate::ActorProtocolDescriptor,
        parameters: &[crate::ParamHead],
        arguments: &[ResolvedTy],
        width: PointerWidth,
    ) -> Result<Vec<u8>, String> {
        let substitute = |ty: &ResolvedTy| {
            self.instantiate_member(ty, parameters, arguments)
                .map_err(|error| error.to_string())
        };
        let public = protocol
            .service_interface
            .as_ref()
            .map(|(_, args)| args.iter().map(substitute).collect::<Result<Vec<_>, _>>())
            .transpose()?;
        let public = public.as_deref().unwrap_or(arguments);
        let mut payloads = Payloads::default();
        let mut handlers = Vec::new();
        for handler in protocol.handlers.iter().filter(|h| h.wire) {
            let request = handler
                .param_tys
                .iter()
                .map(substitute)
                .collect::<Result<Vec<_>, _>>()?;
            let reply = substitute(&handler.return_ty)?;
            for ty in request.iter().chain([&reply]) {
                payloads.collect(ty, self);
            }
            handlers.push((handler, request, reply));
        }
        for ty in public {
            payloads.collect(ty, self);
        }
        let mut contract: Option<Contract> = None;
        for (handler, request, reply) in handlers {
            let operation =
                self.service_operation(handler, public, &request, &reply, width, &payloads)?;
            if let Some(graph) = &mut contract {
                graph.extend(operation)?;
            } else {
                contract = Some(operation);
            }
        }
        contract.ok_or("empty service contract")?.encode()
    }

    /// Describe a checked, fully substituted handler using the codec's own plans.
    ///
    /// # Errors
    /// Returns an error if a payload cannot be planned or has ambiguous names.
    pub fn service_operation(
        &self,
        handler: &crate::ActorHandlerDescriptor,
        arguments: &[ResolvedTy],
        request: &[ResolvedTy],
        reply: &ResolvedTy,
        width: PointerWidth,
        payloads: &Payloads,
    ) -> Result<Contract, String> {
        self.wire_operation(
            (&handler.wire_declaration, handler.declared_failure),
            arguments,
            request,
            reply,
            width,
            payloads,
        )
    }

    /// Metadata uses the same portable graph and reachability rules as a
    /// service reply, with a fixed operation independent of the key name.
    pub(crate) fn metadata_contract(
        &self,
        value: &ResolvedTy,
        width: PointerWidth,
    ) -> Result<Vec<u8>, String> {
        let mut payloads = Payloads::default();
        payloads.collect(value, self);
        let mut contract =
            self.wire_operation(("hew.meta.v1", false), &[], &[], value, width, &payloads)?;
        // Service offers retain diagnostic labels. Metadata fingerprints
        // follow Member equality: only the encoded key, flags and value
        // identify a member, including fields inside enum variants.
        for shape in contract.schemas.values_mut() {
            match shape {
                Shape::Record(table) => clear_labels(&mut table.members),
                Shape::Enum(table) => {
                    clear_labels(&mut table.members);
                    for case in &mut table.members {
                        if let Payload::Record(fields) = &mut case.value {
                            clear_labels(fields);
                        }
                    }
                }
                _ => {}
            }
        }
        contract.encode()
    }

    fn wire_operation(
        &self,
        (declaration, fails): (&str, bool),
        arguments: &[ResolvedTy],
        request: &[ResolvedTy],
        reply: &ResolvedTy,
        width: PointerWidth,
        payloads: &Payloads,
    ) -> Result<Contract, String> {
        let name = |ty: &ResolvedTy| {
            ResolvedTy::from_ty(&portable(self.defs(), payloads, &ty.to_ty()))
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
                    DataKind::Tuple(fields) => Shape::Tuple(names(fields)?),
                    DataKind::Record {
                        table: None,
                        fields,
                        ..
                    } => Shape::PositionalRecord(names(fields)?),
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
