//! The portable contract of a concrete service operation. Local dispatch
//! numbers, storage layouts and source file names never enter this description.

use crate::data_plan::{DataKind, DataPayload, DataTable};
use crate::{DefTable, PointerWidth, ResolvedTy, TypeFactService};
use hew_codec::contract::{Contract, Key, Member, Payload, Shape, Signature, Table};
use std::collections::{BTreeMap, BTreeSet};

/// The start of the refusal for two payload declarations with one name.
pub const AMBIGUOUS_NAME: &str = "ambiguous wire name";
/// How to resolve that refusal, for service contracts and metadata keys.
pub const AMBIGUOUS_NAME_HELP: &str = "give the payload types distinct declaration names; for a dependency's type, declare a `#[wire]` type of your own with its fields and convert where it is used";

/// A contract names each payload by its declared name alone, so adding an
/// operation never renames the payloads of another. Two declarations with
/// one name cannot share a contract.
#[derive(Debug, Default)]
pub struct Payloads(BTreeMap<hew_parser::ast::Symbol, BTreeSet<crate::NominalId>>);

impl Payloads {
    /// Record every declaration named by one emitted type, without following
    /// its members: each member that reaches the contract has its own schema.
    fn record(&mut self, defs: &DefTable, ty: &ResolvedTy) {
        let children = match ty {
            ResolvedTy::Named { head, args, .. } => {
                if let crate::TypeHead::Nominal(nominal) | crate::TypeHead::Actor(nominal) = head {
                    self.0
                        .entry(defs.name(nominal.id.declaration()))
                        .or_default()
                        .insert(nominal.id);
                }
                args
            }
            ResolvedTy::Tuple(items) => items,
            ResolvedTy::Array(element, _) => return self.record(defs, element),
            _ => return,
        };
        for child in children {
            self.record(defs, child);
        }
    }

    /// Join the declarations another operation reaches.
    pub fn extend(&mut self, other: &Self) {
        for (name, ids) in &other.0 {
            self.0.entry(*name).or_default().extend(ids);
        }
    }

    /// Follow each declaration's encoded members once, for a generic family
    /// that has no concrete contract yet. A `#[serial(skip)]` member never
    /// reaches the wire, so it names nothing. Concrete services and metadata
    /// keys record what their contract emits instead.
    pub fn collect(&mut self, ty: &ResolvedTy, facts: &TypeFactService) {
        let children = match ty {
            ResolvedTy::Named { head, args, .. } => {
                if let crate::TypeHead::Nominal(nominal) | crate::TypeHead::Actor(nominal) = head {
                    let name = facts.defs().name(nominal.id.declaration());
                    let first = self.0.entry(name).or_default().insert(nominal.id);
                    if first && matches!(head, crate::TypeHead::Nominal(_)) {
                        for member in encoded_members(ty, nominal.id, facts) {
                            self.collect(&member, facts);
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

    /// # Errors
    /// One contract or standalone module cannot name two types alike.
    pub fn require_flat(&self, defs: &DefTable) -> Result<(), String> {
        for (name, ids) in &self.0 {
            let mut ids = ids.iter();
            if let (Some(a), Some(b)) = (ids.next(), ids.next()) {
                return Err(format!(
                    "{AMBIGUOUS_NAME} `{name}`: `{}` and `{}`",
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

/// The plans a root's encoding reaches. A `#[serial(skip)]` member is
/// planned for its codec but never crosses the wire, so the types only it
/// names stay out of the contract and cannot clash with a payload's name.
fn encoded_plans(
    plans: crate::data_plan::DataPlans,
) -> Vec<(ResolvedTy, crate::data_plan::DataPlan<(), ()>)> {
    let crate::data_plan::DataPlans { root, mut plans } = plans;
    let encoded = |table: &DataTable, values: &[ResolvedTy]| {
        table
            .encode_members(crate::CodecFormat::Cbor)
            .into_iter()
            .filter_map(|index| values.get(index).cloned())
            .collect::<Vec<_>>()
    };
    let mut reached = Vec::new();
    let mut work = vec![root];
    let mut seen = BTreeSet::new();
    while let Some(ty) = work.pop() {
        if !seen.insert(ty.clone()) {
            continue;
        }
        let Some(plan) = plans.remove(&ty) else {
            continue;
        };
        let children = match &plan.kind {
            DataKind::Record {
                table: Some(table),
                fields,
                ..
            } => encoded(table, fields),
            DataKind::Enum {
                table, variants, ..
            } => table
                .encode_members(crate::CodecFormat::Cbor)
                .into_iter()
                .filter_map(|index| variants.get(index))
                .flat_map(|payload| match payload {
                    DataPayload::Record { table, fields } => encoded(table, fields),
                    other => other.types().to_vec(),
                })
                .collect(),
            _ => plan.children().into_iter().cloned().collect(),
        };
        work.extend(children);
        reached.push((ty, plan));
    }
    reached
}

/// The member types a value of a nominal type carries on the wire.
fn encoded_members(
    ty: &ResolvedTy,
    id: crate::NominalId,
    facts: &TypeFactService,
) -> Vec<ResolvedTy> {
    let layout = facts.context().serial_layout(id);
    let member = |index: usize| layout.and_then(|layout| layout.members.get(index));
    let skipped = |member: Option<&crate::data_shape::SerialMember>| {
        member.is_some_and(|member| member.flags & hew_codec::Member::SKIP != 0)
    };
    if let Ok((_, fields)) = facts.record_fields(ty) {
        return fields
            .into_iter()
            .enumerate()
            .filter(|(index, _)| !skipped(member(*index)))
            .map(|(_, (_, ty))| ty)
            .collect();
    }
    if let Ok(variants) = facts.data_variants(ty) {
        return variants
            .into_iter()
            .enumerate()
            .flat_map(|(index, variant)| {
                variant
                    .fields
                    .into_iter()
                    .enumerate()
                    .filter(move |(field, _)| {
                        !skipped(member(index).and_then(|member| member.fields.get(*field)))
                    })
                    .map(|(_, (_, ty))| ty)
            })
            .collect();
    }
    facts
        .context()
        .declarations()
        .get(&id)
        .map(|declaration| declaration.members.clone())
        .unwrap_or_default()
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
        let mut contract: Option<Contract> = None;
        for handler in protocol.handlers.iter().filter(|h| h.wire) {
            let request = handler
                .param_tys
                .iter()
                .map(substitute)
                .collect::<Result<Vec<_>, _>>()?;
            let reply = substitute(&handler.return_ty)?;
            let operation =
                self.service_operation(handler, public, &request, &reply, width, &mut payloads)?;
            // Name both declarations before the merge finds their schemas differ.
            payloads.require_flat(self.defs())?;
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
    /// Returns an error if a payload cannot be planned. Each declaration the
    /// operation's contract names is added to `payloads`; the caller refuses
    /// two with one name across the whole service.
    pub fn service_operation(
        &self,
        handler: &crate::ActorHandlerDescriptor,
        arguments: &[ResolvedTy],
        request: &[ResolvedTy],
        reply: &ResolvedTy,
        width: PointerWidth,
        payloads: &mut Payloads,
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
        // The fingerprint covers each member's name with its number, so two
        // same-typed fields that exchange numbers name different schemas.
        let contract = self.wire_operation(
            ("hew.meta.v1", false),
            &[],
            &[],
            value,
            width,
            &mut payloads,
        )?;
        payloads.require_flat(self.defs())?;
        contract.encode()
    }

    fn wire_operation(
        &self,
        (declaration, fails): (&str, bool),
        arguments: &[ResolvedTy],
        request: &[ResolvedTy],
        reply: &ResolvedTy,
        width: PointerWidth,
        payloads: &mut Payloads,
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
            for (ty, plan) in encoded_plans(plans) {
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
                payloads.record(self.defs(), &ty);
                if let Some(previous) = schemas.get(&key) {
                    if previous != &shape {
                        // Two declarations with one name: name them both.
                        payloads.require_flat(self.defs())?;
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
