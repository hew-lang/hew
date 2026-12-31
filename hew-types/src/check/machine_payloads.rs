//! Check authored machine fields independently of step evaluation and purity.

use rustc_hash::{FxHashMap as HashMap, FxHashSet as HashSet};
use std::collections::BTreeMap;

use super::machine_normalize::{MachinePayloads, PayloadField};
use super::types::GenericRequirementKind;
use super::{Checker, SpanKey, Ty, VariantDef};
use crate::builtin_type::BuiltinTypeMarker;
use crate::error::{TypeError, TypeErrorKind};
use crate::value_class::ClassDeclarations;
use crate::{DeclarationMarker, NominalId, ResolvedTy};

enum PayloadFailure {
    NonData,
    NoIndependentCopy,
}

impl Checker {
    /// Check each declaration even when no step is reachable. When a machine
    /// argument comes from a generic helper, use the same instantiation graph
    /// that discharges the helper's other obligations at concrete calls.
    pub(super) fn check_machine_payloads(
        &mut self,
        machines: &[MachinePayloads],
        expressions: &HashMap<SpanKey, Ty>,
    ) {
        for machine in machines {
            let Some(&(state, _)) = self.machine_variant_ids.get(&machine.state_variant) else {
                continue;
            };
            let Some(id) = self.defs.owner(state).map(NominalId::of_declaration) else {
                continue;
            };
            let mut instances = BTreeMap::from([(Vec::new(), None)]);
            if self
                .type_defs
                .get(&id)
                .is_some_and(|def| !def.type_params.is_empty())
            {
                let mut owners = HashSet::from_iter([id]);
                for field in &machine.fields {
                    if let Some(&(variant, _)) = self.machine_variant_ids.get(&field.variant) {
                        if let Some(owner) = self.defs.owner(variant) {
                            owners.insert(NominalId::of_declaration(owner));
                        }
                    }
                }
                // Walk in source order so the first concrete mention owns a
                // staging error even if several expressions have that type.
                let mut sites: Vec<_> = expressions
                    .iter()
                    .chain(self.annotation_types.iter().map(|(key, (ty, _))| (key, ty)))
                    .collect();
                sites.sort_unstable_by_key(|(key, _)| *key);
                let mut seen = HashSet::default();
                for (site, ty) in sites
                    .into_iter()
                    .map(|(key, ty)| (Some(key), ty))
                    .chain(self.binding_types.values().map(|(ty, _)| (None, ty)))
                {
                    if let Ok(ty) = ResolvedTy::from_ty(&self.subst.resolve(ty)) {
                        self.collect_machine_instances(&ty, &owners, &mut seen, &mut |args| {
                            instances
                                .entry(args.to_vec())
                                .or_insert_with(|| site.cloned());
                        });
                    }
                }
            }
            for (args, site) in instances {
                let site = site.map(|key| {
                    (
                        key.start..key.end,
                        self.file_span_indices
                            .module_name(key.module_idx)
                            .map(str::to_owned),
                    )
                });
                let instance =
                    ResolvedTy::named_head(crate::TypeHead::of_declaration(&self.defs, id), args);
                let ty = instance.to_ty();
                let owners: Vec<_> = if ty.has_type_parameters() {
                    self.fn_sigs
                        .iter()
                        // A generated method's receiver is the machine
                        // template itself. Its calls do not introduce new
                        // payload obligations at every step or query.
                        .filter(|(function, _)| {
                            self.defs.owner(**function) != Some(id.declaration())
                        })
                        .filter_map(|(function, sig)| {
                            Self::ty_mentions_type_params(&ty, &sig.type_params)
                                .then_some(*function)
                        })
                        .collect()
                } else {
                    Vec::new()
                };
                for field in &machine.fields {
                    if let Some(error) = self.machine_payload_error(
                        field,
                        &instance,
                        site.as_ref()
                            .map(|(span, module)| (span, module.as_deref())),
                    ) {
                        self.errors.push(error);
                    } else {
                        for &owner in &owners {
                            self.record_owned_generic_requirement(
                                Some(owner),
                                GenericRequirementKind::MachinePayload(Box::new(field.clone())),
                                &ty,
                                &field.span,
                            );
                        }
                    }
                }
            }
        }
    }

    /// Find instances in annotations as well as stored members of generic
    /// wrappers. A recursive member may still name a machine directly.
    fn collect_machine_instances(
        &self,
        ty: &ResolvedTy,
        owners: &HashSet<NominalId>,
        seen: &mut HashSet<ResolvedTy>,
        record: &mut impl FnMut(&[ResolvedTy]),
    ) {
        if !seen.insert(ty.clone()) {
            return;
        }
        visit_instances(ty, &mut |id, args| {
            if owners.contains(&id) {
                record(args);
            } else if !args.is_empty() {
                let declarations = self.class_declarations();
                if let Some(decl) = declarations.declared_type(id) {
                    if let Ok(members) = declarations.instantiate_members(&decl, args) {
                        for member in members {
                            if super::declaration_walk_terminates(
                                &member,
                                super::TypeDefView::new(
                                    &self.defs,
                                    &self.type_defs,
                                    &self.registry.associated_types,
                                ),
                            ) {
                                self.collect_machine_instances(&member, owners, seen, record);
                            } else {
                                visit_instances(&member, &mut |owner, arguments| {
                                    if owners.contains(&owner) {
                                        record(arguments);
                                    }
                                });
                            }
                        }
                    }
                }
            }
        });
    }

    pub(super) fn machine_payload_error(
        &self,
        field: &PayloadField,
        instance: &ResolvedTy,
        site: Option<(&hew_parser::ast::Span, Option<&str>)>,
    ) -> Option<TypeError> {
        let ResolvedTy::Named { args, .. } = instance else {
            return None;
        };
        let &(variant, module) = self.machine_variant_ids.get(&field.variant)?;
        let owner = NominalId::of_declaration(self.defs.owner(variant)?);
        let def = self.type_defs.get(&owner)?;
        let VariantDef::Struct(fields) = def.variants.get(self.defs.name(variant).as_str())? else {
            return None;
        };
        let (_, ty) = fields
            .iter()
            .find(|(name, _)| name == field.name.name.as_str())?;
        let ty = ResolvedTy::from_ty(ty).ok()?;
        let concrete = self
            .registry
            .associated_types
            .instantiate_resolved_member(&ty, &def.type_params, args)
            .ok()?;
        let (forbidden, reason) = self.forbidden_payload(&concrete, &mut HashSet::default())?;
        let path = if concrete == forbidden {
            String::new()
        } else {
            format!(" through `{}`", concrete.user_facing())
        };
        let mut error = TypeError::new(
            TypeErrorKind::MachineDeclaration,
            field.span.clone(),
            format!(
                "machine `{}` {} `{}` field `{}` holds `{}`{path}",
                instance.user_facing(),
                field.category,
                field.owner,
                field.name,
                forbidden.user_facing()
            ),
        );
        if Some(module) != self.defs.root_module() {
            error.source_module = Some(self.defs.module_path(module).to_owned());
        }
        if matches!(reason, PayloadFailure::NoIndependentCopy) {
            error
                .message
                .push_str(", which has no independent value copy for a machine step");
            if concrete != ty {
                if let Some((span, module)) = site {
                    error.span = span.clone();
                    error.source_module = module.map(str::to_owned);
                }
            }
        } else {
            error.message.push_str(". Machines can hold only data");
        }
        Some(error.with_suggestion(
            "store an identifier here and keep the value in the code that steps the machine",
        ))
    }

    fn forbidden_payload(
        &self,
        ty: &ResolvedTy,
        seen: &mut HashSet<ResolvedTy>,
    ) -> Option<(ResolvedTy, PayloadFailure)> {
        if !seen.insert(ty.clone()) {
            return None;
        }
        let nested = match ty {
            ResolvedTy::Named {
                head,
                args,
                is_opaque,
            } => {
                let builtin = head.builtin().or_else(|| {
                    head.nominal()
                        .and_then(|id| self.defs.declared_builtin(id.declaration()))
                });
                if *is_opaque
                    || head.is_actor()
                    || builtin.is_some_and(|kind| {
                        kind.handle_family().is_some()
                            || matches!(
                                kind.marker(),
                                BuiltinTypeMarker::Resource | BuiltinTypeMarker::Linear
                            )
                    })
                {
                    return Some((ty.clone(), PayloadFailure::NonData));
                }
                let declarations = self.class_declarations();
                let declaration = head
                    .declaration(&self.defs)
                    .and_then(|id| declarations.declared_type(id));
                if declaration
                    .as_ref()
                    .is_some_and(|decl| decl.is_opaque || decl.marker != DeclarationMarker::None)
                {
                    return Some((ty.clone(), PayloadFailure::NonData));
                }
                // Carriers store their arguments. A source type can instead
                // have phantom parameters that never occur in a field.
                if builtin.is_some() || declaration.is_none() {
                    if let Some(found) = args
                        .iter()
                        .find_map(|arg| self.forbidden_payload(arg, seen))
                    {
                        return Some(found);
                    }
                }
                // Distinct substitutions of one declaration are legitimate,
                // but the class checker rejects cycles that grow an argument
                // indefinitely. Do not expand such a cycle again here.
                if !args.is_empty()
                    && !super::declaration_walk_terminates(
                        ty,
                        super::TypeDefView::new(
                            &self.defs,
                            &self.type_defs,
                            &self.registry.associated_types,
                        ),
                    )
                    && matches!(
                        crate::value_class::classify_ty(
                            ty,
                            &crate::value_class::ClassContext::new(&declarations)
                        ),
                        Err(crate::value_class::ClassError::RecursiveInstantiation { .. })
                    )
                {
                    return None;
                }
                declaration.and_then(|declaration| {
                    declarations
                        .instantiate_members(&declaration, args)
                        .ok()?
                        .iter()
                        .find_map(|member| self.forbidden_payload(member, seen))
                })
            }
            ResolvedTy::CancellationToken | ResolvedTy::Task(_) => {
                Some((ty.clone(), PayloadFailure::NonData))
            }
            ResolvedTy::Tuple(elements)
            | ResolvedTy::Closure {
                captures: elements, ..
            } => elements
                .iter()
                .find_map(|element| self.forbidden_payload(element, seen)),
            ResolvedTy::Array(element, _) | ResolvedTy::Slice(element) => {
                self.forbidden_payload(element, seen)
            }
            _ => None,
        };
        nested.or_else(|| {
            // Query the same copy recipe used to stage a mutable receiver.
            // Abstract parameters are checked again on substitution.
            let declarations = self.class_declarations();
            let context = crate::value_class::ClassContext::new(&declarations);
            matches!(
                crate::value_class::classify_ty(ty, &context),
                Ok((_, crate::CloneKind::None))
            )
            .then(|| (ty.clone(), PayloadFailure::NoIndependentCopy))
        })
    }
}

fn visit_instances(ty: &ResolvedTy, visit: &mut impl FnMut(NominalId, &[ResolvedTy])) {
    match ty {
        ResolvedTy::Named { head, args, .. } => {
            if let Some(id) = head.nominal() {
                visit(id, args);
            }
            for arg in args {
                visit_instances(arg, visit);
            }
        }
        ResolvedTy::Tuple(elements) => {
            for element in elements {
                visit_instances(element, visit);
            }
        }
        ResolvedTy::Array(element, _) | ResolvedTy::Slice(element) | ResolvedTy::Task(element) => {
            visit_instances(element, visit);
        }
        ResolvedTy::Function { params, ret, .. } | ResolvedTy::Closure { params, ret, .. } => {
            for param in params {
                visit_instances(&param.ty, visit);
            }
            visit_instances(ret, visit);
        }
        _ => {}
    }
}
