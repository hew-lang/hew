//! Check authored machine fields independently of step evaluation and purity.

use std::collections::{BTreeSet, HashMap, HashSet};

use super::machine_normalize::{MachinePayloads, PayloadField};
use super::types::GenericRequirementKind;
use super::{Checker, SpanKey, Ty, VariantDef};
use crate::builtin_type::BuiltinTypeMarker;
use crate::error::{TypeError, TypeErrorKind};
use crate::value_class::ClassDeclarations;
use crate::{DeclarationMarker, NominalId, ResolvedTy};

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
            let mut instances = BTreeSet::from([Vec::new()]);
            if self
                .type_defs
                .get(&id)
                .is_some_and(|def| !def.type_params.is_empty())
            {
                let mut owners = HashSet::from([id]);
                for field in &machine.fields {
                    if let Some(&(variant, _)) = self.machine_variant_ids.get(&field.variant) {
                        if let Some(owner) = self.defs.owner(variant) {
                            owners.insert(NominalId::of_declaration(owner));
                        }
                    }
                }
                let mut seen = HashSet::new();
                for ty in expressions
                    .values()
                    .chain(self.annotation_types.values().map(|(ty, _)| ty))
                    .chain(self.binding_types.values().map(|(ty, _)| ty))
                {
                    if let Ok(ty) = ResolvedTy::from_ty(&self.subst.resolve(ty)) {
                        self.collect_machine_instances(&ty, &owners, &mut seen, &mut instances);
                    }
                }
            }
            for args in instances {
                let instance =
                    ResolvedTy::named_head(crate::TypeHead::of_declaration(&self.defs, id), args);
                let ty = instance.to_ty();
                let owners: Vec<_> = if ty.has_type_parameters() {
                    self.fn_sigs
                        .iter()
                        .filter_map(|(id, sig)| {
                            Self::ty_mentions_type_params(&ty, &sig.type_params).then_some(*id)
                        })
                        .collect()
                } else {
                    Vec::new()
                };
                for field in &machine.fields {
                    if let Some(error) = self.machine_payload_error(field, &instance) {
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
        instances: &mut BTreeSet<Vec<ResolvedTy>>,
    ) {
        if !seen.insert(ty.clone()) {
            return;
        }
        visit_instances(ty, &mut |id, args| {
            if owners.contains(&id) {
                instances.insert(args.to_vec());
            } else if !args.is_empty() {
                let declarations = self.class_declarations();
                if let Some(decl) = declarations.declared_type(id) {
                    if let Ok(members) = declarations.instantiate_members(&decl, args) {
                        for member in members {
                            if super::declaration_walk_terminates(
                                &member,
                                super::TypeDefView::new(&self.defs, &self.type_defs),
                            ) {
                                self.collect_machine_instances(&member, owners, seen, instances);
                            } else {
                                visit_instances(&member, &mut |owner, arguments| {
                                    if owners.contains(&owner) {
                                        instances.insert(arguments.to_vec());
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
        let concrete = crate::resolved_ty::substitute_type_params(&ty, &def.type_params, args);
        let forbidden = self.forbidden_payload(&concrete, &mut HashSet::new())?;
        let path = if concrete == forbidden {
            String::new()
        } else {
            format!(" through `{}`", concrete.user_facing())
        };
        let mut error = TypeError::new(
            TypeErrorKind::MachineDeclaration,
            field.span.clone(),
            format!(
                "machine `{}` {} `{}` field `{}` holds `{}`{path}. Machines can hold only data",
                instance.user_facing(), field.category, field.owner, field.name, forbidden.user_facing()
            ),
        ).with_suggestion("store an identifier here and keep the resource or handle in the code that steps the machine");
        if Some(module) != self.defs.root_module() {
            error.source_module = Some(self.defs.module_path(module).to_owned());
        }
        Some(error)
    }

    fn forbidden_payload(
        &self,
        ty: &ResolvedTy,
        seen: &mut HashSet<ResolvedTy>,
    ) -> Option<ResolvedTy> {
        if !seen.insert(ty.clone()) {
            return None;
        }
        match ty {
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
                    return Some(ty.clone());
                }
                let declarations = self.class_declarations();
                let declaration = head
                    .declaration(&self.defs)
                    .and_then(|id| declarations.declared_type(id));
                if declaration
                    .as_ref()
                    .is_some_and(|decl| decl.is_opaque || decl.marker != DeclarationMarker::None)
                {
                    return Some(ty.clone());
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
                        super::TypeDefView::new(&self.defs, &self.type_defs),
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
                declarations
                    .instantiate_members(declaration.as_deref()?, args)
                    .ok()?
                    .iter()
                    .find_map(|member| self.forbidden_payload(member, seen))
            }
            ResolvedTy::CancellationToken | ResolvedTy::Task(_) | ResolvedTy::Generator { .. } => {
                Some(ty.clone())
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
        }
    }
}

pub(super) fn visit_instances(ty: &ResolvedTy, visit: &mut impl FnMut(NominalId, &[ResolvedTy])) {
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
