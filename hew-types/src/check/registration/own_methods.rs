//! The methods an `impl Trait for Type` leaves out and takes from the type.
//!
//! `impl Labelled for Card {}` fills `Labelled.label` with the `label` that
//! `Card` declares itself. An impl can precede the type's own methods, so
//! registration notes what each impl leaves out and the slots are filled once
//! every signature is known.
#[allow(
    clippy::wildcard_imports,
    reason = "submodules mirror the legacy check namespace during the split"
)]
use super::*;
use crate::check::dispatch_table::MethodOwner;
use crate::check::scope::{Namespace, Resolution};
use crate::type_facts::ImplMethodSlot;

/// One impl's omitted methods.
#[derive(Debug, Clone)]
pub(in crate::check) struct OmittedMethods {
    trait_name: String,
    trait_ref: TraitRef,
    target: Ty,
    params: Vec<crate::ParamHead>,
    bounds: ParamBounds,
    span: Span,
    file: Option<crate::ModuleId>,
    module: Option<String>,
    file_index: u32,
    /// Methods the impl must have.
    required: Vec<String>,
    /// Methods a default or a supertrait's impl supplies otherwise.
    optional: Vec<String>,
}

/// An impl a type needs to meet a bound.
struct WantedImpl {
    trait_id: crate::DefId,
    header: String,
    /// Required methods the type's own methods supply.
    own: Vec<String>,
    /// Members the impl has to write.
    written: Vec<String>,
    /// How the type's own methods differ from the trait's.
    unfit: Vec<String>,
}

/// Why a type's own method cannot fill a slot.
enum Unfit {
    /// The type declares no such method, or only a built-in one.
    Absent { built_in: bool },
    /// It declares one that differs from the trait's.
    Differs(String),
}

impl Checker {
    /// Note the methods `id` leaves out. `missing` holds the ones no other
    /// impl supplies.
    pub(super) fn note_omitted_methods(
        &mut self,
        id: &ImplDecl,
        trait_ref: &TraitRef,
        span: &Span,
        missing: Vec<String>,
    ) {
        let (Some(target), Some(bound)) = (self.current_impl_target(), &id.trait_bound) else {
            return;
        };
        let optional: Vec<String> = self
            .trait_info(trait_ref.trait_id)
            .into_iter()
            .flat_map(|info| &info.methods)
            .map(|method| method.name.to_string())
            .filter(|name| {
                !missing.contains(name)
                    && !id
                        .methods
                        .iter()
                        .any(|method| method.name.name.as_str() == name)
            })
            .collect();
        if missing.is_empty() && optional.is_empty() {
            return;
        }
        let params =
            self.source_parameter_heads(id.type_params.as_deref().unwrap_or_default(), span);
        let bounds = self.collect_type_param_bounds(
            id.type_params.as_ref(),
            id.where_clause.as_ref(),
            &mut Vec::new(),
        );
        self.omitted_methods.push(OmittedMethods {
            trait_name: bound.path.to_string(),
            trait_ref: trait_ref.clone(),
            target,
            params,
            bounds,
            span: span.clone(),
            file: self.current_declaration_module(),
            module: self.current_module.clone(),
            file_index: self.current_module_idx,
            required: missing,
            optional,
        });
    }

    /// Fill what the registered impls leave out from the methods their types
    /// declare, and report what is still missing.
    pub(in crate::check) fn fill_omitted_methods(&mut self) {
        let omitted = std::mem::take(&mut self.omitted_methods);
        let saved_module = self.current_module.clone();
        let saved_index = self.current_module_idx;
        for implementation in omitted {
            self.current_module.clone_from(&implementation.module);
            self.current_module_idx = implementation.file_index;
            self.current_type_param_bounds
                .push(implementation.bounds.clone());
            self.fill_impl(&implementation);
            self.current_type_param_bounds.pop();
        }
        self.current_module = saved_module;
        self.current_module_idx = saved_index;
    }

    fn fill_impl(&mut self, implementation: &OmittedMethods) {
        let mut missing = Vec::new();
        let mut built_in = Vec::new();
        for name in &implementation.required {
            match self.own_method_for(implementation, name) {
                Ok(declaration) => self.fill_slot(implementation, name, declaration),
                Err(Unfit::Absent { built_in: is }) => {
                    missing.push(name.clone());
                    if is {
                        built_in.push(name.clone());
                    }
                }
                Err(Unfit::Differs(difference)) => {
                    self.report_unfit_method(implementation, name, &difference);
                }
            }
        }
        for name in &implementation.optional {
            if let Ok(declaration) = self.own_method_for(implementation, name) {
                self.fill_slot(implementation, name, declaration);
            }
        }
        if missing.is_empty() {
            return;
        }
        let type_name = implementation.target.user_facing().to_string();
        self.report_missing_impl_methods(
            &implementation.trait_name,
            &type_name,
            missing,
            &implementation.span,
        );
        if let ([name, ..], Some(error)) = (built_in.as_slice(), self.errors.last_mut()) {
            error.suggestions.push(format!(
                "`{name}` on `{type_name}` is built in; write `{name}` in this impl and call \
                 `self.{name}` from it"
            ));
        }
    }

    /// The type's own method `name`, if it can fill the slot of that name.
    fn own_method_for(
        &mut self,
        implementation: &OmittedMethods,
        name: &str,
    ) -> Result<crate::DefId, Unfit> {
        let target = &implementation.target;
        let absent = Unfit::Absent { built_in: false };
        if !matches!(target, Ty::Named { head, .. } if !matches!(head, crate::TypeHead::Param(_))) {
            return Err(absent);
        }
        let Some(own) = self.receiver_signature(target, name) else {
            return Err(absent);
        };
        let declaration = match &own.impl_method {
            Some(origin) if origin.is_inherent => origin.declaration,
            Some(_) => return Err(absent),
            None => return Err(Unfit::Absent { built_in: true }),
        };
        if self
            .fn_sigs
            .get(&declaration)
            .is_some_and(|signature| signature.extern_symbol.is_some())
        {
            return Err(Unfit::Absent { built_in: true });
        }
        if implementation
            .file
            .is_some_and(|file| !self.declaration_is_visible_from(declaration, file))
        {
            return Err(Unfit::Differs("is private to its module".to_string()));
        }
        match self.own_method_difference(implementation, name, &own, declaration) {
            Some(difference) => Err(Unfit::Differs(difference)),
            None => Ok(declaration),
        }
    }

    /// How the type's own method differs from what the trait declares, if a
    /// call through the trait could tell.
    fn own_method_difference(
        &mut self,
        implementation: &OmittedMethods,
        name: &str,
        own: &FnSig,
        declaration: crate::DefId,
    ) -> Option<String> {
        let trait_ref = &implementation.trait_ref;
        let trait_name = &implementation.trait_name;
        let declared = self
            .trait_method_ids_of(trait_ref.trait_id, name)
            .and_then(|(_, method)| self.fn_sigs.get(&method).cloned())?;
        let arguments: HashMap<_, _> = self
            .trait_info(trait_ref.trait_id)?
            .type_params
            .iter()
            .copied()
            .zip(trait_ref.args.iter().cloned())
            .collect();
        let own_parameters = self
            .impl_method_binders
            .get(&declaration)
            .map(|binders| binders.method_params.clone())
            .unwrap_or_default();
        if let Some(difference) = shape_difference(trait_name, &declared, own, own_parameters.len())
        {
            return Some(difference);
        }
        let expect = |checker: &Self, ty: &Ty| {
            let projected = checker.substitute_trait_sig_for_impl(
                ty,
                &implementation.target,
                &arguments,
                false,
            );
            checker.normalize_for_use(&Self::rename_method_type_params(
                &projected,
                &declared.type_params,
                &own_parameters,
            ))
        };
        for (index, (parameter, own_parameter)) in
            declared.params.iter().zip(&own.params).enumerate()
        {
            let expected = expect(self, &parameter.ty);
            let position = index + 1;
            if self.normalize_for_use(&own_parameter.ty) != expected {
                return Some(format!(
                    "takes `{}` as parameter {position}, but `{trait_name}` declares `{}`",
                    own_parameter.ty.user_facing(),
                    expected.user_facing()
                ));
            }
            if own_parameter.ownership != parameter.ownership {
                let mode = |ownership| match ownership {
                    crate::ParameterOwnership::Borrow => "borrows",
                    crate::ParameterOwnership::Consume => "consumes",
                };
                return Some(format!(
                    "{} parameter {position}, but `{trait_name}` {} it",
                    mode(own_parameter.ownership),
                    mode(parameter.ownership)
                ));
            }
        }
        let expected = expect(self, &declared.return_type);
        if self.normalize_for_use(&own.return_type) != expected {
            return Some(format!(
                "returns `{}`, but `{trait_name}` declares `{}`",
                own.return_type.user_facing(),
                expected.user_facing()
            ));
        }
        // A caller through the trait proves only the trait's conditions.
        let promised = declared.bounds.map_types(|ty| expect(self, ty));
        let unproved = own.bounds.iter().find(|(subject, condition)| {
            own_parameters
                .iter()
                .position(|parameter| parameter.id == *subject)
                .is_some_and(|index| {
                    !promised
                        .of(declared.type_params[index].id)
                        .any(|bound| bound == condition)
                })
        });
        if let Some((_, condition)) = unproved {
            return Some(format!(
                "needs `{}` of a type parameter, which `{trait_name}` does not promise",
                self.trait_ref_display(condition)
            ));
        }
        (!self.own_method_applies(&implementation.target, own)).then(|| {
            format!(
                "has conditions that `{}` does not always meet",
                implementation.target.user_facing()
            )
        })
    }

    /// The impls `ty` still needs for `bound` and its supertraits.
    fn wanted_impls(&mut self, ty: &Ty, bound: &TraitRef) -> Vec<WantedImpl> {
        let mut wanted = Vec::new();
        for applied in self.applied_trait_closure(bound, Some(ty)) {
            if self.type_implements_trait_ref(ty, &applied) {
                continue;
            }
            let Some(info) = self.trait_info(applied.trait_id).cloned() else {
                continue;
            };
            let header = format!(
                "impl {} for {}",
                self.trait_ref_spelling(&applied),
                ty.user_facing()
            );
            let implementation = OmittedMethods {
                trait_name: self.trait_ref_display(&applied),
                trait_ref: applied,
                target: ty.clone(),
                params: Vec::new(),
                bounds: ParamBounds::default(),
                span: 0..0,
                file: self.current_declaration_module(),
                module: None,
                file_index: self.current_module_idx,
                required: Vec::new(),
                optional: Vec::new(),
            };
            let mut found = WantedImpl {
                trait_id: implementation.trait_ref.trait_id,
                header,
                own: Vec::new(),
                written: info
                    .associated_types
                    .iter()
                    .filter(|associated| associated.default.is_none())
                    .map(|associated| format!("`type {}`", associated.name))
                    .collect(),
                unfit: Vec::new(),
            };
            for method in info.methods.iter().filter(|method| method.body.is_none()) {
                let name = method.name.to_string();
                match self.own_method_for(&implementation, &name) {
                    Ok(_) => found.own.push(format!("`{name}`")),
                    Err(unfit) => {
                        found.written.push(format!("`{name}`"));
                        if let Unfit::Differs(difference) = unfit {
                            found
                                .unfit
                                .push(format!("`{}.{name}` {difference}", ty.user_facing()));
                        }
                    }
                }
            }
            wanted.push(found);
        }
        wanted
    }

    /// How the current file writes a trait: with its module where the bare name
    /// means something else, or nothing.
    fn trait_ref_spelling(&mut self, bound: &TraitRef) -> String {
        let display = self.trait_ref_display(bound);
        let name =
            hew_parser::ast::Ident::from_symbol(Symbol::intern(&self.defs.display(bound.trait_id)));
        let bare = self.scope_site().and_then(|site| {
            self.scopes
                .resolve(&self.env, site, Namespace::Type, &[(name, 0..0)])
                .ok()
        });
        if bare == Some(Resolution::Def(bound.trait_id)) {
            return display;
        }
        let mut path = self.defs.path(bound.trait_id).rsplit('.').skip(1);
        match path.next() {
            Some(module) => format!("{module}.{display}"),
            None => display,
        }
    }

    /// Say which impls would make `ty` meet `bound`, and what goes in each.
    pub(in crate::check) fn impls_to_write(&mut self, ty: &Ty, bound: &TraitRef) -> Vec<String> {
        let listed = |names: &[String]| match names {
            [] => String::new(),
            [only] => only.clone(),
            [rest @ .., last] => format!("{} and {last}", rest.join(", ")),
        };
        let mut lines = Vec::new();
        for wanted in self.wanted_impls(ty, bound) {
            lines.extend(wanted.unfit);
            let header = wanted.header;
            lines.push(match (wanted.own.as_slice(), wanted.written.as_slice()) {
                ([], []) => format!("write `{header} {{}}`"),
                (own, []) => format!(
                    "write `{header} {{}}`; it uses the {} that `{}` has",
                    listed(own),
                    ty.user_facing()
                ),
                (_, written) => format!("write `{header}` with {}", listed(written)),
            });
        }
        lines
    }

    /// The impls that make `ty` meet `bound` when its own methods supply all
    /// they need, written after a type of the file being checked. A trait that
    /// needs no method is left to the author: only they know if it holds.
    pub(in crate::check) fn impl_fix(
        &mut self,
        ty: &Ty,
        bound: &TraitRef,
    ) -> Option<hew_parser::diagnostic::DiagnosticFix> {
        let Ty::Named { head, args } = ty else {
            return None;
        };
        let file = self.current_declaration_module()?;
        let declaration = head.nominal()?.declaration();
        let here = |checker: &Self, id| checker.defs.module(id) == Some(file);
        if !args.is_empty()
            || !here(self, declaration)
            || self.unmet_impl_condition(ty, bound).is_some()
        {
            return None;
        }
        let wanted = self.wanted_impls(ty, bound);
        let complete = !wanted.is_empty()
            && wanted.iter().all(|wanted| {
                !wanted.own.is_empty() && wanted.written.is_empty() && here(self, wanted.trait_id)
            });
        if !complete {
            return None;
        }
        let end = self.defs.site(declaration)?.span().end;
        // One edit for each impl, so two errors that need the same one agree.
        let edits = wanted
            .iter()
            .map(|wanted| hew_parser::diagnostic::TextEdit {
                span: (end..end).into(),
                new_text: format!("\n\n{} {{}}", wanted.header),
            })
            .collect();
        let title = match wanted.as_slice() {
            [only] => format!("Write `{} {{}}`", only.header),
            _ => format!("Write the impls that `{}` needs", ty.user_facing()),
        };
        Some(hew_parser::diagnostic::DiagnosticFix {
            title,
            applicability: hew_parser::diagnostic::Applicability::MachineApplicable,
            edits,
        })
    }

    /// Point `implementation`'s slot at the type's own method.
    fn fill_slot(&mut self, implementation: &OmittedMethods, name: &str, own: crate::DefId) {
        let trait_id = implementation.trait_ref.trait_id;
        let Some((declaring, slot)) = self.trait_method_ids_of(trait_id, name) else {
            return;
        };
        let target = &implementation.target;
        let default = self
            .trait_impl_row(
                target,
                &implementation.trait_ref,
                implementation.params.clone(),
                implementation.bounds.clone(),
            )
            .and_then(|row| row.methods.insert(ImplMethodSlot::Declared(slot), own));
        if let Some(default) = default.filter(|default| *default != own) {
            self.dispatch
                .retain_declarations(|declaration| declaration != default);
        }
        let name = Symbol::intern(name);
        self.record_trait_impl_methods(target, trait_id, [name]);
        self.file_dispatch_method(
            target,
            !implementation.params.is_empty(),
            MethodOwner::Trait(declaring),
            name,
            own,
        );
        self.own_method_slots.insert((own, slot));
    }

    fn report_unfit_method(
        &mut self,
        implementation: &OmittedMethods,
        name: &str,
        difference: &str,
    ) {
        let trait_name = &implementation.trait_name;
        let type_name = implementation.target.user_facing().to_string();
        self.report_error_with_suggestions(
            TypeErrorKind::TraitImplSignatureMismatch {
                trait_name: trait_name.clone(),
                method_name: name.to_string(),
                detail: "own method",
            },
            &implementation.span,
            format!("`{type_name}.{name}` cannot supply `{trait_name}.{name}`: it {difference}"),
            vec![format!(
                "write `{name}` in this impl as `{trait_name}` declares it"
            )],
        );
    }
}

/// How two methods differ before their types are compared: in type parameters,
/// receiver, and the number and names of parameters.
fn shape_difference(
    trait_name: &str,
    declared: &FnSig,
    own: &FnSig,
    own_type_params: usize,
) -> Option<String> {
    if declared.type_params.len() != own_type_params {
        return Some(format!(
            "has {} type parameter(s), but `{trait_name}` declares {}",
            own_type_params,
            declared.type_params.len()
        ));
    }
    let (required, written) = (
        crate::check::generics::receiver_mode(declared),
        crate::check::generics::receiver_mode(own),
    );
    if required != written {
        return Some(format!(
            "takes `{written}`, but `{trait_name}` declares it with `{required}`"
        ));
    }
    if declared.params.len() != own.params.len() {
        return Some(format!(
            "has {} parameter(s), but `{trait_name}` declares {}",
            own.params.len(),
            declared.params.len()
        ));
    }
    // A named call through the trait and one on the type bind alike.
    if let Some((trait_parameter, own_parameter)) =
        declared.param_names.iter().zip(&own.param_names).find(
            |(trait_parameter, own_parameter)| {
                trait_parameter != own_parameter
                    && own_parameter.strip_prefix('_') != Some(trait_parameter.as_str())
            },
        )
    {
        return Some(format!(
            "names a parameter `{own_parameter}`, but `{trait_name}` names it \
             `{trait_parameter}`"
        ));
    }
    None
}
