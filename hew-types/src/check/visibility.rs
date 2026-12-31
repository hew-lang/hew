use hew_parser::ast::{Ident, Span, Visibility};

use super::dispatch::CallTarget;
use super::scope::Binding;
use super::types::SpanKey;
use super::Checker;
use crate::def_table::DeclarationOccurrence;
use crate::error::TypeErrorKind;
use crate::{DefId, DefTable, ModuleId, Ty, TypeError};

#[derive(Clone, Copy)]
pub(super) enum BareUse {
    Call,
    Value,
}

impl super::scope::Scopes {
    /// An extension enters lookup through the receiver's package, the
    /// caller's package or a direct import of the providing module. Ordinary
    /// public, package and private access checks still apply afterwards.
    pub(super) fn missing_method_import(
        &self,
        defs: &DefTable,
        caller: ModuleId,
        origin: &super::types::ImplMethodProvenance,
    ) -> Option<ModuleId> {
        let provider = defs.impl_provider(origin.declaration)?;
        let receiver = origin.receiver.and_then(|id| defs.module(id));
        (!self.extension_visible(defs, caller, receiver, provider))
            .then(|| self.namespace_of(provider))
    }

    pub(super) fn extension_visible(
        &self,
        defs: &DefTable,
        caller: ModuleId,
        receiver: Option<ModuleId>,
        provider: ModuleId,
    ) -> bool {
        let owns_type = receiver.map_or_else(
            || defs.is_standard_library(provider),
            |owner| defs.same_package(owner, provider),
        );
        let namespace = self.namespace_of(provider);
        owns_type
            || defs.same_package(caller, provider)
            || self
                .imported_modules
                .contains(&(self.namespace_of(caller), namespace))
    }
}

/// Keep the failed lookup with its library diagnostic. Only the importing
/// program knows which other packages could supply a missing method.
#[derive(Debug, Clone)]
pub(super) struct MethodMiss {
    caller: ModuleId,
    pub(super) receiver: Ty,
    name: String,
    span: Span,
}

impl Checker {
    pub(super) fn warn_shadowing_extensions(&mut self) {
        let mut findings = Vec::new();
        for sig in self.fn_sigs.local().values() {
            let Some(method) = sig.impl_method.as_ref().filter(|m| m.is_inherent) else {
                continue;
            };
            let Some(provider) = self.defs.impl_provider(method.declaration) else {
                continue;
            };
            let receiver = method.receiver.and_then(|id| self.defs.module(id));
            let owns = |file| {
                receiver.map_or_else(
                    || self.defs.is_standard_library(file),
                    |owner| self.defs.same_package(file, owner),
                )
            };
            if owns(provider) {
                continue;
            }
            let Some(receiver_ty) = self
                .impl_method_binders
                .get(&method.declaration)
                .map(|binders| &binders.receiver)
            else {
                continue;
            };
            let Some((head, instance)) = self.dispatch_receiver(receiver_ty) else {
                continue;
            };
            let name = hew_parser::ast::Symbol::intern(&method.name);
            if self
                .dispatch
                .candidates(head, instance.as_ref(), name)
                .any(|(owner, id)| {
                    matches!(owner, super::dispatch_table::MethodOwner::Trait(_))
                        && self.defs.impl_provider(id).is_some_and(owns)
                })
            {
                findings.push((
                    self.defs.module_path(provider).to_owned(),
                    method.span.clone(),
                    method.name.clone(),
                    self.defs.root_module() == Some(provider),
                ));
            }
        }
        findings.sort_by_key(|(file, span, _, _)| (file.clone(), span.start));
        for (file, span, name, root) in findings {
            self.emit_main_pass_lint(super::LintId::ExtensionShadowsTraitMethod, &span, (!root).then_some(file.as_str()),
                format!("extension `{name}` hides a trait method. Calls in the type's package keep using their own method"),
                "choose a different name for the extension".into());
        }
    }

    pub(super) fn suggest_client_extensions(&mut self) {
        for miss in std::mem::take(&mut self.library_misses) {
            let Some((head, instance)) = self.dispatch_receiver(&miss.receiver) else {
                continue;
            };
            let Some(id) = self.dispatch.inherent_method(
                head,
                instance.as_ref(),
                hew_parser::ast::Symbol::intern(&miss.name),
            ) else {
                continue;
            };
            let Some(origin) = self
                .fn_sigs
                .get(&id)
                .and_then(|sig| sig.impl_method.as_ref())
            else {
                continue;
            };
            let Some(provider) = self
                .scopes
                .missing_method_import(&self.defs, miss.caller, origin)
            else {
                continue;
            };
            let source = self.defs.module_path(miss.caller);
            let path = self.defs.module_path(provider);
            if let Some(error) = self.errors.iter_mut().find(|error| {
                error.source_module.as_deref() == Some(source)
                    && error.span.start <= miss.span.end
                    && miss.span.start <= error.span.end
            }) {
                error.kind = TypeErrorKind::UndefinedMethod;
                error.message = format!(
                    "method `{}` on `{}` requires an import of `{path}`",
                    miss.name,
                    miss.receiver.user_facing()
                );
                error.suggestions = vec![format!("add `import {path};` to this module")];
            }
        }
    }

    pub(super) fn missing_method_import(&self, method: DefId) -> Option<ModuleId> {
        let origin = self.fn_sigs.get(&method)?.impl_method.as_ref()?;
        self.scopes
            .missing_method_import(&self.defs, self.current_declaration_module()?, origin)
    }

    pub(super) fn method_in_scope(&self, signature: &super::FnSig) -> bool {
        signature
            .impl_method
            .as_ref()
            .is_none_or(|origin| self.missing_method_import(origin.declaration).is_none())
    }

    /// Whether the code being checked may call the method behind `signature`.
    pub(super) fn method_visible(&self, signature: &super::FnSig) -> bool {
        signature.impl_method.as_ref().is_none_or(|origin| {
            self.current_declaration_module()
                .is_none_or(|file| self.declaration_is_visible_from(origin.declaration, file))
        })
    }

    pub(super) fn hidden_method_provider(&self, receiver: &Ty, method: &str) -> Option<ModuleId> {
        let (head, instance) = self.dispatch_receiver(receiver)?;
        let id = self.dispatch.inherent_method(
            head,
            instance.as_ref(),
            hew_parser::ast::Symbol::intern(method),
        )?;
        self.missing_method_import(id)
    }

    pub(super) fn report_hidden_method(
        &mut self,
        receiver: &Ty,
        method: &str,
        span: &Span,
    ) -> bool {
        let Some(provider) = self.hidden_method_provider(receiver, method) else {
            if let Some(caller) = self
                .current_declaration_module()
                .filter(|&id| self.defs.is_standard_library(id))
            {
                self.library_misses.push(MethodMiss {
                    caller,
                    receiver: receiver.clone(),
                    name: method.to_owned(),
                    span: span.clone(),
                });
            }
            return false;
        };
        let path = self.defs.module_path(provider);
        self.report_error_with_suggestions(
            TypeErrorKind::UndefinedMethod,
            span,
            format!(
                "method `{method}` on `{}` requires an import of `{path}`",
                receiver.user_facing()
            ),
            vec![format!("add `import {path};` to this module")],
        );
        true
    }

    /// A file import (including a test's implicit companion) publishes bare
    /// names. On a miss, suggest adding `pub` only when it would expose one
    /// unambiguous declaration from this package.
    pub(super) fn report_private_file_import(
        &mut self,
        name: Ident,
        span: &Span,
        usage: BareUse,
    ) -> bool {
        let (Some(file), Some(root)) = (self.current_declaration_module(), self.defs.root_module())
        else {
            return false;
        };
        if self
            .refused_import_names
            .contains(&(self.current_module.clone(), name.to_string()))
        {
            return false;
        }
        let mut candidates = self.scopes.file_imports(file).iter().filter_map(|&module| {
            let id = match self.scopes.item(module, name)? {
                Binding::Fn(id) => id,
                Binding::Const(id) if matches!(usage, BareUse::Value) => id,
                _ => return None,
            };
            (self.defs.same_package(root, module)
                && self.defs.visibility(id) == Visibility::Private
                && !self.declaration_is_visible_from(id, file))
            .then_some(id)
        });
        let (Some(declaration), None) = (candidates.next(), candidates.next()) else {
            return false;
        };
        self.report_not_visible(declaration, span, self.current_module.clone().as_deref());
        true
    }

    /// Apply the same visibility gate and declaration note to both forms of
    /// qualified call and to a bare name resolved to a module function.
    pub(super) fn function_visibility_error(
        &self,
        key: &str,
        visibility: Visibility,
        declaration: Option<DefId>,
        span: &Span,
    ) -> Option<TypeError> {
        let definition = self.fn_def_spans.get(key);
        let owner = definition.and_then(|(_, module)| module.as_deref());
        let accessor = self.current_module.as_deref();
        let module = |path: Option<&str>| {
            path.map_or_else(
                || self.defs.root_module(),
                |path| self.defs.module_for_path(path),
            )
        };
        if self
            .defs
            .visibility_access_allowed(module(owner), module(accessor), visibility)
        {
            return None;
        }
        let mut error = TypeError::visibility_violation(
            visibility,
            span.clone(),
            crate::short_name(key),
            owner.unwrap_or("(root)"),
            accessor.unwrap_or("(root)"),
            definition.map_or_else(|| span.clone(), |(decl_span, _)| decl_span.clone()),
            self.current_module.clone(),
        );
        if let Some(id) = declaration.or_else(|| self.lookup_declaration(key)) {
            self.complete_visibility_error(&mut error, id);
        }
        Some(error)
    }

    /// A trait method is as visible as its trait, whatever type it is called
    /// on and however the call reaches it.
    pub(super) fn check_trait_method_visible(&mut self, method: &str, span: &Span) {
        let key = SpanKey::in_module(span, self.current_module_idx);
        let trait_id = match self.call_target(&key) {
            Some(CallTarget::ImplMethod(declaration)) => self
                .fn_sigs
                .get(declaration)
                .and_then(|sig| sig.impl_method.as_ref())
                .and_then(|origin| origin.trait_method)
                .map(|(trait_id, _)| trait_id),
            Some(
                CallTarget::DynamicVtable {
                    declaring_trait, ..
                }
                | CallTarget::StaticTraitMethod {
                    declaring_trait, ..
                },
            ) => Some(*declaring_trait),
            _ => None,
        };
        let (Some(trait_id), Some(site)) = (trait_id, self.scope_site()) else {
            return;
        };
        let Some(owner) = self.defs.module(trait_id) else {
            return;
        };
        if self.declaration_is_visible_from(trait_id, site.file) {
            return;
        }
        let declared_at = self
            .defs
            .site(trait_id)
            .map_or_else(|| span.clone(), DeclarationOccurrence::span);
        self.errors.push(TypeError::visibility_violation(
            self.defs.visibility(trait_id),
            span.clone(),
            &format!("{}.{method}", self.defs.name(trait_id)),
            self.defs.module_path(self.scopes.namespace_of(owner)),
            self.current_module.as_deref().unwrap_or("(root)"),
            declared_at,
            self.current_module.clone(),
        ));
    }

    /// Among traits that all provide a method, one the current file cannot
    /// name does not compete with one it can.
    pub(super) fn prefer_visible_traits(&self, candidates: &mut Vec<(DefId, DefId)>) {
        let Some(site) = self.scope_site() else {
            return;
        };
        let visible =
            |(trait_id, _): &(DefId, DefId)| self.declaration_is_visible_from(*trait_id, site.file);
        if candidates.len() > 1 && candidates.iter().any(visible) {
            candidates.retain(visible);
        }
    }
}
