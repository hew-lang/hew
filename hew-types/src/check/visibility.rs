use hew_parser::ast::{Ident, Span, Visibility};

use super::dispatch::CallTarget;
use super::scope::Binding;
use super::types::SpanKey;
use super::Checker;
use crate::def_table::DeclarationOccurrence;
use crate::{DefId, TypeError};

#[derive(Clone, Copy)]
pub(super) enum BareUse {
    Call,
    Value,
}

impl Checker {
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
