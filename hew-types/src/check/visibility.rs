use hew_parser::ast::{Span, Visibility};

use super::dispatch::CallTarget;
use super::types::SpanKey;
use super::Checker;
use crate::def_table::DeclarationOccurrence;
use crate::{DefId, TypeError};

impl Checker {
    pub(super) fn visibility_access_allowed(
        &self,
        declaration: Option<&str>,
        accessor: Option<&str>,
        visibility: Visibility,
    ) -> bool {
        let module = |path: Option<&str>| {
            path.map_or_else(
                || self.defs.root_module(),
                |path| self.defs.module_for_path(path),
            )
        };
        self.defs
            .visibility_access_allowed(module(declaration), module(accessor), visibility)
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
