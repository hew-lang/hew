//! Checker methods grouped by responsibility: runtime symbol dispatch.
//! Split from `methods.rs`: checker methods, part 1 of 5.
#![allow(
    unused_imports,
    redundant_imports,
    clippy::wildcard_imports,
    reason = "chunk files share the parent module's import header"
)]
#[allow(
    clippy::wildcard_imports,
    reason = "submodules mirror the legacy check namespace during the split"
)]
use super::super::*;
use super::*;
use crate::builtin_names::BuiltinNamedType;
use crate::check::calls::SignatureArgApplication;
use crate::check::dispatch::resolve_method_call;
use crate::check::types::GenericCallee;
use crate::check::types::{BareActorResolution, DeferredBuiltinCloneAdmission, DeferredWireCodec};
use crate::method_resolution::{
    collect_method_sigs_for_receiver, instantiate_stdlib_method_sig, lookup_builtin_method_sig,
    lookup_named_method_sig as shared_lookup_named_method_sig,
};
use crate::runtime_call::{FloatMethodOp, IntArithKind, IntBitOp, IntMethodWidth};
use crate::stdlib::{STD_NET_CONNECTION, STD_NET_LISTENER};
use crate::BuiltinType;

impl Checker {
    /// Retain scalar collection call metadata. Key admission is decided by the
    /// semantic capability service, independently of target representation.
    pub(in crate::check) fn finalize_lowering_facts(&mut self) -> HashMap<SpanKey, LoweringFact> {
        let pending = std::mem::take(&mut self.pending_lowering_facts);
        let mut result = HashMap::default();
        let mut reported_vars = HashSet::default();
        for (site, fact) in pending {
            let ty = self
                .subst
                .resolve(&fact.hashset_element_ty)
                .materialize_literal_defaults();
            if ty.contains_error() {
                continue;
            }
            let before = self.errors.len();
            if let Ty::Var(var) = &ty {
                if reported_vars.insert(*var) {
                    self.report_error(
                        TypeErrorKind::InferenceFailed,
                        &(site.start..site.end),
                        "cannot infer HashSet element type; add an explicit type annotation".into(),
                    );
                }
            } else {
                self.validate_collection_key_capabilities(&ty, "Set", &(site.start..site.end));
                if let Ok(fact) = LoweringFact::from_hashset_element_type(&ty) {
                    result.insert(site, fact);
                }
            }
            for error in &mut self.errors[before..] {
                error.source_module.clone_from(&fact.source_module);
            }
        }
        result
    }

    pub(in crate::check) fn record_method_call_receiver_kind(
        &mut self,
        span: &Span,
        kind: MethodCallReceiverKind,
    ) {
        let key = SpanKey::in_module(span, self.current_module_idx);
        if matches!(
            self.method_call_receiver_kinds.get(&key),
            Some(MethodCallReceiverKind::LexicalBinding { .. })
        ) {
            return;
        }
        self.method_call_receiver_kinds.insert(key, kind);
    }

    /// Return true when the selected method call discharges a `#[resource]`
    /// receiver's release obligation.
    ///
    /// For source-declared nominals this is keyed strictly by checker-validated
    /// `resource_close: NominalId -> DefId` identity (never a trait method or a
    /// bare `"close"` spelling check). Compiler-carrier builtins (`Stream`,
    /// `Sink`, `MonitorRef`, etc.) consult their catalog close method, and when
    /// backed by a registered `resource_close` entry require that exact `DefId`.
    pub(super) fn method_discharges_resource(
        &self,
        head: crate::TypeHead,
        selected: Option<crate::DefId>,
        method: &str,
        sig: &FnSig,
    ) -> bool {
        if let Some(nominal) = head.nominal() {
            return selected.is_some() && self.resource_close.get(&nominal).copied() == selected;
        }
        if let Some(builtin) = head.builtin() {
            if builtin.close_method() != Some(method) || sig.requires_mutable_receiver {
                return false;
            }
            if let Some(decl) = self.lookup_declaration(head.registry_key()) {
                let nominal = crate::NominalId::of_declaration(decl);
                if let Some(&close_def) = self.resource_close.get(&nominal) {
                    return selected == Some(close_def);
                }
            }
            return true;
        }
        false
    }

    pub(in crate::check) fn record_method_call_rewrite(
        &mut self,
        span: &Span,
        rewrite: MethodCallRewrite,
    ) {
        if let MethodCallRewrite::RewriteModuleQualifiedToFunction { target, .. }
        | MethodCallRewrite::RewriteToFunction { target, .. } = &rewrite
        {
            self.check_source_call_target(span, target);
        }
        self.method_call_rewrites
            .insert(SpanKey::in_module(span, self.current_module_idx), rewrite);
    }

    pub(in crate::check) fn canonical_handle_receiver_type_name(
        &self,
        receiver_ty: &Ty,
    ) -> Option<String> {
        let Ty::Named { head, .. } = receiver_ty else {
            return None;
        };
        let name = head.registry_key();
        self.module_registry.canonical_handle_type_identity(name)
    }

    pub(super) fn check_primitive_receiver_method_fallback(
        &mut self,
        receiver_ty: &Ty,
        receiver_label: &str,
        method: &str,
        args: &[CallArg],
        span: &Span,
    ) -> Ty {
        if matches!(
            self.select_method(receiver_ty, method),
            crate::check::dispatch_table::MethodSelection::Unique(
                crate::check::dispatch_table::MethodOwner::Inherent,
                _,
                _,
            ) | crate::check::dispatch_table::MethodSelection::AmbiguousExtensions(_)
                | crate::check::dispatch_table::MethodSelection::Hidden(_)
        ) {
            if let Some(ret_ty) = self.try_resolve_source_method(receiver_ty, method, args, span) {
                return ret_ty;
            }
        }
        if let Some(ret_ty) =
            self.try_dispatch_primitive_trait_method(receiver_ty, method, args, span)
        {
            return ret_ty;
        }
        for arg in args {
            let (expr, sp) = arg.expr();
            self.synthesize(expr, sp);
        }
        let similar = self.method_spelling_hints(
            receiver_ty,
            if *receiver_ty == Ty::String {
                super::collections::STRING_BUILTIN_METHODS
            } else {
                &[]
            },
            method,
        );
        self.report_error_with_suggestions(
            TypeErrorKind::UndefinedMethod,
            span,
            format!("no method `{method}` on {receiver_label}"),
            similar,
        );
        Ty::Error
    }

    pub(super) fn missing_builtin_contract_error(
        &mut self,
        span: &Span,
        builtin: &str,
        method: &str,
        item: &str,
    ) {
        self.report_error(
            TypeErrorKind::CheckerInvariant,
            span,
            format!("builtin {builtin}.{method} is missing {item} metadata"),
        );
    }

    pub(super) fn require_builtin_runtime_symbol(
        &mut self,
        span: &Span,
        builtin: &str,
        method: &str,
        symbol: Option<&'static str>,
    ) -> Option<&'static str> {
        symbol.or_else(|| {
            self.missing_builtin_contract_error(span, builtin, method, "runtime rewrite");
            None
        })
    }

    pub(super) fn require_builtin_method_sig(
        &mut self,
        span: &Span,
        receiver_ty: &Ty,
        builtin: &str,
        method: &str,
    ) -> Option<FnSig> {
        lookup_builtin_method_sig(receiver_ty, method).or_else(|| {
            self.missing_builtin_contract_error(span, builtin, method, "type signature");
            None
        })
    }
}
