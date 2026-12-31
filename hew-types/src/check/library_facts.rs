//! Results of solving the standard library before admitting program obligations.
use std::sync::Arc;

#[derive(Debug, Default)]
pub(super) struct LibraryFacts {
    // Source signatures retain projections such as Self.Item until the
    // caller has supplied its equalities. HIR takes the schema binders.
    pub(super) signatures: crate::LayeredMap<crate::DefId, super::FnSig>,
    pub(super) definitions: crate::LayeredMap<crate::NominalId, super::TypeDef>,
    pub(super) expressions: crate::LayeredMap<super::SpanKey, crate::ResolvedTy>,
    pub(super) annotations: crate::LayeredMap<super::SpanKey, crate::ResolvedTy>,
    pub(super) bindings: crate::LayeredMap<crate::env::TypeBindingId, crate::ResolvedTy>,
    pub(super) targets: crate::LayeredMap<crate::DefId, super::CallTarget>,
    /// Types reached from dependency expressions, and every fact row that
    /// requiring them computed.
    pub(super) type_fact_visited: std::collections::BTreeSet<crate::type_facts::TypeInstanceKey>,
    pub(super) type_fact_rows: std::collections::BTreeMap<
        crate::type_facts::TypeInstanceKey,
        crate::type_facts::TypeFacts,
    >,
    /// The solved suspension graph of every dependency body.
    pub(super) effects: super::effects::EffectMemo,
    /// The dependencies' generic requirement discharge.
    pub(super) generics: super::types::GenericRequirementMemo,
    /// Task escapes the dependencies settled, and the scope results they proved.
    pub(super) task_escapes: usize,
    pub(super) task_scope_results: std::collections::HashSet<super::SpanKey>,
}

#[derive(Debug, Default)]
pub(super) struct FinalizationMemo {
    pub(super) base: Option<Arc<LibraryFacts>>,
    pub(super) additions: Option<Box<LibraryFacts>>,
}

impl Clone for FinalizationMemo {
    fn clone(&self) -> Self {
        Self {
            base: self.base.clone(),
            additions: None,
        }
    }
}

impl FinalizationMemo {
    pub(super) fn shared(&self) -> Option<Arc<LibraryFacts>> {
        self.base.clone()
    }
    pub(super) fn reuse(&self) -> Option<&LibraryFacts> {
        self.base.as_deref()
    }
    pub(super) fn is_recording(&self) -> bool {
        self.additions.is_some()
    }
    pub(super) fn record(&mut self) -> Option<&mut LibraryFacts> {
        self.additions.as_deref_mut()
    }
}
