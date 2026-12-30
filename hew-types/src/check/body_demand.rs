//! Body selection runs after registration. Follow resolved calls and value
//! paths, including those produced by expansion and implicit iteration.
//! A declaration can become live in a later round or in a fork of a batch.

use super::{scope::Resolution, CallTarget, Checker, Item, Program};
use crate::{def_table::StdBody, DeclarationKind, DeclarationOccurrence, DefId};
use hew_parser::module::{Module, ModulePath};
use std::collections::{BTreeMap, HashSet};

pub(super) type Requests = BTreeMap<usize, HashSet<DefId>>;

impl Checker {
    /// Record the source snapshot read by the frontend from a physical
    /// file. Editor buffers and prepared syntax have no disk authority.
    pub fn record_disk_source(&mut self, path: &std::path::Path, text: &str) {
        use crate::stdlib_authority::{IMPLICIT_PRELUDE_STD_SOURCES, SUBSTRATE_SOURCES};
        let shipped = || {
            SUBSTRATE_SOURCES
                .iter()
                .any(|src| path.ends_with(src.path) && src.source == text)
                || IMPLICIT_PRELUDE_STD_SOURCES.iter().any(|(leaf, src)| {
                    path.file_stem().is_some_and(|name| name == *leaf) && *src == text
                })
        };
        let label = path.to_string_lossy();
        let module = Some(label.as_ref());
        let scans = self.lint_sources.scans(module).filter(|_| {
            self.lint_sources
                .source_for(module)
                .is_some_and(|source| std::ptr::eq(source, text))
        });
        if scans.map_or_else(shipped, |facts| *facts.shipped.get_or_init(shipped)) {
            self.embedded_std_files.insert(path.to_owned());
        }
    }

    pub(super) fn plan_std_bodies(&mut self, module: &Module) {
        let [path] = module.source_paths.as_slice() else {
            return;
        };
        if self.is_stdlib_source
            || !self.canonical_std_root_sources.is_empty()
            || !self.canonical_std_graph_modules.contains(&module.id)
            || !self.embedded_std_files.contains(path)
        {
            return;
        }
        let Some(owner) = self.defs.module_for_source(path) else {
            return;
        };
        for (index, (item, span)) in module.items.iter().enumerate() {
            // Keep implicit hooks, actors, contracts, constants, defaults and
            // generated bodies in the initial set. Iteration has explicit
            // checked protocol edges, including for loops without a call.
            let functions = match item {
                Item::Function(f) => std::slice::from_ref(f),
                Item::Impl(imp) => &imp.methods[..],
                _ => continue,
            };
            for f in functions {
                let (span, kind) = if matches!(item, Item::Impl(_)) {
                    (&f.fn_span, DeclarationKind::ImplMethod)
                } else {
                    (span, DeclarationKind::Function)
                };
                let Some(id) =
                    self.defs
                        .declaration(DeclarationOccurrence::new(Some(owner), span, kind, 0))
                else {
                    continue;
                };
                if matches!(item, Item::Impl(imp) if imp.trait_bound.is_some()) {
                    let slot = self
                        .fn_sigs
                        .get(&id)
                        .and_then(|sig| sig.impl_method.as_ref())
                        .and_then(|method| method.trait_method);
                    if !slot.is_some_and(|(owner, _)| {
                        Some(owner) == self.lang_trait(crate::LangItem::IntoIterator)
                    }) {
                        continue;
                    }
                }
                if !matches!(f.origin, hew_parser::ast::DeclarationOrigin::Authored)
                    || !f.attributes.is_empty()
                    || f.intrinsic.is_some()
                    || f.name.name.as_str() == "close"
                    || self.linear_abandon.values().any(|v| *v == id)
                    || f.params
                        .iter()
                        .any(|p| p.default.is_some() || p.default_provider.is_some())
                    || super::dependency_analysis::signature_has_infer(f)
                    || !self.fn_sigs.contains_key(&id)
                {
                    continue;
                }
                self.defs.std_bodies.insert(
                    id,
                    StdBody::Deferred {
                        module: module.id.clone(),
                        item: index,
                    },
                );
            }
        }
    }

    pub(super) fn check_dependency_item_body(
        &mut self,
        item: &Item,
        span: &super::Span,
        item_idx: usize,
        requests: Option<&Requests>,
    ) {
        match (item, requests) {
            (Item::Impl(imp), Some(items)) => {
                self.check_impl(imp, span, Some(&items[&item_idx]));
            }
            (Item::Function(f), None)
                if self
                    .named_item_declaration(f.name)
                    .is_some_and(|id| self.defs.std_body(id).is_some()) => {}
            _ => self.check_item(item, span),
        }
    }

    fn body_requests(&self) -> BTreeMap<ModulePath, Requests> {
        let mut requests = BTreeMap::<ModulePath, Requests>::new();
        let mut need = |id: DefId| {
            if let Some(StdBody::Deferred { module, item }) = self.defs.std_body(id) {
                requests
                    .entry(module.clone())
                    .or_default()
                    .entry(*item)
                    .or_default()
                    .insert(id);
            }
        };
        for resolution in self.scopes.resolutions().values() {
            if let Resolution::Def(id) | Resolution::Member(id) = resolution {
                need(*id);
            }
        }
        for id in self.effect_graph.value_uses.values() {
            need(*id);
        }
        for (_, id) in self.effect_graph.erased_methods.keys() {
            need(*id);
        }
        let mut slots = HashSet::new();
        for target in self
            .effect_graph
            .calls
            .keys()
            .filter_map(|site| self.effect_call_target(site))
            .chain(self.direct_call_targets.values())
            .chain(self.resolved_calls.values().map(|call| &call.target))
            .chain(
                self.method_call_rewrites
                    .keys()
                    .filter_map(|site| self.call_target(site)),
            )
        {
            match target {
                CallTarget::User(id) | CallTarget::ImplMethod(id) => need(*id),
                CallTarget::StaticTraitMethod {
                    declaring_trait,
                    method,
                }
                | CallTarget::DynamicVtable {
                    declaring_trait,
                    method,
                    ..
                } => {
                    slots.insert((*declaring_trait, *method));
                }
                _ => {}
            }
        }
        if !slots.is_empty() {
            for &id in self.defs.std_bodies.keys() {
                if self.fn_sigs[&id]
                    .impl_method
                    .as_ref()
                    .and_then(|m| m.trait_method)
                    .is_some_and(|slot| slots.contains(&slot))
                {
                    need(id);
                }
            }
        }
        requests
    }

    /// Literal settlement selects width-dependent methods and iteration
    /// protocols. A newly selected body can have literal constraints of its own.
    pub(super) fn settle_body_constraints(&mut self, program: &Program) {
        loop {
            self.settle_literal_constraints();
            if !self.check_requested_bodies(program) {
                break;
            }
        }
    }

    pub(super) fn check_requested_bodies(&mut self, program: &Program) -> bool {
        let Some(graph) = &program.module_graph else {
            return false;
        };
        let mut extended = false;
        let indices = std::sync::Arc::clone(&self.file_span_indices);
        loop {
            let requests = self.body_requests();
            if requests.is_empty() {
                break;
            }
            extended = true;
            // A fork can extend the checked dependency graph beyond the
            // checkpoint. Its old fixed point no longer covers these bodies.
            self.finalization_memo = super::dependency_analysis::FinalizationMemo::default();
            for (module, items) in requests {
                self.check_dependency_module_bodies(
                    &module,
                    &graph.modules[&module],
                    &indices,
                    Some(&items),
                );
                for id in items.into_values().flatten() {
                    assert!(
                        self.effect_graph
                            .bodies
                            .contains_key(&super::effects::EffectBody::Declaration(id)),
                        "requested std body was not checked: {}",
                        self.defs.path(id)
                    );
                    self.defs.std_bodies.insert(id, StdBody::Checked);
                }
            }
            self.current_module = None;
            self.current_module_idx = 0;
        }
        extended
    }
}
