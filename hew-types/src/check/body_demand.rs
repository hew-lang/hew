//! Body selection runs after registration. Follow resolved calls and value
//! paths, including those produced by expansion and implicit iteration.
//! A later round can reach another declaration through the body it just added.

use super::{scope::Resolution, types::Dispatch, CallTarget, Checker, Item, Program};
use crate::{def_table::StdBody, DeclarationKind, DeclarationOccurrence, DefId};
use hew_parser::ast::{FnDecl, Param, Spanned, TraitBound, TypeExpr, TypeParam, WhereClause};
use hew_parser::module::{Module, ModulePath};
use rustc_hash::FxHashSet as HashSet;
use std::collections::BTreeMap;

pub(super) type Requests = BTreeMap<usize, HashSet<DefId>>;

impl Checker {
    /// Record a library source read from disk or the embedded library. Its
    /// bodies are checked on demand if it is unedited. Editor
    /// buffers and prepared syntax always get a complete check.
    pub fn record_disk_source(&mut self, path: &std::path::Path, text: &str) {
        let shipped = || crate::stdlib_authority::is_shipped_std(text);
        let label = path.to_string_lossy();
        let module = Some(label.as_ref());
        let scans = self.lint_sources.scans(module).filter(|_| {
            self.lint_sources
                .source_for(module)
                .is_some_and(|source| std::ptr::eq(source, text))
        });
        if scans.map_or_else(shipped, |facts| *facts.shipped.get_or_init(shipped)) {
            self.shipped_std_files.insert(path.to_owned());
        }
    }

    pub(super) fn plan_std_bodies(&mut self, module: &Module) {
        let [path] = module.source_paths.as_slice() else {
            return;
        };
        if self.is_stdlib_source
            || !self.canonical_std_root_sources.is_empty()
            || !self.canonical_std_graph_modules.contains(&module.id)
            || !self.shipped_std_files.contains(path)
        {
            return;
        }
        let Some(owner) = self.defs.module_for_source(path) else {
            return;
        };
        self.defer_bodies(&module.id, owner, module.items.as_slice(), false);
    }

    /// Leave the ordinary functions and methods of `items` to the uses that
    /// request them. Only tests check a program without the library's
    /// modules. Every use of its `embedded` bodies is recorded, so there trait
    /// methods can wait as well.
    pub(super) fn defer_bodies(
        &mut self,
        module: &ModulePath,
        owner: crate::ModuleId,
        items: &[Spanned<Item>],
        embedded: bool,
    ) {
        for (index, (item, span)) in items.iter().enumerate() {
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
                if !embedded && matches!(item, Item::Impl(imp) if imp.trait_bound.is_some()) {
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
                    || signature_has_infer(f)
                    || declares_callable(f)
                    || !self.fn_sigs.contains_key(&id)
                {
                    continue;
                }
                self.defs.std_bodies.insert(
                    id,
                    StdBody::Deferred {
                        module: module.clone(),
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
        self.effect_graph.obliged_declarations().for_each(&mut need);
        // An instance selects the body that a trait call in generic code runs.
        let mut slots: HashSet<_> = self
            .generic_fn_instantiation_sites
            .iter()
            .filter(|site| site.dispatch == Dispatch::Trait)
            .filter_map(|site| Some((self.defs.owner(site.callee)?, site.callee)))
            .collect();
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
        let embedded = self
            .owns_embedded_builtin_bodies(program)
            .then(|| ModulePath::new(["std", "builtins"]));
        let mut extended = false;
        let indices = std::sync::Arc::clone(&self.file_span_indices);
        loop {
            let requests = self.body_requests();
            if requests.is_empty() {
                break;
            }
            extended = true;
            for (module, items) in requests {
                if embedded.as_ref() == Some(&module) {
                    self.check_embedded_builtin_bodies(Some(&items));
                    self.record_checked_bodies(items);
                    continue;
                }
                let graph = program
                    .module_graph
                    .as_ref()
                    .expect("a deferred module is in the graph");
                if let Some(unit) = self
                    .library_unit
                    .clone()
                    .filter(|_| self.checked_library.contains(&module))
                {
                    unit.add_bodies(self, &graph.modules[&module], &items);
                } else {
                    self.check_dependency_module_bodies(
                        &module,
                        &graph.modules[&module],
                        &indices,
                        Some(&items),
                    );
                }
                self.record_checked_bodies(items);
            }
            self.current_module = None;
            self.current_module_idx = 0;
        }
        extended
    }

    fn record_checked_bodies(&mut self, requests: Requests) {
        for id in requests.into_values().flatten() {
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
}

/// A closure is a declaration of its module. Checked with the module, it has
/// the same identity in every program that shares the module.
fn declares_callable(function: &FnDecl) -> bool {
    struct Callables(bool);
    impl super::lints::NodeVisitor for Callables {
        fn visit_expr(&mut self, expr: &super::Expr, _: &super::Span) {
            self.0 |= matches!(
                expr,
                super::Expr::Lambda { .. } | super::Expr::SpawnLambdaActor { .. }
            );
        }
    }
    let mut found = Callables(false);
    super::lints::walk_block(&function.body, &mut found);
    found.0
}

pub(super) fn signature_has_infer(function: &FnDecl) -> bool {
    callable_signature_has_infer(
        &function.params,
        function.return_type.as_ref(),
        function.type_params.as_deref(),
        function.where_clause.as_ref(),
    )
}

fn callable_signature_has_infer(
    params: &[Param],
    result: Option<&Spanned<TypeExpr>>,
    generics: Option<&[TypeParam]>,
    where_clause: Option<&WhereClause>,
) -> bool {
    params
        .iter()
        .any(|parameter| type_has_infer(&parameter.ty.0))
        || result.is_some_and(|ty| type_has_infer(&ty.0))
        || type_parameters_have_infer(generics)
        || where_clause_has_infer(where_clause)
}

fn type_parameters_have_infer(parameters: Option<&[TypeParam]>) -> bool {
    parameters.is_some_and(|parameters| {
        parameters
            .iter()
            .any(|parameter| parameter.bounds.iter().any(bound_has_infer))
    })
}

fn where_clause_has_infer(clause: Option<&WhereClause>) -> bool {
    clause.is_some_and(|clause| {
        clause.predicates.iter().any(|predicate| {
            type_has_infer(&predicate.ty.0) || predicate.bounds.iter().any(bound_has_infer)
        })
    })
}
fn bound_has_infer(bound: &TraitBound) -> bool {
    bound
        .type_args
        .as_ref()
        .is_some_and(|arguments| arguments.iter().any(|argument| type_has_infer(&argument.0)))
        || bound
            .assoc_type_bindings
            .iter()
            .any(|binding| type_has_infer(&binding.ty.0))
}

fn type_has_infer(ty: &TypeExpr) -> bool {
    match ty {
        TypeExpr::Infer => true,
        TypeExpr::Named { type_args, .. } => type_args
            .as_ref()
            .is_some_and(|arguments| arguments.iter().any(|argument| type_has_infer(&argument.0))),
        TypeExpr::QualifiedAssocPath(path) => path.type_exprs().any(|(ty, _)| type_has_infer(ty)),
        TypeExpr::Fallible { success, error } => {
            type_has_infer(&success.0) || type_has_infer(&error.0)
        }
        TypeExpr::Result { ok, err } => type_has_infer(&ok.0) || type_has_infer(&err.0),
        TypeExpr::Option(inner) | TypeExpr::Slice(inner) | TypeExpr::Borrow(inner) => {
            type_has_infer(&inner.0)
        }
        TypeExpr::Tuple(items) => items.iter().any(|item| type_has_infer(&item.0)),
        TypeExpr::Array { element, .. } => type_has_infer(&element.0),
        TypeExpr::Function {
            params,
            return_type,
            ..
        } => {
            params
                .iter()
                .any(|parameter| type_has_infer(&parameter.ty.0))
                || type_has_infer(&return_type.0)
        }
        TypeExpr::ActorFn {
            params,
            return_type,
        } => {
            params.iter().any(|parameter| type_has_infer(&parameter.0))
                || type_has_infer(&return_type.0)
        }
        TypeExpr::Pointer { pointee, .. } => type_has_infer(&pointee.0),
        TypeExpr::TraitObject(bounds) => bounds.iter().any(bound_has_infer),
    }
}
