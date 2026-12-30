//! Checker methods grouped by responsibility: places moves.
//! Split from `expressions.rs`: checker methods, part 1 of 5.
#![allow(
    unused_imports,
    redundant_imports,
    clippy::wildcard_imports,
    reason = "chunk files share the parent module's import header"
)]
use super::super::admissibility::{
    builtin_carries_handle_contents, StructuralDemand, StructuralTypeWalk,
};
use super::super::branch_join::BranchArmExit;
use super::super::coerce::{cast_is_valid, common_integer_type, common_numeric_type};
#[allow(
    clippy::wildcard_imports,
    reason = "submodules mirror the legacy check namespace during the split"
)]
use super::super::*;
use super::*;
use crate::check::types::{
    DeferredIsCheck, GenericCallEdge, GenericCallee, GenericFnInstantiationSite,
    GenericRequirement, PendingInstantiation,
};
use crate::env::{LoopCarriedMove, PlaceConflict, PlacePath};
use crate::BuiltinType;
use std::collections::VecDeque;

impl Checker {
    /// A spread reads each of the operand's elements and pushes an independent
    /// copy onto the new vector, so it admits exactly the element types the
    /// value class gives a copy path — the same answer `xs[i]`, a range slice
    /// and cloning iteration get.
    pub(super) fn refuse_uncopyable_spread_element(&mut self, elem_ty: &Ty, span: &Span) {
        let Some(blocker) =
            self.copied_element_blocker(elem_ty, "[..xs]", "vector's elements", span)
        else {
            return;
        };
        if let Some(param) = blocker.unbounded_param() {
            let param = param.to_string();
            self.report_unbounded_param_copy(&param, "a spread", span);
            return;
        }
        let blocker = blocker.concrete_text();
        let resolved = self.subst.resolve(elem_ty).materialize_literal_defaults();
        self.report_error(
            TypeErrorKind::ElementNoCopy,
            span,
            format!(
                "spreading a `Vec<{elem}>` copies each element into the \
                 new vector, but {blocker} has no copy operation; use an owning removal such \
                 as `pop()` to move the elements out instead",
                elem = resolved.user_facing()
            ),
        );
    }

    pub(in crate::check) fn mark_expr_moved_if_non_copy(
        &mut self,
        expr: &Expr,
        span: &Span,
        ty: &Ty,
    ) {
        if !self.registry.implements_marker(ty, MarkerTrait::Copy)
            || self.close_receiver_handle_transfer(expr)
        {
            self.mark_expr_moved(expr, span);
        }
    }

    /// A raw handle under the owning receiver's close uses the receiver's
    /// move history, even though its bits cross the foreign call as a pointer.
    pub(in crate::check) fn close_receiver_handle_transfer(&self, expr: &Expr) -> bool {
        let Some((root, path)) = self.expr_place(expr) else {
            return false;
        };
        let Some(binding) = self.env.lookup_ref(root) else {
            return false;
        };
        let mut parent = self.subst.resolve(&binding.ty);
        if path.is_empty()
            || !binding.is_receiver()
            || !self.resource_close_owns_self_field(root.name.as_str(), &parent)
        {
            return false;
        }
        for (depth, field) in path.iter().enumerate() {
            let selected = if depth == 0 {
                self.project_named_field(&parent, field)
            } else {
                self.independent_record_or_tuple_field(&parent, field)
            };
            let Some(selected) = selected else {
                return false;
            };
            parent = self.subst.resolve(&selected);
        }
        self.carries_resource_handle(&parent)
    }

    /// Whether a value of `ty` holds a marker-free `#[opaque]` handle that is
    /// not itself owned by a nested `#[resource]`.
    pub(super) fn carries_resource_handle(&self, ty: &Ty) -> bool {
        self.carries_resource_handle_on_graph(ty, &mut StructuralTypeWalk::default())
    }

    fn carries_resource_handle_on_graph(&self, ty: &Ty, walk: &mut StructuralTypeWalk) -> bool {
        if !walk.explored.insert(ty.clone()) {
            return false;
        }
        if walk.growing(ty) {
            return walk
                .demanded_arguments(self, ty, StructuralDemand::ResourceHandle)
                .iter()
                .any(|arg| self.carries_resource_handle_on_graph(arg, walk));
        }
        walk.active.push(ty.clone());
        let found = (|| match ty {
            Ty::Named { head, args } => {
                if head
                    .nominal()
                    .is_some_and(|id| self.registry.is_resource(id))
                {
                    return false;
                }
                if head
                    .nominal()
                    .and_then(|id| {
                        crate::value_class::ClassDeclarations::declared_type(
                            &self.class_declarations(),
                            id,
                        )
                        .map(std::borrow::Cow::into_owned)
                    })
                    .is_some_and(|declaration| {
                        declaration.is_opaque
                            && declaration.marker == crate::value_class::DeclarationMarker::None
                    })
                {
                    return true;
                }
                if head.builtin().is_some_and(builtin_carries_handle_contents) {
                    return args.iter().any(|arg| {
                        self.carries_resource_handle_on_graph(&self.subst.resolve(arg), walk)
                    });
                }
                let Some(members) = self.registry.member_types(*head) else {
                    return false;
                };
                let parameters = self
                    .head_type_def(*head)
                    .map(|definition| definition.type_params.as_slice())
                    .unwrap_or_default();
                let carries = members.iter().any(|member| {
                    let member = self.instantiate_type_def_member(member, parameters, args);
                    self.carries_resource_handle_on_graph(&member, walk)
                });
                carries
            }
            Ty::Tuple(elements) => elements
                .iter()
                .any(|element| self.carries_resource_handle_on_graph(element, walk)),
            Ty::Array(_, 0) => false,
            Ty::Array(element, _) | Ty::Slice(element) => {
                self.carries_resource_handle_on_graph(element, walk)
            }
            _ => false,
        })();
        walk.active.pop();
        found
    }

    /// Mark an identifier binding moved, unconditionally.
    ///
    /// Callers that have already PROVEN the value transfers ownership use this
    /// directly instead of [`Self::mark_expr_moved_if_non_copy`]. The `Copy`
    /// gate is not merely redundant there, it is wrong: an owned handle whose
    /// members are all scalars (`MonitorRef { ref_id: u64 }`) derives `Copy`
    /// structurally under a spelling that carries no negative impl, and the
    /// gate would then silently skip the move — leaving two owners of one
    /// registration. Ownership is decided by the transfer predicate, not by
    /// the representation of the bytes.
    /// Mark the PLACE an expression denotes as moved, unconditionally.
    ///
    /// The place is the root binding plus the projection steps taken from it,
    /// so a field transfer (`await a.take(h.sock)`) records that `h.sock`
    /// specifically is gone while `h`'s siblings stay usable, so the field
    /// cannot be detached a second time through the same projection.
    ///
    /// Deliberately reports nothing: every site that consumes an expression
    /// also SYNTHESIZES it first, and the read paths ([`Self::check_field_access`]
    /// and [`Self::synthesize_identifier`]) own the use-after-move diagnostic.
    /// Reporting here as well would double-diagnose one consuming use.
    pub(in crate::check) fn mark_expr_moved(&mut self, expr: &Expr, span: &Span) {
        let mut receiver = expr;
        while let Expr::FieldAccess { object, .. } | Expr::Index { object, .. } = receiver {
            receiver = &object.0;
        }
        if matches!(receiver, Expr::ChainValue) {
            if let Some(context) = self.chain_values.last_mut() {
                context.consumed = true;
            }
            return;
        }
        let Some((root, path)) = self.expr_place(expr) else {
            return;
        };
        if self.reject_prepared_input_change(root, &path, span)
            || !self.tracks_place_transfer(root, &path)
            || !self.tracks_partial_transfer(root, &path)
        {
            return;
        }
        if !path.is_empty() {
            self.move_place(root, path, span);
            return;
        }
        self.env
            .note_use(root, &[], span, crate::env::PlaceUse::Consume);
        let released_at = self
            .env
            .lookup_ref(root)
            .and_then(|binding| binding.released_at.clone());
        if let Some(released_at) = released_at {
            let error = self.consume_released_error(root, span, released_at);
            self.errors.push(error);
        }
        self.move_binding(root, span);
    }

    /// The error for consuming `root` after its close obligation was
    /// discharged at `released_at`.
    pub(in crate::check) fn consume_released_error(
        &self,
        root: hew_parser::ast::Ident,
        span: &Span,
        released_at: Span,
    ) -> TypeError {
        let mut error = TypeError::new(
            TypeErrorKind::UseAfterConsume,
            span.clone(),
            format!(
                "cannot consume released resource `{root}`; its close obligation was already discharged"
            ),
        )
        .with_note(released_at, "resource was closed here");
        if let Some(source_module) = &self.current_module {
            error = error.with_source_module(source_module.clone());
        }
        error
    }

    /// The error for closing `root` again after it was first closed at
    /// `prior`.
    pub(in crate::check) fn closed_twice_error(
        &self,
        root: hew_parser::ast::Ident,
        span: &Span,
        prior: Span,
    ) -> TypeError {
        let mut error = TypeError::new(
            TypeErrorKind::UseAfterConsume,
            span.clone(),
            format!("resource `{root}` cannot be closed more than once"),
        )
        .with_note(prior, "resource was first closed here");
        if let Some(source_module) = &self.current_module {
            error = error.with_source_module(source_module.clone());
        }
        error
    }

    /// A place partition records transfers only where it has independent
    /// fields. SIR checks consumes that would split a whole owner.
    pub(in crate::check) fn tracks_partial_transfer(
        &self,
        root: hew_parser::ast::Ident,
        path: &[String],
    ) -> bool {
        let Some(binding) = self.env.lookup_ref(root) else {
            return false;
        };
        let mut parent = self.subst.resolve(&binding.ty);
        for (depth, field) in path.iter().enumerate() {
            let selected =
                if depth == 0 && self.resource_close_owns_self_field(root.name.as_str(), &parent) {
                    self.project_named_field(&parent, field)
                } else {
                    self.independent_record_or_tuple_field(&parent, field)
                };
            let Some(selected) = selected else {
                return false;
            };
            parent = self.subst.resolve(&selected);
        }
        true
    }

    pub(in crate::check) fn project_named_field(&self, parent: &Ty, field: &str) -> Option<Ty> {
        let Ty::Named { head, args } = parent else {
            return None;
        };
        let definition = self.type_def_view().of(*head)?;
        if definition.type_params.len() != args.len() {
            return None;
        }
        definition
            .fields
            .get(field)
            .map(|ty| self.instantiate_type_def_member(ty, &definition.type_params, args))
    }

    pub(in crate::check) fn independent_record_or_tuple_field(
        &self,
        parent: &Ty,
        field: &str,
    ) -> Option<Ty> {
        match parent {
            Ty::Tuple(items) => items.get(field.parse::<usize>().ok()?).cloned(),
            Ty::Named { head, args } => {
                let definition = self.independent_record(*head, args)?;
                Some(self.instantiate_type_def_member(
                    definition.fields.get(field)?,
                    &definition.type_params,
                    args,
                ))
            }
            _ => None,
        }
    }

    /// Whether each field of a `ty` value is a place of its own: a tuple, or a
    /// record that no marker or opaque layout keeps whole.
    pub(in crate::check) fn has_independent_fields(&self, ty: &Ty) -> bool {
        match ty {
            Ty::Tuple(_) => true,
            Ty::Named { head, args } => self.independent_record(*head, args).is_some(),
            _ => false,
        }
    }

    /// The definition of the record `head` names, when its fields are places
    /// of their own.
    fn independent_record(&self, head: crate::TypeHead, args: &[Ty]) -> Option<&TypeDef> {
        let declaration = crate::value_class::ClassDeclarations::declared_type(
            &self.class_declarations(),
            head.declaration(&self.defs)?,
        )
        .map(std::borrow::Cow::into_owned)?;
        if declaration.marker != crate::value_class::DeclarationMarker::None
            || declaration.is_opaque
        {
            return None;
        }
        let definition = self.type_def_view().of(head)?;
        (matches!(definition.kind, TypeDefKind::Struct | TypeDefKind::Record)
            && definition.type_params.len() == args.len())
        .then_some(definition)
    }

    /// Only indices along the writable path move their values out and back.
    /// A map access inside a key or an argument remains a copying read.
    pub(in crate::check) fn reject_invalid_writable_projection(&mut self, target: &Spanned<Expr>) {
        let mut parent = target;
        loop {
            match &parent.0 {
                Expr::FieldAccess { object, field } => {
                    if self
                        .expr_types
                        .get(&SpanKey::in_module(&object.1, self.current_module_idx))
                        .is_some_and(|ty| {
                            matches!(self.normalize_for_use(ty), Ty::Named { head, .. }
                            if head == crate::KnownDecl::TraceContext.head())
                        })
                    {
                        self.report_error(
                            TypeErrorKind::TraceContext,
                            &parent.1,
                            "TraceContext fields are read-only".into(),
                        );
                        return;
                    }
                    if matches!(field.0.name.as_str(), "start" | "end")
                        && self
                            .expr_types
                            .get(&SpanKey::in_module(&object.1, self.current_module_idx))
                            .is_some_and(|ty| {
                                matches!(
                                    self.subst.resolve(ty),
                                    Ty::Named {
                                        head: crate::TypeHead::Builtin(crate::BuiltinType::Range),
                                        ..
                                    }
                                )
                            })
                    {
                        self.report_error_with_suggestions(TypeErrorKind::MutabilityError, &parent.1,
                            "range bounds are read-only; replace the whole range to change its bounds".into(),
                            vec!["construct a new range with `start..end` or `start..=end`".into()]);
                        return;
                    }
                    parent = object;
                }
                Expr::Index { object, .. } => {
                    let site = SpanKey::in_module(&parent.1, self.current_module_idx);
                    if self.indexed_place_operations.get(&site) == Some(&crate::WritableIndex::Map)
                    {
                        self.deferred_collection_value_copy.remove(&site);
                    }
                    parent = object;
                }
                _ => return,
            }
        }
    }

    /// Resolve a binding and its field projections. Indexed elements
    /// have their own writable-path contract.
    pub(in crate::check) fn expr_place(
        &self,
        expr: &Expr,
    ) -> Option<(hew_parser::ast::Ident, PlacePath)> {
        hew_parser::stack::ensure_sufficient_stack(|| self.expr_place_inner(expr))
    }

    fn expr_place_inner(&self, expr: &Expr) -> Option<(hew_parser::ast::Ident, PlacePath)> {
        match expr {
            Expr::ChainValue => self
                .chain_values
                .last()
                .and_then(|context| context.place.clone()),
            Expr::Ident(name) if self.is_constant_identifier(*name) => None,
            Expr::Ident(name) => Some((*name, PlacePath::new())),
            Expr::FieldAccess { object, field } => {
                // `self.count` in an actor body denotes the state binding
                // `count`, so the place it names is rooted in that binding —
                // never in a binding called `self`, which does not exist here.
                if let Some(state_field) =
                    self.actor_self_state_field(&object.0, field.0.name.as_str())
                {
                    return Some((state_field, PlacePath::new()));
                }
                let (root, mut path) = self.expr_place(&object.0)?;
                path.push(field.0.to_string());
                Some((root, path))
            }
            _ => None,
        }
    }

    pub(super) fn is_constant_identifier(&self, name: hew_parser::ast::Ident) -> bool {
        self.scope_site()
            .and_then(|site| self.scopes.value_head(&self.env, site, name))
            .is_some_and(|resolution| matches!(resolution, super::super::scope::Resolution::Def(id) if self.defs.kind(id) == crate::DeclarationKind::Const))
    }

    /// The actor state field an `object.field` projection names when `object`
    /// is the actor receiver `self`, or `None` when it is an ordinary
    /// projection.
    ///
    /// An actor's state fields are bound as ordinary environment bindings for
    /// the whole body, which is what makes bare `count` work; `self` is the
    /// receiver that spells the same binding explicitly. Every site that
    /// matches on the projection's shape routes through here so the two
    /// spellings share one resolution, one mutability rule, and one lowering
    /// instead of growing a parallel receiver path.
    ///
    /// `self` is a real bound parameter on impl and trait methods, so an
    /// in-scope `self` binding means the projection is an ordinary field
    /// access on the receiver value and is left alone. A name that is not a
    /// declared state field is left alone too, so [`Self::check_field_access`]
    /// can report it against the actor.
    pub(in crate::check) fn actor_self_state_field(
        &self,
        object: &Expr,
        field: &str,
    ) -> Option<hew_parser::ast::Ident> {
        if !self.is_actor_self_receiver(object) {
            return None;
        }
        let index = self
            .current_actor_fields
            .iter()
            .position(|candidate| candidate.name == field)?;
        let Ty::Named { head, .. } = self.current_actor_type.as_ref()? else {
            return None;
        };
        let owner = head.nominal()?;
        self.actor_field_binding_ids
            .iter()
            .find_map(|(binding, &(candidate, field_index))| {
                (candidate == owner && field_index as usize == index)
                    .then(|| self.env.binding_name_by_id(*binding).map(|(name, _)| *name))
                    .flatten()
            })
    }

    /// Publish the receiver resolution for one `self.field` projection at
    /// `span`, the span of the whole projection.
    ///
    /// [`Self::actor_self_state_field`] is the predicate several checker sites
    /// read; this is the one place that writes the answer down. Every lowerer
    /// looks the projection up in
    /// [`TypeCheckOutput::actor_self_state_fields`](crate::TypeCheckOutput)
    /// instead of re-deciding it, so a projection is the receiver spelling in
    /// every backend or in none.
    pub(in crate::check) fn record_actor_self_state_field(&mut self, span: &Span) {
        self.actor_self_state_fields
            .insert(SpanKey::in_module(span, self.current_module_idx));
    }

    /// Whether an expression is the actor receiver `self`: the bare name,
    /// inside an actor body, with no `self` binding in scope to mean something
    /// else. The projected name may still not be a state field — that case
    /// belongs to [`Self::check_field_access`], which reports it against the
    /// actor rather than letting the receiver be synthesized as a value.
    pub(in crate::check) fn is_actor_self_receiver(&self, object: &Expr) -> bool {
        matches!(object, Expr::Ident(name) if name.name.as_str() == "self" && self.env.lookup_ref(*name).is_none())
            && self.current_actor_type.is_some()
    }

    /// Render a place for diagnostics: `h.sock`, or plain `h` for the root.
    pub(in crate::check) fn render_place(root: hew_parser::ast::Ident, path: &[String]) -> String {
        std::iter::once(root.name.as_str())
            .chain(path.iter().map(String::as_str))
            .collect::<Vec<_>>()
            .join(".")
    }

    /// The error for a use of `name`, of type `ty`, after the whole value
    /// moved. Callers attach the note naming where it moved.
    pub(in crate::check) fn use_after_move_error(
        &self,
        name: &str,
        ty: &Ty,
        span: &Span,
        moved_at: Option<&Span>,
    ) -> TypeError {
        let is_linear = matches!(
            ty,
            Ty::Named { head, .. } if head.nominal().is_some_and(|id| self.registry.is_linear(id))
        );
        let mut err = TypeError::new(
            if is_linear {
                TypeErrorKind::UseAfterConsume
            } else {
                TypeErrorKind::UseAfterMove
            },
            span.clone(),
            if is_linear {
                format!("UseAfterConsume: use of consumed linear value `{name}`")
            } else {
                format!("use of moved value `{name}`")
            },
        );
        if let Some(ref source_module) = self.current_module {
            err = err.with_source_module(source_module.clone());
        }
        // Substrate handles (Duplex, Sink, Stream, SendHalf, RecvHalf) are
        // affine: each consuming method (`.close()`, `.send_half()`,
        // `.recv_half()`, etc.) moves the handle exactly once. Subsequent
        // uses are rejected here. Name the type so the user knows why.
        if Self::ty_is_substrate_handle(ty) {
            // Name the handle with what inference has settled so far.
            err = err.with_suggestion(format!(
                "`{}` is a substrate handle — consuming methods like `.close()`, \
                 `.send_half()`, and `.recv_half()` move the handle; \
                 use a single consuming call per binding",
                self.subst.resolve(ty).user_facing()
            ));
        } else if let Some(shared) = self.subst.resolve(ty).shared_object_alternative() {
            err = err.with_suggestion(format!(
                "use `{shared}` to keep a copy of `{name}` when the concrete type implements `Clone`"
            ));
        } else if matches!(ty, Ty::TraitObject { .. }) && !ty.is_shared_trait_object() {
            err = err.with_suggestion(
                "the user trait named `Clone` does not enable copying. Rename it to use the built-in `Clone` predicate".to_string()
            );
        } else if self.deferred_body.is_some() {
            err = err.with_suggestion(format!(
                "keep `{name}` live until this defer runs, or save the value you need before the consuming use"
            ));
        } else if is_linear {
            err = err.with_suggestion(
                "a `#[linear]` binding has exactly one ownership path; invoke its \
                 consuming method only once"
                    .to_string(),
            );
        } else if moved_at.is_some_and(|site| {
            self.effect_graph
                .spawn_moves
                .contains(&SpanKey::in_module(site, self.current_module_idx))
        }) {
            err = err.with_suggestion("use the handle through the actor that now owns it");
        } else if let Some(capture) = self.call_once_capture(ty) {
            err = self.explain_call_once(err, capture);
        } else if self.registry.implements_marker(ty, MarkerTrait::Clone)
            && !self.place_read_transfers_ownership(ty)
        {
            // The value's type has a clone path, so the canonical fix is
            // to duplicate it before the consuming use and pass the copy.
            err = err.with_suggestion(format!(
                "duplicate `{name}` with `clone {name}` before the consuming use \
                 to keep the original usable"
            ));
        }
        err
    }

    /// Report a use of `root`'s place at `path` that collides with a place
    /// already consumed on this path, if it does.
    ///
    /// Every place use passes through here, so this is also where a use is
    /// noted for the enclosing loops' back-edge check.
    pub(in crate::check) fn report_place_use_after_move(
        &mut self,
        root: hew_parser::ast::Ident,
        path: &[String],
        span: &Span,
    ) {
        if self.place_base_depth == 0 {
            self.reject_prepared_input_access(root, path, span, true);
        }
        self.env
            .note_place_use(root, path, span, self.place_base_depth > 0);
        if let Some(owner) = self.env.lookup_ref(root).map(|binding| binding.id) {
            self.env
                .note_lent_read(owner, path, span, self.place_base_depth > 0);
        }
        let conflict = self.env.place_move_conflict(root, path);
        let moved_at = conflict.as_ref().map(|(_, _, moved_at)| moved_at.clone());
        if self.reads_moved_argument(root, path, moved_at.as_ref()) {
            return;
        }
        let Some((conflict, moved_path, moved_at)) = conflict else {
            return;
        };
        // A place read only to project further into it is not a whole-value
        // use of itself, at any depth: `o.inner` inside `o.inner.ticket` names
        // an address, not the aggregate. Without this the partially-moved-root
        // rule would fire on every ancestor of a moved place and stack one
        // diagnostic per projection step on top of the real one.
        if conflict == PlaceConflict::WholeOfPartial && self.place_base_depth > 0 {
            return;
        }
        let error = self.place_use_after_move_error(root, path, conflict, &moved_path, span);
        self.errors
            .push(error.with_note(moved_at, "value was consumed here"));
    }

    /// The error for a use of `root`'s place at `path` that collides with the
    /// consumed place at `moved_path`. Callers attach the note naming where it
    /// moved.
    pub(in crate::check) fn place_use_after_move_error(
        &self,
        root: hew_parser::ast::Ident,
        path: &[String],
        conflict: PlaceConflict,
        moved_path: &[String],
        span: &Span,
    ) -> TypeError {
        let place = Self::render_place(root, path);
        let moved_place = Self::render_place(root, moved_path);
        let (message, suggestion) = match conflict {
            PlaceConflict::Exact => (
                format!("use of moved place `{place}`"),
                format!(
                    "`{place}` transferred its value away; re-initialize it \
                     (`{place} = ...`) before using it again"
                ),
            ),
            PlaceConflict::UnderMoved => (
                format!("use of `{place}`, which lives inside moved place `{moved_place}`"),
                format!(
                    "`{moved_place}` transferred its value away, taking `{place}` with it; \
                     read it before the transfer, or re-initialize `{moved_place}`"
                ),
            ),
            PlaceConflict::WholeOfPartial => (
                format!("use of `{place}` after its field `{moved_place}` was moved out"),
                format!(
                    "`{place}` is only partially owned here; use the fields that are still \
                     owned, or re-initialize `{moved_place}` before using `{place}` whole"
                ),
            ),
        };
        let mut error = TypeError::new(TypeErrorKind::UseAfterMove, span.clone(), message)
            .with_suggestion(suggestion);
        if let Some(source_module) = &self.current_module {
            error = error.with_source_module(source_module.clone());
        }
        error
    }

    /// Report each value a loop iteration consumes that a later iteration
    /// uses again. The single-pass walk sees each use once, on the first
    /// iteration; the back edges say what the next iteration starts from.
    pub(in crate::check) fn report_loop_carried_moves(&mut self, moves: &[LoopCarriedMove]) {
        for carried in moves {
            let already_reported = self.errors.iter().any(|error| {
                error.span == carried.use_span
                    && matches!(
                        error.kind,
                        TypeErrorKind::UseAfterMove | TypeErrorKind::UseAfterConsume
                    )
            });
            if already_reported {
                continue;
            }
            let Some((name, ty)) = self
                .env
                .binding_name_by_id(carried.binding)
                .map(|(name, binding)| (name.to_string(), binding.ty.clone()))
            else {
                continue;
            };
            let mut error = if carried.moved_path.is_empty() {
                self.use_after_move_error(&name, &ty, &carried.use_span, carried.moved_at.as_ref())
            } else {
                self.place_use_after_move_error(
                    Ident::new(&name),
                    &carried.use_path,
                    carried.conflict,
                    &carried.moved_path,
                    &carried.use_span,
                )
            };
            if let Some(moved_at) = &carried.moved_at {
                error = error.with_note(
                    moved_at.clone(),
                    "value was consumed here, in an earlier iteration of the loop",
                );
            }
            let consumed = Self::render_place(Ident::new(&name), &carried.moved_path);
            error = error.with_suggestion(format!(
                "the loop runs again after consuming `{consumed}`; leave the loop after \
                 the consuming use (`break` or `return`), or re-initialize it \
                 (`{consumed} = ...`) before the next iteration"
            ));
            self.errors.push(error);
        }
    }

    /// Whether `ty` carries a value whose SOLE ownership crosses an actor
    /// message boundary — a substrate handle, or a user `#[resource]` /
    /// `#[linear]` declaration.
    ///
    /// Builtin handles and nominal resources or linear values transfer their
    /// release obligation. Walk contained types as well because sending an
    /// aggregate transfers every affine owner it contains.
    pub(in crate::check) fn ty_contains_affine_actor_transfer(&self, ty: &Ty) -> bool {
        self.ty_contains_affine_actor_transfer_on_graph(ty, &mut StructuralTypeWalk::default())
    }

    fn ty_contains_affine_actor_transfer_on_graph(
        &self,
        ty: &Ty,
        walk: &mut StructuralTypeWalk,
    ) -> bool {
        if !walk.explored.insert(ty.clone()) {
            return false;
        }
        if walk.growing(ty) {
            if let Ty::Named { args, .. } = ty {
                return args
                    .iter()
                    .any(|arg| self.ty_contains_affine_actor_transfer_on_graph(arg, walk));
            }
        }
        walk.active.push(ty.clone());
        let found = (|| {
            match ty {
                Ty::CancellationToken | Ty::Generator { .. } => true,
                Ty::TraitObject { .. } => !ty.is_shared_trait_object(),
                Ty::Named { head, args, .. } => {
                    let builtin = head.builtin();
                    if head
                        .nominal()
                        .is_some_and(|id| self.registry.user_handles.contains(&id))
                        || builtin
                            .is_some_and(BuiltinType::transfers_ownership_across_actor_boundary)
                        || head
                            .nominal()
                            .is_some_and(|id| self.registry.is_resource(id))
                        || head.nominal().is_some_and(|id| self.registry.is_linear(id))
                    {
                        return true;
                    }
                    if args
                        .iter()
                        .any(|arg| self.ty_contains_affine_actor_transfer_on_graph(arg, walk))
                    {
                        return true;
                    }
                    // A builtin carries no user member set to descend into, and its
                    // ownership verdict is already decided above.
                    if head.is_actor() || builtin.is_some() {
                        return false;
                    }
                    let members: Vec<Ty> = self
                        .registry
                        .member_types(*head)
                        .map(<[Ty]>::to_vec)
                        .unwrap_or_default();
                    let parameters = self
                        .head_type_def(*head)
                        .map(|definition| definition.type_params.as_slice())
                        .unwrap_or_default();
                    let carries = members.iter().any(|member| {
                        let member = self.instantiate_type_def_member(member, parameters, args);
                        self.ty_contains_affine_actor_transfer_on_graph(&member, walk)
                    });
                    carries
                }
                Ty::Tuple(elements) => elements
                    .iter()
                    .any(|element| self.ty_contains_affine_actor_transfer_on_graph(element, walk)),
                Ty::Array(element, _) | Ty::Slice(element) => {
                    self.ty_contains_affine_actor_transfer_on_graph(element, walk)
                }
                _ => false,
            }
        })();
        walk.active.pop();
        found
    }

    pub(super) fn enforce_spawn_transfer(&mut self, expr: &Expr, span: &Span, ty: &Ty) {
        let ty = self.normalize_for_use(ty);
        self.consume_captured_operand(expr, span, &ty);
        if self.type_is_send(&ty)
            || self.ty_message_payload_contains_opaque(&ty).is_none()
            || !self
                .registry
                .spawn_transfer(&ty, &|leaf, marker| self.leaf_carries_marker(leaf, marker))
        {
            self.enforce_actor_boundary_send(expr, span, span, &ty);
            return;
        }
        self.record_task_actor_transfer(expr, span);
        self.mark_actor_transfer_moved(expr, span);
        self.effect_graph
            .spawn_moves
            .insert(SpanKey::in_module(span, self.current_module_idx));
    }

    pub(in crate::check) fn enforce_actor_boundary_send(
        &mut self,
        expr: &Expr,
        move_span: &Span,
        error_span: &Span,
        ty: &Ty,
    ) {
        self.record_task_actor_transfer(expr, move_span);
        let ty = self.normalize_for_use(ty);
        let acquisition = self.capture_acquisition(
            super::super::callables::CaptureConstruct::ActorSend,
            &ty,
            false,
        );
        self.record_actor_marker_transfer(expr, move_span, error_span, ty, acquisition);
        if acquisition == crate::ClosureCaptureAcquisition::Move {
            self.mark_actor_transfer_moved(expr, move_span);
        }
    }

    /// Mark the source of one affine boundary transfer moved.
    ///
    /// A handle sent directly names a place and marks straight through. A
    /// handle packed into a tuple or array literal at the call site names no
    /// place of its own, so the literal is transparent here: the mailbox takes
    /// the aggregate and with it each element, and the element binding is
    /// exactly what a later use must be refused against.
    pub(super) fn mark_actor_transfer_moved(&mut self, expr: &Expr, move_span: &Span) {
        match expr {
            Expr::Tuple(elements) => {
                for (element, span) in elements {
                    self.mark_actor_transfer_element(element, span);
                }
            }
            Expr::Array(elements) => {
                for element in elements {
                    let (element, span) = element.expr();
                    self.mark_actor_transfer_element(element, span);
                }
            }
            _ => self.mark_expr_moved(expr, move_span),
        }
    }

    /// One element of an aggregate literal crossing the boundary: descend only
    /// where the element's own checked type carries a transferring owner.
    pub(super) fn mark_actor_transfer_element(&mut self, expr: &Expr, span: &Span) {
        let key = super::SpanKey::in_module(span, self.current_module_idx);
        let Some(ty) = self.expr_types.get(&key).map(|ty| self.subst.resolve(ty)) else {
            return;
        };
        if self.capture_acquisition(
            super::super::callables::CaptureConstruct::ActorSend,
            &ty,
            false,
        ) == crate::ClosureCaptureAcquisition::Move
        {
            self.mark_actor_transfer_moved(expr, span);
        }
    }

    /// An `#[on(crash)]` hook runs on the crashing incarnation's state,
    /// and a handler that faulted between consuming a copy-less field and
    /// storing its replacement left that seat empty. The hook may not read a
    /// field any body of the actor consumes.
    pub(super) fn reject_crash_hook_consumed_state_read(
        &mut self,
        binding: crate::env::TypeBindingId,
        span: &Span,
    ) {
        if let Some(field) = self.crash_hook_consumed_fields.get(&binding).cloned() {
            self.report_crash_hook_read(&field, None, span);
        }
    }

    /// A method the hook calls works on every field it names, so the same
    /// rule covers those.
    pub(in crate::check) fn reject_crash_hook_method_reads(
        &mut self,
        method: crate::DefId,
        span: &Span,
    ) {
        let Some(named) = self.actor_method_named_fields(method) else {
            return;
        };
        let mut read: Vec<_> = self
            .crash_hook_consumed_fields
            .iter()
            .filter_map(|(binding, name)| {
                let (_, index) = self.actor_field_binding_ids.get(binding)?;
                named.contains(index).then(|| (*index, name.clone()))
            })
            .collect();
        read.sort_unstable();
        let method = self.defs.name(method).to_string();
        for (_, field) in read {
            self.report_crash_hook_read(&field, Some(&method), span);
        }
    }

    fn report_crash_hook_read(&mut self, field: &str, method: Option<&str>, span: &Span) {
        let (consumer, consumed_at) = self.actor_consumed_state[field].clone();
        let read = method.map_or_else(
            || format!("reads actor state `{field}`, which `{consumer}` consumes"),
            |method| {
                format!(
                    "calls `{method}`, which uses actor state `{field}`; \
                     `{consumer}` consumes `{field}`"
                )
            },
        );
        let mut error = TypeError::new(
            TypeErrorKind::UseAfterConsume,
            span.clone(),
            format!(
                "`#[on(crash)]` hook {read}, and a crash before `{consumer}` stores its \
                 replacement leaves `{field}` empty"
            ),
        )
        .with_note(consumed_at, format!("`{consumer}` consumes `{field}` here"))
        .with_suggestion(format!(
            "hold `{field}` as an `Option` and move it out with `{field}.take()`, which leaves \
             `None` in the field instead of consuming it"
        ));
        if let Some(source_module) = &self.current_module {
            error = error.with_source_module(source_module.clone());
        }
        self.errors.push(error);
    }
}
